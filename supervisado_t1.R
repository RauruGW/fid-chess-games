# =============================================================================
# Aprendizaje supervisado · Tarea 1 (versión reducida): ¿Quién gana, antes de jugar?
# -----------------------------------------------------------------------------
# Entrada : data/processed/lichess_clean.rds
# Salida  : output/tablas/t1_*.csv, figures/10-11_t1_*.png, output/modelos/t1r_*.rds
#
# Los marcadores "## ---- nombre ----" dividen el script en bloques que el
# informe carga con knitr::read_chunk().
# Los objetos llevan el sufijo _t1 para no chocar con los de la tarea 2
# (supervisado_t2.R), ya que el informe ejecuta ambos scripts en el mismo entorno.
# =============================================================================

source("config.R")
library(randomForest)
library(ROCR)   # curvas ROC y AUC en test, como en las prácticas de clase

lichess <- read_rds(RUTA_CLEAN_RDS)

## ---- t1-datos ----
# --- 1 · Variables disponibles ANTES de la primera jugada --------------------
# Se descartan: el resultado (`ganador`, `puntos_blancas`); todo lo que describe
# el desarrollo o el final (jugadas, `n_plies`, `jaque_mate`, enroques,
# `terminacion`, relojes, `eval_ply20`); la apertura (`ECO`, `apertura_familia`,
# `primera_jugada`), que sale de las jugadas; y las redundantes (`WhiteElo` y
# `BlackElo` son combinación de `elo_medio` y `elo_diff`; `elo_esperado_blancas`
# y `elo_tramo` son transformaciones de ellas).
datos_t1 <- lichess |>
  transmute(
    gana_blancas = factor(if_else(ganador == "Blancas", "Si", "No"),
                          levels = c("No", "Si")),     # "No" = negras o tablas
    elo_diff, elo_medio,
    modalidad    = fct_drop(modalidad),
    tc_base_s, tc_inc_s,
    tipo_evento  = factor(tipo_evento),
    hay_titulado = factor(if_else(hay_titulado, "Si", "No")),
    anio,
    hora_utc     = hour(fecha_hora)
  ) |>
  as.data.frame()

stopifnot(!anyNA(datos_t1))      # no hay valores perdidos: no hace falta imputar
count(datos_t1, gana_blancas) |> mutate(pct = n / sum(n))   # clases equilibradas

## ---- t1-particion ----
# --- 2 · Partición estratificada 80 / 20 (igual que en la tarea 2) ----------
set.seed(SEMILLA)
idx_t1    <- createDataPartition(datos_t1$gana_blancas, p = 0.8, list = FALSE)
train_raw <- datos_t1[idx_t1, ]
test_raw  <- datos_t1[-idx_t1, ]

## ---- t1-preproceso ----
# --- 3 · Preprocesamiento (se ajusta SOLO con train) -------------------------
# One-hot con fullRank = TRUE (un nivel de referencia por factor) y eliminación
# de variables casi constantes. No se escala: glmnet estandariza por dentro y
# los árboles no dependen de la escala.
dummy   <- dummyVars(gana_blancas ~ ., data = train_raw, fullRank = TRUE)
train_x <- as.data.frame(suppressWarnings(predict(dummy, train_raw)))
test_x  <- as.data.frame(suppressWarnings(predict(dummy, test_raw)))
names(train_x) <- names(test_x) <- make.names(names(train_x))

nzv_t1 <- nearZeroVar(train_x, freqCut = 99 / 1, uniqueCut = 10)
if (length(nzv_t1) > 0) {
  message("Variables casi constantes eliminadas: ", paste(names(train_x)[nzv_t1], collapse = ", "))
  train_x <- train_x[, -nzv_t1, drop = FALSE]
  test_x  <- test_x[, -nzv_t1, drop = FALSE]
}

train_t1 <- cbind(gana_blancas = train_raw$gana_blancas, train_x)
test_t1  <- cbind(gana_blancas = test_raw$gana_blancas,  test_x)

## ---- t1-baselines ----
# --- 4 · Líneas base ---------------------------------------------------------
# (a) clase mayoritaria; (b) fórmula Elo: ganan las blancas si elo_diff > 0.
# Para el AUC de la fórmula Elo se usa elo_diff como puntuación (ordena las
# partidas igual que la probabilidad de la fórmula)
acc_mayoritaria <- max(prop.table(table(test_t1$gana_blancas)))

pred_elo <- factor(if_else(test_raw$elo_diff > 0, "Si", "No"), levels = c("No", "Si"))
cm_elo   <- confusionMatrix(pred_elo, test_t1$gana_blancas, positive = "Si")

etiquetas_t1 <- as.integer(test_t1$gana_blancas == "Si")   # 1 = ganan las blancas
rocr_elo     <- prediction(test_raw$elo_diff, etiquetas_t1)

## ---- t1-entrenamiento ----
# --- 5 · Entrenamiento y ajuste de hiperparámetros ---------------------------
# Validación cruzada de 5 folds optimizando el AUC. La misma semilla antes de
# cada train() da los mismos folds a los dos modelos.
ctrl_t1 <- trainControl(
  method          = "cv",
  number          = 5,
  classProbs      = TRUE,
  summaryFunction = twoClassSummary,
  savePredictions = "final"
)

ajustar <- function(nombre, ...) {
  ruta <- file.path(DIR_MODELOS, paste0(nombre, ".rds"))
  if (file.exists(ruta) && !REENTRENAR) return(read_rds(ruta))
  set.seed(SEMILLA)
  modelo <- train(gana_blancas ~ ., data = train_t1, metric = "ROC", trControl = ctrl_t1, ...)
  write_rds(modelo, ruta)
  modelo
}

# Modelo lineal: red elástica (alpha = 0 ridge, alpha = 1 lasso)
m_glmnet_t1 <- ajustar(
  "t1r_glmnet", method = "glmnet",
  tuneGrid = expand.grid(alpha  = c(0, 0.5, 1),
                         lambda = 10^seq(-5, -1, length.out = 8))
)

# Modelo no lineal: random forest (pocos árboles y hojas de al menos 50 partidas
# para acotar el coste con ~40 000 filas)
m_rf_t1 <- ajustar("t1r_rf", method = "rf",
                   tuneGrid = data.frame(mtry = c(2, 4, 6)),
                   ntree = 200, nodesize = 50)

modelos_t1 <- list(GLMNET = m_glmnet_t1, RF = m_rf_t1)

## ---- t1-comparativa-cv ----
# --- 6 · Validación cruzada (solo train) --------------------------------------
tabla_cv_t1 <- resamples(modelos_t1)$values |>
  select(ends_with("~ROC")) |>
  pivot_longer(everything(), names_to = "modelo", values_to = "ROC") |>
  mutate(modelo = str_remove(modelo, "~ROC")) |>
  summarise(AUC_medio = mean(ROC), AUC_sd = sd(ROC), .by = modelo)
write_csv(tabla_cv_t1, file.path(DIR_TABLAS, "t1_comparativa_cv.csv"))
tabla_cv_t1

## ---- t1-test ----
# --- 7 · Evaluación final en test --------------------------------------------
# AUC con ROCR: prediction() + performance(pred, "auc")
auc_rocr_t1 <- \(pred) performance(pred, "auc")@y.values[[1]]

evaluar <- function(modelo, nombre) {
  clase <- predict(modelo, test_t1)
  prob  <- predict(modelo, test_t1, type = "prob")$Si
  cm    <- confusionMatrix(clase, test_t1$gana_blancas, positive = "Si")
  tibble(modelo = nombre,
         accuracy = unname(cm$overall["Accuracy"]),
         kappa    = unname(cm$overall["Kappa"]),
         sensibilidad  = unname(cm$byClass["Sensitivity"]),
         especificidad = unname(cm$byClass["Specificity"]),
         auc = auc_rocr_t1(prediction(prob, etiquetas_t1)))
}

resultados_test_t1 <- bind_rows(
  tibble(modelo = "Clase mayoritaria", accuracy = acc_mayoritaria),
  tibble(modelo = "Fórmula Elo",
         accuracy = unname(cm_elo$overall["Accuracy"]),
         kappa    = unname(cm_elo$overall["Kappa"]),
         sensibilidad  = unname(cm_elo$byClass["Sensitivity"]),
         especificidad = unname(cm_elo$byClass["Specificity"]),
         auc = auc_rocr_t1(rocr_elo)),
  imap_dfr(modelos_t1, evaluar)
)
write_csv(resultados_test_t1, file.path(DIR_TABLAS, "t1_resultados_test.csv"))
resultados_test_t1

## ---- fig-10 ----
# --- 10 · Curvas ROC en test (ROCR) ------------------------------------------
preds_rocr_t1 <- c(
  list("Fórmula Elo" = rocr_elo),
  imap(modelos_t1, \(m, nombre) prediction(predict(m, test_t1, type = "prob")$Si, etiquetas_t1))
)
curvas_t1 <- imap_dfr(preds_rocr_t1, \(pr, nombre) {
  perf <- performance(pr, "tpr", "fpr")
  tibble(modelo = nombre, fpr = perf@x.values[[1]], tpr = perf@y.values[[1]])
})
# La fórmula Elo se dibuja más gruesa y por debajo: si otro modelo coincide con
# ella, su curva queda encima y se ven las dos
p_roc_t1 <- ggplot(curvas_t1, aes(x = fpr, y = tpr, colour = modelo)) +
  geom_path(data = \(d) filter(d, modelo == "Fórmula Elo"), linewidth = 2.5, alpha = 0.5) +
  geom_path(data = \(d) filter(d, modelo != "Fórmula Elo"), linewidth = 0.8) +
  geom_abline(linetype = "dashed", colour = "grey60") +
  scale_colour_manual(values = c("Fórmula Elo" = "grey45", GLMNET = "#27AE60", RF = "#C0392B")) +
  coord_equal() +
  labs(title = "Curvas ROC en test: ¿quién gana antes de jugar?",
       x = "1 - especificidad", y = "Sensibilidad", colour = NULL, caption = CAPTION)
guardar_fig(p_roc_t1, "10_t1_roc_test", width = 7, height = 6)

## ---- fig-11 ----
# --- 11 · Importancia de variables (random forest) ----------------------------
# El random forest favorece a las variables continuas frente a las dummies:
# se interpreta como referencia orientativa.
p_imp_t1 <- ggplot(varImp(m_rf_t1), top = min(15, ncol(train_x))) +
  labs(title = "Importancia de variables (random forest)", caption = CAPTION)
guardar_fig(p_imp_t1, "11_t1_importancia", width = 8, height = 5)
