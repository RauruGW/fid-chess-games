# =============================================================================
# Aprendizaje supervisado
# =============================================================================

source("config.R")
library(ROCR)        # prediction(), performance(): curvas ROC, AUC, accuracy por umbral
library(rpart)       # árbol de profundidad 3 para dibujar
library(rattle)      # fancyRpartPlot()

lichess <- read_rds(RUTA_CLEAN_RDS)

## ---- sup-datos ----
# --- Datos del modelo ------------------------------------------------------------
# Objetivo: ¿ganan las blancas? Las tablas cuentan como "No".
# Se descartan las partidas que acaban antes de completar la apertura (10 plies):
# su resultado ya se conoce cuando se sabe qué apertura se ha jugado.
# Variables: nivel (elo_diff, elo_medio), ritmo (modalidad) y apertura (familia
# de apertura: las 15 más jugadas y el resto agrupado en "Otras"). La apertura
# de referencia es la más jugada (la primera del factor)
PLIES_APERTURA <- 10

datos <- lichess |>
  filter(n_plies > PLIES_APERTURA) |>
  transmute(blancas_ganan = factor(if_else(ganador == "Blancas", "Si", "No"), levels = c("Si", "No")),
            elo_diff, elo_medio, modalidad,
            apertura = fct_lump_n(apertura_familia, 15, other_level = "Otras") |>
              fct_infreq() |>
              fct_relevel("Otras", after = Inf))

c(partidas_totales = nrow(lichess), partidas_modelo = nrow(datos))
count(datos, blancas_ganan) |> mutate(pct = n / sum(n))

## ---- sup-particion ----
# --- Partición entrenamiento / test (80 / 20, estratificada) --------------------
set.seed(SEMILLA)
idx_train <- createDataPartition(datos$blancas_ganan, p = 0.8, list = FALSE)[, 1]
train <- datos[idx_train, ]
test  <- datos[-idx_train, ]

tibble(conjunto = c("Entrenamiento", "Test"),
       partidas = c(nrow(train), nrow(test)),
       pct_blancas_ganan = c(mean(train$blancas_ganan == "Si"), mean(test$blancas_ganan == "Si")))

## ---- sup-control ----
# --- Validación cruzada y entrenamiento con caret --------------------------------
# 5 particiones; se optimiza el AUC ("ROC" en caret)
ctrl <- trainControl(method = "cv", number = 5,
                     classProbs = TRUE, summaryFunction = twoClassSummary,
                     savePredictions = "final", returnData = FALSE)

# Entrena un modelo con caret::train() o lo carga de output/modelos si ya existe.
# Se fija la misma semilla antes de cada train() para que todos los modelos usen
# las mismas particiones de validación cruzada y se puedan comparar
entrenar <- function(nombre, datos, metodo, ...) {
  ruta <- file.path(DIR_MODELOS, paste0(nombre, ".rds"))
  if (!REENTRENAR && file.exists(ruta)) return(read_rds(ruta))
  set.seed(SEMILLA)
  modelo <- train(blancas_ganan ~ ., data = datos, method = metodo,
                  trControl = ctrl, metric = "ROC", ...)
  modelo <- aligerar(modelo)
  write_rds(modelo, ruta, compress = "gz")
  modelo
}

# caret ajusta glm y rpart con una fórmula creada dentro de su propia función,
# cuyo entorno guarda copias de los datos, y glm guarda además los datos. Se
# eliminan para que el .rds ocupe poco (no hacen falta para predecir)
aligerar <- function(modelo) {
  fm <- modelo$finalModel
  if (!is.null(fm$terms)) attr(fm$terms, ".Environment") <- baseenv()
  if (inherits(fm$formula, "formula")) environment(fm$formula) <- baseenv()
  if (inherits(fm, "lm")) fm[c("data", "model")] <- NULL
  modelo$finalModel <- fm
  modelo
}

## ---- sup-referencia ----
# --- Modelo de referencia: la fórmula Elo ----------------------------------------
# No se entrena: la puntuación esperada de las blancas se usa como probabilidad
# de que ganen. Cualquier modelo útil debe superarla.
prob_elo <- 1 / (1 + 10^(-test$elo_diff / 400))

## ---- sup-glm ----
# --- Regresión logística, con y sin la apertura -----------------------------------
m_glm     <- entrenar("sup_glm", train, "glm", family = "binomial")
m_glm_sin <- entrenar("sup_glm_sin_apertura", select(train, -apertura), "glm",
                      family = "binomial")

## ---- sup-arbol ----
# --- Árbol de decisión: índice de Gini frente a ganancia de información ---------
# caret ajusta el parámetro de complejidad cp (la poda) por validación cruzada
grid_cp <- expand.grid(cp = c(0.0001, 0.0002, 0.0005, 0.001, 0.002, 0.005, 0.01))
m_gini <- entrenar("sup_arbol_gini", train, "rpart", tuneGrid = grid_cp,
                   parms = list(split = "gini"))
m_info <- entrenar("sup_arbol_informacion", train, "rpart", tuneGrid = grid_cp,
                   parms = list(split = "information"))

cp_arboles <- bind_rows(m_gini$results |> mutate(criterio = "Gini"),
                        m_info$results |> mutate(criterio = "Ganancia de información")) |>
  select(criterio, cp, AUC = ROC)

## ---- sup-knn ----
# --- k vecinos más cercanos (k-NN) -----------------------------------------------
# Como en clase, las variables se normalizan al rango [0, 1] (min-max) para que
# todas pesen lo mismo en la distancia. preProcess = "range" lo calcula dentro
# de cada partición de la validación cruzada. Se ajusta k (número de vecinos)
m_knn <- entrenar("sup_knn", train, "knn", preProcess = "range",
                  tuneGrid = expand.grid(k = c(5, 25, 51, 101, 151, 201, 301)))

## ---- sup-rf ----
# --- Random forest ---------------------------------------------------------------
# 200 árboles; en cada división se elige entre `mtry` variables al azar
m_rf <- entrenar("sup_rf", train, "rf", ntree = 200,
                 tuneGrid = expand.grid(mtry = c(2, 4, 8)))

## ---- sup-modelos ----
modelos <- list(`Regresión logística` = m_glm,
                `Árbol (Gini)` = m_gini,
                `Árbol (ganancia de información)` = m_info,
                `k-NN` = m_knn,
                `Random forest` = m_rf)

# Validación cruzada: hiperparámetros elegidos y AUC medio (± desviación)
resumen_cv <- imap_dfr(modelos, \(m, nombre) {
  tibble(modelo = nombre,
         hiperparametros = if (identical(names(m$bestTune), "parameter")) "—" else
           paste(names(m$bestTune), format(unlist(m$bestTune), scientific = FALSE),
                 sep = " = ", collapse = ", "),
         auc_cv = mean(m$resample$ROC), auc_cv_sd = sd(m$resample$ROC))
}) |>
  arrange(desc(auc_cv))
resumen_cv

## ---- fig-12 ----
# --- 12 · Árbol de decisión de profundidad 3 ---------------------------------------
# El árbol elegido por validación cruzada es demasiado grande para dibujarlo. Se
# ajusta con rpart, como en clase, el mismo árbol (Gini) limitado a profundidad
# 3; con cp = -1 se conservan también las divisiones que cambian la probabilidad
# aunque no cambien la clase mayoritaria
arbol_dibujo <- rpart(blancas_ganan ~ ., data = train, method = "class",
                      control = rpart.control(maxdepth = 3, cp = -1))

ruta_arbol <- file.path(DIR_FIGURAS, "12_sup_arbol.png")
png(ruta_arbol, width = 13, height = 7, units = "in", res = 150, bg = "white")
fancyRpartPlot(arbol_dibujo, sub = "", palettes = c("Greys", "Oranges"),
               main = "Árbol de decisión (Gini) de profundidad 3")
invisible(dev.off())
if (isTRUE(getOption("knitr.in.progress"))) knitr::include_graphics(ruta_arbol)

## ---- fig-13 ----
# --- 13 · Ajuste de hiperparámetros ------------------------------------------------
p_cp <- ggplot(cp_arboles, aes(x = cp, y = AUC, colour = criterio)) +
  geom_line(linewidth = 0.9) + geom_point(size = 2) +
  scale_x_log10(labels = \(x) format(x, scientific = FALSE, drop0trailing = TRUE)) +
  scale_colour_manual(values = c("Gini" = "#E67E22", "Ganancia de información" = "#D4AC0D")) +
  labs(title = "Árbol: AUC según la poda",
       subtitle = "cp pequeño = árbol grande; cp grande = árbol muy podado",
       x = "cp (escala log)", y = "AUC (validación cruzada)", colour = NULL)

p_k <- ggplot(m_knn$results, aes(x = k, y = ROC)) +
  geom_line(colour = "#8E44AD", linewidth = 0.9) + geom_point(colour = "#8E44AD", size = 2) +
  labs(title = "k-NN: AUC según el número de vecinos",
       subtitle = "Con pocos vecinos la predicción es muy ruidosa",
       x = "k (vecinos)", y = "AUC (validación cruzada)")

p_mtry <- ggplot(m_rf$results, aes(x = mtry, y = ROC)) +
  geom_line(colour = "#C0392B", linewidth = 0.9) + geom_point(colour = "#C0392B", size = 2) +
  scale_x_continuous(breaks = m_rf$results$mtry) +
  labs(title = "Random forest: AUC según mtry",
       subtitle = "Variables candidatas en cada división",
       x = "mtry", y = "AUC (validación cruzada)")

guardar_fig(p_cp | p_k | p_mtry, "13_sup_hiperparametros", width = 15, height = 5)

## ---- fig-14 ----
# --- 14 · Comparación de modelos en validación cruzada ---------------------------
cv_auc <- imap_dfr(modelos, \(m, nombre) tibble(modelo = nombre, AUC = m$resample$ROC))

p_cv <- ggplot(cv_auc, aes(x = AUC, y = fct_reorder(modelo, AUC), colour = modelo)) +
  geom_boxplot(outlier.shape = NA, show.legend = FALSE) +
  geom_point(size = 2, alpha = 0.8, show.legend = FALSE) +
  scale_colour_manual(values = COL_MODELOS) +
  labs(title = "AUC en validación cruzada (5 particiones) sobre el entrenamiento",
       subtitle = "Cada punto es una partición; todos los modelos usan las mismas particiones",
       x = "AUC", y = NULL)

guardar_fig(p_cv, "14_sup_cv", width = 10, height = 4.5)

## ---- sup-test ----
# --- Evaluación final en test con ROCR -------------------------------------------
# Probabilidad de que ganen las blancas según cada modelo
probs <- map(modelos, \(m) predict(m, newdata = test, type = "prob")[, "Si"])
probs[["Fórmula Elo"]] <- prob_elo
prob_sin_apertura <- predict(m_glm_sin, newdata = test, type = "prob")[, "Si"]

etiquetas <- as.integer(test$blancas_ganan == "Si")    # 1 = ganan las blancas

# Como en clase: prediction() -> performance(): curva ROC (tpr frente a fpr) y AUC
preds_rocr <- map(probs, \(p) prediction(p, etiquetas))
auc_rocr   <- map_dbl(preds_rocr, \(pr) performance(pr, "auc")@y.values[[1]])

# Matriz de confusión con el umbral 0,5 (caret::confusionMatrix)
matriz <- function(p) {
  confusionMatrix(factor(if_else(p >= 0.5, "Si", "No"), levels = c("Si", "No")),
                  test$blancas_ganan, positive = "Si")
}

metricas_test <- imap_dfr(probs, \(p, nombre) {
  cm <- matriz(p)
  tibble(modelo = nombre, auc = auc_rocr[[nombre]],
         accuracy = cm$overall[["Accuracy"]], kappa = cm$overall[["Kappa"]],
         sensibilidad = cm$byClass[["Sensitivity"]], especificidad = cm$byClass[["Specificity"]])
}) |>
  arrange(desc(auc))
write_csv(metricas_test, file.path(DIR_TABLAS, "sup_metricas_test.csv"))
metricas_test

mejor <- metricas_test$modelo[metricas_test$modelo != "Fórmula Elo"][1]
cm_mejor <- matriz(probs[[mejor]])
cm_mejor$table

## ---- sup-aporte ----
# --- ¿Cuánto aporta la apertura? --------------------------------------------------
# Diferencia de AUC entre dos modelos sobre las mismas partidas de test, con un
# intervalo de confianza del 95 % por bootstrap (500 remuestreos del test)
auc_de <- \(p, y) performance(prediction(p, y), "auc")@y.values[[1]]
dif_auc_boot <- function(p1, p2, B = 500) {
  set.seed(SEMILLA)
  difs <- replicate(B, {
    i <- sample(length(etiquetas), replace = TRUE)
    auc_de(p1[i], etiquetas[i]) - auc_de(p2[i], etiquetas[i])
  })
  tibble(diferencia = auc_de(p1, etiquetas) - auc_de(p2, etiquetas),
         ic_inf = quantile(difs, 0.025), ic_sup = quantile(difs, 0.975))
}

aporte <- bind_rows(
  dif_auc_boot(probs[["Regresión logística"]], prob_sin_apertura) |>
    mutate(comparacion = "Logística con apertura − logística sin apertura"),
  dif_auc_boot(probs[["Regresión logística"]], prob_elo) |>
    mutate(comparacion = "Logística con apertura − fórmula Elo")
) |>
  relocate(comparacion)
aporte

## ---- fig-15 ----
# --- 15 · Curvas ROC en test (ROCR) -----------------------------------------------
curvas_roc <- imap_dfr(preds_rocr, \(pr, nombre) {
  perf <- performance(pr, "tpr", "fpr")
  tibble(modelo = nombre, fpr = perf@x.values[[1]], tpr = perf@y.values[[1]])
}) |>
  mutate(modelo = factor(modelo, levels = metricas_test$modelo))

etiquetas_auc <- metricas_test |>
  mutate(modelo = factor(modelo, levels = modelo),
         etiqueta = paste0(modelo, ": AUC = ", number(auc, 0.001)),
         y = 0.04 + 0.065 * (n() - row_number()))

p_roc <- ggplot(curvas_roc, aes(x = fpr, y = tpr, colour = modelo)) +
  geom_abline(colour = "grey60", linetype = "dotted") +
  geom_path(linewidth = 0.8) +
  geom_text(data = etiquetas_auc, aes(x = 0.99, y = y, label = etiqueta),
            hjust = 1, size = 3.4, show.legend = FALSE) +
  scale_colour_manual(values = COL_MODELOS) +
  coord_equal() +
  labs(title = "Curvas ROC sobre el conjunto de test",
       subtitle = "Diagonal punteada: clasificador aleatorio (AUC = 0,5)",
       x = "Tasa de falsos positivos (fpr = 1 − especificidad)",
       y = "Tasa de verdaderos positivos (tpr = sensibilidad)", colour = NULL) +
  theme(legend.position = "right")

guardar_fig(p_roc, "15_sup_roc", width = 10, height = 7)

## ---- fig-16 ----
# --- 16 · Accuracy según el umbral de decisión (ROCR) ------------------------------
# performance(pred, "acc") da la accuracy para cada posible umbral de corte
acc_umbral <- imap_dfr(preds_rocr[c(mejor, "Fórmula Elo")], \(pr, nombre) {
  perf <- performance(pr, "acc")
  tibble(modelo = nombre, umbral = perf@x.values[[1]], accuracy = perf@y.values[[1]])
}) |>
  filter(is.finite(umbral), between(umbral, 0.05, 0.95))

mejor_umbral <- acc_umbral |> slice_max(accuracy, n = 1, by = modelo, with_ties = FALSE)

p_umbral <- ggplot(acc_umbral, aes(x = umbral, y = accuracy, colour = modelo)) +
  geom_hline(yintercept = mean(etiquetas), colour = "grey60", linetype = "dashed") +
  geom_vline(xintercept = 0.5, colour = "grey80") +
  geom_line(linewidth = 0.8) +
  geom_point(data = mejor_umbral, size = 3) +
  annotate("text", x = 0.06, y = mean(etiquetas) + 0.006, hjust = 0, size = 3.2, colour = "grey40",
           label = "Predecir siempre la misma clase") +
  scale_colour_manual(values = COL_MODELOS) +
  scale_y_continuous(labels = percent) +
  labs(title = "Accuracy en test según el umbral de decisión",
       subtitle = "Se predice que ganan las blancas si la probabilidad supera el umbral; el punto marca el mejor umbral",
       x = "Umbral", y = "Accuracy", colour = NULL)

guardar_fig(p_umbral, "16_sup_umbral", width = 10, height = 5.5)

## ---- fig-17 ----
# --- 17 · Efecto de cada apertura en la regresión logística -----------------------
# Odds ratio de que ganen las blancas con cada apertura respecto a la de
# referencia (la más jugada), a igualdad de Elo y modalidad, con su IC 95 %.
# caret modela la probabilidad de la 2.ª clase ("No"): se cambia el signo
coefs_glm    <- summary(m_glm$finalModel)$coefficients
ref_apertura <- levels(train$apertura)[1]

efecto_aperturas <- coefs_glm |>
  as_tibble(rownames = "termino") |>
  filter(str_detect(termino, "^`?apertura")) |>
  transmute(apertura = termino |> str_remove_all("`") |> str_remove("^apertura"),
            or     = exp(-Estimate),
            ic_inf = exp(-Estimate - 1.96 * `Std. Error`),
            ic_sup = exp(-Estimate + 1.96 * `Std. Error`),
            significativa = `Pr(>|z|)` < 0.05)

p_aperturas <- ggplot(efecto_aperturas, aes(x = or, y = fct_reorder(apertura, or), colour = significativa)) +
  geom_vline(xintercept = 1, colour = "grey50") +
  geom_linerange(aes(xmin = ic_inf, xmax = ic_sup), linewidth = 0.8) +
  geom_point(size = 2.5) +
  scale_colour_manual(values = c(`TRUE` = "#C0392B", `FALSE` = "grey55"),
                      labels = c(`TRUE` = "p < 0,05", `FALSE` = "No significativa")) +
  scale_x_log10(breaks = seq(0.8, 1.6, 0.1)) +
  labs(title = "Efecto de la apertura en la regresión logística, a igualdad de Elo y modalidad",
       subtitle = paste0("Odds ratio de que ganen las blancas respecto a la ", ref_apertura,
                         " (IC 95 %); > 1 favorece a las blancas"),
       x = "Odds ratio (escala log)", y = NULL, colour = NULL)

guardar_fig(p_aperturas, "17_sup_efecto_aperturas", width = 10, height = 6)
