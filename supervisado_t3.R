# =============================================================================
# Aprendizaje supervisado · Tarea 3: ¿Qué nivel tienen los jugadores?
# Regresión: predecir el Elo medio de una partida a partir de cómo se ha jugado
# -----------------------------------------------------------------------------
# Entrada : data/processed/lichess_clean.rds
# Salida  : output/tablas/t3_*.csv, figures/18-20_t3_*.png, output/modelos/t3_*.rds
#
# Los marcadores "## ---- nombre ----" dividen el script en bloques que el
# informe carga con knitr::read_chunk().
# Los objetos llevan el sufijo _t3 para no chocar con los de las tareas 1 y 2,
# ya que el informe ejecuta todos los scripts en el mismo entorno.
# =============================================================================

source("config.R")
library(ranger)   # random forest rápido (method = "ranger" en caret)

lichess <- read_rds(RUTA_CLEAN_RDS)

## ---- t3-datos ----
# --- 1 · Variables de la propia partida ----------------------------------------
# Fuera: todo lo que contiene el Elo o se calcula con él (WhiteElo, BlackElo,
# elo_diff, elo_esperado_blancas, elo_tramo), hay_titulado (los títulos dependen
# del nivel del jugador, no de la partida) y las variables de reloj y de motor
# (faltan en la mayoría de partidas).
# Nuevas: proporción de movimientos de cada tipo, a partir de la notación SAN
# ("x" = captura, "+" = jaque, "Q" = dama, minúscula inicial = peón). Se calculan
# partida a partida y no usan el Elo: no filtran información entre train y test.
contar <- function(jugadas, patron) {
  map_int(str_split(jugadas, " "), \(j) sum(str_detect(j, patron)))
}

datos_t3 <- lichess |>
  mutate(
    pct_capturas   = contar(jugadas_san, "x") / n_plies,
    pct_jaques     = contar(jugadas_san, "\\+") / n_plies,
    pct_dama       = contar(jugadas_san, "^Q") / n_plies,
    pct_peon       = contar(jugadas_san, "^[a-h]") / n_plies,
    primera_jugada = fct_lump_n(primera_jugada, 5, other_level = "Otras")
  ) |>
  select(elo_medio, modalidad, tc_base_s, tc_inc_s, tipo_evento, anio,
         ganador, terminacion, n_plies, jaque_mate, enroque_blancas,
         enroque_negras, eco_familia, primera_jugada,
         pct_capturas, pct_jaques, pct_dama, pct_peon) |>
  # factores sin orden y sin niveles vacíos (p. ej. Correspondence, ya filtrada)
  mutate(across(where(is.character), factor),
         across(where(is.factor), \(x) fct_drop(factor(x, ordered = FALSE)))) |>
  as.data.frame()

stopifnot(!anyNA(datos_t3))

## ---- t3-particion ----
# --- 2 · Partición 80 / 20 ---------------------------------------------------------
# Con una variable numérica, createDataPartition() estratifica por cuantiles:
# train y test tienen la misma distribución de niveles
set.seed(SEMILLA)
idx_t3   <- createDataPartition(datos_t3$elo_medio, p = 0.8, list = FALSE)
train_t3 <- datos_t3[idx_t3, ]
test_t3  <- datos_t3[-idx_t3, ]

## ---- t3-control ----
# --- 3 · Validación cruzada de 5 particiones, las mismas para los tres modelos ------
set.seed(SEMILLA)
folds_t3 <- createFolds(train_t3$elo_medio, k = 5, returnTrain = TRUE)

ctrl_t3 <- trainControl(method = "cv", number = 5, index = folds_t3,
                        savePredictions = "final", returnData = FALSE)

# Entrena con caret::train() o carga el modelo de output/modelos si ya existe
ajustar_t3 <- function(nombre, ...) {
  ruta <- file.path(DIR_MODELOS, paste0(nombre, ".rds"))
  if (file.exists(ruta) && !REENTRENAR) return(read_rds(ruta))
  set.seed(SEMILLA)
  modelo <- train(elo_medio ~ ., data = train_t3, metric = "RMSE", trControl = ctrl_t3, ...)
  modelo <- aligerar(modelo)
  write_rds(modelo, ruta, compress = "gz")
  modelo
}

## ---- t3-modelos ----
# --- 4 · Tres modelos de complejidad creciente ----------------------------------------
# Regresión lineal: referencia sencilla e interpretable, sin hiperparámetros
m_lm_t3 <- ajustar_t3("t3_lm", method = "lm")

# Red elástica: regresión lineal penalizada (rejilla por defecto: 3 alpha x 3 lambda)
m_glmnet_t3 <- ajustar_t3("t3_glmnet", method = "glmnet")

# Random forest (ranger): 100 árboles; caret ajusta mtry y la regla de división
m_ranger_t3 <- ajustar_t3("t3_ranger", method = "ranger",
                          num.trees = 100, importance = "impurity")

modelos_t3 <- list("Regresión lineal" = m_lm_t3,
                   "Red elástica"     = m_glmnet_t3,
                   "Random forest"    = m_ranger_t3)

## ---- t3-comparativa-cv ----
# --- 5 · Comparación en validación cruzada --------------------------------------------
cv_t3 <- resamples(modelos_t3)

tabla_cv_t3 <- cv_t3$values |>
  pivot_longer(-Resample, names_to = c("modelo", "metrica"), names_sep = "~") |>
  summarise(media = mean(value), sd = sd(value), .by = c(modelo, metrica)) |>
  pivot_wider(names_from = metrica, values_from = c(media, sd))
write_csv(tabla_cv_t3, file.path(DIR_TABLAS, "t3_comparativa_cv.csv"))

# ¿Son significativas las diferencias de RMSE? Prueba t emparejada por fold
# (diff.resamples), con corrección de Bonferroni por las 3 comparaciones
dif_t3 <- diff(cv_t3, metric = "RMSE")$statistics$RMSE
contrastes_t3 <- imap_dfr(dif_t3, \(t, nombre) tibble(
  comparacion = str_replace(nombre, "\\.diff\\.", " − "),
  diferencia  = unname(t$estimate),
  p_valor     = t$p.value)) |>
  mutate(p_bonferroni = p.adjust(p_valor, method = "bonferroni"))
contrastes_t3

## ---- t3-test ----
# --- 6 · Evaluación en test -------------------------------------------------------
# Referencia: predecir siempre la media del entrenamiento
pred_t3 <- map(modelos_t3, \(m) predict(m, test_t3))

resultados_test_t3 <- bind_rows(
  tibble(modelo = "Media del entrenamiento",
         RMSE = sqrt(mean((mean(train_t3$elo_medio) - test_t3$elo_medio)^2)),
         MAE  = mean(abs(mean(train_t3$elo_medio) - test_t3$elo_medio)),
         Rsquared = NA_real_),
  imap_dfr(pred_t3, \(p, nombre) {
    r <- postResample(p, test_t3$elo_medio)
    tibble(modelo = nombre, RMSE = r[["RMSE"]], MAE = r[["MAE"]], Rsquared = r[["Rsquared"]])
  })
)
write_csv(resultados_test_t3, file.path(DIR_TABLAS, "t3_resultados_test.csv"))
resultados_test_t3

## ---- fig-18 ----
# --- 18 · RMSE en validación cruzada --------------------------------------------------
p_cv_t3 <- cv_t3$values |>
  select(ends_with("~RMSE")) |>
  pivot_longer(everything(), names_to = "modelo", values_to = "RMSE") |>
  mutate(modelo = str_remove(modelo, "~RMSE")) |>
  ggplot(aes(x = RMSE, y = fct_reorder(modelo, RMSE, .desc = TRUE), colour = modelo)) +
  geom_boxplot(outlier.shape = NA, show.legend = FALSE) +
  geom_point(size = 2, alpha = 0.8, show.legend = FALSE) +
  scale_colour_manual(values = c("Regresión lineal" = "#2E86C1", "Red elástica" = "#27AE60",
                                 "Random forest" = "#C0392B")) +
  labs(title = "RMSE en validación cruzada (5 particiones) sobre el entrenamiento",
       subtitle = "Cada punto es una partición; los tres modelos usan las mismas particiones",
       x = "RMSE (puntos de Elo)", y = NULL, caption = CAPTION)
guardar_fig(p_cv_t3, "18_t3_cv", width = 10, height = 4)

## ---- fig-19 ----
# --- 19 · Elo real frente a Elo predicho en test (random forest) ----------------------
p_pred_t3 <- tibble(real = test_t3$elo_medio, predicho = pred_t3[["Random forest"]]) |>
  ggplot(aes(x = real, y = predicho)) +
  geom_point(alpha = 0.08, size = 0.8) +
  geom_abline(colour = "#C0392B", linewidth = 0.9) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "#2E86C1", linewidth = 0.9) +
  coord_equal() +
  labs(title = "Elo medio real frente al predicho en test (random forest)",
       subtitle = "Rojo: predicción perfecta; azul: tendencia de las predicciones",
       x = "Elo medio real", y = "Elo medio predicho", caption = CAPTION)
guardar_fig(p_pred_t3, "19_t3_real_vs_predicho", width = 7, height = 6.5)

## ---- fig-20 ----
# --- 20 · Importancia de variables (random forest) -------------------------------------
# Reducción de la varianza (impureza) en las divisiones que usan cada variable;
# favorece a las variables numéricas frente a las indicadoras 0/1
p_imp_t3 <- ggplot(varImp(m_ranger_t3), top = 10) +
  labs(title = "Importancia de variables para predecir el Elo (random forest)", caption = CAPTION)
guardar_fig(p_imp_t3, "20_t3_importancia", width = 8, height = 5)
