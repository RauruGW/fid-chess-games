# Instalar en caso de no tenerlo
#install.packages("tidyverse")
#install.packages("scales")
#install.packages("patchwork")
#install.packages(c("caret", "glmnet", "rpart", "rattle", "randomForest", "ranger", "ROCR", "cluster"))

library(tidyverse)
library(scales)
library(patchwork)
library(caret)      # aprendizaje supervisado: partición, validación cruzada, ajuste y evaluación
library(glmnet)     # red elástica (tareas 1 y 3)

source("funciones_ajedrez.R")

set.seed(2026)

# --- Rutas -------------------------------------------------------------------
RUTA_RAW       <- "lichess_50k.csv"
RUTA_CLEAN_RDS <- "data/processed/lichess_clean.rds"
RUTA_CLEAN_CSV <- "data/processed/lichess_clean.csv"
DIR_TABLAS     <- "output/tablas"
DIR_FIGURAS    <- "figures"
DIR_MODELOS    <- "output/modelos"

# --- Modelado ------------------------------------------------------------------
SEMILLA <- 2026
# Los modelos entrenados se guardan en output/modelos/. Con REENTRENAR = FALSE se
# reutilizan si ya existen; el informe lo controla con el parámetro `reentrenar`
REENTRENAR <- isTRUE(get0("params", ifnotfound = list())$reentrenar)
dir.create(DIR_MODELOS, recursive = TRUE, showWarnings = FALSE)

# caret ajusta lm, glm y rpart con una fórmula creada dentro de su propia función,
# cuyo entorno guarda copias de los datos, y lm/glm guardan además los datos. Se
# eliminan antes de guardar el modelo para que el .rds ocupe poco (no hacen
# falta para predecir)
aligerar <- function(modelo) {
  fm <- modelo$finalModel
  if (!is.null(fm$terms)) attr(fm$terms, ".Environment") <- baseenv()
  if (inherits(fm$formula, "formula")) environment(fm$formula) <- baseenv()
  if (inherits(fm, "lm")) fm[c("data", "model")] <- NULL
  modelo$finalModel <- fm
  modelo
}

# --- Niveles y colores -------------------------------------------------------
# Modalidades ordenadas de más rápida a más lenta
NIVELES_MODALIDAD <- c("UltraBullet", "Bullet", "Blitz", "Rapid",
                       "Classical", "Correspondence")
NIVELES_GANADOR   <- c("Blancas", "Tablas", "Negras")

COL_GANADOR <- c(Blancas = "#E8E3D5", Tablas = "#9AA5B1", Negras = "#2F3640")
COL_MODALIDAD <- c(UltraBullet = "#7B2D8E", Bullet = "#C0392B", Blitz = "#E67E22",
                   Rapid = "#27AE60", Classical = "#2E86C1", Correspondence = "#566573")

COL_MODELOS <- c("Fórmula Elo" = "grey45", "Regresión logística" = "#2E86C1",
                 "Árbol (Gini)" = "#E67E22", "Árbol (ganancia de información)" = "#D4AC0D",
                 "k-NN" = "#8E44AD", "Random forest" = "#C0392B")

# --- Tema ggplot2 ------------------------------------------------------------
theme_set(
  theme_minimal(base_size = 12) +
    theme(
      plot.title       = element_text(face = "bold"),
      plot.subtitle    = element_text(colour = "grey35"),
      plot.caption     = element_text(colour = "grey50", size = rel(0.75)),
      panel.grid.minor = element_blank(),
      legend.position  = "bottom",
      strip.text       = element_text(face = "bold")
    )
)

CAPTION <- "Fuente: muestra de 50 000 partidas de la base de datos abierta de Lichess (2013–2024)"

# Guarda una figura como PNG en figures/
guardar_fig <- function(plot, nombre, width = 9, height = 5.5) {
  ruta <- file.path(DIR_FIGURAS, paste0(nombre, ".png"))
  ggsave(ruta, plot, width = width, height = height, dpi = 150, bg = "white")
  if (isTRUE(getOption("knitr.in.progress"))) knitr::include_graphics(ruta) else invisible(ruta)
}