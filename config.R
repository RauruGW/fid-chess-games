# Instalar en caso de no tenerlo
#install.packages("tidyverse")
#install.packages("scales")
#install.packages("patchwork")

library(tidyverse)
library(scales)
library(patchwork)

source("funciones_ajedrez.R")

set.seed(2026)

# --- Rutas -------------------------------------------------------------------
RUTA_RAW       <- "lichess_50k.csv"
RUTA_CLEAN_RDS <- "data/processed/lichess_clean.rds"
RUTA_CLEAN_CSV <- "data/processed/lichess_clean.csv"
DIR_TABLAS     <- "output/tablas"
DIR_FIGURAS   <- "figures"

# --- Niveles y colores -------------------------------------------------------
# Modalidades ordenadas de más rápida a más lenta
NIVELES_MODALIDAD <- c("UltraBullet", "Bullet", "Blitz", "Rapid",
                       "Classical", "Correspondence")
NIVELES_GANADOR   <- c("Blancas", "Tablas", "Negras")

COL_GANADOR <- c(Blancas = "#E8E3D5", Tablas = "#9AA5B1", Negras = "#2F3640")
COL_MODALIDAD <- c(UltraBullet = "#7B2D8E", Bullet = "#C0392B", Blitz = "#E67E22",
                   Rapid = "#27AE60", Classical = "#2E86C1", Correspondence = "#566573")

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