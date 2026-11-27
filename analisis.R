# =============================================================================
# Análisis exploratorio y visualización
# -----------------------------------------------------------------------------
# Entrada : data/processed/lichess_clean.rds y tablas del preprocesamiento
# Salida  : figures
#
# Los marcadores "## ---- nombre ----" dividen el script en bloques que el
# informe carga con knitr::read_chunk(): cada figura aparece junto a su código.
# =============================================================================

source("config.R")

lichess   <- read_rds(RUTA_CLEAN_RDS)

# Puntuación media de las blancas (con su error estándar) por tramos de `x`
puntos_por_tramo <- function(df, x, ancho) {
  df |>
    mutate(tramo = cut_width({{ x }}, ancho, center = 0)) |>
    summarise(x = mean({{ x }}), n = n(), se = sd(puntos_blancas) / sqrt(n()),
              puntos = mean(puntos_blancas), .by = tramo)
}

# --- Tabla resumen por modalidad ---------------------------------------------
resumen_modalidad <- lichess |>
  summarise(
    partidas       = n(),
    elo_medio      = mean(elo_medio),
    pct_blancas    = mean(ganador == "Blancas"),
    pct_tablas     = mean(ganador == "Tablas"),
    pct_negras     = mean(ganador == "Negras"),
    plies_mediana  = median(n_plies),
    pct_por_tiempo = mean(terminacion == "Por tiempo"),
    pct_jaque_mate = mean(jaque_mate),
    .by = modalidad
  ) |>
  arrange(modalidad)
write_csv(resumen_modalidad, file.path(DIR_TABLAS, "resumen_por_modalidad.csv"))


## ---- fig-01 ----
# --- 01 · Partidas y resultado por modalidad ---------------------------------
p_mod <- lichess |>
  count(modalidad) |>
  ggplot(aes(x = modalidad, y = n, fill = modalidad)) +
  geom_col(width = 0.7, show.legend = FALSE) +
  geom_text(aes(label = comma(n)), vjust = -0.4, size = 3.5) +
  scale_fill_manual(values = COL_MODALIDAD) +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, .1))) +
  labs(title = "Partidas por modalidad", x = NULL, y = "Partidas")

# Barras agrupadas (no apiladas) para que las tablas (< 5 %) se lean
p_res <- lichess |>
  count(modalidad, ganador) |>
  mutate(p = n / sum(n), .by = modalidad) |>
  ggplot(aes(x = modalidad, y = p, fill = ganador)) +
  geom_col(width = 0.8, position = position_dodge(width = 0.85),
           colour = "grey30", linewidth = 0.2) +
  geom_text(aes(label = percent(p, accuracy = 1)),
            position = position_dodge(width = 0.85), vjust = -0.4, size = 3) +
  scale_fill_manual(values = COL_GANADOR) +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, .08))) +
  labs(title = "Resultado por modalidad",
       subtitle = "Las blancas ganan ≈50 %, las negras ≈46 %; tablas < 5 %",
       x = NULL, y = NULL, fill = NULL)

guardar_fig(p_mod | p_res, "01_modalidad_y_resultado", width = 13, height = 5)

## ---- fig-02 ----
# --- 02 · Distribución del Elo -----------------------------------------------

p_elo_mod <- ggplot(lichess, aes(x = elo_medio, y = fct_rev(modalidad), fill = modalidad)) +
  geom_violin(alpha = 0.7, show.legend = FALSE, scale = "width") +
  geom_boxplot(width = 0.15, outlier.shape = NA, fill = "white") +
  scale_fill_manual(values = COL_MODALIDAD) +
  labs(title = "Elo medio de la partida por modalidad", x = "Elo medio", y = NULL)

guardar_fig(p_elo_mod, "02_distribucion_elo", width = 13, height = 5)

## ---- fig-03 ----
# --- 03 · Diferencia de Elo: resultado observado vs esperado -----------------
p_elo_pred <- lichess |>
  filter(between(elo_diff, -600, 600)) |>
  puntos_por_tramo(elo_diff, ancho = 50) |>
  ggplot(aes(x = x, y = puntos)) +
  stat_function(fun = \(x) 1 / (1 + 10^(-x / 400)), aes(linetype = "Esperado (fórmula Elo)"),
                colour = "grey40", linewidth = 0.9) +
  geom_ribbon(aes(ymin = puntos - 1.96 * se, ymax = puntos + 1.96 * se),
              fill = "#E67E22", alpha = 0.25) +
  geom_line(aes(linetype = "Observado"), colour = "#E67E22", linewidth = 1) +
  geom_point(aes(size = n), colour = "#E67E22") +
  geom_hline(yintercept = 0.5, colour = "grey70") +
  geom_vline(xintercept = 0, colour = "grey70") +
  scale_size_area(max_size = 4, labels = comma) +
  scale_linetype_manual(values = c("Esperado (fórmula Elo)" = "dashed", "Observado" = "solid")) +
  scale_y_continuous(labels = percent, limits = c(0, 1)) +
  labs(title = "Puntuación de las blancas según la diferencia de Elo",
       subtitle = "El resultado observado sigue la curva teórica de Elo, aunque los favoritos rinden algo menos de lo esperado en los extremos (IC 95 %)",
       x = "Elo blancas − Elo negras", y = "Puntuación media de las blancas",
       linetype = NULL, size = "Partidas")

guardar_fig(p_elo_pred, "03_elo_diff_vs_resultado", width = 10, height = 6)

## ---- fig-04 ----
# --- 04 · Tasa de tablas según nivel -----------------------------------------
# Classical se excluye: muy pocas partidas por tramo
p_tablas <- lichess |>
  filter(modalidad %in% c("Bullet", "Blitz", "Rapid")) |>
  summarise(tablas = mean(ganador == "Tablas"), n = n(), .by = c(modalidad, elo_tramo)) |>
  filter(n >= 100) |>
  mutate(se = sqrt(tablas * (1 - tablas) / n)) |>   # error estándar binomial
  ggplot(aes(x = elo_tramo, y = tablas, colour = modalidad, fill = modalidad, group = modalidad)) +
  geom_ribbon(aes(ymin = pmax(tablas - 1.96 * se, 0), ymax = tablas + 1.96 * se),
              alpha = 0.12, colour = NA) +
  geom_line(linewidth = 1) +
  geom_point(aes(size = n)) +
  scale_colour_manual(values = COL_MODALIDAD, aesthetics = c("colour", "fill")) +
  scale_size_area(max_size = 5, labels = comma) +
  scale_y_continuous(labels = percent) +
  labs(title = "Las tablas tienden a aumentar con el nivel de juego",
       subtitle = "% de tablas por tramo de Elo medio con IC 95 % (tramos con ≥ 100 partidas; Classical excluido por tamaño)",
       x = "Tramo de Elo medio", y = "% tablas", colour = NULL, fill = NULL, size = "Partidas")

guardar_fig(p_tablas, "04_tablas_por_nivel", width = 10, height = 6)

## ---- fig-05 ----
# --- 05 · Cómo termina una partida -------------------------------------------
COL_FINAL <- c("Jaque mate" = "#C0392B", "Abandono" = "#E67E22",
               "Pérdida por tiempo" = "#2E86C1", "Tablas" = "#9AA5B1")

lichess_final <- lichess |>
  mutate(final = case_when(terminacion == "Por tiempo" ~ "Pérdida por tiempo",
                           jaque_mate                  ~ "Jaque mate",
                           ganador == "Tablas"         ~ "Tablas",
                           TRUE                        ~ "Abandono") |>
           factor(levels = names(COL_FINAL)))

barras_final <- function(grupo, titulo) {
  lichess_final |>
    count({{ grupo }}, final) |>
    mutate(p = n / sum(n), .by = {{ grupo }}) |>
    ggplot(aes(x = {{ grupo }}, y = p, fill = final)) +
    geom_col(width = 0.7) +
    scale_fill_manual(values = COL_FINAL) +
    scale_y_continuous(labels = percent, expand = c(0, 0)) +
    labs(title = titulo, x = NULL, y = NULL, fill = NULL)
}

p_final <- (barras_final(modalidad, "Por modalidad") |
              barras_final(elo_tramo, "Por tramo de Elo medio")) +
  plot_layout(guides = "collect") +
  plot_annotation(title = "¿Cómo termina una partida?",
                  subtitle = "Cuanto más rápido el ritmo, más partidas se deciden por el reloj; cuanto mayor el nivel, menos jaques mate")

guardar_fig(p_final, "05_tipo_de_final", width = 13, height = 5.5)

## ---- fig-06 ----
# --- 06 · Longitud de las partidas -------------------------------------------
# UltraBullet se excluye: apenas tiene tablas (3 partidas)
p_plies <- lichess |>
  filter(modalidad != "UltraBullet") |>
  ggplot(aes(x = modalidad, y = n_plies, fill = ganador)) +
  geom_boxplot(outlier.alpha = 0.15, outlier.size = 0.6, width = 0.7) +
  scale_fill_manual(values = COL_GANADOR) +
  coord_cartesian(ylim = c(0, 220)) +
  labs(title = "Longitud de las partidas por resultado",
       subtitle = "Las tablas duran casi el doble de medios movimientos (plies) en todas las modalidades",
       x = NULL, y = "Plies", fill = NULL)

guardar_fig(p_plies, "06_longitud_partidas", width = 10, height = 5.5)


## ---- fig-07 ----
# --- 07 · Las 15 familias de aperturas más jugadas ---------------------------
top_aperturas <- lichess |>
  filter(apertura_familia != "Desconocida") |>
  summarise(n = n(), se = sd(puntos_blancas) / sqrt(n()),
            puntos_blancas = mean(puntos_blancas), .by = apertura_familia) |>
  slice_max(n, n = 15)
write_csv(top_aperturas, file.path(DIR_TABLAS, "top15_aperturas.csv"))

p_ap_n <- ggplot(top_aperturas, aes(x = n, y = fct_reorder(apertura_familia, n))) +
  geom_col(fill = "#566573", width = 0.7) +
  scale_x_continuous(labels = comma, expand = expansion(mult = c(0, .05))) +
  labs(title = "Frecuencia", x = "Partidas", y = NULL)

p_aperturas <- (p_ap_n ) + plot_annotation(title = "Las 15 familias de aperturas más jugadas")

guardar_fig(p_aperturas, "07_aperturas", width = 13, height = 6)

## ---- fig-08 ----
# --- 08 · Primera jugada según el nivel --------------------------------------
p_primera <- lichess |>
  mutate(primera = fct_lump_n(primera_jugada, 5, other_level = "Otras")) |>
  count(elo_tramo, primera) |>
  mutate(p = n / sum(n), .by = elo_tramo) |>
  ggplot(aes(x = elo_tramo, y = p, fill = fct_reorder(primera, -p))) +
  geom_col(width = 0.75) +
  scale_fill_brewer(palette = "Set2") +
  scale_y_continuous(labels = percent, expand = c(0, 0)) +
  labs(title = "Primera jugada de las blancas por tramo de Elo",
       subtitle = "1.e4 domina en niveles bajos; 1.d4, 1.Nf3 y 1.c4 ganan peso con el nivel",
       x = "Tramo de Elo medio", y = NULL, fill = "1.ª jugada")

guardar_fig(p_primera, "08_primera_jugada", width = 10, height = 6)

## ---- eda-tablero ----
# Fondo de tablero: una capa por color de casilla (a1 es oscura). Con `fill`
# constante por capa el fondo se replica bien en cada faceta
tablero <- expand_grid(columna = factor(letters[1:8]), fila = factor(1:8)) |>
  mutate(oscura = (as.integer(columna) + as.integer(fila)) %% 2 == 0)

capa_tablero <- function() {
  list(
    geom_tile(data = filter(tablero, !oscura), aes(x = columna, y = fila),
              fill = "#F0D9B5", inherit.aes = FALSE),
    geom_tile(data = filter(tablero, oscura), aes(x = columna, y = fila),
              fill = "#B58863", inherit.aes = FALSE),
    coord_fixed(),
    scale_x_discrete(drop = FALSE, expand = c(0, 0)),
    scale_y_discrete(drop = FALSE, expand = c(0, 0)),
    theme(panel.grid = element_blank(), axis.title = element_blank(),
          axis.text = element_text(face = "bold", colour = "grey30"),
          panel.border = element_rect(colour = "grey30", fill = NA, linewidth = 0.6),
          legend.position = "right", legend.key.height = unit(1.2, "cm"))
  )
}

# Casillas a las que llega cada bando en sus 5 primeras jugadas (10 plies),
# una vez por partida
apertura_largo <- jugadas_largo(lichess, n_plies = 10) |>
  distinct(id, color, casilla)

## ---- fig-09 ----
# --- 09 · Huella de las 6 aperturas más jugadas ------------------------------
top6 <- top_aperturas |> slice_max(n, n = 6) |> select(apertura_familia, n)

p_huella <- apertura_largo |>
  distinct(id, casilla) |>                                   # ambos bandos juntos
  inner_join(select(lichess, id, apertura_familia), by = "id") |>
  inner_join(top6, by = "apertura_familia") |>
  count(apertura_familia, n_partidas = n, casilla, name = "veces") |>
  mutate(p = veces / n_partidas,
         panel = fct_reorder(paste0(apertura_familia, " (n = ", comma(n_partidas), ")"),
                             -n_partidas)) |>
  filter(p >= 0.10) |>       # solo casillas típicas; el resto deja ver el tablero
  casilla_a_xy() |>
  ggplot(aes(x = columna, y = fila)) +
  capa_tablero() +
  geom_tile(aes(fill = p), colour = "white", linewidth = 0.3) +
  geom_text(data = \(d) filter(d, p >= 0.4), aes(label = percent(p, accuracy = 1)),
            size = 2.4, colour = "white", fontface = "bold") +
  facet_wrap(~ panel, nrow = 2) +
  scale_fill_viridis_c(option = "rocket", direction = -1, end = 0.9,
                       labels = percent, limits = c(0, 1)) +
  labs(title = "La huella de cada apertura en el tablero",
       subtitle = "% de partidas en las que alguna pieza (de cualquier bando) llega a la casilla en las 5 primeras jugadas de cada bando (se muestran las ≥ 10 %)",
       fill = "% partidas")

guardar_fig(p_huella, "09_huella_aperturas", width = 12, height = 8.5)


