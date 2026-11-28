# =============================================================================
# Aprendizaje no supervisado: agrupación de aperturas por su huella en el tablero
# =============================================================================

source("config.R")
library(cluster)     # silhouette()

lichess <- read_rds(RUTA_CLEAN_RDS)

## ---- ns-datos ----
# --- Matriz de huellas: una fila por familia de apertura -------------------------
# Para cada familia con al menos MIN_PARTIDAS partidas, proporción de partidas en
# que cada bando llega a cada casilla en los 10 primeros plies (b_e4 = blancas a
# e4, n_c5 = negras a c5). Todas las variables son proporciones entre 0 y 1, en
# la misma escala, así que no hace falta normalizarlas
MIN_PARTIDAS <- 100

huella_ap <- lichess |>
  filter(apertura_familia != "Desconocida") |>
  select(id, apertura_familia) |>
  inner_join(huella_casillas(lichess, n_plies = 10), by = "id") |>
  summarise(partidas = n(), across(matches("^[bn]_[a-h][1-8]$"), mean),
            .by = apertura_familia) |>
  filter(partidas >= MIN_PARTIDAS) |>
  arrange(desc(partidas))

X <- huella_ap |> select(-partidas) |> column_to_rownames("apertura_familia")
dim(X)

## ---- ns-eleccion-k ----
# --- Elección del número de grupos -----------------------------------------------
# k-means para k = 2..15: suma de cuadrados intra-grupo (método del codo) y
# silueta media (de −1 a 1: cuánto mejor encaja cada apertura en su grupo que
# en el grupo vecino)
distancias <- dist(X)
eleccion_k <- map_dfr(2:15, \(k) {
  set.seed(SEMILLA)
  km <- kmeans(X, centers = k, nstart = 50)
  tibble(k, intra = km$tot.withinss,
         silueta = mean(silhouette(km$cluster, distancias)[, "sil_width"]))
})

K <- eleccion_k$k[which.max(eleccion_k$silueta)]
K

## ---- fig-21 ----
# --- 21 · Codo y silueta ----------------------------------------------------------
grafico_k <- function(y, titulo, eje_y) {
  ggplot(eleccion_k, aes(k, {{ y }})) +
    geom_line(colour = "#566573") + geom_point(colour = "#566573", size = 2) +
    geom_point(data = \(d) filter(d, k == K), colour = "#C0392B", size = 4) +
    scale_x_continuous(breaks = 2:15) +
    labs(title = titulo, x = "Número de grupos (k)", y = eje_y)
}

guardar_fig((grafico_k(intra, "Método del codo", "Suma de cuadrados intra-grupo") |
               grafico_k(silueta, "Silueta media", "Silueta media")) +
              plot_annotation(title = paste0("Elección de k: la silueta es máxima con k = ", K)),
            "21_ns_eleccion_k", width = 12, height = 4.5)

## ---- ns-kmeans ----
# --- k-means con k = K -----------------------------------------------------------
set.seed(SEMILLA)
km <- kmeans(X, centers = K, nstart = 50)

# Para interpretar los grupos (no se usan para agruparlos): letra ECO y primera
# jugada más frecuentes de cada familia, puntuación de las blancas y Elo medio
info_ap <- lichess |>
  filter(apertura_familia %in% huella_ap$apertura_familia) |>
  summarise(eco_familia    = names(which.max(table(eco_familia))),
            primera_jugada = names(which.max(table(primera_jugada))),
            puntos_blancas = mean(puntos_blancas),
            elo_medio      = mean(elo_medio),
            .by = apertura_familia)

# Cada grupo se nombra con su apertura más jugada
grupos_ap <- huella_ap |>
  select(apertura_familia, partidas) |>
  mutate(cluster = km$cluster) |>
  left_join(info_ap, by = "apertura_familia") |>
  mutate(grupo = paste0("G", cluster, " · ", apertura_familia[which.max(partidas)]),
         .by = cluster) |>
  mutate(grupo = fct_reorder(grupo, cluster))
write_csv(grupos_ap, file.path(DIR_TABLAS, "ns_grupos_aperturas.csv"))

resumen_grupos <- grupos_ap |>
  summarise(familias = n(),
            puntos_blancas = weighted.mean(puntos_blancas, partidas),
            elo_medio = weighted.mean(elo_medio, partidas),
            primera = paste(sort(unique(primera_jugada)), collapse = ", "),
            eco = paste(sort(unique(eco_familia)), collapse = ", "),
            aperturas = paste(apertura_familia, collapse = "; "),
            partidas = sum(partidas),
            .by = grupo) |>
  arrange(grupo)

# Un color por grupo
COL_GRUPOS <- c("#1F77B4", "#D62728", "#2CA02C", "#FF7F0E", "#9467BD", "#8C564B",
                "#E377C2", "#17BECF", "#7F7F7F", "#BCBD22", "#393B79", "#AD494A") |>
  head(K) |>
  set_names(levels(grupos_ap$grupo))

## ---- fig-22 ----
# --- 22 · Huella media de cada grupo -------------------------------------------------
# Proporción media (ponderada por partidas) de partidas en que cada bando llega a
# cada casilla, para las aperturas de cada grupo
p_huella_grupos <- huella_ap |>
  mutate(grupo = grupos_ap$grupo) |>
  pivot_longer(matches("^[bn]_"), names_to = c("bando", "casilla"), names_sep = "_",
               values_to = "p") |>
  summarise(p = weighted.mean(p, partidas), .by = c(grupo, bando, casilla)) |>
  filter(p >= 0.10) |>
  mutate(panel = fct_reorder(paste0(grupo, "\n", if_else(bando == "b", "blancas", "negras")),
                             as.integer(grupo) + (bando == "n") / 2)) |>
  casilla_a_xy() |>
  ggplot(aes(x = columna, y = fila)) +
  capa_tablero() +
  geom_tile(aes(fill = p), colour = "white", linewidth = 0.3) +
  geom_text(data = \(d) filter(d, p >= 0.5), aes(label = percent(p, accuracy = 1)),
            size = 2.2, colour = "white", fontface = "bold") +
  facet_wrap(~ panel, ncol = 6) +
  scale_fill_viridis_c(option = "rocket", direction = -1, end = 0.9,
                       labels = percent, limits = c(0, 1)) +
  labs(title = "Huella media de cada grupo de aperturas",
       subtitle = "% de partidas en que cada bando llega a la casilla en sus 5 primeras jugadas (se muestran las ≥ 10 %)",
       fill = "% partidas")

guardar_fig(p_huella_grupos, "22_ns_huella_grupos", width = 14, height = 2.6 * ceiling(2 * K / 6) + 1.5)

## ---- fig-23 ----
# --- 23 · Mapa de las aperturas (PCA, solo para visualizar) -----------------------
# Las 126 dimensiones no se pueden dibujar: se proyectan en las dos primeras
# componentes principales, que resumen las mayores diferencias entre aperturas
pca <- prcomp(X)
var_pc <- pca$sdev^2 / sum(pca$sdev^2)

mapa <- as_tibble(pca$x[, 1:2], rownames = "apertura_familia") |>
  left_join(grupos_ap, by = "apertura_familia")

p_mapa <- ggplot(mapa, aes(PC1, PC2, colour = grupo)) +
  geom_hline(yintercept = 0, colour = "grey85") + geom_vline(xintercept = 0, colour = "grey85") +
  geom_point(aes(size = partidas), alpha = 0.8) +
  geom_text(data = \(d) slice_max(d, partidas, n = 2, by = grupo),
            aes(label = apertura_familia), size = 3.2, vjust = -1.2,
            check_overlap = TRUE, show.legend = FALSE) +
  scale_size_area(max_size = 9, labels = comma) +
  scale_colour_manual(values = COL_GRUPOS) +
  scale_x_continuous(expand = expansion(mult = 0.1)) +
  labs(title = "Mapa de las familias de aperturas según su huella en el tablero",
       subtitle = sprintf("Dos primeras componentes principales (%s y %s de la varianza); color = grupo de k-means",
                          percent(var_pc[1], 1), percent(var_pc[2], 1)),
       x = "PC1", y = "PC2", colour = "Grupo", size = "Partidas") +
  guides(colour = guide_legend(ncol = 2), size = guide_legend(ncol = 1))

guardar_fig(p_mapa, "23_ns_mapa_aperturas", width = 12, height = 8)

## ---- ns-jerarquico ----
# --- Validación con clustering jerárquico (Ward) ------------------------------------
# Mismas distancias, método distinto: ¿salen los mismos grupos al cortar en K?
hc <- hclust(distancias, method = "ward.D2")
acuerdo <- table(`k-means` = km$cluster, `Jerárquico` = cutree(hc, K))
acuerdo

# % de aperturas en el grupo jerárquico mayoritario de su grupo de k-means
pct_acuerdo <- sum(apply(acuerdo, 1, max)) / sum(acuerdo)
pct_acuerdo

## ---- fig-24 ----
# --- 24 · Dendrograma ------------------------------------------------------------------
ruta_dendro <- file.path(DIR_FIGURAS, "24_ns_dendrograma.png")
png(ruta_dendro, width = 13, height = 6.5, units = "in", res = 150, bg = "white")
par(mar = c(1, 4, 3, 1))
plot(hc, hang = -1, cex = 0.6, main = "Clustering jerárquico (Ward) de las familias de aperturas",
     xlab = "", sub = "", ylab = "Distancia")
rect.hclust(hc, k = K, border = "#C0392B")
invisible(dev.off())
if (isTRUE(getOption("knitr.in.progress"))) knitr::include_graphics(ruta_dendro)
