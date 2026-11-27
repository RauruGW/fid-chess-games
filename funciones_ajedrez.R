# =============================================================================
# funciones_ajedrez.R — Utilidades para trabajar con partidas en PGN / SAN
# =============================================================================

# Modalidad según la regla oficial de Lichess: duración estimada = base + 40 * inc
clasificar_ritmo <- function(base, inc) {
  cut(base + 40 * inc,
      breaks = c(-Inf, 30, 180, 480, 1500, Inf),
      labels = c("UltraBullet", "Bullet", "Blitz", "Rapid", "Classical"),
      right  = FALSE) |>
    as.character() |>
    replace_na("Correspondence")              # TimeControl "-" -> sin base
}

# PGN -> jugadas SAN separadas por espacios (sin comentarios {...}, números de
# jugada, anotaciones ?! ni el resultado final)
limpiar_movetext <- function(x) {
  x |>
    str_remove_all("\\{[^}]*\\}") |>
    str_remove_all("\\d+\\.(\\.\\.)?") |>
    str_remove_all("[?!]+") |>
    str_remove("(1-0|0-1|1/2-1/2|\\*)\\s*$") |>
    str_squish()
}

# Segundos que le quedan a un color tras su última jugada ([%clk h:mm:ss]).
# Los relojes alternan blancas (posiciones impares) y negras (pares).
reloj_final <- function(movetext, color) {
  paridad <- if (color == "Blancas") 1 else 0
  str_match_all(movetext, "%clk (\\d+):(\\d+):(\\d+)") |>
    map_dbl(\(m) {
      s <- as.numeric(m[, 2]) * 3600 + as.numeric(m[, 3]) * 60 + as.numeric(m[, 4])
      last(s[seq_along(s) %% 2 == paridad], default = NA_real_)
    })
}

# Evaluación del motor ([%eval]) tras un ply dado, en peones desde el punto de
# vista de las blancas. Un mate anunciado (#n / #-n) cuenta como ±10.
eval_en_ply <- function(movetext, ply) {
  v <- str_match_all(movetext, "%eval ([^\\]\\s]+)") |>
    map_chr(\(m) if (nrow(m) >= ply) m[ply, 2] else NA_character_)
  if_else(str_starts(v, "#"),
          10 * sign(parse_number(v)),
          pmin(pmax(parse_number(v), -10), 10))
}

# Casilla de destino de una jugada SAN: la última casilla escrita, o g/c en la
# fila 1 (blancas) u 8 (negras) para el enroque
casilla_destino <- function(san, color) {
  fila <- if_else(color == "Blancas", "1", "8")
  case_when(
    str_starts(san, "O-O-O") ~ paste0("c", fila),
    str_starts(san, "O-O")   ~ paste0("g", fila),
    TRUE                     ~ str_extract(san, "[a-h][1-8](?=[^a-h1-8]*$)")
  )
}

# Una fila por jugada (primeros `n_plies` de cada partida) con color y casilla
jugadas_largo <- function(df, n_plies = Inf) {
  df |>
    transmute(id, san = str_split(jugadas_san, " ")) |>
    unnest_longer(san, indices_to = "ply") |>
    filter(ply <= n_plies, san != "") |>
    mutate(color   = if_else(ply %% 2 == 1, "Blancas", "Negras"),
           casilla = casilla_destino(san, color))
}

# "e4" -> columna (a–h) y fila (1–8) como factores, para dibujar el tablero
casilla_a_xy <- function(df) {
  mutate(df,
         columna = factor(str_sub(casilla, 1, 1), levels = letters[1:8]),
         fila    = factor(str_sub(casilla, 2, 2), levels = 1:8))
}