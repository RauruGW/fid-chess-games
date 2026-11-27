source("config.R")

# Carga de datos en bruto. Se usa "na" para definir los posibles valores nulos y "col_types" para
# definir los tipos de las columnas
raw_data <- read_csv(RUTA_RAW, na = c("", "NA", "?"),
                     col_types = cols(WhiteElo = "i", BlackElo = "i", UTCDate = "D", .default = "c"))

# Vemos la estructura de los datos
head(raw_data)
str(raw_data)
dim(raw_data)

lichess <- raw_data |>
  mutate(
    id = row_number(),
    
    # Evento: separar la URL del torneo de la modalidad
    evento           = str_squish(str_remove(Event, "https://\\S+")),
    tipo_evento      = case_when(str_detect(evento, "tournament") ~ "Torneo arena",
                                 str_detect(evento, "swiss")      ~ "Torneo suizo",
                                 TRUE                             ~ "Partida libre"),
    modalidad_evento = str_extract(evento, "UltraBullet|Bullet|Blitz|Rapid|Classical|Correspondence|Standard"),
    
    # Control de tiempo "base+incremento" ("-" = correspondencia)
    tc_base_s   = as.integer(str_extract(TimeControl, "^\\d+")),
    tc_inc_s    = as.integer(str_extract(TimeControl, "\\d+$")),
    modalidad   = factor(clasificar_ritmo(tc_base_s, tc_inc_s), levels = NIVELES_MODALIDAD),
    
    # Resultado
    ganador        = factor(Result, levels = c("1-0", "1/2-1/2", "0-1"), labels = NIVELES_GANADOR),
    puntos_blancas = c(1, 0.5, 0)[as.integer(ganador)],   # Blancas / Tablas / Negras
    terminacion    = factor(Termination,
                            levels = c("Normal", "Time forfeit", "Abandoned", "Rules infraction"),
                            labels = c("Normal", "Por tiempo", "Abandonada", "Infracción")),
    
    # Elo (elo_diff > 0: blancas más fuertes)
    elo_medio            = (WhiteElo + BlackElo) / 2,
    elo_diff             = WhiteElo - BlackElo,
    elo_esperado_blancas = 1 / (1 + 10^(-elo_diff / 400)),   # fórmula de Elo
    elo_tramo            = cut(elo_medio, c(-Inf, 1200, 1500, 1800, 2100, 2400, Inf),
                               labels = c("<1200", "1200-1499", "1500-1799",
                                          "1800-2099", "2100-2399", "2400+"),
                               right = FALSE),
    
    # Títulos (NA = sin título) y motores
    hay_titulado   = !is.na(WhiteTitle) | !is.na(BlackTitle),
    hay_bot        = WhiteTitle %in% "BOT" | BlackTitle %in% "BOT",
    
    # Fecha UTC
    fecha_hora = ymd_hms(paste(UTCDate, str_remove(UTCTime, "\\+00$")), tz = "UTC"),
    anio       = year(UTCDate),
    
    # Apertura
    eco_familia      = factor(str_sub(ECO, 1, 1)),   # A–E
    apertura_familia = str_remove(Opening, "[:,].*$") |> str_squish() |> replace_na("Desconocida"),
    
    # Movimientos
    jugadas_san     = limpiar_movetext(movetext),
    n_plies         = str_count(jugadas_san, "\\S+"),
    primera_jugada  = word(jugadas_san, 1),
    jaque_mate      = str_ends(jugadas_san, "#"),
    enroque_blancas = map_lgl(str_split(jugadas_san, " "), \(j) any(str_starts(j[c(TRUE, FALSE)], "O-O"))),
    enroque_negras  = map_lgl(str_split(jugadas_san, " "), \(j) any(str_starts(j[c(FALSE, TRUE)], "O-O"))),
    
    # Reloj al final (2017+) y evaluación tras la apertura (~9 %). Solo se
    # conocen durante/al final de la partida: no usar para predecir (leakage)
    reloj_final_blancas_pct = reloj_final(movetext, "Blancas") / na_if(tc_base_s, 0),
    reloj_final_negras_pct  = reloj_final(movetext, "Negras") / na_if(tc_base_s, 0),
    eval_ply20              = eval_en_ply(movetext, 20)
  )

# --- . Filtrado (con registro de filas tras cada paso) ----------------------
filas <- c("Datos crudos" = nrow(lichess))

lichess <- distinct(lichess, White, Black, fecha_hora, movetext, .keep_all = TRUE)
filas["Sin duplicados"] <- nrow(lichess)

# Sin desenlace deportivo real
lichess <- filter(lichess, !terminacion %in% c("Abandonada", "Infracción"))
filas["Sin abandonadas / infracción de reglas"] <- nrow(lichess)

# Motores: no es juego humano
lichess <- filter(lichess, !hay_bot)
filas["Sin partidas con BOT"] <- nrow(lichess)

# Correspondencia: días por jugada, naturaleza distinta y muy pocas partidas
lichess <- filter(lichess, modalidad != "Correspondence")
filas["Sin partidas por correspondencia"] <- nrow(lichess)

# Sensibilidad del umbral de plies: ¿cambia el resultado según dónde cortemos?
sensibilidad <- map_dfr(c(0, 2, 4, 6, 10, 20), \(u) {
  lichess |>
    filter(n_plies >= u) |>
    summarise(umbral_plies = u, filas = n(),
              pct_blancas    = mean(ganador == "Blancas"),
              pct_tablas     = mean(ganador == "Tablas"),
              pct_por_tiempo = mean(terminacion == "Por tiempo"),
              pct_jaque_mate = mean(jaque_mate))
})

# Menos de 4 plies: desconexiones. Umbral bajo a propósito porque entre 4 y 9
# plies hay miniaturas reales (mate del pastor) y el resultado apenas cambia
lichess <- filter(lichess, n_plies >= 4)
filas["Con al menos 4 plies"] <- nrow(lichess)

# Etiqueta original del evento frente a la modalidad recalculada
cruce_modalidad <- count(lichess, modalidad_evento, modalidad)

# --- Selección de columnas ------------------------------------------------
# Solo las variables de análisis
lichess <- lichess |>
  mutate(across(c(terminacion, modalidad), fct_drop)) |>
  select(
    id,
    tipo_evento, modalidad, tc_base_s, tc_inc_s, fecha_hora, anio,       # partida
    ganador, puntos_blancas, terminacion,                                # resultado
    WhiteElo, BlackElo, elo_medio, elo_diff, elo_esperado_blancas,       # nivel
    elo_tramo, hay_titulado,
    ECO, eco_familia, apertura_familia, primera_jugada,                  # apertura
    jugadas_san, n_plies, jaque_mate, enroque_blancas, enroque_negras,   # desarrollo
    reloj_final_blancas_pct, reloj_final_negras_pct, eval_ply20          # reloj y motor
  )

# --- Guardado -------------------------------------------------------------
write_rds(lichess, RUTA_CLEAN_RDS, compress = "gz")
write_csv(select(lichess, -jugadas_san), RUTA_CLEAN_CSV)
write_csv(sensibilidad, file.path(DIR_TABLAS, "sensibilidad_umbral_plies.csv"))
write_csv(cruce_modalidad, file.path(DIR_TABLAS, "cruce_modalidad_evento.csv"))
