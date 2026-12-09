# =====================================================================
# Genera tablas SINTÉTICAS de eventos, de ubicación de elementos y de usuarios totales
# para ejecutar Etapa5_13 y Etapa5_14 sin datos de CENS (complementa generar_muestra_sintetica.R).
# Las cifras que producen NO reproducen las de la tesis.
# Uso: Rscript generar_eventos_sinteticos.R <carpeta_muestra_sintetica>
# =====================================================================
suppressPackageStartupMessages({ library(dplyr); library(sf) })
set.seed(2026)
OUT <- commandArgs(TRUE)[1]
g <- st_read(file.path(OUT, "infraestructura_cuadrantes_reales.gpkg"), layer = "cuadrantes_infra_reales", quiet = TRUE)
ids <- as.character(if ("id_cuadrante" %in% names(g)) g$id_cuadrante else g$CUADRANTE)
pref <- c("", "", "F", "F", "RC", "SW", "FSW", "BSW", "MVEL", "FMVE")
n_el <- 4000
el <- tibble(ELEMENTO = paste0(sample(pref, n_el, TRUE), sample(100000:999999, n_el)), CUADRANTE_1 = sample(ids, n_el, TRUE)) %>%
  distinct(ELEMENTO, .keep_all = TRUE)
# el 30 % de los códigos no figura en el catálogo de ubicación (eventos no ubicados)
cat_ubic <- el %>% slice_sample(prop = 0.7)
ini <- as.POSIXct("2021-01-01", tz = "UTC") + runif(60000, 0, as.numeric(difftime(as.POSIXct("2025-12-31", tz = "UTC"), as.POSIXct("2021-01-01", tz = "UTC"), units = "secs")))
dur <- rlnorm(60000, 1.9, 1.3)
ev <- tibble(ID_EVENTO = as.character(seq_along(ini)), ini = ini, fin = ini + dur * 3600,
             COMPONENTE_FALLADO = sample(el$ELEMENTO, 60000, TRUE), ELEMENTOS_AFECTADOS = rpois(60000, 3) + 1,
             USUARIOS_AFECTADOS = pmax(1, round(rlnorm(60000, 3, 1.8)))) %>%
  mutate(FECHA_DESCONEXION = format(ini, "%d/%m/%Y %H:%M"), FECHA_CONEXION = format(fin, "%d/%m/%Y %H:%M")) %>%
  select(ID_EVENTO, FECHA_DESCONEXION, FECHA_CONEXION, COMPONENTE_FALLADO, ELEMENTOS_AFECTADOS, USUARIOS_AFECTADOS)
write.csv(ev, file.path(OUT, "tabla_eventos_ajustado.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(cat_ubic %>% transmute(ELEMENTO, CUADRANTE_1), file.path(OUT, "ELEMENTO_FALLA_CUADRANTE_800.csv"), row.names = FALSE)
meses <- seq(as.Date("2021-01-01"), as.Date("2026-01-01"), by = "month")
write.csv(tibble(CS1_PERIODO_OP = format(meses, "%d/%m/%Y"), CS1_UT_M = round(seq(560000, 620000, length.out = length(meses)))),
          file.path(OUT, "data_usuarios_totales_sistema.csv"), row.names = FALSE)
cat("Eventos sintéticos:", nrow(ev), "· catálogo:", nrow(cat_ubic), "elementos\n")
