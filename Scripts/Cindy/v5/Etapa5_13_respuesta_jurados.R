# Etapa5_13: análisis complementarios solicitados en el acta de evaluación (dic. 2026)
#  (a) Sesgo de la georreferenciación: eventos ubicados frente a excluidos, por año (jurado, criterio 2.1).
#  (b) Censura por la derecha: eventos abiertos al extraer los datos y duración residual de Kaplan-Meier.
#  (c) Interrupciones abiertas frente a nuevas: descomposición del SAIDI y pronóstico separado del arrastre
#      (duración residual condicional, Kaplan-Meier con censura) y de los eventos nuevos (dos partes) (criterio 2.2).
#  (d) Modelos de conteo: Poisson, binomial negativa y binomial negativa inflada en ceros para n_eventos;
#      binomial negativa de usuarios afectados para SAIFI (observaciones de la directora).
#  (e) Aporte del rezago propio a la mejora del modelo de magnitud de SAIDI.
# Todo con el panel de NDVI disponible al emitir el pronóstico (último valor conocido), especificación principal.
# Uso: Rscript Etapa5_13_respuesta_jurados.R <panel_ndvi_locf.rds> <dir_salida>   (UBICACION_DATA = carpeta Data_Project)
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(zoo); library(sf); library(spdep); library(ranger); library(pROC)
  library(MASS); library(statmod); library(survival); library(lubridate); library(readxl); library(glmmTMB)
})
select <- dplyr::select; filter <- dplyr::filter
a <- commandArgs(TRUE); PANEL <- a[1]; SAL <- a[2]; dir.create(SAL, FALSE, TRUE)
UB <- Sys.getenv("UBICACION_DATA"); B_BOOT <- as.integer(Sys.getenv("B_BOOT", "2000"))
set.seed(123)

# ---------------------------------------------------------------- panel y funciones comunes (idénticas a Etapa5_09)
panel <- readRDS(PANEL) %>% mutate(id_cuadrante = as.character(id_cuadrante), semana = as.Date(semana)) %>%
  arrange(id_cuadrante, semana) %>% mutate(hubo_falla = as.integer(n_eventos > 0))
cu <- st_read(file.path(UB, "infraestructura_cuadrantes_reales.gpkg"), layer = "cuadrantes_infra_reales", quiet = TRUE) %>%
  mutate(id_cuadrante = as.character(if ("id_cuadrante" %in% names(.)) id_cuadrante else CUADRANTE))
if (sum(!st_is_valid(cu)) > 0) cu <- st_make_valid(cu)
nb_q <- poly2nb(cu, queen = TRUE, row.names = cu$id_cuadrante)
W <- listw2mat(nb2listw(nb_q, style = "W", zero.policy = TRUE)); dimnames(W) <- list(cu$id_cuadrante, cu$id_cuadrante)
rezago_esp <- function(d, v, lag_t = FALSE) {
  a <- d %>% select(id_cuadrante, semana, all_of(v)) %>% pivot_wider(names_from = id_cuadrante, values_from = all_of(v))
  s <- a$semana; m <- as.matrix(a %>% select(-semana))[, colnames(W), drop = FALSE]; m[is.na(m)] <- 0
  if (lag_t) m <- rbind(matrix(0, 1, ncol(m)), m[-nrow(m), , drop = FALSE])
  r <- m %*% t(W); colnames(r) <- colnames(W)
  as.data.frame(r) %>% mutate(semana = s) %>% pivot_longer(-semana, names_to = "id_cuadrante", values_to = "val")
}
vars_clima <- c("temp_media_semana", "viento_max_semana", "precip_total_semana", "ndvi_semanal", "n_sismos_r50", "dist_sismo_min_km_r50", "ndvi_vecinos")
vars_estr  <- c("longitud_red_km", "densidad_terminales", "n_elementos", "prop_estrato_1", "prop_estrato_2", "prop_no_residencial")
vars_ea    <- c(paste0(vars_clima, "_l1"), "precip_ma4_l1", "ly_lag1", "ly_vec_lag1", vars_estr)
vars_occ   <- c(setdiff(vars_ea, c("ly_lag1", "ly_vec_lag1")), "hubo_falla_l1")
prepara <- function(Y, base = panel) {
  base %>% group_by(id_cuadrante) %>% arrange(semana) %>%
    mutate(y = .data[[Y]], log_y = log1p(y), y_lag1 = dplyr::lag(y, 1), ly_lag1 = log1p(y_lag1),
           precip_ma4 = zoo::rollmeanr(precip_total_semana, k = 4, fill = NA)) %>% ungroup() %>%
    left_join(rezago_esp(base, Y, TRUE) %>% rename(y_vec_lag1 = val), by = c("id_cuadrante", "semana")) %>%
    left_join(rezago_esp(base, "ndvi_semanal") %>% rename(ndvi_vecinos = val), by = c("id_cuadrante", "semana")) %>%
    mutate(ly_vec_lag1 = log1p(y_vec_lag1)) %>% group_by(id_cuadrante) %>% arrange(semana) %>%
    mutate(across(all_of(c(vars_clima, "precip_ma4")), ~ dplyr::lag(.x, 1), .names = "{.col}_l1"),
           hubo_falla_l1 = dplyr::lag(hubo_falla, 1)) %>% ungroup()
}
semanas <- sort(unique(panel$semana)); corte <- semanas[floor(length(semanas) * 0.85)]
fe_fit <- function(f_txt, d, fe = TRUE) {
  d <- d %>% mutate(id_f = factor(id_cuadrante)); rhs <- paste(c(if (fe) "id_f", sub("^[^~]+~", "", f_txt)), collapse = " + ")
  m <- lm(as.formula(paste(sub("~.*", "", f_txt), "~", rhs)), data = d); m$niv <- levels(d$id_f); m$fe <- fe; m
}
fe_pred <- function(m, nd) {
  if (!m$fe) return(suppressWarnings(predict(m, nd)))
  nd <- nd %>% mutate(id_f = factor(id_cuadrante, levels = m$niv)); out <- rep(NA_real_, nrow(nd)); ok <- !is.na(nd$id_f)
  if (any(ok)) out[ok] <- suppressWarnings(predict(m, nd[ok, ])); out
}
dm_semanal <- function(sem, ea, eb, lag_nw = NULL) {
  d <- tapply(ea^2 - eb^2, sem, mean); T <- length(d); if (is.null(lag_nw)) lag_nw <- floor(T^(1/3))
  dc <- d - mean(d); g <- sapply(0:lag_nw, function(k) sum(dc[(k + 1):T] * dc[1:(T - k)]) / T)
  lrv <- g[1] + 2 * sum((1 - (1:lag_nw) / (lag_nw + 1)) * g[-1]); lrv <- max(lrv, g[1] / T)
  est <- mean(d) / sqrt(lrv / T) * sqrt((T - 1) / T)
  c(semanas = T, DM = est, p = 2 * pt(-abs(est), df = T - 1))
}
boot_bloques <- function(sem, ea, eb, B = B_BOOT, l = 3) {
  ss <- sort(unique(sem)); T <- length(ss); idx <- split(seq_along(sem), factor(sem, levels = ss)); set.seed(123)
  r <- replicate(B, { ini <- sample(1:(T - l + 1), ceiling(T / l), replace = TRUE)
    w <- unlist(lapply(ini, function(i) i:(i + l - 1)))[1:T]; k <- unlist(idx[w]); 1 - sqrt(mean(ea[k]^2)) / sqrt(mean(eb[k]^2)) })
  c(mejora_pct = 100 * (1 - sqrt(mean(ea^2)) / sqrt(mean(eb^2))), ic_inf = 100 * unname(quantile(r, .025)), ic_sup = 100 * unname(quantile(r, .975)))
}
compara <- function(sem, y, preds, pares) bind_rows(lapply(pares, function(p) {
  ea <- y - preds[[p[1]]]; eb <- y - preds[[p[2]]]
  c(comparacion = paste(p[1], "vs", p[2]), dm_semanal(sem, ea, eb), boot_bloques(sem, ea, eb)) })) %>%
  mutate(across(-comparacion, as.numeric))
rmse <- function(e) sqrt(mean(e^2))

# ---------------------------------------------------------------- tabla de eventos (misma depuración de Etapa2_15)
ev0 <- read.csv(file.path(UB, "tabla_eventos_ajustado.csv"), fileEncoding = "UTF-8-BOM", colClasses = c(ID_EVENTO = "character")) %>%
  mutate(ini = dmy_hm(FECHA_DESCONEXION, tz = "UTC"), fin = dmy_hm(FECHA_CONEXION, tz = "UTC"), rid = row_number())
ev <- ev0 %>% group_by(ID_EVENTO, COMPONENTE_FALLADO, ini, USUARIOS_AFECTADOS) %>%
  summarise(fin = max(fin), rid = min(rid), .groups = "drop") %>% mutate(dur_h = as.numeric(difftime(fin, ini, units = "hours")))
MAPA <- Sys.getenv("MAPA_ELEMENTOS", file.path(UB, "Distribución de Cuadrantes", "ELEMENTO_FALLA_CUADRANTE_800.xls"))
mapa <- (if (grepl("\\.csv$", MAPA)) read.csv(MAPA) else read_excel(MAPA)) %>%
  transmute(COMPONENTE_FALLADO = ELEMENTO, id_cuadrante = as.character(as.integer(CUADRANTE_1))) %>% distinct() %>%
  distinct(COMPONENTE_FALLADO, .keep_all = TRUE)
ut <- read.csv(file.path(UB, "data_usuarios_totales_sistema.csv")) %>% transmute(mes = as.Date(floor_date(dmy(CS1_PERIODO_OP), "month")), UT = CS1_UT_M)
ev <- ev %>% filter(!is.na(dur_h), dur_h > 0, !is.na(USUARIOS_AFECTADOS)) %>% left_join(mapa, by = "COMPONENTE_FALLADO") %>%
  mutate(ubicado = !is.na(id_cuadrante), anio = year(ini))
s0 <- as.POSIXct(min(semanas), tz = "UTC"); s1 <- as.POSIXct(max(semanas) + 7, tz = "UTC")

# ---------------------------------------------------------------- (a) sesgo de la georreferenciación
geo_anio <- ev %>% group_by(anio) %>% summarise(eventos = n(), pct_ubicados = 100 * mean(ubicado),
  pct_afectaciones = 100 * sum(USUARIOS_AFECTADOS[ubicado]) / sum(USUARIOS_AFECTADOS),
  pct_horas_usuario = 100 * sum((dur_h * USUARIOS_AFECTADOS)[ubicado]) / sum(dur_h * USUARIOS_AFECTADOS), .groups = "drop")
geo_car <- ev %>% mutate(periodo = ifelse(anio <= 2023, "2021-2023", "2024-2025")) %>% group_by(periodo, ubicado) %>%
  summarise(eventos = n(), dur_mediana_h = median(dur_h), dur_media_h = mean(dur_h), pct_mas_24h = 100 * mean(dur_h > 24),
            usuarios_mediana = median(USUARIOS_AFECTADOS), usuarios_media = mean(USUARIOS_AFECTADOS),
            horas_usuario_media = mean(dur_h * USUARIOS_AFECTADOS), .groups = "drop")
geo_test <- ev %>% mutate(periodo = ifelse(anio <= 2023, "2021-2023", "2024-2025")) %>% group_by(periodo) %>%
  summarise(p_duracion = wilcox.test(dur_h ~ ubicado)$p.value, p_usuarios = wilcox.test(USUARIOS_AFECTADOS ~ ubicado)$p.value,
            # razón entre la media de horas-usuario de los excluidos y la de los ubicados
            razon_horas_usuario = mean((dur_h * USUARIOS_AFECTADOS)[!ubicado]) / mean((dur_h * USUARIOS_AFECTADOS)[ubicado]), .groups = "drop")
# sesgo del nivel del SAIDI 2024-2025: proporción de horas-usuario que no llega al panel, por semestre
geo_sem <- ev %>% filter(ini >= s0, ini < s1) %>% mutate(semestre = paste0(year(ini), "-S", ifelse(month(ini) <= 6, 1, 2))) %>%
  group_by(semestre) %>% summarise(pct_horas_usuario_ubicadas = 100 * sum((dur_h * USUARIOS_AFECTADOS)[ubicado]) / sum(dur_h * USUARIOS_AFECTADOS),
                                   pct_eventos_ubicados = 100 * mean(ubicado), .groups = "drop")
cat("\n(a) Georreferenciación por año\n"); print(geo_anio); print(geo_car, width = 200); print(geo_test); print(geo_sem)

# ---------------------------------------------------------------- (b) censura por la derecha
# Kaplan-Meier de la duración con los eventos 2024-2025 (todos, ubicados o no); la extracción se hizo después del 4-ene-2026
fin_extr <- max(ev0$fin <- dmy_hm(ev0$FECHA_CONEXION, tz = "UTC"))
km_all <- survfit(Surv(dur_h, rep(1, nrow(ev %>% filter(anio >= 2024)))) ~ 1, data = ev %>% filter(anio >= 2024))
S_fun <- stepfun(km_all$time, c(1, km_all$surv))
# eventos esperados todavía abiertos al extraer: suma, sobre los eventos iniciados en 2025, de P(D > fin_extr - ini)
inicio_dic <- ev %>% filter(anio >= 2024)
tasa_diaria <- nrow(ev %>% filter(anio == 2025)) / 365
dias <- seq(as.POSIXct("2025-01-01", tz = "UTC"), as.POSIXct("2025-12-31 23:00", tz = "UTC"), by = "hour")
esperados_abiertos <- sum(tasa_diaria / 24 * S_fun(as.numeric(difftime(fin_extr, dias, units = "hours"))))
censura <- tibble(fecha_ultima_reconexion = format(fin_extr), eventos_2025 = sum(ev$anio == 2025),
                  esperados_abiertos_al_extraer = esperados_abiertos,
                  prob_abierto_7d = S_fun(168), prob_abierto_30d = S_fun(720), dur_mediana_h = median(inicio_dic$dur_h))
cat("\n(b) Censura\n"); print(censura)

# ---------------------------------------------------------------- (c) eventos abiertos (arrastre) frente a nuevos
ok <- ev %>% filter(ubicado, fin > s0, ini < s1)
corta <- function(i, f) { w0 <- floor_date(i, "week", week_start = 1); w1 <- floor_date(f - 1e-6, "week", week_start = 1)
  ws <- seq(w0, w1, by = "1 week"); a <- pmax(ws, i); b <- pmin(ws + days(7), f)
  tibble(semana = as.Date(ws), h = as.numeric(difftime(b, a, units = "hours"))) }
seg <- ok %>% select(rid, id_cuadrante, ini, fin, dur_h, NU = USUARIOS_AFECTADOS) %>% rowwise() %>% mutate(tr = list(corta(ini, fin))) %>%
  ungroup() %>% unnest(tr) %>% filter(semana %in% semanas) %>%
  mutate(sem_ini = as.Date(floor_date(ini, "week", week_start = 1)), nuevo = semana == sem_ini, mes = as.Date(floor_date(semana, "month"))) %>%
  left_join(ut, by = "mes")
comp <- seg %>% group_by(id_cuadrante, semana) %>% summarise(SAIDI_nuevo = sum((h * NU / UT)[nuevo]), SAIDI_arrastre = sum((h * NU / UT)[!nuevo]),
                                                            .groups = "drop")
panel <- panel %>% left_join(comp, by = c("id_cuadrante", "semana")) %>%
  mutate(across(c(SAIDI_nuevo, SAIDI_arrastre), ~ coalesce(.x, 0)))
chk <- max(abs(panel$SAIDI - panel$SAIDI_nuevo - panel$SAIDI_arrastre)); cat("\nControl de la descomposición (máx. dif.):", signif(chk, 3), "\n")
if (Sys.getenv("SINTETICA") == "") stopifnot(chk < 1e-9)   # con la muestra sintética el panel no proviene de los eventos
desc_arr <- panel %>% mutate(tramo = ifelse(semana <= corte, "Entrenamiento", "Prueba")) %>% bind_rows(mutate(panel, tramo = "Total")) %>%
  group_by(tramo) %>% summarise(semanas_cuadrante = n(), con_SAIDI = sum(SAIDI > 0), con_evento_nuevo = sum(hubo_falla == 1),
    solo_arrastre = sum(SAIDI > 0 & hubo_falla == 0), con_arrastre = sum(SAIDI_arrastre > 0),
    pct_SAIDI_arrastre = 100 * sum(SAIDI_arrastre) / sum(SAIDI), .groups = "drop")
cat("\n(c) Descomposición\n"); print(desc_arr, width = 200)

# Duración residual esperada (restringida a una semana) dado el tiempo transcurrido, con Kaplan-Meier sobre los eventos
# ubicados iniciados antes del cierre de la última semana de entrenamiento; los que seguían abiertos a ese cierre se censuran.
c_end <- as.POSIXct(corte + 7, tz = "UTC")
ent <- ev %>% filter(ubicado, ini < c_end, ini >= s0 - days(365)) %>%
  mutate(obs = pmin(as.numeric(difftime(fin, ini, units = "hours")), as.numeric(difftime(c_end, ini, units = "hours"))), evento = as.integer(fin <= c_end))
km <- survfit(Surv(obs, evento) ~ 1, data = ent); tt <- c(0, km$time); ss <- c(1, km$surv)
S_km <- function(x) ss[findInterval(x, tt)]
res_esp <- function(a, H = 168) {           # E[min(D - a, H) | D > a] = int_a^{a+H} S(u) du / S(a)
  sapply(a, function(a0) { g <- seq(a0, a0 + H, by = 0.5); s0 <- max(S_km(a0), 1e-6); sum(S_km(g[-1])) * 0.5 / s0 })
}
censura$eventos_censurados_al_corte <- sum(ent$evento == 0); censura$eventos_km <- nrow(ent)
# eventos abiertos al cierre de cada semana s y pronóstico de sus horas en s + 1
cierres <- tibble(semana = semanas, cierre = as.POSIXct(semanas + 7, tz = "UTC"))
abiertos <- bind_rows(lapply(seq_len(nrow(cierres)), function(k) { c0 <- cierres$cierre[k]
  ok %>% filter(ini < c0, fin > c0) %>% transmute(id_cuadrante, semana_sig = cierres$semana[k] + 7, NU = USUARIOS_AFECTADOS,
    transcurrido = as.numeric(difftime(c0, ini, units = "hours"))) }))
abiertos$h_esp <- res_esp(abiertos$transcurrido)
abiertos <- abiertos %>% mutate(mes = as.Date(floor_date(semana_sig, "month"))) %>% left_join(ut, by = "mes")
arr_hat <- abiertos %>% group_by(id_cuadrante, semana = semana_sig) %>%
  summarise(arrastre_hat = sum(NU * h_esp / UT), abiertos = n(), .groups = "drop")
panel <- panel %>% left_join(arr_hat, by = c("id_cuadrante", "semana")) %>% mutate(arrastre_hat = coalesce(arrastre_hat, 0), abiertos = coalesce(abiertos, 0L))
saveRDS(list(panel = panel, abiertos = abiertos, ent = ent), file.path(SAL, "cache_arrastre.rds"))

# pronóstico de dos componentes: arrastre (KM) + P(evento nuevo) x magnitud condicional del componente nuevo (FE, Duan)
d <- prepara("SAIDI") %>% filter(if_all(all_of(unique(c(vars_ea, vars_occ))), ~ !is.na(.)))
tr <- filter(d, semana <= corte); te <- filter(d, semana > corte)
rf_occ <- ranger(as.formula(paste("factor(hubo_falla) ~", paste(vars_occ, collapse = " + "))), data = tr, probability = TRUE, num.trees = 500, seed = 123)
te$p <- predict(rf_occ, te)$predictions[, "1"]
f <- paste("log_y ~", paste(vars_ea, collapse = " + "))
ajusta_cond <- function(resp) {
  tr1 <- tr %>% filter(hubo_falla == 1) %>% mutate(y = .data[[resp]], log_y = log1p(y))
  mf <- fe_fit(f, tr1, TRUE); sm <- mean(exp(resid(mf))); cond <- fe_pred(mf, te)
  cond <- ifelse(is.na(cond), log1p(mean(tr1$y)), cond); pmax(sm * exp(cond) - 1, 0)
}
te$dos_partes <- te$p * ajusta_cond("SAIDI")
te$nuevo_hat <- te$p * ajusta_cond("SAIDI_nuevo")
# factor de calibración del arrastre estimado solo con el entrenamiento: horas observadas / horas pronosticadas
k_arr <- sum(tr$SAIDI_arrastre[tr$arrastre_hat > 0]) / sum(tr$arrastre_hat)
te$arrastre_cal <- k_arr * te$arrastre_hat
te$separado <- te$arrastre_hat + te$nuevo_hat
te$separado_cal <- te$arrastre_cal + te$nuevo_hat
pw <- c(1.2, 1.3, 1.4, 1.5, 1.6, 1.7, 1.8); ss_tr <- sort(unique(tr$semana)); ci <- ss_tr[length(ss_tr) - 12]
ftw <- as.formula(paste("y ~", paste(vars_ea, collapse = " + ")))
pw_b <- pw[which.min(sapply(pw, function(a) { m <- glm(ftw, data = filter(tr, semana <= ci), family = statmod::tweedie(var.power = a, link.power = 0), control = glm.control(maxit = 100))
  v <- filter(tr, semana > ci); rmse(v$y - predict(m, v, type = "response")) }))]
te$tweedie <- predict(glm(ftw, data = tr, family = statmod::tweedie(var.power = pw_b, link.power = 0), control = glm.control(maxit = 100)), te, type = "response")
md <- tr %>% group_by(id_cuadrante) %>% summarise(media = mean(y), media_arr = mean(SAIDI_arrastre), media_nue = mean(SAIDI_nuevo), .groups = "drop")
te <- te %>% left_join(md, by = "id_cuadrante") %>%
  mutate(media = coalesce(media, mean(tr$y)), media_arr = coalesce(media_arr, mean(tr$SAIDI_arrastre)),
         media_nue = coalesce(media_nue, mean(tr$SAIDI_nuevo)), persistencia = y_lag1, cero = 0)
mods <- c(cero = "Cero", persistencia = "Persistencia", media = "Media del cuadrante", dos_partes = "Dos partes (total)",
          tweedie = "Tweedie", separado = "Arrastre (KM) + nuevos (dos partes)",
          separado_cal = "Arrastre (KM calibrado) + nuevos (dos partes)")
tab_sep <- bind_rows(lapply(names(mods), function(v) tibble(modelo = mods[v], RMSE = rmse(te$y - te[[v]]), MAE = mean(abs(te$y - te[[v]])),
                                                              sesgo = mean(te[[v]] - te$y)))) %>% mutate(n = nrow(te))
dm_sep <- compara(te$semana, te$y, te, list(c("separado", "dos_partes"), c("separado", "media"), c("separado", "tweedie"),
                                           c("separado", "cero"), c("dos_partes", "media"), c("separado_cal", "dos_partes"),
                                           c("separado_cal", "media"), c("separado_cal", "tweedie"), c("separado_cal", "cero")))
tab_comp <- tibble(componente = c("Arrastre", "Arrastre", "Arrastre", "Arrastre", "Nuevos", "Nuevos", "Nuevos"),
                   pronostico = c("Kaplan-Meier (eventos abiertos)", "Kaplan-Meier calibrado", "Media del cuadrante", "Cero", "Dos partes", "Media del cuadrante", "Cero"),
                   RMSE = c(rmse(te$SAIDI_arrastre - te$arrastre_hat), rmse(te$SAIDI_arrastre - te$arrastre_cal), rmse(te$SAIDI_arrastre - te$media_arr), rmse(te$SAIDI_arrastre),
                            rmse(te$SAIDI_nuevo - te$nuevo_hat), rmse(te$SAIDI_nuevo - te$media_nue), rmse(te$SAIDI_nuevo)),
                   correlacion = c(cor(te$SAIDI_arrastre, te$arrastre_hat), cor(te$SAIDI_arrastre, te$arrastre_cal), cor(te$SAIDI_arrastre, te$media_arr), NA,
                                   cor(te$SAIDI_nuevo, te$nuevo_hat), cor(te$SAIDI_nuevo, te$media_nue), NA),
                   suma_obs = c(rep(sum(te$SAIDI_arrastre), 4), rep(sum(te$SAIDI_nuevo), 3)),
                   suma_pron = c(sum(te$arrastre_hat), sum(te$arrastre_cal), sum(te$media_arr), 0, sum(te$nuevo_hat), sum(te$media_nue), 0))
cat("Factor de calibración del arrastre (entrenamiento):", k_arr, "\n")
dm_comp <- bind_rows(
  compara(te$semana, te$SAIDI_arrastre, transmute(te, km = arrastre_hat, km_cal = arrastre_cal, media = media_arr, cero = 0),
          list(c("km", "media"), c("km", "cero"), c("km_cal", "media"), c("km_cal", "cero"))) %>% mutate(componente = "Arrastre"),
  compara(te$semana, te$SAIDI_nuevo, transmute(te, dp = nuevo_hat, media = media_nue, cero = 0), list(c("dp", "media"), c("dp", "cero"))) %>% mutate(componente = "Nuevos"))
cat("\nPronóstico separado (prueba, escala original)\n"); print(tab_sep); print(dm_sep); print(tab_comp); print(dm_comp)

# ---------------------------------------------------------------- (e) aporte del rezago propio a la mejora de la magnitud de SAIDI
dF <- d %>% filter(hubo_falla == 1); trF <- filter(dF, semana <= corte); teF <- filter(dF, semana > corte)
mF <- fe_fit(f, trF, TRUE); mF0 <- fe_fit(paste("log_y ~", paste(setdiff(vars_ea, c("ly_lag1", "ly_vec_lag1")), collapse = " + ")), trF, TRUE)
mdF <- trF %>% group_by(id_cuadrante) %>% summarise(media_log = mean(log_y), .groups = "drop")
teF <- teF %>% left_join(mdF, by = "id_cuadrante") %>% mutate(p_fe = fe_pred(mF, .), p_fe0 = fe_pred(mF0, .)) %>%
  filter(!is.na(p_fe), !is.na(media_log))
mej <- function(x, a, b) 100 * (1 - rmse(x$log_y - x[[a]]) / rmse(x$log_y - x[[b]]))
rezago <- tibble(
  muestra = c("Todas las semanas con falla", "Con eventos abiertos al inicio de la semana", "Sin eventos abiertos al inicio de la semana"),
  n = c(nrow(teF), sum(teF$abiertos > 0), sum(teF$abiertos == 0)),
  mejora_FE_vs_media = c(mej(teF, "p_fe", "media_log"), mej(filter(teF, abiertos > 0), "p_fe", "media_log"), mej(filter(teF, abiertos == 0), "p_fe", "media_log")),
  mejora_FE_sin_rezago_vs_media = c(mej(teF, "p_fe0", "media_log"), mej(filter(teF, abiertos > 0), "p_fe0", "media_log"), mej(filter(teF, abiertos == 0), "p_fe0", "media_log")))
dm_rezago <- compara(teF$semana, teF$log_y, teF, list(c("p_fe", "media_log"), c("p_fe0", "media_log"), c("p_fe", "p_fe0")))
cat("\n(e) Aporte del rezago propio\n"); print(rezago); print(dm_rezago)

# ---------------------------------------------------------------- (d) modelos de conteo
d0 <- prepara("SAIDI") %>% filter(if_all(all_of(vars_occ), ~ !is.na(.)))
tr0 <- filter(d0, semana <= corte); te0 <- filter(d0, semana > corte)
hist <- tr0 %>% group_by(id_cuadrante) %>% summarise(tasa = mean(hubo_falla), media_n = mean(n_eventos), .groups = "drop")
glob <- c(tasa = mean(tr0$hubo_falla), media_n = mean(tr0$n_eventos))
add_hist <- function(x) x %>% left_join(hist, by = "id_cuadrante") %>% mutate(tasa = coalesce(tasa, glob["tasa"]), media_n = coalesce(media_n, glob["media_n"]),
                                                                             log_media_n = log(media_n + 0.01))
tr0 <- add_hist(tr0); te0 <- add_hist(te0)
fx <- paste(vars_occ, collapse = " + "); fxh <- paste(fx, "+ log_media_n")
m_pois <- glm(as.formula(paste("n_eventos ~", fxh)), data = tr0, family = poisson)
m_nb   <- glm.nb(as.formula(paste("n_eventos ~", fx)), data = tr0)
m_nbh  <- glm.nb(as.formula(paste("n_eventos ~", fxh)), data = tr0)
sc <- function(x) { x <- as.data.frame(x); x }
m_zinb <- glmmTMB(as.formula(paste("n_eventos ~", fxh)), ziformula = ~ 1, family = nbinom2, data = tr0)
rf_o <- ranger(as.formula(paste("factor(hubo_falla) ~", fx)), data = tr0, probability = TRUE, num.trees = 500, seed = 123)
lg_o <- glm(as.formula(paste("hubo_falla ~", fx)), data = tr0, family = binomial)
mu_p <- predict(m_pois, te0, type = "response"); mu_nb <- predict(m_nb, te0, type = "response"); mu_nbh <- predict(m_nbh, te0, type = "response")
th <- m_nb$theta; thh <- m_nbh$theta
p0_zinb <- predict(m_zinb, te0, type = "zprob"); mu_zinb <- predict(m_zinb, te0, type = "conditional"); th_z <- sigma(m_zinb)
P1 <- list(`Random Forest` = predict(rf_o, te0)$predictions[, "1"], `Regresión logística` = predict(lg_o, te0, type = "response"),
           `Tasa histórica del cuadrante` = te0$tasa,
           `Poisson (con nivel histórico)` = 1 - exp(-mu_p),
           `Binomial negativa` = 1 - (th / (th + mu_nb))^th,
           `Binomial negativa (con nivel histórico)` = 1 - (thh / (thh + mu_nbh))^thh,
           `BN inflada en ceros (con nivel histórico)` = (1 - p0_zinb) * (1 - (th_z / (th_z + mu_zinb))^th_z))
tab_cnt_occ <- bind_rows(lapply(names(P1), function(n) tibble(modelo = n, AUC = as.numeric(auc(roc(te0$hubo_falla, P1[[n]], quiet = TRUE))),
                                                           Brier = mean((te0$hubo_falla - P1[[n]])^2), prob_media = mean(P1[[n]]))))
mu_list <- list(`Media del cuadrante` = te0$media_n, `Poisson (con nivel histórico)` = mu_p, `Binomial negativa` = mu_nb,
                `Binomial negativa (con nivel histórico)` = mu_nbh, `BN inflada en ceros (con nivel histórico)` = (1 - p0_zinb) * mu_zinb)
tab_cnt <- bind_rows(lapply(names(mu_list), function(n) tibble(modelo = n, RMSE_n = rmse(te0$n_eventos - mu_list[[n]]), MAE_n = mean(abs(te0$n_eventos - mu_list[[n]])))))
ceros <- tibble(modelo = c("Observado (prueba)", "Poisson (con nivel histórico)", "Binomial negativa (con nivel histórico)", "BN inflada en ceros (con nivel histórico)"),
                prop_ceros = c(mean(te0$n_eventos == 0), mean(exp(-mu_p)), mean((thh / (thh + mu_nbh))^thh),
                               mean(p0_zinb + (1 - p0_zinb) * (th_z / (th_z + mu_zinb))^th_z)))
ajuste_cnt <- tibble(modelo = c("Poisson (con nivel histórico)", "Binomial negativa (con nivel histórico)", "BN inflada en ceros (con nivel histórico)"),
                     AIC = c(AIC(m_pois), AIC(m_nbh), AIC(m_zinb)), theta = c(NA, thh, th_z),
                     prob_inflacion = c(NA, NA, plogis(fixef(m_zinb)$zi[1])),
                     dispersion_pearson = c(sum(residuals(m_pois, type = "pearson")^2) / m_pois$df.residual, NA, NA))
dm_cnt <- { a1 <- te0$hubo_falla - P1$`Binomial negativa (con nivel histórico)`; b1 <- te0$hubo_falla - P1$`Random Forest`; c1 <- te0$hubo_falla - te0$tasa
  bind_rows(c(comparacion = "BN (nivel histórico) vs RF (Brier)", dm_semanal(te0$semana, a1, b1)),
            c(comparacion = "BN (nivel histórico) vs tasa histórica (Brier)", dm_semanal(te0$semana, a1, c1))) %>% mutate(across(-comparacion, as.numeric)) }
cat("\n(d) Conteo de eventos\n"); print(tab_cnt_occ); print(tab_cnt); print(ceros); print(ajuste_cnt); print(dm_cnt)

# SAIFI como tasa de conteo: binomial negativa de usuarios afectados; el divisor UT es común a todos los cuadrantes
dS <- prepara("SAIFI") %>% filter(if_all(all_of(unique(c(vars_ea, vars_occ))), ~ !is.na(.))) %>%
  mutate(mes = as.Date(floor_date(semana, "month"))) %>% left_join(ut, by = "mes") %>% mutate(log_UT = log(UT))
trS <- filter(dS, semana <= corte); teS <- filter(dS, semana > corte)
hS <- trS %>% group_by(id_cuadrante) %>% summarise(media = mean(y), media_u = mean(usuarios_afectados), .groups = "drop")
trS <- trS %>% left_join(hS, by = "id_cuadrante") %>% mutate(log_media_u = log(media_u + 1))
teS <- teS %>% left_join(hS, by = "id_cuadrante") %>% mutate(media = coalesce(media, mean(trS$y)), media_u = coalesce(media_u, mean(trS$usuarios_afectados)),
                                                           log_media_u = log(media_u + 1))
fS <- as.formula(paste("usuarios_afectados ~", paste(vars_ea, collapse = " + "), "+ log_media_u + offset(log_UT)"))
m_nbS <- glm.nb(fS, data = trS, control = glm.control(maxit = 100))
teS$bn <- predict(m_nbS, teS, type = "response") / teS$UT
teS$p <- predict(rf_occ, teS)$predictions[, "1"]
tr1S <- filter(trS, hubo_falla == 1); mfS <- fe_fit(f, tr1S, TRUE); smS <- mean(exp(resid(mfS))); cS <- fe_pred(mfS, teS)
cS <- ifelse(is.na(cS), log1p(mean(tr1S$y)), cS); teS$dos_partes <- teS$p * pmax(smS * exp(cS) - 1, 0)
pw_s <- pw[which.min(sapply(pw, function(a) { m <- glm(ftw, data = filter(trS, semana <= ci), family = statmod::tweedie(var.power = a, link.power = 0), control = glm.control(maxit = 100))
  v <- filter(trS, semana > ci); rmse(v$y - predict(m, v, type = "response")) }))]
teS$tweedie <- predict(glm(ftw, data = trS, family = statmod::tweedie(var.power = pw_s, link.power = 0), control = glm.control(maxit = 100)), teS, type = "response")
teS$cero <- 0
modsS <- c(cero = "Cero", media = "Media del cuadrante", dos_partes = "Dos partes", tweedie = "Tweedie", bn = "Binomial negativa de usuarios afectados")
tab_saifi_bn <- bind_rows(lapply(names(modsS), function(v) tibble(modelo = modsS[v], RMSE = rmse(teS$y - teS[[v]]), MAE = mean(abs(teS$y - teS[[v]])),
                                                                 sesgo = mean(teS[[v]] - teS$y)))) %>% mutate(n = nrow(teS))
dm_saifi_bn <- compara(teS$semana, teS$y, teS, list(c("bn", "media"), c("bn", "dos_partes"), c("bn", "tweedie")))
cat("\nSAIFI como conteo\n"); print(tab_saifi_bn); print(dm_saifi_bn); cat("theta BN usuarios:", m_nbS$theta, "\n")

saveRDS(list(geo_anio = geo_anio, geo_car = geo_car, geo_test = geo_test, geo_sem = geo_sem, censura = censura,
             desc_arr = desc_arr, tab_sep = tab_sep, dm_sep = dm_sep, tab_comp = tab_comp, dm_comp = dm_comp,
             rezago = rezago, dm_rezago = dm_rezago, tab_cnt_occ = tab_cnt_occ, tab_cnt = tab_cnt, ceros = ceros, ajuste_cnt = ajuste_cnt,
             dm_cnt = dm_cnt, tab_saifi_bn = tab_saifi_bn, dm_saifi_bn = dm_saifi_bn, theta_bn_usuarios = m_nbS$theta,
             potencia_tweedie = c(SAIDI = pw_b, SAIFI = pw_s), n_test = nrow(te), n_test_semanas = n_distinct(te$semana),
             km = tibble(t = km$time, S = km$surv), k_arr = k_arr, abiertos_semana = mean(table(abiertos$semana_sig)),
             pred_test = te %>% select(id_cuadrante, semana, y, SAIDI_arrastre, SAIDI_nuevo, arrastre_hat, arrastre_cal, nuevo_hat, separado, separado_cal, dos_partes, tweedie, media)), file.path(SAL, "resultados_etapa5_13.rds"))
cat("\nListo:", file.path(SAL, "resultados_etapa5_13.rds"), "\n")
