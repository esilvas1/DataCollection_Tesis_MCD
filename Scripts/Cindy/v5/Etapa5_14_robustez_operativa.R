# Etapa5_14 (robustez operativa; reutiliza la preparación de Etapa5_13): análisis complementarios solicitados en el acta de evaluación (dic. 2026)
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


# ================================================================ Etapa5_14
# (1) Duración residual estratificada por familia de código del elemento fallado para el arrastre.
# (2) Ordenamiento semanal top-k con la probabilidad de la binomial negativa (comparable con la Tabla top-k).
# (3) Intervalos por remuestreo de bloques de semanas para la captura territorial 2024 -> 2025.
fam <- function(x) { p <- sub("^([A-Za-z]*).*$", "\\1", x); ifelse(p == "", "Numérico", toupper(p)) }
ev <- ev %>% mutate(familia = fam(COMPONENTE_FALLADO))
top_f <- ev %>% filter(ubicado) %>% count(familia, sort = TRUE) %>% filter(n >= 500) %>% pull(familia)
ev <- ev %>% mutate(familia_g = ifelse(familia %in% top_f, familia, "Otras"))
ok <- ev %>% filter(ubicado, fin > s0, ini < s1)
c_end <- as.POSIXct(corte + 7, tz = "UTC")
ent <- ev %>% filter(ubicado, ini < c_end, ini >= s0 - days(365)) %>%
  mutate(obs = pmin(as.numeric(difftime(fin, ini, units = "hours")), as.numeric(difftime(c_end, ini, units = "hours"))), evento = as.integer(fin <= c_end))
km_fun <- function(d) { k <- survfit(Surv(obs, evento) ~ 1, data = d); tt <- c(0, k$time); ss <- c(1, k$surv)
  S <- function(x) ss[findInterval(x, tt)]
  function(a, H = 168) sapply(a, function(a0) { g <- seq(a0, a0 + H, by = 0.5); sum(S(g[-1])) * 0.5 / max(S(a0), 1e-6) }) }
m_pool <- km_fun(ent)
m_fam <- lapply(split(ent, ent$familia_g), km_fun)
dur_fam <- ent %>% group_by(familia_g) %>% summarise(eventos = n(), censurados = sum(evento == 0),
  mediana_h = median(obs[evento == 1]), pct_mas_24h = 100 * mean(obs > 24), .groups = "drop") %>% arrange(desc(eventos))
print(dur_fam, n = 30)
cierres <- tibble(semana = semanas, cierre = as.POSIXct(semanas + 7, tz = "UTC"))
ab <- bind_rows(lapply(seq_len(nrow(cierres)), function(k) { c0 <- cierres$cierre[k]
  ok %>% filter(ini < c0, fin > c0) %>% transmute(id_cuadrante, semana_sig = cierres$semana[k] + 7, NU = USUARIOS_AFECTADOS, familia_g,
    transcurrido = as.numeric(difftime(c0, ini, units = "hours")),
    h_real = pmin(as.numeric(difftime(fin, c0, units = "hours")), 168)) }))
ab$h_pool <- m_pool(ab$transcurrido)
ab$h_fam <- NA_real_
for (g in names(m_fam)) { i <- ab$familia_g == g; if (any(i)) ab$h_fam[i] <- m_fam[[g]](ab$transcurrido[i]) }
ab <- ab %>% mutate(mes = as.Date(floor_date(semana_sig, "month"))) %>% left_join(ut, by = "mes")
agg <- ab %>% group_by(id_cuadrante, semana = semana_sig) %>%
  summarise(obs = sum(NU * h_real / UT), km = sum(NU * h_pool / UT), km_fam = sum(NU * h_fam / UT), .groups = "drop")
tr_a <- filter(agg, semana <= corte); te_a <- filter(agg, semana > corte)
k_pool <- sum(tr_a$obs) / sum(tr_a$km); k_fam <- sum(tr_a$obs) / sum(tr_a$km_fam)
te_a <- te_a %>% mutate(km_cal = k_pool * km, km_fam_cal = k_fam * km_fam)
# completar con ceros todas las observaciones de prueba para que la métrica sea comparable con la Tabla del arrastre
grid <- expand_grid(id_cuadrante = unique(panel$id_cuadrante), semana = semanas[semanas > corte])
te_g <- grid %>% left_join(te_a, by = c("id_cuadrante", "semana")) %>% mutate(across(c(obs, km, km_fam, km_cal, km_fam_cal), ~ coalesce(.x, 0)))
arr_fam <- tibble(pronostico = c("Kaplan-Meier común", "Kaplan-Meier común calibrado", "Kaplan-Meier por familia", "Kaplan-Meier por familia calibrado", "Cero"),
  RMSE = c(rmse(te_g$obs - te_g$km), rmse(te_g$obs - te_g$km_cal), rmse(te_g$obs - te_g$km_fam), rmse(te_g$obs - te_g$km_fam_cal), rmse(te_g$obs)),
  correlacion = c(cor(te_g$obs, te_g$km), cor(te_g$obs, te_g$km_cal), cor(te_g$obs, te_g$km_fam), cor(te_g$obs, te_g$km_fam_cal), NA),
  suma_pron_sobre_obs = c(sum(te_g$km), sum(te_g$km_cal), sum(te_g$km_fam), sum(te_g$km_fam_cal), 0) / sum(te_g$obs))
# horas por evento: error absoluto medio de la duración residual dentro de la semana
ev_err <- ab %>% filter(semana_sig > corte) %>% summarise(n = n(), MAE_comun = mean(abs(h_real - h_pool)), MAE_familia = mean(abs(h_real - h_fam)),
  sesgo_comun = mean(h_pool - h_real), sesgo_familia = mean(h_fam - h_real))
te_g$cero <- 0
dm_fam <- compara(te_g$semana, te_g$obs, te_g, list(c("km_fam_cal", "km_cal"), c("km_fam_cal", "cero"), c("km_cal", "cero")))
saveRDS(te_g %>% select(id_cuadrante, semana, km_fam_cal), file.path(SAL, "pred_arrastre_familia.rds"))
cat("\n(1) Arrastre con duración por familia\n"); print(arr_fam); print(ev_err); print(dm_fam); cat("k común:", k_pool, " k familia:", k_fam, "\n")

# (2) top-k semanal con la binomial negativa
d0 <- prepara("SAIDI") %>% filter(if_all(all_of(vars_occ), ~ !is.na(.)))
tr0 <- filter(d0, semana <= corte); te0 <- filter(d0, semana > corte)
hist <- tr0 %>% group_by(id_cuadrante) %>% summarise(tasa = mean(hubo_falla), media_n = mean(n_eventos), .groups = "drop")
add_h <- function(x) x %>% left_join(hist, by = "id_cuadrante") %>% mutate(tasa = coalesce(tasa, mean(tr0$hubo_falla)),
  media_n = coalesce(media_n, mean(tr0$n_eventos)), log_media_n = log(media_n + 0.01))
tr0 <- add_h(tr0); te0 <- add_h(te0)
m_nbh <- glm.nb(as.formula(paste("n_eventos ~", paste(vars_occ, collapse = " + "), "+ log_media_n")), data = tr0); thh <- m_nbh$theta
rf_o <- ranger(as.formula(paste("factor(hubo_falla) ~", paste(vars_occ, collapse = " + "))), data = tr0, probability = TRUE, num.trees = 500, seed = 123)
te0$p_bn <- 1 - (thh / (thh + predict(m_nbh, te0, type = "response")))^thh
te0$p_rf <- predict(rf_o, te0)$predictions[, "1"]
topk <- function(v, k) te0 %>% group_by(semana) %>% mutate(r = rank(-.data[[v]] - 1e-9 * tasa, ties.method = "random")) %>%
  summarise(aciertos = sum(hubo_falla[r <= k]) / k, SAIDI_capt = sum(SAIDI[r <= k]) / sum(SAIDI), SAIFI_capt = sum(SAIFI[r <= k]) / sum(SAIFI), .groups = "drop") %>%
  summarise(precision = mean(aciertos), SAIDI_capturado = mean(SAIDI_capt, na.rm = TRUE), SAIFI_capturado = mean(SAIFI_capt, na.rm = TRUE)) %>%
  mutate(modelo = v, k = k)
set.seed(123); tab_topk_bn <- bind_rows(lapply(c(10, 30), function(k) bind_rows(lapply(c("p_bn", "p_rf", "tasa"), topk, k = k))))
cat("\n(2) Top-k con la binomial negativa\n"); print(tab_topk_bn)

# (3) captura territorial con intervalos por remuestreo de bloques de cuatro semanas, dentro de cada año
pnl <- panel %>% mutate(anio = as.integer(format(semana, "%Y")))
cap_boot <- bind_rows(lapply(c("SAIDI", "SAIFI"), function(ind) {
  M <- lapply(c(2024, 2025), function(a) { w <- pnl %>% filter(anio == a) %>% select(id_cuadrante, semana, y = all_of(ind)) %>%
    pivot_wider(names_from = semana, values_from = y, values_fill = 0); m <- as.matrix(w[, -1]); rownames(m) <- w$id_cuadrante; m })
  ids <- intersect(rownames(M[[1]]), rownames(M[[2]])); M <- lapply(M, function(m) m[ids, ])
  cap <- function(y24, y25, k) c(hist = sum(y25[order(-y24)][1:k]) / sum(y25), opt = sum(sort(y25, decreasing = TRUE)[1:k]) / sum(y25))
  bb <- function(m, l = 4) { T <- ncol(m); ini <- sample(1:(T - l + 1), ceiling(T / l), replace = TRUE); s <- unlist(lapply(ini, function(i) i:(i + l - 1)))[1:T]; rowSums(m[, s]) }
  set.seed(123)
  bind_rows(lapply(c(10, 30), function(k) {
    est <- cap(rowSums(M[[1]]), rowSums(M[[2]]), k)
    r <- t(replicate(B_BOOT, cap(bb(M[[1]]), bb(M[[2]]), k)))
    tibble(indicador = ind, k = k, captura_hist = 100 * est["hist"], li_hist = 100 * quantile(r[, "hist"], .025), ls_hist = 100 * quantile(r[, "hist"], .975),
           captura_opt = 100 * est["opt"], li_opt = 100 * quantile(r[, "opt"], .025), ls_opt = 100 * quantile(r[, "opt"], .975),
           razon = est["hist"] / est["opt"], li_razon = quantile(r[, "hist"] / r[, "opt"], .025), ls_razon = quantile(r[, "hist"] / r[, "opt"], .975),
           prob_supera_aleatorio = mean(r[, "hist"] > k / length(ids)))
  }))
}))
cat("\n(3) Captura territorial con intervalos\n"); print(cap_boot, width = 200)
saveRDS(list(dur_fam = dur_fam, arr_fam = arr_fam, ev_err = ev_err, dm_fam = dm_fam, k = c(comun = k_pool, familia = k_fam),
             topk_bn = tab_topk_bn, cap_boot = cap_boot), file.path(SAL, "resultados_etapa5_14.rds"))
cat("Listo\n")
