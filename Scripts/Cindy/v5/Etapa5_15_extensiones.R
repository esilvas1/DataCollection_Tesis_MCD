# Etapa5_15: desarrollo de las líneas de trabajo futuro que pueden abordarse con los datos disponibles (dic. 2026)
#  (A) Dependencia espacio-temporal formal: modelo de Durbin espacial en el corte transversal y panel espacial
#      dinámico con efectos fijos (rezago espacial contemporáneo, rezago propio y rezago espacio-temporal).
#  (B) Eventos recurrentes: modelo de Andersen-Gill para los tiempos de falla de cada cuadrante y modelo de riesgo
#      en tiempo discreto con el tiempo transcurrido desde la última falla.
#  (C) Duración residual del arrastre con un modelo de riesgos proporcionales (Cox) estratificado por familia.
#  (D) Términos estacionales explícitos (armónicos de la semana del año).
#  (F) Ablación controlada: magnitud con el bloque de impacto posterior (cota superior del ajuste).
#  (G) Densidad de usuarios por kilómetro de red y signo de la longitud de red en el corte transversal (dentro de A).
#  (H) Controles automáticos de calidad de las variables integradas.
#  (El modelo de dos partes conjunto con efectos aleatorios correlacionados está en Etapa5_15b.)
# Uso: Rscript Etapa5_15_extensiones.R <panel_ndvi_locf.rds> <dir_salida> <dir_e513> <dir_e514>   (UBICACION_DATA = Data_Project)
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

suppressPackageStartupMessages({ library(spatialreg) })
E513 <- a[3]; E514 <- a[4]; R <- list()
PARTES <- strsplit(Sys.getenv("PARTES", "A,A2,B,C,D,F,H"), ",")[[1]]
mej <- function(e_a, e_b) 100 * (1 - rmse(e_a) / rmse(e_b))
auc_f <- function(y, p) as.numeric(auc(roc(y, p, quiet = TRUE)))

# ================================================================ (A) espacio-tiempo
if ("A" %in% PARTES) {
  # (A1) corte transversal: misma construcción de Etapa5_09 + Durbin espacial (SDM) y Durbin espacial del error (SDEM)
  preds_cs <- c("n_elementos", "prop_transformadores", "longitud_red_km", "densidad_terminales", "prop_estrato_1", "prop_estrato_2",
                "prop_no_residencial", "ndvi_promedio", "dist_sismo_prom_km", "precip_promedio")
  pt <- tibble(semana = semanas) %>% mutate(t = row_number(), w = t / (length(semanas) * (length(semanas) + 1) / 2)) %>% select(semana, w)
  cs <- panel %>% left_join(pt, by = "semana") %>% group_by(id_cuadrante) %>%
    summarise(SAIDI_ponderado = sum(SAIDI * w, na.rm = TRUE) / sum(w[!is.na(SAIDI)]), SAIFI_ponderado = sum(SAIFI * w, na.rm = TRUE) / sum(w[!is.na(SAIFI)]),
              across(c(n_elementos, prop_transformadores, longitud_red_km, densidad_terminales, prop_estrato_1, prop_estrato_2, prop_no_residencial,
                       cantidad_usuarios_cuadrante), first),
              ndvi_promedio = mean(ndvi_semanal, na.rm = TRUE), dist_sismo_prom_km = mean(dist_sismo_min_km_r50, na.rm = TRUE),
              precip_promedio = mean(precip_total_semana, na.rm = TRUE), .groups = "drop")
  cs_sf <- cu %>% select(id_cuadrante) %>% left_join(cs, by = "id_cuadrante") %>% filter(!is.na(SAIDI_ponderado)) %>% filter(if_all(all_of(preds_cs), ~ !is.na(.)))
  lw <- nb2listw(subset(nb_q, cu$id_cuadrante %in% cs_sf$id_cuadrante), style = "W", zero.policy = TRUE)
  Wcs <- listw2mat(lw); dp <- st_drop_geometry(cs_sf)
  bloque <- cut(rank(st_coordinates(suppressWarnings(st_centroid(cs_sf)))[, 2]), 5, labels = FALSE)
  sdm_cs <- function(yp) {
    f <- as.formula(paste(yp, "~", paste(preds_cs, collapse = " + "))); environment(f) <- environment()
    ols <- lm(f, data = dp); sar <- lagsarlm(f, data = dp, listw = lw, zero.policy = TRUE); sem <- errorsarlm(f, data = dp, listw = lw, zero.policy = TRUE)
    sdm <- lagsarlm(f, data = dp, listw = lw, zero.policy = TRUE, Durbin = TRUE); sdem <- errorsarlm(f, data = dp, listw = lw, zero.policy = TRUE, Durbin = TRUE)
    slx <- lmSLX(f, data = dp, listw = lw, zero.policy = TRUE)
    lr <- function(a, b) { s <- 2 * (as.numeric(logLik(a)) - as.numeric(logLik(b))); k <- attr(logLik(a), "df") - attr(logLik(b), "df")
      c(LR = s, gl = k, p = pchisq(s, k, lower.tail = FALSE)) }
    pruebas <- bind_rows(c(prueba = "SDM frente a SAR (theta = 0)", lr(sdm, sar)), c(prueba = "SDM frente a SEM (factor común)", lr(sdm, sem)),
                         c(prueba = "SDM frente a OLS", lr(sdm, ols)), c(prueba = "SDEM frente a SEM", lr(sdem, sem))) %>% mutate(across(-prueba, as.numeric))
    set.seed(123); imp <- summary(impacts(sdm, listw = lw, R = 1000), zstats = TRUE, short = TRUE)
    impactos <- tibble(variable = preds_cs, directo = imp$res$direct, indirecto = imp$res$indirect, total = imp$res$total,
                       p_directo = imp$pzmat[, "Direct"], p_indirecto = imp$pzmat[, "Indirect"], p_total = imp$pzmat[, "Total"])
    cv <- bind_rows(lapply(1:5, function(b) {
      ia <- which(bloque != b); a <- dp[ia, ]; en_b <- bloque == b
      lwa <- mat2listw(Wcs[ia, ia] / pmax(rowSums(Wcs[ia, ia]), 1e-12), style = "W", zero.policy = TRUE)
      sd_a <- lagsarlm(f, data = a, listw = lwa, zero.policy = TRUE, Durbin = TRUE)
      X <- model.matrix(f, dp); WX <- Wcs %*% X[, -1]; colnames(WX) <- paste0("lag.", colnames(X)[-1])
      Z <- cbind(X, WX); bz <- coef(sd_a)[colnames(Z)]; bz[is.na(bz)] <- 0
      xb <- solve(diag(nrow(dp)) - sd_a$rho * Wcs, Z %*% bz)
      tibble(y = dp[[yp]][en_b], media = mean(a[[yp]]), SDM = xb[en_b], OLS = predict(lm(f, data = a), dp[en_b, ]))
    }))
    r2cv <- function(p) 1 - sum((cv$y - p)^2) / sum((cv$y - cv$media)^2)
    list(AIC = c(OLS = AIC(ols), SAR = AIC(sar), SEM = AIC(sem), SLX = AIC(slx), SDM = AIC(sdm), SDEM = AIC(sdem)),
         rho_sdm = sdm$rho, pruebas = pruebas, impactos = impactos, R2_cv = c(OLS = r2cv(cv$OLS), SDM = r2cv(cv$SDM)),
         moran_res_sdm = moran.test(residuals(sdm), lw, zero.policy = TRUE)$p.value)
  }
  R$sdm <- lapply(c(SAIDI = "SAIDI_ponderado", SAIFI = "SAIFI_ponderado"), sdm_cs)
  cat("\n(A1) Durbin espacial\n"); print(lapply(R$sdm, function(x) x[c("AIC", "rho_sdm", "pruebas", "R2_cv", "moran_res_sdm")])); print(lapply(R$sdm, `[[`, "impactos"))

  # (G) densidad de usuarios por km de red: ¿el signo negativo de la longitud de red refleja escala o densidad?
  dp <- dp %>% mutate(usuarios_km = cantidad_usuarios_cuadrante / pmax(longitud_red_km, 0.1))
  dens <- bind_rows(lapply(c(SAIDI = "SAIDI_ponderado", SAIFI = "SAIFI_ponderado"), function(yp) {
    f0 <- as.formula(paste(yp, "~", paste(preds_cs, collapse = " + ")))
    f1 <- update(f0, . ~ . + log1p(usuarios_km)); f2 <- update(f0, . ~ . - n_elementos + log1p(usuarios_km))
    s <- function(m, v) { k <- summary(m)$coefficients; if (v %in% rownames(k)) k[v, c(1, 4)] else c(NA, NA) }
    bind_rows(lapply(list(`Base` = lm(f0, dp), `Base + log(1 + usuarios por km)` = lm(f1, dp), `Sin n_elementos + log(1 + usuarios por km)` = lm(f2, dp)), function(m)
      tibble(coef_longitud = s(m, "longitud_red_km")[1], p_longitud = s(m, "longitud_red_km")[2],
             coef_n_elementos = s(m, "n_elementos")[1], p_n_elementos = s(m, "n_elementos")[2],
             coef_log_usuarios_km = s(m, "log1p(usuarios_km)")[1], p_log_usuarios_km = s(m, "log1p(usuarios_km)")[2],
             R2 = summary(m)$r.squared, vif_longitud = car::vif(m)["longitud_red_km"])), .id = "especificacion") %>% mutate(indicador = yp)
  }))
  R$densidad <- dens; R$cor_longitud <- c(cor_longitud_elementos = cor(dp$longitud_red_km, dp$n_elementos),
                                          cor_longitud_usuarios_km = cor(dp$longitud_red_km, log1p(dp$usuarios_km)))
  cat("\n(G) Densidad de usuarios\n"); print(dens, width = 250); print(R$cor_longitud)

}
if ("A2" %in% PARTES) {
  # (A2) panel espacial dinámico con efectos fijos: y_t = rho W y_t + X_t beta + alpha + e_t, con X_t que incluye
  # log(1 + y_{t-1}) y W log(1 + y_{t-1}); estimación por máxima verosimilitud concentrada sobre el entrenamiento.
  ids <- colnames(W); ev_W <- Re(eigen(W, only.values = TRUE)$values)
  panel_sp <- function(Y) {
    vx <- setdiff(c(paste0(vars_clima, "_l1"), "precip_ma4_l1", "ly_lag1", "ly_vec_lag1"), character(0))
    dd <- prepara(Y) %>% filter(if_all(all_of(vx), ~ !is.na(.))) %>% filter(id_cuadrante %in% ids)
    sem_ok <- dd %>% count(semana) %>% filter(n == length(ids)) %>% pull(semana)
    dd <- dd %>% filter(semana %in% sem_ok) %>% arrange(semana, match(id_cuadrante, ids))
    trn <- filter(dd, semana <= corte); tst <- filter(dd, semana > corte); Tt <- n_distinct(trn$semana); N <- length(ids)
    dm <- function(x) x - ave(x, trn$id_cuadrante)
    yt <- dm(trn$log_y); Xt <- sapply(vx, function(v) dm(trn[[v]]))
    Wy <- as.vector(sapply(split(yt, trn$semana), function(z) W %*% z))
    ll <- function(r) { z <- yt - r * Wy; b <- qr.coef(qr(Xt), z); e <- z - Xt %*% b
      -(N * Tt / 2) * log(sum(e^2) / (N * Tt)) + Tt * sum(log(1 - r * ev_W)) }
    op <- optimize(ll, c(max(-0.99, 1 / min(ev_W) + 1e-3), 0.99), maximum = TRUE); r <- op$maximum
    h <- 1e-3; se_r <- sqrt(-1 / ((ll(r + h) - 2 * ll(r) + ll(r - h)) / h^2))
    b <- qr.coef(qr(Xt), yt - r * Wy)
    Wy_raw <- as.vector(sapply(split(trn$log_y, trn$semana), function(z) W %*% z))
    alfa <- as.vector(tapply(as.vector(trn$log_y - r * Wy_raw - as.matrix(trn[vx]) %*% b), trn$id_cuadrante, mean)[ids])
    b0 <- qr.coef(qr(Xt), yt); alfa0 <- as.vector(tapply(as.vector(trn$log_y - as.matrix(trn[vx]) %*% b0), trn$id_cuadrante, mean)[ids])
    A <- solve(diag(N) - r * W)
    pr <- bind_rows(lapply(split(tst, tst$semana), function(s) { s <- s[match(ids, s$id_cuadrante), ]; X <- as.matrix(s[vx])
      tibble(id_cuadrante = ids, semana = s$semana, log_y = s$log_y, sp = as.vector(A %*% (alfa + X %*% b)), fe = as.vector(alfa0 + X %*% b0)) }))
    pr <- pr %>% left_join(trn %>% group_by(id_cuadrante) %>% summarise(media = mean(log_y), .groups = "drop"), by = "id_cuadrante")
    list(rho = r, se_rho = se_r, LR_rho0 = 2 * (op$objective - ll(0)), p_rho0 = pchisq(2 * (op$objective - ll(0)), 1, lower.tail = FALSE),
         coef = b, coef_sin_rho = b0, n_train = nrow(trn), semanas_train = Tt, n_test = nrow(pr), semanas_test = n_distinct(pr$semana),
         rmse = c(espacial_dinamico = rmse(pr$log_y - pr$sp), FE_sin_rezago_contemporaneo = rmse(pr$log_y - pr$fe), media = rmse(pr$log_y - pr$media)),
         dm = compara(pr$semana, pr$log_y, pr, list(c("sp", "fe"), c("sp", "media"), c("fe", "media"))),
         impacto_lp = { k <- "ly_lag1"; c(directo = mean(diag(A)) * b[k], total = mean(rowSums(A)) * b[k]) })
  }
  R$panel_esp <- lapply(c(SAIDI = "SAIDI", SAIFI = "SAIFI"), panel_sp)
  cat("\n(A2) Panel espacial dinámico\n"); print(lapply(R$panel_esp, function(x) x[c("rho", "se_rho", "LR_rho0", "p_rho0", "rmse", "dm", "n_test")]))
}

# ================================================================ (B) eventos recurrentes
if ("B" %in% PARTES) {
  d0 <- prepara("SAIDI") %>% filter(if_all(all_of(vars_occ), ~ !is.na(.))) %>% group_by(id_cuadrante) %>% arrange(semana) %>%
    mutate(idx = row_number(), ult = cummax(ifelse(hubo_falla == 1, idx, 0)), ult_prev = dplyr::lag(ult, 1, default = 0),
           semanas_desde = ifelse(ult_prev > 0, idx - ult_prev, NA), sin_historia = as.integer(is.na(semanas_desde)),
           log_semanas_desde = log(coalesce(semanas_desde, idx)),
           fallas_4 = zoo::rollsumr(dplyr::lag(hubo_falla, 1, default = 0), 4, fill = NA), fallas_12 = zoo::rollsumr(dplyr::lag(hubo_falla, 1, default = 0), 12, fill = NA),
           eventos_4 = zoo::rollsumr(dplyr::lag(n_eventos, 1, default = 0), 4, fill = NA)) %>% ungroup() %>%
    mutate(fallas_4 = coalesce(fallas_4, 0), fallas_12 = coalesce(fallas_12, 0), eventos_4 = coalesce(eventos_4, 0))
  tr0 <- filter(d0, semana <= corte); te0 <- filter(d0, semana > corte)
  hist <- tr0 %>% group_by(id_cuadrante) %>% summarise(tasa = mean(hubo_falla), media_n = mean(n_eventos), .groups = "drop")
  add_h <- function(x) x %>% left_join(hist, by = "id_cuadrante") %>% mutate(tasa = coalesce(tasa, mean(tr0$hubo_falla)),
    media_n = coalesce(media_n, mean(tr0$n_eventos)), log_media_n = log(media_n + 0.01))
  tr0 <- add_h(tr0); te0 <- add_h(te0)
  fx <- paste(vars_occ, collapse = " + "); fr <- "log_semanas_desde + sin_historia + fallas_4 + fallas_12"
  m_nbh <- glm.nb(as.formula(paste("n_eventos ~", fx, "+ log_media_n")), data = tr0)
  m_nbr <- glm.nb(as.formula(paste("n_eventos ~", fx, "+ log_media_n +", fr)), data = tr0)
  m_lgr <- glm(as.formula(paste("hubo_falla ~", fx, "+ log_media_n +", fr)), data = tr0, family = binomial)
  pnb <- function(m, x) { mu <- predict(m, x, type = "response"); 1 - (m$theta / (m$theta + mu))^m$theta }
  # Andersen-Gill: proceso de conteo en tiempo calendario con todas las fallas ubicadas; intervalos cortados en cada falla
  # y en el inicio de cada semana para actualizar las covariables (conocidas al inicio de la semana)
  evq <- ev %>% filter(ubicado, ini >= s0, ini < s1) %>% transmute(id_cuadrante, th = as.numeric(difftime(ini, s0, units = "hours"))) %>%
    group_by(id_cuadrante) %>% mutate(th = th + (row_number() - 1) * 1e-4) %>% ungroup()
  wk <- d0 %>% transmute(id_cuadrante, semana, w0 = as.numeric(difftime(as.POSIXct(semana, tz = "UTC"), s0, units = "hours")), w1 = w0 + 168)
  ag <- bind_rows(lapply(split(wk, wk$id_cuadrante), function(w) {
    e <- sort(evq$th[evq$id_cuadrante == w$id_cuadrante[1]])
    bind_rows(lapply(seq_len(nrow(w)), function(i) { ee <- e[e > w$w0[i] & e <= w$w1[i]]; cuts <- c(w$w0[i], ee, w$w1[i]); cuts <- unique(cuts)
      tibble(id_cuadrante = w$id_cuadrante[i], semana = w$semana[i], start = head(cuts, -1), stop = tail(cuts, -1),
             status = as.integer(tail(cuts, -1) %in% ee)) })) }))
  ag <- ag %>% filter(stop > start) %>% left_join(d0 %>% select(id_cuadrante, semana, all_of(vars_occ), fallas_4, fallas_12, log_semanas_desde, sin_historia), by = c("id_cuadrante", "semana"))
  agt <- filter(ag, semana <= corte)
  m_ag <- coxph(as.formula(paste("Surv(start, stop, status) ~", fx, "+ fallas_4 + fallas_12 + log_semanas_desde + sin_historia + cluster(id_cuadrante)")),
                data = agt, ties = "breslow", control = coxph.control(timefix = FALSE))
  H0 <- basehaz(m_ag, centered = FALSE); dH <- max(H0$hazard) / n_distinct(agt$semana)   # riesgo base medio por semana
  lp_te <- predict(m_ag, newdata = te0 %>% mutate(start = 0, stop = 1, status = 0), type = "lp", reference = "zero")
  P <- list(`Binomial negativa (nivel histórico)` = pnb(m_nbh, te0), `Binomial negativa + historia de fallas` = pnb(m_nbr, te0),
            `Riesgo discreto (logit) + historia de fallas` = predict(m_lgr, te0, type = "response"),
            `Andersen-Gill (riesgo base medio)` = 1 - exp(-dH * exp(lp_te)), `Tasa histórica del cuadrante` = te0$tasa)
  R$recurrentes <- bind_rows(lapply(names(P), function(n) tibble(modelo = n, AUC = auc_f(te0$hubo_falla, P[[n]]), Brier = mean((te0$hubo_falla - P[[n]])^2),
                                                                prob_media = mean(P[[n]])))) %>% mutate(n = nrow(te0), tasa_obs = mean(te0$hubo_falla))
  pp <- as_tibble(lapply(P, function(p) p)); names(pp) <- c("nbh", "nbr", "lgr", "ag", "tasa")
  R$dm_recurrentes <- compara(te0$semana, te0$hubo_falla, pp, list(c("nbr", "nbh"), c("ag", "nbh"), c("lgr", "nbh"), c("ag", "tasa")))
  R$ag_coef <- { s <- summary(m_ag)$coefficients; tibble(variable = rownames(s), HR = exp(s[, "coef"]), se_robusta = s[, "robust se"], p = s[, ncol(s)]) }
  R$ag_n <- c(intervalos = nrow(agt), fallas = sum(agt$status), cuadrantes = n_distinct(agt$id_cuadrante))
  R$nbr_coef <- summary(m_nbr)$coefficients[c("log_semanas_desde", "sin_historia", "fallas_4", "fallas_12"), ]
  R$lr_historia <- { s <- 2 * (as.numeric(logLik(m_nbr)) - as.numeric(logLik(m_nbh))); c(LR = s, p = pchisq(s, 4, lower.tail = FALSE)) }
  cat("\n(B) Eventos recurrentes\n"); print(R$recurrentes); print(R$dm_recurrentes); print(R$ag_coef, n = 40); print(R$nbr_coef); print(R$lr_historia)
}

# ================================================================ (C) Cox para la duración residual del arrastre
if ("C" %in% PARTES) {
  fam <- function(x) { p <- sub("^([A-Za-z]*).*$", "\\1", x); ifelse(p == "", "Numérico", toupper(p)) }
  ev <- ev %>% mutate(familia = fam(COMPONENTE_FALLADO))
  top_f <- ev %>% filter(ubicado) %>% count(familia, sort = TRUE) %>% filter(n >= 500) %>% pull(familia)
  clima_d <- read.csv(file.path(UB, "clima_cuadrante_dia.csv")) %>% transmute(id_cuadrante = as.character(id_cuadrante), fecha = as.Date(FECHA_DIA),
                                                                              lluvia_dia = precipitacion_total_mm, viento_dia = velocidad_viento_ms_max)
  estr <- panel %>% group_by(id_cuadrante) %>% summarise(across(c(densidad_terminales, prop_estrato_1, longitud_red_km), first), .groups = "drop")
  ev <- ev %>% mutate(familia_g = ifelse(familia %in% top_f, familia, "Otras"), fecha = as.Date(ini), hora = hour(ini),
                      noche = as.integer(hora >= 18 | hora < 6), fin_semana = as.integer(wday(ini, week_start = 1) >= 6), log_nu = log(USUARIOS_AFECTADOS)) %>%
    left_join(clima_d, by = c("id_cuadrante", "fecha")) %>% left_join(estr, by = "id_cuadrante") %>%
    mutate(lluvia_dia = coalesce(lluvia_dia, 0), viento_dia = coalesce(viento_dia, median(viento_dia, na.rm = TRUE)),
           log_lluvia = log1p(lluvia_dia), log_long = log(longitud_red_km + 0.1))
  ok <- ev %>% filter(ubicado, fin > s0, ini < s1)
  c_end <- as.POSIXct(corte + 7, tz = "UTC")
  ent <- ev %>% filter(ubicado, ini < c_end, ini >= s0 - days(365), !is.na(densidad_terminales)) %>%
    mutate(obs = pmin(as.numeric(difftime(fin, ini, units = "hours")), as.numeric(difftime(c_end, ini, units = "hours"))), evento = as.integer(fin <= c_end))
  covs <- c("log_nu", "noche", "fin_semana", "log_lluvia", "viento_dia", "densidad_terminales", "prop_estrato_1", "log_long")
  m_cox <- coxph(as.formula(paste("Surv(obs, evento) ~", paste(covs, collapse = " + "), "+ strata(familia_g)")), data = filter(ent, obs > 0), control = coxph.control(timefix = FALSE))
  zph <- cox.zph(m_cox)
  bh <- basehaz(m_cox, centered = FALSE); H_g <- lapply(split(bh, bh$strata), function(b) { tt <- c(0, b$time); hh <- c(0, b$hazard); function(x) hh[findInterval(x, tt)] })
  names(H_g) <- sub("^familia_g=", "", names(H_g))
  b <- coef(m_cox)
  cierres <- tibble(semana = semanas, cierre = as.POSIXct(semanas + 7, tz = "UTC"))
  ab <- bind_rows(lapply(seq_len(nrow(cierres)), function(k) { c0 <- cierres$cierre[k]
    ok %>% filter(ini < c0, fin > c0) %>% transmute(id_cuadrante, semana_sig = cierres$semana[k] + 7, NU = USUARIOS_AFECTADOS, familia_g, across(all_of(covs)),
      transcurrido = as.numeric(difftime(c0, ini, units = "hours")), h_real = pmin(as.numeric(difftime(fin, c0, units = "hours")), 168)) }))
  ab <- ab %>% filter(!is.na(densidad_terminales))
  ab$lp <- as.vector(as.matrix(ab[covs]) %*% b[covs])
  ab$h_cox <- mapply(function(a0, g, lp) { H <- H_g[[g]]; gr <- seq(a0, a0 + 168, by = 0.5); S <- exp(-H(gr) * exp(lp)); sum(S[-1]) * 0.5 / max(S[1], 1e-6) },
                     ab$transcurrido, ab$familia_g, ab$lp)
  ab <- ab %>% mutate(mes = as.Date(floor_date(semana_sig, "month"))) %>% left_join(ut, by = "mes")
  agg <- ab %>% group_by(id_cuadrante, semana = semana_sig) %>% summarise(obs = sum(NU * h_real / UT), cox = sum(NU * h_cox / UT), .groups = "drop")
  k_cox <- with(filter(agg, semana <= corte), sum(obs) / sum(cox))
  grid <- expand_grid(id_cuadrante = unique(panel$id_cuadrante), semana = semanas[semanas > corte])
  fam_p <- readRDS(file.path(E514, "pred_arrastre_familia.rds"))
  te_g <- grid %>% left_join(filter(agg, semana > corte), by = c("id_cuadrante", "semana")) %>% left_join(fam_p, by = c("id_cuadrante", "semana")) %>%
    mutate(across(c(obs, cox, km_fam_cal), ~ coalesce(.x, 0)), cox_cal = k_cox * cox, cero = 0)
  R$cox_arrastre <- tibble(pronostico = c("Kaplan-Meier por familia calibrado", "Cox estratificado por familia", "Cox estratificado por familia calibrado", "Cero"),
    RMSE = c(rmse(te_g$obs - te_g$km_fam_cal), rmse(te_g$obs - te_g$cox), rmse(te_g$obs - te_g$cox_cal), rmse(te_g$obs)),
    correlacion = c(cor(te_g$obs, te_g$km_fam_cal), cor(te_g$obs, te_g$cox), cor(te_g$obs, te_g$cox_cal), NA),
    suma_pron_sobre_obs = c(sum(te_g$km_fam_cal), sum(te_g$cox), sum(te_g$cox_cal), 0) / sum(te_g$obs))
  R$dm_cox <- compara(te_g$semana, te_g$obs, te_g, list(c("cox_cal", "km_fam_cal"), c("cox_cal", "cero")))
  R$cox_coef <- { s <- summary(m_cox)$coefficients; tibble(variable = rownames(s), HR = exp(s[, "coef"]), se = s[, "se(coef)"], p = s[, "Pr(>|z|)"]) }
  R$cox_zph <- zph$table; R$k_cox <- k_cox; R$cox_n <- c(eventos = sum(ent$obs > 0), censurados = sum(ent$evento == 0 & ent$obs > 0))
  R$cox_concordancia <- summary(m_cox)$concordance
  # pronóstico total separado con el arrastre de Cox
  pt <- readRDS(file.path(E513, "resultados_etapa5_13.rds"))$pred_test
  tot <- pt %>% left_join(te_g %>% select(id_cuadrante, semana, cox_cal, km_fam_cal), by = c("id_cuadrante", "semana")) %>%
    mutate(sep_fam = coalesce(km_fam_cal, 0) + nuevo_hat, sep_cox = coalesce(cox_cal, 0) + nuevo_hat)
  R$total_cox <- tibble(modelo = c("Media del cuadrante", "Tweedie", "Arrastre por familia + nuevos", "Arrastre Cox + nuevos"),
                        RMSE = c(rmse(tot$y - tot$media), rmse(tot$y - tot$tweedie), rmse(tot$y - tot$sep_fam), rmse(tot$y - tot$sep_cox))) %>% mutate(n = nrow(tot))
  R$dm_total_cox <- compara(tot$semana, tot$y, tot, list(c("sep_cox", "sep_fam"), c("sep_cox", "media"), c("sep_cox", "tweedie")))
  cat("\n(C) Cox para la duración residual\n"); print(R$cox_arrastre); print(R$dm_cox); print(R$cox_coef); print(R$cox_zph); print(R$total_cox); print(R$dm_total_cox)
}

# ================================================================ (D) armónicos estacionales
if ("D" %in% PARTES) {
  arm <- function(x) x %>% mutate(sw = as.numeric(format(semana, "%V")), s1 = sin(2 * pi * sw / 52.18), c1 = cos(2 * pi * sw / 52.18),
                                  s2 = sin(4 * pi * sw / 52.18), c2 = cos(4 * pi * sw / 52.18))
  fa <- "+ s1 + c1 + s2 + c2"
  d0 <- prepara("SAIDI") %>% filter(if_all(all_of(vars_occ), ~ !is.na(.))) %>% arm()
  tr0 <- filter(d0, semana <= corte); te0 <- filter(d0, semana > corte)
  hist <- tr0 %>% group_by(id_cuadrante) %>% summarise(media_n = mean(n_eventos), .groups = "drop")
  tr0 <- tr0 %>% left_join(hist, by = "id_cuadrante") %>% mutate(log_media_n = log(media_n + 0.01))
  te0 <- te0 %>% left_join(hist, by = "id_cuadrante") %>% mutate(log_media_n = log(coalesce(media_n, mean(tr0$n_eventos)) + 0.01))
  fx <- paste("n_eventos ~", paste(vars_occ, collapse = " + "), "+ log_media_n")
  m0 <- glm.nb(as.formula(fx), data = tr0); m1 <- glm.nb(as.formula(paste(fx, fa)), data = tr0)
  pnb <- function(m, x) { mu <- predict(m, x, type = "response"); 1 - (m$theta / (m$theta + mu))^m$theta }
  p0 <- pnb(m0, te0); p1 <- pnb(m1, te0)
  lr <- 2 * (as.numeric(logLik(m1)) - as.numeric(logLik(m0)))
  occ <- tibble(componente = "Ocurrencia (binomial negativa)", metrica = "AUC", sin_armonicos = auc_f(te0$hubo_falla, p0), con_armonicos = auc_f(te0$hubo_falla, p1),
                LR_entrenamiento = lr, p_LR = pchisq(lr, 4, lower.tail = FALSE), n = nrow(te0))
  dm_occ <- compara(te0$semana, te0$hubo_falla, tibble(a = p1, b = p0), list(c("a", "b"))) %>% mutate(componente = "Ocurrencia (Brier)")
  mag <- bind_rows(lapply(c("SAIDI", "SAIFI"), function(Y) {
    dF <- prepara(Y) %>% filter(if_all(all_of(vars_ea), ~ !is.na(.)), hubo_falla == 1) %>% arm()
    trF <- filter(dF, semana <= corte); teF <- filter(dF, semana > corte)
    f0 <- paste("log_y ~", paste(vars_ea, collapse = " + ")); m0 <- fe_fit(f0, trF); m1 <- fe_fit(paste(f0, fa), trF)
    teF <- teF %>% mutate(p0 = fe_pred(m0, .), p1 = fe_pred(m1, .)) %>% filter(!is.na(p0))
    an <- anova(m0, m1)
    list(tab = tibble(componente = paste("Magnitud", Y, "(efectos fijos)"), metrica = "RMSE (log)", sin_armonicos = rmse(teF$log_y - teF$p0),
                      con_armonicos = rmse(teF$log_y - teF$p1), LR_entrenamiento = an$F[2], p_LR = an$`Pr(>F)`[2], n = nrow(teF)),
         dm = compara(teF$semana, teF$log_y, teF, list(c("p1", "p0"))) %>% mutate(componente = paste("Magnitud", Y)))
  }))
  R$armonicos <- bind_rows(occ, bind_rows(mag$tab)); R$dm_armonicos <- bind_rows(dm_occ, bind_rows(mag$dm))
  R$coef_armonicos <- summary(m1)$coefficients[c("s1", "c1", "s2", "c2"), ]
  cat("\n(D) Armónicos\n"); print(R$armonicos, width = 200); print(R$dm_armonicos); print(R$coef_armonicos)
}

# ================================================================ (F) ablación: bloque de impacto posterior
if ("F" %in% PARTES) {
  R$ablacion <- bind_rows(lapply(c("SAIDI", "SAIFI"), function(Y) {
    dF <- prepara(Y) %>% filter(if_all(all_of(vars_ea), ~ !is.na(.)), hubo_falla == 1) %>%
      mutate(log_ua = log1p(usuarios_afectados), log_ea = log1p(elementos_afectados))
    trF <- filter(dF, semana <= corte); teF <- filter(dF, semana > corte)
    f0 <- paste("log_y ~", paste(vars_ea, collapse = " + ")); m0 <- fe_fit(f0, trF); m1 <- fe_fit(paste(f0, "+ log_ua + log_ea"), trF)
    md <- trF %>% group_by(id_cuadrante) %>% summarise(media = mean(log_y), .groups = "drop")
    teF <- teF %>% left_join(md, by = "id_cuadrante") %>% mutate(p0 = fe_pred(m0, .), p1 = fe_pred(m1, .)) %>% filter(!is.na(p0), !is.na(media))
    dmx <- compara(teF$semana, teF$log_y, teF, list(c("p1", "p0"), c("p1", "media"), c("p0", "media")))
    tibble(indicador = Y, n = nrow(teF), RMSE_media = rmse(teF$log_y - teF$media), RMSE_ex_ante = rmse(teF$log_y - teF$p0), RMSE_con_impacto = rmse(teF$log_y - teF$p1),
           mejora_ex_ante_vs_media = mej(teF$log_y - teF$p0, teF$log_y - teF$media), mejora_impacto_vs_media = mej(teF$log_y - teF$p1, teF$log_y - teF$media),
           R2_cuadrante_ex_ante = 1 - sum((teF$log_y - teF$p0)^2) / sum((teF$log_y - mean(teF$log_y))^2),
           R2_cuadrante_impacto = 1 - sum((teF$log_y - teF$p1)^2) / sum((teF$log_y - mean(teF$log_y))^2),
           p_dm_impacto_vs_ex_ante = dmx$p[1], ic_inf = dmx$ic_inf[1], ic_sup = dmx$ic_sup[1], mejora_impacto_vs_ex_ante = dmx$mejora_pct[1])
  }))
  cat("\n(F) Ablación\n"); print(R$ablacion, width = 250)
}

# ================================================================ (H) controles automáticos de calidad
if ("H" %in% PARTES) {
  validar_variables <- function(p, reglas, var_espacial, var_constantes, k_salto = 15) {
    rango <- bind_rows(lapply(names(reglas), function(v) { x <- p[[v]]; r <- reglas[[v]]
      tibble(variable = v, control = "Rango plausible", filas_marcadas = sum(x < r[1] | x > r[2], na.rm = TRUE), faltantes = sum(is.na(x)),
             detalle = sprintf("[%s, %s]; observado [%.3g, %.3g]", r[1], r[2], min(x, na.rm = TRUE), max(x, na.rm = TRUE))) }))
    espacial <- bind_rows(lapply(var_espacial, function(v) { s <- p %>% group_by(semana) %>% summarise(sd = sd(.data[[v]], na.rm = TRUE), n_val = n_distinct(.data[[v]]), .groups = "drop")
      tibble(variable = v, control = "Variación entre cuadrantes", filas_marcadas = sum(s$sd == 0 | s$n_val <= 2, na.rm = TRUE), faltantes = NA,
             detalle = sprintf("semanas sin variación espacial: %d de %d", sum(s$sd == 0 | s$n_val <= 2, na.rm = TRUE), nrow(s))) }))
    continuidad <- bind_rows(lapply(var_espacial, function(v) { s <- p %>% group_by(id_cuadrante) %>% arrange(semana) %>%
        mutate(dx = .data[[v]] - dplyr::lag(.data[[v]]), gap = as.numeric(semana - dplyr::lag(semana))) %>% ungroup()
      mad_d <- mad(s$dx, na.rm = TRUE); m <- if (mad_d > 0) sum(abs(s$dx) > k_salto * mad_d, na.rm = TRUE) else NA
      tibble(variable = v, control = "Continuidad temporal", filas_marcadas = m, faltantes = sum(s$gap != 7, na.rm = TRUE),
             detalle = sprintf("saltos > %d MAD de la diferencia semanal; semanas faltantes = %d", k_salto, sum(s$gap != 7, na.rm = TRUE))) }))
    constantes <- bind_rows(lapply(var_constantes, function(v) { s <- p %>% group_by(id_cuadrante) %>% summarise(k = n_distinct(.data[[v]]), .groups = "drop")
      tibble(variable = v, control = "Constancia en el tiempo", filas_marcadas = sum(s$k > 1), faltantes = NA,
             detalle = sprintf("cuadrantes con más de un valor: %d de %d", sum(s$k > 1), nrow(s))) }))
    bind_rows(rango, espacial, continuidad, constantes)
  }
  reglas <- list(temp_media_semana = c(-5, 40), viento_max_semana = c(0, 40), precip_total_semana = c(0, 800), ndvi_semanal = c(-1, 1),
                 n_sismos_r50 = c(0, 500), dist_sismo_min_km_r50 = c(0, 50), longitud_red_km = c(0, 5000), densidad_terminales = c(0, Inf),
                 n_elementos = c(1, Inf), prop_estrato_1 = c(0, 1), prop_estrato_2 = c(0, 1), prop_no_residencial = c(0, 1),
                 SAIDI = c(0, Inf), SAIFI = c(0, Inf), n_eventos = c(0, Inf))
  R$controles <- validar_variables(panel, reglas, var_espacial = c("temp_media_semana", "viento_max_semana", "precip_total_semana", "ndvi_semanal", "dist_sismo_min_km_r50"),
                                   var_constantes = c("longitud_red_km", "densidad_terminales", "n_elementos"))
  # casos marcados: semanas sin variación espacial de la lluvia y distancias al sismo por encima del radio de 50 km
  R$controles_detalle <- list(
    precip_sin_variacion = panel %>% group_by(semana) %>% summarise(valores_distintos = n_distinct(precip_total_semana), media = mean(precip_total_semana), .groups = "drop") %>% filter(valores_distintos <= 2),
    dist_sismo_fuera_radio = panel %>% summarise(filas = sum(dist_sismo_min_km_r50 > 50), pct = 100 * mean(dist_sismo_min_km_r50 > 50),
                                                 con_sismos_en_radio = sum(dist_sismo_min_km_r50 > 50 & n_sismos_r50 > 0), max_km = max(dist_sismo_min_km_r50)))
  print(R$controles_detalle)
  cat("\n(H) Controles\n"); print(R$controles, n = 50, width = 250)
}
saveRDS(R, file.path(SAL, paste0("resultados_etapa5_15_", paste(PARTES, collapse = ""), ".rds")))
cat("\nListo\n")
