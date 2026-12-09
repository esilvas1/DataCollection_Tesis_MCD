# Etapa5_13b (complemento de Etapa5_13): análisis complementarios solicitados en el acta de evaluación (dic. 2026)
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


# Etapa5_13b: dos partes con la probabilidad de falla de la binomial negativa (nivel histórico) e IC de AUC por bloques
d0 <- prepara("SAIDI") %>% filter(if_all(all_of(vars_occ), ~ !is.na(.)))
tr0 <- filter(d0, semana <= corte); te0 <- filter(d0, semana > corte)
hist <- tr0 %>% group_by(id_cuadrante) %>% summarise(tasa = mean(hubo_falla), media_n = mean(n_eventos), .groups = "drop")
add_hist <- function(x) x %>% left_join(hist, by = "id_cuadrante") %>% mutate(tasa = coalesce(tasa, mean(tr0$hubo_falla)),
  media_n = coalesce(media_n, mean(tr0$n_eventos)), log_media_n = log(media_n + 0.01))
tr0 <- add_hist(tr0); te0 <- add_hist(te0)
fx <- paste(vars_occ, collapse = " + ")
m_nbh <- glm.nb(as.formula(paste("n_eventos ~", fx, "+ log_media_n")), data = tr0); thh <- m_nbh$theta
rf_o <- ranger(as.formula(paste("factor(hubo_falla) ~", fx)), data = tr0, probability = TRUE, num.trees = 500, seed = 123)
te0$p_bn <- 1 - (thh / (thh + predict(m_nbh, te0, type = "response")))^thh
te0$p_rf <- predict(rf_o, te0)$predictions[, "1"]
ss <- sort(unique(te0$semana)); idx <- split(seq_len(nrow(te0)), factor(te0$semana, levels = ss)); set.seed(123)
au <- function(p, k) as.numeric(auc(roc(te0$hubo_falla[k], p[k], quiet = TRUE)))
bb <- t(replicate(B_BOOT, { ini <- sample(1:14, 6, replace = TRUE); w <- unlist(lapply(ini, function(i) i:(i + 2)))[1:16]; k <- unlist(idx[w])
  c(au(te0$p_bn, k) - au(te0$p_rf, k), au(te0$p_bn, k) - au(te0$tasa, k)) }))
k_all <- seq_len(nrow(te0))
ic_auc <- tibble(comparacion = c("BN (nivel histórico) vs RF", "BN (nivel histórico) vs tasa histórica"),
  dif_AUC = c(au(te0$p_bn, k_all) - au(te0$p_rf, k_all), au(te0$p_bn, k_all) - au(te0$tasa, k_all)),
  ic_inf = apply(bb, 2, quantile, .025), ic_sup = apply(bb, 2, quantile, .975))
print(ic_auc)
# coeficientes de la BN (razones de tasa) para la lectura del modelo de conteo
cf <- summary(m_nbh)$coefficients; tasas <- tibble(variable = rownames(cf), RT = exp(cf[, 1]), p = cf[, 4]) %>% filter(variable != "(Intercept)")
print(tasas, n = 30)
inc <- function(Y) {
  d <- prepara(Y) %>% filter(if_all(all_of(unique(c(vars_ea, vars_occ))), ~ !is.na(.)))
  tr <- filter(d, semana <= corte); te <- filter(d, semana > corte) %>% add_hist()
  te$p_rf <- predict(rf_o, te)$predictions[, "1"]; te$p_bn <- 1 - (thh / (thh + predict(m_nbh, te, type = "response")))^thh
  tr1 <- filter(tr, hubo_falla == 1); f <- paste("log_y ~", paste(vars_ea, collapse = " + "))
  mf <- fe_fit(f, tr1, TRUE); sm <- mean(exp(resid(mf))); cond <- fe_pred(mf, te); cond <- ifelse(is.na(cond), log1p(mean(tr1$y)), cond)
  mag <- pmax(sm * exp(cond) - 1, 0); te$dp_rf <- te$p_rf * mag; te$dp_bn <- te$p_bn * mag
  md <- tr %>% group_by(id_cuadrante) %>% summarise(media = mean(y), .groups = "drop")
  te <- te %>% left_join(md, by = "id_cuadrante") %>% mutate(media = coalesce(media, mean(tr$y)))
  list(tab = tibble(indicador = Y, modelo = c("Dos partes (RF)", "Dos partes (BN)", "Media"), RMSE = c(rmse(te$y - te$dp_rf), rmse(te$y - te$dp_bn), rmse(te$y - te$media))),
       dm = compara(te$semana, te$y, te, list(c("dp_bn", "media"), c("dp_bn", "dp_rf"))) %>% mutate(indicador = Y))
}
I <- lapply(c("SAIDI", "SAIFI"), inc); print(bind_rows(lapply(I, `[[`, "tab"))); print(bind_rows(lapply(I, `[[`, "dm")))
saveRDS(list(ic_auc = ic_auc, tasas = tasas, incond = bind_rows(lapply(I, `[[`, "tab")), dm = bind_rows(lapply(I, `[[`, "dm")), theta = thh),
        file.path(SAL, "resultados_etapa5_13b.rds"))
