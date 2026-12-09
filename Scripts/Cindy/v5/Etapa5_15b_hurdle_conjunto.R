# Etapa5_15b: modelo de dos partes estimado de forma conjunta (hurdle log-normal) con efectos aleatorios de cuadrante
# correlacionados entre la parte de ocurrencia y la de magnitud (trabajo futuro propuesto en la discusión).
# Se estima con brms (Stan) sobre el entrenamiento y se evalúa en las 16 semanas de prueba frente a los pronósticos de
# Etapa5_13 (dos partes, Tweedie y pronóstico separado).
# Uso: Rscript Etapa5_15b_hurdle_conjunto.R <panel_ndvi_locf.rds> <dir_salida> <dir_e513>   (UBICACION_DATA = Data_Project)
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

suppressPackageStartupMessages(library(brms))
E513 <- a[3]; ITER <- as.integer(Sys.getenv("ITER_BRMS", "1000")); CHAINS <- as.integer(Sys.getenv("CHAINS_BRMS", "2"))
d <- prepara("SAIDI") %>% filter(if_all(all_of(unique(c(vars_ea, vars_occ))), ~ !is.na(.)))
xs <- unique(c(vars_ea, vars_occ))
tr <- filter(d, semana <= corte); te <- filter(d, semana > corte)
mu_x <- sapply(tr[xs], mean); sd_x <- sapply(tr[xs], sd)
estd <- function(x) { for (v in xs) x[[v]] <- (x[[v]] - mu_x[v]) / sd_x[v]; x }
trz <- estd(tr); tez <- estd(te)
f_hu <- bf(as.formula(paste("y ~", paste(vars_ea, collapse = " + "), "+ (1 | p | id_cuadrante)")),
           as.formula(paste("hu ~", paste(vars_occ, collapse = " + "), "+ (1 | p | id_cuadrante)")))
pri <- c(prior(normal(0, 2), class = "b"), prior(normal(0, 2), class = "b", dpar = "hu"))
t0 <- Sys.time()
m <- brm(f_hu, data = trz, family = hurdle_lognormal(), prior = pri, chains = CHAINS, iter = ITER, warmup = ITER / 2,
         cores = CHAINS, seed = 123, refresh = 50, backend = "rstan", control = list(adapt_delta = 0.9))
cat("Tiempo de estimación:", format(Sys.time() - t0), "\n")
print(summary(m))
dr <- as_draws_df(m)
rho <- dr[["cor_id_cuadrante__Intercept__hu_Intercept"]]
cor_re <- tibble(correlacion_media = mean(rho), ic_inf = unname(quantile(rho, .025)), ic_sup = unname(quantile(rho, .975)),
                 sd_magnitud = mean(dr[["sd_id_cuadrante__Intercept"]]), sd_ocurrencia = mean(dr[["sd_id_cuadrante__hu_Intercept"]]),
                 rhat_max = max(rhat(m), na.rm = TRUE), ess_min = min(neff_ratio(m), na.rm = TRUE) * ndraws(m))
cat("\nCorrelación de los efectos de cuadrante (magnitud, prob. de cero)\n"); print(cor_re)
# pronóstico en prueba: E[y] = (1 - hu) * exp(mu + sigma^2 / 2), media posterior
ep <- colMeans(posterior_epred(m, newdata = tez, allow_new_levels = TRUE))
p_falla <- 1 - colMeans(posterior_epred(m, newdata = tez, dpar = "hu", allow_new_levels = TRUE))
te$hurdle_conjunto <- ep; te$p_conjunto <- p_falla
pt <- readRDS(file.path(E513, "resultados_etapa5_13.rds"))$pred_test
fam <- readRDS(file.path(sub("e513$", "e514", E513), "pred_arrastre_familia.rds"))
cmp <- te %>% select(id_cuadrante, semana, hurdle_conjunto, p_conjunto, hubo_falla) %>% inner_join(pt, by = c("id_cuadrante", "semana")) %>%
  left_join(fam, by = c("id_cuadrante", "semana")) %>% mutate(separado_fam = coalesce(km_fam_cal, 0) + nuevo_hat)
mods <- c(media = "Media del cuadrante", dos_partes = "Dos partes (estimación separada)", tweedie = "Tweedie",
          separado_fam = "Arrastre por familia + nuevos", hurdle_conjunto = "Dos partes conjunto (efectos correlacionados)")
tab <- bind_rows(lapply(names(mods), function(v) tibble(modelo = mods[v], RMSE = rmse(cmp$y - cmp[[v]]), MAE = mean(abs(cmp$y - cmp[[v]])),
                                                        sesgo = mean(cmp[[v]] - cmp$y)))) %>% mutate(n = nrow(cmp))
dm <- compara(cmp$semana, cmp$y, cmp, list(c("hurdle_conjunto", "dos_partes"), c("hurdle_conjunto", "media"),
                                          c("hurdle_conjunto", "tweedie"), c("hurdle_conjunto", "separado_fam")))
auc_c <- as.numeric(auc(roc(cmp$hubo_falla, cmp$p_conjunto, quiet = TRUE)))
cat("\nPronóstico en prueba (SAIDI, escala original)\n"); print(tab); print(dm); cat("AUC de la parte de ocurrencia:", auc_c, "\n")
saveRDS(list(cor_re = cor_re, tab = tab, dm = dm, auc = auc_c, fijos = fixef(m), n_train = nrow(trz), iter = ITER, chains = CHAINS),
        file.path(SAL, "resultados_etapa5_15b.rds"))
cat("Listo\n")
