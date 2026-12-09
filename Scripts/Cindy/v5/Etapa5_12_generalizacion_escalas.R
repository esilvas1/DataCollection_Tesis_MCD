# Etapa5_12: evidencias complementarias para la sustentación (observaciones de la directora, nov. 2026)
#  (a) generalización: error de entrenamiento frente a prueba, sesgo y calibración por deciles de los modelos de magnitud;
#      AUC de entrenamiento (OOB) frente a prueba del clasificador; parada de los árboles (grilla de min.node.size).
#  (b) escala temporal: semana frente a quincena y mes (ceros, persistencia, periodos de prueba disponibles).
#  (c) escala espacial: cuadrante frente a bloques de 2 x 2 cuadrantes.
#  (d) más allá del tamaño: aporte de la historia frente a usuarios y elementos de red en la afectación del año siguiente.
# Uso: Rscript Etapa5_12_generalizacion_escalas.R <panel.rds> <dir_salida>
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(zoo); library(sf); library(spdep); library(ranger); library(pROC) })
select <- dplyr::select; filter <- dplyr::filter
a <- commandArgs(TRUE); PANEL <- a[1]; SAL <- a[2]; dir.create(SAL, FALSE, TRUE)
UB <- Sys.getenv("UBICACION_DATA")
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
prepara <- function(Y) {
  panel %>% group_by(id_cuadrante) %>% arrange(semana) %>%
    mutate(y = .data[[Y]], log_y = log1p(y), y_lag1 = dplyr::lag(y, 1), ly_lag1 = log1p(y_lag1),
           precip_ma4 = zoo::rollmeanr(precip_total_semana, k = 4, fill = NA)) %>% ungroup() %>%
    left_join(rezago_esp(panel, Y, TRUE) %>% rename(y_vec_lag1 = val), by = c("id_cuadrante", "semana")) %>%
    left_join(rezago_esp(panel, "ndvi_semanal") %>% rename(ndvi_vecinos = val), by = c("id_cuadrante", "semana")) %>%
    mutate(ly_vec_lag1 = log1p(y_vec_lag1)) %>% group_by(id_cuadrante) %>% arrange(semana) %>%
    mutate(across(all_of(c(vars_clima, "precip_ma4")), ~ dplyr::lag(.x, 1), .names = "{.col}_l1"), hubo_falla_l1 = dplyr::lag(hubo_falla, 1)) %>% ungroup()
}
semanas <- sort(unique(panel$semana)); corte <- semanas[floor(length(semanas) * 0.85)]
rmse <- function(e) sqrt(mean(e^2))
fit_lm <- function(d, fe) { d$id_f <- factor(d$id_cuadrante); lm(as.formula(paste("log_y ~", paste(c(if (fe) "id_f", vars_ea), collapse = " + "))), data = d) }
pred_lm <- function(m, nd) { nd$id_f <- factor(nd$id_cuadrante, levels = m$xlevels$id_f %||% character()); suppressWarnings(predict(m, nd)) }
`%||%` <- function(a, b) if (is.null(a)) b else a

## (a) generalización de los modelos de magnitud --------------------------------------------------------------
GEN <- list(); CAL <- list(); PARADA <- list()
for (Y in c("SAIDI", "SAIFI")) {
  d <- prepara(Y) %>% filter(hubo_falla == 1) %>% filter(if_all(all_of(vars_ea), ~ !is.na(.)))
  tr <- filter(d, semana <= corte); te <- filter(d, semana > corte, id_cuadrante %in% tr$id_cuadrante)
  mp <- fit_lm(tr, FALSE); mf <- fit_lm(tr, TRUE)
  # parada de los árboles: grilla con validación temporal interna (mismo esquema del informe Etapa5_09)
  ss <- sort(unique(tr$semana)); ci <- ss[floor(length(ss) * 0.85)]
  tri <- filter(tr, semana <= ci); vai <- filter(tr, semana > ci); f <- as.formula(paste("log_y ~", paste(vars_ea, collapse = " + ")))
  g <- expand.grid(mtry = c(2, 4, 6, 9, 12, 16), min.node.size = c(5, 10, 20, 50))
  g$rmse_interno_entr <- NA; g$rmse_validacion <- NA
  for (k in seq_len(nrow(g))) { m <- ranger(f, data = tri, num.trees = 500, mtry = g$mtry[k], min.node.size = g$min.node.size[k], seed = 123)
    g$rmse_interno_entr[k] <- rmse(tri$log_y - predict(m, tri)$predictions); g$rmse_validacion[k] <- rmse(vai$log_y - predict(m, vai)$predictions) }
  b <- g[which.min(g$rmse_validacion), ]
  rf <- ranger(f, data = tr, num.trees = 1000, mtry = b$mtry, min.node.size = b$min.node.size, seed = 123)
  PARADA[[Y]] <- g %>% mutate(indicador = Y)
  md <- tr %>% group_by(id_cuadrante) %>% summarise(media = mean(log_y), .groups = "drop")
  te <- te %>% left_join(md, by = "id_cuadrante") %>% mutate(p_pool = pred_lm(mp, .), p_fe = pred_lm(mf, .), p_rf = predict(rf, .)$predictions)
  trp <- tr %>% left_join(md, by = "id_cuadrante") %>% mutate(p_pool = fitted(mp), p_fe = fitted(mf), p_rf = predict(rf, tr)$predictions, p_rf_oob = rf$predictions)
  GEN[[Y]] <- tibble(indicador = Y, modelo = c("Media del cuadrante", "Pooled OLS", "FE cuadrante", "Random Forest"),
    rmse_entrenamiento = c(rmse(trp$log_y - trp$media), rmse(trp$log_y - trp$p_pool), rmse(trp$log_y - trp$p_fe), rmse(trp$log_y - trp$p_rf_oob)),
    rmse_prueba = c(rmse(te$log_y - te$media), rmse(te$log_y - te$p_pool), rmse(te$log_y - te$p_fe), rmse(te$log_y - te$p_rf)),
    sesgo_prueba = c(mean(te$media - te$log_y), mean(te$p_pool - te$log_y), mean(te$p_fe - te$log_y), mean(te$p_rf - te$log_y)),
    media_obs_prueba = mean(te$log_y)) %>% mutate(razon_prueba_entr = rmse_prueba / rmse_entrenamiento, sesgo_rel_pct = 100 * sesgo_prueba / media_obs_prueba)
  CAL[[Y]] <- bind_rows(lapply(c(FE = "p_fe", RF = "p_rf"), function(v) te %>% mutate(decil = ntile(.data[[v]], 10)) %>%
    group_by(decil) %>% summarise(pred = mean(.data[[v]]), obs = mean(log_y), n = n(), .groups = "drop")), .id = "modelo") %>% mutate(indicador = Y)
  attr(GEN[[Y]], "rf") <- b
  cat(Y, "RF elegido: mtry", b$mtry, "nodo", b$min.node.size, "\n")
}
gen <- bind_rows(GEN); cal <- bind_rows(CAL); parada <- bind_rows(PARADA)
print(gen, width = 200)
# clasificador: AUC en entrenamiento (OOB) y en prueba
d <- prepara("SAIDI") %>% filter(if_all(all_of(vars_occ), ~ !is.na(.)))
tr0 <- filter(d, semana <= corte); te0 <- filter(d, semana > corte)
rfo <- ranger(as.formula(paste("factor(hubo_falla) ~", paste(vars_occ, collapse = " + "))), data = tr0, num.trees = 500, probability = TRUE, min.node.size = 50, seed = 123)
lg <- glm(as.formula(paste("hubo_falla ~", paste(vars_occ, collapse = " + "))), data = tr0, family = binomial)
occ <- tibble(modelo = c("Random Forest", "Regresión logística"),
  AUC_entrenamiento = c(as.numeric(auc(tr0$hubo_falla, rfo$predictions[, "1"], quiet = TRUE)), as.numeric(auc(tr0$hubo_falla, fitted(lg), quiet = TRUE))),
  AUC_prueba = c(as.numeric(auc(te0$hubo_falla, predict(rfo, te0)$predictions[, "1"], quiet = TRUE)), as.numeric(auc(te0$hubo_falla, predict(lg, te0, type = "response"), quiet = TRUE))),
  tasa_pred_prueba = c(mean(predict(rfo, te0)$predictions[, "1"]), mean(predict(lg, te0, type = "response"))), tasa_obs_prueba = mean(te0$hubo_falla))
print(occ)

## (b) escala temporal ------------------------------------------------------------------------------------------
esc <- function(lab, per) {
  x <- panel %>% mutate(periodo = per(semana)) %>% group_by(id_cuadrante, periodo) %>%
    summarise(SAIDI = sum(SAIDI), SAIFI = sum(SAIFI), n_sem = n(), .groups = "drop") %>% arrange(id_cuadrante, periodo)
  np <- n_distinct(x$periodo)
  ac <- x %>% group_by(id_cuadrante) %>% summarise(r1 = suppressWarnings(cor(log1p(SAIDI[-1]), log1p(SAIDI[-n()]))), .groups = "drop")
  tibble(escala = lab, periodos = np, periodos_prueba = round(0.15 * np), obs_panel = nrow(x),
         pct_cero = 100 * mean(x$SAIDI == 0), autocorr_mediana = median(ac$r1, na.rm = TRUE))
}
quin <- function(s) min(semanas) + 14 * floor(as.numeric(s - min(semanas)) / 14)
temporal <- bind_rows(esc("Semana", identity), esc("Quincena", quin), esc("Mes", function(s) as.Date(format(s + 3, "%Y-%m-01"))))
print(temporal)

## (c) escala espacial: bloques de 2 x 2 cuadrantes ---------------------------------------------------------------
cen <- st_coordinates(st_centroid(st_geometry(cu))); cu$cx <- cen[, 1]; cu$cy <- cen[, 2]
dx <- median(diff(sort(unique(round(cu$cx, 3))))); dy <- median(diff(sort(unique(round(cu$cy, 3)))))
cu <- cu %>% mutate(col = round((cx - min(cx)) / dx), fil = round((cy - min(cy)) / dy), bloque = paste(col %/% 2, fil %/% 2))
mp <- st_drop_geometry(cu) %>% select(id_cuadrante, bloque)
dm <- panel %>% filter(semana > max(semanas) - 0) # placeholder
esp <- function(lab, key) {
  x <- panel %>% left_join(mp, by = "id_cuadrante") %>% mutate(u = .data[[key]]) %>% group_by(u, semana) %>%
    summarise(SAIDI = sum(SAIDI), .groups = "drop")
  an <- x %>% mutate(an = format(semana, "%Y")) %>% group_by(u, an) %>% summarise(S = sum(SAIDI), .groups = "drop") %>% pivot_wider(names_from = an, values_from = S)
  tibble(unidad = lab, unidades = n_distinct(x$u), pct_cero_semanal = 100 * mean(x$SAIDI == 0),
         spearman_2024_2025 = cor(an$`2024`, an$`2025`, method = "spearman"))
}
espacial <- bind_rows(esp("Cuadrante (malla institucional)", "id_cuadrante"), esp("Bloque de 2 x 2 cuadrantes", "bloque"))
area_km2 <- as.numeric(st_area(st_transform(cu, 3116))) / 1e6
espacial$area_media_km2 <- c(mean(area_km2), NA)
print(espacial)

## (d) más allá del tamaño -------------------------------------------------------------------------------------------
z <- panel %>% mutate(an = format(semana, "%Y")) %>% group_by(id_cuadrante, an) %>%
  summarise(SAIDI = sum(SAIDI), SAIFI = sum(SAIFI), usuarios = mean(cantidad_usuarios_cuadrante, na.rm = TRUE), elem = first(n_elementos), .groups = "drop") %>%
  pivot_wider(names_from = an, values_from = c(SAIDI, SAIFI, usuarios)) %>% filter(!is.na(SAIDI_2024), !is.na(SAIDI_2025))
UT <- panel %>% group_by(semana) %>% summarise(ut = first(usuarios_totales)) %>% pull(ut) %>% mean(na.rm = TRUE)
mas <- bind_rows(lapply(c("SAIDI", "SAIFI"), function(Y) {
  y25 <- log1p(1e4 * z[[paste0(Y, "_2025")]]); y24 <- log1p(1e4 * z[[paste0(Y, "_2024")]])
  lu <- log1p(z$usuarios_2025); le <- log1p(z$elem)
  r_tam <- summary(lm(y25 ~ lu + le))$r.squared; r_his <- summary(lm(y25 ~ y24))$r.squared; r_amb <- summary(lm(y25 ~ lu + le + y24))$r.squared
  # intensidad por usuario de la zona: horas (o interrupciones) por usuario del propio cuadrante
  i25 <- z[[paste0(Y, "_2025")]] * UT / pmax(z$usuarios_2025, 1); i24 <- z[[paste0(Y, "_2024")]] * UT / pmax(z$usuarios_2024, 1)
  tibble(indicador = Y, R2_solo_tamano = r_tam, R2_solo_historia = r_his, R2_tamano_mas_historia = r_amb,
         spearman_2025_usuarios = cor(z[[paste0(Y, "_2025")]], z$usuarios_2025, method = "spearman"),
         spearman_2025_2024 = cor(z[[paste0(Y, "_2025")]], z[[paste0(Y, "_2024")]], method = "spearman"),
         spearman_intensidad_usuarios = cor(i25, z$usuarios_2025, method = "spearman"),
         spearman_intensidad_2024_2025 = cor(i25, i24, method = "spearman"))
}))
print(mas, width = 200)
saveRDS(list(generalizacion = gen, calibracion = cal, parada = parada, ocurrencia = occ, temporal = temporal, espacial = espacial, mas_alla = mas,
             rf_elegido = lapply(GEN, attr, "rf")), file.path(SAL, "resultados_etapa5_12.rds"))
cat("ok\n")
