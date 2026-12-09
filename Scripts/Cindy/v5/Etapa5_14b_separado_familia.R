# Etapa5_14b: pronóstico separado del SAIDI con el arrastre estimado por familia de elemento (Etapa5_14)
# Uso: Rscript Etapa5_14b_separado_familia.R <dir_e513> <dir_e514>   (requiere haber corrido Etapa5_13 y Etapa5_14)
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(lubridate) })
a <- commandArgs(TRUE); r13 <- readRDS(file.path(a[1], "resultados_etapa5_13.rds")); B_BOOT <- 2000
c13 <- readRDS(file.path(a[1], "cache_arrastre.rds"))
# se reconstruye el arrastre por familia a partir del script Etapa5_14 guardando las predicciones por observación
p <- readRDS(file.path(a[2], "pred_arrastre_familia.rds"))
te <- r13$pred_test %>% left_join(p, by = c("id_cuadrante", "semana")) %>% mutate(km_fam_cal = coalesce(km_fam_cal, 0),
  separado_fam = km_fam_cal + nuevo_hat)
rmse <- function(e) sqrt(mean(e^2))
dm_semanal <- function(sem, ea, eb) { d <- tapply(ea^2 - eb^2, sem, mean); T <- length(d); L <- floor(T^(1/3)); dc <- d - mean(d)
  g <- sapply(0:L, function(k) sum(dc[(k + 1):T] * dc[1:(T - k)]) / T); lrv <- max(g[1] + 2 * sum((1 - (1:L) / (L + 1)) * g[-1]), g[1] / T)
  est <- mean(d) / sqrt(lrv / T) * sqrt((T - 1) / T); c(DM = est, p = 2 * pt(-abs(est), T - 1)) }
boot <- function(sem, ea, eb, l = 3) { ss <- sort(unique(sem)); T <- length(ss); idx <- split(seq_along(sem), factor(sem, levels = ss)); set.seed(123)
  r <- replicate(B_BOOT, { ini <- sample(1:(T - l + 1), ceiling(T / l), TRUE); w <- unlist(lapply(ini, function(i) i:(i + l - 1)))[1:T]; k <- unlist(idx[w])
    1 - sqrt(mean(ea[k]^2)) / sqrt(mean(eb[k]^2)) }); c(mejora = 100 * (1 - sqrt(mean(ea^2)) / sqrt(mean(eb^2))), li = 100 * quantile(r, .025), ls = 100 * quantile(r, .975)) }
mods <- c("media", "dos_partes", "tweedie", "separado_cal", "separado_fam")
tab <- bind_rows(lapply(mods, function(m) tibble(modelo = m, RMSE = rmse(te$y - te[[m]]), MAE = mean(abs(te$y - te[[m]])), sesgo = mean(te[[m]] - te$y),
  spearman = cor(te$y, te[[m]], method = "spearman"))))
dm <- bind_rows(lapply(c("media", "dos_partes", "tweedie", "separado_cal"), function(b) c(comparacion = paste("separado_fam vs", b),
  dm_semanal(te$semana, te$y - te$separado_fam, te$y - te[[b]]), boot(te$semana, te$y - te$separado_fam, te$y - te[[b]]))))
print(tab); print(dm)
saveRDS(list(tab = tab, dm = dm), file.path(a[2], "resultados_etapa5_14b.rds"))
