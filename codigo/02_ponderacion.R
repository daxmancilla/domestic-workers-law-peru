# =============================================================================
# 02_ponderacion.R
# Reponderación del grupo de comparación por puntaje de propensión (pesos ATT),
# estimada por separado para cada año (función calcular_pesos() en 03). Las
# asalariadas del grupo de comparación reciben un peso p/(1-p) para que su
# composición se parezca, año a año, a la de las trabajadoras del hogar.
# =============================================================================

source("00_config.R")
source("03_funciones_estimacion.R")

d <- readRDS(file.path(ruta_datos, "muestra_analisis.rds"))
d <- calcular_pesos(d)

# Balance de covariables: diferencias estandarizadas antes y después de reponderar
d[, `:=`(edad_v = edad, prim = as.integer(educ == "Primaria o menos"), sec_inc = as.integer(educ == "Secundaria incompleta"),
         sec_com = as.integer(educ == "Secundaria completa"))]
covs <- c(edad_v = "Edad (años)", prim = "Primaria o menos", sec_inc = "Secundaria incompleta",
          sec_com = "Secundaria completa", urbano = "Área urbana", lima_metro = "Lima Metropolitana",
          originaria = "Autoidentificación quechua, aimara o amazónica", jefa_hogar = "Jefa de hogar")
wm <- function(x, w) sum(x * w) / sum(w)
wv <- function(x, w) wm((x - wm(x, w))^2, w)
balance <- rbindlist(lapply(names(covs), function(v) {
  t <- d[tratado == 1]; c0 <- d[tratado == 0]
  mt <- wm(t[[v]], t$fac500a); mc <- wm(c0[[v]], c0$fac500a); mcw <- wm(c0[[v]], c0$peso)
  sd_p <- sqrt((wv(t[[v]], t$fac500a) + wv(c0[[v]], c0$fac500a)) / 2)
  data.table(covariable = covs[v], tratadas = mt, comparacion = mc, comparacion_ponderada = mcw,
             dif_est_antes = (mt - mc) / sd_p, dif_est_despues = (mt - mcw) / sd_p)
}))
print(balance[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 3) else x)])
cat("\nPuntaje de propensión por grupo:\n")
print(d[, .(p05 = quantile(ps, 0.05), mediana = median(ps), p95 = quantile(ps, 0.95)), by = grupo])
cat("Peso ATT máximo en la comparación:", round(d[tratado == 0, max(w_att)], 2), "\n")

d[, c("edad_v", "prim", "sec_inc", "sec_com") := NULL]
saveRDS(d, file.path(ruta_datos, "muestra_ponderada.rds"))
saveRDS(balance, file.path(ruta_datos, "balance.rds"))
