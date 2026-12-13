# =============================================================================
# 05_estimaciones.R
# Diferencias en diferencias: trabajadoras del hogar frente a asalariadas privadas
# de empresas de hasta 10 trabajadores, reponderadas por puntaje de propensión.
# Antes: 2015-2019. Después: 2021-2024 (empleo formal: 2021-2023, porque la
# variable ocupinf no está en el módulo 500 de 2024).
# Efectos fijos de departamento y de mes de entrevista; errores agrupados por
# departamento; p-valores por wild cluster bootstrap.
# =============================================================================

source("00_config.R")
source("03_funciones_estimacion.R")
d <- readRDS(file.path(ruta_datos, "muestra_ponderada.rds"))
d[, trat_post := tratado * post]

resultados <- c("contrato", "pension", "formal", "cumple_rmv", "ln_sal_hora", "horas", "mas_48h")

res <- rbindlist(lapply(resultados, function(y) {
  cat("Estimando", y, "\n")
  estimar_did(d, y, B = 999)
}))
print(res[, .(variable, coef = round(coef, 4), se = round(se, 4), p_cluster = round(p_cluster, 3), p_wcb, n, n_tratadas, media_pre = round(media_pre, 3))])
saveRDS(res, file.path(ruta_datos, "res_principal.rds"))

# Estudio de eventos por año (referencia 2019)
ev <- rbindlist(lapply(c("contrato", "pension", "formal", "cumple_rmv", "mas_48h", "ln_sal_hora"), function(y) estimar_eventos(d, y)))
print(dcast(ev[, .(anio, variable, coef = round(coef, 3))], anio ~ variable, value.var = "coef"))
saveRDS(ev, file.path(ruta_datos, "res_eventos.rds"))
