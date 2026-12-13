# =============================================================================
# 07_heterogeneidad.R
# Efectos por subgrupo: Lima Metropolitana / resto del país; 18-34 / 35-64 años;
# trabajadoras cama adentro / cama afuera (en este caso se compara cada subgrupo
# de trabajadoras con todo el grupo de comparación).
# =============================================================================

source("00_config.R")
source("03_funciones_estimacion.R")
d <- readRDS(file.path(ruta_datos, "muestra_ponderada.rds"))
d[, trat_post := tratado * post]
ys <- c("contrato", "pension", "formal", "cumple_rmv", "mas_48h", "ln_sal_hora")
B <- 499

subgrupos <- list(
  "Lima Metropolitana" = quote(lima_metro == 1),
  "Resto del país"     = quote(lima_metro == 0),
  "18 a 34 años"       = quote(edad <= 34),
  "35 a 64 años"       = quote(edad >= 35),
  "Cama afuera"        = quote(tratado == 0 | cama_adentro == 0),
  "Cama adentro"       = quote(tratado == 0 | cama_adentro == 1))

het <- rbindlist(lapply(names(subgrupos), function(s) {
  cat("==", s, "\n")
  x <- d[eval(subgrupos[[s]])]
  # en Lima Metropolitana no hay variación de departamento suficiente para agrupar
  # por departamento si solo queda Lima y Callao: se agrupa por conglomerado
  cl <- if (s == "Lima Metropolitana") "conglome" else "dpto"
  rbindlist(lapply(ys, function(y) estimar_did(x, y, B = B, cluster = cl)))[, subgrupo := s]
}))
print(het[, .(subgrupo, variable, coef = round(coef, 4), p_wcb, n_tratadas)])
saveRDS(het, file.path(ruta_datos, "res_heterogeneidad.rds"))
