# =============================================================================
# 06_robustez.R
# (a) sin reponderar; (b) comparación amplia: asalariadas privadas de cualquier
# tamaño de empresa; (c) comparación: asalariadas privadas en ocupaciones
# elementales (CNO, gran grupo 9); (d) sin 2021; (e) tendencia lineal propia del
# grupo tratado; (f) placebo: ley ficticia en 2017 con datos de 2015-2019.
# =============================================================================

source("00_config.R")
source("03_funciones_estimacion.R")
d <- readRDS(file.path(ruta_datos, "muestra_ponderada.rds"))
todas <- readRDS(file.path(ruta_datos, "enaho_mujeres_18_64.rds"))
d[, trat_post := tratado * post]
ys <- c("contrato", "pension", "formal", "cumple_rmv", "mas_48h", "ln_sal_hora")
B <- 499

correr <- function(datos, nombre, peso = "peso", controles = controles_base) {
  cat("==", nombre, "\n")
  rbindlist(lapply(ys, function(y) estimar_did(datos, y, peso = peso, controles = controles, B = B)))[, especificacion := nombre]
}

alternativa <- function(filtro) {
  x <- todas[educ != "Superior u otra" & (hogar_trab == 1 | (asal_priv == 1 & eval(filtro)))]
  x[, grupo := fifelse(hogar_trab == 1, "Trabajadoras del hogar", "Comparación")]
  x <- calcular_pesos(x)
  x[, trat_post := tratado * post]
  x
}

r <- list()
r$a <- correr(d, "Sin reponderar", peso = "fac500a")
r$b <- correr(alternativa(quote(TRUE)), "Comparación: asalariadas de cualquier tamaño de empresa")
r$c <- correr(alternativa(quote(ocup_elemental == 1)), "Comparación: ocupaciones elementales")
r$d <- correr(d[anio != 2021], "Sin 2021")
d[, tend_trat := tratado * (anio - 2015)]
r$e <- correr(d, "Tendencia lineal del grupo tratado", controles = c(controles_base, "tend_trat"))
pl <- d[anio <= 2019][, `:=`(post = as.integer(anio >= 2017))][, trat_post := tratado * post]
r$f <- correr(pl, "Placebo: ley ficticia en 2017 (2015-2019)")

rob <- rbindlist(r)
print(rob[, .(especificacion = substr(especificacion, 1, 30), variable, coef = round(coef, 4), p_wcb, n)])
saveRDS(rob, file.path(ruta_datos, "res_robustez.rds"))
