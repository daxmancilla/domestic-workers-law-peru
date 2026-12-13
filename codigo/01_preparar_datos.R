# =============================================================================
# 01_preparar_datos.R
# Lee el módulo 500 de la ENAHO 2015-2019 y 2021-2024, selecciona a las mujeres
# ocupadas de 18 a 64 años con educación hasta secundaria completa y construye:
#   - Grupo tratado: trabajadoras del hogar (p507 = 6)
#   - Grupo de comparación: asalariadas privadas en empresas de hasta 10 trabajadores
#   - Variables de resultado y covariables
# Ejecutar con la carpeta "codigo" como directorio de trabajo.
# =============================================================================

source("00_config.R")

vars <- c("mes", "conglome", "vivienda", "hogar", "codperso", "ubigeo", "dominio", "estrato",
          "p203", "p207", "p208a", "p301a", "ocu500", "p505r4", "p507", "p510", "p511a", "p512b",
          "p513t", "p523", "p524a1", "p558a5", "p558c", "ocupinf", "fac500a")

leer_anio <- function(a) {
  d <- read_dta(file.path(ruta_enaho, a, sprintf("enaho01a-%d-500.dta", a)), col_select = any_of(vars))
  faltan <- setdiff(vars, names(d))
  if (length(faltan)) message(a, ": faltan ", paste(faltan, collapse = ", "))
  d <- zap_labels(d); setDT(d)
  d <- d[p207 == 2 & p208a >= 18 & p208a <= 64]          # mujeres de 18 a 64 años
  d[, anio := a]
  d
}
enaho <- rbindlist(lapply(c(anios_pre, anios_post), leer_anio), use.names = TRUE, fill = TRUE)

# Tiempo, territorio y características ----------------------------------------------
enaho[, mes := as.integer(mes)]
enaho[, fecha := as.Date(sprintf("%d-%02d-01", anio, mes))]
enaho[, post := as.integer(anio >= 2021)]
enaho[, dpto := substr(ubigeo, 1, 2)]
enaho[, urbano := as.integer(estrato <= 5)]
enaho[, lima_metro := as.integer(dominio == 8)]
enaho[, edad := as.numeric(p208a)]
enaho[, educ := fcase(p301a <= 4, "Primaria o menos", p301a == 5, "Secundaria incompleta",
                      p301a == 6, "Secundaria completa", default = "Superior u otra")]
enaho[, originaria := as.integer(p558c %in% 1:3)]       # quechua, aimara o amazónica (autoidentificación)
enaho[, jefa_hogar := as.integer(p203 == 1)]

# Grupos -------------------------------------------------------------------------
enaho[, ocupada := as.integer(ocu500 == 1)]
enaho[, hogar_trab := as.integer(ocupada == 1 & p507 == 6)]
enaho[, asal_priv := as.integer(ocupada == 1 & p507 %in% 3:4 & p510 %in% 5:6)]
enaho[, grupo := fcase(hogar_trab == 1, "Trabajadoras del hogar",
                       asal_priv == 1 & !is.na(p512b) & p512b <= 10, "Comparación",
                       default = NA_character_)]
enaho[, comp_amplia := as.integer(asal_priv == 1)]                     # cualquier tamaño de empresa
enaho[, ocup_elemental := as.integer(asal_priv == 1 & substr(sprintf("%04d", as.integer(p505r4)), 1, 1) == "9")]
enaho[, tratado := as.integer(hogar_trab == 1)]
enaho[, cama_adentro := as.integer(hogar_trab == 1 & p203 == 8)]

# Resultados ---------------------------------------------------------------------
enaho[, formal   := fifelse(is.na(ocupinf), NA_integer_, as.integer(ocupinf == 2))]
enaho[, contrato := fifelse(is.na(p511a), NA_integer_, as.integer(p511a %in% 1:6))]
enaho[, pension  := fifelse(is.na(p558a5), NA_integer_, as.integer(p558a5 == 0))]
enaho[, horas := fifelse(p513t > 0 & p513t <= 98, as.numeric(p513t), NA_real_)]
enaho[, salario := salario_nominal(p524a1, p523)]
enaho[, sal_hora := salario / (horas * 52 / 12)]
enaho[, rmv := rmv_vigente(fecha)]
enaho[, cumple_rmv := fifelse(is.na(sal_hora), NA_integer_, as.integer(sal_hora >= rmv / horas_mes_jornada_completa - 1e-9))]
enaho[, ln_sal_hora := log(sal_hora)]
enaho[, mas_48h := fifelse(is.na(horas), NA_integer_, as.integer(horas > 48))]

saveRDS(enaho, file.path(ruta_datos, "enaho_mujeres_18_64.rds"))

# Muestra de análisis: educación hasta secundaria completa
analisis <- enaho[!is.na(grupo) & educ != "Superior u otra"]
saveRDS(analisis, file.path(ruta_datos, "muestra_analisis.rds"))

cat("Mujeres de 18 a 64 años:", nrow(enaho), "\n")
print(dcast(analisis[, .N, by = .(anio, grupo)], anio ~ grupo, value.var = "N"))
cat("\nCódigos de p558c (autoidentificación étnica), 2015 y 2024:\n")
print(table(enaho[anio %in% c(2015, 2024), .(anio, p558c)]))
cat("\nOcupación elemental (p505r4 empieza en 9) entre asalariadas privadas:",
    round(100 * enaho[asal_priv == 1, mean(ocup_elemental, na.rm = TRUE)], 1), "%\n")
cat("Trabajadoras del hogar con p505r4 que empieza en 9:",
    round(100 * enaho[hogar_trab == 1, mean(substr(sprintf("%04d", as.integer(p505r4)), 1, 1) == "9", na.rm = TRUE)], 1), "%\n")
