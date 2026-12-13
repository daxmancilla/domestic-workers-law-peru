# =============================================================================
# Efectos de la Ley 31047 de las trabajadoras y trabajadores del hogar (2020)
# sobre la formalización, el cumplimiento de la RMV y las horas de trabajo
# 00_config.R: rutas, paquetes y parámetros comunes
# Autor: Dax Mancilla
# =============================================================================

suppressPackageStartupMessages({
  library(haven)
  library(data.table)
  library(sandwich)
  library(lmtest)
  library(ggplot2)
})

# Rutas ------------------------------------------------------------------------
# Los scripts se ejecutan desde la carpeta codigo/ del repositorio
if (!exists("ruta_base")) ruta_base <- normalizePath("..", winslash = "/")
# Microdatos de la ENAHO (módulo 500), un subdirectorio por año: datos_enaho/2019/enaho01a-2019-500.dta
ruta_enaho   <- Sys.getenv("ENAHO_DIR", file.path(ruta_base, "datos_enaho"))
ruta_datos   <- file.path(ruta_base, "datos_procesados")
ruta_fig     <- file.path(ruta_base, "resultados", "figuras")
ruta_informe <- file.path(ruta_base, "informe")
for (r in c(ruta_datos, ruta_fig, file.path(ruta_informe, "tablas"))) dir.create(r, showWarnings = FALSE, recursive = TRUE)

# Periodo de análisis -------------------------------------------------------------
# Ley 31047: publicada el 1 de octubre de 2020. Reglamento (DS 009-2021-TR): 17 de abril de 2021.
# 2020 se excluye: año de la pandemia y de la publicación de la ley.
anios_pre  <- 2015:2019
anios_post <- 2021:2024
anio_ref   <- 2019

# Historial de la RMV (soles por mes, jornada completa de 48 horas semanales)
rmv_hist <- data.table(desde = as.Date(c("2012-06-01", "2016-05-01", "2018-04-01", "2022-05-01", "2025-01-01")),
                       rmv   = c(750, 850, 930, 1025, 1130))
rmv_vigente <- function(fecha) rmv_hist$rmv[findInterval(as.numeric(fecha), as.numeric(rmv_hist$desde))]
horas_mes_jornada_completa <- 48 * 52 / 12   # 208 horas

# Salario nominal mensual ---------------------------------------------------------
# i524a1 está deflactada por el INEI dentro de cada año; para comparar con la RMV se usa
# el monto declarado (p524a1) y la frecuencia de pago (p523: 1 diario, 2 semanal,
# 3 quincenal, 4 mensual).
factor_mensual <- c(26, 52 / 12, 2, 1)
salario_nominal <- function(p524a1, p523) {
  fifelse(!is.na(p524a1) & p524a1 > 0 & p523 %in% 1:4, p524a1 * factor_mensual[pmax(1, pmin(4, p523))], NA_real_)
}

# Departamentos (código INEI de 2 dígitos)
dptos <- c("01"="Amazonas","02"="Áncash","03"="Apurímac","04"="Arequipa","05"="Ayacucho",
           "06"="Cajamarca","07"="Callao","08"="Cusco","09"="Huancavelica","10"="Huánuco",
           "11"="Ica","12"="Junín","13"="La Libertad","14"="Lambayeque","15"="Lima",
           "16"="Loreto","17"="Madre de Dios","18"="Moquegua","19"="Pasco","20"="Piura",
           "21"="Puno","22"="San Martín","23"="Tacna","24"="Tumbes","25"="Ucayali")

# Gráficos
color_1 <- "#1f4e79"; color_2 <- "#c55a11"; color_3 <- "#7f7f7f"
tema <- theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 12), legend.position = "bottom",
        panel.grid.minor = element_blank())

set.seed(20201)
