# =============================================================================
# ejecutar_todo.R: ejecuta el análisis completo en orden
# Uso, desde la carpeta codigo/:  Rscript ejecutar_todo.R
# 03_funciones_estimacion.R no se ejecuta solo: lo cargan los demás scripts.
# =============================================================================

rscript <- file.path(R.home("bin"), "Rscript")
pasos <- c("01_preparar_datos.R", "02_ponderacion.R", "04_descriptivos.R", "05_estimaciones.R",
           "06_robustez.R", "07_heterogeneidad.R", "08_tablas_latex.R")
for (p in pasos) {
  message("== ", p)
  if (system2(rscript, p) != 0) stop("Error en ", p)
}
