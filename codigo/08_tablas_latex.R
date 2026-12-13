# =============================================================================
# 08_tablas_latex.R
# Exporta cuadros (booktabs), la figura del estudio de eventos y cifras
# (\newcommand) para el informe en LaTeX. Ejecutar después de 01 a 07.
# =============================================================================

source("00_config.R")
ruta_tex <- file.path(ruta_informe, "tablas")
dir.create(ruta_tex, showWarnings = FALSE)

f <- function(x, d = 1) {
  s <- formatC(abs(x), format = "f", digits = d, big.mark = " ", decimal.mark = ",")
  neg <- !is.na(x) & x < 0 & as.numeric(gsub(",", ".", gsub(" ", "", s))) > 0
  s <- gsub(" ", "\\,", s, fixed = TRUE)
  ifelse(neg, paste0("$-$", s), s)
}
est <- function(p) ifelse(is.na(p), "", ifelse(p < 0.01, "$^{***}$", ifelse(p < 0.05, "$^{**}$", ifelse(p < 0.1, "$^{*}$", ""))))
escribir <- function(lineas, archivo) writeLines(enc2utf8(lineas), file.path(ruta_tex, archivo), useBytes = TRUE)
leer <- function(archivo) readRDS(file.path(ruta_datos, archivo))

etiquetas <- c(contrato = "Tiene contrato", pension = "Afiliada a un sistema de pensiones",
               formal = "Empleo formal", cumple_rmv = "Salario por hora $\\geq$ RMV por hora",
               ln_sal_hora = "Log. del salario por hora", horas = "Horas semanales",
               mas_48h = "Trabaja más de 48 horas")
escala <- function(v) ifelse(v %in% c("ln_sal_hora", "horas"), 1, 100)
fmt_coef <- function(v, b) ifelse(v == "ln_sal_hora", f(100 * b, 2), f(escala(v) * b, 2))
orden <- names(etiquetas)

# Cuadro 1: descriptivos antes y después --------------------------------------------
c1 <- leer("cuadro_descriptivo.rds")
g <- function(gr, p, v) c1[grupo == gr & post == p][[v]]
filas <- list(c("contrato", "Tiene contrato (\\%)", 1), c("pension", "Afiliada a un sistema de pensiones (\\%)", 1),
              c("formal", "Empleo formal (\\%)", 1), c("cumple_rmv", "Salario por hora $\\geq$ RMV por hora (\\%)", 1),
              c("salario_med", "Salario mensual mediano (S/)", 0), c("horas", "Horas semanales (promedio)", 1),
              c("mas_48h", "Trabaja más de 48 horas (\\%)", 1), c("n", "Observaciones", 0))
l <- c("\\begin{tabular}{lrrrrrr}", "\\toprule",
       " & \\multicolumn{3}{c}{Trabajadoras del hogar} & \\multicolumn{3}{c}{Comparación (reponderada)} \\\\",
       "\\cmidrule(lr){2-4}\\cmidrule(lr){5-7}",
       "Indicador & 2015-19 & 2021-24 & Dif. & 2015-19 & 2021-24 & Dif. \\\\", "\\midrule")
for (x in filas) {
  v <- x[1]; dd <- as.integer(x[3])
  a1 <- g("Trabajadoras del hogar", 0, v); a2 <- g("Trabajadoras del hogar", 1, v)
  b1 <- g("Comparación", 0, v); b2 <- g("Comparación", 1, v)
  if (v == "n") l <- c(l, "\\midrule", sprintf("%s & %s & %s & & %s & %s & \\\\", x[2], f(a1, 0), f(a2, 0), f(b1, 0), f(b2, 0)))
  else l <- c(l, sprintf("%s & %s & %s & %s & %s & %s & %s \\\\", x[2], f(a1, dd), f(a2, dd), f(a2 - a1, dd), f(b1, dd), f(b2, dd), f(b2 - b1, dd)))
}
escribir(c(l, "\\bottomrule", "\\end{tabular}"), "cuadro1_descriptivos.tex")

# Cuadro anexo: balance ---------------------------------------------------------------
bal <- leer("balance.rds")
bal[, covariable := sub("Autoidentificación quechua, aimara o amazónica", "Quechua, aimara o amazónica", covariable)]
l <- c("\\begin{tabular}{lrrrrr}", "\\toprule",
       " & Trabaj. & \\multicolumn{2}{c}{Comparación} & \\multicolumn{2}{c}{Dif. estandarizada} \\\\",
       "\\cmidrule(lr){3-4}\\cmidrule(lr){5-6}",
       "Característica & del hogar & Sin pond. & Ponderada & Sin pond. & Ponderada \\\\", "\\midrule")
for (i in seq_len(nrow(bal))) {
  k <- if (i == 1) 1 else 100; dd <- 1
  l <- c(l, sprintf("%s%s & %s & %s & %s & %s & %s \\\\", bal$covariable[i], if (i == 1) "" else " (\\%)",
                    f(k * bal$tratadas[i], dd), f(k * bal$comparacion[i], dd), f(k * bal$comparacion_ponderada[i], dd),
                    f(bal$dif_est_antes[i], 2), f(bal$dif_est_despues[i], 2)))
}
escribir(c(l, "\\bottomrule", "\\end{tabular}"), "cuadro_anexo_balance.tex")

# Cuadro 2: resultados principales ---------------------------------------------------
r <- leer("res_principal.rds")
r <- r[match(orden, variable)]
l <- c("\\begin{tabular}{lrrrrrr}", "\\toprule",
       "Resultado & Efecto & E.E. & $p$ (agrup.) & $p$ (bootstrap) & Media 2015-19 & Obs. \\\\", "\\midrule")
for (i in seq_len(nrow(r))) {
  v <- r$variable[i]; k <- escala(v)
  media <- if (v == "ln_sal_hora") "--" else f(k * r$media_pre[i], 1)
  l <- c(l, sprintf("%s & %s%s & %s & %s & %s & %s & %s \\\\", etiquetas[v], fmt_coef(v, r$coef[i]), est(r$p_wcb[i]),
                    fmt_coef(v, r$se[i]), f(r$p_cluster[i], 3), f(r$p_wcb[i], 3), media, f(r$n[i], 0)))
}
escribir(c(l, "\\bottomrule", "\\end{tabular}"), "cuadro2_resultados.tex")

# Cuadro 3: robustez -------------------------------------------------------------------
rob <- leer("res_robustez.rds")
ys <- c("contrato", "pension", "formal", "cumple_rmv", "mas_48h", "ln_sal_hora")
cab <- c(contrato = "Contrato", pension = "Pensión", formal = "Formal", cumple_rmv = "$\\geq$ RMV",
         mas_48h = "$>$ 48 h", ln_sal_hora = "Log. sal./h")
fila <- function(tab, nombre) {
  x <- tab[match(ys, variable)]
  c(sprintf("%s & %s \\\\", nombre, paste(sprintf("%s%s", fmt_coef(ys, x$coef), est(x$p_wcb)), collapse = " & ")),
    sprintf(" & %s \\\\[2pt]", paste(sprintf("{\\footnotesize (%s)}", f(x$p_wcb, 3)), collapse = " & ")))
}
l <- c("\\begin{tabular}{lrrrrrr}", "\\toprule", sprintf("Especificación & %s \\\\", paste(cab, collapse = " & ")), "\\midrule")
l <- c(l, fila(r, "Principal"))
cortos <- c("Sin reponderar" = "Sin reponderar",
            "Comparación: asalariadas de cualquier tamaño de empresa" = "Comparación: cualquier tamaño",
            "Comparación: ocupaciones elementales" = "Comparación: ocup. elementales",
            "Sin 2021" = "Sin 2021",
            "Tendencia lineal del grupo tratado" = "Tendencia lineal propia",
            "Placebo: ley ficticia en 2017 (2015-2019)" = "Placebo 2017 (2015-2019)")
for (s in unique(rob$especificacion)) l <- c(l, fila(rob[especificacion == s], cortos[s]))
escribir(c(l, "\\bottomrule", "\\end{tabular}"), "cuadro3_robustez.tex")

# Cuadro 4: heterogeneidad --------------------------------------------------------------
het <- leer("res_heterogeneidad.rds")
l <- c("\\begin{tabular}{lrrrrrrr}", "\\toprule",
       sprintf("Subgrupo & %s & Tratadas \\\\", paste(cab, collapse = " & ")), "\\midrule")
for (s in unique(het$subgrupo)) {
  x <- het[subgrupo == s][match(ys, variable)]
  l <- c(l, sprintf("%s & %s & %s \\\\", s, paste(sprintf("%s%s", fmt_coef(ys, x$coef), est(x$p_wcb)), collapse = " & "),
                    f(max(x$n_tratadas), 0)),
         sprintf(" & %s & \\\\[2pt]", paste(sprintf("{\\footnotesize (%s)}", f(x$p_wcb, 3)), collapse = " & ")))
  if (s %in% c("Resto del país", "35 a 64 años")) l <- c(l, "\\midrule")
}
escribir(c(l, "\\bottomrule", "\\end{tabular}"), "cuadro4_heterogeneidad.tex")

# Figura 4: estudio de eventos -------------------------------------------------------
ev <- leer("res_eventos.rds")
nombres_ev <- c(contrato = "Tiene contrato", pension = "Afiliada a un sistema de pensiones", formal = "Empleo formal",
                cumple_rmv = "Salario por hora igual o mayor que la RMV", mas_48h = "Trabaja más de 48 horas",
                ln_sal_hora = "Log. del salario por hora (x 100)")
ev[, etiqueta := factor(nombres_ev[variable], levels = nombres_ev)]
g4 <- ggplot(ev, aes(anio, 100 * coef)) +
  annotate("rect", xmin = 2019.5, xmax = 2020.5, ymin = -Inf, ymax = Inf, fill = "grey90") +
  geom_hline(yintercept = 0, color = color_3) +
  geom_errorbar(aes(ymin = 100 * li, ymax = 100 * ls), width = 0.25, color = color_1) +
  geom_point(color = color_1, size = 1.8) +
  facet_wrap(~etiqueta, scales = "free_y", ncol = 2) +
  scale_x_continuous(breaks = 2015:2024) +
  labs(x = NULL, y = "Diferencia respecto de 2019 (puntos porcentuales)") +
  tema + theme(axis.text.x = element_text(angle = 90, vjust = 0.5))
ggsave(file.path(ruta_fig, "F4_estudio_eventos.png"), g4, width = 8, height = 6.6, dpi = 300, bg = "white")

# Cifras para el texto ---------------------------------------------------------------
nth <- leer("numero_trabajadoras.rds")
d <- leer("muestra_ponderada.rds")
cif <- c(
  sprintf("\\newcommand{\\nTotal}{%s}", f(nrow(d), 0)),
  sprintf("\\newcommand{\\nTratadas}{%s}", f(d[tratado == 1, .N], 0)),
  sprintf("\\newcommand{\\nComparacion}{%s}", f(d[tratado == 0, .N], 0)),
  sprintf("\\newcommand{\\milesPre}{%s}", f(nth[anio %in% 2015:2019, mean(miles)], 0)),
  sprintf("\\newcommand{\\milesPost}{%s}", f(nth[anio %in% 2022:2024, mean(miles)], 0)),
  sprintf("\\newcommand{\\milesDosMilVeintiuno}{%s}", f(nth[anio == 2021, miles], 0)),
  sprintf("\\newcommand{\\pctOcupPre}{%s}", f(nth[anio %in% 2015:2019, mean(pct)], 1)),
  sprintf("\\newcommand{\\pctOcupPost}{%s}", f(nth[anio %in% 2022:2024, mean(pct)], 1)),
  sprintf("\\newcommand{\\pctCamaAdentroPre}{%s}", f(100 * d[tratado == 1 & post == 0, weighted.mean(cama_adentro, fac500a)], 1)),
  sprintf("\\newcommand{\\pctCamaAdentroPost}{%s}", f(100 * d[tratado == 1 & post == 1, weighted.mean(cama_adentro, fac500a)], 1)),
  sprintf("\\newcommand{\\pctLimaTrat}{%s}", f(100 * d[tratado == 1, weighted.mean(lima_metro, fac500a)], 1)),
  sprintf("\\newcommand{\\edadTrat}{%s}", f(d[tratado == 1, weighted.mean(edad, fac500a)], 1)),
  sprintf("\\newcommand{\\maxPeso}{%s}", f(d[tratado == 0, max(w_att)], 2)))
for (v in orden) {
  x <- r[variable == v]
  nom <- gsub("_", "", gsub("ln_sal_hora", "Salario", gsub("cumple_rmv", "Rmv", gsub("mas_48h", "Horasmax", v))))
  nom <- paste0(toupper(substr(nom, 1, 1)), substr(nom, 2, nchar(nom)))
  cif <- c(cif, sprintf("\\newcommand{\\c%s}{%s}", nom, fmt_coef(v, x$coef)),
           sprintf("\\newcommand{\\p%s}{%s}", nom, f(x$p_wcb, 3)),
           sprintf("\\newcommand{\\m%s}{%s}", nom, if (v == "ln_sal_hora") "--" else f(escala(v) * x$media_pre, 1)))
}
escribir(cif, "cifras.tex")
cat(cif, sep = "\n")
