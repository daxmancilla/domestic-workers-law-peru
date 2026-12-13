# =============================================================================
# 04_descriptivos.R
# F1: evolución anual de los resultados por grupo
# F2: número de trabajadoras del hogar, 2015-2024
# F3: salario por hora en relación con la RMV por hora, antes y después de la ley
# Cuadro descriptivo antes y después por grupo
# =============================================================================

source("00_config.R")
d <- readRDS(file.path(ruta_datos, "muestra_ponderada.rds"))
todas <- readRDS(file.path(ruta_datos, "enaho_mujeres_18_64.rds"))

etq <- c(formal = "Empleo formal", contrato = "Tiene contrato", pension = "Afiliada a un sistema de pensiones",
         cumple_rmv = "Salario por hora igual o mayor que la RMV")

# F1. Evolución anual -----------------------------------------------------------------
ev <- rbindlist(lapply(names(etq), function(v) {
  d[!is.na(get(v)), .(valor = 100 * weighted.mean(get(v), peso)), by = .(anio, grupo)][, variable := etq[v]]
}))
ev[, variable := factor(variable, levels = etq)]
ev[, grupo := factor(grupo, levels = c("Trabajadoras del hogar", "Comparación"),
                     labels = c("Trabajadoras del hogar", "Comparación (reponderada)"))]
g1 <- ggplot(ev, aes(anio, valor, color = grupo)) +
  annotate("rect", xmin = 2019.5, xmax = 2020.5, ymin = -Inf, ymax = Inf, fill = "grey90") +
  geom_vline(xintercept = 2020.75, linetype = "dashed", color = color_3) +
  geom_line(aes(group = interaction(grupo, anio >= 2021))) + geom_point(size = 1.6) +
  facet_wrap(~variable, scales = "free_y", ncol = 2) +
  scale_color_manual(values = c(color_2, color_1), name = NULL) +
  scale_x_continuous(breaks = 2015:2024) +
  labs(x = NULL, y = "%", title = "Indicadores laborales por grupo, 2015-2024") +
  tema + theme(axis.text.x = element_text(angle = 90, vjust = 0.5))
ggsave(file.path(ruta_fig, "F1_evolucion_indicadores.png"), g1, width = 8, height = 6, dpi = 300, bg = "white")

# F2. Número de trabajadoras del hogar ---------------------------------------------------
n_th <- todas[, .(miles = sum(fac500a * hogar_trab, na.rm = TRUE) / 1000,
                  pct = 100 * sum(fac500a * hogar_trab, na.rm = TRUE) / sum(fac500a * ocupada, na.rm = TRUE)), by = anio]
g2 <- ggplot(n_th, aes(anio, miles)) +
  geom_col(fill = color_1, width = 0.7) +
  geom_text(aes(label = round(miles)), vjust = -0.4, size = 3) +
  scale_x_continuous(breaks = c(2015:2019, 2021:2024)) +
  labs(x = NULL, y = "Miles de personas", title = "Mujeres de 18 a 64 años ocupadas como trabajadoras del hogar") +
  tema
ggsave(file.path(ruta_fig, "F2_numero_trabajadoras.png"), g2, width = 7, height = 4, dpi = 300, bg = "white")

# F3. Salario por hora / RMV por hora ----------------------------------------------------
dist <- d[tratado == 1 & !is.na(sal_hora) & anio %in% c(2017:2019, 2022:2024)]
dist[, ratio := sal_hora / (rmv / horas_mes_jornada_completa)]
dist[, periodo := fifelse(anio <= 2019, "2017-2019 (antes de la ley)", "2022-2024 (después de la ley)")]
dist <- dist[ratio > 0 & ratio <= 2.5]
dist[, bin := floor(ratio / 0.05) * 0.05]
h <- dist[, .(peso = sum(fac500a)), by = .(periodo, bin)][, pct := 100 * peso / sum(peso), by = periodo]
g3 <- ggplot(h, aes(bin + 0.025, pct)) +
  geom_col(fill = color_1, width = 0.05) +
  geom_vline(xintercept = 1, linetype = "dashed", color = color_2) +
  facet_wrap(~periodo, ncol = 1) +
  labs(x = "Salario por hora / RMV por hora (1 = RMV para 48 horas semanales)", y = "% de trabajadoras",
       title = "Salario por hora de las trabajadoras del hogar en relación con la RMV") +
  tema
ggsave(file.path(ruta_fig, "F3_salario_relativo_rmv.png"), g3, width = 7, height = 5.5, dpi = 300, bg = "white")

# Cuadro descriptivo -----------------------------------------------------------------
indic <- function(x, w) {
  list(formal = 100 * weighted.mean(x$formal, w, na.rm = TRUE), contrato = 100 * weighted.mean(x$contrato, w, na.rm = TRUE),
       pension = 100 * weighted.mean(x$pension, w, na.rm = TRUE), cumple_rmv = 100 * weighted.mean(x$cumple_rmv, w, na.rm = TRUE),
       horas = weighted.mean(x$horas, w, na.rm = TRUE), mas_48h = 100 * weighted.mean(x$mas_48h, w, na.rm = TRUE),
       salario_med = { s <- !is.na(x$salario); o <- order(x$salario[s]); x$salario[s][o][which(cumsum(w[s][o]) / sum(w[s]) >= 0.5)[1]] },
       n = nrow(x))
}
c1 <- rbindlist(lapply(list(c("Trabajadoras del hogar", 0), c("Trabajadoras del hogar", 1), c("Comparación", 0), c("Comparación", 1)),
                       function(s) { x <- d[grupo == s[1] & post == as.integer(s[2])]
                                     as.data.table(c(list(grupo = s[1], post = as.integer(s[2])), indic(x, x$peso))) }))
print(c1)
saveRDS(c1, file.path(ruta_datos, "cuadro_descriptivo.rds"))
saveRDS(n_th, file.path(ruta_datos, "numero_trabajadoras.rds"))
print(n_th)
