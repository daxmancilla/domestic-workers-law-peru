# =============================================================================
# 03_funciones_estimacion.R
# Diferencias en diferencias con grupo de comparación reponderado, errores
# estándar agrupados por departamento (CR1) y p-valores por wild cluster
# bootstrap restringido (pesos de Webb), adecuado con 25 grupos.
# =============================================================================

pesos_webb <- c(-sqrt(1.5), -1, -sqrt(0.5), sqrt(0.5), 1, sqrt(1.5))
controles_base <- c("tratado", "edad", "edad2", "educ", "urbano", "originaria", "jefa_hogar")

# Pesos ATT por puntaje de propensión, estimado año por año. Las asalariadas del grupo
# de comparación reciben p/(1-p); se recortan en el percentil 99 de cada año.
calcular_pesos <- function(d) {
  f <- tratado ~ edad + I(edad^2) + factor(educ) + urbano + lima_metro + factor(dominio) + originaria + jefa_hogar
  d[, ps := NA_real_]
  for (a in sort(unique(d$anio))) {
    m <- glm(f, data = d[anio == a], family = quasibinomial(), weights = fac500a / mean(fac500a))
    d[anio == a, ps := predict(m, newdata = d[anio == a], type = "response")]
  }
  d[, w_att := fifelse(tratado == 1, 1, ps / (1 - ps))]
  d[tratado == 0, w_att := pmin(w_att, quantile(w_att, 0.99)), by = anio]
  d[, peso := fac500a * w_att]
  d
}

estimar_did <- function(datos, y, trat = "trat_post", peso = "peso", controles = controles_base,
                        fe = c("dpto", "fecha"), cluster = "dpto", B = 999, bootstrap = TRUE) {
  d <- copy(datos)
  d[, edad2 := edad^2]
  vars <- unique(c(y, trat, controles, fe, cluster, peso, "post"))
  d <- d[complete.cases(d[, ..vars])]
  f <- as.formula(paste(y, "~", paste(c(trat, controles, paste0("factor(", fe, ")")), collapse = " + ")))
  X <- model.matrix(f, d)
  yy <- d[[y]]
  w <- d[[peso]] / mean(d[[peso]])
  sw <- sqrt(w)
  Xw <- X * sw; yw <- yy * sw
  qrX <- qr(Xw); keep <- qrX$pivot[seq_len(qrX$rank)]
  Xw <- Xw[, keep, drop = FALSE]
  k <- which(colnames(Xw) == trat)
  XtXi <- solve(crossprod(Xw))
  b <- drop(XtXi %*% crossprod(Xw, yw))
  e <- drop(yw - Xw %*% b)
  g <- d[[cluster]]; G <- length(unique(g)); N <- nrow(Xw); K <- ncol(Xw)
  S <- rowsum(Xw * e, g)
  V <- XtXi %*% crossprod(S) %*% XtXi * (G / (G - 1)) * ((N - 1) / (N - K))
  se <- sqrt(V[k, k]); t0 <- b[k] / se
  p_cl <- 2 * pt(-abs(t0), df = G - 1)
  p_wcb <- NA_real_
  if (bootstrap) {
    Xr <- Xw[, -k, drop = FALSE]
    br <- qr.coef(qr(Xr), yw); br[is.na(br)] <- 0
    fit_r <- drop(Xr %*% br); e_r <- yw - fit_r
    P <- XtXi %*% t(Xw)
    grupos <- unique(g); idx <- match(g, grupos)
    tstar <- numeric(B)
    for (bb in seq_len(B)) {
      v <- sample(pesos_webb, length(grupos), replace = TRUE)[idx]
      ys <- fit_r + e_r * v
      bs <- drop(P %*% ys)
      es <- ys - drop(Xw %*% bs)
      Sb <- rowsum(Xw * es, g)
      vk <- (XtXi[k, , drop = FALSE] %*% crossprod(Sb) %*% XtXi[, k, drop = FALSE]) * (G / (G - 1)) * ((N - 1) / (N - K))
      tstar[bb] <- bs[k] / sqrt(vk)
    }
    p_wcb <- mean(abs(tstar) >= abs(t0))
  }
  media_pre <- d[tratado == 1 & post == 0, weighted.mean(get(y), fac500a)]
  data.table(variable = y, coef = b[k], se = se, t = t0, p_cluster = p_cl, p_wcb = p_wcb,
             n = N, n_tratadas = d[tratado == 1, .N], grupos = G, media_pre = media_pre)
}

# Estudio de eventos: tratado x año (referencia: 2019)
estimar_eventos <- function(datos, y, peso = "peso", ref = anio_ref, controles = controles_base) {
  d <- copy(datos)
  d[, edad2 := edad^2]
  anios <- setdiff(sort(unique(d$anio)), ref)
  for (a in anios) d[, (paste0("ev_", a)) := tratado * (anio == a)]
  evs <- paste0("ev_", anios)
  vars <- unique(c(y, evs, controles, "dpto", "fecha", peso))
  d <- d[complete.cases(d[, ..vars])]
  f <- as.formula(paste(y, "~", paste(c(evs, controles, "factor(dpto)", "factor(fecha)"), collapse = " + ")))
  set(d, j = "w_reg", value = d[[peso]])
  m <- lm(f, data = d, weights = w_reg)
  V <- vcovCL(m, cluster = ~dpto, type = "HC1")
  out <- data.table(anio = anios, coef = coef(m)[evs], se = sqrt(diag(V)[evs]))
  out <- rbind(out, data.table(anio = ref, coef = 0, se = 0))
  setorder(out, anio)
  out[, `:=`(li = coef - 1.96 * se, ls = coef + 1.96 * se, variable = y)]
  out
}
