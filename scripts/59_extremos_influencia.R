# Análisis de valores extremos e influencia del modelo final S, según Roback y Legler, Beyond Multiple Linear Regression.
#   S: casos ~ arrastre_z + aptitud_termica_pob_z + región (fija) + (1 | año) + offset(log población), NB2, ML, 2015–2025 (n = 99).
#   Datos: datos/procesados/base_region_anio.csv (55, que reproduce S). En los reajustes se usa la estandarización del
#   modelo completo (columnas _z de la base), sin volver a estandarizar.
#   (A) Extremos: residuos de Pearson y de devianza (4.4.8), residuos simulados DHARMa (como 46), apalancamiento h_ii
#       del GLM equivalente (extensión de 1.6.1) y distancia de Mahalanobis de (arrastre, aptitud), global y dentro de región.
#   (B) Influencia en los coeficientes: quitar y reajustar (4.10.7, 6.5.7, 6.5.9) por observación (DFBETAS, extensión),
#       por año, por región y en casos puntuales; RR con IC por perfil (4.4.3, como 41) y prueba de razón de
#       verosimilitudes (drop-in-deviance, 4.4.4 y 8.8.2) de cada predictor.
#   (C) Influencia en la estimación: distancia de Cook en los efectos fijos (1.6.1, adaptada), DFFITS (extensión), cambio
#       en las tasas ajustadas, σ_a, pseudo R² y R²; y, para las exclusiones influyentes, 2026 como en el script 44
#       (REML, β ~ N, u ~ N(0, σ²_a), y ~ BN2, Holm sobre las regiones), con 5 000 sorteos.
# Criterio de influyente (fijado antes de ver resultados): algún RR cambia más de 20 %, el IC95 pasa a incluir 1,
#   el p de la prueba de razón de verosimilitudes pasa a ser ≥ 0,05, o la distancia de Cook supera 4/n.
# No cambia el modelo final ni ningún resultado anterior: solo escribe modelo/resultados/s21_* y figuras/s21_*.
suppressWarnings(suppressMessages({ library(glmmTMB); library(MASS); library(DHARMa); library(ggplot2); library(ggrepel); library(patchwork) }))
r <- function(f) read.csv(file.path("modelo/resultados", f), fileEncoding = "UTF-8", check.names = FALSE)
salida <- function(x, f) write.csv(x, file.path("modelo/resultados", f), row.names = FALSE, fileEncoding = "UTF-8")
# Archivos que lee el script: se comprueba al final que no cambiaron
protegidos <- c("datos/procesados/base_region_anio.csv", "modelo/resultados/s13_explicacion_coeficientes.csv",
                "modelo/resultados/s13_explicacion_ajuste.csv", "modelo/resultados/s14_2026_evaluacion.csv",
                "modelo/resultados/s15_modelo_S_theta.csv", "modelo/resultados/s15_supuestos_S_dharma.csv")
md5_antes <- tools::md5sum(protegidos)

# ------------------------------------------------------------------------------------------------------------
# 0. Herramientas del libro
# ------------------------------------------------------------------------------------------------------------
libro <- data.frame(
  herramienta = c("Residuos de Pearson", "Residuos de devianza", "Gráfico de residuos frente a ajustados",
                  "Apalancamiento (gráfico Residuals vs. Leverage)", "Distancia de Cook", "Quitar una observación extrema y reajustar",
                  "Prueba de razón de verosimilitudes (drop-in-deviance)", "IC de la razón de tasas (exponenciar el IC del coeficiente; perfil)",
                  "Valores extremos y problemas numéricos en modelos multinivel", "ML en modelos multinivel generalizados",
                  "Residuos simulados (DHARMa)", "Matriz sombrero h_ii del GLM equivalente", "Distancia de Mahalanobis de los predictores",
                  "DFBETAS", "DFFITS", "Distancia de Cook en efectos fijos de un GLMM", "Quitar años o regiones enteros (grupos)"),
  pregunta = c("A", "A", "A", "A", "B y C", "B", "B", "B", "A", "B", "A", "A", "A", "B", "C", "C", "B y C"),
  seccion = c("4.4.8 Residuals for Poisson Models (optional)", "4.4.8 Residuals for Poisson Models (optional)",
              "4.4.8 (figura 4.7) y 1.6.1", "1.6.1 Simple Linear Regression with a Continuous Predictor",
              "1.6.1 Simple Linear Regression with a Continuous Predictor",
              "4.10.7 Residual Plot; 6.5.7 Residuals for Binomial Regression; 6.5.9 Summary; 4.6.2 y 4.9.3",
              "4.4.4 Using Deviances to Compare Models; 8.8.2 Model Comparisons", "4.4.3 Estimation and Inference",
              "10.5 Encountering Boundary Constraints", "11.6 Parametric Bootstrap for Model Comparisons (remite a 8.5.4)",
              "EXTENSIÓN (no está en el libro); se apoya en 4.4.8", "EXTENSIÓN; se apoya en 1.6.1", "EXTENSIÓN; se apoya en 1.6.1",
              "EXTENSIÓN; se apoya en 6.5.7 y 4.10.7", "EXTENSIÓN; se apoya en 1.6.1 y 4.10.7", "EXTENSIÓN de 1.6.1",
              "EXTENSIÓN de 4.10.7 y 6.5.7 (el libro quita una observación)"),
  modelo_en_el_libro = c("Poisson (tamaño del hogar, Filipinas); binomial en 6.5.7", "Poisson (tamaño del hogar); binomial en 6.5.7",
                         "Poisson (tamaño del hogar); regresión lineal (Kentucky Derby)", "Regresión lineal (Kentucky Derby, Model 2)",
                         "Regresión lineal (Kentucky Derby, Model 2)",
                         "ZIP (consumo de alcohol); binomial (Alabama, Greensboro); Poisson y NB (delitos en campus)",
                         "Poisson (tamaño del hogar); multinivel normal (ansiedad musical)", "Poisson (tamaño del hogar)",
                         "Multinivel de tres niveles (semillas)", "Multinivel binomial (faltas en básquetbol)",
                         "—", "—", "—", "—", "—", "—", "—"),
  cita = c("\"after standardizing we expect most Pearson residuals to fall between -2 and 2\"",
           "\"deviance residuals have some useful properties that make them a better choice for Poisson regression\"",
           "\"We will typically use the deviance residuals and predicted counts\"",
           "\"Points with high leverage (having unusual values of the predictors) and/or high absolute residuals can have an undue influence\"",
           "\"Influential points would be denoted by high values of Cook's Distance\" (sin valor numérico de corte)",
           "\"we could remove Greensboro and refit our interaction model, checking to see if model coefficients changed in a noticeable way\"",
           "\"A large drop-in-deviance favors the larger model\"",
           "\"It is best to construct a confidence interval for the coefficient and then exponentiate the endpoints\"",
           "\"extreme ranges, outliers, or are highly correlated\" dificultan hallar los estimadores de máxima verosimilitud",
           "\"full maximum likelihood (ML) estimation procedures are typically used regardless of the situation\"",
           "Ya usados en el diagnóstico del modelo final (script 46)", "El libro usa el gráfico de apalancamiento de R sin definir h_ii",
           "El libro define el apalancamiento como \"unusual values of the predictors\"", "El libro compara coeficientes con y sin la observación",
           "—", "—", "—"),
  umbral = c("|r| > 2 (del libro); > 3 por convención", "Ninguno en el libro: |r| > 2 y > 3 por convención", "Visual",
             "Ninguno en el libro: h > 2p/n por convención", "Ninguno en el libro (líneas de corte del gráfico de R): 4/n por convención",
             "\"cambio notorio\": aquí, el criterio de influyente fijado de antemano", "p < 0,05", "—", "—", "—",
             "Residuo simulado 0 o 1 (fuera de la envolvente simulada)", "2p/n", "χ²₂ al 97,5 % (7,38), por convención",
             "2/√n", "2√(p/n)", "4/n", "Criterio de influyente"))
salida(libro, "s21_libro_herramientas.csv")

# ------------------------------------------------------------------------------------------------------------
# 1. Datos y modelo completo (controles contra 13 y 15)
# ------------------------------------------------------------------------------------------------------------
base <- read.csv("datos/procesados/base_region_anio.csv", fileEncoding = "UTF-8")
prep <- function(x) { x$region <- factor(x$region); x$anio_f <- factor(x$anio); x$casos <- x$casos_escalados
  x$y_log <- log1p(1e5 * x$casos / x$poblacion); x$id <- paste(x$region, x$anio); x }
d <- prep(subset(base, conjunto == "ajuste")); n26 <- prep(subset(base, conjunto == "evaluacion_2026"))
n26 <- n26[order(n26$region), ]
stopifnot(nrow(d) == 99, nrow(n26) == 9)
pred <- c("arrastre_z", "aptitud_termica_pob_z")
ajustar <- function(datos, terminos = pred, reml = FALSE, ref = NULL) {
  datos$region <- droplevels(datos$region); datos$anio_f <- droplevels(datos$anio_f)
  if (!is.null(ref)) datos$region <- relevel(datos$region, ref = ref)
  f <- as.formula(paste("casos ~", paste(c(terminos, "region", "(1 | anio_f)", "offset(log(poblacion))"), collapse = " + ")))
  w <- character()
  m <- withCallingHandlers(glmmTMB(f, family = nbinom2, data = datos, REML = reml),
                           warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") })
  attr(m, "avisos") <- paste(unique(w), collapse = " | "); m
}
sigma_a <- function(m) attr(VarCorr(m)$cond$anio_f, "stddev")[[1]]
lrt_p <- function(m0, m1) pchisq(as.numeric(2 * (logLik(m1) - logLik(m0))), attr(logLik(m1), "df") - attr(logLik(m0), "df"), lower.tail = FALSE)
r2 <- function(datos, yh) { y <- datos$y_log; yc <- y - ave(y, datos$region); yhc <- yh - ave(yh, datos$region)
  c(total = 1 - sum((y - yh)^2) / sum((y - mean(y))^2), dentro = 1 - sum((yc - yhc)^2) / sum(yc^2)) }
ylog <- function(datos, mu) log1p(1e5 * mu / datos$poblacion)

m <- ajustar(d); b <- fixef(m)$cond; V <- vcov(m)$cond; ee <- sqrt(diag(V)); p <- length(b); n <- nrow(d)
co13 <- r("s13_explicacion_coeficientes.csv"); aj13 <- r("s13_explicacion_ajuste.csv")
th <- r("s15_modelo_S_theta.csv")
m0 <- ajustar(d, character())
r2m <- r2(d, ylog(d, predict(m, re.form = NA, type = "response"))); r2c <- r2(d, ylog(d, fitted(m)))
pseudo <- (sigma_a(m0)^2 - sigma_a(m)^2) / sigma_a(m0)^2
fin <- aj13[aj13$modelo == "final", ]
control <- data.frame(
  control = c("coeficientes ML = s13 (dif. máx.)", "θ ML = s15 (dif.)", "pseudo R² = s13 (dif.)", "R² marginal total = s13 (dif.)",
              "R² marginal dentro = s13 (dif.)", "R² condicional total = s13 (dif.)", "R² condicional dentro = s13 (dif.)"),
  valor = c(max(abs(b[co13$termino] - co13$estimado)), abs(sigma(m) - th$theta[th$ajuste == "ML"]), abs(pseudo - fin$pseudo_r2_anio),
            abs(r2m[1] - fin$r2_marginal_total), abs(r2m[2] - fin$r2_marginal_dentro), abs(r2c[1] - fin$r2_condicional_total),
            abs(r2c[2] - fin$r2_condicional_dentro)))
print(control); stopifnot(all(control$valor < 1e-6))
ci_full <- exp(confint(m, method = "profile", parm = pred))
rr_full <- exp(b[pred])
p_full <- c(arrastre_z = lrt_p(ajustar(d, "aptitud_termica_pob_z"), m), aptitud_termica_pob_z = lrt_p(ajustar(d, "arrastre_z"), m))

# ------------------------------------------------------------------------------------------------------------
# (A) Valores extremos
# ------------------------------------------------------------------------------------------------------------
y <- d$casos; mu <- fitted(m); theta <- sigma(m)
pearson <- (y - mu) / sqrt(mu + mu^2 / theta)
stopifnot(max(abs(pearson - residuals(m, type = "pearson"))) < 1e-8)
dev_i <- 2 * (ifelse(y > 0, y * log(y / mu), 0) - (y + theta) * log((y + theta) / (mu + theta)))
devianza <- sign(y - mu) * sqrt(pmax(dev_i, 0))
sim <- simulateResiduals(m, n = 1000, seed = 2026)      # igual que 46
dh <- residuals(sim)
dh15 <- r("s15_supuestos_S_dharma.csv")
stopifnot(abs(testUniformity(sim, plot = FALSE)$statistic - dh15$estadistico[1]) < 1e-12)
# Apalancamiento: matriz sombrero ponderada del GLM NB2 equivalente (región fija), pesos de trabajo μ/(1 + μ/θ)
X <- model.matrix(~ arrastre_z + aptitud_termica_pob_z + region, d)
Xw <- X * sqrt(mu / (1 + mu / theta))
h <- rowSums((Xw %*% solve(crossprod(Xw))) * Xw)
stopifnot(abs(sum(h) - p) < 1e-8, ncol(X) == p)
# Mahalanobis de (arrastre, aptitud): global y dentro de región (centro de la región, covarianza combinada dentro de región)
Z <- as.matrix(d[, pred])
md_global <- mahalanobis(Z, colMeans(Z), cov(Z))
Zc <- Z - apply(Z, 2, function(v) ave(v, d$region))
Sw <- crossprod(Zc) / (n - nlevels(d$region))
md_region <- rowSums((Zc %*% solve(Sw)) * Zc)
corte_md <- qchisq(0.975, 2); corte_h <- 2 * p / n
ext <- data.frame(region = d$region, anio = d$anio, casos_obs = y, casos_ajustados = mu, tasa_obs = 1e5 * y / d$poblacion,
                  tasa_ajustada = 1e5 * mu / d$poblacion, arrastre = d$arrastre, aptitud = d$aptitud_termica_pob,
                  arrastre_z = d$arrastre_z, aptitud_z = d$aptitud_termica_pob_z,
                  r_pearson = pearson, r_devianza = devianza, r_dharma = dh, h = h, r_pearson_std = pearson / sqrt(1 - h),
                  mahal_global = md_global, mahal_region = md_region)
ext$atipico_pearson_2 <- abs(ext$r_pearson) > 2; ext$atipico_pearson_3 <- abs(ext$r_pearson) > 3
ext$atipico_devianza_2 <- abs(ext$r_devianza) > 2; ext$atipico_devianza_3 <- abs(ext$r_devianza) > 3
ext$atipico_dharma <- ext$r_dharma == 0 | ext$r_dharma == 1
ext$apalanc_h <- ext$h > corte_h; ext$apalanc_mahal_global <- ext$mahal_global > corte_md; ext$apalanc_mahal_region <- ext$mahal_region > corte_md
ext$atipico <- ext$atipico_pearson_2 | ext$atipico_devianza_2 | ext$atipico_dharma
ext$apalancamiento <- ext$apalanc_h | ext$apalanc_mahal_global | ext$apalanc_mahal_region
ext$extremo_en_ambos <- ext$atipico & ext$apalancamiento
salida(ext, "s21_extremos.csv")
cat("\n(A) Atípicos (|Pearson| o |devianza| > 2, o DHARMa fuera de la envolvente):\n")
print(subset(ext, atipico, c(region, anio, casos_obs, casos_ajustados, r_pearson, r_devianza, r_dharma, h)), digits = 3, row.names = FALSE)
cat("Apalancamiento (h > 2p/n =", round(corte_h, 3), "o Mahalanobis >", round(corte_md, 2), "):\n")
print(subset(ext, apalancamiento, c(region, anio, h, mahal_global, mahal_region, apalanc_h, apalanc_mahal_global, apalanc_mahal_region)), digits = 3, row.names = FALSE)

# A4. 2026 (solo contexto): distancia respecto del rango 2015–2025 y Mahalanobis
Z26 <- as.matrix(n26[, pred])
cen_reg <- aggregate(d[, pred], list(region = d$region), mean)
Zc26 <- Z26 - as.matrix(cen_reg[match(n26$region, cen_reg$region), pred])
extra26 <- do.call(rbind, lapply(c("arrastre", "aptitud_termica_pob"), function(v) {
  rg <- aggregate(d[[v]], list(region = d$region), range); s <- sd(d[[v]])
  x <- n26[[v]]; mn <- rg$x[match(n26$region, rg$region), 1]; mx <- rg$x[match(n26$region, rg$region), 2]
  data.frame(variable = v, region = n26$region, valor_2026 = x, min_region = mn, max_region = mx, min_global = min(d[[v]]), max_global = max(d[[v]]),
             fuera_rango_region_DE = ifelse(x < mn, (x - mn) / s, ifelse(x > mx, (x - mx) / s, 0)),
             en_borde_region = x == mn | x == mx)
}))
extra26$mahal_global_2026 <- rep(mahalanobis(Z26, colMeans(Z), cov(Z)), 2)
extra26$mahal_region_2026 <- rep(rowSums((Zc26 %*% solve(Sw)) * Zc26), 2)
extra26$max_mahal_global_2015_2025 <- max(md_global); extra26$max_mahal_region_2015_2025 <- max(md_region)
salida(extra26, "s21_extrapolacion_2026.csv")
cat("\n(A4) 2026, casos marcados:\n")
print(subset(extra26, (variable == "arrastre" & region %in% c("H. Caribe", "Brunca")) | (variable == "aptitud_termica_pob" & region == "Pacífico Central")), digits = 3, row.names = FALSE)

# ------------------------------------------------------------------------------------------------------------
# (B) y (C): una exclusión cualquiera
# ------------------------------------------------------------------------------------------------------------
eta_full <- predict(m, type = "link", se.fit = TRUE)
excluir <- function(quitar, etiqueta, tipo, ref = NULL, perfil = TRUE) {
  sub <- d[!quitar, ]; mi <- ajustar(sub, ref = ref); bi <- fixef(mi)$cond
  out <- data.frame(tipo = tipo, excluido = etiqueta, n = nrow(sub), referencia = levels(droplevels(sub$region))[1])
  for (v in pred) {
    ci <- if (perfil) tryCatch(exp(confint(mi, method = "profile", parm = v)), error = function(e) NULL) else NULL
    metodo <- if (is.null(ci)) "Wald" else "perfil"
    if (is.null(ci)) ci <- exp(confint(mi, method = "wald", parm = v))
    pv <- lrt_p(ajustar(sub, setdiff(pred, v)), mi)
    k <- if (v == "arrastre_z") "arrastre" else "aptitud"
    out[[paste0("rr_", k)]] <- exp(bi[[v]]); out[[paste0("ic_inf_", k)]] <- ci[1, 1]; out[[paste0("ic_sup_", k)]] <- ci[1, 2]
    out[[paste0("ic_metodo_", k)]] <- metodo; out[[paste0("p_lrt_", k)]] <- pv
    out[[paste0("cambio_rr_", k)]] <- exp(bi[[v]]) / rr_full[[v]] - 1
    out[[paste0("dfbetas_", k)]] <- (b[[v]] - bi[[v]]) / ee[[v]]
  }
  # Cook: si la exclusión cambia el nivel de referencia (quitar Brunca), se compara con el modelo completo
  # reparametrizado con esa misma referencia (mismo ajuste), para que intercepto y regiones sean comparables
  bF <- b; VF <- V
  if (out$referencia != levels(d$region)[1]) { mF <- ajustar(d, ref = out$referencia); bF <- fixef(mF)$cond; VF <- vcov(mF)$cond }
  comunes <- intersect(names(bF), names(bi))
  db <- bF[comunes] - bi[comunes]
  out$cook <- as.numeric(t(db) %*% solve(VF[comunes, comunes]) %*% db) / length(comunes)
  out$cook_param <- length(comunes)
  out$sigma_a <- sigma_a(mi); out$theta <- sigma(mi)
  # Estimación de conjunto: tasas ajustadas de las filas que quedan, frente al modelo completo
  rel <- fitted(mi) / mu[!quitar] - 1
  out$cambio_tasa_max <- max(abs(rel)); out$cambio_tasa_mediana <- median(abs(rel))
  m0i <- ajustar(sub, character())
  out$pseudo_r2 <- (sigma_a(m0i)^2 - sigma_a(mi)^2) / sigma_a(m0i)^2
  rm_ <- r2(sub, ylog(sub, predict(mi, re.form = NA, type = "response"))); rc_ <- r2(sub, ylog(sub, fitted(mi)))
  out$r2_marg_total <- rm_[1]; out$r2_marg_dentro <- rm_[2]; out$r2_cond_total <- rc_[1]; out$r2_cond_dentro <- rc_[2]
  # DFFITS (solo cuando se quita una fila): cambio del predictor lineal de esa fila, en escala log, sobre su EE
  if (sum(quitar) == 1) {
    i <- which(quitar)
    out$dffits <- (eta_full$fit[i] - predict(mi, newdata = d[i, ], type = "link")) / eta_full$se.fit[i]
  } else out$dffits <- NA
  out$pdHess <- isTRUE(mi$sdr$pdHess); out$avisos <- attr(mi, "avisos")
  out
}
marcar <- function(x) {
  x$cambio_rr_20 <- abs(x$cambio_rr_arrastre) > 0.20 | abs(x$cambio_rr_aptitud) > 0.20
  x$ic_incluye_1 <- x$ic_inf_arrastre <= 1 | x$ic_inf_aptitud <= 1
  x$p_lrt_no_sig <- x$p_lrt_arrastre >= 0.05 | x$p_lrt_aptitud >= 0.05
  x$cook_supera <- x$cook > 4 / n
  x$influyente <- x$cambio_rr_20 | x$ic_incluye_1 | x$p_lrt_no_sig | x$cook_supera
  x
}

# (B1/C1/C2) Por observación: 99 reajustes
cat("\nReajustes por observación...\n")
obs <- marcar(do.call(rbind, lapply(seq_len(n), function(i) {
  o <- excluir(seq_len(n) == i, d$id[i], "observación"); o$region <- as.character(d$region[i]); o$anio <- d$anio[i]; o })))
obs$dfbetas_supera <- abs(obs$dfbetas_arrastre) > 2 / sqrt(n) | abs(obs$dfbetas_aptitud) > 2 / sqrt(n)
obs$dffits_supera <- abs(obs$dffits) > 2 * sqrt(p / n)
salida(obs, "s21_influencia_obs.csv")

# (B2) Por año (11) y por región (9, con droplevels y verificación del nivel de referencia con relevel)
anios <- marcar(do.call(rbind, lapply(sort(unique(d$anio)), function(a) excluir(d$anio == a, as.character(a), "año"))))
salida(anios, "s21_influencia_anio.csv")
regs <- marcar(do.call(rbind, lapply(levels(d$region), function(g) {
  o <- excluir(d$region == g, g, "región")
  otra <- rev(levels(droplevels(d$region[d$region != g])))[1]
  mr <- ajustar(d[d$region != g, ], ref = otra)
  o$referencia_relevel <- otra
  o$dif_relevel <- max(abs(fixef(mr)$cond[pred] - log(c(o$rr_arrastre, o$rr_aptitud))))
  o })))
stopifnot(all(regs$dif_relevel < 1e-4))
salida(regs, "s21_influencia_region.csv")

# (B3) Casos puntuales
punt <- marcar(rbind(
  excluir(d$region == "Brunca" & d$anio == 2024, "Brunca 2024", "puntual"),
  excluir(d$anio %in% c(2023, 2024), "2023 y 2024", "puntual"),
  excluir(d$region == "Occidente", "Occidente", "puntual")))
salida(punt, "s21_influencia_puntual.csv")

completo <- data.frame(tipo = "completo", excluido = "ninguno", rr_arrastre = rr_full[[1]], ic_inf_arrastre = ci_full[1, 1],
                       ic_sup_arrastre = ci_full[1, 2], rr_aptitud = rr_full[[2]], ic_inf_aptitud = ci_full[2, 1], ic_sup_aptitud = ci_full[2, 2],
                       p_lrt_arrastre = p_full[[1]], p_lrt_aptitud = p_full[[2]], sigma_a = sigma_a(m), theta = sigma(m), pseudo_r2 = pseudo,
                       r2_marg_total = r2m[[1]], r2_marg_dentro = r2m[[2]], r2_cond_total = r2c[[1]], r2_cond_dentro = r2c[[2]])
print(completo, digits = 4)
cols <- c("excluido", "rr_arrastre", "ic_inf_arrastre", "ic_sup_arrastre", "p_lrt_arrastre", "rr_aptitud", "ic_inf_aptitud",
          "ic_sup_aptitud", "p_lrt_aptitud", "sigma_a", "theta", "cook", "cambio_tasa_max", "influyente")
cat("\nPor año:\n"); print(anios[, cols], digits = 3, row.names = FALSE)
cat("\nPor región:\n"); print(regs[, c(cols, "referencia", "dif_relevel")], digits = 3, row.names = FALSE)
cat("\nPuntuales:\n"); print(punt[, cols], digits = 3, row.names = FALSE)
cat("\nObservaciones influyentes:", sum(obs$influyente), "\n")
print(subset(obs, influyente | dfbetas_supera | dffits_supera, c(excluido, cambio_rr_arrastre, cambio_rr_aptitud, ic_incluye_1,
             p_lrt_no_sig, cook, dfbetas_arrastre, dfbetas_aptitud, dffits, influyente)), digits = 3, row.names = FALSE)

# ------------------------------------------------------------------------------------------------------------
# (C4) 2026 para las exclusiones influyentes (REML y simulación del script 44, 5 000 sorteos)
# ------------------------------------------------------------------------------------------------------------
eval26 <- function(quitar, etiqueta, B, semilla = 2026) {
  sub <- d[!quitar, ]; mr <- ajustar(sub, reml = TRUE)
  pn <- n26[n26$region %in% unique(sub$region), ]
  pn$region <- factor(as.character(pn$region), levels = levels(droplevels(sub$region)))
  bh <- fixef(mr)$cond; Vr <- vcov(mr)$cond
  Xn <- model.matrix(~ arrastre_z + aptitud_termica_pob_z + region, pn)[, names(bh), drop = FALSE]
  set.seed(semilla)
  beta <- mvrnorm(B, bh, Vr); u <- rnorm(B, 0, sigma_a(mr))
  eta <- Xn %*% t(beta) + matrix(u, nrow(Xn), B, byrow = TRUE) + log(pn$poblacion)
  ysim <- matrix(rnbinom(length(eta), mu = exp(eta), size = sigma(mr)), nrow(Xn), B)
  todas <- nrow(pn) == 9
  if (todas) ysim <- rbind(ysim, colSums(ysim))
  ob <- c(pn$casos, if (todas) sum(pn$casos))
  q <- t(apply(ysim, 1, quantile, c(0.5, 0.025, 0.975)))
  p2 <- pmin(1, 2 * pmin(rowMeans(ysim <= ob), rowMeans(ysim >= ob)))
  reg <- seq_len(nrow(pn)); ph <- p.adjust(p2[reg], "holm")
  out <- data.frame(excluido = etiqueta, B = B, region = c(as.character(pn$region), if (todas) "Nacional"), observado = ob,
                    mediana = q[, 1], ip95_inf = q[, 2], ip95_sup = q[, 3], p_dos_colas = p2, p_holm = c(ph, if (todas) NA),
                    sigma_a_reml = sigma_a(mr))
  out$fuera_ip95 <- out$observado < out$ip95_inf | out$observado > out$ip95_sup
  out$min_p_holm <- min(ph); out$regiones_fuera_ip95 <- sum(out$fuera_ip95[reg]); out
}
# Control: con 20 000 sorteos y la misma semilla se reproduce s14_2026_evaluacion.csv (modelo S)
c26 <- eval26(rep(FALSE, n), "ninguno", 20000)
s14 <- subset(r("s14_2026_evaluacion.csv"), modelo == "S")
dif14 <- max(abs(c26$mediana - s14$mediana[match(c26$region, s14$region)]), abs(c26$ip95_sup - s14$ip95_sup[match(c26$region, s14$region)]),
             abs(c26$p_dos_colas - s14$p_dos_colas[match(c26$region, s14$region)]))
cat("\nControl 2026: diferencia máxima con s14 (mediana, IP95 superior, p) =", dif14, "\n")
control <- rbind(control, data.frame(control = c("2026 con 20 000 sorteos = s14 (dif. máx.)", "relevel en exclusiones por región (dif. máx. de log RR)"),
                                     valor = c(dif14, max(regs$dif_relevel))))
stopifnot(dif14 < 1e-6)
infl <- rbind(obs[obs$influyente, c("tipo", "excluido")], anios[anios$influyente, c("tipo", "excluido")],
              regs[regs$influyente, c("tipo", "excluido")], punt[punt$influyente, c("tipo", "excluido")])
quitar_de <- function(tipo, e) switch(tipo, "observación" = d$id == e, "año" = d$anio == as.integer(e), "región" = d$region == e,
                                       "puntual" = switch(e, "Brunca 2024" = d$id == "Brunca 2024", "2023 y 2024" = d$anio %in% c(2023, 2024),
                                                          "Occidente" = d$region == "Occidente"))
res26 <- rbind(eval26(rep(FALSE, n), "ninguno (modelo completo)", 5000),
               if (nrow(infl)) do.call(rbind, lapply(seq_len(nrow(infl)), function(k)
                 cbind(eval26(quitar_de(infl$tipo[k], infl$excluido[k]), paste0(infl$tipo[k], ": ", infl$excluido[k]), 5000)))))
salida(res26, "s21_influencia_2026.csv")
cat("\n2026 (Occidente y Nacional):\n")
print(subset(res26, region %in% c("Occidente", "Nacional"), c(excluido, region, observado, mediana, ip95_inf, ip95_sup, p_dos_colas, p_holm, min_p_holm, regiones_fuera_ip95)),
      digits = 3, row.names = FALSE)
salida(control, "s21_controles.csv")

# ------------------------------------------------------------------------------------------------------------
# Figuras
# ------------------------------------------------------------------------------------------------------------
tema <- theme_minimal(base_size = 10) + theme(panel.grid.minor = element_blank(), plot.title = element_text(face = "bold", size = 10))
ext$etiqueta <- ifelse(ext$atipico | ext$apalancamiento, paste(ext$region, ext$anio), NA)
g_a1 <- ggplot(ext, aes(casos_ajustados, r_devianza)) +
  geom_hline(yintercept = c(-2, 2), linetype = "dashed", colour = "grey55") + geom_hline(yintercept = 0, colour = "grey75") +
  geom_point(aes(colour = atipico), size = 1.8) + scale_x_log10() +
  scale_colour_manual(values = c(`FALSE` = "#5b7c99", `TRUE` = "#c0392b"), guide = "none") +
  geom_text_repel(aes(label = etiqueta), size = 2.6, max.overlaps = 30, na.rm = TRUE) +
  labs(title = "Residuos de devianza frente a casos ajustados (4.4.8)", x = "Casos ajustados (escala log)", y = "Residuo de devianza") + tema
hs <- seq(0.005, max(ext$h) * 1.05, length.out = 200)
cont <- do.call(rbind, lapply(c(0.5, 1), function(D) data.frame(h = hs, r = sqrt(D * p * (1 - hs) / hs), D = D)))
g_a2 <- ggplot(ext, aes(h, r_pearson_std)) +
  geom_line(data = cont, aes(h, r, group = D), linetype = "dotted", colour = "grey40") +
  geom_line(data = cont, aes(h, -r, group = D), linetype = "dotted", colour = "grey40") +
  geom_vline(xintercept = corte_h, linetype = "dashed", colour = "grey55") + geom_hline(yintercept = c(-2, 2), linetype = "dashed", colour = "grey55") +
  geom_point(aes(colour = apalancamiento), size = 1.8) +
  scale_colour_manual(values = c(`FALSE` = "#5b7c99", `TRUE` = "#d68910"), guide = "none") +
  geom_text_repel(aes(label = etiqueta), size = 2.6, max.overlaps = 30, na.rm = TRUE) +
  coord_cartesian(ylim = c(-5, 5)) +
  labs(title = "Residuos frente a apalancamiento (1.6.1; h: extensión)",
       x = sprintf("Apalancamiento h (línea: 2p/n = %.2f)", corte_h), y = "Residuo de Pearson estandarizado",
       caption = "Punteado: contornos de Cook 0,5 y 1 (aproximación del GLM). Rojo/naranja: atípico/apalancamiento.") + tema
ggsave("figuras/s21_extremos.png", g_a1 + g_a2, width = 11, height = 5, dpi = 200, bg = "white")

obs$etq <- ifelse(obs$dfbetas_supera, obs$excluido, NA)
larga <- rbind(data.frame(i = seq_len(n), v = "Arrastre", dfb = obs$dfbetas_arrastre, etq = ifelse(abs(obs$dfbetas_arrastre) > 2 / sqrt(n), obs$excluido, NA)),
               data.frame(i = seq_len(n), v = "Aptitud térmica", dfb = obs$dfbetas_aptitud, etq = ifelse(abs(obs$dfbetas_aptitud) > 2 / sqrt(n), obs$excluido, NA)))
g_b1 <- ggplot(larga, aes(i, dfb)) + geom_hline(yintercept = c(-1, 1) * 2 / sqrt(n), linetype = "dashed", colour = "grey55") +
  geom_segment(aes(xend = i, yend = 0), colour = "#5b7c99") + geom_point(size = 1.2, colour = "#5b7c99") +
  geom_text_repel(aes(label = etq), size = 2.4, max.overlaps = 30, na.rm = TRUE) + facet_wrap(~ v, ncol = 1) +
  labs(title = "DFBETAS por observación (extensión; línea: 2/√n)", x = "Observación (región, año)", y = "DFBETAS") + tema
grp <- rbind(anios, regs[, names(anios)])
fr <- rbind(data.frame(grupo = grp$tipo, excl = grp$excluido, v = "Arrastre (RR por 1 DE)", rr = grp$rr_arrastre, li = grp$ic_inf_arrastre, ls = grp$ic_sup_arrastre, inf = grp$influyente),
            data.frame(grupo = grp$tipo, excl = grp$excluido, v = "Aptitud térmica (RR por 1 DE)", rr = grp$rr_aptitud, li = grp$ic_inf_aptitud, ls = grp$ic_sup_aptitud, inf = grp$influyente))
fr$excl <- factor(paste0(ifelse(fr$grupo == "año", "sin ", "sin "), fr$excl), levels = rev(unique(paste0("sin ", grp$excluido))))
ref <- data.frame(v = c("Arrastre (RR por 1 DE)", "Aptitud térmica (RR por 1 DE)"), rr = rr_full, li = ci_full[, 1], ls = ci_full[, 2])
g_b2 <- ggplot(fr, aes(rr, excl)) +
  geom_rect(data = ref, aes(xmin = li, xmax = ls, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = "grey90") +
  geom_vline(data = ref, aes(xintercept = rr), colour = "grey40") + geom_vline(xintercept = 1, linetype = "dashed", colour = "#c0392b") +
  geom_errorbar(aes(xmin = li, xmax = ls, colour = inf), width = 0.3, orientation = "y") + geom_point(aes(colour = inf), size = 1.8) +
  scale_colour_manual(values = c(`FALSE` = "#5b7c99", `TRUE` = "#d68910"), labels = c("no influyente", "influyente"), name = NULL) +
  scale_x_log10() + facet_wrap(~ v, scales = "free_x") +
  labs(title = "RR (IC 95 %, perfil) al quitar cada año y cada región", subtitle = "Gris: RR e IC del modelo completo", x = "Razón de tasas (escala log)", y = NULL) +
  tema + theme(legend.position = "bottom")
ggsave("figuras/s21_influencia_coef.png", g_b1 / g_b2 + plot_layout(heights = c(1, 1.3)), width = 10, height = 11, dpi = 200, bg = "white")

ie <- rbind(data.frame(i = seq_len(n), m = "Distancia de Cook (efectos fijos; línea: 4/n)", val = obs$cook, corte = 4 / n,
                       etq = ifelse(obs$cook > 4 / n, obs$excluido, NA)),
            data.frame(i = seq_len(n), m = "DFFITS (escala log; líneas: ±2√(p/n))", val = obs$dffits, corte = 2 * sqrt(p / n),
                       etq = ifelse(abs(obs$dffits) > 2 * sqrt(p / n), obs$excluido, NA)))
g_c <- ggplot(ie, aes(i, val)) +
  geom_hline(aes(yintercept = corte), linetype = "dashed", colour = "grey55") +
  geom_hline(data = subset(ie, grepl("DFFITS", m)), aes(yintercept = -corte), linetype = "dashed", colour = "grey55") +
  geom_segment(aes(xend = i, yend = 0), colour = "#5b7c99") + geom_point(size = 1.2, colour = "#5b7c99") +
  geom_text_repel(aes(label = etq), size = 2.5, max.overlaps = 30, na.rm = TRUE) +
  facet_wrap(~ m, ncol = 1, scales = "free_y") + labs(title = "Influencia en la estimación, por observación", x = "Observación (región, año)", y = NULL) + tema
ggsave("figuras/s21_influencia_estim.png", g_c, width = 10, height = 7, dpi = 200, bg = "white")

md5 <- data.frame(archivo = protegidos, md5_antes = unname(md5_antes), md5_despues = unname(tools::md5sum(protegidos)))
md5$sin_cambios <- md5$md5_antes == md5$md5_despues
salida(md5, "s21_md5.csv"); print(md5[, c("archivo", "sin_cambios")]); stopifnot(all(md5$sin_cambios))
