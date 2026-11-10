# =============================================================================
# Proyecto PISA Colombia - Script 04: ¿Quién supera el promedio en ciencias?
#   Regresión logística (con BRR y Rubin) y random forest.
#
# Se construye paso a paso. Corre cada paso y revisa su salida antes de seguir.
#   PASO 1. Cargar la base imputada, preparar variables y revisar la respuesta.
#   PASO 2. Logística en la base 1.  PASO 3. Logística en 10 bases con BRR + Rubin.
#   PASO 4. Random forest.  PASO 5. Comparación de los dos métodos.
# =============================================================================

library(ggplot2)
if (!requireNamespace("ranger", quietly = TRUE)) install.packages("ranger")   # para el random forest
library(ranger)

ruta_rds <- "./CY09_MS_STU_PUF/colombia_imputada.rds"
if (!file.exists(ruta_rds)) ruta_rds <- file.choose()
dir_salida <- file.path(dirname(ruta_rds), "salidas_logistica_rf")
dir.create(dir_salida, showWarnings = FALSE)

# =============================================================================
# PASO 1. Cargar, preparar variables y revisar la variable respuesta
#   Respuesta: sobre_promedio = 1 si el estudiante supera la media ponderada
#   de Colombia en su valor plausible (unos 414 puntos), 0 si no.
#   Ya viene creada desde el script 02, una por base (una por valor plausible).
# =============================================================================
imp   <- readRDS(ruta_rds)
bases <- imp$bases
pesos_rep <- imp$pesos_rep

# 1.1 Mismas variables que en el script 03 (M3)
agrupar_zona <- function(z) {
  k <- as.integer(z)   # 1 rural, 2 pueblo pequeño, 3 pueblo, 4 ciudad, 5 ciudad grande, 6 megaciudad
  factor(ifelse(k <= 3, "Rural y pueblos", ifelse(k == 4, "Ciudad", "Ciudad grande")),
         levels = c("Rural y pueblos", "Ciudad", "Ciudad grande"))
}
z_pond <- function(x, w) (x - weighted.mean(x, w)) / sqrt(sum(w * (x - weighted.mean(x, w))^2) / sum(w))
bases <- lapply(bases, function(d) {
  d$zona3 <- agrupar_zona(d$zona)
  d$pertenencia_z <- z_pond(d$pertenencia, d$W_FSTUWT)
  d$disciplina_z  <- z_pond(d$disciplina, d$W_FSTUWT)
  d
})

predictores <- c("escs_z", "sexo", "repitio", "tipo_colegio", "zona3",
                 "perseverancia_z", "curiosidad_z", "metas_z",
                 "acoso_z", "pertenencia_z", "disciplina_z", "apoyo_docente_z")
f_log <- reformulate(predictores, response = "sobre_promedio")

cat("===== PASO 1: VARIABLE RESPUESTA (SUPERA EL PROMEDIO) =====\n")
cat("Bases:", length(bases), "| estudiantes por base:", nrow(bases[[1]]),
    "| pesos de réplica:", length(pesos_rep), "\n")
na_mod <- sapply(bases, function(d) sum(is.na(d[, c("sobre_promedio", predictores, "W_FSTUWT")])))
cat("Faltantes en las variables del modelo, por base:", paste(na_mod, collapse = " "), "\n")

# 1.2 Umbral y porcentaje que supera el promedio en cada base
umbral <- sapply(bases, function(d) weighted.mean(d$ciencias, d$W_FSTUWT))
pct_sobre <- sapply(bases, function(d) 100 * weighted.mean(d$sobre_promedio, d$W_FSTUWT))
cat("\nUmbral (media de Colombia) y % ponderado que lo supera, por base:\n")
print(round(rbind(umbral = setNames(umbral, imp$pv), pct_supera = pct_sobre), 1))
cat(sprintf("Promedio: umbral %.1f puntos, %.1f %% de los estudiantes lo supera\n",
            mean(umbral), mean(pct_sobre)))
cat("(Es algo menos del 50 % porque la mediana de ciencias queda un poco por debajo de la media.)\n")

# 1.3 % que supera el promedio por grupo (base 1, ponderado)
d1 <- bases[[1]]
d1$cuartil_escs <- cut(d1$escs_z, quantile(d1$escs_z, 0:4 / 4), include.lowest = TRUE,
                       labels = c("Q1 (más bajo)", "Q2", "Q3", "Q4 (más alto)"))
pct_grupo <- function(v) {
  t <- sapply(split(d1, d1[[v]]), function(g) c(estudiantes = nrow(g),
                                                pct_supera = 100 * weighted.mean(g$sobre_promedio, g$W_FSTUWT)))
  round(t(t), 1)
}
cat("\n% que supera el promedio por grupo (base 1, ponderado):\n")
for (v in c("cuartil_escs", "tipo_colegio", "zona3", "sexo", "repitio")) {
  cat("\n--", v, "--\n"); print(pct_grupo(v))
}

cat("\nFin del paso 1. Revisa que: (a) no queden faltantes, (b) cerca de la mitad",
    "\nsupere el promedio en cada base y (c) los grupos muestren las brechas de las fases 1 y 2.\n")

# =============================================================================
# PASO 2. Regresión logística en una sola base (base 1), sin réplicas
#   Mismas variables que M3. Objetivo: ver que el modelo corre, que los
#   signos tienen sentido y qué tan bien distingue a quien supera el promedio.
#   Los intervalos de este paso son "ingenuos"; en el paso 3 se corrigen con
#   las réplicas BRR y se combinan las 10 bases con Rubin.
# =============================================================================
cat("\n===== PASO 2: REGRESIÓN LOGÍSTICA EN LA BASE 1 =====\n")
d1$w_norm <- d1$W_FSTUWT / mean(d1$W_FSTUWT)   # pesos normalizados (suman el n de la muestra)
log_b1 <- glm(f_log, data = d1, weights = w_norm, family = quasibinomial())

# 2.1 Odds ratios: exp(coeficiente). Mayor que 1 aumenta la chance, menor que 1 la reduce.
co <- summary(log_b1)$coefficients
or_b1 <- data.frame(odds_ratio = exp(co[, 1]),
                    ic95_inf   = exp(co[, 1] - 1.96 * co[, 2]),
                    ic95_sup   = exp(co[, 1] + 1.96 * co[, 2]))[-1, ]
or_b1$efecto <- ifelse(or_b1$ic95_inf > 1, "aumenta", ifelse(or_b1$ic95_sup < 1, "reduce", "no significativo"))
cat("\nOdds ratios (base 1, IC ingenuo):\n")
print(cbind(round(or_b1[, 1:3], 2), efecto = or_b1$efecto))

# 2.2 Brecha bruta vs. ajustada del colegio privado
p_pub <- with(subset(d1, tipo_colegio == levels(d1$tipo_colegio)[1]), weighted.mean(sobre_promedio, W_FSTUWT))
p_pri <- with(subset(d1, tipo_colegio == levels(d1$tipo_colegio)[2]), weighted.mean(sobre_promedio, W_FSTUWT))
or_bruto <- (p_pri / (1 - p_pri)) / (p_pub / (1 - p_pub))
cat(sprintf("\nColegio privado: OR bruto %.1f (sin controles) vs. OR ajustado %.1f (con todo lo demás igual)\n",
            or_bruto, or_b1["tipo_colegioPrivado", "odds_ratio"]))

# 2.3 Qué tan bien distingue: AUC ponderado y % de aciertos
auc_pond <- function(p, y, w) {
  o <- order(p); y <- y[o]; w <- w[o]
  neg_acum <- cumsum(w * (y == 0))                 # peso de los que NO superan con menor probabilidad
  sum(w[y == 1] * neg_acum[y == 1]) / (sum(w[y == 1]) * sum(w[y == 0]))
}
p_hat <- fitted(log_b1)
auc_b1 <- auc_pond(p_hat, d1$sobre_promedio, d1$W_FSTUWT)
aciertos <- weighted.mean((p_hat > 0.5) == (d1$sobre_promedio == 1), d1$W_FSTUWT)
cat(sprintf("\nAUC: %.3f  (0,5 = azar; 0,7-0,8 aceptable; 0,8-0,9 bueno)\n", auc_b1))
cat(sprintf("Aciertos clasificando con probabilidad > 0,5: %.1f %%\n", 100 * aciertos))

cat("\nCómo leerlo:",
    "\n- Índices (_z): el OR es por cada desviación estándar más del índice.",
    "\n- sexoHombre, repitioSí, tipo_colegioPrivado, zona3: chance frente a la categoría de referencia.",
    "\n- Signos esperados (como en la fase 3): ESCS, curiosidad, perseverancia, privado y ciudad > 1; repitió < 1.",
    "\n- Un OR de 2 NO es el doble de probabilidad: es el doble de chance (odds).\n")

# =============================================================================
# PASO 3. Logística en las 10 bases con réplicas BRR y reglas de Rubin
#   Igual que en el script 03, pero en la escala logit: se combinan los
#   coeficientes (log-odds) y al final se pasan a odds ratios con exp().
#   Son 10 bases x 81 pesos = 810 regresiones logísticas (unos segundos).
# =============================================================================
cat("\n===== PASO 3: LOGÍSTICA EN LAS 10 BASES (BRR + RUBIN) =====\n")

# 3.1 Logística con BRR en una base (glm.fit es la versión rápida de glm)
logit_brr <- function(d) {
  X <- model.matrix(f_log, data = d)
  y <- d$sobre_promedio
  ajusta <- function(w, inicio = NULL) {
    suppressWarnings(glm.fit(X, y, weights = w / mean(w), start = inicio,
                             family = quasibinomial())$coefficients)
  }
  b <- ajusta(d$W_FSTUWT)
  b_rep <- sapply(pesos_rep, function(r) ajusta(d[[r]], inicio = b))
  p <- plogis(X %*% b)
  list(coef = b, var = rowSums((b_rep - b)^2) / 20,
       auc = auc_pond(p, y, d$W_FSTUWT))
}

# 3.2 Reglas de Rubin (mismas del script 03)
combinar_rubin <- function(ajustes) {
  M <- length(ajustes)
  Q <- sapply(ajustes, `[[`, "coef"); U <- sapply(ajustes, `[[`, "var")
  q <- rowMeans(Q); total <- rowMeans(U) + (1 + 1 / M) * apply(Q, 1, var)
  data.frame(log_odds = q, ee = sqrt(total),
             odds_ratio = exp(q),
             ic95_inf = exp(q - 1.96 * sqrt(total)),
             ic95_sup = exp(q + 1.96 * sqrt(total)),
             significativo = ifelse(abs(q) > 1.96 * sqrt(total), "sí", "no"))
}

t0 <- Sys.time()
aj_log <- lapply(seq_along(bases), function(i) { cat("  base", i, "de 10\n"); logit_brr(bases[[i]]) })
res_log <- combinar_rubin(aj_log)[-1, ]            # sin el intercepto
auc_log <- sapply(aj_log, `[[`, "auc")
cat(sprintf("Listo en %.0f segundos.\n", as.numeric(difftime(Sys.time(), t0, units = "secs"))))

cat("\nOdds ratios finales (10 valores plausibles + 80 réplicas BRR + Rubin):\n")
print(cbind(round(res_log[, c("odds_ratio", "ic95_inf", "ic95_sup")], 2),
            significativo = res_log$significativo))
cat(sprintf("\nAUC promedio de las 10 bases: %.3f (entre %.3f y %.3f)\n", mean(auc_log), min(auc_log), max(auc_log)))
write.csv(res_log, file.path(dir_salida, "logistica_odds_ratios.csv"))

# 3.3 Gráfico de odds ratios (escala logarítmica: 2 y 0,5 quedan a la misma distancia de 1)
etiquetas_log <- c(escs_z = "ESCS (1 DE)", sexoHombre = "Hombre", "repitioSí" = "Repitió",
                   tipo_colegioPrivado = "Colegio privado", zona3Ciudad = "Ciudad",
                   "zona3Ciudad grande" = "Ciudad grande", perseverancia_z = "Perseverancia",
                   curiosidad_z = "Curiosidad", metas_z = "Metas", acoso_z = "Acoso",
                   pertenencia_z = "Pertenencia", disciplina_z = "Disciplina en clase",
                   apoyo_docente_z = "Apoyo docente")
bloque_log <- c(escs_z = "Origen y controles", sexoHombre = "Origen y controles", "repitioSí" = "Origen y controles",
                tipo_colegioPrivado = "Origen y controles", zona3Ciudad = "Origen y controles",
                "zona3Ciudad grande" = "Origen y controles", perseverancia_z = "Mente", curiosidad_z = "Mente",
                metas_z = "Mente", acoso_z = "Clima escolar", pertenencia_z = "Clima escolar",
                disciplina_z = "Clima escolar", apoyo_docente_z = "Docencia")
g_or <- res_log[names(etiquetas_log), ]
g_or$variable <- factor(etiquetas_log, levels = rev(etiquetas_log))
g_or$bloque <- factor(bloque_log[names(etiquetas_log)],
                      levels = c("Origen y controles", "Mente", "Clima escolar", "Docencia"))
g5 <- ggplot(g_or, aes(odds_ratio, variable, colour = bloque)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_errorbarh(aes(xmin = ic95_inf, xmax = ic95_sup), height = 0.25, linewidth = 0.8) +
  geom_point(size = 3) +
  scale_x_log10(breaks = c(0.25, 0.5, 1, 2, 4)) +
  scale_colour_manual(values = c("Origen y controles" = "#7f8c8d", "Mente" = "#2a6f97",
                                 "Clima escolar" = "#e69f00", "Docencia" = "#c0392b"), name = NULL) +
  labs(title = "¿Qué cambia la chance de superar el promedio en ciencias?",
       subtitle = "Odds ratios con IC 95 % (BRR + 10 valores plausibles).\nMayor que 1 aumenta la chance; menor que 1 la reduce. Índices: por cada DE más.\nPISA 2025, Colombia",
       x = "Odds ratio (escala logarítmica)", y = NULL) +
  theme_minimal(base_size = 12) + theme(legend.position = "top", plot.title.position = "plot")
ggsave(file.path(dir_salida, "logistica_odds_ratios.png"), g5, width = 8.5, height = 6, dpi = 200, bg = "white")

cat("\nGuardado en salidas_logistica_rf: logistica_odds_ratios.csv y logistica_odds_ratios.png\n")
cat("Compara con el paso 2: los odds ratios casi no cambian, pero los intervalos se ensanchan",
    "\nporque ahora consideran el muestreo por colegios y la incertidumbre del puntaje.\n")

# =============================================================================
# PASO 4. Random forest en las 10 bases
#   500 árboles por base; cada árbol usa una muestra al azar de estudiantes
#   (con probabilidad proporcional al peso de PISA) y en cada división elige
#   entre unas pocas variables al azar. Se reportan:
#   - Importancia por permutación: cuánto empeora la predicción si se
#     desordena una variable (promedio de las 10 bases).
#   - AUC fuera de la bolsa (OOB): evaluado con los estudiantes que cada árbol no vio.
#   El random forest no da errores estándar ni signos: es un contraste, no inferencia.
# =============================================================================
cat("\n===== PASO 4: RANDOM FOREST (10 BASES) =====\n")
t0 <- Sys.time()
rf_base <- function(i) {
  d <- bases[[i]]
  d$supera <- factor(d$sobre_promedio, levels = c(0, 1), labels = c("no", "si"))
  rf <- ranger(reformulate(predictores, response = "supera"), data = d,
               num.trees = 500, probability = TRUE, importance = "permutation",
               case.weights = d$W_FSTUWT, seed = 2025 + i)
  list(importancia = rf$variable.importance,
       auc_oob = auc_pond(rf$predictions[, "si"], d$sobre_promedio, d$W_FSTUWT))
}
aj_rf <- lapply(seq_along(bases), function(i) { cat("  base", i, "de 10\n"); rf_base(i) })
cat(sprintf("Listo en %.0f segundos.\n", as.numeric(difftime(Sys.time(), t0, units = "secs"))))

# 4.1 Importancia promedio, en escala relativa (la más importante = 100)
imp_mat <- sapply(aj_rf, `[[`, "importancia")
imp_rf <- data.frame(variable = rownames(imp_mat), importancia = rowMeans(imp_mat))
imp_rf$relativa <- 100 * imp_rf$importancia / max(imp_rf$importancia)
imp_rf <- imp_rf[order(-imp_rf$relativa), ]
imp_rf$puesto <- seq_len(nrow(imp_rf))
cat("\nImportancia de variables (promedio de las 10 bases; la más importante = 100):\n")
print(data.frame(puesto = imp_rf$puesto, variable = imp_rf$variable,
                 relativa = round(imp_rf$relativa, 1)), row.names = FALSE)
auc_rf <- sapply(aj_rf, `[[`, "auc_oob")
cat(sprintf("\nAUC fuera de la bolsa (OOB): %.3f (entre %.3f y %.3f)\n", mean(auc_rf), min(auc_rf), max(auc_rf)))
write.csv(imp_rf, file.path(dir_salida, "rf_importancia.csv"), row.names = FALSE)

# 4.2 Gráfico de importancia
etiquetas_rf <- c(escs_z = "ESCS", sexo = "Sexo", repitio = "Repitió", tipo_colegio = "Tipo de colegio",
                  zona3 = "Zona", perseverancia_z = "Perseverancia", curiosidad_z = "Curiosidad",
                  metas_z = "Metas", acoso_z = "Acoso", pertenencia_z = "Pertenencia",
                  disciplina_z = "Disciplina en clase", apoyo_docente_z = "Apoyo docente")
bloque_rf <- c(escs_z = "Origen y controles", sexo = "Origen y controles", repitio = "Origen y controles",
               tipo_colegio = "Origen y controles", zona3 = "Origen y controles",
               perseverancia_z = "Mente", curiosidad_z = "Mente", metas_z = "Mente",
               acoso_z = "Clima escolar", pertenencia_z = "Clima escolar", disciplina_z = "Clima escolar",
               apoyo_docente_z = "Docencia")
imp_rf$etiqueta <- factor(etiquetas_rf[imp_rf$variable], levels = rev(etiquetas_rf[imp_rf$variable]))
imp_rf$bloque <- factor(bloque_rf[imp_rf$variable],
                        levels = c("Origen y controles", "Mente", "Clima escolar", "Docencia"))
g6 <- ggplot(imp_rf, aes(relativa, etiqueta, fill = bloque)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = round(relativa)), hjust = -0.25, size = 3.6, colour = "grey25") +
  scale_x_continuous(limits = c(0, 110), expand = c(0, 0)) +
  scale_fill_manual(values = c("Origen y controles" = "#7f8c8d", "Mente" = "#2a6f97",
                               "Clima escolar" = "#e69f00", "Docencia" = "#c0392b"), name = NULL) +
  labs(title = "¿Qué variables ayudan más a predecir quién supera el promedio?",
       subtitle = sprintf("Random forest (500 árboles x 10 bases). Importancia por permutación, la mayor = 100.\nAUC fuera de la bolsa: %.2f. PISA 2025, Colombia", mean(auc_rf)),
       x = "Importancia relativa", y = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", plot.title.position = "plot", panel.grid.major.y = element_blank())
ggsave(file.path(dir_salida, "rf_importancia.png"), g6, width = 8.5, height = 6, dpi = 200, bg = "white")

cat("\nGuardado en salidas_logistica_rf: rf_importancia.csv y rf_importancia.png\n")
cat("\nCómo leerlo:",
    "\n- La importancia dice cuánto ayuda cada variable a PREDECIR, no si sube o baja la chance",
    "\n  (eso lo dice la logística) ni si es causa.",
    "\n- Las variables categóricas (sexo, repitió, colegio, zona) y los índices se comparan en la misma escala.",
    "\n- AUC OOB: qué tan bien distingue con estudiantes que cada árbol no vio; compáralo con el 0,80 de la logística.\n")

# =============================================================================
# PASO 5. Comparación: ¿los dos métodos señalan los mismos factores?
#   Para ordenar las variables en la logística se usa la fuerza de la
#   evidencia, |z| = |log-odds| / EE. En las variables con varias categorías
#   (zona) se toma la categoría con mayor |z|. En el random forest, la importancia.
# =============================================================================
cat("\n===== PASO 5: LOGÍSTICA VS. RANDOM FOREST =====\n")
term_a_var <- c(escs_z = "escs_z", sexoHombre = "sexo", "repitioSí" = "repitio",
                tipo_colegioPrivado = "tipo_colegio", zona3Ciudad = "zona3", "zona3Ciudad grande" = "zona3",
                perseverancia_z = "perseverancia_z", curiosidad_z = "curiosidad_z", metas_z = "metas_z",
                acoso_z = "acoso_z", pertenencia_z = "pertenencia_z", disciplina_z = "disciplina_z",
                apoyo_docente_z = "apoyo_docente_z")
z_log <- abs(res_log$log_odds / res_log$ee)
z_var <- tapply(z_log, term_a_var[rownames(res_log)], max)
or_var <- sapply(names(z_var), function(v) {
  t <- names(term_a_var)[term_a_var == v]
  t <- t[which.max(abs(res_log[t, "log_odds"] / res_log[t, "ee"]))]
  sprintf("%.2f%s", res_log[t, "odds_ratio"], ifelse(res_log[t, "significativo"] == "sí", "*", ""))
})
comp <- data.frame(variable = etiquetas_rf[names(z_var)], OR = or_var, z = round(z_var, 1),
                   puesto_log = rank(-z_var),
                   imp_rf = round(imp_rf$relativa[match(names(z_var), imp_rf$variable)], 1),
                   puesto_rf = imp_rf$puesto[match(names(z_var), imp_rf$variable)], row.names = NULL)
comp <- comp[order(comp$puesto_rf), ]
cat("\nVariables ordenadas por el random forest (* = OR significativo; en zona, la categoría con mayor z):\n")
print(comp, row.names = FALSE)
rho <- cor(comp$puesto_log, comp$puesto_rf, method = "spearman")
cat(sprintf("\nCorrelación de Spearman entre los dos rankings: %.2f (1 = mismo orden)\n", rho))
cat(sprintf("Top 5 en común: %d de 5\n", sum(comp$puesto_rf <= 5 & comp$puesto_log <= 5)))
cat(sprintf("AUC: logística %.3f | random forest (OOB) %.3f\n", mean(auc_log), mean(auc_rf)))
write.csv(comp, file.path(dir_salida, "comparacion_logistica_rf.csv"), row.names = FALSE)

# 5.1 Gráfico de pendientes: puesto en cada método
comp$bloque <- factor(bloque_rf[match(comp$variable, etiquetas_rf)],
                      levels = c("Origen y controles", "Mente", "Clima escolar", "Docencia"))
largo <- rbind(data.frame(metodo = "Regresión logística", puesto = comp$puesto_log, variable = comp$variable, bloque = comp$bloque),
               data.frame(metodo = "Random forest", puesto = comp$puesto_rf, variable = comp$variable, bloque = comp$bloque))
largo$metodo <- factor(largo$metodo, levels = c("Regresión logística", "Random forest"))
g7 <- ggplot(largo, aes(metodo, puesto, group = variable, colour = bloque)) +
  geom_line(linewidth = 1) + geom_point(size = 3) +
  geom_text(data = subset(largo, metodo == "Regresión logística"), aes(label = variable), hjust = 1, nudge_x = -0.06, size = 3.6) +
  geom_text(data = subset(largo, metodo == "Random forest"), aes(label = variable), hjust = 0, nudge_x = 0.06, size = 3.6) +
  scale_y_reverse(breaks = 1:12) +
  scale_x_discrete(expand = expansion(add = 1.1)) +
  scale_colour_manual(values = c("Origen y controles" = "#7f8c8d", "Mente" = "#2a6f97",
                                 "Clima escolar" = "#e69f00", "Docencia" = "#c0392b"), name = NULL) +
  labs(title = "¿Coinciden la regresión logística y el random forest?",
       subtitle = sprintf("Puesto de cada variable (1 = la más importante). Spearman = %.2f.\nAUC: logística %.2f, random forest %.2f. PISA 2025, Colombia", rho, mean(auc_log), mean(auc_rf)),
       x = NULL, y = "Puesto") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", plot.title.position = "plot", panel.grid.minor = element_blank())
ggsave(file.path(dir_salida, "comparacion_logistica_rf.png"), g7, width = 8, height = 6.5, dpi = 200, bg = "white")

cat("\nGuardado en salidas_logistica_rf: comparacion_logistica_rf.csv y comparacion_logistica_rf.png\n")
cat("\nCómo leerlo:",
    "\n- Si las líneas son casi horizontales, los dos métodos coinciden en qué pesa más.",
    "\n- Una variable que sube mucho en el random forest puede tener una relación no lineal o",
    "\n  interacciones que la logística no captura; una que baja aporta poco a la predicción aunque sea significativa.",
    "\n- AUC parecidos: el modelo lineal no se está perdiendo relaciones importantes.\n")
