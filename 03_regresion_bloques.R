# =============================================================================
# Proyecto PISA Colombia - Script 03: Regresión por bloques (M0 a M3)
#
# Se construye paso a paso. Corre cada paso y revisa su salida antes de seguir.
#   PASO 1. Cargar la base imputada y revisar que esté completa y coherente.
#   (Los pasos 2 a 6 se agregan después.)
# =============================================================================

library(survey)

ruta_rds <- "./CY09_MS_STU_PUF/colombia_imputada.rds"
if (!file.exists(ruta_rds)) ruta_rds <- file.choose()
dir_salida <- file.path(dirname(ruta_rds), "salidas_regresion")
dir.create(dir_salida, showWarnings = FALSE)

# =============================================================================
# PASO 1. Cargar y revisar la base imputada
# =============================================================================
imp   <- readRDS(ruta_rds)
bases <- imp$bases
pesos_rep <- imp$pesos_rep

cat("===== PASO 1: REVISIÓN DE LA BASE IMPUTADA =====\n")
cat("Bases imputadas:", length(bases), "\n")
cat("Estudiantes por base:", paste(unique(sapply(bases, nrow)), collapse = ", "), "\n")
cat("Pesos de réplica:", length(pesos_rep), "\n")
cat("Base creada el:", format(imp$fecha), "\n")

# 1.1 Faltantes que quedan en las variables que usarán los modelos
vars_numericas <- c("escs", "perseverancia", "curiosidad", "metas", "acoso",
                    "apoyo_docente", "pertenencia", "disciplina")
vars_categoricas <- c("sexo", "repitio", "tipo_colegio", "zona")
vars_todas <- c("ciencias", vars_numericas, vars_categoricas, "W_FSTUWT", pesos_rep)
faltan <- intersect(vars_todas, names(bases[[1]]))
no_estan <- setdiff(vars_todas, names(bases[[1]]))
if (length(no_estan) > 0) cat("\nOJO, variables que no están en la base:", paste(no_estan, collapse = ", "), "\n")
na_por_base <- sapply(bases, function(d) sum(is.na(d[, faltan])))
cat("\nFaltantes que quedan en las variables del modelo, por base:\n")
print(setNames(na_por_base, paste0("base", seq_along(bases))))
if (any(na_por_base > 0)) {
  cat("\nVariables con faltantes en la base 1:\n")
  na1 <- colSums(is.na(bases[[1]][, faltan]))
  print(na1[na1 > 0])
}

# 1.2 El puntaje en ciencias: cada base debe traer un valor plausible distinto
w <- bases[[1]]$W_FSTUWT
media_pv <- sapply(bases, function(d) weighted.mean(d$ciencias, d$W_FSTUWT))
cat("\nMedia ponderada de ciencias en cada base (una por valor plausible):\n")
print(round(setNames(media_pv, imp$pv), 1))
cat(sprintf("Promedio de las 10: %.1f  (en la fase 1 fue 413,7)\n", mean(media_pv)))

# 1.3 Pesos: que el peso final y las réplicas estén completos y sumen parecido
suma_rep <- colSums(bases[[1]][, pesos_rep])
cat(sprintf("\nSuma del peso final: %.0f estudiantes representados\n", sum(w)))
cat(sprintf("Suma de los pesos de réplica: entre %.0f y %.0f\n", min(suma_rep), max(suma_rep)))

# 1.4 Categóricas: niveles y conteos (base 1)
cat("\nVariables categóricas (base 1):\n")
for (v in vars_categoricas) {
  cat("\n--", v, "--\n")
  print(table(bases[[1]][[v]], useNA = "ifany"))
}

# 1.5 Índices numéricos: media y DE ponderadas (base 1)
cat("\nÍndices numéricos (base 1, ponderados):\n")
resumen <- t(sapply(vars_numericas, function(v) {
  x <- bases[[1]][[v]]
  m <- weighted.mean(x, w)
  c(media = m, de = sqrt(sum(w * (x - m)^2) / sum(w)), min = min(x), max = max(x))
}))
print(round(resumen, 2))

cat("\nFin del paso 1. Revisa que: (a) no queden faltantes, (b) las 10 medias",
    "\nde ciencias estén cerca de 413,7 y (c) cada categoría tenga suficientes estudiantes.\n")

# =============================================================================
# PASO 2. Modelo M0 en una sola base (base 1), sin réplicas
#   M0 = ESCS + controles (sexo, repitencia, tipo de colegio, zona).
#   Objetivo: ver que el modelo corre y que los signos tienen sentido.
#   Los errores estándar de este paso son "ingenuos" (no consideran que los
#   estudiantes están agrupados en colegios); se corrigen en el paso 3.
# =============================================================================

# 2.1 Zona agrupada en tres categorías (la megaciudad tiene muy pocos estudiantes)
agrupar_zona <- function(z) {
  k <- as.integer(z)   # 1 rural, 2 pueblo pequeño, 3 pueblo, 4 ciudad, 5 ciudad grande, 6 megaciudad
  factor(ifelse(k <= 3, "Rural y pueblos", ifelse(k == 4, "Ciudad", "Ciudad grande")),
         levels = c("Rural y pueblos", "Ciudad", "Ciudad grande"))
}
bases <- lapply(bases, function(d) { d$zona3 <- agrupar_zona(d$zona); d })
cat("\n===== PASO 2: MODELO M0 EN LA BASE 1 =====\n")
cat("Zona agrupada (base 1):\n"); print(table(bases[[1]]$zona3))

# 2.2 Fórmula de M0. Categorías de referencia: mujer/otro, no repitió,
#     colegio público y zona rural y pueblos.
f_m0 <- ciencias ~ escs_z + sexo + repitio + tipo_colegio + zona3

d1 <- bases[[1]]
m0_b1 <- lm(f_m0, data = d1, weights = W_FSTUWT)
coef_m0 <- summary(m0_b1)$coefficients[, 1:2]
colnames(coef_m0) <- c("coeficiente", "ee_ingenuo")
cat("\nCoeficientes de M0 (base 1, puntos en ciencias):\n")
print(round(coef_m0, 1))
cat(sprintf("\nR² de M0: %.3f  (proporción de la variación en ciencias que explica el modelo)\n",
            summary(m0_b1)$r.squared))

cat("\nCómo leerlo:",
    "\n- escs_z: puntos más por cada desviación estándar (de Colombia) más de ESCS.",
    "\n- sexoHombre, repitioSí, tipo_colegioPrivado: diferencia frente a la categoría de referencia,",
    "\n  manteniendo constantes las demás variables.",
    "\n- zona3: diferencia frente a rural y pueblos.",
    "\nSignos esperados: ESCS (+), repitió (-), privado (+), ciudad (+).\n")

# =============================================================================
# PASO 3. Errores estándar con las 80 réplicas BRR (todavía solo la base 1)
#   Se estima el mismo modelo 81 veces: una con el peso final y 80 con los
#   pesos de réplica. EE = raíz( suma (réplica - estimación)^2 / 20 ).
#   El 20 sale de 80 réplicas x (1 - 0,5)^2 (método de Fay con factor 0,5).
# =============================================================================

# 3.1 Función que estima un modelo con BRR en una base
#     (lm.wfit es la versión rápida de lm: mismos coeficientes)
ajustar_brr <- function(formula, d) {
  X <- model.matrix(formula, data = d)
  y <- d[[all.vars(formula)[1]]]
  b <- lm.wfit(X, y, d$W_FSTUWT)$coefficients
  b_rep <- sapply(pesos_rep, function(r) lm.wfit(X, y, d[[r]])$coefficients)
  var_brr <- rowSums((b_rep - b)^2) / 20
  # R² ponderado
  ajuste <- X %*% b
  wy <- d$W_FSTUWT
  r2 <- 1 - sum(wy * (y - ajuste)^2) / sum(wy * (y - weighted.mean(y, wy))^2)
  list(coef = b, var = var_brr, r2 = r2)
}

cat("\n===== PASO 3: M0 CON ERRORES BRR (BASE 1) =====\n")
m0_brr <- ajustar_brr(f_m0, bases[[1]])
comp <- data.frame(coeficiente = m0_brr$coef,
                   ee_ingenuo  = coef_m0[, "ee_ingenuo"],
                   ee_brr      = sqrt(m0_brr$var))
comp$veces_mayor <- comp$ee_brr / comp$ee_ingenuo
comp$significativo <- ifelse(abs(comp$coeficiente) > 1.96 * comp$ee_brr, "sí", "no")
print(cbind(round(comp[, 1:4], 1), significativo = comp$significativo))
cat(sprintf("\nR² ponderado de M0: %.3f (igual al del paso 2)\n", m0_brr$r2))

cat("\nCómo leerlo:",
    "\n- ee_brr es el error correcto: considera que los estudiantes están agrupados en colegios.",
    "\n- veces_mayor: cuántas veces más grande es el error BRR que el ingenuo.",
    "\n- significativo = sí: el coeficiente es más de 1,96 veces su error BRR (p < 0,05).",
    "\nLos coeficientes no cambian; solo cambia qué tan seguros estamos de ellos.\n")

# =============================================================================
# PASO 4. M0 en las 10 bases y combinación con las reglas de Rubin
#   Cada base trae un valor plausible distinto (y su propia imputación).
#   1) Estimación final = promedio de las 10 estimaciones.
#   2) Varianza total = promedio de las varianzas BRR (muestreo)
#                     + (1 + 1/10) x varianza entre las 10 estimaciones
#                       (incertidumbre del puntaje y de la imputación).
# =============================================================================

combinar_rubin <- function(ajustes) {
  M <- length(ajustes)
  Q <- sapply(ajustes, `[[`, "coef")          # coeficientes: filas = variables, columnas = bases
  U <- sapply(ajustes, `[[`, "var")           # varianzas BRR
  q <- rowMeans(Q)
  u <- rowMeans(U)                            # varianza de muestreo promedio
  b <- apply(Q, 1, var)                       # varianza entre bases
  total <- u + (1 + 1 / M) * b
  data.frame(coeficiente = q,
             ee = sqrt(total),
             ic95_inf = q - 1.96 * sqrt(total),
             ic95_sup = q + 1.96 * sqrt(total),
             pct_por_pv_imputacion = 100 * (1 + 1 / M) * b / total,
             significativo = ifelse(abs(q) > 1.96 * sqrt(total), "sí", "no"))
}

ajustar_en_todas <- function(formula) lapply(bases, function(d) ajustar_brr(formula, d))

cat("\n===== PASO 4: M0 EN LAS 10 BASES, COMBINADO CON RUBIN =====\n")
cat("Estimando M0 en 10 bases x 81 pesos (unos segundos)...\n")
aj_m0 <- ajustar_en_todas(f_m0)
res_m0 <- combinar_rubin(aj_m0)
r2_m0 <- mean(sapply(aj_m0, `[[`, "r2"))

cat("\nCoeficiente de ESCS en cada base (deben variar poco):\n")
print(round(sapply(aj_m0, function(a) a$coef["escs_z"]), 1))

cat("\nM0 final (10 valores plausibles + 80 réplicas BRR + Rubin):\n")
print(cbind(round(res_m0[, 1:5], 1), significativo = res_m0$significativo))
cat(sprintf("\nR² de M0 (promedio de las 10 bases): %.3f\n", r2_m0))
write.csv(res_m0, file.path(dir_salida, "m0_resultados.csv"))

cat("\nCómo leerlo:",
    "\n- coeficiente y ee: resultado final de M0, el que se reporta.",
    "\n- ic95: intervalo de confianza del 95 %.",
    "\n- pct_por_pv_imputacion: qué parte del error viene de no conocer el puntaje exacto",
    "\n  y los datos faltantes (el resto viene del muestreo de colegios).",
    "\nGuardado en salidas_regresion/m0_resultados.csv\n")

# =============================================================================
# PASO 5. Modelos por bloques M1, M2 y M3
#   M1 = M0 + mente     (perseverancia, curiosidad, metas)
#   M2 = M1 + clima     (acoso, pertenencia, disciplina en clase de ciencias)
#   M3 = M2 + docencia  (apoyo del profesor de ciencias)
#   Todos los índices en DE de Colombia (sufijo _z): el coeficiente son los
#   puntos en ciencias por cada desviación estándar más del índice.
# =============================================================================
library(ggplot2)

# 5.1 Estandarizar pertenencia y disciplina (los demás ya vienen en _z)
z_pond <- function(x, w) (x - weighted.mean(x, w)) / sqrt(sum(w * (x - weighted.mean(x, w))^2) / sum(w))
bases <- lapply(bases, function(d) {
  d$pertenencia_z <- z_pond(d$pertenencia, d$W_FSTUWT)
  d$disciplina_z  <- z_pond(d$disciplina, d$W_FSTUWT)
  d
})

# 5.2 Fórmulas
mente    <- c("perseverancia_z", "curiosidad_z", "metas_z")
clima    <- c("acoso_z", "pertenencia_z", "disciplina_z")
docencia <- c("apoyo_docente_z")
f_m1 <- update(f_m0, paste(". ~ . +", paste(mente, collapse = " + ")))
f_m2 <- update(f_m1, paste(". ~ . +", paste(clima, collapse = " + ")))
f_m3 <- update(f_m2, paste(". ~ . +", paste(docencia, collapse = " + ")))

# 5.3 Colinealidad: factor de inflación de la varianza (VIF) de M3 en la base 1
#     Regla práctica: VIF menor a 5 está bien.
X3 <- model.matrix(f_m3, data = bases[[1]])[, -1]
vif <- diag(solve(cor(X3)))
cat("\n===== PASO 5: MODELOS POR BLOQUES =====\n")
cat("\nColinealidad (VIF de M3, base 1; menor a 5 está bien):\n")
print(round(vif, 2))

# 5.4 Estimar M1, M2, M3 en las 10 bases con BRR y combinar con Rubin
cat("\nEstimando M1, M2 y M3 (10 bases x 81 pesos cada uno, unos segundos)...\n")
aj  <- list(M0 = aj_m0, M1 = ajustar_en_todas(f_m1),
            M2 = ajustar_en_todas(f_m2), M3 = ajustar_en_todas(f_m3))
res <- lapply(aj, combinar_rubin)
r2  <- sapply(aj, function(a) mean(sapply(a, `[[`, "r2")))

# 5.5 Tabla comparativa: coeficiente (EE) y asterisco si es significativo
celda <- function(r, v) {
  if (!v %in% rownames(r)) return("")
  sprintf("%.1f (%.1f)%s", r[v, "coeficiente"], r[v, "ee"],
          ifelse(r[v, "significativo"] == "sí", "*", ""))
}
vars_tabla <- rownames(res$M3)
tabla <- data.frame(variable = vars_tabla,
                    sapply(res, function(r) sapply(vars_tabla, function(v) celda(r, v))),
                    row.names = NULL)
tabla <- rbind(tabla,
               c("R²", sprintf("%.3f", r2)),
               c("R² ganado", "", sprintf("+%.3f", diff(r2))))
cat("\nCoeficientes en puntos de ciencias, EE entre paréntesis, * = significativo (p < 0,05):\n")
print(tabla, row.names = FALSE, right = FALSE)
write.csv(tabla, file.path(dir_salida, "modelos_m0_m3.csv"), row.names = FALSE)
write.csv(do.call(rbind, lapply(names(res), function(m) cbind(modelo = m, variable = rownames(res[[m]]), res[[m]]))),
          file.path(dir_salida, "modelos_m0_m3_detalle.csv"), row.names = FALSE)

cat(sprintf("\nESCS a lo largo de los modelos: M0 %.1f | M1 %.1f | M2 %.1f | M3 %.1f\n",
            res$M0["escs_z", 1], res$M1["escs_z", 1], res$M2["escs_z", 1], res$M3["escs_z", 1]))
cat("(Si baja al agregar bloques, parte de su relación con ciencias pasa por esas variables.)\n")

# 5.6 Gráfico 1: coeficientes de los índices en M3 con IC 95 %
bloque_de <- function(v) ifelse(v %in% mente, "Mente", ifelse(v %in% clima, "Clima escolar",
                         ifelse(v %in% docencia, "Docencia", "Nivel socioeconómico")))
etiquetas <- c(escs_z = "ESCS", perseverancia_z = "Perseverancia", curiosidad_z = "Curiosidad",
               metas_z = "Metas", acoso_z = "Acoso", pertenencia_z = "Pertenencia",
               disciplina_z = "Disciplina en clase", apoyo_docente_z = "Apoyo docente")
g_coef <- res$M3[names(etiquetas), ]
g_coef$indice <- factor(etiquetas, levels = rev(etiquetas))
g_coef$bloque <- factor(bloque_de(names(etiquetas)),
                        levels = c("Nivel socioeconómico", "Mente", "Clima escolar", "Docencia"))
colores_bloque <- c("Nivel socioeconómico" = "#7f8c8d", "Mente" = "#2a6f97",
                    "Clima escolar" = "#e69f00", "Docencia" = "#c0392b")
g1 <- ggplot(g_coef, aes(coeficiente, indice, colour = bloque)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  geom_errorbarh(aes(xmin = ic95_inf, xmax = ic95_sup), height = 0.25, linewidth = 0.8) +
  geom_point(size = 3) +
  scale_colour_manual(values = colores_bloque, name = NULL) +
  labs(title = "¿Qué se asocia con el puntaje en ciencias?",
       subtitle = "Modelo M3: puntos por cada desviación estándar más del índice, con IC 95 %.\nControlando sexo, repitencia, tipo de colegio y zona. PISA 2025, Colombia",
       x = "Puntos en ciencias", y = NULL) +
  theme_minimal(base_size = 12) + theme(legend.position = "top")
ggsave(file.path(dir_salida, "coeficientes_m3.png"), g1, width = 8.5, height = 5.5, dpi = 200)

# 5.7 Gráfico 2: R² por modelo (cuánto suma cada bloque)
niveles_mod <- c("M0\nOrigen y\ncontroles", "M1\n+ Mente", "M2\n+ Clima\nescolar", "M3\n+ Docencia")
g_r2 <- data.frame(modelo = factor(niveles_mod, levels = niveles_mod), r2 = 100 * r2)
g2 <- ggplot(g_r2, aes(modelo, r2)) +
  geom_col(fill = c("#7f8c8d", "#2a6f97", "#e69f00", "#c0392b"), width = 0.6) +
  geom_text(aes(label = sprintf("%.1f %%", r2)), vjust = -0.4, size = 4) +
  scale_y_continuous(limits = c(0, max(g_r2$r2) * 1.15)) +
  labs(title = "Variación del puntaje en ciencias explicada por cada modelo",
       subtitle = "R² (promedio de las 10 bases). PISA 2025, Colombia", x = NULL, y = "R² (%)") +
  theme_minimal(base_size = 12)
ggsave(file.path(dir_salida, "r2_por_modelo.png"), g2, width = 7, height = 5, dpi = 200)

cat("\nGuardado en salidas_regresion: modelos_m0_m3.csv, modelos_m0_m3_detalle.csv,",
    "\ncoeficientes_m3.png y r2_por_modelo.png\n")

# =============================================================================
# PASO 5b. Diagnóstico de supuestos de M3 (base 1)
#   - Heterocedasticidad: prueba de Breusch-Pagan (versión de Koenker, robusta
#     a no normalidad) y gráfico de residuos vs. valores ajustados.
#   - Normalidad de los residuos: gráfico Q-Q.
#   Nota: los errores BRR NO suponen varianza constante, así que aunque haya
#   heterocedasticidad los errores estándar del paso 5 siguen siendo válidos.
# =============================================================================
cat("\n===== PASO 5b: DIAGNÓSTICO DE SUPUESTOS (M3, BASE 1) =====\n")
d1 <- bases[[1]]
m3_b1 <- lm(f_m3, data = d1, weights = W_FSTUWT)
res_w <- residuals(m3_b1) * sqrt(d1$W_FSTUWT / mean(d1$W_FSTUWT))   # residuos ponderados
ajust <- fitted(m3_b1)

# Breusch-Pagan (Koenker): se regresa el residuo al cuadrado sobre las
# variables del modelo; estadístico = n x R² ~ chi-cuadrado con k gl.
X_bp <- model.matrix(f_m3, data = d1)[, -1]
aux <- lm(res_w^2 ~ X_bp)
bp <- nrow(d1) * summary(aux)$r.squared
gl <- ncol(X_bp)
p_bp <- pchisq(bp, gl, lower.tail = FALSE)
cat(sprintf("Breusch-Pagan: estadístico = %.1f, gl = %d, p = %.2g\n", bp, gl, p_bp))
cat(ifelse(p_bp < 0.05,
  "Hay heterocedasticidad (la varianza de los residuos no es constante).",
  "No hay evidencia de heterocedasticidad."), "\n")
cat("Qué variables se asocian con la varianza de los residuos (t de la regresión auxiliar):\n")
t_aux <- summary(aux)$coefficients[-1, 3]
names(t_aux) <- colnames(X_bp)
print(round(sort(abs(t_aux), decreasing = TRUE), 1))

# Gráficos de diagnóstico
diag_df <- data.frame(ajustado = ajust, residuo = res_w)
g3 <- ggplot(diag_df, aes(ajustado, residuo)) +
  geom_point(alpha = 0.15, size = 0.8, colour = "#2a6f97") +
  geom_hline(yintercept = 0, colour = "grey30") +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = "#c0392b") +
  labs(title = "Residuos vs. valores ajustados (M3, base 1)",
       subtitle = "Si la nube se abre o se cierra, hay heterocedasticidad",
       x = "Puntaje ajustado", y = "Residuo ponderado") +
  theme_minimal(base_size = 12)
ggsave(file.path(dir_salida, "diagnostico_residuos_ajustados.png"), g3, width = 7, height = 5, dpi = 200, bg = "white")

g4 <- ggplot(diag_df, aes(sample = residuo)) +
  stat_qq(alpha = 0.2, size = 0.8, colour = "#2a6f97") +
  stat_qq_line(colour = "#c0392b") +
  labs(title = "Q-Q de los residuos (M3, base 1)",
       subtitle = "Si los puntos siguen la recta, los residuos son aproximadamente normales",
       x = "Cuantiles teóricos (normal)", y = "Cuantiles de los residuos") +
  theme_minimal(base_size = 12)
ggsave(file.path(dir_salida, "diagnostico_qq_residuos.png"), g4, width = 7, height = 5, dpi = 200, bg = "white")

cat("\nGuardado en salidas_regresion: diagnostico_residuos_ajustados.png y diagnostico_qq_residuos.png\n")
cat("Recuerda: los errores BRR son válidos aunque haya heterocedasticidad, porque se calculan",
    "\nre-estimando el modelo con los 80 pesos de réplica y no suponen varianza constante.\n")
