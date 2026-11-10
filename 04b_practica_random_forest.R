# =============================================================================
# Proyecto PISA Colombia - Script 04b: práctica para entender el random forest
#   No cambia ningún resultado del script 04: son experimentos para aprender.
#   Usa solo la base 1 (primer valor plausible) para que corra rápido.
#
#   EJERCICIO 1. ¿Cuántos árboles hacen falta?
#   EJERCICIO 2. ¿Qué pasa si cambio mtry (variables sorteadas en cada pregunta)?
#   EJERCICIO 3. Los 500 árboles "votan" por un estudiante.
#   EJERCICIO 4. Dependencia parcial: la dirección y la forma del efecto.
#   EJERCICIO 5. Importancia por permutación hecha a mano.
# Corre un ejercicio a la vez y compara lo que ves con la guía.
# =============================================================================

library(ggplot2)
library(ranger)

ruta_rds <- "./CY09_MS_STU_PUF/colombia_imputada.rds"
if (!file.exists(ruta_rds)) ruta_rds <- file.choose()
dir_salida <- file.path(dirname(ruta_rds), "salidas_practica_rf")
dir.create(dir_salida, showWarnings = FALSE)

# Misma preparación que el paso 1 del script 04
imp <- readRDS(ruta_rds)
agrupar_zona <- function(z) {
  k <- as.integer(z)
  factor(ifelse(k <= 3, "Rural y pueblos", ifelse(k == 4, "Ciudad", "Ciudad grande")),
         levels = c("Rural y pueblos", "Ciudad", "Ciudad grande"))
}
z_pond <- function(x, w) (x - weighted.mean(x, w)) / sqrt(sum(w * (x - weighted.mean(x, w))^2) / sum(w))
auc_pond <- function(p, y, w) {
  o <- order(p); y <- y[o]; w <- w[o]
  neg_acum <- cumsum(w * (y == 0))
  sum(w[y == 1] * neg_acum[y == 1]) / (sum(w[y == 1]) * sum(w[y == 0]))
}
d <- imp$bases[[1]]
d$zona3 <- agrupar_zona(d$zona)
d$pertenencia_z <- z_pond(d$pertenencia, d$W_FSTUWT)
d$disciplina_z  <- z_pond(d$disciplina, d$W_FSTUWT)
d$supera <- factor(d$sobre_promedio, levels = c(0, 1), labels = c("no", "si"))
predictores <- c("escs_z", "sexo", "repitio", "tipo_colegio", "zona3",
                 "perseverancia_z", "curiosidad_z", "metas_z",
                 "acoso_z", "pertenencia_z", "disciplina_z", "apoyo_docente_z")
f_rf <- reformulate(predictores, response = "supera")

# Función de ayuda: entrena un bosque como el del script 04 y devuelve el AUC OOB
ajustar <- function(...) {
  rf <- ranger(f_rf, data = d, probability = TRUE, case.weights = d$W_FSTUWT, seed = 2026, ...)
  list(rf = rf, auc = auc_pond(rf$predictions[, "si"], d$sobre_promedio, d$W_FSTUWT))
}

# =============================================================================
# EJERCICIO 1. ¿Cuántos árboles hacen falta?
#   Se entrena el bosque con 1, 5, 10, ..., 1000 árboles y se mira el AUC OOB.
#   Con 1 árbol muchos estudiantes no tienen predicción OOB (salieron en su
#   muestra), por eso se empieza en 5.
# =============================================================================
cat("\n===== EJERCICIO 1: NÚMERO DE ÁRBOLES =====\n")
n_arboles <- c(5, 10, 25, 50, 100, 250, 500, 1000)
auc_n <- sapply(n_arboles, function(k) {
  a <- ajustar(num.trees = k)
  p <- a$rf$predictions[, "si"]; ok <- !is.na(p)
  auc_pond(p[ok], d$sobre_promedio[ok], d$W_FSTUWT[ok])
})
print(data.frame(arboles = n_arboles, auc_oob = round(auc_n, 3)), row.names = FALSE)
g1 <- ggplot(data.frame(n = n_arboles, auc = auc_n), aes(n, auc)) +
  geom_line(colour = "#2a6f97", linewidth = 1) + geom_point(colour = "#2a6f97", size = 3) +
  geom_vline(xintercept = 500, linetype = "dashed", colour = "#c0392b") +
  scale_x_log10(breaks = n_arboles) +
  labs(title = "¿Cuántos árboles hacen falta?", subtitle = "AUC fuera de la bolsa según el número de árboles. Base 1, PISA 2025 Colombia",
       x = "Número de árboles (escala log)", y = "AUC OOB") + theme_minimal(base_size = 12)
ggsave(file.path(dir_salida, "ej1_num_arboles.png"), g1, width = 8, height = 4.5, dpi = 200, bg = "white")
cat("Qué mirar: el AUC sube rápido y se aplana. Si de 500 a 1000 casi no cambia, 500 era suficiente.\n")

# =============================================================================
# EJERCICIO 2. Efecto de mtry
#   mtry = cuántas variables (de 12) se sortean como candidatas en cada pregunta.
#   El script 04 usó el valor por defecto de ranger: raíz de 12 redondeada = 3.
#   mtry = 12 es "bagging": todos los árboles ven todas las variables.
# =============================================================================
cat("\n===== EJERCICIO 2: MTRY =====\n")
mtrys <- c(1, 2, 3, 4, 6, 9, 12)
auc_m <- sapply(mtrys, function(m) ajustar(num.trees = 300, mtry = m)$auc)
print(data.frame(mtry = mtrys, auc_oob = round(auc_m, 3)), row.names = FALSE)
cat("Qué mirar: si el AUC cambia poco entre mtry, el resultado no depende de ese ajuste (es robusto).\n")

# =============================================================================
# EJERCICIO 3. Los árboles votan
#   Se toman dos estudiantes reales de la base: el de mayor y el de menor
#   probabilidad predicha. predict.all = TRUE devuelve la respuesta de CADA árbol.
# =============================================================================
cat("\n===== EJERCICIO 3: LOS ÁRBOLES VOTAN =====\n")
rf <- ajustar(num.trees = 500)$rf
p_oob <- rf$predictions[, "si"]
elegidos <- d[c(which.max(p_oob), which.min(p_oob)), ]
print(elegidos[, predictores])
votos <- predict(rf, data = elegidos, predict.all = TRUE)$predictions   # estudiante x clase x árbol
votos_si <- data.frame(estudiante = rep(c("Mayor probabilidad", "Menor probabilidad"), each = rf$num.trees),
                       prob = c(votos[1, 2, ], votos[2, 2, ]))
print(aggregate(prob ~ estudiante, votos_si, function(x) round(c(promedio = mean(x), min = min(x), max = max(x)), 2)))
g3 <- ggplot(votos_si, aes(prob, fill = estudiante)) +
  geom_histogram(bins = 25, alpha = 0.8, position = "identity") +
  scale_fill_manual(values = c("#2a6f97", "#c0392b"), name = NULL) +
  labs(title = "Lo que dice cada uno de los 500 árboles",
       subtitle = "Probabilidad de superar el promedio según cada árbol. El bosque reporta el promedio.",
       x = "Probabilidad según un árbol", y = "Número de árboles") + theme_minimal(base_size = 12) + theme(legend.position = "top")
ggsave(file.path(dir_salida, "ej3_votos.png"), g3, width = 8, height = 4.5, dpi = 200, bg = "white")
cat("Qué mirar: cada árbol opina distinto, pero el promedio es estable. Ese es el 'sabio colectivo'.\n")

# =============================================================================
# EJERCICIO 4. Dependencia parcial
#   A TODOS los estudiantes se les pone el mismo valor de curiosidad (por ejemplo -2),
#   se predice y se promedia. Se repite para cada valor. Así se ve cómo cambia la
#   probabilidad cuando solo se mueve esa variable. Igual con ESCS.
# =============================================================================
cat("\n===== EJERCICIO 4: DEPENDENCIA PARCIAL =====\n")
dep_parcial <- function(var, valores) {
  sapply(valores, function(v) {
    d2 <- d; d2[[var]] <- v
    weighted.mean(predict(rf, data = d2)$predictions[, "si"], d2$W_FSTUWT)
  })
}
valores <- seq(-2, 2, by = 0.25)
dp <- rbind(data.frame(variable = "Curiosidad", valor = valores, prob = dep_parcial("curiosidad_z", valores)),
            data.frame(variable = "ESCS", valor = valores, prob = dep_parcial("escs_z", valores)),
            data.frame(variable = "Perseverancia", valor = valores, prob = dep_parcial("perseverancia_z", valores)))
print(reshape(dp, idvar = "valor", timevar = "variable", direction = "wide"), digits = 2, row.names = FALSE)
g4 <- ggplot(dp, aes(valor, prob, colour = variable)) + geom_line(linewidth = 1.2) +
  scale_colour_manual(values = c("Curiosidad" = "#2a6f97", "ESCS" = "#7f8c8d", "Perseverancia" = "#e69f00"), name = NULL) +
  scale_y_continuous(labels = function(x) paste0(round(100 * x), " %")) +
  labs(title = "Dependencia parcial: probabilidad de superar el promedio",
       subtitle = "Todo lo demás queda como está; solo se mueve la variable. Random forest, base 1",
       x = "Valor del índice (desviaciones estándar)", y = "Probabilidad promedio") +
  theme_minimal(base_size = 12) + theme(legend.position = "top")
ggsave(file.path(dir_salida, "ej4_dependencia_parcial.png"), g4, width = 8, height = 4.8, dpi = 200, bg = "white")
cat("Qué mirar: si la curva sube, la variable ayuda (lo mismo que dice el OR > 1 de la logística).",
    "\nSi se aplana en un extremo, el efecto tiene un techo: algo que la logística no muestra.\n")

# =============================================================================
# EJERCICIO 5. Importancia por permutación hecha a mano
#   Se desordena una variable, se vuelve a predecir y se mide cuánto cae el AUC.
#   Es la misma idea que usa ranger (él lo hace con los estudiantes OOB y el error
#   de Brier; aquí se hace con todos los estudiantes y el AUC, para que se vea simple).
# =============================================================================
cat("\n===== EJERCICIO 5: PERMUTACIÓN A MANO =====\n")
set.seed(2026)
auc_base <- auc_pond(predict(rf, data = d)$predictions[, "si"], d$sobre_promedio, d$W_FSTUWT)
caida <- sapply(predictores, function(v) {
  d2 <- d; d2[[v]] <- sample(d2[[v]])
  auc_base - auc_pond(predict(rf, data = d2)$predictions[, "si"], d2$sobre_promedio, d2$W_FSTUWT)
})
print(data.frame(variable = names(sort(caida, decreasing = TRUE)),
                 caida_auc = round(sort(caida, decreasing = TRUE), 3)), row.names = FALSE)
cat(sprintf("AUC sin desordenar (con los mismos datos de entrenamiento, por eso es alto): %.3f\n", auc_base))
cat("Qué mirar: el orden debería parecerse al de rf_importancia.csv (ESCS, repitió, curiosidad arriba).\n")
