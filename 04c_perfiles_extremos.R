# =============================================================================
# 04c. Perfiles extremos según el random forest (10 bases)
#   ¿Cómo son los estudiantes a los que el bosque les da la probabilidad más
#   alta y más baja de superar el promedio de Colombia en ciencias?
#   1) En cada base se entrena el mismo random forest del script 04.
#   2) Cada estudiante recibe su probabilidad "fuera de la bolsa" (de árboles
#      que no lo vieron).
#   3) Se toma el 10 % más bajo y el 10 % más alto (ponderado) y se describe.
#   4) Se promedian las 10 bases.
#   Es descriptivo: dice quién suele estar en cada extremo, no causas.
# =============================================================================

library(ranger)

ruta_rds <- "./CY09_MS_STU_PUF/colombia_imputada.rds"
if (!file.exists(ruta_rds)) ruta_rds <- file.choose()
dir_salida <- file.path(dirname(ruta_rds), "salidas_logistica_rf")
dir.create(dir_salida, showWarnings = FALSE)

imp <- readRDS(ruta_rds)
bases <- imp$bases

# Misma preparación que el script 04
agrupar_zona <- function(z) {
  k <- as.integer(z)
  factor(ifelse(k <= 3, "Rural y pueblos", ifelse(k == 4, "Ciudad", "Ciudad grande")),
         levels = c("Rural y pueblos", "Ciudad", "Ciudad grande"))
}
z_pond <- function(x, w) (x - weighted.mean(x, w)) / sqrt(sum(w * (x - weighted.mean(x, w))^2) / sum(w))
bases <- lapply(bases, function(d) {
  d$zona3 <- agrupar_zona(d$zona)
  d$pertenencia_z <- z_pond(d$pertenencia, d$W_FSTUWT)
  d$disciplina_z  <- z_pond(d$disciplina, d$W_FSTUWT)
  d$supera <- factor(d$sobre_promedio, levels = c(0, 1), labels = c("no", "si"))
  d
})
predictores <- c("escs_z", "sexo", "repitio", "tipo_colegio", "zona3",
                 "perseverancia_z", "curiosidad_z", "metas_z",
                 "acoso_z", "pertenencia_z", "disciplina_z", "apoyo_docente_z")

# Grupo extremo ponderado: el 10 % de estudiantes representados con menor
# (o mayor) probabilidad
extremo <- function(p, w, parte = 0.10, arriba = FALSE) {
  o <- order(p, decreasing = arriba, na.last = NA)   # sin los pocos estudiantes sin predicción OOB
  acum <- cumsum(w[o]) / sum(w[!is.na(p)])
  g <- rep(FALSE, length(p)); g[o[acum <= parte]] <- TRUE
  g
}

# Descripción de un grupo de estudiantes
describir <- function(d, p, g) {
  w <- d$W_FSTUWT
  m <- function(x) weighted.mean(x[g], w[g])
  c(estudiantes_muestra       = sum(g),
    prob_bosque_pct           = 100 * weighted.mean(p[g], w[g], na.rm = TRUE),
    supera_real_pct           = 100 * m(d$sobre_promedio),
    puntaje_ciencias          = m(d$ciencias),
    colegio_privado_pct       = 100 * m(d$tipo_colegio == "Privado"),
    repitio_pct               = 100 * m(d$repitio == "Sí"),
    hombre_pct                = 100 * m(d$sexo == "Hombre"),
    rural_pueblos_pct         = 100 * m(d$zona3 == "Rural y pueblos"),
    ciudad_grande_pct         = 100 * m(d$zona3 == "Ciudad grande"),
    escs_de                   = m(d$escs_z),
    curiosidad_de             = m(d$curiosidad_z),
    perseverancia_de          = m(d$perseverancia_z),
    metas_de                  = m(d$metas_z),
    disciplina_de             = m(d$disciplina_z),
    apoyo_docente_de          = m(d$apoyo_docente_z))
}

cat("===== PERFILES EXTREMOS DEL RANDOM FOREST (10 bases) =====\n")
cat("Entrenando 500 árboles en cada base; puede tardar unos minutos.\n")
res <- lapply(seq_along(bases), function(i) {
  cat("  base", i, "de 10\n")
  d <- bases[[i]]
  rf <- ranger(reformulate(predictores, response = "supera"), data = d,
               num.trees = 500, probability = TRUE,
               case.weights = d$W_FSTUWT, seed = 2025 + i)   # misma semilla que el script 04
  p <- rf$predictions[, "si"]                                # probabilidad fuera de la bolsa
  cbind(menos_favorecido = describir(d, p, extremo(p, d$W_FSTUWT)),
        todos            = describir(d, p, rep(TRUE, nrow(d))),
        mas_favorecido   = describir(d, p, extremo(p, d$W_FSTUWT, arriba = TRUE)))
})

# Promedio de las 10 bases
tabla <- Reduce(`+`, res) / length(res)
cat("\nPromedio de las 10 bases (pct = porcentaje; de = desviaciones estándar de Colombia):\n")
print(round(tabla, 1))

# Cuánto cambian las cifras clave entre bases
rango <- function(fila, col) range(sapply(res, function(r) r[fila, col]))
cat(sprintf("\nProbabilidad del grupo menos favorecido: %.1f %% (entre %.1f y %.1f según la base)\n",
            tabla["prob_bosque_pct", 1], rango("prob_bosque_pct", 1)[1], rango("prob_bosque_pct", 1)[2]))
cat(sprintf("Probabilidad del grupo más favorecido:   %.1f %% (entre %.1f y %.1f según la base)\n",
            tabla["prob_bosque_pct", 3], rango("prob_bosque_pct", 3)[1], rango("prob_bosque_pct", 3)[2]))
cat(sprintf("Diferencia de puntaje entre los dos extremos: %.0f puntos\n",
            tabla["puntaje_ciencias", 3] - tabla["puntaje_ciencias", 1]))

write.csv(round(tabla, 2), file.path(dir_salida, "perfiles_extremos_rf.csv"))
cat("\nGuardado: perfiles_extremos_rf.csv en", dir_salida, "\n")
cat("\nCómo leerlo:",
    "\n- prob_bosque_pct: probabilidad media que el bosque da al grupo de superar el promedio.",
    "\n- supera_real_pct: cuántos del grupo lo superan en la realidad (deberían parecerse).",
    "\n- Los _pct de privado, repitió, zona y sexo son porcentajes dentro del grupo.",
    "\n- Los _de son la media del índice en desviaciones estándar de Colombia (0 = promedio).",
    "\nDescribe quién suele estar en cada extremo; no dice qué causa la diferencia.\n")
