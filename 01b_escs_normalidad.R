# =============================================================================
# Proyecto PISA Colombia - Script 01b: ESCS de Colombia (normalidad y comparación)
#
# Qué hace:
#   1. Lee solo CNT, ESCS y los pesos de la base PISA 2025 y filtra Colombia.
#   2. Forma de la distribución: asimetría, curtosis, histograma y gráfico Q-Q.
#   3. Media y desviación estándar ponderadas con su error estándar por
#      réplicas BRR-Fay (método oficial de la OCDE) e intervalos de confianza 95 %.
#   4. Compara a Colombia con los demás países en el ESCS (gráficos para el póster).
#   5. Cuenta estudiantes por sexo.
#   6. Guarda una copia pequeña de Colombia (colombia_pisa2025.rds) con las
#      variables del proyecto, para no tener que leer la base de 2 GB cada vez.
# =============================================================================

library(haven)
library(ggplot2)

ruta_sav <- "./CY09_MS_STU_PUF/CY09_MS_STU_PUF.sav"
if (!file.exists(ruta_sav)) ruta_sav <- file.choose()
dir_salida <- file.path(dirname(ruta_sav), "salidas_descriptivos")
dir.create(dir_salida, showWarnings = FALSE)

# ---- 1. Leer y filtrar Colombia ---------------------------------------------
encabezado <- names(read_sav(ruta_sav, n_max = 0))
pesos_rep  <- grep("^W_FSTURWT[0-9]+$", encabezado, value = TRUE)
pv_ciencia <- grep("^PV[0-9]+SCIE$", encabezado, value = TRUE)
proyecto   <- c("CNT", "CNTSCHID", "CNTSTUID", "ESCS", "PERSEV", "CURIO", "GOALSET",
                "BULLIED", "TEACHSUP", "MALE", "REPEAT", "IMMIG", "AGE", "GRADE",
                "BELONG", "FEELSAFE", "DISCLISCI", "JOYSCIE", "EFFSCIE", "HISEI",
                "PAREDINT", "HOMEPOS", "OECD")
columnas <- intersect(c(proyecto, "W_FSTUWT", pesos_rep, pv_ciencia), encabezado)

cat("Cargando", length(columnas), "columnas (puede tardar unos minutos)...\n")
pisa <- read_sav(ruta_sav, col_select = tidyselect::all_of(columnas), user_na = FALSE)
col  <- pisa[as.character(pisa$CNT) == "COL", ]

# ---- Comparación internacional del ESCS --------------------------------------
# Media ponderada por país; "Promedio OCDE" = promedio simple de las medias de
# los países OCDE (convención de los informes PISA).
paises <- data.frame(cnt = as.character(pisa$CNT), escs = as.numeric(pisa$ESCS),
                     w = as.numeric(pisa$W_FSTUWT),
                     ocde = if ("OECD" %in% names(pisa)) as.numeric(pisa$OECD) == 1 else NA)
paises <- paises[!is.na(paises$escs) & !is.na(paises$w), ]
por_pais <- do.call(rbind, lapply(split(paises, paises$cnt), function(d)
  data.frame(cnt = d$cnt[1], ocde = any(d$ocde, na.rm = TRUE), n = nrow(d),
             media = sum(d$w * d$escs) / sum(d$w))))
prom_ocde <- mean(por_pais$media[por_pais$ocde])
latam <- c("ARG", "BRA", "CHL", "COL", "CRI", "DOM", "GTM", "JAM", "MEX", "PAN",
           "PER", "PRY", "SLV", "URY")
por_pais$grupo <- ifelse(por_pais$cnt == "COL", "Colombia",
                  ifelse(por_pais$cnt %in% latam, "América Latina",
                  ifelse(por_pais$ocde, "OCDE", "Otros")))
por_pais <- por_pais[order(por_pais$media), ]
por_pais$puesto <- rank(-por_pais$media)
write.csv(por_pais, file.path(dir_salida, "escs_por_pais.csv"), row.names = FALSE)

cat("\n===== COLOMBIA FRENTE A LOS DEMÁS PAÍSES (ESCS) =====\n")
cat("Países/economías:", nrow(por_pais), "\n")
cat(sprintf("Colombia: media %.2f, puesto %d de %d (1 = más alto)\n",
            por_pais$media[por_pais$cnt == "COL"], as.integer(por_pais$puesto[por_pais$cnt == "COL"]),
            nrow(por_pais)))
cat(sprintf("Promedio OCDE: %.2f | Diferencia Colombia - OCDE: %.2f\n",
            prom_ocde, por_pais$media[por_pais$cnt == "COL"] - prom_ocde))
cat("\nAmérica Latina (de mayor a menor):\n")
print(por_pais[por_pais$cnt %in% latam, c("cnt", "media", "puesto")][
  order(-por_pais$media[por_pais$cnt %in% latam]), ], row.names = FALSE, digits = 3)

colores <- c("Colombia" = "#c0392b", "América Latina" = "#e69f00",
             "OCDE" = "#2a6f97", "Otros" = "#9aa5b1")
por_pais$cnt_f <- factor(por_pais$cnt, levels = por_pais$cnt)
g_rank <- ggplot(por_pais, aes(media, cnt_f, colour = grupo)) +
  geom_vline(xintercept = prom_ocde, linetype = "dashed", colour = "grey40") +
  geom_segment(aes(x = min(media) - 0.1, xend = media, yend = cnt_f), linewidth = 0.3, alpha = 0.5) +
  geom_point(aes(size = grupo == "Colombia")) +
  scale_size_manual(values = c(`FALSE` = 1.8, `TRUE` = 3.5), guide = "none") +
  scale_colour_manual(values = colores, name = NULL) +
  annotate("text", x = prom_ocde, y = 1, label = "Promedio OCDE ", hjust = 1, size = 3.2,
           colour = "grey30") +
  scale_x_continuous(expand = expansion(mult = c(0.02, 0.06))) +
  labs(title = "¿Dónde está Colombia en el índice socioeconómico (ESCS)?",
       subtitle = "Media ponderada del ESCS por país, PISA 2025",
       x = "ESCS medio (0 = referencia OCDE)", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(axis.text.y = element_text(size = 6.5), legend.position = "top",
        panel.grid.major.y = element_blank())
ggsave(file.path(dir_salida, "escs_ranking_paises.png"), g_rank, width = 8, height = 13, dpi = 200)

# Distribución de Colombia vs. estudiantes de países OCDE
comp_dist <- rbind(
  data.frame(grupo = "Colombia", escs = paises$escs[paises$cnt == "COL"], w = paises$w[paises$cnt == "COL"]),
  data.frame(grupo = "Países OCDE", escs = paises$escs[paises$ocde %in% TRUE],
             w = paises$w[paises$ocde %in% TRUE]))
comp_dist$w <- ave(comp_dist$w, comp_dist$grupo, FUN = function(v) v / sum(v))
g_dist <- ggplot(comp_dist, aes(escs, weight = w, fill = grupo, colour = grupo)) +
  geom_density(alpha = 0.35, adjust = 1.2) +
  scale_fill_manual(values = c("Colombia" = "#c0392b", "Países OCDE" = "#2a6f97"), name = NULL) +
  scale_colour_manual(values = c("Colombia" = "#c0392b", "Países OCDE" = "#2a6f97"), name = NULL) +
  labs(title = "Distribución del ESCS: Colombia vs. países OCDE",
       subtitle = "Densidad ponderada, PISA 2025", x = "ESCS", y = "Densidad") +
  theme_minimal(base_size = 12) + theme(legend.position = "top")
suppressWarnings(ggsave(file.path(dir_salida, "escs_colombia_vs_ocde.png"), g_dist, width = 8, height = 5, dpi = 200))

rm(pisa, paises); invisible(gc())

# ---- Estudiantes por sexo (Colombia) -----------------------------------------
if ("MALE" %in% names(col)) {
  sexo <- as_factor(col$MALE)
  cat("\n===== ESTUDIANTES POR SEXO (Colombia) =====\n")
  tab <- data.frame(sexo = levels(droplevels(sexo)),
                    n = as.integer(table(droplevels(sexo))),
                    pct_ponderado = round(100 * tapply(as.numeric(col$W_FSTUWT), droplevels(sexo), sum) /
                                            sum(as.numeric(col$W_FSTUWT)[!is.na(sexo)]), 1))
  print(tab, row.names = FALSE)
  cat("Sin dato:", sum(is.na(sexo)), "\n")
}

# Copia de trabajo de Colombia (pequeña) para los siguientes scripts
saveRDS(col, file.path(dirname(ruta_sav), "colombia_pisa2025.rds"))
cat("Copia de Colombia guardada en colombia_pisa2025.rds:", nrow(col), "estudiantes\n")

# ---- 2. Forma de la distribución --------------------------------------------
ok   <- !is.na(col$ESCS)
x    <- as.numeric(col$ESCS[ok])
w    <- as.numeric(col$W_FSTUWT[ok])
wrep <- as.matrix(col[ok, pesos_rep])
wrep <- apply(wrep, 2, as.numeric)

media_w <- function(x, w) sum(w * x) / sum(w)
de_w    <- function(x, w) { m <- media_w(x, w); sqrt(sum(w * (x - m)^2) / sum(w)) }
asim_w  <- function(x, w) { m <- media_w(x, w); s <- de_w(x, w); sum(w * ((x - m) / s)^3) / sum(w) }
curt_w  <- function(x, w) { m <- media_w(x, w); s <- de_w(x, w); sum(w * ((x - m) / s)^4) / sum(w) - 3 }

# Error estándar BRR-Fay: G = 80 réplicas, k = 0.5  ->  var = sum((t_r - t)^2) / (G * (1 - k)^2)
ee_brr <- function(fun) {
  t0 <- fun(x, w)
  tr <- apply(wrep, 2, function(wr) fun(x, wr))
  c(estimacion = t0, ee = sqrt(sum((tr - t0)^2) / (ncol(wrep) * 0.25)))
}

res <- rbind(media      = ee_brr(media_w),
             desviacion = ee_brr(de_w),
             asimetria  = ee_brr(asim_w),
             curtosis_exceso = ee_brr(curt_w))
res <- cbind(res, ic95_inf = res[, "estimacion"] - 1.96 * res[, "ee"],
                  ic95_sup = res[, "estimacion"] + 1.96 * res[, "ee"])

cat("\n===== ESCS EN COLOMBIA (ponderado, n =", length(x), ") =====\n")
print(round(res, 3))
cat("\nGuía: en una normal, asimetría = 0 y curtosis en exceso = 0.",
    "\nValores entre -0.5 y 0.5 se consideran una forma cercana a la normal.\n")

# Percentiles ponderados vs. los de una normal con la misma media y DE
q_w <- function(p) { o <- order(x); cw <- cumsum(w[o]) / sum(w); x[o][which(cw >= p)[1]] }
probs <- c(.01, .05, .10, .25, .50, .75, .90, .95, .99)
comp <- data.frame(percentil = paste0("P", probs * 100),
                   observado = sapply(probs, q_w),
                   normal    = qnorm(probs, res["media", 1], res["desviacion", 1]))
cat("\nPercentiles observados vs. normal teórica:\n")
print(transform(comp, observado = round(observado, 2), normal = round(normal, 2)), row.names = FALSE)
write.csv(round(res, 4), file.path(dir_salida, "escs_normalidad.csv"))

# ---- 3. Gráficos -------------------------------------------------------------
d <- data.frame(escs = x, peso = w)
g1 <- ggplot(d, aes(escs)) +
  geom_histogram(aes(y = after_stat(density), weight = peso), bins = 50,
                 fill = "#61a5c2", colour = "white") +
  stat_function(fun = dnorm, args = list(mean = res["media", 1], sd = res["desviacion", 1]),
                linewidth = 1, colour = "#c0392b") +
  labs(title = "ESCS en Colombia vs. curva normal",
       subtitle = "Histograma ponderado; línea roja = normal con la misma media y DE",
       x = "ESCS", y = "Densidad") + theme_minimal(base_size = 12)
ggsave(file.path(dir_salida, "escs_histograma_normal.png"), g1, width = 8, height = 5, dpi = 150)

g2 <- ggplot(d, aes(sample = escs)) +
  stat_qq(size = 0.6, alpha = 0.4) + stat_qq_line(colour = "#c0392b") +
  labs(title = "Gráfico Q-Q del ESCS (Colombia)",
       subtitle = "Si los puntos siguen la línea, la distribución es aproximadamente normal",
       x = "Cuantiles teóricos (normal)", y = "Cuantiles observados") + theme_minimal(base_size = 12)
ggsave(file.path(dir_salida, "escs_qq.png"), g2, width = 6, height = 6, dpi = 150)

cat("\nListo. Resultados y gráficos en:", dir_salida, "\n")
