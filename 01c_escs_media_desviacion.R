# =============================================================================
# Proyecto PISA Colombia - Script 01c: Colombia según media y desviación del ESCS
#
# Qué hace:
#   1. Lee solo CNT, OECD, ESCS y el peso final de la base PISA 2025 (rápido).
#   2. Calcula por país la media y la desviación estándar ponderadas del ESCS.
#   3. Gráfico 1: dispersión media vs. desviación (cada punto es un país).
#      Arriba = más desigualdad socioeconómica; a la derecha = más nivel.
#   4. Gráfico 2: ranking de países por desviación estándar del ESCS.
#   5. Gráfico 3: ranking de países por promedio en ciencias (10 valores plausibles).
#   6. Gráfico 4: promedio en ciencias vs. media del ESCS por país.
# =============================================================================

if (!requireNamespace("ggrepel", quietly = TRUE)) install.packages("ggrepel")
library(haven)
library(ggplot2)
library(ggrepel)   # etiquetas que no se enciman

ruta_sav <- "./CY09_MS_STU_PUF/CY09_MS_STU_PUF.sav"
if (!file.exists(ruta_sav)) ruta_sav <- file.choose()
dir_salida <- file.path(dirname(ruta_sav), "salidas_descriptivos")
dir.create(dir_salida, showWarnings = FALSE)

pvs <- paste0("PV", 1:10, "SCIE")
cat("Leyendo CNT, OECD, ESCS, peso y valores plausibles de ciencias (unos minutos)...\n")
pisa <- read_sav(ruta_sav, col_select = tidyselect::all_of(c("CNT", "OECD", "ESCS", "W_FSTUWT", pvs)),
                 user_na = FALSE)
d <- data.frame(cnt = as.character(pisa$CNT), ocde = as.numeric(pisa$OECD) == 1,
                escs = as.numeric(pisa$ESCS), w = as.numeric(pisa$W_FSTUWT))
pv <- sapply(pvs, function(v) as.numeric(pisa[[v]]))
rm(pisa); invisible(gc())
ok <- !is.na(d$w)
d <- d[ok, ]; pv <- pv[ok, , drop = FALSE]

# ---- Media y DE ponderadas del ESCS y promedio en ciencias por país ----------
# Ciencias: media ponderada de cada valor plausible y luego promedio de las 10.
filas <- split(seq_len(nrow(d)), d$cnt)
por_pais <- do.call(rbind, lapply(filas, function(i) {
  x <- d[i, ]
  e <- !is.na(x$escs)
  m <- sum(x$w[e] * x$escs[e]) / sum(x$w[e])
  cien <- mean(apply(pv[i, , drop = FALSE], 2, function(p) {
    k <- !is.na(p); sum(x$w[k] * p[k]) / sum(x$w[k])
  }))
  data.frame(cnt = x$cnt[1], ocde = any(x$ocde, na.rm = TRUE), n = sum(e), media = m,
             de = sqrt(sum(x$w[e] * (x$escs[e] - m)^2) / sum(x$w[e])), ciencias = cien)
}))
por_pais <- por_pais[is.finite(por_pais$media), ]
latam <- c("ARG", "BRA", "CHL", "COL", "CRI", "DOM", "ECU", "GTM", "JAM", "MEX", "PAN",
           "PER", "PRY", "SLV", "URY")
por_pais$grupo <- ifelse(por_pais$cnt == "COL", "Colombia",
                  ifelse(por_pais$cnt %in% latam, "América Latina",
                  ifelse(por_pais$ocde, "OCDE", "Otros")))
por_pais$puesto_de <- rank(-por_pais$de)   # 1 = más desigual
ocde_media <- mean(por_pais$media[por_pais$ocde])
ocde_de    <- mean(por_pais$de[por_pais$ocde])
por_pais$puesto_cien <- rank(-por_pais$ciencias)   # 1 = mejor puntaje
ocde_cien  <- mean(por_pais$ciencias[por_pais$ocde])
write.csv(por_pais, file.path(dir_salida, "escs_media_de_por_pais.csv"), row.names = FALSE)

colm <- por_pais[por_pais$cnt == "COL", ]
cat("\n===== COLOMBIA: MEDIA Y DESVIACIÓN DEL ESCS =====\n")
cat(sprintf("Colombia: media %.2f | DE %.2f | puesto en DE: %d de %d (1 = más desigual)\n",
            colm$media, colm$de, as.integer(colm$puesto_de), nrow(por_pais)))
cat(sprintf("Promedio OCDE: media %.2f | DE %.2f\n", ocde_media, ocde_de))
cat(sprintf("Correlación entre media y DE (países): %.2f\n", cor(por_pais$media, por_pais$de)))
tend <- lm(de ~ media, data = por_pais)
cat(sprintf("DE esperada para la media de Colombia según la tendencia: %.2f (observada %.2f)\n",
            predict(tend, data.frame(media = colm$media)), colm$de))
cat("\nLos 10 países con mayor desviación del ESCS:\n")
print(head(por_pais[order(-por_pais$de), c("cnt", "media", "de")], 10), row.names = FALSE, digits = 3)
cat("\nAmérica Latina (de mayor a menor desviación):\n")
al <- por_pais[por_pais$cnt %in% latam, c("cnt", "media", "de", "puesto_de")]
print(al[order(-al$de), ], row.names = FALSE, digits = 3)

cat("\n===== COLOMBIA: PROMEDIO EN CIENCIAS FRENTE A OTROS PAÍSES =====\n")
cat(sprintf("Colombia: %.1f puntos | puesto %d de %d | promedio OCDE %.1f (diferencia %.1f)\n",
            colm$ciencias, as.integer(colm$puesto_cien), nrow(por_pais), ocde_cien,
            colm$ciencias - ocde_cien))
cat(sprintf("Correlación entre media del ESCS y ciencias (países): %.2f\n",
            cor(por_pais$media, por_pais$ciencias)))
tend_c <- lm(ciencias ~ media, data = por_pais)
cat(sprintf("Ciencias esperada para el ESCS de Colombia según la tendencia: %.1f (observada %.1f)\n",
            predict(tend_c, data.frame(media = colm$media)), colm$ciencias))
cat("\nAmérica Latina (de mayor a menor puntaje en ciencias):\n")
alc <- por_pais[por_pais$cnt %in% latam, c("cnt", "ciencias", "puesto_cien", "media")]
print(alc[order(-alc$ciencias), ], row.names = FALSE, digits = 4)

colores <- c("Colombia" = "#c0392b", "América Latina" = "#e69f00",
             "OCDE" = "#2a6f97", "Otros" = "#9aa5b1")

# ---- Gráfico 1: media vs. desviación ----------------------------------------
etiquetas <- por_pais[por_pais$grupo %in% c("Colombia", "América Latina"), ]
g1 <- ggplot(por_pais, aes(media, de, colour = grupo)) +
  geom_vline(xintercept = ocde_media, linetype = "dashed", colour = "grey55") +
  geom_hline(yintercept = ocde_de, linetype = "dashed", colour = "grey55") +
  geom_smooth(aes(group = 1), method = "lm", formula = y ~ x, se = FALSE,
              colour = "grey70", linewidth = 0.6, linetype = "dotted") +
  geom_point(aes(size = grupo == "Colombia"), alpha = 0.85) +
  geom_text_repel(data = etiquetas, aes(label = cnt), size = 3.4, show.legend = FALSE,
                  box.padding = 0.4, min.segment.length = 0, seed = 1) +
  scale_size_manual(values = c(`FALSE` = 2.2, `TRUE` = 4.5), guide = "none") +
  scale_colour_manual(values = colores, name = NULL) +
  annotate("text", x = ocde_media, y = max(por_pais$de), label = "Media OCDE ",
           hjust = 1, size = 3, colour = "grey40") +
  annotate("text", x = min(por_pais$media), y = ocde_de, label = "DE OCDE",
           vjust = -0.5, hjust = 0, size = 3, colour = "grey40") +
  labs(title = "Nivel y desigualdad socioeconómica por país (ESCS)",
       subtitle = "Cada punto es un país, PISA 2025. Más arriba = más desigualdad; más a la derecha = mayor nivel.\nLínea punteada = tendencia entre países",
       x = "Media del ESCS", y = "Desviación estándar del ESCS") +
  theme_minimal(base_size = 12) + theme(legend.position = "top")
ggsave(file.path(dir_salida, "escs_media_vs_desviacion.png"), g1, width = 9, height = 6.5, dpi = 200)

# ---- Gráfico 2: ranking por desviación --------------------------------------
por_pais <- por_pais[order(por_pais$de), ]
por_pais$cnt_f <- factor(por_pais$cnt, levels = por_pais$cnt)
g2 <- ggplot(por_pais, aes(de, cnt_f, colour = grupo)) +
  geom_vline(xintercept = ocde_de, linetype = "dashed", colour = "grey40") +
  geom_segment(aes(x = min(de) - 0.02, xend = de, yend = cnt_f), linewidth = 0.3, alpha = 0.5) +
  geom_point(aes(size = grupo == "Colombia")) +
  scale_size_manual(values = c(`FALSE` = 1.8, `TRUE` = 3.5), guide = "none") +
  scale_colour_manual(values = colores, name = NULL) +
  annotate("text", x = ocde_de, y = 1, label = "Promedio OCDE ", hjust = 1, size = 3.2,
           colour = "grey30") +
  labs(title = "¿Qué tan desigual es Colombia en el ESCS?",
       subtitle = "Desviación estándar ponderada del ESCS por país, PISA 2025",
       x = "Desviación estándar del ESCS", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(axis.text.y = element_text(size = 6.5), legend.position = "top",
        panel.grid.major.y = element_blank())
ggsave(file.path(dir_salida, "escs_ranking_desviacion.png"), g2, width = 8, height = 13, dpi = 200)

# ---- Gráfico 3: ranking por promedio en ciencias ----------------------------
pc <- por_pais[order(por_pais$ciencias), ]
pc$cnt_f <- factor(pc$cnt, levels = pc$cnt)
g3 <- ggplot(pc, aes(ciencias, cnt_f, colour = grupo)) +
  geom_vline(xintercept = ocde_cien, linetype = "dashed", colour = "grey40") +
  geom_segment(aes(x = min(ciencias) - 5, xend = ciencias, yend = cnt_f), linewidth = 0.3, alpha = 0.5) +
  geom_point(aes(size = grupo == "Colombia")) +
  scale_size_manual(values = c(`FALSE` = 1.8, `TRUE` = 3.5), guide = "none") +
  scale_colour_manual(values = colores, name = NULL) +
  annotate("text", x = ocde_cien, y = 1, label = "Promedio OCDE ", hjust = 1, size = 3.2,
           colour = "grey30") +
  labs(title = "¿Dónde está Colombia en ciencias?",
       subtitle = "Promedio ponderado en ciencias por país (10 valores plausibles), PISA 2025",
       x = "Puntaje promedio en ciencias", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(axis.text.y = element_text(size = 6.5), legend.position = "top",
        panel.grid.major.y = element_blank())
ggsave(file.path(dir_salida, "ciencias_ranking_paises.png"), g3, width = 8, height = 13, dpi = 200)

# ---- Gráfico 4: ciencias vs. media del ESCS ----------------------------------
g4 <- ggplot(por_pais, aes(media, ciencias, colour = grupo)) +
  geom_vline(xintercept = ocde_media, linetype = "dashed", colour = "grey55") +
  geom_hline(yintercept = ocde_cien, linetype = "dashed", colour = "grey55") +
  geom_smooth(aes(group = 1), method = "lm", formula = y ~ x, se = FALSE,
              colour = "grey70", linewidth = 0.6, linetype = "dotted") +
  geom_point(aes(size = grupo == "Colombia"), alpha = 0.85) +
  geom_text_repel(data = etiquetas, aes(label = cnt), size = 3.4, show.legend = FALSE,
                  box.padding = 0.4, min.segment.length = 0, seed = 1) +
  scale_size_manual(values = c(`FALSE` = 2.2, `TRUE` = 4.5), guide = "none") +
  scale_colour_manual(values = colores, name = NULL) +
  annotate("text", x = ocde_media, y = max(por_pais$ciencias), label = "Media OCDE ",
           hjust = 1, size = 3, colour = "grey40") +
  annotate("text", x = min(por_pais$media), y = ocde_cien, label = "Ciencias OCDE",
           vjust = -0.5, hjust = 0, size = 3, colour = "grey40") +
  labs(title = "Nivel socioeconómico y desempeño en ciencias por país",
       subtitle = "Cada punto es un país, PISA 2025. Línea punteada = tendencia entre países",
       x = "Media del ESCS", y = "Puntaje promedio en ciencias") +
  theme_minimal(base_size = 12) + theme(legend.position = "top")
ggsave(file.path(dir_salida, "ciencias_vs_escs_paises.png"), g4, width = 9, height = 6.5, dpi = 200)

cat("\nListo. Gráficos en:", dir_salida, "\n")
