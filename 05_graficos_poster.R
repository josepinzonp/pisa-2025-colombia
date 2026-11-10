# =============================================================================
# 05. Gráficos del póster (90 x 120 cm)
#   Fig. 1a  Réplicas BRR: ejemplo de juguete con 4 colegios (nuevo)
#   Fig. 1b  Réplicas BRR: las 80 réplicas reales de la media de ciencias (nuevo)
#   Fig. 2   Ciencias vs. nivel socioeconómico por país (rehecho, fase 1)
#   Fig. 3   Brechas dentro de Colombia, con BRR + Rubin (nuevo)
#   Fig. 4   Coeficientes del modelo M3 (rehecho, fase 3)
#   Fig. 5   Logística vs. random forest (rehecho, fase 4)
# Todos salen en la fuente del póster (Ancizar Sans), al tamaño real en que van
# en el póster, con coma decimal. Las figs. 2, 4 y 5 leen las tablas que ya
# guardaron los scripts 01c, 03 y 04; las figs. 1 y 3 se calculan aquí.
# Salida: carpeta salidas_poster (junto a las demás carpetas de salidas).
# =============================================================================

for (p in c("ggplot2", "ggrepel", "ragg", "systemfonts")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
library(ggplot2)
library(ggrepel)

carpeta <- "."
ruta_rds <- file.path(carpeta, "CY09_MS_STU_PUF", "colombia_imputada.rds")
if (!file.exists(ruta_rds)) ruta_rds <- file.choose()
dir_datos  <- dirname(ruta_rds)
dir_salida <- file.path(dir_datos, "salidas_poster")
dir.create(dir_salida, showWarnings = FALSE)

# ---- Fuente del póster ------------------------------------------------------
# Si Ancizar Sans no está instalada en Windows, se toma de la carpeta fuente_poster.
fuente <- "Ancizar Sans"
if (!fuente %in% systemfonts::system_fonts()$family) {
  dir_fuente <- file.path(carpeta, "fuente_poster")
  systemfonts::register_font(fuente,
                             plain = file.path(dir_fuente, "AncizarSans-Regular.ttf"),
                             bold  = file.path(dir_fuente, "AncizarSans-Bold.ttf"))
}

# ---- Estilo común -----------------------------------------------------------
# Los gráficos se guardan a su tamaño real en el póster, así que el texto
# mide lo que dice: 26 pt en general y 24 pt en las etiquetas.
tam  <- 26
etiq <- 24 / .pt                                  # tamaño de geom_text en pt
fm   <- function(x, d = 1) formatC(x, format = "f", digits = d, decimal.mark = ",")
azul_osc <- "#26285B"; rosa <- "#C74994"; rojo <- "#C0392B"
colores_bloque <- c("Origen" = "#7F8C8D", "Mente" = "#2A6F97",
                    "Clima escolar" = "#E69F00", "Docencia" = "#C0392B")

tema <- theme_minimal(base_size = tam, base_family = fuente) +
  theme(text = element_text(colour = azul_osc),
        axis.text = element_text(colour = "grey25"),
        panel.grid.minor = element_blank(),
        legend.position = "top",
        plot.margin = margin(10, 20, 10, 10))

guardar <- function(g, archivo, ancho_cm, alto_cm) {
  ggsave(file.path(dir_salida, archivo), g, device = ragg::agg_png,
         width = ancho_cm, height = alto_cm, units = "cm", dpi = 300, bg = "white")
  cat("  guardado:", archivo, sprintf("(%g x %g cm)\n", ancho_cm, alto_cm))
}

# ---- Datos de Colombia (10 bases imputadas) ---------------------------------
imp <- readRDS(ruta_rds)
bases <- imp$bases
pesos_rep <- imp$pesos_rep
agrupar_zona <- function(z) {
  k <- as.integer(z)
  factor(ifelse(k <= 3, "Rural y pueblos", ifelse(k == 4, "Ciudad", "Ciudad grande")),
         levels = c("Rural y pueblos", "Ciudad", "Ciudad grande"))
}
bases <- lapply(bases, function(d) { d$zona3 <- agrupar_zona(d$zona); d })

cat("\n===== GRÁFICOS DEL PÓSTER =====\n")

# =============================================================================
# Fig. 1a. Ejemplo de juguete: 4 colegios en 2 parejas
#   Pareja 1: A = 380, B = 440. Pareja 2: C = 400, D = 420. Media = 410.
#   En cada réplica un colegio de cada pareja pesa 1,5 y el otro 0,5 (Fay).
# =============================================================================
colegios <- c(A = 380, B = 440, C = 400, D = 420)
replicas <- rbind(c(1.5, 0.5, 1.5, 0.5),
                  c(0.5, 1.5, 0.5, 1.5),
                  c(1.5, 0.5, 0.5, 1.5),
                  c(0.5, 1.5, 1.5, 0.5))
media_toy <- mean(colegios)
medias_rep <- apply(replicas, 1, function(w) sum(w * colegios) / sum(w))
ee_toy <- sqrt(sum((medias_rep - media_toy)^2) / (4 * 0.5^2))
cat(sprintf("Fig. 1a: réplicas %s | EE = %.1f\n",
            paste(fm(medias_rep, 0), collapse = ", "), ee_toy))

quien_pesa <- apply(replicas, 1, function(w) {
  paste0(paste(names(colegios)[w == 1.5], collapse = " y "), " pesan 1,5")
})
toy <- data.frame(fila = factor(paste("Réplica", 1:4), levels = paste("Réplica", 4:1)),
                  media = medias_rep, quien = quien_pesa)
g1a <- ggplot(toy, aes(media, fila)) +
  geom_vline(xintercept = media_toy, colour = rojo, linewidth = 1.2) +
  geom_segment(aes(x = media_toy, xend = media, yend = fila), colour = "grey60", linewidth = 1) +
  geom_point(size = 7, colour = "#2A6F97") +
  geom_text(aes(label = quien, x = ifelse(media < media_toy, media - 1.2, media + 1.2),
                hjust = ifelse(media < media_toy, 1, 0)),
            size = etiq, family = fuente, colour = "grey25") +
  annotate("label", x = media_toy, y = 4.75, label = paste("Media =", fm(media_toy, 0)),
           size = etiq, family = fuente, colour = rojo, fontface = "bold",
           label.size = 0, fill = "white") +
  annotate("label", x = media_toy, y = 0.35,
           label = paste0("EE = ", fm(ee_toy), " puntos"),
           size = etiq * 1.1, family = fuente, colour = azul_osc, fontface = "bold",
           label.size = 0, fill = "white") +
  scale_x_continuous(limits = c(366, 454), breaks = seq(390, 430, 10)) +
  scale_y_discrete(expand = expansion(add = c(1, 0.9))) +
  labs(x = "Media de la réplica", y = NULL) +
  tema + theme(panel.grid.major.y = element_blank())
guardar(g1a, "fig1a_brr_ejemplo.png", 17.5, 13)

# =============================================================================
# Fig. 1b. Las 80 réplicas reales (media de ciencias, base 1)
# =============================================================================
d <- bases[[1]]; w <- d$W_FSTUWT; y <- d$ciencias
media_real <- weighted.mean(y, w)
rep_m <- sapply(pesos_rep, function(r) weighted.mean(y, d[[r]]))
ee_brr <- sqrt(sum((rep_m - media_real)^2) / 20)       # 80 réplicas x (1 - 0,5)^2
ee_clasico <- sqrt(sum(w * (y - media_real)^2) / sum(w) / nrow(d))
cat(sprintf("Fig. 1b: media %.1f | réplicas %.1f a %.1f | EE BRR %.2f | EE clásico %.2f\n",
            media_real, min(rep_m), max(rep_m), ee_brr, ee_clasico))

g1b <- ggplot(data.frame(m = rep_m), aes(m)) +
  geom_histogram(binwidth = 0.5, boundary = 0, fill = "#2A6F97", colour = "white") +
  geom_vline(xintercept = media_real, colour = rojo, linewidth = 1.2) +
  annotate("label", x = media_real, y = Inf, vjust = 1.3,
           label = paste("Media =", fm(media_real)),
           size = etiq, family = fuente, colour = rojo, fontface = "bold",
           label.size = 0, fill = "white") +
  annotate("label", x = -Inf, y = Inf, hjust = -0.05, vjust = 2.3,
           label = paste0("EE BRR = ", fm(ee_brr), "\nEE clásico = ", fm(ee_clasico)),
           size = etiq, family = fuente, colour = azul_osc, label.size = 0, fill = "white",
           lineheight = 0.95) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.35))) +
  scale_x_continuous(breaks = seq(408, 418, 2), labels = function(v) fm(v, 0)) +
  labs(x = "Media de ciencias en cada réplica", y = "Réplicas") +
  tema
guardar(g1b, "fig1b_brr_80_replicas.png", 17.5, 13)

# =============================================================================
# Fig. 2. Ciencias vs. nivel socioeconómico por país (tabla del script 01c)
# =============================================================================
por_pais <- read.csv(file.path(dir_datos, "salidas_descriptivos", "escs_media_de_por_pais.csv"))
tend <- lm(ciencias ~ media, data = por_pais)
col <- por_pais[por_pais$cnt == "COL", ]
esperado <- predict(tend, col)
ocde_cien <- mean(por_pais$ciencias[por_pais$ocde])
cat(sprintf("Fig. 2: Colombia %.1f | esperado por la tendencia %.1f | diferencia %+.1f | OCDE %.1f\n",
            col$ciencias, esperado, col$ciencias - esperado, ocde_cien))

colores_pais <- c("Colombia" = rojo, "América Latina" = "#E69F00",
                  "OCDE" = "#2A6F97", "Otros" = "#B5BDC6")
por_pais$grupo <- factor(por_pais$grupo, levels = names(colores_pais))
# Colombia va con etiqueta vacía para que las demás etiquetas no tapen su punto
etiquetas <- por_pais[por_pais$grupo %in% c("América Latina", "Colombia"), ]
etiquetas$cnt[etiquetas$cnt == "COL"] <- ""
g2 <- ggplot(por_pais, aes(media, ciencias, colour = grupo)) +
  geom_hline(yintercept = ocde_cien, linetype = "dashed", colour = "grey50", linewidth = 0.8) +
  geom_abline(intercept = coef(tend)[1], slope = coef(tend)[2],
              colour = "grey55", linewidth = 0.9, linetype = "dotted") +
  geom_point(data = por_pais[por_pais$cnt != "COL", ], size = 4, alpha = 0.85) +
  geom_point(data = col, size = 9) +                         # Colombia en rojo
  geom_text_repel(data = etiquetas, aes(label = cnt), size = etiq * 0.85, family = fuente,
                  show.legend = FALSE, box.padding = 0.5, min.segment.length = 0, seed = 1,
                  point.size = ifelse(etiquetas$cnt == "", 9, 4)) +
  annotate("label", x = col$media - 0.15, y = col$ciencias + 32, hjust = 1,
           label = paste0("Colombia: ", fm(col$ciencias), "\n",
                          fm(col$ciencias - esperado, 0), " puntos sobre lo esperado\npara su nivel socioeconómico"),
           size = etiq, family = fuente, colour = rojo, fontface = "bold",
           label.size = 0, fill = "white", lineheight = 0.95) +
  annotate("text", x = min(por_pais$media), y = ocde_cien, vjust = -0.6, hjust = 0,
           label = paste("Promedio OCDE:", fm(ocde_cien)),
           size = etiq * 0.9, family = fuente, colour = "grey35") +
  scale_colour_manual(values = colores_pais, name = NULL) +
  guides(colour = guide_legend(override.aes = list(size = 6))) +
  labs(x = "Nivel socioeconómico medio del país (ESCS)", y = "Puntaje medio en ciencias") +
  tema
guardar(g2, "fig2_ciencias_vs_escs_paises.png", 35, 17)

# =============================================================================
# Fig. 3. Brechas dentro de Colombia
#   Media de ciencias de cada grupo (10 bases) y error de la brecha con
#   BRR + Rubin, igual que en los modelos.
# =============================================================================
cuartil_escs <- function(x, w) {
  o <- order(x); acum <- cumsum(w[o]) / sum(w)
  q <- integer(length(x)); q[o] <- pmin(4L, 1L + floor(acum * 4 - 1e-9))
  q
}
grupos <- list(
  list(nombre = "Nivel socioeconómico", bajo = "25 % más bajo", alto = "25 % más alto",
       def = function(d) { q <- cuartil_escs(d$escs, d$W_FSTUWT)
                           ifelse(q == 1, "bajo", ifelse(q == 4, "alto", NA)) }),
  list(nombre = "Tipo de colegio", bajo = "Público", alto = "Privado",
       def = function(d) ifelse(d$tipo_colegio == "Privado", "alto", "bajo")),
  list(nombre = "Zona", bajo = "Rural y pueblos", alto = "Ciudad grande",
       def = function(d) ifelse(d$zona3 == "Rural y pueblos", "bajo",
                                ifelse(d$zona3 == "Ciudad grande", "alto", NA))),
  list(nombre = "Repitencia", bajo = "Repitió", alto = "No repitió",
       def = function(d) ifelse(d$repitio == "No", "alto", "bajo")),
  list(nombre = "Sexo", bajo = "Mujer", alto = "Hombre",
       def = function(d) ifelse(d$sexo == "Hombre", "alto", "bajo")))

medias_grupo <- function(y, g, w) {
  c(bajo = sum((w * y)[g %in% "bajo"]) / sum(w[g %in% "bajo"]),
    alto = sum((w * y)[g %in% "alto"]) / sum(w[g %in% "alto"]))
}
brechas <- do.call(rbind, lapply(grupos, function(gr) {
  por_base <- lapply(bases, function(d) {
    g <- gr$def(d)
    m <- medias_grupo(d$ciencias, g, d$W_FSTUWT)
    rep_b <- sapply(pesos_rep, function(r) diff(medias_grupo(d$ciencias, g, d[[r]])))
    list(m = m, brecha = unname(diff(m)), var = sum((rep_b - diff(m))^2) / 20)
  })
  b <- sapply(por_base, `[[`, "brecha")
  ee <- sqrt(mean(sapply(por_base, `[[`, "var")) + 1.1 * var(b))      # Rubin
  m <- rowMeans(sapply(por_base, `[[`, "m"))
  data.frame(nombre = gr$nombre, bajo = gr$bajo, alto = gr$alto,
             media_bajo = m["bajo"], media_alto = m["alto"],
             brecha = mean(b), ee = ee, signif = abs(mean(b)) > 1.96 * ee)
}))
rownames(brechas) <- NULL
cat("Fig. 3: brechas (puntos, EE con BRR + Rubin):\n")
print(transform(brechas[, c("nombre", "media_bajo", "media_alto", "brecha", "ee", "signif")],
                media_bajo = round(media_bajo, 1), media_alto = round(media_alto, 1),
                brecha = round(brecha, 1), ee = round(ee, 1)), row.names = FALSE)
write.csv(brechas, file.path(dir_salida, "brechas_colombia.csv"), row.names = FALSE)

brechas$nombre <- factor(brechas$nombre, levels = rev(brechas$nombre))
brechas$texto_brecha <- paste0(fm(brechas$brecha, 0), " pts", ifelse(brechas$signif, "", " (n.s.)"))
media_col <- mean(sapply(bases, function(d) weighted.mean(d$ciencias, d$W_FSTUWT)))
g3 <- ggplot(brechas, aes(y = nombre)) +
  geom_vline(xintercept = ocde_cien, linetype = "dashed", colour = "grey50", linewidth = 0.8) +
  annotate("text", x = ocde_cien, y = 5.75, label = "OCDE", hjust = -0.1,
           size = etiq * 0.9, family = fuente, colour = "grey35") +
  geom_segment(aes(x = media_bajo, xend = media_alto, yend = nombre),
               colour = "grey75", linewidth = 4) +
  geom_point(aes(x = media_bajo), size = 8, colour = rosa) +
  geom_point(aes(x = media_alto), size = 8, colour = azul_osc) +
  # Si la brecha es corta (sexo), las etiquetas se abren a lado y lado para no encimarse
  geom_text(aes(x = media_bajo, label = bajo, hjust = ifelse(brecha < 20, 1, 0.5)),
            nudge_y = 0.38, size = etiq * 0.85, family = fuente, colour = rosa) +
  geom_text(aes(x = media_alto, label = alto, hjust = ifelse(brecha < 20, 0, 0.5)),
            nudge_y = 0.38, size = etiq * 0.85, family = fuente, colour = azul_osc) +
  geom_text(aes(x = 512, label = texto_brecha), hjust = 0, size = etiq,
            family = fuente, colour = azul_osc, fontface = "bold") +
  scale_x_continuous(limits = c(350, 545), breaks = seq(360, 480, 40)) +
  scale_y_discrete(expand = expansion(add = c(0.5, 0.9))) +
  labs(x = "Puntaje medio en ciencias", y = NULL) +
  tema + theme(panel.grid.major.y = element_blank(),
               axis.text.y = element_text(face = "bold", colour = azul_osc))
guardar(g3, "fig3_brechas_colombia.png", 35, 13)

# =============================================================================
# Fig. 4. Coeficientes del modelo M3 (tabla del script 03)
# =============================================================================
coefs <- read.csv(file.path(dir_datos, "salidas_regresion", "modelos_m0_m3_detalle.csv"))
etiquetas_m3 <- c(escs_z = "Nivel socioeconómico", curiosidad_z = "Curiosidad",
                  perseverancia_z = "Perseverancia", metas_z = "Fijación de metas",
                  disciplina_z = "Disciplina en clase", pertenencia_z = "Pertenencia",
                  acoso_z = "Acoso", apoyo_docente_z = "Apoyo docente")
bloque_m3 <- c(escs_z = "Origen", curiosidad_z = "Mente", perseverancia_z = "Mente",
               metas_z = "Mente", disciplina_z = "Clima escolar", pertenencia_z = "Clima escolar",
               acoso_z = "Clima escolar", apoyo_docente_z = "Docencia")
m3 <- coefs[coefs$modelo == "M3" & coefs$variable %in% names(etiquetas_m3), ]
m3$etiqueta <- factor(etiquetas_m3[m3$variable], levels = rev(etiquetas_m3))
m3$bloque <- factor(bloque_m3[m3$variable], levels = names(colores_bloque))
m3$texto <- paste0(ifelse(m3$coeficiente > 0, "+", "−"), fm(abs(m3$coeficiente)),
                   ifelse(m3$significativo == "sí", "", " (n.s.)"))
cat("Fig. 4: coeficientes M3:\n")
print(data.frame(variable = m3$variable, coef = round(m3$coeficiente, 1), ee = round(m3$ee, 1)),
      row.names = FALSE)

g4 <- ggplot(m3, aes(coeficiente, etiqueta, colour = bloque)) +
  geom_vline(xintercept = 0, colour = "grey45", linewidth = 0.8) +
  geom_errorbarh(aes(xmin = ic95_inf, xmax = ic95_sup), height = 0.3, linewidth = 1.4) +
  geom_point(size = 7) +
  geom_text(aes(x = ic95_sup + 0.8, label = texto), hjust = 0, size = etiq,
            family = fuente, show.legend = FALSE) +
  scale_colour_manual(values = colores_bloque, name = NULL) +
  scale_x_continuous(limits = c(-11, 29), breaks = seq(-10, 20, 10),
                     labels = function(v) ifelse(v > 0, paste0("+", v), v)) +
  labs(x = "Puntos en ciencias por 1 DE más del índice (IC 95 %)", y = NULL) +
  tema + theme(panel.grid.major.y = element_blank())
guardar(g4, "fig4_coeficientes_m3.png", 35, 17)

# =============================================================================
# Fig. 5. Logística vs. random forest (tabla del script 04)
# =============================================================================
comp <- read.csv(file.path(dir_datos, "salidas_logistica_rf", "comparacion_logistica_rf.csv"))
bloque_comp <- c("ESCS" = "Origen", "Repitió" = "Origen", "Tipo de colegio" = "Origen",
                 "Zona" = "Origen", "Sexo" = "Origen", "Curiosidad" = "Mente",
                 "Perseverancia" = "Mente", "Metas" = "Mente", "Disciplina en clase" = "Clima escolar",
                 "Pertenencia" = "Clima escolar", "Acoso" = "Clima escolar",
                 "Apoyo docente" = "Docencia")
nombres_cortos <- c("ESCS" = "Nivel socioec.", "Metas" = "Fijación de metas",
                    "Disciplina en clase" = "Disciplina")
comp$bloque <- factor(bloque_comp[comp$variable], levels = names(colores_bloque))
comp$nombre <- ifelse(comp$variable %in% names(nombres_cortos),
                      nombres_cortos[comp$variable], comp$variable)
spearman <- cor(comp$puesto_log, comp$puesto_rf, method = "spearman")
cat(sprintf("Fig. 5: correlación de Spearman entre puestos = %.2f\n", spearman))

largo <- rbind(data.frame(comp[, c("nombre", "bloque")], metodo = 1, puesto = comp$puesto_log),
               data.frame(comp[, c("nombre", "bloque")], metodo = 2, puesto = comp$puesto_rf))
g5 <- ggplot(largo, aes(metodo, puesto, group = nombre, colour = bloque)) +
  geom_line(linewidth = 1.6) +
  geom_point(size = 6) +
  geom_text(data = largo[largo$metodo == 1, ], aes(label = nombre), x = 0.94, hjust = 1,
            size = etiq * 0.9, family = fuente, show.legend = FALSE) +
  geom_text(data = largo[largo$metodo == 2, ], aes(label = nombre), x = 2.06, hjust = 0,
            size = etiq * 0.9, family = fuente, show.legend = FALSE) +
  scale_y_reverse(breaks = 1:12) +
  scale_x_continuous(limits = c(0.35, 2.65), breaks = 1:2,
                     labels = c("Regresión logística", "Random forest"), position = "top") +
  scale_colour_manual(values = colores_bloque, name = NULL) +
  labs(x = NULL, y = "Puesto") +
  tema + theme(panel.grid.major.x = element_blank(), panel.grid.major.y = element_blank(),
               axis.text.x.top = element_text(face = "bold", colour = azul_osc),
               legend.position = "bottom")
guardar(g5, "fig5_logistica_vs_rf.png", 35, 17)

cat("\nListo. Los 6 archivos .png y brechas_colombia.csv quedaron en:\n", dir_salida, "\n")
