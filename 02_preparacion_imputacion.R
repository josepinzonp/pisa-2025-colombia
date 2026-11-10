# =============================================================================
# Proyecto PISA Colombia - Script 02: Preparación de la base e imputación
#
# Qué hace:
#   1. Carga la copia de Colombia creada por el script 01b (colombia_pisa2025.rds).
#   2. Une el tipo de colegio (y la zona) desde la base de colegios de PISA 2025,
#      si está en la carpeta (CY09_MS_SCH_PUF .sav o .zip).
#   3. Recodifica: sexo, repitencia, inmigración, tipo de colegio.
#   4. Imputa los faltantes de los índices con imputación múltiple (mice, 10
#      bases). NO se imputan los puntajes (valores plausibles) ni los pesos.
#   5. Revisa la imputación (medias observadas vs. imputadas y gráfico).
#   6. Crea las variables para los modelos: índices estandarizados (z) y
#      sobre/bajo el promedio de Colombia para cada valor plausible.
#   7. Guarda colombia_imputada.rds para los scripts 03 y 04.
#
# Paquetes: haven, dplyr, mice, ggplot2
# =============================================================================

paquetes <- c("haven", "dplyr", "mice", "ggplot2")
faltan <- paquetes[!vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltan) > 0) install.packages(faltan)

library(haven)
library(dplyr)
library(mice)
library(ggplot2)
set.seed(2025)

# ---- 1. Cargar la copia de Colombia ------------------------------------------
carpeta <- "."
if (!dir.exists(carpeta)) carpeta <- getwd()
ruta_rds <- list.files(carpeta, pattern = "^colombia_pisa2025\\.rds$",
                       recursive = TRUE, full.names = TRUE)[1]
if (is.na(ruta_rds)) stop("No encontré colombia_pisa2025.rds. Corre primero el script 01b.")
col <- readRDS(ruta_rds)
dir_salida <- file.path(dirname(ruta_rds), "salidas_preparacion")
dir.create(dir_salida, showWarnings = FALSE)
cat("Estudiantes de Colombia:", nrow(col), "\n")

pv_ciencia <- grep("^PV[0-9]+SCIE$", names(col), value = TRUE)
pv_ciencia <- pv_ciencia[order(as.numeric(gsub("\\D", "", pv_ciencia)))]
pesos_rep  <- grep("^W_FSTURWT[0-9]+$", names(col), value = TRUE)

# ---- 2. Unir el tipo de colegio desde la base de colegios --------------------
ruta_sch <- list.files(carpeta, pattern = "SCH.*\\.(sav|zip)$", ignore.case = TRUE,
                       recursive = TRUE, full.names = TRUE)
ruta_sch <- ruta_sch[order(!grepl("\\.sav$", ruta_sch, ignore.case = TRUE))][1]

if (!is.na(ruta_sch) && grepl("\\.zip$", ruta_sch, ignore.case = TRUE)) {
  # Descomprime con tar de Windows (maneja archivos grandes); si falla, con unzip de R
  sav_en_zip <- grep("\\.sav$", unzip(ruta_sch, list = TRUE)$Name, value = TRUE,
                     ignore.case = TRUE)[1]
  destino <- file.path(dirname(ruta_sch), basename(sav_en_zip))
  if (!file.exists(destino)) {
    cat("Descomprimiendo la base de colegios...\n")
    tmp <- file.path(dirname(ruta_sch), "_descomprimiendo_sch")
    dir.create(tmp, showWarnings = FALSE)
    estado <- tryCatch(system2("tar", c("-xf", shQuote(ruta_sch), "-C", shQuote(tmp),
                                        shQuote(sav_en_zip))), error = function(e) 1)
    if (!file.exists(file.path(tmp, sav_en_zip)))
      try(unzip(ruta_sch, files = sav_en_zip, exdir = tmp), silent = TRUE)
    if (file.exists(file.path(tmp, sav_en_zip))) file.rename(file.path(tmp, sav_en_zip), destino)
    unlink(tmp, recursive = TRUE)
  }
  ruta_sch <- if (file.exists(destino)) destino else NA
}

col$tipo_colegio <- factor(NA, levels = c("Público", "Privado"))
col$zona <- factor(NA)
if (!is.na(ruta_sch)) {
  cat("Base de colegios:", ruta_sch, "\n")
  enc_sch <- read_sav(ruta_sch, n_max = 0)
  et_sch  <- vapply(enc_sch, function(x) {
    l <- attr(x, "label", exact = TRUE); if (is.null(l)) "" else as.character(l)
  }, character(1))
  v_tipo <- intersect(c("SCHLTYPE", "PRIVATESCH"), names(enc_sch))[1]
  v_zona <- intersect(c("SC001Q01TA"), names(enc_sch))[1]
  sch <- read_sav(ruta_sch, col_select = tidyselect::all_of(na.omit(c("CNT", "CNTSCHID", v_tipo, v_zona))),
                  user_na = FALSE)
  sch <- sch[as.character(sch$CNT) == "COL", ]
  cat("Colegios de Colombia en la base de colegios:", nrow(sch), "\n")

  if (!is.na(v_tipo)) {
    cat("Tipo de colegio:", v_tipo, "-", et_sch[v_tipo], "\n")
    print(table(as_factor(sch[[v_tipo]]), useNA = "ifany"))
    etiqueta <- tolower(as.character(as_factor(sch[[v_tipo]])))
    sch$tipo_colegio <- factor(ifelse(is.na(sch[[v_tipo]]), NA,
                                ifelse(grepl("public|públic", etiqueta), "Público", "Privado")),
                               levels = c("Público", "Privado"))
  }
  if (!is.na(v_zona)) {
    cat("Zona del colegio:", v_zona, "-", et_sch[v_zona], "\n")
    sch$zona <- droplevels(as_factor(sch[[v_zona]]))
  }
  col$tipo_colegio <- NULL; col$zona <- NULL
  col <- left_join(col, sch[, intersect(c("CNTSCHID", "tipo_colegio", "zona"), names(sch))],
                   by = "CNTSCHID")
  if (!"zona" %in% names(col)) col$zona <- factor(NA)
} else {
  cat("\nAviso: no hay base de colegios en la carpeta; el tipo de colegio queda vacío.",
      "\nDescarga CY09_MS_SCH_PUF y ponla en la carpeta Pisaworkshop para incluirlo.\n")
}

# ---- 3. Recodificar ------------------------------------------------------------
num <- function(x) as.numeric(zap_labels(x))
g   <- function(v) if (v %in% names(col)) num(col[[v]]) else rep(NA_real_, nrow(col))
base <- data.frame(
  CNTSCHID      = g("CNTSCHID"),
  CNTSTUID      = g("CNTSTUID"),
  perseverancia = g("PERSEV"),
  curiosidad    = g("CURIO"),
  metas         = g("GOALSET"),
  acoso         = g("BULLIED"),
  apoyo_docente = g("TEACHSUP"),
  escs          = g("ESCS"),
  sexo          = factor(ifelse(g("MALE") == 1, "Hombre", "Mujer/otro"),
                         levels = c("Mujer/otro", "Hombre")),
  repitio       = factor(ifelse(g("REPEAT") == 1, "Sí", "No"), levels = c("No", "Sí")),
  inmigrante    = factor(ifelse(g("IMMIG") == 1, "Nativo", "Inmigrante"),
                         levels = c("Nativo", "Inmigrante")),
  tipo_colegio  = col$tipo_colegio,
  zona          = col$zona,
  # auxiliares: ayudan a imputar mejor, no entran a los modelos
  pertenencia   = g("BELONG"),
  seguridad     = g("FEELSAFE"),
  disciplina    = g("DISCLISCI"),
  gusto_cien    = g("JOYSCIE"),
  autoef_cien   = g("EFFSCIE"),
  posesiones    = g("HOMEPOS"),
  edad          = g("AGE")
)
base$pv_promedio <- rowMeans(sapply(pv_ciencia, function(v) num(col[[v]])))
cols_sin_dato <- names(base)[vapply(base, function(x) all(is.na(x)), logical(1))]
if (length(cols_sin_dato) > 0) {
  cat("Variables sin datos (se excluyen):", paste(cols_sin_dato, collapse = ", "), "\n")
  base <- base[, setdiff(names(base), cols_sin_dato)]
}

cat("\n===== FALTANTES ANTES DE IMPUTAR =====\n")
falt <- sort(round(100 * colMeans(is.na(base)), 1), decreasing = TRUE)
print(falt[falt > 0])
write.csv(data.frame(variable = names(falt), pct_faltante = falt),
          file.path(dir_salida, "faltantes_antes.csv"), row.names = FALSE)

# ---- 4. Imputación múltiple (mice) -------------------------------------------
# 10 bases imputadas (una por cada valor plausible). PMM para numéricas y
# regresión logística para categóricas. El puntaje promedio entra solo como
# predictor (recomendado: incluir la respuesta en el modelo de imputación).
metodo <- make.method(base)
metodo[c("CNTSCHID", "CNTSTUID", "pv_promedio")] <- ""
pred <- make.predictorMatrix(base)
pred[, c("CNTSCHID", "CNTSTUID")] <- 0

cat("\nImputando (10 bases, puede tardar unos minutos)...\n")
imp <- mice(base, m = length(pv_ciencia), maxit = 10, method = metodo,
            predictorMatrix = pred, printFlag = FALSE, seed = 2025)
cat("Métodos usados:\n"); print(imp$method[imp$method != ""])
if (!is.null(imp$loggedEvents)) {
  cat("\nEventos registrados por mice (variables descartadas como predictoras):\n")
  print(head(imp$loggedEvents, 10))
}

# ---- 5. Revisión de la imputación --------------------------------------------
vars_mod <- intersect(c("perseverancia", "curiosidad", "metas", "acoso",
                        "apoyo_docente", "escs"), names(base))
revision <- do.call(rbind, lapply(vars_mod, function(v) {
  falta <- is.na(base[[v]])
  imputados <- unlist(lapply(seq_len(imp$m), function(k) complete(imp, k)[[v]][falta]))
  data.frame(variable = v, n_imputados = sum(falta),
             media_observada = mean(base[[v]], na.rm = TRUE),
             media_imputada = if (any(falta)) mean(imputados) else NA)
}))
cat("\n===== MEDIAS OBSERVADAS VS. IMPUTADAS =====\n")
cat("(Que las imputadas sean más bajas es esperable: quienes no respondieron",
    "\n tienen menor puntaje y menor ESCS.)\n")
print(transform(revision, media_observada = round(media_observada, 3),
                media_imputada = round(media_imputada, 3)), row.names = FALSE)
write.csv(revision, file.path(dir_salida, "revision_imputacion.csv"), row.names = FALSE)

d_rev <- do.call(rbind, lapply(vars_mod, function(v) {
  falta <- is.na(base[[v]])
  rbind(data.frame(variable = v, tipo = "Observado", valor = base[[v]][!falta]),
        data.frame(variable = v, tipo = "Imputado",
                   valor = unlist(lapply(seq_len(imp$m), function(k) complete(imp, k)[[v]][falta]))))
}))
g_imp <- ggplot(d_rev, aes(valor, colour = tipo)) +
  geom_density(linewidth = 0.8) + facet_wrap(~variable, scales = "free") +
  scale_colour_manual(values = c(Observado = "#2a6f97", Imputado = "#c0392b"), name = NULL) +
  labs(title = "Valores observados vs. imputados", x = NULL, y = "Densidad") +
  theme_minimal(base_size = 11) + theme(legend.position = "top")
ggsave(file.path(dir_salida, "imputacion_observado_vs_imputado.png"), g_imp,
       width = 10, height = 6, dpi = 150)

# ---- 6. Bases finales para los modelos ---------------------------------------
w <- num(col$W_FSTUWT)
z_pond <- function(x) (x - weighted.mean(x, w)) / sqrt(sum(w * (x - weighted.mean(x, w))^2) / sum(w))

bases <- lapply(seq_len(imp$m), function(k) {
  d <- complete(imp, k)
  for (v in vars_mod) d[[paste0(v, "_z")]] <- z_pond(d[[v]])   # 1 unidad = 1 DE de Colombia
  # Valor plausible k como respuesta, y su versión sobre/bajo el promedio de Colombia
  d$ciencias <- num(col[[pv_ciencia[k]]])
  d$sobre_promedio <- as.integer(d$ciencias > weighted.mean(d$ciencias, w))
  d$W_FSTUWT <- w
  for (r in pesos_rep) d[[r]] <- num(col[[r]])
  d$imputacion <- k
  d
})

saveRDS(list(bases = bases, pv = pv_ciencia, pesos_rep = pesos_rep,
             vars_modelo = vars_mod, fecha = Sys.time()),
        file.path(dirname(ruta_rds), "colombia_imputada.rds"))

# ---- 7. Resumen ----------------------------------------------------------------
cat("\n===== RESUMEN DE LA BASE PREPARADA =====\n")
cat("Estudiantes:", nrow(bases[[1]]), "| Bases imputadas:", length(bases),
    "| Faltantes que quedan en variables del modelo:",
    sum(is.na(bases[[1]][, vars_mod])), "\n")
b1 <- bases[[1]]
for (v in intersect(c("sexo", "repitio", "inmigrante", "tipo_colegio", "zona"), names(b1))) {
  cat("\n--", v, "(% ponderado, base imputada 1) --\n")
  print(round(100 * tapply(w, b1[[v]], sum) / sum(w[!is.na(b1[[v]])]), 1))
}
if ("tipo_colegio" %in% names(b1)) {
  cat("\nPuntaje medio en ciencias por tipo de colegio (promedio de las 10 bases):\n")
  print(round(rowMeans(sapply(bases, function(d)
    tapply(seq_len(nrow(d)), d$tipo_colegio, function(i) weighted.mean(d$ciencias[i], w[i]))
  )), 1))
}
cat("\nListo. Base preparada en:", file.path(dirname(ruta_rds), "colombia_imputada.rds"),
    "\nRevisión en:", dir_salida, "\n")
