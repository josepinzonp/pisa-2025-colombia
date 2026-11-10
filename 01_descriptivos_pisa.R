# =============================================================================
# Proyecto PISA Colombia: mente, clima escolar y docencia en ciencias
# Script 01: Estadísticos descriptivos
#
# Qué hace:
#   1. Carga Pisaworkshop.sav (con haven) sin modificar el archivo original.
#   2. Describe la base: tamaño, países, tipos de variable.
#   3. Filtra Colombia y ubica las variables de interés de la propuesta.
#   4. Diagnostica datos faltantes.
#   5. Descriptivos sin ponderar y ponderados (pesos finales + 80 réplicas BRR
#      de Fay, como recomienda la OCDE).
#   6. Puntaje en ciencias con los 10 valores plausibles (reglas de Rubin),
#      total y por sexo, tipo de colegio y cuartil de ESCS.
#   7. Correlaciones y gráficos básicos (se guardan en una carpeta de salida).
#
# Paquetes: haven, dplyr, tidyr, survey, ggplot2
# =============================================================================

# ---- 0. Paquetes -------------------------------------------------------------
paquetes <- c("haven", "dplyr", "tidyr", "survey", "ggplot2")
faltan <- paquetes[!vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltan) > 0) install.packages(faltan)

library(haven)
library(dplyr)
library(tidyr)
library(survey)
library(ggplot2)

options(survey.lonely.psu = "adjust", scipen = 999, width = 120)

# Desviación estándar ponderada (ignora faltantes)
de_pond <- function(x, w) {
  ok <- !is.na(x) & !is.na(w)
  m <- weighted.mean(x[ok], w[ok])
  sqrt(sum(w[ok] * (x[ok] - m)^2) / sum(w[ok]))
}

# ---- 1. Ubicar la base -------------------------------------------------------
# OPCION RAPIDA: escribe aqui la ruta del .zip o del .sav (con / en vez de \).
ruta_base <- "./CY09_MS_STU_PUF/CY09_MS_STU_PUF.sav"

# Si esa ruta no existe, el script busca la base de estudiantes de PISA
# (.sav o .zip) en el Escritorio, OneDrive/Escritorio, Documentos y Descargas.
if (!file.exists(ruta_base)) {
  home <- Sys.getenv("USERPROFILE", unset = path.expand("~"))
  carpetas <- c(getwd(),
                file.path(home, c("Desktop", "Escritorio", "OneDrive/Desktop",
                                  "OneDrive/Escritorio", "Documents", "Downloads")))
  carpetas <- carpetas[dir.exists(carpetas)]
  encontrados <- unlist(lapply(carpetas, function(d)
    list.files(d, pattern = "(pisa|CY0[0-9].*STU).*\\.(sav|zip)$", ignore.case = TRUE,
               recursive = TRUE, full.names = TRUE)))
  # Se prefiere el .sav ya descomprimido
  encontrados <- encontrados[order(!grepl("\\.sav$", encontrados, ignore.case = TRUE))]
  ruta_base <- if (length(encontrados) > 0) encontrados[1] else {
    message("No encontre la base. Elige el archivo .zip o .sav de PISA (NO el script .R).")
    file.choose()
  }
}

# Si es .zip, se descomprime una sola vez en la misma carpeta (el .zip no se toca)
if (grepl("\\.zip$", ruta_base, ignore.case = TRUE)) {
  contenido <- unzip(ruta_base, list = TRUE)$Name
  sav_en_zip <- contenido[grepl("\\.sav$", contenido, ignore.case = TRUE)][1]
  if (is.na(sav_en_zip)) stop("El .zip no contiene ningun archivo .sav: ", ruta_base)
  ruta_sav <- file.path(dirname(ruta_base), basename(sav_en_zip))
  # Si ya se extrajo antes (por ejemplo con "Extraer todo..." en una subcarpeta), se usa ese
  ya <- list.files(dirname(ruta_base), pattern = paste0("^", basename(sav_en_zip), "$"),
                   recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  ya <- ya[file.size(ya) > 0]
  if (length(ya) > 0) ruta_sav <- ya[1]
  if (!file.exists(ruta_sav)) {
    cat("Descomprimiendo", sav_en_zip, "(puede tardar varios minutos)...\n")
    dir_tmp <- file.path(dirname(ruta_base), "_descomprimiendo")
    dir.create(dir_tmp, showWarnings = FALSE)
    extraido <- file.path(dir_tmp, sav_en_zip)
    listo <- function() file.exists(extraido) && file.size(extraido) > 0
    ok <- FALSE
    # Intento 1: tar, incluido en Windows 10/11, que maneja archivos de mas de 4 GB
    estado <- tryCatch(system2("tar", c("-xf", shQuote(ruta_base), "-C", shQuote(dir_tmp),
                                        shQuote(sav_en_zip))), error = function(e) 1)
    ok <- identical(as.integer(estado), 0L) && listo()
    # Intento 2: PowerShell
    if (!ok && .Platform$OS.type == "windows") {
      cat("Probando con PowerShell...\n")
      cmd <- sprintf("Expand-Archive -LiteralPath '%s' -DestinationPath '%s' -Force",
                     normalizePath(ruta_base), normalizePath(dir_tmp))
      estado <- tryCatch(system2("powershell", c("-NoProfile", "-Command", shQuote(cmd))),
                         error = function(e) 1)
      ok <- identical(as.integer(estado), 0L) && listo()
    }
    # Intento 3: unzip de R (solo sirve para archivos de menos de 4 GB)
    if (!ok) {
      ok <- tryCatch({ unzip(ruta_base, files = sav_en_zip, exdir = dir_tmp); listo() },
                     error = function(e) FALSE, warning = function(w) FALSE)
    }
    if (!ok) unlink(dir_tmp, recursive = TRUE)
    if (!ok) {
      stop("No se pudo descomprimir el .zip automaticamente.\n",
           "Haz clic derecho sobre ", basename(ruta_base), " > 'Extraer todo...', ",
           "deja el .sav en la misma carpeta y vuelve a correr el script.")
    }
    file.rename(extraido, ruta_sav)
    unlink(dir_tmp, recursive = TRUE)
    cat("Descomprimido:", ruta_sav, "\n")
  }
} else {
  ruta_sav <- ruta_base
}
if (!grepl("\\.sav$", ruta_sav, ignore.case = TRUE))
  stop("El archivo elegido no es .sav ni .zip: ", ruta_sav)
cat("Base:", ruta_sav, "\n")

# Carpeta para tablas y graficos (junto a la base)
dir_salida <- file.path(dirname(ruta_sav), "salidas_descriptivos")
dir.create(dir_salida, showWarnings = FALSE)

# ---- 2. Diccionario de variables (solo encabezado, sin cargar datos) ---------
# La base internacional es muy grande: primero se leen solo nombres y etiquetas.
encabezado <- read_sav(ruta_sav, n_max = 0)
diccionario <- tibble(
  variable = names(encabezado),
  etiqueta = unname(vapply(encabezado, function(x) {
    l <- attr(x, "label", exact = TRUE); if (is.null(l)) "" else as.character(l)
  }, character(1)))
)
write.csv(diccionario, file.path(dir_salida, "diccionario_variables.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
cat("Variables en la base:", nrow(diccionario),
    "(diccionario guardado en diccionario_variables.csv)\n")

# ---- 3. Ubicar las variables de interes --------------------------------------
# Para cada concepto se prueban los nombres usados en PISA; si ninguno existe,
# se busca por palabras clave en la etiqueta. Revisa el resultado impreso.
buscar_var <- function(nombres, patron_etiqueta = NULL) {
  hit <- diccionario$variable[match(toupper(nombres), toupper(diccionario$variable))]
  hit <- hit[!is.na(hit)]
  if (length(hit) > 0) return(hit[1])
  if (!is.null(patron_etiqueta)) {
    hit <- diccionario$variable[grepl(patron_etiqueta, diccionario$etiqueta, ignore.case = TRUE)]
    if (length(hit) > 0) return(hit[1])
  }
  NA_character_
}

vars <- c(
  perseverancia = buscar_var(c("PERSEVAGR", "PERSEV", "PERSEVERANCE"), "persever"),
  curiosidad    = buscar_var(c("CURIO", "CURIOAGR", "CURIOSITY"), "curio"),
  metas         = buscar_var(c("GOALSET"), "goal setting"),  # reemplaza a mentalidad de crecimiento (no existe en PISA 2025)
  acoso         = buscar_var(c("BULLIED"), "bullying"),
  apoyo_docente = buscar_var(c("SCITEACHSUP", "TCHSUPSCI", "TEACHSUPSC", "TEACHSUP"),
                             "teacher support"),
  escs          = buscar_var(c("ESCS"), "socio-economic|socioeconomic"),
  sexo          = buscar_var(c("ST004D01T", "MALE", "GENDER", "SEXO")),
  tipo_colegio  = buscar_var(c("SCHLTYPE", "PRIVATESCH"))   # suele estar en la base de colegios
)
# Otras variables utiles para conocer la base (no son del modelo principal)
otros_ind <- c(pertenencia = buscar_var("BELONG"), seguridad = buscar_var("FEELSAFE"),
               disciplina_cien = buscar_var("DISCLISCI"), gusto_cien = buscar_var("JOYSCIE"),
               autoeficacia_cien = buscar_var("EFFSCIE"), edad = buscar_var("AGE"))
otros_cat <- c(repitencia = buscar_var("REPEAT"), inmigracion = buscar_var("IMMIG"))
sexo_alt  <- buscar_var("MALE")   # respaldo si ST004D01T viene vacio

var_pais   <- buscar_var(c("CNT"))
var_paisid <- buscar_var(c("CNTRYID"))
var_cole   <- buscar_var(c("CNTSCHID"))
peso_final <- buscar_var(c("W_FSTUWT"))
pesos_rep  <- grep("^W_FSTURWT[0-9]+$", diccionario$variable, value = TRUE, ignore.case = TRUE)
pv_ciencia <- grep("^PV[0-9]+SCIE$", diccionario$variable, value = TRUE, ignore.case = TRUE)
pv_ciencia <- pv_ciencia[order(as.numeric(gsub("\\D", "", pv_ciencia)))]

cat("\n===== VARIABLES ENCONTRADAS =====\n")
print(data.frame(concepto = names(vars), variable = unname(vars),
                 etiqueta = diccionario$etiqueta[match(vars, diccionario$variable)]),
      row.names = FALSE)
cat("Peso final:", peso_final, "| Replicas:", length(pesos_rep),
    "| Valores plausibles de ciencias:", length(pv_ciencia), "\n")

if (length(pv_ciencia) == 0) stop("No se encontraron valores plausibles de ciencias (PV1SCIE...).")

# ---- 4. Cargar solo las columnas necesarias y filtrar Colombia ---------------
columnas <- unique(na.omit(c(var_pais, var_paisid, var_cole, vars, otros_ind, otros_cat,
                             sexo_alt, peso_final,
                             pesos_rep, pv_ciencia)))
cat("\nCargando", length(columnas), "columnas (puede tardar unos minutos)...\n")
pisa_raw <- read_sav(ruta_sav, col_select = all_of(columnas), user_na = FALSE)

cat("\n===== VISTA GENERAL =====\n")
cat("Estudiantes en la base completa:", nrow(pisa_raw), "\n")
if (!is.na(var_pais)) {
  cat("Paises/economias:", n_distinct(pisa_raw[[var_pais]]), "\n")
}

if (!is.na(var_pais) && any(as.character(pisa_raw[[var_pais]]) == "COL")) {
  pisa <- pisa_raw[as.character(pisa_raw[[var_pais]]) == "COL", ]
} else if (!is.na(var_paisid) && any(pisa_raw[[var_paisid]] == 170, na.rm = TRUE)) {
  pisa <- pisa_raw[which(pisa_raw[[var_paisid]] == 170), ]
} else {
  pisa <- pisa_raw
  cat("\nNota: no se encontro Colombia (CNT = COL); se usa toda la base.\n")
}
rm(pisa_raw); invisible(gc())
cat("Estudiantes analizados (Colombia):", nrow(pisa), "\n")
if (!is.na(var_cole)) cat("Colegios:", n_distinct(pisa[[var_cole]]), "\n")

# Si la variable de sexo viene vacia para Colombia, se usa MALE
if (!is.na(vars["sexo"]) && all(is.na(pisa[[vars["sexo"]]])) && !is.na(sexo_alt)) {
  cat("Aviso:", vars["sexo"], "esta vacia para Colombia; para sexo se usa", sexo_alt, "\n")
  vars["sexo"] <- sexo_alt
}

faltan_conceptos <- names(vars)[is.na(vars)]
if (length(faltan_conceptos) > 0)
  cat("\nAviso: no estan en esta base:", paste(faltan_conceptos, collapse = ", "),
      "(se omiten)\n")

indices   <- vars[c("perseverancia", "curiosidad", "metas", "acoso",
                    "apoyo_docente", "escs")]
indices   <- indices[!is.na(indices)]
cols_modelo <- names(indices)            # variables de la propuesta
indices   <- c(indices, otros_ind[!is.na(otros_ind)])
categoric <- c(vars[c("sexo", "tipo_colegio")], otros_cat)
categoric <- categoric[!is.na(categoric)]

# Base de trabajo con nombres claros
datos <- pisa %>%
  transmute(
    !!!setNames(lapply(indices, function(v) rlang::expr(as.numeric(.data[[!!v]]))),
                names(indices)),
    !!!setNames(lapply(categoric, function(v) rlang::expr(droplevels(as_factor(.data[[!!v]])))),
                names(categoric)),
    across(all_of(pv_ciencia), as.numeric),
    peso = if (!is.na(peso_final)) as.numeric(.data[[peso_final]]) else 1,
    across(all_of(pesos_rep), as.numeric)
  )
# Las categoricas sin al menos 2 categorias con datos no sirven para comparar
for (v in names(categoric)) {
  if (nlevels(droplevels(datos[[v]])) < 2) {
    cat("Aviso:", v, "no tiene al menos 2 categorias con datos en Colombia; se omite.\n")
    categoric <- categoric[names(categoric) != v]
    cols_modelo <- setdiff(cols_modelo, v)
  }
}
datos$pv_promedio <- rowMeans(datos[pv_ciencia])  # solo para gráficos y exploración

# ---- 5. Datos faltantes ------------------------------------------------------
cat("\n===== DATOS FALTANTES =====\n")
faltantes <- datos %>%
  select(all_of(c(names(indices), names(categoric), pv_ciencia[1]))) %>%
  summarise(across(everything(), ~ sum(is.na(.)))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "n_faltantes") %>%
  mutate(pct_faltantes = round(100 * n_faltantes / nrow(datos), 1)) %>%
  arrange(desc(pct_faltantes))
print(faltantes)
cols_modelo <- c(cols_modelo, intersect(c("sexo", "tipo_colegio"), names(categoric)))
cat("Casos completos en todas las variables del modelo:",
    sum(complete.cases(datos[cols_modelo])), "de", nrow(datos),
    sprintf("(%.1f%%)\n", 100 * mean(complete.cases(datos[cols_modelo]))))
write.csv(faltantes, file.path(dir_salida, "faltantes.csv"), row.names = FALSE)

# ¿Los faltantes son al azar? Se compara el puntaje en ciencias (ponderado) de
# quienes tienen el dato contra quienes no. Diferencias grandes indican que
# eliminar casos sesga los resultados y conviene imputar.
cat("\n===== ¿QUIEN TIENE DATOS FALTANTES? (puntaje en ciencias) =====\n")
comparar_faltante <- function(falta, nombre) {
  tibble(variable = nombre,
         n_faltan = sum(falta),
         ciencias_con_dato = weighted.mean(datos$pv_promedio[!falta], datos$peso[!falta]),
         ciencias_sin_dato = if (any(falta))
           weighted.mean(datos$pv_promedio[falta], datos$peso[falta]) else NA_real_)
}
diag_falt <- bind_rows(
  lapply(cols_modelo, function(v) comparar_faltante(is.na(datos[[v]]), v)),
  comparar_faltante(!complete.cases(datos[cols_modelo]), "algun faltante (modelo)")
) %>%
  filter(n_faltan > 0) %>%
  mutate(diferencia = ciencias_sin_dato - ciencias_con_dato,
         across(where(is.double), ~ round(., 1)))
print(diag_falt, width = Inf)
write.csv(diag_falt, file.path(dir_salida, "faltantes_vs_ciencias.csv"), row.names = FALSE)

# ---- 6. Descriptivos sin ponderar --------------------------------------------
cat("\n===== DESCRIPTIVOS SIN PONDERAR (índices y puntaje) =====\n")
desc_np <- datos %>%
  select(all_of(names(indices)), pv_promedio) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "valor") %>%
  group_by(variable) %>%
  summarise(n = sum(!is.na(valor)),
            media = mean(valor, na.rm = TRUE), de = sd(valor, na.rm = TRUE),
            min = min(valor, na.rm = TRUE), p25 = quantile(valor, .25, na.rm = TRUE),
            mediana = median(valor, na.rm = TRUE), p75 = quantile(valor, .75, na.rm = TRUE),
            max = max(valor, na.rm = TRUE), .groups = "drop") %>%
  mutate(across(where(is.numeric) & !n, ~ round(., 2)))
print(desc_np, width = Inf)

cat("\nFrecuencias de variables categóricas (sin ponderar):\n")
for (v in names(categoric)) {
  cat("\n--", v, "--\n"); print(table(datos[[v]], useNA = "ifany"))
}

# ---- 7. Diseño muestral ponderado --------------------------------------------
# PISA: pesos finales + 80 réplicas BRR con ajuste de Fay (rho = 0.5)
if (length(pesos_rep) > 0) {
  diseno <- svrepdesign(data = datos, weights = ~peso,
                        repweights = datos[pesos_rep],
                        type = "Fay", rho = 0.5, mse = TRUE, combined.weights = TRUE)
  cat("\nDiseño: pesos finales +", length(pesos_rep), "réplicas BRR-Fay\n")
} else {
  diseno <- svydesign(ids = ~1, weights = ~peso, data = datos)
  cat("\nAviso: no hay réplicas; errores estándar aproximados.\n")
}

# Medias ponderadas de los índices (con error estándar)
cat("\n===== MEDIAS PONDERADAS DE LOS ÍNDICES =====\n")
desc_p <- bind_rows(lapply(names(indices), function(v) {
  f <- as.formula(paste0("~", v))
  m <- svymean(f, diseno, na.rm = TRUE)
  tibble(variable = v, media_pond = unname(coef(m)), ee = unname(SE(m)),
         de_pond = de_pond(datos[[v]], datos$peso))
})) %>% mutate(across(where(is.numeric), ~ round(., 3)))
print(desc_p)
write.csv(left_join(desc_np, desc_p, by = "variable"),
          file.path(dir_salida, "descriptivos_indices.csv"), row.names = FALSE)

cat("\n===== PROPORCIONES PONDERADAS (categóricas) =====\n")
for (v in names(categoric)) {
  cat("\n--", v, "--\n")
  m <- svymean(as.formula(paste0("~", v)), diseno, na.rm = TRUE)
  print(data.frame(categoria = sub(paste0("^", v), "", names(coef(m))),
                   porcentaje = round(100 * coef(m), 1),
                   ee = round(100 * SE(m), 1), row.names = NULL))
}

# ---- 8. Puntaje en ciencias con valores plausibles ---------------------------
# Se estima con cada PV y se combinan con las reglas de Rubin:
# estimación = promedio; varianza = muestral promedio + (1 + 1/M) * entre PVs
combinar_pv <- function(fun_estimar) {
  res <- lapply(pv_ciencia, fun_estimar)
  est <- sapply(res, `[[`, "est"); v_m <- sapply(res, `[[`, "var")
  est <- matrix(est, ncol = length(pv_ciencia)); v_m <- matrix(v_m, ncol = length(pv_ciencia))
  M <- length(pv_ciencia)
  media <- rowMeans(est)
  v_total <- rowMeans(v_m) + (1 + 1 / M) * apply(est, 1, var)
  data.frame(estimacion = media, ee = sqrt(v_total), row.names = rownames(res[[1]]$est_m))
}

cat("\n===== PUNTAJE EN CIENCIAS (10 PV, ponderado) =====\n")
pv_media <- combinar_pv(function(pv) {
  m <- svymean(as.formula(paste0("~", pv)), diseno, na.rm = TRUE)
  list(est = coef(m), var = SE(m)^2, est_m = data.frame(row.names = "media"))
})
pv_de <- mean(sapply(pv_ciencia, function(pv) de_pond(datos[[pv]], datos$peso)))
cat(sprintf("Media: %.1f (EE %.1f) | DE: %.1f\n", pv_media$estimacion, pv_media$ee, pv_de))

# Percentiles ponderados (promedio entre PV)
percentiles <- rowMeans(sapply(pv_ciencia, function(pv) {
  q <- svyquantile(as.formula(paste0("~", pv)), diseno,
                   quantiles = c(.10, .25, .50, .75, .90), na.rm = TRUE, ci = FALSE)
  as.numeric(coef(q))
}))
names(percentiles) <- c("P10", "P25", "P50", "P75", "P90")
print(round(percentiles, 1))

# Proporción de estudiantes sobre el promedio de Colombia (variable de la logística)
prop_sobre <- combinar_pv(function(pv) {
  prom <- coef(svymean(as.formula(paste0("~", pv)), diseno, na.rm = TRUE))
  d <- eval(bquote(update(diseno, sobre = as.numeric(.(as.name(pv)) > .(prom)))))
  m <- svymean(~sobre, d, na.rm = TRUE)
  list(est = coef(m), var = SE(m)^2, est_m = data.frame(row.names = "sobre"))
})
cat(sprintf("Estudiantes sobre el promedio de Colombia: %.1f%% (EE %.1f)\n",
            100 * prop_sobre$estimacion, 100 * prop_sobre$ee))

# Media de ciencias por grupo
media_por_grupo <- function(grupo) {
  res <- lapply(pv_ciencia, function(pv) {
    b <- svyby(as.formula(paste0("~", pv)), as.formula(paste0("~", grupo)),
               diseno, svymean, na.rm = TRUE)
    list(est = coef(b), var = SE(b)^2, est_m = data.frame(row.names = names(coef(b))))
  })
  out <- combinar_pv(function(pv) res[[match(pv, pv_ciencia)]])
  out$grupo <- rownames(out); out$variable <- grupo
  out[, c("variable", "grupo", "estimacion", "ee")]
}

# Cuartiles de ESCS (útil para ver la brecha socioeconómica)
if ("escs" %in% names(indices)) {
  cortes <- svyquantile(~escs, diseno, quantiles = c(.25, .5, .75), na.rm = TRUE, ci = FALSE)
  cortes <- as.numeric(coef(cortes))
  diseno <- update(diseno, escs_cuartil = cut(escs, c(-Inf, cortes, Inf),
                                              labels = c("Q1 (bajo)", "Q2", "Q3", "Q4 (alto)")))
  datos$escs_cuartil <- cut(datos$escs, c(-Inf, cortes, Inf),
                            labels = c("Q1 (bajo)", "Q2", "Q3", "Q4 (alto)"))
}
grupos <- intersect(c(names(categoric), "escs_cuartil"), names(diseno$variables))

cat("\n===== CIENCIAS POR GRUPO (10 PV, ponderado) =====\n")
tabla_grupos <- bind_rows(lapply(grupos, media_por_grupo)) %>%
  mutate(across(c(estimacion, ee), ~ round(., 1)))
print(tabla_grupos, row.names = FALSE)
write.csv(tabla_grupos, file.path(dir_salida, "ciencias_por_grupo.csv"), row.names = FALSE)

# ---- 9. Correlaciones ponderadas ---------------------------------------------
cat("\n===== CORRELACIONES PONDERADAS (casos completos) =====\n")
vars_cor <- c(names(indices), "pv_promedio")
cc <- complete.cases(datos[vars_cor])
mat_cor <- cov.wt(datos[cc, vars_cor], wt = datos$peso[cc], cor = TRUE)$cor
print(round(mat_cor, 2))
write.csv(round(mat_cor, 3), file.path(dir_salida, "correlaciones.csv"))

# ---- 10. Gráficos -------------------------------------------------------------
tema <- theme_minimal(base_size = 12)

g1 <- ggplot(datos, aes(pv_promedio, weight = peso)) +
  geom_histogram(bins = 40, fill = "#2a6f97", colour = "white") +
  geom_vline(xintercept = pv_media$estimacion, linetype = "dashed") +
  labs(title = "Distribución del puntaje en ciencias (Colombia)",
       subtitle = "Promedio de los 10 valores plausibles, ponderado; línea = media",
       x = "Puntaje en ciencias", y = "Estudiantes (ponderado)") + tema
ggsave(file.path(dir_salida, "hist_ciencias.png"), g1, width = 8, height = 5, dpi = 150)

g2 <- datos %>%
  select(all_of(names(indices)), peso) %>%
  pivot_longer(-peso, names_to = "indice", values_to = "valor") %>%
  filter(!is.na(valor)) %>%
  ggplot(aes(valor, weight = peso)) +
  geom_histogram(bins = 30, fill = "#61a5c2", colour = "white") +
  facet_wrap(~indice, scales = "free") +
  labs(title = "Distribución de los índices (ponderado)", x = NULL, y = NULL) + tema
ggsave(file.path(dir_salida, "hist_indices.png"), g2, width = 10, height = 6, dpi = 150)

for (g in grupos) {
  p <- datos %>% filter(!is.na(.data[[g]])) %>%
    ggplot(aes(.data[[g]], pv_promedio)) +
    geom_boxplot(fill = "#a9d6e5") +
    labs(title = paste("Puntaje en ciencias según", g),
         subtitle = "Sin ponderar; las medias ponderadas están en ciencias_por_grupo.csv",
         x = NULL, y = "Puntaje en ciencias") + tema
  ggsave(file.path(dir_salida, paste0("box_ciencias_", g, ".png")), p, width = 7, height = 5, dpi = 150)
}

cat("\nListo. Tablas y gráficos guardados en:", dir_salida, "\n")
