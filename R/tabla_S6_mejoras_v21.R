# =====================================================================
# Supplementary Table S6 v21 - Thematic classification of free-text
# responses to the open-ended improvement question (LIBRE_MEJORA), by
# professional category.
#
# Sustituye a R/figura6_mejoras_v21.R (la Figura 6 se retira del cuerpo
# del manuscrito; el script de la figura NO se modifica ni se borra, solo
# deja de usarse). No requiere objetos previos ni source() de ningun otro
# script: carga sus propios datos desde data/raw/Phear_NationalSurvey.xlsx.
#
# Cambios respecto a figura6_mejoras_v21.R:
#   1) Diccionario (Protocols and quality): los terminos "checklist" y
#      "check list" se funden en uno solo, \bche(c)?k?\s?list\b, que
#      acepta "checklist", "check list" y la errata "checlist". Regla
#      general acordada: las erratas que pueden repetirse se resuelven
#      como variante en el diccionario, no como excepcion manual.
#   2) El script LEE (no escribe) salidas_v21/informes/revision_manual_v21.xlsx
#      antes de clasificar, y aplica las decisiones de significado
#      registradas alli:
#        - hoja "excluidas": si decision == "valida" (case-insensitive),
#          esa respuesta deja de excluirse y pasa a clasificarse con el
#          diccionario con normalidad.
#        - hoja "equipo": si decision == "teamwork", esa respuesta se
#          fuerza a contar como mencion de Teamwork aunque el diccionario
#          no la capture literalmente.
#      Filas sin decision (NA o vacio) mantienen el comportamiento por
#      defecto (excluida sigue excluida; equipo sigue sin ser Teamwork).
#   3) Salida: tabla en formato Table3_v21.docx (Wilson "n (%) [low-high]",
#      Arial, A4 vertical) en vez de una figura.
#
# Escribe (solo si se ejecuta este script):
#   salidas_v21/informes/clasificacion_libre_v21.csv   (actualizado)
#   salidas_v21/informes/diccionario_v21.csv           (actualizado)
#   salidas_v21/tablas/SupplementaryTable_S6_v21.docx
# Lee (no escribe):
#   salidas_v21/informes/revision_manual_v21.xlsx
# =====================================================================

library(readxl); library(dplyr); library(tidyr); library(stringr)
library(stringi); library(purrr)
suppressMessages({ library(flextable); library(officer) })

DIR_INF <- "salidas_v21/informes"
DIR_TAB <- "salidas_v21/tablas"
if (!dir.exists(DIR_INF)) dir.create(DIR_INF, recursive = TRUE)
if (!dir.exists(DIR_TAB)) dir.create(DIR_TAB, recursive = TRUE)

# ---- IC de Wilson, formato "n (%) [low-high]" -- igual que tabla3_v21.R ----
wilson_fmt <- function(x, n) {
  if (n == 0) return("—")
  z <- 1.96; p <- x / n
  ce <- (p + z^2/(2*n)) / (1 + z^2/n)
  hf <- z * sqrt(p*(1-p)/n + z^2/(4*n^2)) / (1 + z^2/n)
  lo <- max(0, (ce - hf) * 100)
  hi <- min(100, (ce + hf) * 100)
  fmt_extremo <- function(v) if (v >= 10) sprintf("%.0f", v) else sprintf("%.1f", v)
  sprintf("%d (%.1f) [%s–%s]", x, p * 100, fmt_extremo(lo), fmt_extremo(hi))
}

# ---- Fisher exacto (3 categorias profesionales), simulado -- misma
#      semilla y B que en tabla_S3_v21.R; la semilla se fija dentro de la
#      propia funcion, justo antes de cada fisher.test, para que el p de
#      cada tema no dependa de cuantas llamadas se hicieron antes ----
SEMILLA_FISHER <- 20260822   # igual que SEMILLA en tabla_S3_v21.R
B_FISHER       <- 10000      # igual que B_FISHER en tabla_S3_v21.R

p_fisher_tema <- function(hit, grupo) {
  tb <- table(grupo, hit)
  if (nrow(tb) < 2L || ncol(tb) < 2L) return(NA_real_)
  set.seed(SEMILLA_FISHER)
  stats::fisher.test(tb, simulate.p.value = TRUE, B = B_FISHER)$p.value
}
f_p <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001",
                                               formatC(p, format = "f", digits = 3)))

# ---- 1. CARGA MINIMA DE DATOS ----
datos <- read_excel("data/raw/Phear_NationalSurvey.xlsx")

datos$CAT <- factor(datos$CATEGORIA,
  levels = c("Médico/a", "Enfermero/a",
             "Técnico/a en emergencias sanitarias (TES)"),
  labels = c("Physician", "Nurse", "EMT"))

id <- seq_len(nrow(datos))
texto_original <- as.character(datos$LIBRE_MEJORA)

# ---- 2. NORMALIZACION DE TEXTO ----
normalizar <- function(x) {
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  x <- str_to_lower(x)
  x <- str_squish(x)
  x
}
texto_norm <- normalizar(texto_original)

# ---- 3. EXCLUSION AUTOMATICA DE RESPUESTAS SIN CONTENIDO (igual que antes) ----
PREFIX <- "^[^a-z0-9]*"
SUFFIX <- "[^a-z0-9]*$"
nucleo_vacio <- paste(
  "no se( me ocurre( nada)?)?", "no lo se", "ni idea", "ns ?/? ?nc",
  "ningun[oa]s?", "nada( de nada| mas)?", "nadaa+", "lo desconozco",
  "desconozco", "no respondo", "no quiero responder( nada)?( mas)?",
  "no tengo nada que aportar", sep = "|")
patron_vacio <- paste0(PREFIX, "(", nucleo_vacio, ")", SUFFIX)
es_vacio_semantico <- str_detect(texto_norm, patron_vacio)
es_solo_puntuacion <- str_detect(texto_norm, "^[^a-z0-9]+$")

comprimido <- str_remove_all(texto_norm, "[^a-z0-9]")
es_repeticion <- str_detect(comprimido, "(.)\\1{3,}")
tiene_mix_alfanum <- map_lgl(texto_norm, function(t) {
  toks <- str_split(t, "\\s+")[[1]]
  any(nchar(toks) >= 3 & nchar(toks) <= 10 &
      str_detect(toks, "[a-z]") & str_detect(toks, "[0-9]"))
})
solo_letras <- str_remove_all(texto_norm, "[^a-z]")
n_letras <- nchar(solo_letras)
n_vocales <- str_count(solo_letras, "[aeiou]")
ratio_vocales <- ifelse(n_letras > 0, n_vocales / n_letras, NA)
es_pocas_vocales <- !is.na(ratio_vocales) & n_letras >= 6 & ratio_vocales < 0.30
es_ruido_teclado <- es_repeticion | tiene_mix_alfanum | es_pocas_vocales

excluida_auto <- es_vacio_semantico | es_solo_puntuacion | es_ruido_teclado
motivo <- case_when(
  es_vacio_semantico ~ "vacio_semantico",
  es_solo_puntuacion ~ "solo_puntuacion",
  es_ruido_teclado    ~ "ruido_teclado",
  TRUE                ~ NA_character_)

# ---- 4. LECTURA (SOLO LECTURA) DE revision_manual_v21.xlsx Y APLICACION
#         DE LAS DECISIONES DE SIGNIFICADO ----
f_manual <- file.path(DIR_INF, "revision_manual_v21.xlsx")
hoja_excl <- read_excel(f_manual, sheet = "excluidas")
hoja_eq   <- read_excel(f_manual, sheet = "equipo")

dec_excl <- str_to_lower(str_squish(as.character(hoja_excl$decision)))
ids_valida_manual <- hoja_excl$id[!is.na(dec_excl) & dec_excl == "valida"]

dec_eq <- str_to_lower(str_squish(as.character(hoja_eq$decision)))
ids_teamwork_manual <- hoja_eq$id[!is.na(dec_eq) & dec_eq == "teamwork"]

excluida <- excluida_auto
excluida[id %in% ids_valida_manual] <- FALSE

cat("\n=== Decisiones leidas de revision_manual_v21.xlsx ===\n")
cat("  excluidas -> 'valida' (se reincorporan):", length(ids_valida_manual),
    "( id =", paste(ids_valida_manual, collapse = ", "), ")\n")
cat("  equipo -> 'teamwork' (se fuerza la categoria):", length(ids_teamwork_manual),
    "( id =", paste(ids_teamwork_manual, collapse = ", "), ")\n")

# ---- 5. DICCIONARIO NUEVO (checklist fundido en un solo patron) ----
diccionario <- list(
  "Training and education" = c(
    "formacion"      = "\\bformacion\\b",
    "formar"         = "\\bformar\\b",
    "curso(s)"       = "\\bcursos?\\b",
    "sesion(es)"     = "\\bsesion(es)?\\b",
    "entrenamiento"  = "\\bentrenamiento\\b",
    "entrenar"       = "\\bentrenar\\b",
    "simulacion"     = "\\bsimulacion\\b",
    "simulacro"      = "\\bsimulacro\\b",
    "taller(es)"     = "\\btaller(es)?\\b",
    "reciclaje"      = "\\breciclaje\\b",
    "actualizacion"  = "\\bactualizacion\\b",
    "docencia"       = "\\bdocencia\\b",
    "practica(s)"    = "\\bpractica(s)?\\b"),
  "PEAM frequency and clinical exposure" = c(
    "mava"               = "\\bmava\\b",
    "mas casos"          = "\\bmas\\s+casos\\b",
    "frecuencia"         = "\\bfrecuencia\\b",
    "exposicion"         = "\\bexposicion\\b",
    "mas intubaciones"   = "\\bmas\\s+intubaciones\\b",
    "intubar mas"        = "\\bintubar\\s+mas\\b",
    "mas practica real"  = "\\bmas\\s+practica\\s+real\\b"),
  "Equipment and resources" = c(
    "material(es)"         = "\\bmaterial(es)?\\b",
    "equipamiento"          = "\\bequipamiento\\b",
    "dotacion"              = "\\bdotacion\\b",
    "recursos"              = "\\brecursos\\b",
    "dispositivo(s)"        = "\\bdispositivo(s)?\\b",
    "videolaringoscop*"     = "\\bvideolaringoscop\\w*\\b",
    "video laringoscop*"    = "\\bvideo\\s+laringoscop\\w*\\b",
    "fibroscop*"            = "\\bfibroscop\\w*\\b",
    "capnograf*"            = "\\bcapnograf\\w*\\b",
    "bougie"                = "\\bbougie\\b",
    "fiador"                = "\\bfiador\\b"),
  "Protocols and quality" = c(
    "protocolo(s)"      = "\\bprotocolo(s)?\\b",
    # checklist/check list/checlist fundidos en un solo patron (v21 S6).
    "checklist"         = "\\bche(c)?k?\\s?list\\b",
    "algoritmo(s)"      = "\\balgoritmo(s)?\\b",
    "guia(s)"           = "\\bguia(s)?\\b",
    "registro"          = "\\bregistro\\b",
    "registrar"         = "\\bregistrar\\b",
    "calidad"           = "\\bcalidad\\b",
    "auditoria"         = "\\bauditoria\\b",
    "revision de casos" = "\\brevision\\s+de\\s+casos\\b",
    "debrief*"          = "\\bdebrief\\w*\\b",
    "debrif*"           = "\\bdebrif\\w*\\b",
    "debreaf*"          = "\\bdebreaf\\w*\\b"),
  "Teamwork" = c(
    "trabajo en equipo"        = "\\btrabajo\\s+en\\s+equipo\\b",
    "equipo multidisciplinar"  = "\\bequipo\\s+multidisciplinar\\b",
    "comunicacion"             = "\\bcomunicacion\\b",
    "crm"                      = "\\bcrm\\b",
    "rol(es)"                  = "\\brol(es)?\\b",
    "liderazgo"                = "\\bliderazgo\\b",
    "coordinacion"             = "\\bcoordinacion\\b"),
  "Anaesthesiology rotations and specialist training" = c(
    "anestesi*"         = "\\banestesi\\w*\\b",
    "rotacion(es)"      = "\\brotacion(es)?\\b",
    "quirofano"         = "\\bquirofano\\b",
    "especialista(s)"   = "\\bespecialista(s)?\\b"))

categorias_nombres <- names(diccionario)

match_categoria <- function(cat_name) {
  terminos <- diccionario[[cat_name]]
  mapa <- sapply(terminos, function(p) str_detect(texto_norm, p))
  apply(mapa, 1, any)
}
matriz_hit <- sapply(categorias_nombres, match_categoria)
colnames(matriz_hit) <- categorias_nombres

# forzado manual: id en ids_teamwork_manual -> Teamwork = TRUE
matriz_hit[id %in% ids_teamwork_manual, "Teamwork"] <- TRUE

n_categorias_resp <- rowSums(matriz_hit)

# ---- 6. TABLA POR CATEGORIA (Wilson 95% CI), sobre respuestas VALIDAS ----
validas_idx <- !excluida
grp <- datos$CAT[validas_idx]
n_valido_grupo <- table(grp)
n_valido_total <- sum(validas_idx)

orden_global <- sapply(categorias_nombres, function(cn)
  sum(matriz_hit[validas_idx, cn]) / n_valido_total)
categorias_orden <- categorias_nombres[order(-orden_global)]

tabla_filas <- map_dfr(categorias_orden, function(cat_name) {
  hit <- matriz_hit[validas_idx, cat_name]
  data.frame(
    Variable  = cat_name,
    Overall   = wilson_fmt(sum(hit), length(hit)),
    Physician = wilson_fmt(sum(hit[grp == "Physician"]), sum(grp == "Physician")),
    Nurse     = wilson_fmt(sum(hit[grp == "Nurse"]),     sum(grp == "Nurse")),
    EMT       = wilson_fmt(sum(hit[grp == "EMT"]),       sum(grp == "EMT")),
    `p value` = f_p(p_fisher_tema(hit, grp)),
    check.names = FALSE, stringsAsFactors = FALSE)
})

cat("\n=========== SUPPLEMENTARY TABLE S6 ===========\n")
print(tabla_filas, row.names = FALSE)

cat("\np-valor (Fisher exacto simulado, B =", B_FISHER,
    ", 3 categorias profesionales) por tema:\n")
for (i in seq_len(nrow(tabla_filas))) {
  cat(sprintf("  %-55s p = %s\n", tabla_filas$Variable[i], tabla_filas[["p value"]][i]))
}
cat("\nN valido por grupo:\n"); print(n_valido_grupo)
cat("N valido total:", n_valido_total, "\n")

n_sin_clasificar <- sum(n_categorias_resp[validas_idx] == 0)
pct_sin_clasificar <- round(n_sin_clasificar / n_valido_total * 100, 1)
n_excluidas_final <- sum(excluida)
cat("\nExcluidas (sin contenido):", n_excluidas_final, "\n")
cat("Sin clasificar (0 categorias, entre validas):", n_sin_clasificar,
    " (", pct_sin_clasificar, "%)\n", sep = "")

# ---- 6b. SUBTIPOS DENTRO DE "Training and education" (PASO 1 -- solo
#          totales y ejemplos; el desglose por grupo + Fisher + bloque en
#          la Tabla S6 es el PASO 2, pendiente de confirmacion) ----
subtipos_training <- list(
  "Simulation and hands-on skills practice" = c(
    "simulacion"         = "\\bsimulacion\\b",
    "simulacro"          = "\\bsimulacro\\b",
    "maniqui(es)"        = "\\bmaniqui(es)?\\b",
    "muneco(s)"          = "\\bmuneco(s)?\\b",
    "taller(es)"         = "\\btaller(es)?\\b",
    "practica(s)"        = "\\bpractica(s)?\\b",
    "practico(s)"        = "\\bpractico(s)?\\b",
    "teorico-practic*"   = "\\bteorico[-\\s]?practic\\w*\\b",
    "habilidades"        = "\\bhabilidades\\b"),
  "Frequency and periodic refresher" = c(
    "reciclaje(s)"      = "\\breciclaje(s)?\\b",
    "periodic*"         = "\\bperiodic\\w*\\b",
    "anual"             = "\\banual\\b",
    "mensual(es)"       = "\\bmensual(es)?\\b",
    "cada \\d"          = "\\bcada\\s+\\d+\\b",
    "frecuente(s)"      = "\\bfrecuente(s)?\\b",
    "frecuencia"        = "\\bfrecuencia\\b",
    "regular(es)"       = "\\bregular(es)?\\b",
    "continua"          = "\\bcontinua\\b",
    "continuada"        = "\\bcontinuada\\b",
    "actualizacion"     = "\\bactualizacion\\b",
    "mas a menudo"      = "\\bmas\\s+a\\s+menudo\\b",
    "planificad*"       = "\\bplanificad\\w*\\b"),
  "Mandatory, accredited or employer-provided training" = c(
    "obligatori*"           = "\\bobligatori\\w*\\b",
    "reglad*"               = "\\breglad\\w*\\b",
    "acreditad*"            = "\\bacreditad\\w*\\b",
    "horario laboral"       = "\\bhorario\\s+laboral\\b",
    "por parte del servicio"= "\\bpor\\s+parte\\s+del\\s+servicio\\b",
    "a cargo del"           = "\\ba\\s+cargo\\s+del\\b"),
  "Clinical sessions and case review" = c(
    "sesion(es)"          = "\\bsesion(es)?\\b",
    "revision de casos"   = "\\brevision\\s+de\\s+casos\\b",
    "casos reales"        = "\\bcasos\\s+reales\\b",
    "casos clinicos"      = "\\bcasos\\s+clinicos\\b",
    "casos dificiles"     = "\\bcasos\\s+dificiles\\b",
    "debrief*"            = "\\bdebrief\\w*\\b",
    "debrif*"             = "\\bdebrif\\w*\\b",
    "debreaf*"            = "\\bdebreaf\\w*\\b"),
  "Technique- or device-specific training" = c(
    "via aerea dificil"     = "\\bvia\\s+aerea\\s+dificil\\b",
    "vad"                   = "\\bvad\\b",
    "crico*"                = "\\bcrico\\w*\\b",
    "videolaring*"          = "\\bvideolaring\\w*\\b",
    "video laring*"         = "\\bvideo\\s+laring\\w*\\b",
    "supraglot*"            = "\\bsupraglot\\w*\\b",
    "igel"                  = "\\bigel\\b",
    "mascarilla laringea"   = "\\bmascarilla\\s+laringea\\b",
    "intub*"                = "\\bintub\\w*\\b",
    "iot"                   = "\\biot\\b",
    "frova"                 = "\\bfrova\\b"),
  "Inclusion of nurses and EMTs" = c(
    "tes"                     = "\\btes\\b",
    "enfermer*"               = "\\benfermer\\w*\\b",
    "todas las categorias"    = "\\btodas\\s+las\\s+categorias\\b",
    "todos los profesionales" = "\\btodos\\s+los\\s+profesionales\\b",
    "accesible a todos"       = "\\baccesible\\s+a\\s+todos\\b",
    "incluir"                 = "\\bincluir\\b",
    "incluyendo"              = "\\bincluyendo\\b"))

subtipos_nombres <- names(subtipos_training)

idx_training_valido <- which(validas_idx & matriz_hit[, "Training and education"])
texto_norm_training <- texto_norm[idx_training_valido]
id_training <- id[idx_training_valido]

match_subtipo <- function(sub_name) {
  terminos <- subtipos_training[[sub_name]]
  mapa <- sapply(terminos, function(p) str_detect(texto_norm_training, p))
  apply(mapa, 1, any)
}
matriz_subtipo <- sapply(subtipos_nombres, match_subtipo)
colnames(matriz_subtipo) <- subtipos_nombres
n_subtipos_resp <- rowSums(matriz_subtipo)
es_unspecified <- n_subtipos_resp == 0

cat("\n=========== PASO 1: SUBTIPOS DE 'Training and education' (n=",
    length(idx_training_valido), ") -- SOLO TOTALES ===========\n", sep = "")
for (sub_name in subtipos_nombres) {
  cat(sprintf("  %-55s n=%3d (%.1f%%)\n", sub_name,
              sum(matriz_subtipo[, sub_name]),
              sum(matriz_subtipo[, sub_name]) / length(idx_training_valido) * 100))
}
cat(sprintf("  %-55s n=%3d (%.1f%%)\n", "Training, unspecified",
            sum(es_unspecified), sum(es_unspecified) / length(idx_training_valido) * 100))

set.seed(2026)
cat("\n=========== PASO 1: 8 RESPUESTAS AL AZAR POR SUBTIPO (semilla 2026) ===========\n")
for (sub_name in subtipos_nombres) {
  idx_sub <- which(matriz_subtipo[, sub_name])
  n_muestra <- min(8, length(idx_sub))
  sel <- sort(sample(idx_sub, n_muestra))
  cat("\n---", sub_name, "( n =", length(idx_sub), ") ---\n")
  for (i in sel) {
    cat(sprintf("  [id=%d] \"%s\"\n", id_training[i], texto_original[idx_training_valido[i]]))
  }
}
idx_unsp <- which(es_unspecified)
n_muestra_unsp <- min(8, length(idx_unsp))
sel_unsp <- sort(sample(idx_unsp, n_muestra_unsp))
cat("\n--- Training, unspecified ( n =", length(idx_unsp), ") ---\n")
for (i in sel_unsp) {
  cat(sprintf("  [id=%d] \"%s\"\n", id_training[i], texto_original[idx_training_valido[i]]))
}

cat("\n=========== FIN PASO 1 -- esperando confirmacion para el PASO 2 ===========\n")
cat("(desglose por grupo + Wilson + Fisher simulado + bloque en Tabla S6: NO implementado todavia)\n")

# ---- 7. EXPORTAR CSV ACTUALIZADOS ----
tabla_csv <- data.frame(
  id = id, grupo = as.character(datos$CAT), texto_original = texto_original,
  excluida = ifelse(excluida, "Si", "No"))
for (cat_name in categorias_nombres) {
  tabla_csv[[cat_name]] <- as.integer(matriz_hit[, cat_name])
}
write.csv(tabla_csv, file.path(DIR_INF, "clasificacion_libre_v21.csv"), row.names = FALSE)

tabla_dic <- map_dfr(categorias_nombres, function(cat_name) {
  data.frame(categoria = cat_name, termino = names(diccionario[[cat_name]]))
})
write.csv(tabla_dic, file.path(DIR_INF, "diccionario_v21.csv"), row.names = FALSE)

cat("\nActualizados:\n  ", file.path(DIR_INF, "clasificacion_libre_v21.csv"),
    "\n  ", file.path(DIR_INF, "diccionario_v21.csv"), "\n")

# ---- 8. EXPORTAR SUPPLEMENTARY TABLE S6 (.docx, formato de Table3_v21.docx) ----
FONT_BODY <- 10

ft <- flextable(tabla_filas) |>
  set_header_labels(
    Variable  = "Theme",
    Overall   = paste0("Overall (n=", n_valido_total, ")"),
    Physician = paste0("Physicians (n=", n_valido_grupo["Physician"], ")"),
    Nurse     = paste0("Nurses (n=", n_valido_grupo["Nurse"], ")"),
    EMT       = paste0("EMTs (n=", n_valido_grupo["EMT"], ")"),
    `p value` = "p value") |>
  bold(part = "header") |>
  font(fontname = "Arial", part = "all") |>
  fontsize(size = FONT_BODY, part = "all") |>
  align(j = 2:6, align = "center", part = "all") |>
  border_remove() |>
  hline_top(part = "header", border = fp_border(color = "black", width = 1.2)) |>
  hline_bottom(part = "header", border = fp_border(color = "black", width = 0.6)) |>
  hline_bottom(part = "body", border = fp_border(color = "black", width = 1.2)) |>
  padding(padding.top = 1, padding.bottom = 1, part = "all") |>
  line_spacing(space = 1, part = "all")

# v21: filas de titulo de bloque fusionadas en las 5 columnas (esta tabla
# no tiene ninguna de momento -- tabla_filas es plana, un tema por fila
# -- pero se deja el mismo patron que Table2/3/S5 por coherencia/futuro).
# Anchos fijos que suman el ancho de texto de pagina (17.4cm): esta tabla
# tiene 4 columnas de datos (incluye EMT), no 3, asi que el reparto es
# 6cm + 4x2.85cm (6+11.4=17.4), no 6+3x3.8 como las otras tres.
bloques_s6 <- which(tabla_filas$Overall == "")
for (fb in bloques_s6) ft <- merge_at(ft, i = fb, j = 1:ncol(tabla_filas), part = "body")
ft <- align(ft, i = bloques_s6, j = 1, align = "left", part = "body") |>
  width(j = 1, width = 8,   unit = "cm") |>
  width(j = 2:5, width = 4.0, unit = "cm") |>
  width(j = 6, width = 1.6, unit = "cm")

arial <- function(size, bold = FALSE)
  fp_text(font.family = "Arial", font.size = size, bold = bold)

titulo_txt <- paste0(
  "Supplementary Table S6. Thematic classification of free-text responses ",
  "to the open-ended question on priority areas for improvement, by ",
  "professional category.")
nt_txt <- paste0(
  "Data are n (%) with 95% confidence intervals (Wilson method), among ",
  "valid responses. ", n_excluidas_final, " of ", length(id),
  " free-text responses (", round(n_excluidas_final / length(id) * 100, 1),
  "%) were excluded for lacking substantive content (e.g. “don’t know”, ",
  "“none”, punctuation only or keyboard noise). Among the ",
  n_valido_total, " valid responses, ", n_sin_clasificar, " (",
  pct_sin_clasificar, "%) did not match any theme in the coding dictionary. ",
  "A single response could be coded into more than one theme; percentages ",
  "do not sum to 100%. The full coding dictionary is provided in ",
  "Additional file X. p values from Fisher's exact test with simulated ",
  "p-values (10 000 replicates).")

doc <- read_docx()
doc <- body_set_default_section(doc, prop_section(
  page_size = page_size(orient = "landscape", width = 11.69, height = 8.27),
  page_margins = page_mar(top = .8, bottom = .8, left = .7, right = .7)))
par_izq <- fp_par(text.align = "left", padding = 0)

doc <- doc |>
  body_add_fpar(fpar(ftext(titulo_txt, arial(10, bold = TRUE)), fp_p = par_izq)) |>
  body_add_flextable(ft) |>
  body_add_fpar(fpar(ftext(nt_txt, arial(FONT_BODY)), fp_p = par_izq))
print(doc, target = file.path(DIR_TAB, "SupplementaryTable_S6_v21.docx"))

cat("\nOK ->", file.path(DIR_TAB, "SupplementaryTable_S6_v21.docx"), "\n")
