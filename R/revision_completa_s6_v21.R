# =====================================================================
# Revision completa S6 v21 - Hoja de revision humana de la clasificacion
# tematica de LIBRE_MEJORA, con las 1026 respuestas validas en orden
# aleatorio y SIN categoria profesional (ni ninguna otra variable que
# permita deducirla), para que la revision sea ciega.
#
# NO MODIFICA NINGUN ARCHIVO EXISTENTE. Reproduce en memoria, a partir de
# los datos crudos, exactamente la misma normalizacion, exclusion
# automatica, decisiones de revision_manual_v21.xlsx (excluidas y
# equipo->teamwork) y diccionario que R/tabla_S6_mejoras_v21.R (ese
# script NO se toca ni se ejecuta; este es un duplicado minimo de sus
# secciones 1-5, sin las secciones que escriben CSV/.docx).
#
# Si salidas_v21/informes/revision_completa_v21.xlsx ya existe, el
# script se detiene sin sobrescribirlo.
#
# Escribe (solo si no existe ya):
#   salidas_v21/informes/revision_completa_v21.xlsx
#     hoja "revision"      - orden, id, texto, una columna 0/1 por tema,
#                             comentario (vacia)
#     hoja "instrucciones" - criterio de marcado
# Lee (no escribe):
#   data/raw/Phear_NationalSurvey.xlsx
#   salidas_v21/informes/revision_manual_v21.xlsx
# =====================================================================

library(readxl); library(dplyr); library(stringr); library(stringi); library(purrr)
suppressMessages(library(openxlsx))

DIR_INF  <- "salidas_v21/informes"
F_SALIDA <- file.path(DIR_INF, "revision_completa_v21.xlsx")

if (file.exists(F_SALIDA)) {
  stop("Ya existe ", F_SALIDA, " -- no se sobrescribe. Borralo o renombralo ",
       "antes de volver a generarlo.")
}

SEMILLA_ORDEN <- 20261209   # fecha de creacion de este script; fija el orden aleatorio

# ---- 1. CARGA MINIMA DE DATOS (igual que tabla_S6_mejoras_v21.R, seccion 1) ----
datos <- read_excel("data/raw/Phear_NationalSurvey.xlsx")

id <- seq_len(nrow(datos))
texto_original <- as.character(datos$LIBRE_MEJORA)

# ---- 2. NORMALIZACION DE TEXTO (identica) ----
normalizar <- function(x) {
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  x <- str_to_lower(x)
  x <- str_squish(x)
  x
}
texto_norm <- normalizar(texto_original)

# ---- 3. EXCLUSION AUTOMATICA DE RESPUESTAS SIN CONTENIDO (identica) ----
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

# ---- 4. LECTURA (SOLO LECTURA) DE revision_manual_v21.xlsx Y APLICACION
#         DE LAS DECISIONES DE SIGNIFICADO (identica) ----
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
cat("  excluidas -> 'valida' (se reincorporan):", length(ids_valida_manual), "\n")
cat("  equipo -> 'teamwork' (se fuerza la categoria):", length(ids_teamwork_manual), "\n")

# ---- 5. DICCIONARIO (identico al de tabla_S6_mejoras_v21.R) ----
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

# ---- 6. SUBCONJUNTO DE RESPUESTAS VALIDAS ----
validas_idx <- !excluida
id_v     <- id[validas_idx]
texto_v  <- texto_original[validas_idx]
matriz_v <- matriz_hit[validas_idx, , drop = FALSE]

cat("\nRespuestas validas:", length(id_v), "\n")
if (length(id_v) != 1026) {
  warning("Se esperaban 1026 respuestas validas y se obtuvieron ", length(id_v),
          ". Revisa antes de usar el fichero de revision.")
}

# ---- 7. ORDEN ALEATORIO CON SEMILLA FIJA ----
set.seed(SEMILLA_ORDEN)
orden_aleatorio <- sample(length(id_v))

hoja_revision <- data.frame(
  orden = seq_along(id_v),
  id    = id_v[orden_aleatorio],
  texto = texto_v[orden_aleatorio],
  stringsAsFactors = FALSE)
for (cn in categorias_nombres) {
  hoja_revision[[cn]] <- ifelse(matriz_v[orden_aleatorio, cn], 1, NA)
}
hoja_revision$comentario <- NA_character_

# ---- 8. HOJA DE INSTRUCCIONES ----
instrucciones <- data.frame(instrucciones = c(
  "Revision de la clasificacion tematica de las respuestas libres sobre que mejorar.",
  "",
  "Criterio: marca 1 en la columna del tema si la respuesta pide mejorar ese tema.",
  "Borra el 1 (deja la celda vacia) si consideras que el tema NO corresponde a esa respuesta.",
  "Una misma respuesta puede tener varios temas marcados a la vez.",
  "",
  "\"Teamwork\" incluye: formacion o simulacion conjunta del equipo, coordinacion, ",
  "roles, o inclusion de todos los miembros del equipo (p.ej. que participen ",
  "tambien enfermeria y TES).",
  "Si \"equipo\" se refiere a material o dispositivos (equipamiento), eso va en ",
  "\"Equipment and resources\", no en Teamwork.",
  "",
  "Usa la columna \"comentario\" para cualquier duda o matiz sobre una fila concreta."
), stringsAsFactors = FALSE)

# ---- 9. EXPORTAR XLSX (fila 1 inmovilizada, columna de texto mas ancha) ----
if (!dir.exists(DIR_INF)) dir.create(DIR_INF, recursive = TRUE)

wb <- createWorkbook()
addWorksheet(wb, "revision")
writeData(wb, "revision", hoja_revision)
freezePane(wb, "revision", firstRow = TRUE)
setColWidths(wb, "revision", cols = which(names(hoja_revision) == "texto"), widths = 80)
setColWidths(wb, "revision",
             cols = which(names(hoja_revision) != "texto"), widths = "auto")

addWorksheet(wb, "instrucciones")
writeData(wb, "instrucciones", instrucciones, colNames = FALSE)
setColWidths(wb, "instrucciones", cols = 1, widths = 100)

saveWorkbook(wb, F_SALIDA, overwrite = FALSE)
cat("\nEscrito:", F_SALIDA, "\n")
