# =====================================================================
# Revision completa S6 v21c - copia derivada de revision_completa_v21b.xlsx
# que anade una columna "revisar_consenso" para marcar filas que conviene
# discutir en consenso entre revisoras, mas dos reglas nuevas en la hoja
# "instrucciones" sobre Debriefing/Training y PEAM frequency/Training.
#
# NO MODIFICA salidas_v21/informes/revision_completa_v21b.xlsx (solo lo
# lee, con TODAS sus columnas actuales, incluidas las que se hayan
# anadido a mano despues de crearlo -- se copian tal cual). Si
# salidas_v21/informes/revision_completa_v21c.xlsx ya existe, el script
# se detiene sin sobrescribirlo.
#
# "revisar_consenso" = 1 si la fila cumple (a) o (b) o (c):
#   (a) el texto (normalizado: sin tildes, minusculas) contiene "sesion",
#       "caso", "debrief", "debrif" o "revision de actuacion"
#   (b) tiene un 1 en "PEAM frequency and clinical exposure"
#   (c) el texto contiene "frecuen", "experiencia", "exposicion" o
#       "volumen"
# No incluye la categoria profesional (el origen ya no la tenia).
#
# Escribe (solo si no existe ya):
#   salidas_v21/informes/revision_completa_v21c.xlsx
# Lee (no escribe):
#   salidas_v21/informes/revision_completa_v21b.xlsx
# =====================================================================

library(readxl); library(stringr); library(stringi)
suppressMessages(library(openxlsx))

DIR_INF  <- "salidas_v21/informes"
F_ORIGEN <- file.path(DIR_INF, "revision_completa_v21b.xlsx")
F_SALIDA <- file.path(DIR_INF, "revision_completa_v21c.xlsx")

if (file.exists(F_SALIDA)) {
  stop("Ya existe ", F_SALIDA, " -- no se sobrescribe. Borralo o renombralo ",
       "antes de volver a generarlo.")
}

# ---- 1. LECTURA DEL ORIGINAL (SOLO LECTURA), TODAS LAS COLUMNAS TAL CUAL ----
d <- read_excel(F_ORIGEN, sheet = "revision")
ins_original <- read_excel(F_ORIGEN, sheet = "instrucciones", col_names = FALSE)

normalizar <- function(x) {
  x <- stringi::stri_trans_general(ifelse(is.na(x), "", x), "Latin-ASCII")
  x <- str_to_lower(x)
  x
}
texto_norm <- normalizar(d$texto)

# ---- 2. "revisar_consenso" ----
TERMINOS_A <- c("sesion", "caso", "debrief", "debrif", "revision de actuacion")
TERMINOS_C <- c("frecuen", "experiencia", "exposicion", "volumen")

patron_a <- paste(TERMINOS_A, collapse = "|")
patron_c <- paste(TERMINOS_C, collapse = "|")

cumple_a <- str_detect(texto_norm, patron_a)
cumple_b <- !is.na(d[["PEAM frequency and clinical exposure"]]) &
            d[["PEAM frequency and clinical exposure"]] == 1
cumple_c <- str_detect(texto_norm, patron_c)

d$revisar_consenso <- ifelse(cumple_a | cumple_b | cumple_c, 1, NA_real_)

n_marcadas <- sum(!is.na(d$revisar_consenso))
cat("\nFilas marcadas con revisar_consenso = 1:", n_marcadas, "de", nrow(d), "\n")
cat("  por (a) texto (sesion/caso/debrief/debrif/revision de actuacion):",
    sum(cumple_a), "\n")
cat("  por (b) PEAM frequency and clinical exposure = 1:", sum(cumple_b), "\n")
cat("  por (c) texto (frecuen/experiencia/exposicion/volumen):", sum(cumple_c), "\n")

# ---- 3. HOJA "instrucciones": se conserva el texto original y se
#         anaden las dos reglas nuevas ----
reglas_nuevas <- c(
  "",
  "--- Reglas adicionales (v21c) ---",
  "Debriefing and case review incluye las sesiones que hablan de casos ",
  "reales o de revisar actuaciones; las sesiones de formacion general ",
  "van a Training and education.",
  "PEAM frequency and clinical exposure solo recoge la peticion de mas ",
  "exposicion clinica real a la tecnica; la peticion de formacion mas ",
  "frecuente va a Training and education."
)
instrucciones <- data.frame(
  instrucciones = c(as.character(ins_original[[1]]), reglas_nuevas),
  stringsAsFactors = FALSE)

# ---- 4. EXPORTAR XLSX (fila 1 inmovilizada, columna de texto mas ancha) ----
wb <- createWorkbook()
addWorksheet(wb, "revision")
writeData(wb, "revision", d)
freezePane(wb, "revision", firstRow = TRUE)
setColWidths(wb, "revision", cols = which(names(d) == "texto"), widths = 80)
setColWidths(wb, "revision", cols = which(names(d) != "texto"), widths = "auto")

addWorksheet(wb, "instrucciones")
writeData(wb, "instrucciones", instrucciones, colNames = FALSE)
setColWidths(wb, "instrucciones", cols = 1, widths = 100)

saveWorkbook(wb, F_SALIDA, overwrite = FALSE)
cat("\nEscrito:", F_SALIDA, "\n")
