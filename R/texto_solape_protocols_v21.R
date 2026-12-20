# =====================================================================
# Cifras de texto - solape entre "Protocols and documentation" y
# "Checklists and cognitive aids" / "Debriefing and case review"
#
# De las respuestas con Protocols and documentation = 1 y ademas
# Checklists = 1 o Debriefing = 1, cuenta cuantas contienen alguna
# palabra clave de protocolos distinta de checklist/debrief*, para
# documentar que la reclasificacion manual fue aditiva (no una particion
# sin solape).
#
# REQUIERE (no distribuido en este repositorio -- datos de
# participantes, disponible bajo peticion, ver README.md):
#   salidas_v21/informes/revision_completa_v21c.xlsx (hoja "revision")
# =====================================================================

suppressMessages({library(readxl); library(stringr); library(stringi)})

d <- read_excel("salidas_v21/informes/revision_completa_v21c.xlsx", sheet = "revision")

conflicto <- !is.na(d[["Protocols and documentation"]]) &
  (!is.na(d[["Checklists and cognitive aids"]]) | !is.na(d[["Debriefing and case review"]]))
dc <- d[conflicto, c("id", "texto")]
cat("Filas con Protocols and documentation = 1 y (Checklists=1 o Debriefing=1):", nrow(dc), "\n\n")

normalizar <- function(x) {
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  str_squish(str_to_lower(x))
}
texto_norm <- normalizar(dc$texto)

TERMINOS_PROTOCOLO_SIN_CHK_DEBRIEF <- c(
  "protocolo", "algoritmo", "guia", "registro", "registrar",
  "calidad", "auditoria", "revision de casos")
patron <- paste(TERMINOS_PROTOCOLO_SIN_CHK_DEBRIEF, collapse = "|")
tiene_otro_termino <- str_detect(texto_norm, patron)

cat("Contienen alguna palabra clave de protocolos distinta de checklist/debrief*:",
    sum(tiene_otro_termino), "de", nrow(dc), "\n")
cat("NO contienen ninguna de esas palabras clave:",
    sum(!tiene_otro_termino), "de", nrow(dc), "\n")
