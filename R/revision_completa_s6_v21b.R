# =====================================================================
# Revision completa S6 v21b - copia derivada de revision_completa_v21.xlsx
# con el desglose de "Protocols and quality" en tres temas, a partir de
# los comentarios ya anotados por el revisor humano.
#
# NO MODIFICA salidas_v21/informes/revision_completa_v21.xlsx (solo lo
# lee). Si salidas_v21/informes/revision_completa_v21b.xlsx ya existe,
# el script se detiene sin sobrescribirlo.
#
# Cambios sobre la hoja "revision" del original:
#   1) "Protocols and quality" -> "Protocols and documentation" (solo
#      cambia el nombre; el contenido de la columna no se toca).
#   2) Nuevas columnas (1 si el comentario contiene el termino, vacia si
#      no; no excluyentes entre si):
#        "Checklists and cognitive aids" <- contiene "checklist",
#          "cheklist" o "check"
#        "Debriefing and case review"    <- contiene "debriefing"
#   3) "excluir": 1 si el comentario es exactamente "nada".
#   4) "revisar": 1 si la fila tiene cualquier comentario (no vacio) o
#      un 1 en "Protocols and documentation".
#   4b) "conflicto": 1 si la fila tiene un 1 en "Protocols and
#      documentation" Y ademas un 1 en "Checklists and cognitive aids" o
#      en "Debriefing and case review" (es decir, el revisor comento
#      checklist/debriefing en una fila que el diccionario ya habia
#      clasificado como Protocols). Estas filas se colocan primero; el
#      resto conserva el orden aleatorio original (columna "orden", que
#      no se renumera).
#   5) Hoja "instrucciones": se conserva el texto original y se añade la
#      definicion de los tres temas.
#
# No incluye la categoria profesional (el original ya no la tenia).
#
# Escribe (solo si no existe ya):
#   salidas_v21/informes/revision_completa_v21b.xlsx
# Lee (no escribe):
#   salidas_v21/informes/revision_completa_v21.xlsx
# =====================================================================

library(readxl); library(dplyr); library(stringr)
suppressMessages(library(openxlsx))

DIR_INF   <- "salidas_v21/informes"
F_ORIGEN  <- file.path(DIR_INF, "revision_completa_v21.xlsx")
F_SALIDA  <- file.path(DIR_INF, "revision_completa_v21b.xlsx")

if (file.exists(F_SALIDA)) {
  stop("Ya existe ", F_SALIDA, " -- no se sobrescribe. Borralo o renombralo ",
       "antes de volver a generarlo.")
}

# ---- 1. LECTURA DEL ORIGINAL (SOLO LECTURA) ----
d   <- read_excel(F_ORIGEN, sheet = "revision")
ins_original <- read_excel(F_ORIGEN, sheet = "instrucciones", col_names = FALSE)

com <- trimws(d$comentario)
tiene_comentario <- !is.na(com) & com != ""

# ---- 2. RENOMBRAR "Protocols and quality" ----
names(d)[names(d) == "Protocols and quality"] <- "Protocols and documentation"

# ---- 3. NUEVAS COLUMNAS DE TEMA, A PARTIR DEL COMENTARIO ----
d$`Checklists and cognitive aids` <- ifelse(
  tiene_comentario & str_detect(com, regex("checklist|cheklist|check", ignore_case = TRUE)),
  1, NA_real_)
d$`Debriefing and case review` <- ifelse(
  tiene_comentario & str_detect(com, regex("debriefing", ignore_case = TRUE)),
  1, NA_real_)

# ---- 4. excluir / revisar ----
d$excluir <- ifelse(tiene_comentario & tolower(com) == "nada", 1, NA_real_)
d$revisar <- ifelse(
  tiene_comentario | !is.na(d$`Protocols and documentation`),
  1, NA_real_)

# ---- 4b. conflicto, y las filas de conflicto van primero ----
d$conflicto <- ifelse(
  !is.na(d$`Protocols and documentation`) &
    (!is.na(d$`Checklists and cognitive aids`) | !is.na(d$`Debriefing and case review`)),
  1, NA_real_)

conflicto_num <- ifelse(is.na(d$conflicto), 0, 1)
d <- d[order(-conflicto_num, d$orden), ]

cat("\nFilas con 'revisar' = 1:   ", sum(!is.na(d$revisar)), "de", nrow(d), "\n")
cat("Filas con 'excluir' = 1:   ", sum(!is.na(d$excluir)), "\n")
cat("Filas con 'conflicto' = 1: ", sum(!is.na(d$conflicto)), "(colocadas primero)\n")

# ---- 5. HOJA DE INSTRUCCIONES: se conserva el texto original y se añade
#         la definicion de los tres temas ----
definicion_temas <- c(
  "",
  "--- Temas anadidos/redefinidos en esta version (v21b) ---",
  "\"Protocols and documentation\": protocolos, algoritmos, guias, ",
  "estandarizacion de la practica y registro en la historia clinica.",
  "\"Checklists and cognitive aids\": checklists, listas de verificacion, ",
  "Vortex y otras ayudas cognitivas.",
  "\"Debriefing and case review\": debriefing, revision de casos, sesiones ",
  "con casos reales, feedback tras el evento."
)
instrucciones <- data.frame(
  instrucciones = c(as.character(ins_original[[1]]), definicion_temas),
  stringsAsFactors = FALSE)

# ---- 6. EXPORTAR XLSX (fila 1 inmovilizada, columna de texto mas ancha) ----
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
