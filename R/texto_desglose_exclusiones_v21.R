# =====================================================================
# Cifras de texto - desglose de exclusiones de LIBRE_MEJORA (1092 -> 968)
#
# Reproduce el desglose por motivo de las 124 respuestas excluidas: 66
# automaticas (sin contenido sustantivo: vacio semantico, solo
# puntuacion, ruido de teclado -- con 1 reincorporada tras revision
# manual) + 58 en la revision manual (no proponen mejora).
#
# REQUIERE (no distribuidos en este repositorio -- datos de
# participantes, disponibles bajo peticion, ver README.md):
#   data/raw/Phear_NationalSurvey.xlsx
#   salidas_v21/informes/revision_manual_v21.xlsx   (hoja "excluidas")
#   salidas_v21/informes/revision_completa_v21c.xlsx (hoja "revision")
# =====================================================================

suppressMessages({library(readxl); library(dplyr); library(stringr); library(stringi); library(purrr)})

datos <- read_excel("data/raw/Phear_NationalSurvey.xlsx")
id <- seq_len(nrow(datos))
texto_original <- as.character(datos$LIBRE_MEJORA)

normalizar <- function(x) {
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  x <- str_to_lower(x); x <- str_squish(x); x
}
texto_norm <- normalizar(texto_original)

PREFIX <- "^[^a-z0-9]*"; SUFFIX <- "[^a-z0-9]*$"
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
  any(nchar(toks) >= 3 & nchar(toks) <= 10 & str_detect(toks, "[a-z]") & str_detect(toks, "[0-9]"))
})
solo_letras <- str_remove_all(texto_norm, "[^a-z]")
n_letras <- nchar(solo_letras); n_vocales <- str_count(solo_letras, "[aeiou]")
ratio_vocales <- ifelse(n_letras > 0, n_vocales / n_letras, NA)
es_pocas_vocales <- !is.na(ratio_vocales) & n_letras >= 6 & ratio_vocales < 0.30
es_ruido_teclado <- es_repeticion | tiene_mix_alfanum | es_pocas_vocales

excluida_auto <- es_vacio_semantico | es_solo_puntuacion | es_ruido_teclado
motivo <- case_when(
  es_vacio_semantico ~ "vacio_semantico",
  es_solo_puntuacion ~ "solo_puntuacion",
  es_ruido_teclado    ~ "ruido_teclado",
  TRUE                ~ NA_character_)

f_manual <- "salidas_v21/informes/revision_manual_v21.xlsx"
hoja_excl <- read_excel(f_manual, sheet = "excluidas")
dec_excl <- str_to_lower(str_squish(as.character(hoja_excl$decision)))
ids_valida_manual <- hoja_excl$id[!is.na(dec_excl) & dec_excl == "valida"]

excluida_paso1 <- excluida_auto
excluida_paso1[id %in% ids_valida_manual] <- FALSE
motivo[id %in% ids_valida_manual] <- NA_character_

cat("=== Paso 1: exclusion automatica (sin contenido sustantivo), n = 1092 ===\n")
print(table(motivo, useNA = "ifany"))
cat("Total excluido (paso 1):", sum(excluida_paso1), "\n")
cat("Validas tras paso 1:", sum(!excluida_paso1), "(esperado 1026)\n\n")

d <- read_excel("salidas_v21/informes/revision_completa_v21c.xlsx", sheet = "revision")
excl2 <- d[!is.na(d$excluir) & d$excluir == 1, ]
cat("=== Paso 2: exclusion en revision manual (no proponen mejora) ===\n")
cat("Total excluido (paso 2):", nrow(excl2), "\n\n")

cat("=== Resumen 1092 ->", 1092 - sum(excluida_paso1) - nrow(excl2), "===\n")
cat(sprintf("Excluidas paso 1: %d (vacio_semantico=%d, solo_puntuacion=%d, ruido_teclado=%d)\n",
            sum(excluida_paso1),
            sum(motivo == "vacio_semantico", na.rm = TRUE),
            sum(motivo == "solo_puntuacion", na.rm = TRUE),
            sum(motivo == "ruido_teclado", na.rm = TRUE)))
cat(sprintf("Excluidas paso 2: %d\n", nrow(excl2)))
cat(sprintf("Total excluidas: %d\n", sum(excluida_paso1) + nrow(excl2)))
cat(sprintf("Validas finales: %d\n", 1092 - sum(excluida_paso1) - nrow(excl2)))
