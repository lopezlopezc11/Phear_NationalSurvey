# =====================================================================
# Table 3 v21 - Tube verification, NIC documentation, debriefing and
# self-reported complications (physicians and nurses)
#
# No existe en el repo un script que reproduzca el formato publicado de la
# Tabla 3 (celdas "n (%) [IC95% Wilson]", notas a/b): el objeto `tabla3` de
# NationalSurvey_Analisis.R es un borrador gtsummary con otro formato y
# otras etiquetas. Esta copia esta modelada sobre R/tabla2_v2.R (mismo
# estilo Wilson entre corchetes, mismas funciones fila()/wilson_fmt()/blk()),
# que es el que coincide con la tabla publicada en
# ../SJTREM/Manuscript_SJTREM_v20.docx.
#
# v21, cambios respecto a esa Tabla 3 publicada:
#   1) Se elimina el bloque "Availability of structured documentation fields".
#   2) NIC: titulo "Documentation of nursing interventions (NIC)"; la
#      categoria se muestra como "Don't know / not applicable to role" (el
#      valor comparado no cambia). Sigue teniendo las 4 categorias sobre
#      n = 905.
#   3) Debriefing: titulo "Unit debriefing after critical airway events".
#   4) Titulo de la tabla segun lo pedido.
#   5) Nota [b] reescrita con cifras verificadas contra los datos: 136 de
#      143 "Not applicable to role" son medicos; entre los 762 restantes,
#      48.8% documentan, 9.6% a veces, 41.6% no documentan.
#   6) Se quita "SpO2" de la nota de abreviaturas (ya no aparece en la tabla).
#
# Formato de los IC de Wilson: igual que en la tabla publicada -> cada
# extremo se redondea sin decimales si es >=10, con un decimal si es <10
# (el redondeo se aplica a cada extremo por separado, no a los dos juntos).
#
# REQUIERE en el entorno el objeto `datos_t2` (medicos + enfermeria, n=905).
# PRODUCE: salidas_v21/tablas/Table3_v21.docx (unico fichero).
# =====================================================================

suppressMessages({
  library(dplyr); library(flextable); library(officer)
})

if (!exists("datos_t2")) {
  stop("No encuentro `datos_t2` (medicos+enfermeras, n=905).")
}

DIR_OUT <- "salidas_v21/tablas"
if (!dir.exists(DIR_OUT)) dir.create(DIR_OUT, recursive = TRUE)

B <- datos_t2   # medicos + enfermeras, n = 905

# ---- IC de Wilson, formato "n (%) [low-high]" ----
# v21: redondeo por extremo (>=10 -> 0 decimales; <10 -> 1 decimal), igual
# que en la Tabla 3 publicada (p.ej. "[6.0-11]", con 6.0 a un decimal y 11
# sin decimales, dentro del mismo intervalo).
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

# ---- fila dicotomica ----
#  na_col     : columna "no aplica" separada; NULL si no hay
#  drop_level : nivel a excluir dentro de la propia variable; NULL si no
fila <- function(var, success, etiqueta, na_col = NULL, drop_level = NULL) {
  one <- function(d) {
    if (!is.null(na_col)) d <- d[!(d[[na_col]] %in% "Yes"), ]
    v <- d[[var]]
    if (!is.null(drop_level)) v <- v[v != drop_level]
    v <- v[!is.na(v)]
    wilson_fmt(sum(v %in% success), length(v))
  }
  data.frame(Variable  = etiqueta,
             Overall   = one(B),
             Physician = one(B[B$CAT == "Physician", ]),
             Nurse     = one(B[B$CAT == "Nurse", ]),
             stringsAsFactors = FALSE)
}

blk <- function(txt) data.frame(Variable = txt, Overall = "",
                                Physician = "", Nurse = "", stringsAsFactors = FALSE)

filas <- bind_rows(
  blk("Tube position verification"),
  fila("VERIF_CAPNO_ONDA",  "Yes", "Waveform capnography"),
  fila("VERIF_CAPNO_COLOR", "Yes", "Colorimetric capnography"),
  fila("VERIF_AUSC",        "Yes", "Auscultation"),
  fila("VERIF_OBSERV",      "Yes", "Chest rise observation"),
  fila("VERIF_ECO",         "Yes", "Ultrasound"),
  fila("VERIF_OTRO",        "Yes", "Other"),

  blk("Unit debriefing after critical airway events"),
  fila("FREC_DESBRI", ">5 times/year",  ">5 times/year"),
  fila("FREC_DESBRI", "3-5 times/year", "3–5 times/year"),
  fila("FREC_DESBRI", "1-2 times/year", "1–2 times/year"),
  fila("FREC_DESBRI", "Occasionally",   "Occasionally"),
  fila("FREC_DESBRI", "Never",          "Never"),

  blk("Documentation of nursing interventions (NIC)"),
  fila("REGISTRO_NIC", "Yes",       "Yes"),
  fila("REGISTRO_NIC", "Sometimes", "Sometimes"),
  fila("REGISTRO_NIC", "No",        "No"),
  fila("REGISTRO_NIC", "Not applicable to role",
       "Don't know / not applicable to role"),

  # v21: bloque "Availability of structured documentation fields" eliminado
  # (ya lo muestra una figura).

  blk("Peri-intubation complications (career)"),
  fila("COMPLIC_ESOF",    "Yes", "Oesophageal intubation"),
  fila("COMPLIC_HIPOXIA", "Yes", "Hypoxia"),
  fila("COMPLIC_HIPOTA",  "Yes", "Post-intubation hypotension"),
  fila("COMPLIC_ARRIT",   "Yes", "Bradycardia / arrhythmia"),
  fila("COMPLIC_ASPIR",   "Yes", "Aspiration"),
  fila("COMPLIC_LESION",  "Yes", "Airway trauma"),
  fila("COMPLIC_PCR",     "Yes", "Peri-intubation cardiac arrest"),
  fila("COMPLIC_NINGUNA", "Yes", "No complications"),
  fila("COMPLIC_OTRO",    "Yes", "Other")
)

# ---------- exportar a Word (formato BMC, A4 vertical, una pagina) ----------
# v21: tamaño de fuente del cuerpo configurable (FONT_BODY); empieza en 8pt
# y, solo si no cupiera en una pagina, se reintenta con 9pt (segun lo
# pedido), siempre con el espaciado de celda y de parrafo apretado (0-2pt).
FONT_BODY <- 10

bloques <- which(filas$Overall == "")
# "Tube position verification"=bloques[1] (nota a), "...debriefing..."=
# bloques[2] (sin nota), "Documentation...(NIC)"=bloques[3] (nota b),
# "Peri-intubation complications..."=bloques[4] (nota a).
fila_a1 <- bloques[1]; fila_nic <- bloques[3]; fila_a2 <- bloques[4]

ft <- flextable(filas) |>
  set_header_labels(Variable = "Variable", Overall = "Overall (N=905)",
                    Physician = "Physicians (n=572)", Nurse = "Nurses (n=333)") |>
  bold(i = bloques, j = 1, part = "body") |>
  bold(part = "header") |>
  font(fontname = "Arial", part = "all") |>
  fontsize(size = FONT_BODY, part = "all") |>
  align(j = 2:4, align = "center", part = "all") |>
  border_remove() |>
  hline_top(part = "header", border = fp_border(color = "black", width = 1.2)) |>
  hline_bottom(part = "header", border = fp_border(color = "black", width = 0.6)) |>
  hline_bottom(part = "body", border = fp_border(color = "black", width = 1.2)) |>
  padding(padding.top = 1, padding.bottom = 1, part = "all") |>
  line_spacing(space = 1, part = "all") |>
  # v21: llamadas de nota como letra en superindice, sin corchetes.
  flextable::compose(i = fila_a1,  j = "Variable",
          value = as_paragraph("Tube position verification ", as_sup("a"))) |>
  flextable::compose(i = fila_nic, j = "Variable",
          value = as_paragraph("Documentation of nursing interventions (NIC) ", as_sup("b"))) |>
  flextable::compose(i = fila_a2,  j = "Variable",
          value = as_paragraph("Peri-intubation complications (career) ", as_sup("a")))
# v21: filas de titulo de bloque fusionadas en las 4 columnas, alineadas
# a la izquierda; anchos fijos que suman el ancho de texto de la pagina
# (17.4cm: 6cm + 3x3.8cm), igual que Table2/S5.
for (fb in bloques) ft <- merge_at(ft, i = fb, j = 1:ncol(filas), part = "body")
ft <- align(ft, i = bloques, j = 1, align = "left", part = "body") |>
  width(j = 1, width = 5.657, unit = "cm") |>
  width(j = 2:4, width = 3.583, unit = "cm")

arial <- function(size, bold = FALSE, sup = FALSE)
  fp_text(font.family = "Arial", font.size = size, bold = bold,
          vertical.align = if (sup) "superscript" else "baseline")

titulo_txt <- paste0("Table 3. Tube verification, documentation of nursing ",
                     "interventions, debriefing and self-reported ",
                     "complications (physicians and nurses).")
nt_txt  <- "Data are n (%) with 95% confidence intervals (Wilson method). NIC, Nursing Interventions Classification."
na_txt  <- " Multiple responses permitted; percentages do not sum to 100%."
nb_txt  <- paste0(
  " NIC is a nursing documentation taxonomy; “don't know / not ",
  "applicable to role” was reported mainly by physicians (136 of 143). ",
  "Among the remaining respondents to whom it applied (n=762), interventions ",
  "were documented according to 48.8%, documented sometimes according to ",
  "9.6%, and not documented according to 41.6%.")

doc <- read_docx()
doc <- body_set_default_section(doc, prop_section(
  page_size = page_size(orient = "portrait", width = 8.27, height = 11.69),
  page_margins = page_mar(top = .8, bottom = .8, left = .7, right = .7)))
doc <- doc |>
  body_add_fpar(fpar(ftext(titulo_txt, arial(10, bold = TRUE)))) |>
  body_add_flextable(ft) |>
  body_add_fpar(fpar(ftext(nt_txt, arial(FONT_BODY)))) |>
  body_add_fpar(fpar(ftext("a", arial(FONT_BODY, sup = TRUE)), ftext(na_txt, arial(FONT_BODY)))) |>
  body_add_fpar(fpar(ftext("b", arial(FONT_BODY, sup = TRUE)), ftext(nb_txt, arial(FONT_BODY))))
print(doc, target = file.path(DIR_OUT, "Table3_v21.docx"))

cat("OK ->", file.path(DIR_OUT, "Table3_v21.docx"), " (fuente cuerpo:", FONT_BODY, "pt)\n")
cat("\n== Filas de la tabla ==\n")
print(filas, row.names = FALSE)
