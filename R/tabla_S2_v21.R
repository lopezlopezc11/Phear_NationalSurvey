# =====================================================================
# Supplementary Table S2 v21 - Frequency of airway training updates and
# type of airway training received (physicians, nurses and EMTs)
#
# No existe ningun script en el repo que genere esta tabla (confirmado:
# ninguna columna FREC_ACTUALIZ_* ni TIPO_FORM_* se usa en ningun .R).
# Se crea aqui siguiendo el patron y el formato de R/tabla3_v21.R: celdas
# "n (%) [IC95% Wilson]" sin correccion de continuidad, mismo redondeo por
# extremo (>=10 sin decimales, <10 con un decimal), Arial 10pt, titulo en
# negrita, notas en superindice sin corchetes, filas compactas, A4 horizontal.
#
# A diferencia de las otras tablas v21 (medicos+enfermeras, n=905), esta
# usa las 1092 respuestas completas, con 4 columnas: Total, Physician,
# Nurse, EMT.
#
# Bloque 1 "Frequency of airway training updates": orden fijo pedido (no
# por magnitud). Nota [a]: aunque la pregunta deberia haber sido de
# respuesta unica (asi lo advierte la hoja "Leyenda variables" del Excel:
# "multiple choice (aunque deberia haber sido single)"), la plataforma
# permitio mas de una seleccion; por eso la suma de categorias es 1105,
# no 1092 (13 respondentes marcaron 2 categorias).
#
# Bloque 2 "Type of airway training received": orden de mayor a menor en
# Total, verificado contra los datos antes de escribir el script (895,
# 681, 497, 456, 349, 260, 11 de 1092). Nota [b]: respuesta multiple
# genuina (asi consta en la Leyenda variables), por eso no se exige que
# sume 100%.
#
# REQUIERE en el entorno el objeto `datos_s2` (las 1092 respuestas, con
# columna CAT = Physician/Nurse/EMT).
# PRODUCE: salidas_v21/tablas/SupplementaryTable_S2_v21.docx (unico fichero).
# =====================================================================

suppressMessages({
  library(dplyr); library(flextable); library(officer)
})

if (!exists("datos_s2")) {
  stop("No encuentro `datos_s2` (las 1092 respuestas, con columna CAT).")
}

DIR_OUT <- "salidas_v21/tablas"
if (!dir.exists(DIR_OUT)) dir.create(DIR_OUT, recursive = TRUE)

B <- datos_s2   # las 1092 respuestas completas

# ---- IC de Wilson, formato "n (%) [low-high]" ----
# Igual que en tabla3_v21.R: sin correccion de continuidad; redondeo por
# extremo (>=10 -> 0 decimales; <10 -> 1 decimal), cada extremo por
# separado.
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

# ---- fila dicotomica, 4 columnas (Total/Physician/Nurse/EMT) ----
fila <- function(var, success, etiqueta) {
  one <- function(d) {
    v <- d[[var]]
    v <- v[!is.na(v)]
    wilson_fmt(sum(v %in% success), length(v))
  }
  data.frame(Variable  = etiqueta,
             Total     = one(B),
             Physician = one(B[B$CAT == "Physician", ]),
             Nurse     = one(B[B$CAT == "Nurse", ]),
             EMT       = one(B[B$CAT == "EMT", ]),
             stringsAsFactors = FALSE)
}

blk <- function(txt) data.frame(Variable = txt, Total = "", Physician = "",
                                Nurse = "", EMT = "", stringsAsFactors = FALSE)

blq_frec <- bind_rows(
  blk("Frequency of airway training updates [a]"),
  fila("FREC_ACTUALIZ_<5",    "Yes", "At intervals of less than 5 years"),
  fila("FREC_ACTUALIZ_C/5",   "Yes", "Every 5 years"),
  fila("FREC_ACTUALIZ_>5",    "Yes", "More than 5 years between updates"),
  fila("FREC_ACTUALIZ_SIN",   "Yes", "No defined frequency"),
  fila("FREC_ACTUALIZ_NUNCA", "Yes", "Never received training"))

# Orden de mayor a menor en Total, verificado contra los datos:
# SVA/TRAUMA 895 > HABILTEC 681 > SIMUL 497 > VOL 456 > OBLIG 349 >
# UNIV/ESPEC 260 > NO 11 (de 1092).
blq_tipo <- bind_rows(
  blk("Type of airway training received [b]"),
  fila("TIPO_FORM_SVA/TRAUMA",   "Yes", "Workshops within ALS or trauma courses"),
  fila("TIPO_FORM_HABILTEC",     "Yes", "Specific airway technical-skills course"),
  fila("TIPO_FORM_SIMUL",        "Yes", "Clinical simulation"),
  fila("TIPO_FORM_VOL",          "Yes", "Voluntary in-service training (EMS)"),
  fila("TIPO_FORM_OBLIG",        "Yes", "Mandatory in-service training (EMS)"),
  fila("TIPO_FORM_UNIV/ESPEC",   "Yes", "University or specialty training"),
  fila("TIPO_FORM_NO",           "Yes", "No training received"))

filas <- bind_rows(blq_frec, blq_tipo)

# ---------- exportar a Word (formato de tabla3_v21.R: BMC, A4 vertical) ----------
FONT_BODY <- 10

bloques <- which(filas$Total == "")
fila_a <- bloques[1]   # "Frequency of airway training updates"
fila_b <- bloques[2]   # "Type of airway training received"

# v21: ancho de tabla = ancho util de la pagina (A4 horizontal, margenes
# .6in), para que ocupe todo el ancho y quede alineada con el titulo y las
# notas (que ya arrancan en el margen izquierdo de la pagina).
PAG_ANCHO  <- 11.69; PAG_MARGEN <- .6
UTIL       <- PAG_ANCHO - 2 * PAG_MARGEN
W_LAB      <- 4.0
W_COL      <- (UTIL - W_LAB) / 4

ft <- flextable(filas) |>
  set_header_labels(Variable = "Variable", Total = "Total (N=1092)",
                    Physician = "Physician (n=572)", Nurse = "Nurse (n=333)",
                    EMT = "EMT (n=187)") |>
  bold(i = bloques, j = 1, part = "body") |>
  bold(part = "header") |>
  font(fontname = "Arial", part = "all") |>
  fontsize(size = FONT_BODY, part = "all") |>
  align(j = 2:5, align = "center", part = "all") |>
  border_remove() |>
  hline_top(part = "header", border = fp_border(color = "black", width = 1.2)) |>
  hline_bottom(part = "header", border = fp_border(color = "black", width = 0.6)) |>
  hline_bottom(part = "body", border = fp_border(color = "black", width = 1.2)) |>
  padding(padding.top = 1, padding.bottom = 1, part = "all") |>
  line_spacing(space = 1, part = "all") |>
  flextable::compose(i = fila_a, j = "Variable",
          value = as_paragraph("Frequency of airway training updates ", as_sup("a"))) |>
  flextable::compose(i = fila_b, j = "Variable",
          value = as_paragraph("Type of airway training received ", as_sup("b"))) |>
  width(j = "Variable", width = W_LAB) |>
  width(j = c("Total", "Physician", "Nurse", "EMT"), width = W_COL)

arial <- function(size, bold = FALSE, sup = FALSE)
  fp_text(font.family = "Arial", font.size = size, bold = bold,
          vertical.align = if (sup) "superscript" else "baseline")

titulo_txt <- paste0("Supplementary Table S2. Training in prehospital ",
                     "emergency airway management, by professional category (n = 1092).")
nt_txt  <- paste0("Data are n (%) with 95% confidence intervals (Wilson method). ",
                  "ALS, advanced life support; EMS, emergency medical services; ",
                  "EMT, emergency medical technician.")
na_txt  <- paste0(" This item was inadvertently configured as multiple choice; ",
                  "13 respondents (1.2%) selected more than one option, so ",
                  "percentages sum to slightly more than 100%.")
nb_txt  <- " Multiple responses permitted; percentages do not sum to 100%."

doc <- read_docx()
doc <- body_set_default_section(doc, prop_section(
  page_size = page_size(orient = "landscape", width = 11.69, height = 8.27),
  page_margins = page_mar(top = .7, bottom = .7, left = .6, right = .6)))
doc <- doc |>
  body_add_fpar(fpar(ftext(titulo_txt, arial(10, bold = TRUE)))) |>
  body_add_flextable(ft) |>
  body_add_fpar(fpar(ftext(nt_txt, arial(FONT_BODY)))) |>
  body_add_fpar(fpar(ftext("a", arial(FONT_BODY, sup = TRUE)), ftext(na_txt, arial(FONT_BODY)))) |>
  body_add_fpar(fpar(ftext("b", arial(FONT_BODY, sup = TRUE)), ftext(nb_txt, arial(FONT_BODY))))
print(doc, target = file.path(DIR_OUT, "SupplementaryTable_S2_v21.docx"))

cat("OK ->", file.path(DIR_OUT, "SupplementaryTable_S2_v21.docx"), "\n")
cat("\n== Filas de la tabla ==\n")
print(filas, row.names = FALSE)
