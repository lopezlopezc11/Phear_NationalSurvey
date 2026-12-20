# =====================================================================
# Table 1 v21 - Sociodemographic and professional characteristics
#
# No existe en el repo ningun script que genere la Tabla 1 en formato
# "n (%) [IC95% Wilson]" (confirmado: solo hay un borrador `tabla1` con
# gtsummary en NationalSurvey_Analisis.R, seccion 10, con add_ci() y otro
# formato). Se crea aqui siguiendo el patron de R/tabla3_v21.R: Arial
# 10pt, titulo en negrita, notas en superindice sin corchetes, filas
# compactas, A4 vertical, IC de Wilson sin correccion de continuidad y el
# mismo redondeo por extremo (>=10 sin decimales, <10 con un decimal).
#
# Contenido verificado contra la Tabla 1 publicada en
# ../SJTREM/Manuscript_SJTREM_v20.docx antes de escribir este script
# (mismas cifras: sexo 495/591/6 (Overall); edad 46.9 (9.8); experiencia
# 19 (8-25); unidad y ambito de trabajo, mismo orden y mismas cifras).
# Usa las 1092 respuestas completas, 4 columnas: Overall, Physician,
# Nurse, EMT.
#
# REQUIERE en el entorno el objeto `datos_t1` (las 1092 respuestas, con
# columna CAT = Physician/Nurse/EMT).
# PRODUCE: salidas_v21/tablas/Table1_v21.docx (unico fichero).
# =====================================================================

suppressMessages({
  library(dplyr); library(flextable); library(officer)
})

if (!exists("datos_t1")) {
  stop("No encuentro `datos_t1` (las 1092 respuestas, con columna CAT).")
}

DIR_OUT <- "salidas_v21/tablas"
if (!dir.exists(DIR_OUT)) dir.create(DIR_OUT, recursive = TRUE)

B <- datos_t1   # las 1092 respuestas completas

# v21 fix: el Excel crudo trae la variable de sexo como `GENERO`, en
# espanol ("Femenino"/"Masculino"/"Otro"/"Prefiero no contestar"); nunca
# hay una columna `SEXO` en los datos. Las filas de mas abajo (fila("SEXO",
# ...)) llevan asi desde que se escribio este script, pero solo producian
# las cifras correctas cuando `datos_t1` se preparaba a mano en una sesion
# interactiva que ya incluia este recode (nunca quedo en ningun script).
# Al reconstruir `datos_t1` de forma reproducible (directamente desde
# NationalSurvey_Analisis.R, sin ese paso manual) la columna `SEXO` no
# existia, y toda la fila salia "-" -- confirmado: `datos_t1$SEXO` era
# NULL. "Otro" y "Prefiero no contestar" se agrupan en una sola categoria,
# igual que ya hacia la tercera fila ("Other / prefer not to answer");
# verificado que 2 + 4 = 6, igual que en el comentario de cabecera.
B$SEXO <- dplyr::recode(B$GENERO,
  "Femenino"              = "Female",
  "Masculino"             = "Male",
  "Otro"                  = "Other / prefer not to answer",
  "Prefiero no contestar" = "Other / prefer not to answer")

# ---- IC de Wilson, formato "n (%) [low-high]" ----
# Igual que en tabla3_v21.R: sin correccion de continuidad; redondeo por
# extremo (>=10 -> 0 decimales; <10 -> 1 decimal).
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

# ---- fila dicotomica/categorica, 4 columnas (Overall/Physician/Nurse/EMT) ----
fila <- function(var, success, etiqueta) {
  one <- function(d) {
    v <- d[[var]]
    v <- v[!is.na(v)]
    wilson_fmt(sum(v %in% success), length(v))
  }
  data.frame(Variable  = etiqueta,
             Overall   = one(B),
             Physician = one(B[B$CAT == "Physician", ]),
             Nurse     = one(B[B$CAT == "Nurse", ]),
             EMT       = one(B[B$CAT == "EMT", ]),
             stringsAsFactors = FALSE)
}

blk <- function(txt) data.frame(Variable = txt, Overall = "", Physician = "",
                                Nurse = "", EMT = "", stringsAsFactors = FALSE)

# ---- filas continuas: media (DE) y mediana (RIC) ----
cont_media <- function(var, etiqueta) {
  f <- function(d) { x <- d[[var]][!is.na(d[[var]])]; sprintf("%.1f (%.1f)", mean(x), sd(x)) }
  data.frame(Variable = etiqueta, Overall = f(B), Physician = f(B[B$CAT == "Physician", ]),
             Nurse = f(B[B$CAT == "Nurse", ]), EMT = f(B[B$CAT == "EMT", ]),
             stringsAsFactors = FALSE)
}
cont_mediana <- function(var, etiqueta) {
  f <- function(d) {
    x <- d[[var]][!is.na(d[[var]])]
    q <- quantile(x, c(.25, .75))
    sprintf("%.0f (%.0f–%.0f)", median(x), q[1], q[2])
  }
  data.frame(Variable = etiqueta, Overall = f(B), Physician = f(B[B$CAT == "Physician", ]),
             Nurse = f(B[B$CAT == "Nurse", ]), EMT = f(B[B$CAT == "EMT", ]),
             stringsAsFactors = FALSE)
}

filas <- bind_rows(
  blk("Gender"),
  fila("SEXO", "Female",                        "Female"),
  fila("SEXO", "Male",                           "Male"),
  fila("SEXO", "Other / prefer not to answer",   "Other / prefer not to answer"),

  blk("Age and experience"),
  cont_media("EDAD",        "Age, mean (SD), years"),
  cont_mediana("EXPERIENCIA", "Experience, median (IQR), years"),

  blk("Unit type [a]"),
  fila("UNIDAD_SVA",   "Yes", "ALS unit"),
  fila("UNIDAD_SVAE",  "Yes", "ALS-nursing unit"),
  fila("UNIDAD_HEMS",  "Yes", "HEMS"),
  fila("UNIDAD_SUAP",  "Yes", "Primary care emergency unit"),
  fila("UNIDAD_SVB",   "Yes", "BLS unit"),
  fila("UNIDAD_VIR",   "Yes", "Rapid intervention vehicle"),
  fila("UNIDAD_OTRO",  "Yes", "Other unit"),

  blk("Work setting [a]"),
  fila("AMBITO_URBANO", "Yes", "Urban"),
  fila("AMBITO_METROP", "Yes", "Metropolitan"),
  fila("AMBITO_RURAL",  "Yes", "Rural")
)

# ---------- exportar a Word (formato de tabla3_v21.R: BMC, A4 vertical) ----------
FONT_BODY <- 10

bloques <- which(filas$Overall == "")

# Convierte cada "[x]" al final de una etiqueta en superindice sin corchetes
# (igual que en tabla2_v21.R / tabla_S2_v21.R).
componer_superindices <- function(ft, filas) {
  for (i in seq_len(nrow(filas))) {
    txt <- filas$Variable[i]
    letras <- regmatches(txt, gregexpr("\\[[a-z]\\]", txt, perl = TRUE))[[1]]
    if (length(letras) == 0) next
    letras <- gsub("[][]", "", letras)
    base <- trimws(gsub("\\s*\\[[a-z]\\]", "", txt, perl = TRUE))
    partes <- list(paste0(base, " "))
    for (k in seq_along(letras)) {
      if (k > 1) partes <- c(partes, list(","))
      partes <- c(partes, list(as_sup(letras[k])))
    }
    ft <- flextable::compose(ft, i = i, j = "Variable", value = do.call(as_paragraph, partes))
  }
  ft
}

ft <- componer_superindices(flextable(filas), filas) |>
  set_header_labels(Variable = "Variable", Overall = "Overall (N=1092)",
                    Physician = "Physicians (n=572)", Nurse = "Nurses (n=333)",
                    EMT = "EMTs (n=187)") |>
  flextable::compose(part = "header", i = 1, j = "Overall",
          value = as_paragraph("Overall", "\n", "(N=1092)")) |>
  flextable::compose(part = "header", i = 1, j = "Physician",
          value = as_paragraph("Physicians", "\n", "(n=572) ", as_sup("b"))) |>
  flextable::compose(part = "header", i = 1, j = "Nurse",
          value = as_paragraph("Nurses", "\n", "(n=333)")) |>
  flextable::compose(part = "header", i = 1, j = "EMT",
          value = as_paragraph("EMTs", "\n", "(n=187)")) |>
  bold(i = bloques, j = 1, part = "body") |>
  bold(part = "header") |>
  font(fontname = "Arial", part = "all") |>
  fontsize(size = FONT_BODY, part = "all") |>
  align(j = 2:5, align = "center", part = "all") |>
  border_remove() |>
  hline_top(part = "header", border = fp_border(color = "black", width = 1.2)) |>
  hline_bottom(part = "header", border = fp_border(color = "black", width = 0.6)) |>
  hline_bottom(part = "body", border = fp_border(color = "black", width = 1.2)) |>
  padding(padding.top = 1, padding.bottom = 1,
         padding.left = 2, padding.right = 2, part = "all") |>
  line_spacing(space = 1, part = "all")

# v21: anchos fijos a mano (sin autofit()), para que ninguna celda de
# datos se parta en dos lineas: 2320 twips la columna de etiqueta + 4 x
# 1745 twips las columnas de datos = 9300 twips (ancho util del
# manuscrito, A4 con margenes de 2.5cm). El relleno lateral por defecto
# de flextable (5pt) dejaba solo 1505 twips utiles en una columna de
# 1705 -- se reduce a 2pt por lado (arriba, padding(part="all")) para
# que los 1745 twips de columna sean suficientes. La n de cada cabecera
# de columna de datos sigue en una segunda linea (flextable::compose(..., "\n",
# ...) mas arriba) para que quepa en el ancho mas estrecho.
ft <- width(ft, j = 1, width = 2320 / 1440) |>
  width(j = 2:5, width = 1745 / 1440)

arial <- function(size, bold = FALSE, sup = FALSE)
  fp_text(font.family = "Arial", font.size = size, bold = bold,
          vertical.align = if (sup) "superscript" else "baseline")

titulo_txt <- "Table 1. Sociodemographic and professional characteristics of survey respondents (n = 1092)."
nt_txt  <- paste0("Data are n (%) [95% Wilson confidence interval] unless otherwise stated. ",
                  "ALS, advanced life support; BLS, basic life support; EMT, emergency medical ",
                  "technician; HEMS, helicopter emergency medical service; IQR, interquartile ",
                  "range; SD, standard deviation.")
na_txt  <- " Multiple responses permitted; percentages do not sum to 100%."
# v21: nota [b], calculada contra los datos (especialidad medica, solo
# medicos, n=572); verificado que las 7 categorias suman 572.
nb_txt  <- paste0(
  " Medical speciality (physicians only, n = 572): Family and Community ",
  "Medicine, 314 (54.9%) [51–59]; Emergency Medicine, 208 (36.4%) [33–40]; ",
  "Critical Care Medicine, 14 (2.4%) [1.5–4.1]; Anaesthesiology, 10 (1.7%) ",
  "[1.0–3.2]; Internal Medicine, 6 (1.0%) [0.5–2.3]; Other, 13 (2.3%) ",
  "[1.3–3.8]; None, 7 (1.2%) [0.6–2.5].")
nf_txt  <- paste0(" Distribution by territorial unit is shown in Additional ",
                  "file 6 (physicians and nurses) and Additional file 2 (physicians).")

doc <- read_docx()
doc <- body_set_default_section(doc, prop_section(
  page_size = page_size(orient = "portrait", width = 8.27, height = 11.69),
  page_margins = page_mar(top = .8, bottom = .8, left = .7, right = .7)))
doc <- doc |>
  body_add_fpar(fpar(ftext(titulo_txt, arial(10, bold = TRUE)))) |>
  body_add_flextable(ft) |>
  body_add_fpar(fpar(ftext(nt_txt, arial(FONT_BODY)))) |>
  body_add_fpar(fpar(ftext("a", arial(FONT_BODY, sup = TRUE)), ftext(na_txt, arial(FONT_BODY)))) |>
  body_add_fpar(fpar(ftext("b", arial(FONT_BODY, sup = TRUE)), ftext(nb_txt, arial(FONT_BODY)))) |>
  body_add_fpar(fpar(ftext(nf_txt, arial(FONT_BODY))))
print(doc, target = file.path(DIR_OUT, "Table1_v21.docx"))

cat("OK ->", file.path(DIR_OUT, "Table1_v21.docx"), "\n")
cat("\n== Filas de la tabla ==\n")
print(filas, row.names = FALSE)
