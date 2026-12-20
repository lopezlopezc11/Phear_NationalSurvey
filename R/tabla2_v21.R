# =====================================================================
# Tabla 2 v21 - Practica real de manejo de via aerea (PEAM)
# Copia de R/tabla2_v2.R (no se modifica el original). Tabla reproducible
# con IC de Wilson por celda y denominadores correctos (excluye "Not
# applicable to role" en farmacos y dispositivos).
#
# v21, cambios respecto a tabla2_v2.R:
#   1) "EAM" -> "PEAM" en el titulo, la primera variable y la nota de
#      abreviaturas.
#   2) Fila nueva en facilitadores: "Apnoeic oxygenation" (USO_OXIG_APN).
#   3) Ortografia britanica: "Verbalised plan", "BURP manoeuvre".
#   4) Nota propia para Cormack-Lehane (antes iba suelta en la nota
#      general).
#   5) Nota de farmacos con los denominadores reales verificados.
#   6) Nota de FPS con los n validos verificados.
#   7) IC de Wilson sin correccion de continuidad; redondeo por extremo
#      igual que en la Tabla 3 (>=10 sin decimales, <10 con un decimal).
#   8) Formato de exportacion copiado de tabla3_v21.R: Arial 10pt en
#      tabla/titulo/notas, titulo en negrita, padding y espaciado
#      apretados, llamadas de nota en superindice sin corchetes, A4
#      vertical.
#   9) "Once/month" se muestra como "Once per month".
#  10) La tabla se divide en DOS salidas, sin tocar ninguna cifra:
#        - Table2_v21.docx: sin los bloques "Difficult-airway assessment"
#          ni "Preoxygenation strategy" (y sin la nota de Cormack-Lehane,
#          que solo tenia sentido con esa fila).
#        - SupplementaryTable_S5_v21.docx: solo esos dos bloques, con su
#          propia numeracion de notas (a, b) y su propia nota general.
#
# Requiere: 'datos_t2' (medicos + enfermeras, n=905).
# PRODUCE: salidas_v21/tablas/tabla2_v21.csv (filas de Table2_v21.docx),
#          salidas_v21/tablas/Table2_v21.docx,
#          salidas_v21/tablas/SupplementaryTable_S5_v21.docx.
# =====================================================================

suppressMessages({
  library(dplyr); library(flextable); library(officer)
})

B <- datos_t2   # medicos + enfermeras, n = 905

# ---- IC de Wilson, formato "n (%) [low-high]" ----
# v21: sin correccion de continuidad (igual que antes); redondeo por extremo
# igual que en la Tabla 3 -> >=10 sin decimales, <10 con un decimal (cada
# extremo por separado, no los dos juntos).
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
#  na_col     : columna "no aplica" separada (p.ej. SEDAN_NO_ROL); NULL si no hay
#  drop_level : nivel a excluir dentro de la propia variable (dispositivos); NULL si no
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

nivel <- function(var, lv, etiqueta) fila(var, lv, etiqueta)

blk <- function(txt) data.frame(Variable = txt, Overall = "",
                                Physician = "", Nurse = "", stringsAsFactors = FALSE)

# ---- bloques por separado (mismas llamadas fila()/nivel() que antes; solo
# se reorganizan en objetos con nombre para poder repartirlos entre las dos
# salidas sin tocar ninguna cifra) ----

blq_freq <- bind_rows(
  blk("PEAM frequency"),
  nivel("FRECUENCIA_MAVA", "Never",               "Never"),
  nivel("FRECUENCIA_MAVA", "Several times/year",  "Several times/year"),
  nivel("FRECUENCIA_MAVA", "Once/month",          "Once per month"),
  nivel("FRECUENCIA_MAVA", "Several times/month", "Several times/month"),
  nivel("FRECUENCIA_MAVA", "Several times/week",  "Several times/week"))

blq_equip <- bind_rows(
  blk("Equipment availability [a]"),
  fila("DISPO_VL",         "Yes", "Videolaryngoscope"),
  fila("DISPO_CAPNO_ONDA", "Yes", "Waveform capnography"),
  fila("DISPO_FROVA",      "Yes", "Bougie"),
  fila("DISPO_CRICO",      "Yes", "Cricothyroidotomy kit"),
  fila("DISPO_ML",         "Yes", "Supraglottic airway device"))

# v21: la etiqueta de Cormack-Lehane lleva [e] en el contexto de Table2_v21
# (quinta nota de esa tabla); en SupplementaryTable_S5_v21 se renumera a
# [b] mas abajo, porque alli es la segunda nota.
blq_escalas <- bind_rows(
  blk("Difficult-airway assessment [a]"),
  fila("ESCALA_CL",      "Yes", "Cormack–Lehane [e]"),
  fila("ESCALA_LEMON",   "Yes", "LEMON"),
  fila("ESCALA_332",     "Yes", "3-3-2 rule"),
  fila("ESCALA_HEAVEN",  "Yes", "HEAVEN"),
  fila("ESCALA_MACOCHA", "Yes", "MACOCHA"),
  fila("ESCALA_ ADAPTO", "Yes", "Adapted/self-developed"),
  fila("ESCALA_Otras",   "Yes", "Other"),
  fila("ESCALA_Ninguna", "Yes", "None"))

blq_preox <- bind_rows(
  blk("Preoxygenation strategy [a]"),
  fila("PREOX_BAV",      "Yes", "Bag-valve-mask with oxygen"),
  fila("PREOX_MASC",     "Yes", "Venturi or reservoir mask"),
  fila("PREOX_VMNI",     "Yes", "Non-invasive ventilation"),
  fila("PREOX_OXAPN",    "Yes", "Apnoeic oxygenation (as preoxygenation strategy)"),
  fila("PREOX_ONAF",     "Yes", "High-flow nasal oxygen"),
  fila("PREOX_ISRETARD", "Yes", "Delayed sequence intubation"),
  fila("PREOX_DEPENDE",  "Yes", "Depends on clinical context"))

blq_facilit <- bind_rows(
  blk("Strategies reported to facilitate first-pass success [a]"),
  fila("USO_PLANI_TEAM",  "Yes", "Team planning"),
  fila("USO_VERBAL_PLAN", "Yes", "Verbalised plan"),
  fila("USO_BURP",        "Yes", "BURP manoeuvre"),
  fila("USO_VL",          "Yes", "Videolaryngoscope use"),
  fila("USO_FROVA",       "Yes", "Bougie use"),
  fila("USO_RAMPA",       "Yes", "Ramped position"),
  fila("USO_OXIG_APN",    "Yes", "Apnoeic oxygenation"))

blq_sedan <- bind_rows(
  blk("Sedative agents [a][b]"),
  fila("SEDAN_MIDA",  "Yes", "Midazolam",  na_col = "SEDAN_NO_ROL"),
  fila("SEDAN_ETOM",  "Yes", "Etomidate",  na_col = "SEDAN_NO_ROL"),
  fila("SEDAN_KETA",  "Yes", "Ketamine",   na_col = "SEDAN_NO_ROL"),
  fila("SEDAN_PROPO", "Yes", "Propofol",   na_col = "SEDAN_NO_ROL"))

blq_rm <- bind_rows(
  blk("Neuromuscular blocking agents [a][b]"),
  fila("RM_ROCU", "Yes", "Rocuronium",    na_col = "RM_NO_ROL"),
  fila("RM_SUXA", "Yes", "Suxamethonium", na_col = "RM_NO_ROL"),
  fila("RM_CIS",  "Yes", "Cisatracurium", na_col = "RM_NO_ROL"))

blq_pcr <- bind_rows(
  blk("First-choice device: cardiac arrest [c]"),
  fila("PCR_1ºDISPO", "Orotracheal intubation",
       "Orotracheal intubation",     drop_level = "Not applicable to role"),
  fila("PCR_1ºDISPO", "Supraglottic airway device",
       "Supraglottic airway device", drop_level = "Not applicable to role"))

blq_critic <- bind_rows(
  blk("First-choice device: critically ill [c]"),
  fila("CRITIC_1ºDISPO", "Orotracheal intubation",
       "Orotracheal intubation",     drop_level = "Not applicable to role"),
  fila("CRITIC_1ºDISPO", "Supraglottic airway device",
       "Supraglottic airway device", drop_level = "Not applicable to role"))

# ---- FPS: media (SD) ----
fps <- function() {
  f <- function(d){ x <- d$FPS[!is.na(d$FPS)]; sprintf("%.1f (%.1f)", mean(x), sd(x)) }
  data.frame(Variable = "First-pass success, mean (SD), % [d]",
             Overall = f(B), Physician = f(B[B$CAT == "Physician", ]),
             Nurse = f(B[B$CAT == "Nurse", ]), stringsAsFactors = FALSE)
}
blq_fps <- fps()

# ---- reparto entre las dos salidas, sin tocar ninguna cifra ----
filas_t2 <- bind_rows(blq_freq, blq_equip, blq_facilit, blq_sedan, blq_rm,
                      blq_pcr, blq_critic, blq_fps)

blq_escalas_s5 <- blq_escalas
blq_escalas_s5$Variable <- gsub("\\[e\\]", "[b]", blq_escalas_s5$Variable, fixed = FALSE)
filas_s5 <- bind_rows(blq_escalas_s5, blq_preox)

DIR_OUT <- "salidas_v21/tablas"
if (!dir.exists(DIR_OUT)) dir.create(DIR_OUT, recursive = TRUE)
write.csv(filas_t2, file.path(DIR_OUT, "tabla2_v21.csv"), row.names = FALSE)

# ---------- exportar a Word (formato BMC, A4 vertical, una pagina) ----------
# v21: copiado del bloque de exportacion de tabla3_v21.R (Arial 10pt en
# tabla/titulo/notas, titulo en negrita, padding y espaciado de parrafo
# apretados, llamadas de nota en superindice sin corchetes, A4 vertical),
# generalizado en una funcion para no duplicarlo entre las dos salidas.
FONT_BODY <- 10

arial <- function(size, bold = FALSE, sup = FALSE)
  fp_text(font.family = "Arial", font.size = size, bold = bold,
          vertical.align = if (sup) "superscript" else "baseline")

# Convierte cada "[x]" al final de una etiqueta en superindice sin corchetes,
# tanto si la fila es un titulo de bloque como si es una fila de datos.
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

exportar_tabla <- function(filas, titulo_txt, nota_general_txt, notas_letra, archivo,
                           w_lab = 6, w_col = 3.8) {
  bloques <- which(filas$Overall == "")
  ft <- componer_superindices(flextable(filas), filas) |>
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
    line_spacing(space = 1, part = "all")
  # v21: filas de titulo de bloque fusionadas en las 4 columnas, alineadas
  # a la izquierda; anchos fijos (w_lab/w_col, en cm). Por defecto 6cm +
  # 3x3.8cm = 17.4cm, el ancho original. Comprobado contra el texto real
  # de las 4 tablas (max 19 caracteres en una celda de datos, p.ej.
  # "107 (10.4) [8.7-12]"): a 10pt Arial caben de sobra en 3.8cm, y de
  # sobra tambien en cualquier w_col menor usado para ajustar el ancho
  # total (ver llamada a Table2 mas abajo: 9300 twips).
  for (fb in bloques) ft <- merge_at(ft, i = fb, j = 1:ncol(filas), part = "body")
  ft <- align(ft, i = bloques, j = 1, align = "left", part = "body") |>
    width(j = 1, width = w_lab, unit = "cm") |>
    width(j = 2:4, width = w_col, unit = "cm")

  doc <- read_docx()
  doc <- body_set_default_section(doc, prop_section(
    page_size = page_size(orient = "portrait", width = 8.27, height = 11.69),
    page_margins = page_mar(top = .8, bottom = .8, left = .7, right = .7)))
  doc <- doc |>
    body_add_fpar(fpar(ftext(titulo_txt, arial(10, bold = TRUE)))) |>
    body_add_flextable(ft) |>
    body_add_fpar(fpar(ftext(nota_general_txt, arial(FONT_BODY))))
  for (lt in names(notas_letra)) {
    doc <- body_add_fpar(doc, fpar(
      ftext(lt, arial(FONT_BODY, sup = TRUE)),
      ftext(paste0(" ", notas_letra[[lt]]), arial(FONT_BODY))))
  }
  print(doc, target = archivo)
  cat("OK ->", archivo, "\n")
}

# ---- (1) Table2_v21.docx: sin escalas ni preoxigenacion, notas a,b,c,d ----
nt_t2 <- "Data are n (%) [95% Wilson confidence interval] unless otherwise stated. Emergency medical technicians (n=187) are not shown, as these procedures fall outside their defined scope of practice in Spain. BURP, backward-upward-rightward pressure; PEAM, prehospital emergency airway management; SD, standard deviation."

# v21: denominadores de la nota "b" calculados desde los datos (antes
# iban escritos como texto fijo: "sedatives n = 833: physicians 569,
# nurses 264; ... n = 832: physicians 565, nurses 267").
denom_rol <- function(na_col) {
  d <- B[!(B[[na_col]] %in% "Yes"), ]
  c(n = nrow(d), physician = sum(d$CAT == "Physician"), nurse = sum(d$CAT == "Nurse"))
}
d_sedan <- denom_rol("SEDAN_NO_ROL")
d_rm    <- denom_rol("RM_NO_ROL")

# v21: denominadores de la nota "c" (dispositivo de primera eleccion),
# calculados desde los datos con el mismo formato que la nota "b".
denom_dispo <- function(var) {
  d <- B[!is.na(B[[var]]) & B[[var]] != "Not applicable to role", ]
  c(n = nrow(d), physician = sum(d$CAT == "Physician"), nurse = sum(d$CAT == "Nurse"))
}
d_pcr    <- denom_dispo("PCR_1ºDISPO")
d_critic <- denom_dispo("CRITIC_1ºDISPO")

notas_t2 <- c(
  a = "Multiple responses permitted; percentages do not sum to 100%.",
  b = sprintf(paste0("For pharmacological agents, percentages exclude respondents answering ",
             "“not applicable to role” (sedatives n=%d: physicians %d, ",
             "nurses %d; neuromuscular blocking agents n=%d: physicians %d, nurses %d)."),
             d_sedan["n"], d_sedan["physician"], d_sedan["nurse"],
             d_rm["n"], d_rm["physician"], d_rm["nurse"]),
  c = sprintf(paste0("Percentages exclude respondents answering “not applicable to role”; ",
             "the residual “other” category is not shown (first-choice device, cardiac ",
             "arrest n=%d: physicians %d, nurses %d; critically ill n=%d: physicians %d, nurses %d)."),
             d_pcr["n"], d_pcr["physician"], d_pcr["nurse"],
             d_critic["n"], d_critic["physician"], d_critic["nurse"]),
  d = "Self-estimated percentage of first-attempt intubation success (0–100); valid responses n=864 (physicians 564, nurses 300)."
)
exportar_tabla(
  filas_t2,
  "Table 2. Reported real-world prehospital emergency airway management (PEAM) practice (physicians and nurses).",
  nt_t2, notas_t2, file.path(DIR_OUT, "Table2_v21.docx"),
  w_lab = 5.657, w_col = 3.583)   # v21: ancho total ajustado a 9300 twips

# ---- (2) SupplementaryTable_S5_v21.docx: solo escalas + preoxigenacion ----
nt_s5 <- paste0(
  "Data are n (%) [95% Wilson confidence interval]. HEAVEN, Hypoxaemia, ",
  "Extremes of size, Anatomic challenges, Vomit/blood/fluid, Exsanguination, ",
  "Neck mobility; LEMON, Look externally, Evaluate 3-3-2, Mallampati, ",
  "Obstruction, Neck mobility; MACOCHA, Mallampati, Apnoea syndrome, Cervical ",
  "spine limitation, Opening of mouth, Coma, Hypoxaemia, Anaesthetist non-trained.")
notas_s5 <- c(
  a = "Multiple responses permitted; percentages do not sum to 100%.",
  b = "The Cormack–Lehane classification is a laryngoscopic grading scale rather than a pre-intubation predictor."
)
exportar_tabla(
  filas_s5,
  "Supplementary Table S5. Difficult-airway assessment tools and preoxygenation strategies reported by physicians and nurses (n=905).",
  nt_s5, notas_s5, file.path(DIR_OUT, "SupplementaryTable_S5_v21.docx"))

cat("\n== Filas de Table2_v21 (comprobacion) ==\n")
print(filas_t2[grepl("Midazolam|Rocuronium|Orotracheal", filas_t2$Variable), ],
      row.names = FALSE)
cat("\n== Filas de SupplementaryTable_S5_v21 (comprobacion) ==\n")
print(filas_s5[grepl("Cormack|HEAVEN|Apnoeic", filas_s5$Variable), ], row.names = FALSE)
