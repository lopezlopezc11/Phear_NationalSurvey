# =====================================================================
# Construye los BMC Additional files 2, 5, 6, 7 y 8, reordenados segun
# el orden de cita en el manuscrito SJTREM.
#
# NO RECALCULA NADA: cada tabla/figura se reutiliza ejecutando el script
# original SOLO hasta el punto donde ya tiene construido su objeto
# (flextable `ft`, texto de titulo y de nota) -- sin dejar que llegue a
# escribir su .docx antiguo -- y ese mismo objeto se inserta aqui bajo el
# titulo y la ruta nuevos. Las dos tablas basadas en CSV (diccionario y
# kappa) se vuelcan tal cual, sin ninguna transformacion de los valores.
#
# Fuentes reutilizadas (sin modificar su logica):
#   AdditionalFile2 <- figuraS1_representatividad_v21.R (figura, como
#                       imagen) + tabla_S4_v21.R (tabla)
#   AdditionalFile5 <- tabla_S2_v21.R
#   AdditionalFile6 <- tabla_S3_v21.R (ya parametrizado: TITULO_PREFIJO_S3
#                       / ARCHIVO_SALIDA_S3; se le deja escribir su propio
#                       .docx y luego se mueve a salidas_v21/adicionales/)
#   AdditionalFile7 <- informes/diccionario_v21.csv (Table A) +
#                       informes/kappa_v21.csv (Table B) +
#                       tabla_S6_revision_manual_v21.R (Table C)
#   AdditionalFile8 <- tabla2_v21.R, bloque S5 (reutiliza su propia
#                       funcion exportar_tabla(), ya parametrizada)
#
# Escribe (solo si se ejecuta este script):
#   salidas_v21/adicionales/AdditionalFile2.docx
#   salidas_v21/adicionales/AdditionalFile5.docx
#   salidas_v21/adicionales/AdditionalFile7.docx
#   salidas_v21/adicionales/AdditionalFile8.docx
#   salidas_v21/tablas/AdditionalFile6.docx (se mueve despues, fuera de
#     este script, a salidas_v21/adicionales/AdditionalFile6.docx)
# =====================================================================

suppressMessages({
  library(dplyr); library(flextable); library(officer); library(ggplot2)
})

DIR_ADIC <- "salidas_v21/adicionales"
if (!dir.exists(DIR_ADIC)) dir.create(DIR_ADIC, recursive = TRUE)

arial_doc <- function(size, bold = FALSE, italic = FALSE, sup = FALSE)
  fp_text(font.family = "Arial", font.size = size, bold = bold, italic = italic,
          vertical.align = if (sup) "superscript" else "baseline")
par_izq <- fp_par(text.align = "left", padding = 0)

# ---- Prerequisitos minimos ----
# v21 (repositorio publico): en el repositorio original estos objetos se
# obtenian ejecutando un extracto de NationalSurvey_Analisis.R, que no se
# distribuye aqui. En este repositorio los crea 00_preparar_datos.R, que
# run_all.R ejecuta antes que este script.
req <- c("datos_t2", "datos_ccaa", "datos_s2", "muestra_ccaa", "plantilla_ministerio")
faltan <- req[!vapply(req, exists, logical(1), envir = globalenv())]
if (length(faltan)) {
  stop("Faltan en el entorno: ", paste(faltan, collapse = ", "),
       ". Ejecuta antes R/00_preparar_datos.R (ver run_all.R).")
}
cat(">>> Prerequisitos (datos_t2, datos_ccaa, datos_s2, muestra_ccaa, ",
    "plantilla_ministerio) listos.\n", sep = "")

# =====================================================================
# AdditionalFile2.docx: Figura A (figuraS1) + Tabla A (tabla_S4)
# =====================================================================

lineas_s1 <- readLines("R/figuraS1_representatividad_v21.R")
eval(parse(text = paste(lineas_s1[1:224], collapse = "\n")), envir = globalenv())
cat(">>> figuraS1 (hasta figS1 + ANCHO_MM/ALTO_MM) ejecutado, sin ggsave.\n")

lineas_s4 <- readLines("R/tabla_S4_v21.R")
eval(parse(text = paste(lineas_s4[1:144], collapse = "\n")), envir = globalenv())
cat(">>> tabla_S4 (hasta ft/titulo_txt/nt_txt) ejecutado, sin exportar.\n")

ft_S4    <- ft
titulo_S4 <- sub("^Supplementary Table S4\\.", "Table A.", titulo_txt)
nt_S4    <- nt_txt

png_tmp <- tempfile(fileext = ".png")
ggsave(png_tmp, figS1, width = ANCHO_MM, height = ALTO_MM, units = "mm", dpi = 300)

CAPTION_FIG_A <- paste0(
  "Figure A. Share of physician respondents versus national prehospital ",
  "physician workforce, by territorial unit. Physicians (n=572). Each ",
  "point is one territorial unit; the dashed line marks proportional ",
  "representation, so units above it are over-represented and those ",
  "below under-represented. Both axes use a logarithmic scale. Pearson ",
  "and Spearman coefficients, calculated on the linear scale, are shown ",
  "with and without Andalusia. Workforce data: Ministry of Health, 2023.")

doc2 <- read_docx()
doc2 <- body_set_default_section(doc2, prop_section(
  page_size = page_size(orient = "portrait", width = 8.27, height = 11.69),
  page_margins = page_mar(top = .8, bottom = .8, left = .7, right = .7)))
doc2 <- doc2 |>
  body_add_fpar(fpar(ftext("Additional file 2. Geographic representativeness of the physician sample.",
                           arial_doc(12, bold = TRUE)), fp_p = par_izq)) |>
  body_add_par("") |>
  body_add_img(png_tmp, width = 5.5, height = 5.5) |>
  body_add_fpar(fpar(ftext(CAPTION_FIG_A, arial_doc(9)), fp_p = par_izq)) |>
  body_add_par("") |>
  body_add_fpar(fpar(ftext(titulo_S4, arial_doc(10, bold = TRUE)), fp_p = par_izq)) |>
  body_add_flextable(ft_S4) |>
  body_add_fpar(fpar(ftext(nt_S4, arial_doc(10)), fp_p = par_izq))
print(doc2, target = file.path(DIR_ADIC, "AdditionalFile2.docx"))
cat("Escrito:", file.path(DIR_ADIC, "AdditionalFile2.docx"), "\n")

# =====================================================================
# AdditionalFile5.docx: tabla_S2_v21.R
# =====================================================================

lineas_s2 <- readLines("R/tabla_S2_v21.R")
eval(parse(text = paste(lineas_s2[1:153], collapse = "\n")), envir = globalenv())
cat(">>> tabla_S2 (hasta ft/titulo_txt/notas) ejecutado, sin exportar.\n")

ft_S2  <- set_header_labels(ft, Physician = "Physicians (n=572)",
                            Nurse = "Nurses (n=333)", EMT = "EMTs (n=187)")
nt_S2  <- nt_txt
na_S2  <- na_txt
nb_S2  <- nb_txt

doc5 <- read_docx()
doc5 <- body_set_default_section(doc5, prop_section(
  page_size = page_size(orient = "landscape", width = 11.69, height = 8.27),
  page_margins = page_mar(top = .7, bottom = .7, left = .6, right = .6)))
doc5 <- doc5 |>
  body_add_fpar(fpar(ftext("Additional file 5. Training in prehospital emergency airway management, by professional category.",
                           arial_doc(12, bold = TRUE)), fp_p = par_izq)) |>
  body_add_flextable(ft_S2) |>
  body_add_fpar(fpar(ftext(nt_S2, arial_doc(10)), fp_p = par_izq)) |>
  body_add_fpar(fpar(ftext("a", arial_doc(10, sup = TRUE)), ftext(na_S2, arial_doc(10)), fp_p = par_izq)) |>
  body_add_fpar(fpar(ftext("b", arial_doc(10, sup = TRUE)), ftext(nb_S2, arial_doc(10)), fp_p = par_izq))
print(doc5, target = file.path(DIR_ADIC, "AdditionalFile5.docx"))
cat("Escrito:", file.path(DIR_ADIC, "AdditionalFile5.docx"), "\n")

# =====================================================================
# AdditionalFile6.docx: tabla_S3_v21.R (ya parametrizado)
# =====================================================================

TITULO_PREFIJO_S3 <- "Additional file 6. "
ARCHIVO_SALIDA_S3 <- "AdditionalFile6.docx"
source("R/tabla_S3_v21.R")
cat(">>> tabla_S3 ejecutado con titulo/archivo de Additional file 6.\n")
file.rename(file.path("salidas_v21/tablas", ARCHIVO_SALIDA_S3),
            file.path(DIR_ADIC, ARCHIVO_SALIDA_S3))
cat("Movido a:", file.path(DIR_ADIC, ARCHIVO_SALIDA_S3), "\n")

# =====================================================================
# AdditionalFile7.docx: diccionario (Table A) + kappa (Table B) +
# tabla_S6_revision_manual_v21.R (Table C)
# =====================================================================

# ---- Table A: diccionario + traduccion aprobada (sin tocar el CSV) ----
dic <- read.csv("salidas_v21/informes/diccionario_v21.csv", stringsAsFactors = FALSE)

traduccion <- c(
  "formacion" = "training, education", "formar" = "to train",
  "curso(s)" = "course(s)", "sesion(es)" = "session(s)",
  "entrenamiento" = "skills training", "entrenar" = "to practise (skills)",
  "simulacion" = "simulation", "simulacro" = "drill",
  "taller(es)" = "workshop(s)", "reciclaje" = "refresher training",
  "actualizacion" = "update/updating", "docencia" = "teaching",
  "practica(s)" = "practice(s)",
  "mava" = "MAVA (Spanish acronym for advanced airway management)",
  "mas casos" = "more cases", "frecuencia" = "frequency",
  "exposicion" = "exposure", "mas intubaciones" = "more intubations",
  "intubar mas" = "intubate more", "mas practica real" = "more real-world practice",
  "material(es)" = "equipment/supplies", "equipamiento" = "equipment",
  "dotacion" = "equipment provision", "recursos" = "resources",
  "dispositivo(s)" = "device(s)", "videolaringoscop*" = "videolaryngoscop*",
  "video laringoscop*" = "video laryngoscop*", "fibroscop*" = "fibrescope*",
  "capnograf*" = "capnograph*", "bougie" = "bougie", "fiador" = "stylet",
  "protocolo(s)" = "protocol(s)", "checklist" = "checklist",
  "algoritmo(s)" = "algorithm(s)", "guia(s)" = "guideline(s)",
  "registro" = "record-keeping", "registrar" = "to record/document",
  "calidad" = "quality", "auditoria" = "audit",
  "revision de casos" = "case review", "debrief*" = "debrief*",
  "debrif*" = "debrief* (misspelling variant)",
  "debreaf*" = "debrief* (misspelling variant)",
  "trabajo en equipo" = "teamwork",
  "equipo multidisciplinar" = "multidisciplinary team",
  "comunicacion" = "communication",
  "crm" = "CRM (crisis resource management)",
  "rol(es)" = "role(s)", "liderazgo" = "leadership",
  "coordinacion" = "coordination", "anestesi*" = "anaesthesi*",
  "rotacion(es)" = "rotation(s)", "quirofano" = "operating theatre",
  "especialista(s)" = "specialist(s)")
stopifnot(all(dic$termino %in% names(traduccion)))

dic_tabla <- data.frame(
  Theme = dic$categoria, Keyword = dic$termino,
  `English equivalent` = unname(traduccion[dic$termino]),
  check.names = FALSE, stringsAsFactors = FALSE)

NOTA_TA <- paste0(
  "Keywords are Spanish stems as applied to the original responses; * ",
  "denotes truncation. In the dictionary, checklist and debriefing terms ",
  "were grouped under 'Protocols and quality'. During manual review this ",
  "theme was renamed 'Protocols and documentation', and 'Checklists and ",
  "cognitive aids' and 'Debriefing and case review' were added as ",
  "separate themes; a response could be coded in more than one of them.")

# ---- Table B: kappa, tal cual el CSV salvo relabeling/formato de texto ----
kap <- read.csv("salidas_v21/informes/kappa_v21.csv", stringsAsFactors = FALSE)
etiqueta_tema <- kap$variable
etiqueta_tema[etiqueta_tema == "excluir"] <- "Excluded (no improvement proposed)"
etiqueta_tema[etiqueta_tema == "GLOBAL (8 temas x 200 respuestas)"] <- "Overall (8 themes × 200 responses)"

kap_tabla <- data.frame(
  Theme = etiqueta_tema,
  `n (Reviewer 1)` = kap$n_revisor1,
  `n (Reviewer 2)` = kap$n_revisor2,
  `% agreement`    = kap$pct_acuerdo,
  `Cohen's kappa`  = kap$kappa,
  `95% CI`         = sprintf("%.3f–%.3f", kap$kappa_ci_low, kap$kappa_ci_high),
  PABAK            = kap$pabak,
  check.names = FALSE, stringsAsFactors = FALSE)

NOTA_TB <- paste0(
  "Reviewer 1: initial coding, before consensus. Reviewer 2: independent ",
  "coding blinded to the first coding and to professional category. The ",
  "95% CIs were obtained by bootstrap. Kappa is unstable when a theme is ",
  "rare; PABAK is shown for this reason.")

estilo_simple <- function(ft) {
  ft |>
    bold(part = "header") |>
    font(fontname = "Arial", part = "all") |>
    fontsize(size = 10, part = "all") |>
    border_remove() |>
    hline_top(part = "header", border = fp_border(color = "black", width = 1.2)) |>
    hline_bottom(part = "header", border = fp_border(color = "black", width = 0.6)) |>
    hline_bottom(part = "body", border = fp_border(color = "black", width = 1.2)) |>
    padding(padding.top = 1, padding.bottom = 1, part = "all") |>
    line_spacing(space = 1, part = "all") |>
    autofit()
}

ft_dic <- estilo_simple(flextable(dic_tabla)) |> align(j = 1:3, align = "left", part = "all")
ft_kap <- estilo_simple(flextable(kap_tabla)) |>
  align(j = 1, align = "left", part = "all") |>
  align(j = 2:7, align = "center", part = "all")

# ---- Table C: tabla_S6_revision_manual_v21.R, nota sustituida (aprobada) ----
lineas_s6rm <- readLines("R/tabla_S6_revision_manual_v21.R")
eval(parse(text = paste(lineas_s6rm[1:185], collapse = "\n")), envir = globalenv())
cat(">>> tabla_S6_revision_manual (hasta ft/titulo_txt) ejecutado, sin exportar.\n")

ft_C    <- ft
titulo_C <- sub("^Supplementary Table S6\\.", "Table C.", titulo_txt)
nt_C <- paste0(
  "Data are n (%) with 95% confidence intervals (Wilson method), among ",
  "valid responses. Of 1092 free-text responses, 124 were excluded: 66 ",
  "lacked substantive content (non-committal answers such as 'nothing' ",
  "or 'I don't know', punctuation only, or keyboard noise), identified ",
  "automatically and checked manually, and 58 proposed no improvement on ",
  "manual review. Among the 968 valid responses, 23 (2.4%) did not match ",
  "any theme. A single response could be coded into more than one theme; ",
  "percentages do not sum to 100%. Responses were classified with a ",
  "keyword dictionary (Table A) and then reviewed manually. p values from ",
  "Fisher's exact test with simulated p-values (10 000 replicates).")

TITULO_A7 <- "Additional file 7. Analysis of free-text responses on priority areas for improvement."
TITULO_TA <- "Table A. Keyword dictionary used for the initial classification of free-text responses, by theme."
TITULO_TB <- paste0("Table B. Inter-rater agreement on an independent random sample of 200 ",
                    "responses: Cohen's kappa with 95% CI and prevalence-adjusted ",
                    "bias-adjusted kappa (PABAK), overall and by theme.")

doc7 <- read_docx()
doc7 <- body_set_default_section(doc7, prop_section(
  page_size = page_size(orient = "landscape", width = 11.69, height = 8.27),
  page_margins = page_mar(top = .7, bottom = .7, left = .6, right = .6)))
doc7 <- doc7 |>
  body_add_fpar(fpar(ftext(TITULO_A7, arial_doc(12, bold = TRUE)), fp_p = par_izq)) |>
  body_add_par("") |>
  body_add_fpar(fpar(ftext(TITULO_TA, arial_doc(10, bold = TRUE)), fp_p = par_izq)) |>
  body_add_flextable(ft_dic) |>
  body_add_fpar(fpar(ftext(NOTA_TA, arial_doc(9)), fp_p = par_izq)) |>
  body_add_par("") |>
  body_add_fpar(fpar(ftext(TITULO_TB, arial_doc(10, bold = TRUE)), fp_p = par_izq)) |>
  body_add_flextable(ft_kap) |>
  body_add_fpar(fpar(ftext(NOTA_TB, arial_doc(9)), fp_p = par_izq)) |>
  body_add_par("") |>
  body_add_fpar(fpar(ftext(titulo_C, arial_doc(10, bold = TRUE)), fp_p = par_izq)) |>
  body_add_flextable(ft_C) |>
  body_add_fpar(fpar(ftext(nt_C, arial_doc(10)), fp_p = par_izq))
print(doc7, target = file.path(DIR_ADIC, "AdditionalFile7.docx"))
cat("Escrito:", file.path(DIR_ADIC, "AdditionalFile7.docx"), "\n")

# =====================================================================
# AdditionalFile8.docx: tabla2_v21.R, bloque S5 (reutiliza exportar_tabla())
# =====================================================================

exprs_t2 <- parse("R/tabla2_v21.R")
for (e in exprs_t2) {
  if (is.call(e) && identical(e[[1]], as.name("exportar_tabla"))) next
  eval(e, envir = globalenv())
}
cat(">>> tabla2_v21 ejecutado saltando sus dos llamadas a exportar_tabla().\n")

exportar_tabla(
  filas_s5,
  "Additional file 8. Difficult-airway assessment tools and preoxygenation strategies reported by physicians and nurses.",
  nt_s5, notas_s5, file.path(DIR_ADIC, "AdditionalFile8.docx"))

cat("\n=========== RESUMEN ===========\n")
for (f in c("AdditionalFile2.docx", "AdditionalFile5.docx", "AdditionalFile6.docx",
            "AdditionalFile7.docx", "AdditionalFile8.docx")) {
  p <- file.path(DIR_ADIC, f)
  cat(sprintf("  %-25s %s\n", f, if (file.exists(p)) "OK" else "FALTA"))
}
