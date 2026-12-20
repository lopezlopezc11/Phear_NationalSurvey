# =====================================================================
# Supplementary Table S6 v21 - version basada en la revision manual
# (no en el diccionario en vivo). Mismo formato que R/tabla_S6_mejoras_v21.R
# (que NO se modifica ni se ejecuta desde aqui), pero la clasificacion
# tematica se LEE de salidas_v21/informes/revision_completa_v21c.xlsx
# (hoja "revision") en vez de recalcularse con el diccionario de
# palabras clave: esa clasificacion ya incorpora el diccionario y la
# revision manual (comentarios de un revisor sobre checklist/debriefing/
# nada), hecha en R/revision_completa_s6_v21b.R.
#
# Pasos:
#   1) Carga minima de datos crudos, solo para unir la categoria
#      profesional (CAT) por id.
#   2) Lee la hoja "revision" de revision_completa_v21c.xlsx: excluye las
#      filas con excluir = 1 (comentario "nada", es decir, el revisor
#      considero que esa respuesta no propone ninguna mejora) y usa como
#      temas las ocho columnas de clasificacion (no "comentario",
#      "excluir", "revisar" ni "conflicto").
#   3) Misma tabla (Wilson "n (%) [low-high]" + Fisher exacto simulado,
#      B = 10000, semilla 20260822) que tabla_S6_mejoras_v21.R, temas
#      ordenados por frecuencia global.
#
# Escribe (solo si se ejecuta este script):
#   salidas_v21/tablas/SupplementaryTable_S6_v21.docx   (sobrescribe la
#     version basada en el diccionario en vivo, escrita antes por
#     R/tabla_S6_mejoras_v21.R)
# Lee (no escribe):
#   data/raw/Phear_NationalSurvey.xlsx
#   salidas_v21/informes/revision_completa_v21c.xlsx
# =====================================================================

library(readxl); library(dplyr); library(purrr)
suppressMessages({ library(flextable); library(officer) })

DIR_INF <- "salidas_v21/informes"
DIR_TAB <- "salidas_v21/tablas"
if (!dir.exists(DIR_TAB)) dir.create(DIR_TAB, recursive = TRUE)

# ---- IC de Wilson, formato "n (%) [low-high]" -- igual que tabla_S6_mejoras_v21.R ----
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

# ---- Fisher exacto (3 categorias profesionales), simulado -- misma
#      semilla y B que en tabla_S3_v21.R / tabla_S6_mejoras_v21.R ----
SEMILLA_FISHER <- 20260822
B_FISHER       <- 10000

p_fisher_tema <- function(hit, grupo) {
  tb <- table(grupo, hit)
  if (nrow(tb) < 2L || ncol(tb) < 2L) return(NA_real_)
  set.seed(SEMILLA_FISHER)
  stats::fisher.test(tb, simulate.p.value = TRUE, B = B_FISHER)$p.value
}
f_p <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001",
                                               formatC(p, format = "f", digits = 3)))

# ---- 1. CATEGORIA PROFESIONAL (datos crudos, solo para el id) ----
datos <- read_excel("data/raw/Phear_NationalSurvey.xlsx")
datos$CAT <- factor(datos$CATEGORIA,
  levels = c("Médico/a", "Enfermero/a",
             "Técnico/a en emergencias sanitarias (TES)"),
  labels = c("Physician", "Nurse", "EMT"))

# ---- 2. CLASIFICACION DESDE LA REVISION MANUAL (SOLO LECTURA) ----
rev <- read_excel(file.path(DIR_INF, "revision_completa_v21c.xlsx"), sheet = "revision")

categorias_nombres <- c(
  "Training and education", "PEAM frequency and clinical exposure",
  "Equipment and resources", "Protocols and documentation",
  "Checklists and cognitive aids", "Debriefing and case review",
  "Teamwork", "Anaesthesiology rotations and specialist training")

n_total_revisadas <- nrow(rev)
excluida <- !is.na(rev$excluir) & rev$excluir == 1
validas_idx <- !excluida

matriz_hit <- sapply(categorias_nombres, function(cn) !is.na(rev[[cn]]) & rev[[cn]] == 1)
colnames(matriz_hit) <- categorias_nombres
n_categorias_resp <- rowSums(matriz_hit)

grp <- datos$CAT[rev$id[validas_idx]]
n_valido_grupo <- table(grp)
n_valido_total <- sum(validas_idx)

# ---- 3. TABLA POR CATEGORIA (Wilson 95% CI + Fisher), temas por frecuencia global ----
orden_global <- sapply(categorias_nombres, function(cn)
  sum(matriz_hit[validas_idx, cn]) / n_valido_total)
categorias_orden <- categorias_nombres[order(-orden_global)]

tabla_filas <- map_dfr(categorias_orden, function(cat_name) {
  hit <- matriz_hit[validas_idx, cat_name]
  data.frame(
    Variable  = cat_name,
    Overall   = wilson_fmt(sum(hit), length(hit)),
    Physician = wilson_fmt(sum(hit[grp == "Physician"]), sum(grp == "Physician")),
    Nurse     = wilson_fmt(sum(hit[grp == "Nurse"]),     sum(grp == "Nurse")),
    EMT       = wilson_fmt(sum(hit[grp == "EMT"]),       sum(grp == "EMT")),
    `p value` = f_p(p_fisher_tema(hit, grp)),
    check.names = FALSE, stringsAsFactors = FALSE)
})

cat("\n=========== SUPPLEMENTARY TABLE S6 (revision manual) ===========\n")
print(tabla_filas, row.names = FALSE)

cat("\nn y porcentaje de cada tema por categoria profesional:\n")
for (cat_name in categorias_orden) {
  hit <- matriz_hit[validas_idx, cat_name]
  cat(sprintf("  %-55s Physician %3d/%3d (%.1f%%)  Nurse %3d/%3d (%.1f%%)  EMT %3d/%3d (%.1f%%)\n",
              cat_name,
              sum(hit[grp == "Physician"]), sum(grp == "Physician"),
              100 * sum(hit[grp == "Physician"]) / sum(grp == "Physician"),
              sum(hit[grp == "Nurse"]), sum(grp == "Nurse"),
              100 * sum(hit[grp == "Nurse"]) / sum(grp == "Nurse"),
              sum(hit[grp == "EMT"]), sum(grp == "EMT"),
              100 * sum(hit[grp == "EMT"]) / sum(grp == "EMT")))
}

cat("\np-valor (Fisher exacto simulado, B =", B_FISHER,
    ", 3 categorias profesionales) por tema:\n")
for (i in seq_len(nrow(tabla_filas))) {
  cat(sprintf("  %-55s p = %s\n", tabla_filas$Variable[i], tabla_filas[["p value"]][i]))
}

n_sin_clasificar <- sum(n_categorias_resp[validas_idx] == 0)
pct_sin_clasificar <- round(n_sin_clasificar / n_valido_total * 100, 1)
n_excluidas_final <- sum(excluida)
cat("\nN valido por grupo:\n"); print(n_valido_grupo)
cat("N valido total:", n_valido_total, "\n")
cat("Excluidas (no proponen mejora, revision manual):", n_excluidas_final, "\n")
cat("Sin clasificar (0 temas, entre validas):", n_sin_clasificar,
    " (", pct_sin_clasificar, "%)\n", sep = "")

# ---- 4. EXPORTAR SUPPLEMENTARY TABLE S6 (.docx, mismo formato que
#         tabla_S6_mejoras_v21.R) ----
FONT_BODY <- 10

ft <- flextable(tabla_filas) |>
  set_header_labels(
    Variable  = "Theme",
    Overall   = paste0("Overall (n=", n_valido_total, ")"),
    Physician = paste0("Physicians (n=", n_valido_grupo["Physician"], ")"),
    Nurse     = paste0("Nurses (n=", n_valido_grupo["Nurse"], ")"),
    EMT       = paste0("EMTs (n=", n_valido_grupo["EMT"], ")"),
    `p value` = "p value") |>
  bold(part = "header") |>
  font(fontname = "Arial", part = "all") |>
  fontsize(size = FONT_BODY, part = "all") |>
  align(j = 2:6, align = "center", part = "all") |>
  border_remove() |>
  hline_top(part = "header", border = fp_border(color = "black", width = 1.2)) |>
  hline_bottom(part = "header", border = fp_border(color = "black", width = 0.6)) |>
  hline_bottom(part = "body", border = fp_border(color = "black", width = 1.2)) |>
  padding(padding.top = 1, padding.bottom = 1, part = "all") |>
  line_spacing(space = 1, part = "all") |>
  width(j = 1, width = 8,   unit = "cm") |>
  width(j = 2:5, width = 4.0, unit = "cm") |>
  width(j = 6, width = 1.6, unit = "cm")

arial <- function(size, bold = FALSE)
  fp_text(font.family = "Arial", font.size = size, bold = bold)

titulo_txt <- paste0(
  "Supplementary Table S6. Thematic classification of free-text responses ",
  "to the open-ended question on priority areas for improvement, by ",
  "professional category.")
nt_txt <- paste0(
  "Data are n (%) with 95% confidence intervals (Wilson method), among ",
  "valid responses. Of ", n_total_revisadas, " free-text responses reviewed, ",
  n_excluidas_final, " (", round(n_excluidas_final / n_total_revisadas * 100, 1),
  "%) were excluded on manual review for not proposing any improvement. ",
  "Among the ", n_valido_total, " valid responses, ", n_sin_clasificar, " (",
  pct_sin_clasificar, "%) did not match any theme. ",
  "A single response could be coded into more than one theme; percentages ",
  "do not sum to 100%. Responses were classified using a keyword coding ",
  "dictionary, manually reviewed. p values from Fisher's exact test with ",
  "simulated p-values (10 000 replicates).")

doc <- read_docx()
doc <- body_set_default_section(doc, prop_section(
  page_size = page_size(orient = "landscape", width = 11.69, height = 8.27),
  page_margins = page_mar(top = .8, bottom = .8, left = .7, right = .7)))
par_izq <- fp_par(text.align = "left", padding = 0)

doc <- doc |>
  body_add_fpar(fpar(ftext(titulo_txt, arial(10, bold = TRUE)), fp_p = par_izq)) |>
  body_add_flextable(ft) |>
  body_add_fpar(fpar(ftext(nt_txt, arial(FONT_BODY)), fp_p = par_izq))
print(doc, target = file.path(DIR_TAB, "SupplementaryTable_S6_v21.docx"))

cat("\nOK ->", file.path(DIR_TAB, "SupplementaryTable_S6_v21.docx"), "\n")
