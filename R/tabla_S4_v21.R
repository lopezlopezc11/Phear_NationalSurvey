# =====================================================================
# Supplementary Table S4 v21 - Geographic representativeness of the
# physician sample vs. the official national workforce
#
# Copia de R/tabla_representatividad_s4.R (no se modifica el original).
# Ese script solo escribia output/tabla_representatividad.csv y no tenia
# exportacion a Word; aqui se anade siguiendo el formato de
# R/tabla3_v21.R (Arial 10pt, titulo en negrita, filas compactas, A4
# vertical). Tambien ordenaba por `desc(desviacion)`; esta copia ordena
# por workforce % descendente, que es el orden de la tabla ya publicada
# en ../SJTREM/Supplementary_Table_S4.docx (comprobado antes de escribir
# este script).
#
# v21, cambios:
#   1) Mismo formato que Table3_v21.docx.
#   2) Nota ampliada con dos cifras calculadas contra los datos:
#      Pearson r excluyendo Andalucia = 0.77; Spearman rho = 0.72.
#   3) Nota: "Differences were calculated from unrounded percentages."
#      Esto corrige un bug real: el script original redondeaba
#      workforce% y sample% a 1 decimal ANTES de restar, lo que da un
#      resultado distinto al de restar primero y redondear despues en 3
#      de las 18 filas (Catalonia, Balearic Islands, Galicia). La tabla
#      ya publicada coincide con "restar sin redondear" en Catalonia y
#      Galicia, pero no en Balearic Islands (ver comparacion al final de
#      la ejecucion).
#   4) La fuente de la plantilla ("Ministry of Health, 2023") se deja
#      igual, a la espera de que coincida con la referencia del
#      manuscrito.
#
# REQUIERE en el entorno `muestra_ccaa` (medicos por CCAA, n=572) y
# `plantilla_ministerio` (plantilla oficial por CCAA).
# PRODUCE: salidas_v21/tablas/SupplementaryTable_S4_v21.docx (unico fichero).
# =====================================================================

suppressMessages({
  library(dplyr); library(flextable); library(officer)
})

if (!exists("muestra_ccaa") || !exists("plantilla_ministerio")) {
  stop("No encuentro `muestra_ccaa` y/o `plantilla_ministerio`.")
}

DIR_OUT <- "salidas_v21/tablas"
if (!dir.exists(DIR_OUT)) dir.create(DIR_OUT, recursive = TRUE)

# Nombres publicables en ingles (mismos que en tabla_S3_v21.R).
UNIDADES_EN <- c(
  "Andalucía" = "Andalusia", "Aragón" = "Aragón", "Asturias" = "Asturias",
  "Baleares" = "Balearic Islands", "C. Valenciana" = "Valencian Community",
  "Canarias" = "Canary Islands", "Cantabria" = "Cantabria",
  "Castilla y León" = "Castile and León", "Castilla-La Mancha" = "Castile-La Mancha",
  "Cataluña" = "Catalonia", "Ceuta y Melilla" = "Ceuta and Melilla",
  "Extremadura" = "Extremadura", "Galicia" = "Galicia", "La Rioja" = "La Rioja",
  "Madrid" = "Madrid", "Murcia" = "Murcia", "Navarra" = "Navarre",
  "País Vasco" = "Basque Country")

repres_full <- plantilla_ministerio %>%
  full_join(muestra_ccaa, by = "CCAA") %>%
  mutate(
    n_muestra      = ifelse(is.na(n_muestra), 0, n_muestra),
    pct_plantilla_raw = n_plantilla / sum(n_plantilla) * 100,
    pct_muestra_raw   = n_muestra   / sum(n_muestra)   * 100,
    # v21: la diferencia se calcula SIN redondear antes (cambio 3); el
    # redondeo a 1 decimal se aplica solo al final, igual para mostrar
    # pct_plantilla/pct_muestra que para la diferencia.
    desviacion     = round(pct_muestra_raw - pct_plantilla_raw, 1),
    pct_plantilla  = round(pct_plantilla_raw, 1),
    pct_muestra    = round(pct_muestra_raw, 1),
    CCAA_en        = UNIDADES_EN[CCAA]) %>%
  arrange(desc(pct_plantilla_raw))

cat("== v21: correlaciones (verificacion contra los datos) ==\n")
r_all   <- cor(repres_full$pct_plantilla_raw, repres_full$pct_muestra_raw, method = "pearson")
r_sinand<- cor(repres_full$pct_plantilla_raw[repres_full$CCAA != "Andalucía"],
               repres_full$pct_muestra_raw[repres_full$CCAA != "Andalucía"], method = "pearson")
rho_all <- cor(repres_full$pct_plantilla_raw, repres_full$pct_muestra_raw, method = "spearman")
cat(sprintf("Pearson r (todas las CCAA):     %.3f  (nota dice 0.92)\n", r_all))
cat(sprintf("Pearson r (sin Andalucia):      %.3f  (nota dice 0.77)\n", r_sinand))
cat(sprintf("Spearman rho (todas las CCAA):  %.3f  (nota dice 0.72)\n", rho_all))

repres <- repres_full %>%
  select(CCAA = CCAA_en, n_plantilla, pct_plantilla, n_muestra, pct_muestra, desviacion)

f1 <- function(x) formatC(x, format = "f", digits = 1)
fp <- function(x) ifelse(x > 0, paste0("+", f1(x)), ifelse(x < 0, paste0("−", f1(abs(x))), f1(x)))

tabla <- data.frame(
  `Territorial unit` = repres$CCAA,
  `Workforce n`  = repres$n_plantilla,
  `Workforce %`  = f1(repres$pct_plantilla),
  `Sample n`     = repres$n_muestra,
  `Sample %`     = f1(repres$pct_muestra),
  `Difference (pp)` = fp(repres$desviacion),
  check.names = FALSE, stringsAsFactors = FALSE)

# ---------- comprobacion contra la S4 ya publicada (solo consola) ----------
cat("== v21: comparacion con ../SJTREM/Supplementary_Table_S4.docx ==\n")
publicado <- c(Andalusia = 4.4, Madrid = -0.7, Murcia = -5.3, Catalonia = -0.6,
               `Valencian Community` = 2.3, `Canary Islands` = -5.2,
               `Castile and León` = -1.1, `Castile-La Mancha` = -0.2,
               `Balearic Islands` = 0.0, Extremadura = -0.3, Galicia = 1.5,
               Aragón = -1.5, `Basque Country` = 3.9, Navarre = 1.0,
               Asturias = 0.1, `La Rioja` = 0.9, Cantabria = 0.9,
               `Ceuta and Melilla` = -0.2)
chk <- data.frame(CCAA = repres$CCAA, v21 = repres$desviacion,
                  publicado = publicado[repres$CCAA])
chk$distinto <- chk$v21 != chk$publicado
print(chk, row.names = FALSE)
cat(sprintf("\n%d de %d filas distintas de la tabla ya publicada.\n",
            sum(chk$distinto), nrow(chk)))

# ---------- exportar a Word (formato de tabla3_v21.R: BMC, A4 vertical) ----------
FONT_BODY <- 10

ft <- flextable(tabla) |>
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
  autofit()

arial <- function(size, bold = FALSE)
  fp_text(font.family = "Arial", font.size = size, bold = bold)

titulo_txt <- paste0("Supplementary Table S4. Geographic representativeness of the ",
                     "physician sample: distribution of respondents across territorial ",
                     "units compared with the official national workforce.")
nt_txt <- paste0(
  "Workforce figures are the number of physicians working in the 112/061 ",
  "emergency medical services of each territorial unit (Ministry of ",
  "Health, 2023). The sample comprises the 572 physicians who completed ",
  "the survey. Difference is the sample percentage minus the workforce ",
  "percentage (positive values indicate over-representation). The ",
  "distributions were concordant (Pearson r = 0.92), although less so ",
  "when Andalusia was excluded (r = 0.77) or when a rank-based measure ",
  "was used (Spearman ρ = 0.72). Differences were calculated ",
  "from unrounded percentages. pp, percentage points.")

doc <- read_docx()
doc <- body_set_default_section(doc, prop_section(
  page_size = page_size(orient = "portrait", width = 8.27, height = 11.69),
  page_margins = page_mar(top = .8, bottom = .8, left = .7, right = .7)))
doc <- doc |>
  body_add_fpar(fpar(ftext(titulo_txt, arial(10, bold = TRUE)))) |>
  body_add_flextable(ft) |>
  body_add_fpar(fpar(ftext(nt_txt, arial(FONT_BODY))))
print(doc, target = file.path(DIR_OUT, "SupplementaryTable_S4_v21.docx"))

cat("\nOK ->", file.path(DIR_OUT, "SupplementaryTable_S4_v21.docx"), "\n")
