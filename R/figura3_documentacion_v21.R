# =====================================================================
# Figure 3 v21 - Structured documentation of procedural variables during
# airway management (physicians and nurses, n=905)
#
# Reemplaza a R/figura3_documentacion.R (ese script hacia source() de
# NationalSurvey_Analisis.R para obtener `tabla3`/`datos_t2`, y escribia
# en output/figures/Figure3_Documentation.*). Esta version no requiere
# objetos previos ni source() de ningun otro script: carga sus propios
# datos desde data/raw/Phear_NationalSurvey.xlsx y calcula el IC95% de
# Wilson (sin correccion) directamente, igual que en
# R/figura4_dominios_v21.R / R/figura5_videolaringoscopio_v21.R.
#
# Mismo estilo/metodo de fuente que R/figura5_videolaringoscopio_v21.R:
# Arial via showtext sobre el pdf() base de R, theme_minimal(base_size=9),
# PDF vectorial + TIFF 300ppp via ragg::agg_tiff.
#
# v21, cambios respecto a la figura original:
#   1) "None" (REGISTRO_NINGUNA) se separa del resto: va al final (abajo
#      del todo), con una fila en blanco de hueco antes.
#   2) "SpO2" se muestra con subindice (SpO[2], via plotmath/expression;
#      no se instala ggtext).
#   3) Eje x: "Structured documentation field available (%)".
#   4) Base n=905 (medicos+enfermeras, datos_t2); IC95% de Wilson sin
#      correccion (igual formula que las otras figuras v21).
#   5) Sin titulo dentro de la imagen.
#
# Escribe (solo si se ejecuta este script):
#   salidas_v21/figuras/Figure3.pdf
#   salidas_v21/figuras/Figure3.tiff
# =====================================================================

library(readxl); library(dplyr); library(ggplot2)
suppressMessages(library(showtext))

sysfonts::font_add("Arial",
  regular = "/System/Library/Fonts/Supplemental/Arial.ttf",
  bold    = "/System/Library/Fonts/Supplemental/Arial Bold.ttf")
showtext_auto()
showtext_opts(dpi = 300)

DIR_OUT <- "salidas_v21/figuras"
if (!dir.exists(DIR_OUT)) dir.create(DIR_OUT, recursive = TRUE)

wilson <- function(x, n, conf = 0.95) {
  if (n == 0) return(c(pct = NA, low = NA, high = NA))
  z <- qnorm(1 - (1 - conf) / 2); p <- x / n
  centro <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  medio  <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  c(pct = p * 100, low = (centro - medio) * 100, high = (centro + medio) * 100)
}

# ---- 1. CARGA MINIMA DE DATOS ----
datos <- read_excel("data/raw/Phear_NationalSurvey.xlsx")
med_enf_idx <- datos$CATEGORIA %in% c("Médico/a", "Enfermero/a")
datos_t2 <- datos[med_enf_idx, ]
n_doc <- nrow(datos_t2)

# ---- 2. CAMPOS Y ETIQUETAS (igual que tabla3/figura3_documentacion.R) ----
campos <- c(
  "REGISTRO_FRVAD"           = "Difficult airway risk factors",
  "REGISTRO_TIEMPO"          = "Time to intubation or procedure time",
  "REGISTRO_POSICION/LUGAR"  = "Position/Location",
  "REGISTRO_PREOX"           = "Preoxygenation",
  "REGISTRO_DRUGS"           = "Drugs administered",
  "REGISTRO_DISPOSITIVOS"    = "Devices used",
  "REGISTRO_INTENTOS"        = "Number of attempts",
  "REGISTRO_CAPNO"           = "Capnography",
  "REGISTRO_SAT"             = "Pre-intubation SpO2",
  "REGISTRO_HIPOTA"          = "Post-intubation hypotension",
  "REGISTRO_CHECKLIST"       = "Checklist use",
  "REGISTRO_MANIOBRAS"       = "Facilitating manoeuvres",
  "REGISTRO_NINGUNA"         = "None of the above")

doc_df <- lapply(names(campos), function(v) {
  x <- sum(datos_t2[[v]] == "Yes", na.rm = TRUE)
  w <- wilson(x, n_doc)
  data.frame(var = v, label = campos[[v]], n = x,
             pct = w["pct"], low = w["low"], high = w["high"],
             row.names = NULL)
}) %>% bind_rows()

cat("=== v21: campos de documentacion estructurada (n =", n_doc, ") ===\n")
for (i in seq_len(nrow(doc_df))) {
  r <- doc_df[i, ]
  cat(sprintf("%-32s n=%3d  %5.1f%%  [%.1f-%.1f]\n",
              r$label, r$n, r$pct, r$low, r$high))
}

# ---- 2b. REVISION (solo consola): etiqueta de cada variable en la hoja
#          "Leyenda variables" del Excel original, para decidir si se
#          cambian los nombres mostrados en la figura. No afecta a la
#          figura ni se usa todavia en el grafico.
leyenda <- read_excel("data/raw/Phear_NationalSurvey.xlsx",
                      sheet = "Leyenda variables", col_names = FALSE)
names(leyenda) <- c("variable", "texto", "tipo", "nota")

cat("\n=== v21: etiquetas en 'Leyenda variables' (para revision, sin aplicar) ===\n")
for (v in names(campos)) {
  fila <- leyenda[leyenda$variable == v & !is.na(leyenda$variable), ]
  texto_leyenda <- if (nrow(fila) > 0) fila$texto[1] else "(no encontrada)"
  cat(sprintf("%-26s | figura actual: %-26s | leyenda Excel: %s\n",
              v, campos[[v]], texto_leyenda))
}

# ---- 3. ORDEN: "None of the above" separada al final, con un hueco antes ----
etiqueta_ninguna <- campos[["REGISTRO_NINGUNA"]]
sustantivos <- doc_df %>% filter(var != "REGISTRO_NINGUNA") %>% arrange(pct)

niveles_y <- c(etiqueta_ninguna, "__sep", sustantivos$label)
doc_df$label <- factor(doc_df$label, levels = niveles_y)

# ---- 4. ETIQUETAS DEL EJE Y (SpO2 con subindice, via plotmath) ----
to_plotmath <- function(lab) {
  if (lab == "__sep") return('""')
  if (grepl("SpO2$", lab)) {
    prefijo <- sub("SpO2$", "SpO", lab)
    return(paste0('"', prefijo, '"[2]'))
  }
  paste0('"', lab, '"')
}
texto_plotmath <- vapply(niveles_y, to_plotmath, character(1))
nombres_parsed <- stats::setNames(texto_plotmath, niveles_y)

PT <- ggplot2::.pt

fig2 <- ggplot(doc_df, aes(x = pct, y = label)) +
  geom_col(fill = "#2E75B6", width = 0.65) +
  geom_errorbarh(aes(xmin = low, xmax = high), height = 0.25, color = "#1A1A1A") +
  # v21: porcentaje sin decimales a la derecha del IC.
  geom_text(aes(x = high, label = sprintf("%.0f%%", pct)),
            hjust = -0.2, size = 8 / PT, family = "Arial", color = "#1A1A1A") +
  scale_x_continuous(name = "Structured documentation field available (%)",
                     limits = c(0, 100), breaks = seq(0, 100, 25),
                     expand = expansion(mult = c(0, 0.06))) +
  scale_y_discrete(drop = FALSE,
                   labels = function(x) parse(text = nombres_parsed[x])) +
  labs(y = NULL) +
  theme_minimal(base_size = 9) +
  theme(
    text = element_text(family = "Arial", color = "#1A1A1A"),
    axis.title.x = element_text(size = 9),
    axis.text.x = element_text(size = 8),
    axis.text.y = element_text(size = 9, hjust = 1),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "#F4F4F4"),
    plot.margin = margin(8, 10, 8, 8))

ANCHO_MM <- 170
ALTO_MM  <- 105

ggsave(file.path(DIR_OUT, "Figure3.pdf"), fig2,
       width = ANCHO_MM, height = ALTO_MM, units = "mm", device = "pdf")
ggsave(file.path(DIR_OUT, "Figure3.tiff"), fig2,
       width = ANCHO_MM, height = ALTO_MM, units = "mm", dpi = 300,
       device = ragg::agg_tiff, compression = "lzw")
showtext_auto(FALSE)

cat("\nGuardadas:\n  ", file.path(DIR_OUT, "Figure3.pdf"),
    "\n  ", file.path(DIR_OUT, "Figure3.tiff"), "\n")
