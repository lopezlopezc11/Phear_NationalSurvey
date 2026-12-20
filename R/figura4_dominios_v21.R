# =====================================================================
# Figure 4 v21 - Practice variation across territorial units, by domain
# Copia de output/figura_variaion_dominios.R (no se modifica el original).
#
# v21, cambios:
#   1) Se quitan los asteriscos de las etiquetas (antes "etiqueta *").
#   2) Sin titulo dentro de la imagen (el original ya no llevaba ninguno).
#   3) "IQR (pp)" pasa a ser un encabezado encima de la columna de la
#      derecha (franja superior con patchwork), no parte del nombre del
#      eje x; el eje x queda solo "% of respondents".
#   4) NIC -> "Nursing interventions documented (NIC)". NIC y dispositivo
#      de primera eleccion ya excluian "Not applicable to role" del
#      denominador (build_var(..., excluir = NA_ROL)); verificado contra
#      los datos antes de escribir: NIC nacional 48.8%, OTI parada 73.8%,
#      OTI criticos 80.0%.
#   5) Fuente Arial en toda la figura; ortografia britanica (ya la tenia:
#      "Apnoeic oxygenation").
#   6) Exporta PDF vectorial y TIFF 300ppp, 170mm de ancho, unicamente en
#      salidas_v21/figuras/Figure4.pdf y Figure4.tiff.
#
# REQUIERE en el entorno el objeto `datos_ccaa` (medicos + enfermeria,
# n=905, con columna CCAA).
# =====================================================================

library(dplyr); library(ggplot2); library(patchwork)
suppressMessages(library(showtext))

# v21: cairo_pdf() necesita XQuartz (no instalado en esta maquina) y el
# pdf() base de R no admite "Arial" como nombre de familia (error duro,
# no sustituye). showtext permite que CUALQUIER dispositivo, incluido el
# pdf() base, dibuje con la Arial real del sistema.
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

build_var <- function(col, exito, excluir = character(0), etiqueta, bloque) {
  d <- datos_ccaa[!(datos_ccaa[[col]] %in% excluir) & !is.na(datos_ccaa[[col]]), ]
  d$.ok <- d[[col]] %in% exito
  d %>%
    group_by(CCAA) %>%
    summarise(n = n(), x = sum(.ok), .groups = "drop") %>%
    rowwise() %>%
    mutate(w = list(wilson(x, n)),
           proporcion = w["pct"], ci_low = w["low"], ci_high = w["high"]) %>%
    ungroup() %>%
    mutate(variable = etiqueta, bloque = bloque) %>%
    select(bloque, variable, CCAA, n, proporcion, ci_low, ci_high)
}

NA_ROL <- "Not applicable to role"
TR <- "Training"
EQ <- "Equipment availability"; TE <- "Airway technique"
MO <- "Monitoring and documentation"; QI <- "Quality improvement"

d <- bind_rows(
  build_var("FREC_ACTUALIZ_<5", "Yes",
            etiqueta = "Updated at intervals <5 years", bloque = TR),
  build_var("TIPO_FORM_OBLIG",  "Yes",
            etiqueta = "Mandatory in-service training (EMS)", bloque = TR),
  build_var("TIPO_FORM_SIMUL",  "Yes",
            etiqueta = "Clinical simulation", bloque = TR),
  build_var("DISPO_CAPNO_ONDA", "Yes", etiqueta = "Waveform capnography", bloque = EQ),
  build_var("DISPO_CRICO",      "Yes", etiqueta = "Cricothyroidotomy kit", bloque = EQ),
  build_var("DISPO_FROVA",      "Yes", etiqueta = "Bougie", bloque = EQ),
  build_var("PREOX_OXAPN",   "Yes", excluir = NA_ROL,
            etiqueta = "Apnoeic oxygenation", bloque = TE),
  build_var("USO_PLANI_TEAM","Yes", excluir = NA_ROL,
            etiqueta = "Team planning", bloque = TE),
  build_var("PCR_1ºDISPO",   "Orotracheal intubation", excluir = NA_ROL,
            etiqueta = "Intubation as first choice: cardiac arrest", bloque = TE),
  build_var("CRITIC_1ºDISPO","Orotracheal intubation", excluir = NA_ROL,
            etiqueta = "Intubation as first choice: critically ill", bloque = TE),
  build_var("VERIF_CAPNO_ONDA","Yes", excluir = NA_ROL,
            etiqueta = "Capnography for tube verification", bloque = MO),
  build_var("REGISTRO_NIC","Yes", excluir = NA_ROL,
            etiqueta = "Nursing interventions documented (NIC)", bloque = MO),
  build_var("FREC_DESBRI", c("1-2 times/year","3-5 times/year",">5 times/year"),
            etiqueta = "Regular debriefing", bloque = QI)
)

# v21: comprobacion de las cifras nacionales (solo consola; no se exporta
# ningun csv, para no escribir nada fuera de salidas_v21/figuras).
media_ponderada <- function(var_lbl) {
  sub <- d[d$variable == var_lbl, ]
  weighted.mean(sub$proporcion, sub$n, na.rm = TRUE)
}
cat("== v21: comprobacion de valores nacionales ==\n")
cat(sprintf("Nursing interventions documented (NIC): %.1f%% (esperado 48.8%%)\n",
            media_ponderada("Nursing interventions documented (NIC)")))
cat(sprintf("Intubation first choice, cardiac arrest:  %.1f%% (esperado 73.8%%)\n",
            media_ponderada("Intubation as first choice: cardiac arrest")))
cat(sprintf("Intubation first choice, critically ill:  %.1f%% (esperado 80.0%%)\n",
            media_ponderada("Intubation as first choice: critically ill")))

resumen <- d %>%
  group_by(bloque, variable) %>%
  summarise(media = weighted.mean(proporcion, n, na.rm = TRUE),
            q25 = quantile(proporcion, .25, na.rm = TRUE),
            q75 = quantile(proporcion, .75, na.rm = TRUE), .groups = "drop") %>%
  mutate(iqr = q75 - q25)

ord_bloque <- c(TR, EQ, TE, MO, QI)
resumen$bloque <- factor(resumen$bloque, levels = ord_bloque)
d$bloque <- factor(d$bloque, levels = ord_bloque)

# v21: unidades con n<10 respondientes en gris claro, igual que en la
# Figura 5 (COL_BAJO_N "#BBBBBB"), con la misma clave en la leyenda.
d$bajo_n <- d$n < 10

# v21 (metodo corregido, 2a vuelta): sin facetas y sin patchwork -- un
# unico panel. Los nombres de dominio pasan a ser FILAS PROPIAS del eje y
# (sin datos), en negrita, usando un vector de `face` en axis.text.y (no
# hace falta ggtext: element_text() acepta un vector, uno por nivel, en
# el mismo orden que levels()). Cada dominio lleva una fila vacia de
# separacion antes (salvo el primero). Como las cabeceras/separadores no
# los usa ningun geom, hace falta `scale_y_discrete(drop = FALSE)` para
# que no desaparezcan.
fila_orden <- character(0)
for (i in seq_along(ord_bloque)) {
  b <- ord_bloque[i]
  if (i > 1) fila_orden <- c(fila_orden, paste0("__sep", i))
  fila_orden <- c(fila_orden, b)
  vars_b <- resumen %>% dplyr::filter(bloque == b) %>% arrange(desc(iqr)) %>% pull(variable)
  fila_orden <- c(fila_orden, as.character(vars_b))
}
niveles_y <- rev(fila_orden)
d$variable <- factor(d$variable, levels = niveles_y)
resumen$variable <- factor(resumen$variable, levels = niveles_y)
cara_y <- ifelse(niveles_y %in% ord_bloque, "bold", "plain")

PT <- ggplot2::.pt   # mm -> pt para el argumento `size` de geom_text/element_text
X_IQR <- 108          # posicion de los numeros de IQR

ETQ_MEDIA <- "National value"
ETQ_IQR   <- "Interquartile range across territorial units"
ETQ_GREY  <- "Grey: fewer than 10 respondents"

fig <- ggplot() +
  geom_linerange(data = resumen, aes(y = variable, xmin = q25, xmax = q75, colour = ETQ_IQR),
                 linewidth = 4.5, key_glyph = "rect") +
  # v21: tamano maximo del circulo reducido (6 -> 5) para que no se toquen
  # los de filas contiguas ahora que hay mas filas (cabeceras + separadores).
  # v21: puntos de unidades con n<10 en gris claro (igual que Figura 5).
  # Color literal (fuera de la escala de "colour"), igual que el azul.
  geom_point(data = d[!d$bajo_n, ], aes(x = proporcion, y = variable, size = n),
             color = "#2E75B6", alpha = 0.55) +
  geom_point(data = d[d$bajo_n, ], aes(x = proporcion, y = variable, size = n),
             color = "#BBBBBB", alpha = 0.55) +
  geom_segment(data = resumen,
               aes(x = media, xend = media, colour = ETQ_MEDIA,
                   y = as.numeric(variable) - 0.32, yend = as.numeric(variable) + 0.32),
               linewidth = 1.1, lineend = "butt") +
  # v21 (cambio 2): numeros de IQR claramente separados del 100% (hueco de
  # 8 puntos porcentuales + el propio ancho del texto), con "IQR (pp)"
  # alineado encima, como cabecera de esa columna.
  geom_text(data = resumen, aes(x = X_IQR, y = variable, label = sprintf("%.0f", iqr)),
            hjust = 0.5, size = 8 / PT, color = "#666666", family = "Arial") +
  annotate("text", x = X_IQR, y = Inf, label = "IQR (pp)", hjust = 0.5, vjust = -0.6,
           size = 8 / PT, fontface = "bold", family = "Arial", color = "#1A1A1A") +
  # v21: leyenda de color con solo 2 entradas (cabe en una fila sin
  # cortarse). La clave del gris se integra en el TITULO de la leyenda de
  # tamanos (2a fila), en vez de como una 3a entrada de color -- asi queda
  # junto a "Respondents per territorial unit", sin riesgo de que se corte
  # por ancho de pagina.
  scale_colour_manual(name = NULL, breaks = c(ETQ_MEDIA, ETQ_IQR),
                      values = setNames(c("#000000", "#DDDDDD"), c(ETQ_MEDIA, ETQ_IQR))) +
  scale_size(range = c(1, 5), breaks = c(25, 100, 250),
             name = paste0("Respondents per territorial unit  (", ETQ_GREY, ")")) +
  # v21: los circulos de la leyenda de tamanos en el mismo azul y la misma
  # transparencia que los puntos reales de la figura.
  guides(colour = guide_legend(order = 1, nrow = 1,
                               override.aes = list(linewidth = c(1.6, 4.5))),
         size = guide_legend(order = 2, nrow = 1, title.position = "top",
                             override.aes = list(colour = "#2E75B6", alpha = 0.55))) +
  # v21: eje x "Respondents (%)".
  scale_x_continuous(limits = c(0, X_IQR + 10), breaks = c(0, 25, 50, 75, 100),
                     name = "Respondents (%)") +
  scale_y_discrete(drop = FALSE,
                   labels = function(x) ifelse(grepl("^__sep", x), "", x)) +
  labs(y = NULL) +
  coord_cartesian(clip = "off") +
  theme_minimal(base_size = 9) +
  # v21 (cambio 4): tamanos de letra para una figura de 170mm -> etiquetas
  # de indicadores y titulo del eje x a 9pt; numeros del eje y del IQR a
  # 8pt; cabeceras de dominio a 9pt negrita (vector `cara_y`).
  theme(text = element_text(family = "Arial", color = "#1A1A1A"),
        axis.title.x = element_text(size = 9),
        axis.text.x = element_text(size = 8),
        axis.text.y = element_text(size = 9, hjust = 0, face = cara_y),
        axis.ticks.y = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(color = "#F4F4F4"),
        plot.margin = margin(14, 6, 4, 6),
        legend.position = "bottom",
        legend.box = "vertical",
        legend.title = element_text(size = 8),
        legend.text = element_text(size = 8),
        legend.key.size = unit(3.2, "mm"),
        legend.spacing.x = unit(3, "mm"),
        legend.margin = margin(t = 1, b = 1),
        legend.box.spacing = unit(2, "mm"))

# ---------- exportar: solo PDF vectorial y TIFF 300ppp, 170mm de ancho ----------
# v21 (cambio 7): mas alto que antes -- ahora hay 17 filas (10 indicadores
# + 4 cabeceras + 3 separadores) en un unico panel, en vez de reparado
# entre 4 paneles; sin esto los circulos de filas contiguas se tocaban.
# v21 (dominio Training): con el nuevo dominio son 22 filas (13 indicadores
# + 5 cabeceras + 4 separadores); altura escalada en la misma proporcion
# (150mm * 22/17) para que los circulos sigan sin tocarse entre filas.
ANCHO_MM  <- 170
ALTO_MM   <- 194

ggsave(file.path(DIR_OUT, "Figure4.pdf"), fig,
       width = ANCHO_MM, height = ALTO_MM, units = "mm", device = "pdf")
ggsave(file.path(DIR_OUT, "Figure4.tiff"), fig,
       width = ANCHO_MM, height = ALTO_MM, units = "mm", dpi = 300,
       device = ragg::agg_tiff, compression = "lzw")
showtext_auto(FALSE)

cat("\nGuardadas:\n  ", file.path(DIR_OUT, "Figure4.pdf"),
    "\n  ", file.path(DIR_OUT, "Figure4.tiff"), "\n")

cat("\n== v21: valor nacional, IQR y unidades extremas por indicador ==\n")
tabla_resumen <- resumen %>%
  arrange(bloque, desc(iqr)) %>%
  rowwise() %>%
  mutate(
    unidad_baja = d$CCAA[d$variable == variable][which.min(d$proporcion[d$variable == variable])],
    valor_bajo  = min(d$proporcion[d$variable == variable]),
    unidad_alta = d$CCAA[d$variable == variable][which.max(d$proporcion[d$variable == variable])],
    valor_alto  = max(d$proporcion[d$variable == variable])) %>%
  ungroup()
for (i in seq_len(nrow(tabla_resumen))) {
  r <- tabla_resumen[i, ]
  cat(sprintf("%-42s nacional=%.1f%%  IQR=%.0fpp  min=%.1f%% (%s)  max=%.1f%% (%s)\n",
              as.character(r$variable), r$media, r$iqr,
              r$valor_bajo, as.character(r$unidad_baja),
              r$valor_alto, as.character(r$unidad_alta)))
}