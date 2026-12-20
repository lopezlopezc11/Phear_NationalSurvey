# =====================================================================
# Figure 1 v21 - Participant flow diagram
#
# No requiere objetos previos ni source() de ningun otro script. Las
# cifras de la columna principal (n=1092 y el desglose 572/333/187 por
# categoria profesional) se comprueban contra data/raw/Phear_NationalSurvey.xlsx
# al arrancar el script. El resto de cifras (1175 iniciados, 51 no
# enviados, 1124 enviados, 32 excluidos, su desglose 21/7/4 por categoria
# y los 4 motivos de exclusion) NO se pueden verificar con los datos de
# este proyecto -- el Excel solo contiene a los 1092 encuestados
# finalmente incluidos; no hay ningun registro de borradores no enviados
# ni de excluidos. Esas cifras se han tomado literalmente de lo indicado
# por la autora y se escriben tal cual en el diagrama.
#
# Mismo estilo/metodo de fuente que R/figura4_videolaringoscopio_v21.R:
# Arial via showtext sobre el pdf() base de R, PDF vectorial + TIFF
# 300ppp via ragg::agg_tiff.
#
# Escribe (solo si se ejecuta este script):
#   salidas_v21/figuras/Figure1.pdf
#   salidas_v21/figuras/Figure1.tiff
# =====================================================================

library(readxl); library(ggplot2); library(grid)
suppressMessages(library(showtext))

sysfonts::font_add("Arial",
  regular = "/System/Library/Fonts/Supplemental/Arial.ttf",
  bold    = "/System/Library/Fonts/Supplemental/Arial Bold.ttf")
showtext_auto()
showtext_opts(dpi = 300)

DIR_OUT <- "salidas_v21/figuras"
if (!dir.exists(DIR_OUT)) dir.create(DIR_OUT, recursive = TRUE)

# ---- 1. COMPROBACION DE LAS CIFRAS QUE SI ESTAN EN LOS DATOS ----
datos <- read_excel("data/raw/Phear_NationalSurvey.xlsx")
n_incluidos <- nrow(datos)
tab_cat <- table(datos$CATEGORIA)

cat("=== v21: comprobacion de cifras (Figura 1) ===\n")
cat(sprintf("Included in analysis: n=%d (figura dice 1092) -> %s\n",
            n_incluidos, ifelse(n_incluidos == 1092, "OK", "FALLA")))
cat(sprintf("Physicians: n=%d (figura dice 572) -> %s\n",
            tab_cat[["Médico/a"]], ifelse(tab_cat[["Médico/a"]] == 572, "OK", "FALLA")))
cat(sprintf("Nurses: n=%d (figura dice 333) -> %s\n",
            tab_cat[["Enfermero/a"]], ifelse(tab_cat[["Enfermero/a"]] == 333, "OK", "FALLA")))
cat(sprintf("EMTs: n=%d (figura dice 187) -> %s\n",
            tab_cat[["Técnico/a en emergencias sanitarias (TES)"]],
            ifelse(tab_cat[["Técnico/a en emergencias sanitarias (TES)"]] == 187, "OK", "FALLA")))
cat("\nNO verificables con los datos de este proyecto (no hay registro de\n",
    "borradores no enviados ni de excluidos en el Excel): 1175 iniciados,\n",
    "51 no enviados, 1124 enviados, 32 excluidos, su desglose 21/7/4 por\n",
    "categoria, y los 4 motivos de exclusion.\n", sep = "")

# ---- 2. GEOMETRIA DEL DIAGRAMA (unidades ~ mm) ----
MAIN_X <- 41; MAIN_W <- 80
SIDE_LEFT <- 88; SIDE_W1 <- 46; SIDE_W2 <- 66

Y1 <- 115; Y2 <- 90; Y3 <- 65; Y4 <- 40
H  <- 12          # alto de las cajas de 1 linea centrada
Y_SIDE1 <- (Y1 + Y2) / 2
Y_SIDE2 <- (Y2 + Y3) / 2

# v21 fix: el `size` de geom_text esta en mm, no en puntos -- hay que
# dividir por .pt (igual que en el resto de figuras v21), si no el texto
# sale enorme (8mm ~= 23pt en vez de 8pt). Mismo tamano (8pt) en TODAS
# las cajas, incluida "Excluded".
PT <- ggplot2::.pt
SIZE_PT <- 8
PAD_X <- 3   # margen interno horizontal para texto alineado a la izquierda
PAD_Y <- 2.5 # margen interno vertical (arriba/abajo del bloque de lineas

caja <- function(xc, yc, w, h, texto) {
  list(
    rect = data.frame(xmin = xc - w/2, xmax = xc + w/2,
                       ymin = yc - h/2, ymax = yc + h/2),
    text = data.frame(x = xc, y = yc, label = texto,
                       size = SIZE_PT / PT, hjust = 0.5, fontface = "plain"))
}

# Caja con varias lineas alineadas a la izquierda (la primera en negrita).
caja_lineas <- function(xleft, yc, w, lineas) {
  n <- length(lineas)
  paso <- (SIZE_PT / PT) * 1.25  # separacion vertical entre lineas (~interlineado 1.25)
  alto_texto <- paso * (n - 1)
  h <- alto_texto + 2 * PAD_Y
  ys <- seq(yc + alto_texto / 2, yc - alto_texto / 2, length.out = n)
  list(
    rect = data.frame(xmin = xleft, xmax = xleft + w,
                       ymin = yc - h / 2, ymax = yc + h / 2),
    text = data.frame(x = xleft + PAD_X, y = ys, label = lineas,
                       size = SIZE_PT / PT, hjust = 0,
                       fontface = c("bold", rep("plain", n - 1))),
    h = h)
}

b1 <- caja(MAIN_X, Y1, MAIN_W, H, "Questionnaires started (n=1175)")
b2 <- caja(MAIN_X, Y2, MAIN_W, H, "Questionnaires submitted (n=1124)")
b3 <- caja(MAIN_X, Y3, MAIN_W, H, "Included in analysis (n=1092)")
b4 <- caja(MAIN_X, Y4, MAIN_W, H,
           "Physicians (n=572) · Nurses (n=333) · EMTs (n=187)")

s1 <- caja(SIDE_LEFT + SIDE_W1 / 2, Y_SIDE1, SIDE_W1, H,
           "Not submitted (saved as draft)\n(n=51)")

s2 <- caja_lineas(SIDE_LEFT, Y_SIDE2, SIDE_W2, c(
  "Excluded (n=32)",
  "Hospital setting only: 21",
  "Primary care without emergency duties: 3",
  "Private services: 7",
  "Implausible responses: 1",
  "Physicians 21, nurses 7, EMTs 4"))

rects <- do.call(rbind, lapply(list(b1, b2, b3, b4, s1, s2), `[[`, "rect"))
texts <- do.call(rbind, lapply(list(b1, b2, b3, b4, s1, s2), `[[`, "text"))

flechas_principales <- data.frame(
  x = MAIN_X, xend = MAIN_X,
  y    = c(Y1 - H/2, Y2 - H/2, Y3 - H/2),
  yend = c(Y2 + H/2, Y3 + H/2, Y4 + H/2))

flechas_lado <- data.frame(
  x = MAIN_X, xend = SIDE_LEFT,
  y    = c(Y_SIDE1, Y_SIDE2),
  yend = c(Y_SIDE1, Y_SIDE2))

FLECHA <- arrow(length = unit(1.8, "mm"), type = "closed")

# v21: margen inferior recortado -- el limite y inferior se ajusta justo
# por debajo de la caja 4 (la ultima), no a un valor arbitrario.
Y_MIN <- Y4 - H/2 - 4
Y_MAX <- Y1 + H/2 + 4
X_MAX <- SIDE_LEFT + SIDE_W2 + 4

fig1 <- ggplot() +
  geom_segment(data = flechas_principales, aes(x = x, xend = xend, y = y, yend = yend),
               linewidth = 0.45, colour = "#1A1A1A", arrow = FLECHA) +
  geom_segment(data = flechas_lado, aes(x = x, xend = xend, y = y, yend = yend),
               linewidth = 0.45, colour = "#1A1A1A", arrow = FLECHA) +
  geom_rect(data = rects, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            fill = "white", colour = "#1A1A1A", linewidth = 0.4) +
  geom_text(data = texts,
            aes(x = x, y = y, label = label, size = size, hjust = hjust, fontface = fontface),
            family = "Arial", colour = "#1A1A1A", lineheight = 0.95) +
  scale_size_identity() +
  coord_cartesian(xlim = c(0, X_MAX), ylim = c(Y_MIN, Y_MAX), expand = FALSE) +
  theme_void() +
  theme(plot.margin = margin(4, 4, 2, 4))

ANCHO_MM <- round(X_MAX)
ALTO_MM  <- round((Y_MAX - Y_MIN) * 1.1)

ggsave(file.path(DIR_OUT, "Figure1.pdf"), fig1,
       width = ANCHO_MM, height = ALTO_MM, units = "mm", device = "pdf")
ggsave(file.path(DIR_OUT, "Figure1.tiff"), fig1,
       width = ANCHO_MM, height = ALTO_MM, units = "mm", dpi = 300,
       device = ragg::agg_tiff, compression = "lzw")
showtext_auto(FALSE)

cat("\nGuardadas:\n  ", file.path(DIR_OUT, "Figure1.pdf"),
    "\n  ", file.path(DIR_OUT, "Figure1.tiff"), "\n")
