# =====================================================================
# Figure 5 v21 - Videolaryngoscope: availability vs. reported use (FPS
# facilitator), by territorial unit
#
# Copia de R/figura_dumbbell_vl.R (no se modifica el original; es el
# script activo -- usa `datos_t2`, n=905 -- frente a
# output/figura_dumbbell_vl_2.R, una version antigua que lee de un csv y
# escribe Fig3_dumbbell_VL.pdf, no Figure4). Ninguno de los dos escribe
# "Figure_6.pdf"; el nombre actual es Figure4_dumbbell_VL.pdf.
#
# Mismo estilo que R/figura4_dominios_v21.R: Arial via showtext (cairo_pdf
# no funciona en esta maquina sin XQuartz, ver nota tecnica mas abajo),
# tamanos de letra, grises, margenes.
#
# v21, cambios:
#   1) Base: datos_t2 (medicos+enfermeras, n=905). Disponibilidad
#      (DISPO_VL) y uso como facilitador de FPS (USO_VL), mismo
#      denominador que la Tabla S3 (sin excluir nada).
#   2) 18 filas (17 CCAA + Ceuta y Melilla), orden descendente por brecha
#      (disponibilidad - uso), nombres en ingles de la Tabla S4 + n detras
#      ("Asturias (n=13)").
#   3) Leyenda dentro de la figura: "Availability" (circulo abierto) y
#      "Reported use (FPS facilitator)" (circulo relleno).
#   4) Valor de la brecha en pp a la derecha, entero, con "Gap (pp)" como
#      cabecera de columna (no en el nombre del eje x) -- igual que la
#      columna IQR de la Figura 4.
#   5) Unidades con n<10 (Canary Islands, Ceuta and Melilla) en gris claro
#      (puntos, linea y valor de la brecha); Asturias (n=13) con color
#      normal. Clave breve dentro de la figura: "Grey: fewer than 10
#      respondents".
#   6) Eje x de 0 a 100, "Respondents (%)". Sin titulo dentro de la
#      imagen. Sin "EAM" en ningun texto (no aparecia ya). Ortografia
#      britanica.
#   7) PDF vectorial + TIFF 300ppp, unicamente en salidas_v21/figuras/
#      Figure5.pdf y Figure5.tiff.
#
# v21 nota tecnica (punto 7 de la conversacion): se pidio cairo_pdf() con
# Arial incrustada verificable con pdffonts. cairo_pdf() no funciona en
# esta maquina (falta XQuartz: "failed to load cairo DLL", comprobado de
# nuevo antes de escribir este script) y pdffonts no esta instalado
# (poppler, via Homebrew -- que tampoco esta instalado). Se opto por NO
# instalar nada y usar el mismo metodo que la Figura 4: showtext sobre el
# pdf() base de R. El texto queda como trazos vectoriales con el aspecto
# de Arial, no como fuente embebida con ese nombre (pdffonts no la
# encontraria, aunque no se pueda probar aqui). Es exactamente el mismo
# metodo con el que se genero Figure4.pdf (confirmado leyendo ese script).
#
# REQUIERE en el entorno el objeto `datos_t2` (medicos + enfermeria,
# n=905, con columna CCAA).
# =====================================================================

library(dplyr); library(tidyr); library(ggplot2)
suppressMessages(library(showtext))

sysfonts::font_add("Arial",
  regular = "/System/Library/Fonts/Supplemental/Arial.ttf",
  bold    = "/System/Library/Fonts/Supplemental/Arial Bold.ttf")
showtext_auto()
showtext_opts(dpi = 300)

DIR_OUT <- "salidas_v21/figuras"
if (!dir.exists(DIR_OUT)) dir.create(DIR_OUT, recursive = TRUE)

# Nombres publicables en ingles, igual que en tabla_S3_v21.R / tabla_S4_v21.R.
UNIDADES_EN <- c(
  "Andalucía" = "Andalusia", "Aragón" = "Aragon", "Asturias" = "Asturias",
  "Baleares" = "Balearic Islands", "C. Valenciana" = "Valencian Community",
  "Canarias" = "Canary Islands", "Cantabria" = "Cantabria",
  "Castilla y León" = "Castile and León", "Castilla-La Mancha" = "Castile-La Mancha",
  "Cataluña" = "Catalonia", "Ceuta y Melilla" = "Ceuta and Melilla",
  "Extremadura" = "Extremadura", "Galicia" = "Galicia", "La Rioja" = "La Rioja",
  "Madrid" = "Madrid", "Murcia" = "Murcia", "Navarra" = "Navarre",
  "País Vasco" = "Basque Country")

# v21 (cambio 1 y 2): mismo denominador que la Tabla S3 (datos_t2, n=905,
# sin excluir "not applicable", pues DISPO_VL/USO_VL son Si/No directos).
vl <- datos_t2 %>%
  group_by(CCAA) %>%
  summarise(n = n(),
            disponibilidad = mean(DISPO_VL == "Yes") * 100,
            uso            = mean(USO_VL   == "Yes") * 100,
            .groups = "drop") %>%
  mutate(brecha = disponibilidad - uso,
         bajo_n = n < 10,
         etiqueta = paste0(UNIDADES_EN[as.character(CCAA)], " (n=", n, ")")) %>%
  arrange(desc(brecha))

cat("== v21: comprobacion de las cifras (disponibilidad / uso / brecha) ==\n")
chk <- vl %>% select(CCAA, n, disponibilidad, uso, brecha) %>%
  mutate(across(c(disponibilidad, uso, brecha), ~round(., 1)))
print(as.data.frame(chk), row.names = FALSE)

esperado <- data.frame(
  CCAA     = c("C. Valenciana", "Baleares", "Extremadura", "Asturias", "País Vasco", "Navarra"),
  disp_esp = c(85.9, 100, 71.4, 92.3, 89.5, 90.0),
  uso_esp  = c(25.0, 43.5, 19.0, 30.8, 75.4, 76.7),
  n_esp    = c(64L, 23L, 21L, 13L, 57L, 30L),
  stringsAsFactors = FALSE)
cat("\n== v21: comprobacion contra las cifras pedidas ==\n")
for (i in seq_len(nrow(esperado))) {
  r <- esperado[i, ]
  f <- vl[vl$CCAA == r$CCAA, ]
  ok_d <- abs(round(f$disponibilidad, 1) - r$disp_esp) < 0.05
  ok_u <- abs(round(f$uso, 1) - r$uso_esp) < 0.05
  ok_n <- f$n == r$n_esp
  cat(sprintf("%-16s disp=%.1f(%s) uso=%.1f(%s) n=%d(%s)\n",
              r$CCAA, f$disponibilidad, ifelse(ok_d, "OK", "FALLA"),
              f$uso, ifelse(ok_u, "OK", "FALLA"),
              f$n, ifelse(ok_n, "OK", "FALLA")))
}
cat(sprintf("\nCastile and León disponibilidad: %.1f (esperado 23.3), n=%d (esperado 60)\n",
            vl$disponibilidad[vl$CCAA == "Castilla y León"],
            vl$n[vl$CCAA == "Castilla y León"]))
cat("\nUnidades con n<10 (en gris claro):\n")
print(vl$etiqueta[vl$bajo_n])
cat("suma n:", sum(vl$n), "(esperado 905)\n")

niveles_y <- rev(vl$etiqueta)
vl$etiqueta <- factor(vl$etiqueta, levels = niveles_y)

vl_long <- vl %>%
  select(etiqueta, disponibilidad, uso, bajo_n) %>%
  pivot_longer(c(disponibilidad, uso), names_to = "tipo", values_to = "pct")
# v21 (retoque 3): nivel adicional, sin datos, solo para que la clave del
# gris aparezca como tercera entrada de ESTA MISMA leyenda (misma fila, a
# la derecha, mismo tamano de letra que "Availability"/"Reported use").
vl_long$tipo <- factor(vl_long$tipo, levels = c("disponibilidad", "uso", "nota"))

# v21: colores literales (no un color mapeado con leyenda formal): azul de
# la Figura 4 para filas normales, gris claro para n<10. El "Gap (pp)" ya
# no es un gradiente de color (como en el script original) sino una
# columna de texto, igual que el IQR de la Figura 4.
COL_NORMAL <- "#2E75B6"
COL_BAJO_N <- "#BBBBBB"
vl$color_fila <- ifelse(vl$bajo_n, COL_BAJO_N, COL_NORMAL)
vl_long$color_fila <- ifelse(vl_long$bajo_n, COL_BAJO_N, COL_NORMAL)

PT <- ggplot2::.pt
X_GAP <- 108

fig <- ggplot() +
  geom_segment(data = vl, aes(y = etiqueta, yend = etiqueta, x = uso, xend = disponibilidad,
                              colour = color_fila), linewidth = 1.6, lineend = "round") +
  geom_point(data = vl_long, aes(x = pct, y = etiqueta, shape = tipo, colour = color_fila),
             size = 2.6, fill = "white", stroke = 0.9) +
  # v21 (cambio 4; retoque 2): valor de la brecha a la derecha, entero y
  # sin signo "+", con "Gap (pp)" como cabecera de columna (no en el eje x).
  geom_text(data = vl, aes(x = X_GAP, y = etiqueta, label = sprintf("%.0f", brecha),
                           colour = color_fila),
            hjust = 0.5, size = 8 / PT, family = "Arial") +
  annotate("text", x = X_GAP, y = Inf, label = "Gap (pp)", hjust = 0.5, vjust = -0.6,
           size = 8 / PT, fontface = "bold", family = "Arial", color = "#1A1A1A") +
  scale_colour_identity() +
  # v21 (retoque 3): la clave del gris ("Grey: fewer than 10 respondents")
  # se añade como tercera entrada de esta leyenda (nivel "nota", sin
  # datos), en vez de un annotate() aparte -- asi queda en la misma fila,
  # a la derecha de "Availability"/"Reported use", con el mismo tamano de
  # letra (legend.text, mas abajo).
  scale_shape_manual(values = c(disponibilidad = 21, uso = 19, nota = NA),
                     labels = c("Availability", "Reported use (FPS facilitator)",
                                "Grey: fewer than 10 respondents"),
                     drop = FALSE, name = NULL) +
  # v21 (cambio 6): eje x 0-100, "Respondents (%)"; sin titulo en la imagen.
  scale_x_continuous(limits = c(0, X_GAP + 10), breaks = c(0, 25, 50, 75, 100),
                     name = "Respondents (%)") +
  labs(y = NULL) +
  coord_cartesian(clip = "off", ylim = c(0.5, length(niveles_y) + 0.5)) +
  theme_minimal(base_size = 9) +
  theme(text = element_text(family = "Arial", color = "#1A1A1A"),
        axis.title.x = element_text(size = 9),
        axis.text.x = element_text(size = 8),
        axis.text.y = element_text(size = 9, hjust = 0),
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(color = "#F4F4F4"),
        plot.margin = margin(14, 6, 16, 6),
        legend.position = "bottom",
        legend.title = element_text(size = 8),
        legend.text = element_text(size = 8),
        legend.key.size = unit(3.2, "mm"))

ANCHO_MM <- 170
ALTO_MM  <- 130

ggsave(file.path(DIR_OUT, "Figure5.pdf"), fig,
       width = ANCHO_MM, height = ALTO_MM, units = "mm", device = "pdf")
ggsave(file.path(DIR_OUT, "Figure5.tiff"), fig,
       width = ANCHO_MM, height = ALTO_MM, units = "mm", dpi = 300,
       device = ragg::agg_tiff, compression = "lzw")
showtext_auto(FALSE)

cat("\nGuardadas:\n  ", file.path(DIR_OUT, "Figure5.pdf"),
    "\n  ", file.path(DIR_OUT, "Figure5.tiff"), "\n")
