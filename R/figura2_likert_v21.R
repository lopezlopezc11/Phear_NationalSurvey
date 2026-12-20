# =====================================================================
# Figure 2 v21 - Self-reported confidence and preparedness levels
#
# No se ejecuta/source() NationalSurvey_Analisis.R (reescribiria Figure2/3
# como efecto secundario). Este script carga solo lo necesario: los datos
# crudos y la columna CAT; las 5 variables Likert (PREPARACION_VAD,
# CONFI_DSG, CONFI_IOT_PCR, CONFI_IOT_CRITIC, CONFI_CRICO) ya son
# numericas 1-5 en el Excel, sin recodificar.
#
# Bloque de origen: NationalSurvey_Analisis.R, seccion 14 ("FIGURA 2 -
# Likert divergente"), paneles A-E:
#   A. PREPARACION_VAD    - Preparedness for difficult airway management
#   B. CONFI_DSG           - Confidence in supraglottic devices
#   C. CONFI_IOT_PCR        - Confidence in intubation during cardiac arrest
#   D. CONFI_IOT_CRITIC     - Confidence in intubation in critically ill
#                             non-arrest patients
#   E. CONFI_CRICO          - Confidence in cricothyroidotomy
#
# Mismo metodo de fuente (Arial via showtext) y mismo estilo (tamanos,
# margenes, exportacion) que R/figura5_videolaringoscopio_v21.R.
#
# v21, cambios:
#   1) "Total" -> "Physicians and nurses" en los 5 paneles; base medicos+
#      enfermeras (n=905). El script original YA restringia toda la
#      figura a datos_fig <- datos[med_enf_idx,], asi que el "Total"
#      actual ya era n=905 sin TES: es un cambio de etiqueta, no de base.
#   2) Los TES aparecen SOLO en el panel B (dispositivos supraglóticos),
#      fila propia "EMTs". Verificado que NationalSurvey_Analisis.R no
#      fuerza CONFI_DSG a NA para TES (si fuerza a NA, en cambio,
#      CRITIC_1ºDISPO, SEDAN_*, RM_*, ESCALA_*, etc.) -- los TES
#      respondieron esa pregunta de verdad.
#   3) Cada fila lleva su n en la etiqueta ("Physicians (n=572)"),
#      calculado sobre las respuestas validas de ESE panel (sin NA).
#   4) Etiquetas de porcentaje sin decimales, sin cortar, y no se
#      muestran si el segmento queda por debajo del 5%.
#   5) Rotulos A-E en negrita, habilidad en ingles britanico, sin titulo
#      dentro de la imagen. Sin "EAM" en ningun texto (no aparecia ya en
#      los rotulos de panel).
#   6) Leyenda de la escala 1-5 una sola vez, debajo de la figura. Texto
#      de los extremos PROVISIONAL (ver vector mas abajo).
#   7) PDF vectorial + TIFF 300ppp, unicamente en salidas_v21/figuras/
#      Figure2.pdf y Figure2.tiff.
#
# REQUIERE: nada del entorno -- este script carga sus propios datos.
# =====================================================================

library(dplyr); library(tidyr); library(ggplot2); library(patchwork)
suppressMessages(library(showtext))

sysfonts::font_add("Arial",
  regular = "/System/Library/Fonts/Supplemental/Arial.ttf",
  bold    = "/System/Library/Fonts/Supplemental/Arial Bold.ttf")
showtext_auto()
showtext_opts(dpi = 300)

DIR_OUT <- "salidas_v21/figuras"
if (!dir.exists(DIR_OUT)) dir.create(DIR_OUT, recursive = TRUE)

# v21: etiquetas neutras (sin "Very low"/"Very high"), porque el panel A
# usa una escala de acuerdo y los paneles B-E una escala de confianza; el
# significado de los extremos va en el pie de figura del manuscrito, no
# en la leyenda de colores.
ESCALA_1_5 <- c("1" = "1", "2" = "2", "3" = "3", "4" = "4", "5" = "5")

# ---- carga minima de datos ----
datos <- readxl::read_excel("data/raw/Phear_NationalSurvey.xlsx")
datos$CAT <- dplyr::recode(datos$CATEGORIA,
  "Médico/a" = "Physician", "Enfermero/a" = "Nurse",
  "Técnico/a en emergencias sanitarias (TES)" = "EMT")
med_enf_idx <- datos$CATEGORIA %in% c("Médico/a", "Enfermero/a")
datos_fig <- datos[med_enf_idx, ]

colores <- c("1" = "#B2182B", "2" = "#EF8A62", "3" = "#BABABA",
            "4" = "#92C5DE", "5" = "#2166AC")

# ---- verificacion en consola: n valido, % 1-2 y % 4-5 con Wilson (sin
# correccion de continuidad), por panel y grupo ----
wilson <- function(x, n) {
  if (n == 0) return(c(pct = NA, lo = NA, hi = NA))
  z <- 1.96; p <- x / n
  ce <- (p + z^2/(2*n)) / (1 + z^2/n)
  hf <- z * sqrt(p*(1-p)/n + z^2/(4*n^2)) / (1 + z^2/n)
  c(pct = p*100, lo = max(0, (ce-hf)*100), hi = min(100, (ce+hf)*100))
}
paneles_def <- list(
  A = list(var = "PREPARACION_VAD", titulo = "Preparedness for difficult airway management", emt = FALSE),
  B = list(var = "CONFI_DSG",        titulo = "Confidence in supraglottic devices", emt = TRUE),
  C = list(var = "CONFI_IOT_PCR",     titulo = "Confidence in intubation during cardiac arrest", emt = FALSE),
  D = list(var = "CONFI_IOT_CRITIC",  titulo = "Confidence in intubation in critically ill non-arrest patients", emt = FALSE),
  E = list(var = "CONFI_CRICO",       titulo = "Confidence in cricothyroidotomy", emt = FALSE)
)

cat("== v21: n valido, % confianza baja/muy baja (1-2) y alta/muy alta (4-5), IC95% Wilson ==\n")
for (p in names(paneles_def)) {
  v <- paneles_def[[p]]$var
  cat(sprintf("\n--- Panel %s (%s) ---\n", p, v))
  grupos <- list(Physician = datos$CAT == "Physician",
                 Nurse     = datos$CAT == "Nurse",
                 `Physicians and nurses` = datos$CAT %in% c("Physician", "Nurse"))
  if (paneles_def[[p]]$emt) grupos$EMT <- datos$CAT == "EMT"
  for (g in names(grupos)) {
    x <- as.numeric(datos[[v]][grupos[[g]]]); x <- x[!is.na(x)]
    n <- length(x)
    w_lo <- wilson(sum(x <= 2), n); w_hi <- wilson(sum(x >= 4), n)
    cat(sprintf("%-22s n=%3d   1-2: %.1f%% [%.1f-%.1f]   4-5: %.1f%% [%.1f-%.1f]\n",
                g, n, w_lo["pct"], w_lo["lo"], w_lo["hi"], w_hi["pct"], w_hi["lo"], w_hi["hi"]))
  }
}
cat("\n== v21: comprobacion puntual pedida ==\n")
x_e <- as.numeric(datos$CONFI_CRICO[datos$CAT == "Nurse"]); x_e <- x_e[!is.na(x_e)]
w <- wilson(sum(x_e <= 2), length(x_e))
cat(sprintf("Cricothyroidotomy, Nurse, 1-2: %.1f%% (esperado 79.0%%)\n", w["pct"]))
x_m <- as.numeric(datos$CONFI_CRICO[datos$CAT == "Physician"]); x_m <- x_m[!is.na(x_m)]
w <- wilson(sum(x_m <= 2), length(x_m))
cat(sprintf("Cricothyroidotomy, Physician, 1-2: %.1f%% (esperado 48.3%%)\n", w["pct"]))
x_t <- as.numeric(datos$CONFI_DSG[datos$CAT == "EMT"]); x_t <- x_t[!is.na(x_t)]
w <- wilson(sum(x_t >= 4), length(x_t))
cat(sprintf("Supraglottic devices, EMT, 4-5: %.1f%% [%.1f-%.1f] (para el texto)\n",
            w["pct"], w["lo"], w["hi"]))

# ---- construccion de los paneles ----
calc_likert <- function(var, grupos_idx) {
  bind_rows(lapply(names(grupos_idx), function(g) {
    x <- as.numeric(datos[[var]][grupos_idx[[g]]])
    x <- x[!is.na(x)]
    n <- length(x)
    data.frame(grupo = sprintf("%s (n=%d)", g, n),
               valor = as.character(x), stringsAsFactors = FALSE) %>%
      count(grupo, valor) %>%
      mutate(pct = n / sum(n) * 100)
  }))
}

hacer_panel <- function(letra, umbral = 8) {
  info <- paneles_def[[letra]]
  grupos_idx <- list(Physicians = datos$CAT == "Physician",
                     Nurses     = datos$CAT == "Nurse",
                     `Physicians and nurses` = datos$CAT %in% c("Physician", "Nurse"))
  if (info$emt) grupos_idx$EMTs <- datos$CAT == "EMT"
  etiquetas_grupo <- vapply(names(grupos_idx), function(g) {
    n <- sum(!is.na(as.numeric(datos[[info$var]][grupos_idx[[g]]])))
    sprintf("%s (n=%d)", g, n)
  }, character(1))

  df <- calc_likert(info$var, grupos_idx) %>%
    mutate(grupo = factor(grupo, levels = etiquetas_grupo),
           valor = factor(valor, levels = as.character(1:5)))

  df_wide <- df %>%
    select(grupo, valor, pct) %>%
    pivot_wider(names_from = valor, values_from = pct, values_fill = 0, names_prefix = "v")
  for (col in paste0("v", 1:5)) if (!col %in% names(df_wide)) df_wide[[col]] <- 0

  # v21 (retoque 1): orden de filas de arriba a abajo = Physicians, Nurses,
  # [hueco], Physicians and nurses, [hueco] EMTs (solo panel B). Como
  # coord_flip() pone el x mayor arriba, se asignan posiciones de abajo a
  # arriba con un hueco mayor (GAP) antes de "Physicians and nurses" y,
  # en el panel B, otro antes de "EMTs".
  NORMAL <- 0.2; GAP <- 0.45
  pos_3 <- c(`Physicians and nurses` = 1.00, Nurses = 1.00 + GAP,
             Physicians = 1.00 + GAP + NORMAL)
  pos_4 <- c(EMTs = 1.00, `Physicians and nurses` = 1.00 + GAP,
             Nurses = 1.00 + 2 * GAP, Physicians = 1.00 + 2 * GAP + NORMAL)
  posiciones <- if (info$emt) pos_4 else pos_3
  nombre_base <- sub(" \\(n=\\d+\\)$", "", df_wide$grupo)
  df_wide$x <- unname(posiciones[nombre_base])

  df_wide <- df_wide %>% mutate(
    v1_ymin = -v3/2 - v2 - v1, v1_ymax = -v3/2 - v2,
    v2_ymin = -v3/2 - v2,      v2_ymax = -v3/2,
    v3_ymin = -v3/2,            v3_ymax =  v3/2,
    v4_ymin =  v3/2,            v4_ymax =  v3/2 + v4,
    v5_ymin =  v3/2 + v4,       v5_ymax =  v3/2 + v4 + v5)

  etiq <- bind_rows(
    df_wide %>% transmute(x, grupo, pct=v1, ymin=v1_ymin, ymax=v1_ymax, fill="1"),
    df_wide %>% transmute(x, grupo, pct=v2, ymin=v2_ymin, ymax=v2_ymax, fill="2"),
    df_wide %>% transmute(x, grupo, pct=v3, ymin=v3_ymin, ymax=v3_ymax, fill="3"),
    df_wide %>% transmute(x, grupo, pct=v4, ymin=v4_ymin, ymax=v4_ymax, fill="4"),
    df_wide %>% transmute(x, grupo, pct=v5, ymin=v5_ymin, ymax=v5_ymax, fill="5")) %>%
    mutate(ymid = (ymin+ymax)/2,
           # v21 (retoque 3): enteros, sin decimales; se omite si <8%.
           label = ifelse(pct >= umbral, sprintf("%.0f%%", pct), ""))

  # v21 (retoque 4): numeros del eje x solo en el panel E.
  eje_x_texto <- if (letra == "E") element_text(size = 8) else element_blank()

  ggplot(etiq) +
    geom_rect(aes(xmin = x - 0.08, xmax = x + 0.08, ymin = ymin, ymax = ymax, fill = fill)) +
    geom_text(data = etiq %>% filter(label != ""),
              aes(x = x, y = ymid, label = label),
              size = 7 / ggplot2::.pt, family = "Arial", color = "white", fontface = "bold") +
    # v21 (retoque 2): se elimina la linea vertical discontinua del 0%.
    coord_flip() +
    scale_fill_manual(values = colores, drop = FALSE) +
    scale_x_continuous(breaks = df_wide$x, labels = df_wide$grupo,
                       limits = c(min(df_wide$x) - 0.15, max(df_wide$x) + 0.15), expand = c(0,0)) +
    scale_y_continuous(limits = c(-100, 100), breaks = c(-100,-50,0,50,100),
                       labels = c("100%","50%","0%","50%","100%")) +
    # v21 (cambio 5): rotulo A-E en negrita + habilidad, sin titulo general.
    labs(title = paste0(letra, ". ", info$titulo), x = NULL, y = NULL) +
    theme_minimal(base_size = 9) +
    theme(text = element_text(family = "Arial", color = "#1A1A1A"),
          legend.position = "none",
          panel.grid.minor = element_blank(),
          panel.grid.major.y = element_blank(),
          plot.title = element_text(size = 9, face = "bold", hjust = 0, margin = margin(b = 2)),
          axis.text.y = element_text(size = 8),
          axis.text.x = eje_x_texto,
          plot.margin = margin(t = 3, b = 3, l = 4, r = 8))
}

pA <- hacer_panel("A"); pB <- hacer_panel("B"); pC <- hacer_panel("C")
pD <- hacer_panel("D"); pE <- hacer_panel("E")

# ---- leyenda de la escala 1-5, una sola vez, debajo de la figura ----
df_leyenda <- data.frame(x = 1:5, fill = unname(colores), label = unname(ESCALA_1_5))
leyenda <- ggplot(df_leyenda) +
  geom_tile(aes(x = x, y = 1, fill = fill), width = 0.8, height = 0.4) +
  geom_text(aes(x = x, y = 0.6, label = label), size = 7 / ggplot2::.pt,
            family = "Arial", vjust = 1) +
  scale_fill_identity() +
  scale_x_continuous(limits = c(0.4, 5.6)) +
  scale_y_continuous(limits = c(0.1, 1.3)) +
  theme_void() +
  theme(plot.margin = margin(t = 4, b = 2))

# ---- union de paneles (B algo mas alto: 4 filas en vez de 3) ----
fig <- (pA / pB / pC / pD / pE / leyenda) +
  plot_layout(heights = c(3, 4, 3, 3, 3, 0.9))

ANCHO_MM <- 170
ALTO_MM  <- 200

ggsave(file.path(DIR_OUT, "Figure2.pdf"), fig,
       width = ANCHO_MM, height = ALTO_MM, units = "mm", device = "pdf")
ggsave(file.path(DIR_OUT, "Figure2.tiff"), fig,
       width = ANCHO_MM, height = ALTO_MM, units = "mm", dpi = 300,
       device = ragg::agg_tiff, compression = "lzw")
showtext_auto(FALSE)

cat("\nGuardadas:\n  ", file.path(DIR_OUT, "Figure2.pdf"),
    "\n  ", file.path(DIR_OUT, "Figure2.tiff"), "\n")
