# =====================================================================
# Figure S1 v21 - Geographic representativeness: physician sample vs.
# official national workforce, by territorial unit
#
# Reemplaza a R/figura_representatividad.R (ese script leia de
# output/representatividad_ccaa.csv, un CSV ya calculado). Esta version
# no hace source() de NationalSurvey_Analisis.R ni de
# representatividad.R: carga solo data/raw/Phear_NationalSurvey.xlsx y
# data/plantilla_ministerio.csv, y reconstruye muestra_ccaa con la misma
# derivacion de CCAA (provincia -> CCAA) usada en el resto de scripts
# v21, igual que R/tabla_S4_v21.R (verificado: Pearson r=0.92 con todas
# las CCAA).
#
# Mismo estilo/metodo de fuente que R/figura4_videolaringoscopio_v21.R:
# Arial via showtext sobre el pdf() base de R, PDF vectorial + TIFF
# 300ppp via ragg::agg_tiff.
#
# v21, cambios:
#   1) Las etiquetas numericas del recuadro de detalle (15/16/17 se
#      solapaban) se separan con ggrepel (paquete instalado para esto).
#   2) Junto a "Pearson r = 0.92" se anade una segunda linea: "r = 0.77
#      excluding Andalusia; Spearman rho = 0.72".
#   3) Nombres de comunidades autonomas en ingles (UNIDADES_EN, igual
#      que en la Tabla S4).
#   4) Sin titulo dentro de la imagen (se mantiene el rotulo "Detail:
#      0-8% region" del propio recuadro, que es parte del contenido del
#      inset, no un titulo de la figura).
#
# Escribe (solo si se ejecuta este script):
#   salidas_v21/figuras/FigureS1.pdf
#   salidas_v21/figuras/FigureS1.tiff
# =====================================================================

library(readxl); library(dplyr); library(ggplot2); library(patchwork)
library(ggrepel)
suppressMessages(library(showtext))

sysfonts::font_add("Arial",
  regular = "/System/Library/Fonts/Supplemental/Arial.ttf",
  bold    = "/System/Library/Fonts/Supplemental/Arial Bold.ttf")
showtext_auto()
showtext_opts(dpi = 300)

DIR_OUT <- "salidas_v21/figuras"
if (!dir.exists(DIR_OUT)) dir.create(DIR_OUT, recursive = TRUE)

# ---- 1. CARGA MINIMA DE DATOS ----
datos <- read_excel("data/raw/Phear_NationalSurvey.xlsx")

# Misma derivacion CCAA que en R/NationalSurvey_Analisis.R (lineas
# 121-144) / R/figura3_dominios_v21.R.
datos$CCAA <- dplyr::case_when(
  datos$PROVINCIA %in% c("Madrid")                                             ~ "Madrid",
  datos$PROVINCIA %in% c("Guadalajara","Toledo","Ciudad Real","Cuenca","Albacete") ~ "Castilla-La Mancha",
  datos$PROVINCIA %in% c("Málaga","Sevilla","Almería","Huelva",
                         "Cádiz","Córdoba","Granada","Jaén")                   ~ "Andalucía",
  datos$PROVINCIA %in% c("Barcelona","Tarragona","Girona","Lérida")            ~ "Cataluña",
  datos$PROVINCIA %in% c("Vizcaya","Guipúzcoa","Álava")                        ~ "País Vasco",
  datos$PROVINCIA %in% c("Murcia")                                             ~ "Murcia",
  datos$PROVINCIA %in% c("Navarra")                                            ~ "Navarra",
  datos$PROVINCIA %in% c("Rioja, La")                                          ~ "La Rioja",
  datos$PROVINCIA %in% c("Asturias")                                           ~ "Asturias",
  datos$PROVINCIA %in% c("Valencia","Alicante","Castellón")                    ~ "C. Valenciana",
  datos$PROVINCIA %in% c("Baleares, Islas")                                    ~ "Baleares",
  datos$PROVINCIA %in% c("A Coruña","Pontevedra","Orense","Lugo")              ~ "Galicia",
  datos$PROVINCIA %in% c("Palencia","Burgos","Segovia","Zamora",
                         "Ávila","Salamanca","Valladolid","León")              ~ "Castilla y León",
  datos$PROVINCIA %in% c("Badajoz","Cáceres")                                  ~ "Extremadura",
  datos$PROVINCIA %in% c("Cantabria")                                          ~ "Cantabria",
  datos$PROVINCIA %in% c("Zaragoza","Huesca","Teruel")                         ~ "Aragón",
  datos$PROVINCIA %in% c("Palmas, Las","Santa Cruz de Tenerife")               ~ "Canarias",
  datos$PROVINCIA %in% c("Ceuta","Melilla")                                    ~ "Ceuta y Melilla",
  TRUE                                                                          ~ "Otras")

muestra_ccaa <- datos %>%
  filter(CATEGORIA == "Médico/a") %>%
  count(CCAA, name = "n_muestra")

plantilla_ministerio <- read.csv("data/plantilla_ministerio.csv", stringsAsFactors = FALSE)

UNIDADES_EN <- c(
  "Andalucía" = "Andalusia", "Aragón" = "Aragon", "Asturias" = "Asturias",
  "Baleares" = "Balearic Islands", "C. Valenciana" = "Valencian Community",
  "Canarias" = "Canary Islands", "Cantabria" = "Cantabria",
  "Castilla y León" = "Castile and León", "Castilla-La Mancha" = "Castile-La Mancha",
  "Cataluña" = "Catalonia", "Ceuta y Melilla" = "Ceuta and Melilla",
  "Extremadura" = "Extremadura", "Galicia" = "Galicia", "La Rioja" = "La Rioja",
  "Madrid" = "Madrid", "Murcia" = "Murcia", "Navarra" = "Navarre",
  "País Vasco" = "Basque Country")

d <- muestra_ccaa %>%
  full_join(plantilla_ministerio, by = "CCAA") %>%
  mutate(
    n_muestra    = ifelse(is.na(n_muestra), 0, n_muestra),
    pct_plantilla = n_plantilla / sum(n_plantilla) * 100,
    pct_muestra   = n_muestra   / sum(n_muestra)   * 100,
    CCAA_en = UNIDADES_EN[CCAA]) %>%
  arrange(desc(n_plantilla)) %>%
  mutate(num = row_number())

cat("N medicos (muestra):", sum(d$n_muestra), "(esperado 572)\n")

# ---- 2. COEFICIENTES DE CORRELACION (consola) ----
# IC95% de Spearman: transformacion de Fisher con la varianza de Bonett y
# Wright (2000) -- SE = sqrt((1 + rho^2/2) / (n-3)) -- en vez del SE de
# Pearson (1/sqrt(n-3)), que infraestima el error para Spearman.
bonett_wright_ci <- function(rho, n, conf = 0.95) {
  z  <- atanh(rho)
  se <- sqrt((1 + rho^2 / 2) / (n - 3))
  zc <- qnorm(1 - (1 - conf) / 2)
  tanh(c(z - zc * se, z + zc * se))
}

n_ccaa <- nrow(d)
ct_pearson      <- cor.test(d$pct_plantilla, d$pct_muestra, method = "pearson")
d_sin_and       <- d[d$CCAA != "Andalucía", ]
ct_pearson_sa   <- cor.test(d_sin_and$pct_plantilla, d_sin_and$pct_muestra, method = "pearson")
ct_spearman     <- suppressWarnings(
  cor.test(d$pct_plantilla, d$pct_muestra, method = "spearman"))
ci_spearman     <- bonett_wright_ci(unname(ct_spearman$estimate), n_ccaa)

cat("\n=== v21: comprobacion de n por coeficiente ===\n")
cat(sprintf("n=%d en Pearson (todas) y Spearman (todas) -> %s (esperado 18)\n",
            n_ccaa, ifelse(n_ccaa == 18, "OK", "FALLA")))
cat(sprintf("n=%d en Pearson excluding Andalusia -> %s (esperado 17)\n",
            nrow(d_sin_and), ifelse(nrow(d_sin_and) == 17, "OK", "FALLA")))

cat("\n=== v21: coeficientes de correlacion (representatividad geografica) ===\n")
cat(sprintf("Pearson r (todas, n=%d): r=%.3f, IC95%% [%.3f, %.3f], p=%.4g\n",
            n_ccaa, ct_pearson$estimate, ct_pearson$conf.int[1], ct_pearson$conf.int[2],
            ct_pearson$p.value))
cat(sprintf("Pearson r (sin Andalucia, n=%d): r=%.3f, IC95%% [%.3f, %.3f], p=%.4g\n",
            nrow(d_sin_and), ct_pearson_sa$estimate, ct_pearson_sa$conf.int[1],
            ct_pearson_sa$conf.int[2], ct_pearson_sa$p.value))
cat(sprintf("Spearman rho (todas, n=%d): rho=%.3f, IC95%% [%.3f, %.3f], p=%.4g\n",
            n_ccaa, ct_spearman$estimate, ci_spearman[1], ci_spearman[2], ct_spearman$p.value))
cat("(IC95% de Spearman: transformacion de Fisher con la varianza de\n",
    " Bonett-Wright, SE = sqrt((1 + rho^2/2) / (n-3)), no el SE de Pearson;\n",
    " cor.test() base de R no da IC para el metodo de Spearman.)\n", sep = "")

r_todas   <- round(ct_pearson$estimate, 2)
r_sin_and <- round(ct_pearson_sa$estimate, 2)
rho_todas <- round(ct_spearman$estimate, 2)

# ---- 3. FIGURA ----
# v21 (rehecha): sin recuadro de detalle ni lista numerada -- escala
# log-log con coord_equal(), nombres de unidad junto a cada punto con
# ggrepel, puntos de tamano fijo (sin burbujas), bloque de texto con los
# 3 coeficientes en la esquina superior izquierda.
PT <- ggplot2::.pt

EJES_BREAKS <- c(0.5, 1, 2, 5, 10, 20)
LIM_LOG <- c(0.3, 32)

base_theme <- theme_minimal(base_size = 9) +
  theme(text = element_text(family = "Arial", color = "#1A1A1A"),
        axis.line = element_line(color = "#4A4A4A"),
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(color = "#EEEEEE"))

texto_coef <- paste(
  sprintf("Pearson r = %.2f", r_todas),
  sprintf("r = %.2f excluding Andalusia", r_sin_and),
  sprintf("Spearman ρ = %.2f", rho_todas),
  sep = "\n")

# v21: 7 etiquetas con posicion FIJA (coordenadas manuales, geom_text +
# geom_segment donde corresponde), fuera de ggrepel: Galicia y Balearic
# Islands a la izquierda de su punto sin linea; Castile and León y
# Castile-La Mancha a la derecha con linea corta; Valencian Community a
# la izquierda de su punto (x 10% por debajo, misma y); Basque Country
# encima de su punto (y 15% por encima). El resto de etiquetas sigue con
# ggrepel.
pto <- function(ccaa) d[d$CCAA_en == ccaa, c("pct_plantilla", "pct_muestra")]
x_vc <- pto("Valencian Community")$pct_plantilla * 0.9
y_vc <- pto("Valencian Community")$pct_muestra
y_bc <- pto("Basque Country")$pct_muestra * 1.15
x_bc <- pto("Basque Country")$pct_plantilla

fijas <- data.frame(
  CCAA_en = c("Galicia", "Balearic Islands", "Castile and León",
             "Castile-La Mancha", "Valencian Community", "Basque Country"),
  x_lab   = c(3.3,        3.5,                6.3,
             6.3,                 x_vc,                  x_bc),
  y_lab   = c(5.05,       3.8,                4.45,
             3.75,                y_vc,                  y_bc),
  hjust   = c(1,          1,                  0,
             0,                   1,                     0.5),
  vjust   = c(0.5,        0.5,                0.5,
             0.5,                 0.5,                   0),
  linea   = c(FALSE,      FALSE,              TRUE,
             TRUE,                FALSE,                 FALSE),
  stringsAsFactors = FALSE)
fijas <- merge(fijas, d[, c("CCAA_en", "pct_plantilla", "pct_muestra")], by = "CCAA_en")

ETIQ_FIJAS <- fijas$CCAA_en
d$label_normal <- ifelse(d$CCAA_en %in% ETIQ_FIJAS, "", d$CCAA_en)

figS1 <- ggplot(d, aes(pct_plantilla, pct_muestra)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#A5A5A5") +
  geom_point(size = 2.2, color = "#2E75B6") +
  ggrepel::geom_text_repel(aes(label = label_normal), color = "#1A1A1A", size = 8 / PT,
                           family = "Arial", segment.size = 0.25,
                           segment.color = "#999999", box.padding = 0.3,
                           max.overlaps = Inf, seed = 2026) +
  geom_segment(data = subset(fijas, linea),
               aes(x = pct_plantilla, y = pct_muestra, xend = x_lab, yend = y_lab),
               color = "#999999", linewidth = 0.25) +
  geom_text(data = fijas, aes(x = x_lab, y = y_lab, label = CCAA_en, hjust = hjust, vjust = vjust),
            color = "#1A1A1A", size = 8 / PT, family = "Arial") +
  annotate("text", x = LIM_LOG[1], y = LIM_LOG[2], label = texto_coef,
           hjust = 0, vjust = 1, size = 8 / PT, family = "Arial", lineheight = 1.2) +
  scale_x_log10(name = "Share of national prehospital physician workforce (%)",
                limits = LIM_LOG, breaks = EJES_BREAKS,
                labels = c("0.5", "1", "2", "5", "10", "20")) +
  scale_y_log10(name = "Share of physician respondents (%)",
                limits = LIM_LOG, breaks = EJES_BREAKS,
                labels = c("0.5", "1", "2", "5", "10", "20")) +
  coord_equal() +
  base_theme

ANCHO_MM <- 140
ALTO_MM  <- 140

ggsave(file.path(DIR_OUT, "FigureS1.pdf"), figS1,
       width = ANCHO_MM, height = ALTO_MM, units = "mm", device = "pdf")
ggsave(file.path(DIR_OUT, "FigureS1.tiff"), figS1,
       width = ANCHO_MM, height = ALTO_MM, units = "mm", dpi = 300,
       device = ragg::agg_tiff, compression = "lzw")
showtext_auto(FALSE)

cat("\nGuardadas:\n  ", file.path(DIR_OUT, "FigureS1.pdf"),
    "\n  ", file.path(DIR_OUT, "FigureS1.tiff"), "\n")
