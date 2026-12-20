# =============================================================================
# Supplementary Table S3 — Practice variability across territorial units
# y Tabla 4 del texto principal (resumen de una página)
#
# Manuscrito SJTREM — "Regional variation and practice gaps in prehospital
# airway management: a national survey across Spain"
#
# Reproduce el diseño de la S3 de mayo de 2026 (variables en filas con todas sus
# categorías, unidades territoriales en columnas por bloques de seis, columna
# Overall y columna de p) corrigiendo lo que aquella versión traía mal:
#   - sombreado de color, que BMC no admite en tablas
#   - "Several times/year" fuera de orden dentro de la frecuencia de MAVA
#   - títulos de panel equivocados (Panel B decía CNT-CYM y llega hasta EXT;
#     Panel C decía EXT-PVA y empieza en GAL)
#   - la clave de abreviaturas sólo al final: aquí se repite bajo cada panel
#   - sin intervalos de confianza, que el manuscrito promete para la S3
#     (ahora van en cada celda, no solo en Overall; ver IC_EN_CELDAS)
#   - denominadores que no cuadran con el texto principal (ver nota al pie)
# y añadiendo las variables que aquella versión no tenía.
#
# REQUIERE en el entorno el objeto `datos_ccaa` (médicos + enfermería, n = 905),
# creado en NationalSurvey_Analisis.R, sección 13. NO uses `datos` (n = 1092):
# ese es el error que dejó desfasado output/tabla_variabilidad.csv.
#
# v21 (copia de tabla_S3_variabilidad.R, no se modifica el original):
#   1) "Once per month" ahora coincide con la etiqueta real de los datos
#      ("Once/month"); se muestra como "Once per month" vía `etiquetas`.
#   2) Dispositivo de primera elección (parada y críticos): excluye
#      "Not applicable to role" del denominador (como en la Tabla 2); solo
#      se muestran intubación orotraqueal y dispositivo supraglótico.
#   3) NIC: la categoría se muestra como "Don't know / not applicable to
#      role" (el valor que se compara no cambia).
#   4) Título del bloque de frecuencia -> "PEAM frequency".
#   5) Título del documento actualizado.
#   6) Nota al pie reescrita.
#   Esta copia solo escribe salidas_v21/tablas/Supplementary_Table_S3_v21.docx;
#   no genera tabla_S3_long.csv ni Table4_regional_summary.docx.
#
# PRODUCE
#   salidas_v21/tablas/Supplementary_Table_S3_v21.docx   tabla completa, 4 paneles + clave
#
# El cálculo es R base. La exportación usa officer + flextable y se omite con un
# aviso si no están instalados.
# =============================================================================

# ---- 0. Parámetros ----------------------------------------------------------

SEMILLA   <- 20260822   # los p de Fisher son simulados: sin semilla no reproducen
B_FISHER  <- 10000      # réplicas, igual que en NationalSurvey_Analisis.R
DIR_OUT   <- "salidas_v21/tablas"
NA_LEVELS <- c("Not applicable to role", "I prefer not to answer")

# IC en cada celda de la tabla, no sólo en la columna Overall.
#   TRUE  -> celda "223 (88.8; 84.3-92.2)". Cabe en apaisado con 5 unidades por
#            panel: cuatro paneles en lugar de tres. Es la version completa: la
#            frase del manuscrito "confidence intervals for every indicator are
#            given in Supplementary Table S3" queda satisfecha sin remitir a
#            ningun archivo externo.
#   FALSE -> celda "223 (88.8%)" y el IC solo en Overall, con 6 unidades por
#            panel y tres paneles. Mas legible, pero incompleto.
# Los anchos de columna se reparten solos sobre el ancho util de la pagina, asi
# que puedes cambiar UNID_PANEL sin que la tabla se desborde.
IC_EN_CELDAS <- TRUE
UNID_PANEL   <- if (IC_EN_CELDAS) 5 else 6
PAG_ANCHO    <- 11.69   # A4 apaisado, pulgadas
PAG_MARGEN   <- 0.6

if (!dir.exists(DIR_OUT)) dir.create(DIR_OUT, recursive = TRUE)
if (!exists("datos_ccaa")) {
  stop("No encuentro `datos_ccaa`. Ejecuta antes NationalSurvey_Analisis.R hasta la seccion 13.")
}

VAR_UNIDAD <- "CCAA"

# ---- 1. Unidades territoriales ----------------------------------------------
# Código de tres letras, nombre publicable en inglés. El manuscrito está en
# inglés: regenera las Figuras 5 y S1 con estos mismos nombres, que hoy salen en
# castellano mientras la Tabla S4 los da en inglés.

UNIDADES <- data.frame(
  es     = c("Andalucía","Aragón","Asturias","Baleares","C. Valenciana","Canarias",
             "Cantabria","Castilla y León","Castilla-La Mancha","Cataluña",
             "Ceuta y Melilla","Extremadura","Galicia","La Rioja","Madrid",
             "Murcia","Navarra","País Vasco"),
  code   = c("AND","ARA","AST","BAL","CVA","CAN","CNT","CYL","CLM","CAT",
             "CYM","EXT","GAL","RIO","MAD","MUR","NAV","PVA"),
  en     = c("Andalusia","Aragón","Asturias","Balearic Islands","Valencian Community",
             "Canary Islands","Cantabria","Castile and León","Castile-La Mancha",
             "Catalonia","Ceuta and Melilla","Extremadura","Galicia","La Rioja",
             "Madrid","Murcia","Navarre","Basque Country"),
  stringsAsFactors = FALSE
)

obs <- levels(droplevels(as.factor(datos_ccaa[[VAR_UNIDAD]])))
falta <- setdiff(obs, UNIDADES$es)
if (length(falta)) stop("Unidades en los datos sin entrada en UNIDADES: ",
                        paste(falta, collapse = ", "))
UNIDADES <- UNIDADES[UNIDADES$es %in% obs, ]
UNIDADES$n <- as.integer(table(factor(datos_ccaa[[VAR_UNIDAD]],
                                      levels = UNIDADES$es)))

# ---- 2. Qué se tabula --------------------------------------------------------
# Dos tipos de bloque:
#   "cat"  una variable con todas sus categorías; el título del bloque es la
#          variable y el valor p va en la fila de título.
#   "bin"  varias variables dicotómicas agrupadas por dominio; una fila por
#          variable con el recuento del nivel `exito` y un p por fila.
#   "cont" variables continuas, media (DE) y Kruskal-Wallis.
# `orden` fija la secuencia de categorías: la S3 de mayo listaba "Several
# times/year" detrás de "Several times/week", que no es un orden de frecuencia.
# Comenta o añade filas aquí; es el único sitio donde hay que tocar.

BLOQUES <- list(
  list(titulo = "PEAM frequency", tipo = "cat",
       var = "FRECUENCIA_MAVA",
       # v21: "orden" usa la etiqueta real de los datos ("Once/month") para que
       # coincida; "etiquetas" es el texto que se muestra en la tabla.
       orden     = c("Never", "Several times/year", "Once/month",
                     "Several times/month", "Several times/week"),
       etiquetas = c("Never", "Several times/year", "Once per month",
                     "Several times/month", "Several times/week")),

  list(titulo = "Training", tipo = "bin", exito = "Yes",
       items = list(
         c(var = "FREC_ACTUALIZ_<5", etiqueta = "At intervals of less than 5 years"),
         c(var = "TIPO_FORM_OBLIG",  etiqueta = "Mandatory in-service training (EMS)"),
         c(var = "TIPO_FORM_SIMUL",  etiqueta = "Clinical simulation"))),

  list(titulo = "Equipment availability", tipo = "bin", exito = "Yes",
       items = list(
         c(var = "DISPO_VL",         etiqueta = "Videolaryngoscope"),
         c(var = "DISPO_CAPNO_ONDA", etiqueta = "Waveform capnography"),
         c(var = "DISPO_CRICO",      etiqueta = "Cricothyroidotomy kit"),
         c(var = "DISPO_FROVA",      etiqueta = "Bougie"))),

  list(titulo = "Preoxygenation strategy", tipo = "bin", exito = "Yes",
       items = list(
         c(var = "PREOX_BAV",       etiqueta = "Bag-valve-mask with oxygen"),
         c(var = "PREOX_MASC",      etiqueta = "Venturi or reservoir mask"),
         c(var = "PREOX_VMNI",      etiqueta = "Non-invasive ventilation"),
         c(var = "PREOX_ONAF",      etiqueta = "High-flow nasal oxygen"),
         c(var = "PREOX_OXAPN",     etiqueta = "Apnoeic oxygenation"),
         c(var = "PREOX_ISRETARD",  etiqueta = "Delayed sequence intubation"))),

  # La pregunta 18 (facilitadores del exito al primer intento) y la 15
  # (preoxigenacion) preguntan las dos por oxigenacion apneica. Son items
  # distintos, 27.8% y 21.5%, y hay que distinguirlos por el nombre.
  list(titulo = "First-pass success facilitators", tipo = "bin", exito = "Yes",
       items = list(
         c(var = "USO_PLANI_TEAM",  etiqueta = "Team planning"),
         c(var = "USO_VERBAL_PLAN", etiqueta = "Verbalised plan"),
         c(var = "USO_BURP",        etiqueta = "BURP manoeuvre"),
         c(var = "USO_FROVA",       etiqueta = "Bougie use"),
         c(var = "USO_VL",          etiqueta = "Videolaryngoscope use"),
         c(var = "USO_RAMPA",       etiqueta = "Ramped position"),
         c(var = "USO_OXIG_APN",    etiqueta = "Apnoeic oxygenation (facilitator)"))),

  list(titulo = "Tube position verification", tipo = "bin", exito = "Yes",
       items = list(
         c(var = "VERIF_CAPNO_ONDA",  etiqueta = "Waveform capnography"),
         c(var = "VERIF_AUSC",        etiqueta = "Auscultation"),
         c(var = "VERIF_OBSERV",      etiqueta = "Chest rise observation"),
         c(var = "VERIF_ECO",         etiqueta = "Ultrasound"))),

  list(titulo = "Debriefing frequency", tipo = "cat",
       var = "FREC_DESBRI",
       orden = c("Never", "Occasionally", "1-2 times/year", "3-5 times/year",
                 ">5 times/year")),

  list(titulo = "NIC documentation", tipo = "cat",
       var = "REGISTRO_NIC",
       # v21: el valor que se compara no cambia; solo la etiqueta mostrada.
       orden     = c("Yes", "Sometimes", "No", "Not applicable to role"),
       etiquetas = c("Yes", "Sometimes", "No",
                     "Don't know / not applicable to role")),

  # v21: "excluir_nivel" saca "Not applicable to role" del denominador (como
  # en la Tabla 2) y de "orden", por lo que ya solo se listan y muestran las
  # dos categorías de dispositivo.
  list(titulo = "First-choice device: cardiac arrest", tipo = "cat",
       var = "PCR_1DISPO",
       orden         = c("Orotracheal intubation", "Supraglottic airway device"),
       excluir_nivel = "Not applicable to role"),

  list(titulo = "First-choice device: critically ill", tipo = "cat",
       var = "CRITIC_1DISPO",
       orden         = c("Orotracheal intubation", "Supraglottic airway device"),
       excluir_nivel = "Not applicable to role"),

  list(titulo = NA, tipo = "cont",
       items = list(
         c(var = "FPS",         etiqueta = "First-pass success, mean (SD), %"),
         c(var = "EXPERIENCIA", etiqueta = "Experience, mean (SD), years")))
)

# Los nombres PCR_1ºDISPO y CRITIC_1ºDISPO llevan un ordinal masculino que se
# corrompe al cambiar de sistema o de codificacion. Se resuelven contra los
# nombres reales del data frame en vez de escribirlos a mano.
resolver <- function(patron) {
  hit <- grep(patron, names(datos_ccaa), value = TRUE)
  if (length(hit) != 1L) stop("Patron '", patron, "' resuelve a ", length(hit),
                              " variables: ", paste(hit, collapse = ", "))
  hit
}
for (i in seq_along(BLOQUES)) {
  if (identical(BLOQUES[[i]]$var, "PCR_1DISPO"))    BLOQUES[[i]]$var <- resolver("^PCR_1.?DISPO$")
  if (identical(BLOQUES[[i]]$var, "CRITIC_1DISPO")) BLOQUES[[i]]$var <- resolver("^CRITIC_1.?DISPO$")
}

# Aviso, no error, si alguna variable opcional no existe: se cae del bloque y
# sigue. Asi puedes anadir candidatas sin romper el script.
descartar_ausentes <- function(b) {
  if (b$tipo == "cat") {
    if (!b$var %in% names(datos_ccaa)) {
      warning("Variable ausente, bloque omitido: ", b$var); return(NULL)
    }
    return(b)
  }
  ok <- vapply(b$items, function(it) it[["var"]] %in% names(datos_ccaa), logical(1))
  if (any(!ok)) warning("Variables ausentes, filas omitidas: ",
                        paste(vapply(b$items[!ok], function(it) it[["var"]], ""),
                              collapse = ", "))
  b$items <- b$items[ok]
  if (!length(b$items)) NULL else b
}
BLOQUES <- Filter(Negate(is.null), lapply(BLOQUES, descartar_ausentes))

# ---- 3. Utilidades -----------------------------------------------------------

# Wilson recortado a [0, 100]. El recorte importa: sin el, Ceuta y Melilla sale
# con limite inferior -5.55e-15 en output/tabla_ccaa_ic.csv.
wilson <- function(x, n, conf = 0.95) {
  if (is.na(n) || n == 0) return(c(pct = NA_real_, low = NA_real_, high = NA_real_))
  z <- stats::qnorm(1 - (1 - conf) / 2)
  p <- x / n
  centro <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  medio  <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  c(pct = 100 * p,
    low = max(0, 100 * (centro - medio)), high = min(100, 100 * (centro + medio)))
}
f1 <- function(x) ifelse(is.na(x), "—", formatC(x, format = "f", digits = 1))

# Celda de unidad territorial: con IC si IC_EN_CELDAS, sin el en caso contrario.
celda_n <- function(x, n) {
  if (is.na(n) || n == 0) return("—")
  if (!IC_EN_CELDAS) return(paste0(x, " (", f1(100 * x / n), "%)"))
  w <- wilson(x, n)
  paste0(x, " (", f1(w[["pct"]]), "; ", f1(w[["low"]]), "–", f1(w[["high"]]), ")")
}
# Celda de la columna Overall: siempre con IC.
celda_ic <- function(x, n) { w <- wilson(x, n)
  if (is.na(w[["pct"]])) "—" else
    paste0(x, " (", f1(w[["pct"]]), "%; ", f1(w[["low"]]), "–", f1(w[["high"]]), ")") }
f_p <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "<0.001",
                                               formatC(p, format = "f", digits = 3)))

# v21: la semilla se fija dentro de la propia funcion, justo antes de cada
# fisher.test, para que el p de cada variable no dependa de cuantas llamadas
# a fisher.test se hicieron antes en el script (ya no hay un set.seed() unico
# al principio consumiendose de forma acumulada).
p_fisher <- function(v, u, niveles = NULL) {
  keep <- !is.na(v) & !is.na(u)
  x <- if (is.null(niveles)) v[keep] else factor(v[keep], levels = niveles)
  tb <- table(droplevels(as.factor(u[keep])), x)
  if (nrow(tb) < 2L || ncol(tb) < 2L) return(NA_real_)
  set.seed(SEMILLA)
  stats::fisher.test(tb, simulate.p.value = TRUE, B = B_FISHER)$p.value
}
p_kruskal <- function(x, u) {
  keep <- !is.na(x) & !is.na(u)
  if (length(unique(u[keep])) < 2L) return(NA_real_)
  stats::kruskal.test(x[keep] ~ droplevels(as.factor(u[keep])))$p.value
}

U <- as.character(datos_ccaa[[VAR_UNIDAD]])

# ---- 4. Construcción de las filas -------------------------------------------
# Cada fila lleva: etiqueta, sangrado, Overall (con IC si procede), una celda por
# unidad, y el valor p. Ademas se acumula la forma larga con IC por unidad.

filas  <- list()
largo  <- list()
add <- function(etiqueta, sangrada, overall, celdas, p) {
  filas[[length(filas) + 1L]] <<- c(list(etiqueta = etiqueta, sangrada = sangrada,
                                         overall = overall),
                                    stats::setNames(as.list(celdas), UNIDADES$code),
                                    list(p = p))
}

for (b in BLOQUES) {

  if (b$tipo == "cat") {
    v  <- as.character(datos_ccaa[[b$var]])
    # v21: si el bloque lo pide, las respuestas de ese nivel se tratan como
    # ausentes (quedan fuera del denominador y de la tabla), igual que hace
    # tabla2_v2.R con "Not applicable to role" para dispositivo.
    if (!is.null(b$excluir_nivel)) v[v %in% b$excluir_nivel] <- NA
    nl  <- b$orden
    # v21: "etiquetas" (si existe) es el texto a mostrar; el valor de "nl"
    # sigue siendo el que se compara contra los datos.
    etq <- if (!is.null(b$etiquetas)) b$etiquetas else nl
    desconocidos <- setdiff(unique(v[!is.na(v)]), nl)
    if (length(desconocidos))
      warning("Categorias no previstas en ", b$var, ": ",
              paste(desconocidos, collapse = " | "), " (no se muestran)")
    add(b$titulo, FALSE, "", rep("", nrow(UNIDADES)), f_p(p_fisher(v, U, nl)))
    for (j in seq_along(nl)) {
      lv <- nl[j]; lbl <- etq[j]
      ok <- v == lv & !is.na(v)
      nn_g <- sum(!is.na(v)); xx_g <- sum(ok)
      cel <- vapply(UNIDADES$es, function(uu) {
        sel <- U == uu; celda_n(sum(ok & sel), sum(!is.na(v) & sel)) }, "")
      add(lbl, TRUE, celda_ic(xx_g, nn_g), cel, "")
      for (i in seq_len(nrow(UNIDADES))) {
        sel <- U == UNIDADES$es[i]
        w <- wilson(sum(ok & sel), sum(!is.na(v) & sel))
        largo[[length(largo) + 1L]] <- data.frame(
          block = b$titulo, indicator = lbl, unit = UNIDADES$en[i],
          n = sum(!is.na(v) & sel), events = sum(ok & sel),
          percent = w[["pct"]], ci_low = w[["low"]], ci_high = w[["high"]],
          stringsAsFactors = FALSE)
      }
    }

  } else if (b$tipo == "bin") {
    add(b$titulo, FALSE, "", rep("", nrow(UNIDADES)), "")
    for (it in b$items) {
      v  <- as.character(datos_ccaa[[it[["var"]]]])
      ok <- v %in% b$exito
      elig <- !is.na(v)
      cel <- vapply(UNIDADES$es, function(uu) {
        sel <- U == uu; celda_n(sum(ok & sel), sum(elig & sel)) }, "")
      add(it[["etiqueta"]], TRUE, celda_ic(sum(ok), sum(elig)), cel,
          f_p(p_fisher(ifelse(elig, ok, NA), U)))
      for (i in seq_len(nrow(UNIDADES))) {
        sel <- U == UNIDADES$es[i]
        w <- wilson(sum(ok & sel), sum(elig & sel))
        largo[[length(largo) + 1L]] <- data.frame(
          block = b$titulo, indicator = it[["etiqueta"]], unit = UNIDADES$en[i],
          n = sum(elig & sel), events = sum(ok & sel),
          percent = w[["pct"]], ci_low = w[["low"]], ci_high = w[["high"]],
          stringsAsFactors = FALSE)
      }
    }

  } else {
    for (it in b$items) {
      x <- suppressWarnings(as.numeric(datos_ccaa[[it[["var"]]]]))
      m <- function(z) { z <- z[!is.na(z)]
        if (!length(z)) "—" else
          paste0(f1(mean(z)), " (", f1(stats::sd(z)), ")") }
      cel <- vapply(UNIDADES$es, function(uu) m(x[U == uu]), "")
      add(it[["etiqueta"]], FALSE, m(x), cel, f_p(p_kruskal(x, U)))
    }
  }
}

tabla_larga <- do.call(rbind, largo)
# v21: esta copia no escribe tabla_S3_long.csv (solo se pidió el .docx).

# ---- 4b. Comprobaciones pedidas para v21 (solo consola, no se exportan) -----

cat("\n== v21: suma de las 5 categorias de PEAM frequency por unidad ==\n")
chk_frec <- tabla_larga[tabla_larga$block == "PEAM frequency", ]
agg_frec <- aggregate(events ~ unit, data = chk_frec, sum)
print(agg_frec, row.names = FALSE)
cat("Suma Overall (esperado 905):", sum(agg_frec$events), "\n")

cat("\n== v21: p-valor de frecuencia PEAM, antes/despues del cambio de etiqueta ==\n")
v_frec <- as.character(datos_ccaa[["FRECUENCIA_MAVA"]])
nl_frec_antes   <- c("Never", "Several times/year", "Once per month",
                     "Several times/month", "Several times/week")
nl_frec_despues <- c("Never", "Several times/year", "Once/month",
                     "Several times/month", "Several times/week")
set.seed(SEMILLA); p_frec_antes   <- p_fisher(v_frec, U, nl_frec_antes)
set.seed(SEMILLA); p_frec_despues <- p_fisher(v_frec, U, nl_frec_despues)
cat(sprintf("  antes (bug, 'Once per month'):    %s\n", f_p(p_frec_antes)))
cat(sprintf("  despues ('Once/month', correcto): %s\n", f_p(p_frec_despues)))

cat("\n== v21: p-valor de dispositivo (parada), antes/despues de excluir 'not applicable' ==\n")
var_pcr <- BLOQUES[[which(vapply(BLOQUES, function(b)
  identical(b$titulo, "First-choice device: cardiac arrest"), logical(1)))]]$var
v_pcr_raw      <- as.character(datos_ccaa[[var_pcr]])
v_pcr_despues  <- v_pcr_raw
v_pcr_despues[v_pcr_despues %in% "Not applicable to role"] <- NA
nl_pcr_antes   <- c("Orotracheal intubation", "Supraglottic airway device",
                    "Not applicable to role")
nl_pcr_despues <- c("Orotracheal intubation", "Supraglottic airway device")
set.seed(SEMILLA); p_pcr_antes   <- p_fisher(v_pcr_raw,     U, nl_pcr_antes)
set.seed(SEMILLA); p_pcr_despues <- p_fisher(v_pcr_despues, U, nl_pcr_despues)
cat(sprintf("  antes (incluye 'not applicable' en el denominador):   %s\n", f_p(p_pcr_antes)))
cat(sprintf("  despues (excluye 'not applicable', como la Tabla 2): %s\n", f_p(p_pcr_despues)))

cat("\n== v21: Overall de intubacion orotraqueal, tras excluir 'not applicable' ==\n")
ov_pcr <- celda_ic(sum(v_pcr_despues %in% "Orotracheal intubation", na.rm = TRUE),
                   sum(!is.na(v_pcr_despues)))
cat("  Parada (cardiac arrest):   ", ov_pcr, "\n")

var_critic <- BLOQUES[[which(vapply(BLOQUES, function(b)
  identical(b$titulo, "First-choice device: critically ill"), logical(1)))]]$var
v_critic_raw     <- as.character(datos_ccaa[[var_critic]])
v_critic_despues <- v_critic_raw
v_critic_despues[v_critic_despues %in% "Not applicable to role"] <- NA
ov_critic <- celda_ic(sum(v_critic_despues %in% "Orotracheal intubation", na.rm = TRUE),
                      sum(!is.na(v_critic_despues)))
cat("  Criticamente enfermos:     ", ov_critic, "\n")

# ---- 5. Comprobación contra las cifras impresas en el manuscrito -------------
# Cada fila es un numero que ya esta escrito en el texto. Si alguna falla, texto
# y tabla han dejado de coincidir: no exportes hasta resolverlo.

# Varias etiquetas se repiten en bloques distintos ("Waveform capnography" esta
# en equipamiento y en verificacion; "Orotracheal intubation" en los dos bloques
# de dispositivo de primera eleccion), asi que el bloque forma parte de la clave.
comprobar <- function(bloque, indicador, unidad_en, esperado) {
  r <- tabla_larga[tabla_larga$block == bloque &
                     tabla_larga$indicator == indicador &
                     tabla_larga$unit == unidad_en, ]
  obt <- if (nrow(r) == 1L) round(r$percent, 1) else NA_real_
  data.frame(bloque = bloque, indicador = indicador, unidad = unidad_en,
             esperado = esperado, obtenido = obt,
             ok = !is.na(obt) && abs(obt - esperado) <= 0.1,
             stringsAsFactors = FALSE)
}
CHK <- do.call(rbind, list(
  comprobar("Equipment availability",  "Videolaryngoscope",     "Asturias",            92.3),
  comprobar("Equipment availability",  "Videolaryngoscope",     "Balearic Islands",   100.0),
  comprobar("Equipment availability",  "Videolaryngoscope",     "Cantabria",          100.0),
  comprobar("Equipment availability",  "Videolaryngoscope",     "Castile and León",    23.3),
  comprobar("Equipment availability",  "Videolaryngoscope",     "Canary Islands",      14.3),
  comprobar("Equipment availability",  "Waveform capnography",  "Ceuta and Melilla",   33.3),
  comprobar("Equipment availability",  "Cricothyroidotomy kit", "Navarre",             80.0),
  comprobar("Equipment availability",  "Cricothyroidotomy kit", "Canary Islands",      71.4),
  comprobar("Equipment availability",  "Bougie",     "Murcia",              82.6),
  comprobar("First-pass success facilitators", "Videolaryngoscope use", "Asturias",            30.8),
  comprobar("First-pass success facilitators", "Videolaryngoscope use", "Valencian Community", 25.0),
  comprobar("First-pass success facilitators", "Videolaryngoscope use", "Extremadura",         19.0),
  comprobar("First-pass success facilitators", "Videolaryngoscope use", "Basque Country",      75.4),
  comprobar("First-pass success facilitators", "Videolaryngoscope use", "Navarre",             76.7),
  comprobar("First-pass success facilitators", "Team planning",         "Andalusia",           88.8),
  comprobar("First-pass success facilitators", "Team planning",         "Galicia",             65.8),
  comprobar("Preoxygenation strategy", "Apnoeic oxygenation",   "Murcia",              39.1),
  comprobar("Preoxygenation strategy", "Apnoeic oxygenation",   "Navarre",              6.7),
  comprobar("First-choice device: cardiac arrest", "Orotracheal intubation","Balearic Islands",    95.7)
))
cat("\n== Comprobacion contra las cifras del manuscrito ==\n")
print(CHK[order(CHK$ok), ], row.names = FALSE)
cat(sprintf("%d de %d coinciden.\n", sum(CHK$ok), nrow(CHK)))
if (!all(CHK$ok)) warning("Cifras que no coinciden con el manuscrito. Revisalas.")

# ---- 6. Tabla 4: resumen de una página --------------------------------------
# Lo que la Figura 4 no puede dar: valores exactos, extremos con nombre y n, y p.
# Con esta tabla en el texto, los asteriscos de la Figura 4 sobran.

ind_binarios <- unique(tabla_larga$indicator[
  tabla_larga$block %in% vapply(Filter(function(b) b$tipo == "bin", BLOQUES),
                                function(b) b$titulo, "")])
resumen <- do.call(rbind, lapply(ind_binarios, function(ind) {
  s <- tabla_larga[tabla_larga$indicator == ind, ]
  g <- wilson(sum(s$events), sum(s$n))
  iqr <- diff(stats::quantile(s$percent, c(.25, .75), na.rm = TRUE, names = FALSE))
  lo <- s[which.min(s$percent), ]; hi <- s[which.max(s$percent), ]
  data.frame(Indicator = ind, n = sum(s$n),
             `All units, % (95% CI)` = paste0(f1(g[["pct"]]), " (", f1(g[["low"]]),
                                              "–", f1(g[["high"]]), ")"),
             `IQR, pp` = f1(iqr),
             `Lowest unit` = paste0(f1(lo$percent), " (", lo$unit, ", n=", lo$n, ")"),
             `Highest unit` = paste0(f1(hi$percent), " (", hi$unit, ", n=", hi$n, ")"),
             check.names = FALSE, stringsAsFactors = FALSE)
}))
resumen$p <- vapply(resumen$Indicator, function(ind) {
  i <- which(vapply(filas, function(f) identical(f$etiqueta, ind), logical(1)))
  if (!length(i)) "" else filas[[i[1]]]$p }, "")

# ---- 7. Exportación a Word ---------------------------------------------------
# Estilo BMC: sin color ni sombreado, sin lineas verticales, reglas horizontales
# arriba, bajo el encabezado y al pie. Titulo <=15 palabras, leyenda <=300.

# Parametrizado (titulo/archivo) para poder reutilizar esta misma tabla, sin
# tocar ningun calculo, como Additional file 6 (ver R/build_additional_files_v21.R).
if (!exists("TITULO_PREFIJO_S3")) TITULO_PREFIJO_S3 <- "Supplementary Table S3. "
if (!exists("ARCHIVO_SALIDA_S3")) ARCHIVO_SALIDA_S3 <- "Supplementary_Table_S3_v21.docx"

exportar <- function() {
  if (!requireNamespace("officer", quietly = TRUE) ||
      !requireNamespace("flextable", quietly = TRUE)) {
    message("officer/flextable no instalados: me quedo en el CSV. ",
            "install.packages(c('officer','flextable'))")
    return(invisible(NULL))
  }
  library(officer); library(flextable)

  arial <- function(size, bold = FALSE, italic = FALSE)
    fp_text(font.family = "Arial", font.size = size, bold = bold, italic = italic)

  estilo <- function(ft, filas_bloque) {
    ft <- font(ft, fontname = "Arial", part = "all")
    ft <- fontsize(ft, size = if (IC_EN_CELDAS) 7 else 8, part = "all")
    ft <- padding(ft, padding.top = 1.5, padding.bottom = 1.5, part = "all")
    ft <- border_remove(ft)
    ft <- hline_top(ft, border = fp_border(color = "black", width = 1.5), part = "header")
    ft <- hline_bottom(ft, border = fp_border(color = "black", width = 0.75), part = "header")
    ft <- hline_bottom(ft, border = fp_border(color = "black", width = 1.5), part = "body")
    ft <- align(ft, j = 1, align = "left", part = "all")
    ft <- align(ft, j = seq(2, ncol_keys(ft)), align = "center", part = "all")
    ft <- bold(ft, part = "header")
    if (length(filas_bloque)) ft <- bold(ft, i = filas_bloque, part = "body")
    ft <- padding(ft, i = setdiff(seq_len(nrow_part(ft, "body")), filas_bloque),
                  j = 1, padding.left = 12, part = "body")
    # Reparto del ancho util de la pagina: etiqueta y p fijas, el resto a partes
    # iguales entre Overall y las unidades. Asi no se desborda al cambiar
    # UNID_PANEL ni al activar los IC en celda.
    util  <- PAG_ANCHO - 2 * PAG_MARGEN
    w_lab <- if (IC_EN_CELDAS) 1.60 else 1.75
    w_p   <- 0.50
    nvar  <- ncol_keys(ft) - 3          # unidades del panel
    w_col <- (util - w_lab - w_p) / (nvar + 1)
    ft <- width(ft, j = 1, width = w_lab)
    ft <- width(ft, j = seq(2, ncol_keys(ft) - 1), width = w_col)
    ft <- width(ft, j = ncol_keys(ft), width = w_p)
    ft
  }

  bloques_grupo <- which(!vapply(filas, function(f) f$sangrada, logical(1)) &
                           vapply(filas, function(f) f$overall == "", logical(1)))

  panel_df <- function(codes) {
    df <- data.frame(Variable = vapply(filas, function(f) f$etiqueta, ""),
                     `Overall (N = 905)` = vapply(filas, function(f) f$overall, ""),
                     check.names = FALSE, stringsAsFactors = FALSE)
    names(df)[2] <- paste0("Overall (N = ", nrow(datos_ccaa), ")")
    for (cd in codes) {
      nn <- UNIDADES$n[match(cd, UNIDADES$code)]
      df[[paste0(cd, " (n = ", nn, ")")]] <- vapply(filas, function(f) f[[cd]], "")
    }
    df[["p value"]] <- vapply(filas, function(f) f$p, "")
    df
  }

  grupos <- split(UNIDADES$code, ceiling(seq_len(nrow(UNIDADES)) / UNID_PANEL))

  doc <- read_docx()
  doc <- body_set_default_section(doc, prop_section(
    page_size = page_size(orient = "landscape"),
    page_margins = page_mar(top = .7, bottom = .7, left = .6, right = .6)))
  doc <- body_add_fpar(doc, fpar(
    ftext(TITULO_PREFIJO_S3, arial(11, bold = TRUE)),
    ftext(paste0("Reported practice across the 18 Spanish territorial units ",
                 "(17 autonomous communities and the autonomous cities of Ceuta ",
                 "and Melilla), physicians and nurses (n = 905)."), arial(11))))
  doc <- body_add_par(doc, "")

  for (k in seq_along(grupos)) {
    codes <- grupos[[k]]
    doc <- body_add_fpar(doc, fpar(ftext(
      sprintf("Panel %s. Overall and territorial units %s–%s",
              LETTERS[k], codes[1], codes[length(codes)]), arial(10, bold = TRUE))))
    doc <- body_add_flextable(doc, estilo(flextable(panel_df(codes)), bloques_grupo))
    clave <- UNIDADES[UNIDADES$code %in% codes, ]
    doc <- body_add_fpar(doc, fpar(ftext(
      paste0("Panel columns: ",
             paste0(clave$code, " = ", clave$en, " (n = ", clave$n, ")",
                    collapse = "; "), "."), arial(8, italic = TRUE))))
    if (k < length(grupos)) doc <- body_add_break(doc)
  }

  leyenda <- paste0(
    if (IC_EN_CELDAS)
      "Data are n (%; 95% confidence interval, Wilson method) in every cell. "
    else
      paste0("Data are n (%); the Overall column additionally gives the 95% ",
             "confidence interval (Wilson method). "),
    "Physicians and nurses pooled (n = ",
    nrow(datos_ccaa), "); emergency medical technicians were excluded because ",
    "these procedures fall outside their defined scope of practice in Spain. ",
    "Percentages are of respondents answering each item; for NIC documentation, ",
    "\"don't know / not applicable to role\" is shown as its own category, so ",
    "percentages for that item are of all respondents. For first-choice device, ",
    "percentages exclude respondents answering \"not applicable to role\". ",
    "p values are from Fisher's exact test with simulated p values (B = ", B_FISHER, ") for ",
    "categorical variables and from the Kruskal–Wallis rank-sum test for ",
    "continuous variables; they are uncorrected for multiple comparisons and ",
    "are reported as measures of association within the sample rather than as ",
    "confirmatory tests. Ceuta and Melilla are autonomous cities analysed ",
    "jointly as a single territorial unit; with three respondents its ",
    "estimates are descriptive only. First-pass success ",
    "is the self-estimated percentage of successful first attempts (0–100); ",
    "n = 864 valid responses. Units with fewer than ten respondents (Canary ",
    "Islands, n = 7; Ceuta and Melilla, n = 3) are shown for completeness but ",
    "are not cited as extremes in the main text. PEAM, prehospital emergency ",
    "airway management; BURP, ",
    "backward-upward-rightward pressure; CI, confidence interval; NIC, Nursing ",
    "Interventions Classification; SD, standard deviation. In the text ",
    "and Figure 4, NIC documentation is expressed among respondents to ",
    "whom the item applied, excluding 'don't know / not applicable to ",
    "role'.")
  doc <- body_add_par(doc, "")
  doc <- body_add_fpar(doc, fpar(ftext(leyenda, arial(8))))
  print(doc, target = file.path(DIR_OUT, ARCHIVO_SALIDA_S3))
  cat("Escrito:", file.path(DIR_OUT, ARCHIVO_SALIDA_S3), "\n")
  # v21: se omite intencionadamente Table4_regional_summary.docx; esta copia
  # solo debe escribir el fichero anterior.
}

exportar()
