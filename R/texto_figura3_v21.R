# =====================================================================
# Cifras de texto - Figure 3 (documentacion estructurada)
#
# Extracto autonomo del bloque de verificacion que ya trae
# figura3_documentacion_v21.R (misma logica de calculo, no un calculo
# nuevo). Imprime n, % (un decimal) e IC95% de Wilson de cada uno de los
# 13 campos de documentacion estructurada, entre medicos + enfermeras
# (n=905).
#
# REQUIERE: nada del entorno -- carga sus propios datos.
# =====================================================================

datos <- readxl::read_excel("data/raw/Phear_NationalSurvey.xlsx")
med_enf_idx <- datos$CATEGORIA %in% c("Médico/a", "Enfermero/a")
datos_t2 <- datos[med_enf_idx, ]
n_doc <- nrow(datos_t2)

wilson <- function(x, n, conf = 0.95) {
  if (n == 0) return(c(pct = NA, low = NA, high = NA))
  z <- qnorm(1 - (1 - conf) / 2); p <- x / n
  centro <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  medio  <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  c(pct = p * 100, low = (centro - medio) * 100, high = (centro + medio) * 100)
}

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
}) |> (\(l) do.call(rbind, l))()

cat("=== Campos de documentacion estructurada (n =", n_doc, ") ===\n")
for (i in seq_len(nrow(doc_df))) {
  r <- doc_df[i, ]
  cat(sprintf("%-38s n=%3d  %5.1f%%  [%.1f-%.1f]\n",
              r$label, r$n, r$pct, r$low, r$high))
}
