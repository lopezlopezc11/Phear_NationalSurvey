# =====================================================================
# Cifras de texto - Figure 2 (Likert)
#
# Extracto autonomo del bloque de verificacion que ya trae
# figura2_likert_v21.R (no se toca ese script: esto es una copia de su
# logica de calculo, no un calculo nuevo). Para cada panel A-E y cada
# grupo (Physician, Nurse, Physicians and nurses, y EMT en el panel B),
# imprime n valido, % de confianza/acuerdo baja (1-2) y alta (4-5), con
# IC95% de Wilson sin correccion de continuidad.
#
# REQUIERE: nada del entorno -- carga sus propios datos.
# =====================================================================

datos <- readxl::read_excel("data/raw/Phear_NationalSurvey.xlsx")
datos$CAT <- dplyr::recode(datos$CATEGORIA,
  "Médico/a" = "Physician", "Enfermero/a" = "Nurse",
  "Técnico/a en emergencias sanitarias (TES)" = "EMT")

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

cat("== n valido, % confianza/acuerdo baja (1-2) y alta (4-5), IC95% Wilson ==\n")
for (p in names(paneles_def)) {
  v <- paneles_def[[p]]$var
  cat(sprintf("\n--- Panel %s (%s): %s ---\n", p, v, paneles_def[[p]]$titulo))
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
