# =====================================================================
# run_all.R - Ejecuta todo el pipeline de este repositorio, en orden.
#
# Algunos scripts (marcados "REQUIERE DATOS PRIVADOS" mas abajo) necesitan
# data/raw/Phear_NationalSurvey.xlsx y/o las hojas de revision manual del
# texto libre; ninguno de esos ficheros se distribuye en este repositorio
# (datos de participantes). Estan disponibles bajo peticion razonable al
# autor de correspondencia (ver README.md). Sin ellos, intentar() informa
# con claridad cual falta y continua con el resto del pipeline.
#
# Los scripts "autonomos" (cargan sus propios datos: no dependen de
# 00_preparar_datos.R) se ejecutan en un entorno aislado (local = TRUE),
# para que no sobrescriban en el entorno global los objetos compartidos
# (datos_t1, datos_t2, datos_ccaa, datos_s2, muestra_ccaa,
# plantilla_ministerio) que si necesitan los demas scripts.
#
# Uso: Rscript R/run_all.R   (desde la raiz de este repositorio)
# =====================================================================

intentar <- function(script, nota = NULL, local = FALSE) {
  cat("\n", strrep("=", 70), "\n", sep = "")
  cat(">>> ", script, if (!is.null(nota)) paste0(" (", nota, ")") else "",
      if (local) " [entorno aislado]" else "", "\n", sep = "")
  cat(strrep("=", 70), "\n", sep = "")
  ok <- tryCatch({
    if (local) source(file.path("R", script), local = new.env(parent = globalenv()))
    else source(file.path("R", script))
    TRUE
  }, error = function(e) {
    cat("NO EJECUTADO -- ", conditionMessage(e), "\n", sep = "")
    FALSE
  })
  invisible(ok)
}

# ---- 1. Preparacion de datos (REQUIERE data/raw/Phear_NationalSurvey.xlsx) ----
# Entorno global: es la que deja datos_t1/t2/ccaa/s2/muestra_ccaa/
# plantilla_ministerio disponibles para el resto de scripts.
intentar("00_preparar_datos.R")

# ---- 2. Tablas principales del manuscrito (dependen de 00_preparar_datos.R) ----
intentar("tabla1_v21.R")
intentar("tabla2_v21.R")
intentar("tabla3_v21.R")

# ---- 3. Figuras principales del manuscrito ----
# figura1/2/3 y figuraS1 son autonomas (cargan sus propios datos);
# figura4/5 dependen de datos_ccaa/datos_t2.
intentar("figura1_flujo_v21.R", local = TRUE)
intentar("figura2_likert_v21.R", local = TRUE)
intentar("figura3_documentacion_v21.R", local = TRUE)
intentar("figura4_dominios_v21.R")
intentar("figura5_videolaringoscopio_v21.R")
intentar("figuraS1_representatividad_v21.R", local = TRUE)

# ---- 4. Tablas que alimentan los Additional files ----
intentar("tabla_S2_v21.R")
intentar("tabla_S3_v21.R")
intentar("tabla_S4_v21.R")

# ---- 5. Clasificacion tematica del texto libre y segundo revisor
#         (autonomas; REQUIEREN salidas_v21/informes/revision_manual_v21.xlsx,
#         que NO se distribuye: contiene decisiones ligadas a respuestas
#         libres de participantes) ----
intentar("tabla_S6_mejoras_v21.R", "requiere revision_manual_v21.xlsx", local = TRUE)
intentar("revision_completa_s6_v21.R", "requiere revision_manual_v21.xlsx", local = TRUE)
intentar("revision_completa_s6_v21b.R", "requiere revision_completa_v21.xlsx", local = TRUE)
intentar("revision_completa_s6_v21c.R", "requiere revision_completa_v21b.xlsx", local = TRUE)
intentar("tabla_S6_revision_manual_v21.R", "requiere revision_completa_v21c.xlsx", local = TRUE)
intentar("muestra_segundo_revisor_v21.R", "requiere revision_completa_v21b.xlsx", local = TRUE)
intentar("kappa_segundo_revisor_v21.R",
        "requiere revision_completa_v21b.xlsx y segundo_revisor_v21_completado.xlsx (completado a mano por la segunda revisora)",
        local = TRUE)

# ---- 6. Additional files (combina las salidas de los pasos 4 y 5;
#         dependen de datos_t2/datos_ccaa/datos_s2/muestra_ccaa/
#         plantilla_ministerio) ----
intentar("build_additional_files_v21.R",
        "la Table C de Additional file 7 requiere revision_completa_v21c.xlsx")

# ---- 7. Cifras de texto citadas en el manuscrito (todas autonomas) ----
intentar("texto_likert_v21.R", local = TRUE)
intentar("texto_figura3_v21.R", local = TRUE)
intentar("texto_desglose_exclusiones_v21.R",
        "requiere revision_manual_v21.xlsx y revision_completa_v21c.xlsx", local = TRUE)
intentar("texto_solape_protocols_v21.R", "requiere revision_completa_v21c.xlsx", local = TRUE)

cat("\n", strrep("=", 70), "\nrun_all.R: fin.\n", strrep("=", 70), "\n", sep = "")
