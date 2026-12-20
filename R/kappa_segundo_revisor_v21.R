# =====================================================================
# Kappa entre revisoras v21 - Acuerdo entre la primera revisora
# (salidas_v21/informes/revision_completa_v21b.xlsx) y la segunda
# revisora (salidas_v21/informes/segundo_revisor_v21_completado.xlsx)
# sobre la muestra ciega de 200 respuestas.
#
# NO MODIFICA NINGUN ARCHIVO EXISTENTE: solo lee los dos .xlsx de
# entrada. Celdas vacias se tratan como 0 (tema/exclusion no marcada).
#
# Para cada una de las 8 columnas de tema y para "excluir":
#   - n marcado por cada revisora
#   - % de acuerdo (celdas donde ambas coinciden, 1-1 o 0-0)
#   - kappa de Cohen, con IC95% por bootstrap (2000 replicas, semilla
#     fija) sobre las 200 respuestas
#   - PABAK (Prevalence-Adjusted Bias-Adjusted Kappa = 2*%acuerdo - 1)
# Ademas, un kappa global agrupando los pares respuesta-tema de los 8
# temas (200 respuestas x 8 temas = 1600 pares; no incluye "excluir").
#
# Escribe (solo si se ejecuta este script):
#   salidas_v21/informes/kappa_v21.csv
# Lee (no escribe):
#   salidas_v21/informes/segundo_revisor_v21_completado.xlsx
#   salidas_v21/informes/revision_completa_v21b.xlsx
# =====================================================================

library(readxl)

DIR_INF <- "salidas_v21/informes"
F_REV2  <- file.path(DIR_INF, "segundo_revisor_v21_completado.xlsx")
F_REV1  <- file.path(DIR_INF, "revision_completa_v21b.xlsx")
F_SALIDA <- file.path(DIR_INF, "kappa_v21.csv")

SEMILLA_BOOT <- 2026
B_BOOT <- 2000

TEMAS <- c(
  "Training and education", "PEAM frequency and clinical exposure",
  "Equipment and resources", "Protocols and documentation",
  "Checklists and cognitive aids", "Debriefing and case review",
  "Teamwork", "Anaesthesiology rotations and specialist training")
VARS <- c(TEMAS, "excluir")

# ---- 1. LECTURA (SOLO LECTURA) Y UNION POR id ----
rev2 <- read_excel(F_REV2, sheet = "revision")
rev1 <- read_excel(F_REV1, sheet = "revision")

a_binario <- function(x) ifelse(is.na(x) | x == 0, 0L, 1L)
for (v in VARS) {
  rev2[[v]] <- a_binario(rev2[[v]])
  rev1[[v]] <- a_binario(rev1[[v]])
}

d <- merge(
  rev2[, c("id", VARS)], rev1[, c("id", VARS)],
  by = "id", suffixes = c("_r2", "_r1"))

n_total <- nrow(d)
cat("Respuestas unidas por id:", n_total,
    "(muestra del segundo revisor:", nrow(rev2), ")\n")
if (n_total != nrow(rev2)) {
  warning("No todas las filas de la muestra del segundo revisor tienen ",
          "pareja en la primera revisora (", n_total, " de ", nrow(rev2), ").")
}

# ---- 2. KAPPA DE COHEN, % ACUERDO, PABAK, BOOTSTRAP ----
kappa_cohen <- function(r1, r2) {
  n <- length(r1)
  po <- mean(r1 == r2)
  p1_1 <- mean(r1); p2_1 <- mean(r2)
  pe <- p1_1 * p2_1 + (1 - p1_1) * (1 - p2_1)
  if (pe == 1) return(NA_real_)
  (po - pe) / (1 - pe)
}

kappa_ic_boot <- function(r1, r2, semilla, B) {
  n <- length(r1)
  set.seed(semilla)
  reps <- replicate(B, {
    idx <- sample.int(n, n, replace = TRUE)
    kappa_cohen(r1[idx], r2[idx])
  })
  reps <- reps[!is.na(reps)]
  quantile(reps, c(0.025, 0.975), na.rm = TRUE)
}

calcular_fila <- function(nombre, r1, r2) {
  po <- mean(r1 == r2)
  kappa <- kappa_cohen(r1, r2)
  ic <- kappa_ic_boot(r1, r2, SEMILLA_BOOT, B_BOOT)
  data.frame(
    variable = nombre,
    n_revisor1 = sum(r1), n_revisor2 = sum(r2),
    pct_acuerdo = round(100 * po, 1),
    kappa = round(kappa, 3),
    kappa_ci_low = round(unname(ic[1]), 3),
    kappa_ci_high = round(unname(ic[2]), 3),
    pabak = round(2 * po - 1, 3),
    stringsAsFactors = FALSE)
}

filas <- lapply(VARS, function(v) {
  calcular_fila(v, d[[paste0(v, "_r1")]], d[[paste0(v, "_r2")]])
})
tabla_kappa <- do.call(rbind, filas)

# ---- 3. KAPPA GLOBAL (8 temas, pares respuesta-tema apilados) ----
r1_global <- unlist(d[, paste0(TEMAS, "_r1")], use.names = FALSE)
r2_global <- unlist(d[, paste0(TEMAS, "_r2")], use.names = FALSE)
fila_global <- calcular_fila(
  sprintf("GLOBAL (%d temas x %d respuestas)", length(TEMAS), n_total),
  r1_global, r2_global)
tabla_kappa <- rbind(tabla_kappa, fila_global)

# ---- 4. CONSOLA Y CSV ----
cat("\n=========== KAPPA ENTRE REVISORAS (n=", n_total, " respuestas) ===========\n", sep = "")
print(tabla_kappa, row.names = FALSE)

if (!dir.exists(DIR_INF)) dir.create(DIR_INF, recursive = TRUE)
write.csv(tabla_kappa, F_SALIDA, row.names = FALSE)
cat("\nEscrito:", F_SALIDA, "\n")
