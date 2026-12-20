# =====================================================================
# Muestra para segundo revisor v21 - 200 de las 1026 respuestas validas
# de LIBRE_MEJORA, al azar con semilla fija, SIN ninguna clasificacion
# previa (ni diccionario ni revision manual) y SIN categoria profesional,
# para una segunda revision ciega e independiente de la primera.
#
# NO MODIFICA NINGUN ARCHIVO EXISTENTE: solo lee
# salidas_v21/informes/revision_completa_v21b.xlsx (id y texto de la
# hoja "revision", y la hoja "instrucciones" completa, copiada tal cual).
#
# Si salidas_v21/informes/segundo_revisor_v21.xlsx ya existe, el script
# se detiene sin sobrescribirlo.
#
# Semilla: 2026 (ver SEMILLA_SEGUNDO_REVISOR).
# Los 200 id seleccionados (orden aleatorio de seleccion, no el orden de
# "id" original), para que quede constancia exacta de la muestra:
#   453, 289, 225, 198, 965, 417, 774, 508, 628, 158, 92, 827, 1041, 315,
#   456, 587, 183, 572, 505, 842, 506, 548, 306, 160, 129, 1024, 168, 54,
#   386, 43, 438, 446, 603, 801, 1023, 501, 580, 110, 59, 545, 347, 605,
#   595, 336, 950, 134, 392, 355, 259, 373, 62, 568, 338, 889, 690, 938,
#   1088, 31, 396, 604, 177, 105, 757, 645, 695, 601, 888, 1036, 50, 870,
#   463, 978, 130, 777, 200, 997, 831, 20, 975, 119, 784, 714, 826, 649,
#   367, 399, 899, 1083, 859, 767, 743, 805, 211, 1089, 520, 618, 173,
#   764, 855, 362, 535, 944, 602, 1050, 793, 526, 1074, 403, 872, 660,
#   973, 149, 634, 874, 335, 319, 100, 852, 280, 353, 189, 368, 1069, 879,
#   813, 785, 841, 94, 616, 65, 887, 271, 577, 285, 845, 214, 468, 829,
#   179, 1, 500, 961, 2, 395, 40, 984, 892, 1077, 644, 643, 850, 847, 835,
#   58, 705, 320, 866, 360, 370, 349, 171, 867, 687, 667, 821, 25, 118,
#   573, 490, 569, 224, 1040, 98, 476, 252, 675, 305, 264, 588, 4, 697,
#   95, 255, 407, 1063, 936, 597, 1003, 672, 312, 279, 856, 1072, 720,
#   496, 18, 244, 487, 527, 966
#
# Escribe (solo si no existe ya):
#   salidas_v21/informes/segundo_revisor_v21.xlsx
# Lee (no escribe):
#   salidas_v21/informes/revision_completa_v21b.xlsx
# =====================================================================

library(readxl)
suppressMessages(library(openxlsx))

DIR_INF  <- "salidas_v21/informes"
F_ORIGEN <- file.path(DIR_INF, "revision_completa_v21b.xlsx")
F_SALIDA <- file.path(DIR_INF, "segundo_revisor_v21.xlsx")

if (file.exists(F_SALIDA)) {
  stop("Ya existe ", F_SALIDA, " -- no se sobrescribe. Borralo o renombralo ",
       "antes de volver a generarlo.")
}

SEMILLA_SEGUNDO_REVISOR <- 2026
N_MUESTRA <- 200

# ---- 1. LECTURA DEL ORIGEN (SOLO LECTURA) ----
d_origen <- read_excel(F_ORIGEN, sheet = "revision")
ins_origen <- read_excel(F_ORIGEN, sheet = "instrucciones", col_names = FALSE)

n_total <- nrow(d_origen)
if (n_total != 1026) {
  warning("Se esperaban 1026 filas en ", F_ORIGEN, " y hay ", n_total, ".")
}

# ---- 2. MUESTREO ALEATORIO CON SEMILLA FIJA ----
set.seed(SEMILLA_SEGUNDO_REVISOR)
muestra_idx <- sample(n_total, N_MUESTRA)

cat("\nSemilla:", SEMILLA_SEGUNDO_REVISOR, "\n")
cat("Id seleccionados (en el orden aleatorio de seleccion):\n")
cat(paste(d_origen$id[muestra_idx], collapse = ", "), "\n")

# ---- 3. HOJA "revision": SOLO id Y texto, SIN NINGUNA CLASIFICACION
#         PREVIA NI CATEGORIA PROFESIONAL ----
columnas_vacias <- c(
  "Training and education", "PEAM frequency and clinical exposure",
  "Equipment and resources", "Protocols and documentation",
  "Checklists and cognitive aids", "Debriefing and case review",
  "Teamwork", "Anaesthesiology rotations and specialist training",
  "excluir", "comentario")

hoja_revision <- data.frame(
  orden = seq_len(N_MUESTRA),
  id    = d_origen$id[muestra_idx],
  texto = d_origen$texto[muestra_idx],
  stringsAsFactors = FALSE)
for (cn in columnas_vacias) hoja_revision[[cn]] <- NA

# ---- 4. HOJA "instrucciones": copia literal de la del origen ----
instrucciones <- data.frame(
  instrucciones = as.character(ins_origen[[1]]),
  stringsAsFactors = FALSE)

# ---- 5. EXPORTAR XLSX (fila 1 inmovilizada, columna de texto mas ancha) ----
wb <- createWorkbook()
addWorksheet(wb, "revision")
writeData(wb, "revision", hoja_revision)
freezePane(wb, "revision", firstRow = TRUE)
setColWidths(wb, "revision", cols = which(names(hoja_revision) == "texto"), widths = 80)
setColWidths(wb, "revision",
             cols = which(names(hoja_revision) != "texto"), widths = "auto")

addWorksheet(wb, "instrucciones")
writeData(wb, "instrucciones", instrucciones, colNames = FALSE)
setColWidths(wb, "instrucciones", cols = 1, widths = 100)

saveWorkbook(wb, F_SALIDA, overwrite = FALSE)
cat("\nEscrito:", F_SALIDA, "\n")
