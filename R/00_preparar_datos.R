# =====================================================================
# 00 - Preparacion de datos
#
# Crea, a partir de data/raw/Phear_NationalSurvey.xlsx, todos los objetos
# que esperan en el entorno los scripts de tablas y figuras de este
# repositorio: datos_t1, datos_t2, datos_ccaa, datos_s2, muestra_ccaa,
# plantilla_ministerio.
#
# Es un extracto de las secciones 1-9 y 13 del script de analisis
# original (NationalSurvey_Analisis.R, no incluido en este repositorio
# publico), mas la derivacion de muestra_ccaa/plantilla_ministerio que en
# el original vive en figuraS1_representatividad_v21.R. Se omiten las
# secciones 10-18 del original (tablas en formato gtsummary, figuras de
# la version v20 del manuscrito, analisis tematico del texto libre): no
# las necesita ningun script de este repositorio.
#
# data/raw/Phear_NationalSurvey.xlsx no se distribuye en este repositorio
# (datos de participantes); disponible bajo peticion razonable al autor
# de correspondencia (ver README.md).
# =====================================================================

library(readxl)
library(dplyr)

# ---- 1. Carga de datos ----
datos <- read_excel("data/raw/Phear_NationalSurvey.xlsx")

# ---- 2. Indices de subgrupos ----
tes_idx     <- datos$CATEGORIA == "Técnico/a en emergencias sanitarias (TES)"
enf_idx     <- datos$CATEGORIA == "Enfermero/a"
med_idx     <- datos$CATEGORIA == "Médico/a"
med_enf_idx <- datos$CATEGORIA %in% c("Médico/a", "Enfermero/a")

# ---- 3. Variable CATEGORIA ----
datos$CAT <- factor(datos$CATEGORIA,
                    levels = c("Médico/a", "Enfermero/a",
                               "Técnico/a en emergencias sanitarias (TES)"),
                    labels = c("Physician", "Nurse", "EMT"))

# ---- 4. Recodificacion TES (variables fuera de su rol) ----
datos$CRITIC_1ºDISPO[tes_idx &
                       datos$CRITIC_1ºDISPO != "No aplicable a mi rol"] <- "No aplicable a mi rol"
datos$SEDAN_NO_ROL[tes_idx] <- "Yes"
datos$SEDAN_MIDA[tes_idx]   <- "No"
datos$SEDAN_PROPO[tes_idx]  <- "No"
datos$SEDAN_ETOM[tes_idx]   <- "No"
datos$SEDAN_KETA[tes_idx]   <- "No"
datos$SEDAN_OTRO[tes_idx]   <- "No"
datos$RM_NO_ROL[tes_idx]    <- "Yes"
datos$RM_SUXA[tes_idx]      <- "No"
datos$RM_ROCU[tes_idx]      <- "No"
datos$RM_CIS[tes_idx]       <- "No"
datos$RM_OTRO[tes_idx]      <- "No"
datos$FPS[tes_idx]              <- NA
datos$FPS                       <- as.numeric(datos$FPS)
datos$PREOX_ONAF[tes_idx]       <- NA
datos$PREOX_VMNI[tes_idx]       <- NA
datos$PREOX_OXAPN[tes_idx]      <- NA
datos$ESCALA_LEMON[tes_idx]     <- NA
datos$ESCALA_MACOCHA[tes_idx]   <- NA
datos$ESCALA_HEAVEN[tes_idx]    <- NA
datos$ESCALA_CL[tes_idx]        <- NA
datos$ESCALA_332[tes_idx]       <- NA
datos$ESCALA_Ninguna[tes_idx]   <- NA
datos$`ESCALA_ ADAPTO`[tes_idx] <- NA
datos$USO_VL[tes_idx]           <- NA
datos$USO_FROVA[tes_idx]        <- NA
datos$USO_RAMPA[tes_idx]        <- NA
datos$USO_OXIG_APN[tes_idx]     <- NA

# ---- 5. Traduccion de variables categoricas ----
datos$PCR_1ºDISPO <- dplyr::recode(datos$PCR_1ºDISPO,
                                   "Intubación orotraqueal"   = "Orotracheal intubation",
                                   "Dispositivo supraglótico" = "Supraglottic airway device",
                                   "No aplicable a mi rol"    = "Not applicable to role",
                                   "Otro"                     = "Other")

datos$CRITIC_1ºDISPO <- dplyr::recode(datos$CRITIC_1ºDISPO,
                                      "Intubación orotraqueal"   = "Orotracheal intubation",
                                      "Dispositivo supraglótico" = "Supraglottic airway device",
                                      "No aplicable a mi rol"    = "Not applicable to role",
                                      "Otro"                     = "Other")

datos$FRECUENCIA_MAVA <- dplyr::recode(datos$FRECUENCIA_MAVA,
                                       "Varias veces a la semana" = "Several times/week",
                                       "Varias veces al mes"      = "Several times/month",
                                       "Una vez al mes"           = "Once/month",
                                       "Algunas veces al año"     = "Several times/year",
                                       "Nunca"                    = "Never")

datos$FREC_DESBRI <- dplyr::recode(datos$FREC_DESBRI,
                                   "Nunca"              = "Never",
                                   "Alguna vez"         = "Occasionally",
                                   "1-2 veces/año"      = "1-2 times/year",
                                   "3-5 veces/año"      = "3-5 times/year",
                                   ">5 veces/año"       = ">5 times/year",
                                   "1–2 veces/año" = "1-2 times/year",
                                   "3–5 veces/año" = "3-5 times/year")

datos$REGISTRO_NIC <- dplyr::recode(datos$REGISTRO_NIC,
                                    "Si"                                 = "Yes",
                                    "No"                                 = "No",
                                    "A veces"                            = "Sometimes",
                                    "No lo sé / No corresponde a mi rol" = "Not applicable to role")

# ---- 6. Estratificacion de enfermeros (no usada por los scripts de este
#         repositorio, se conserva por fidelidad con el pipeline original) ----
datos$ENF_GRUPO <- NA
datos$ENF_GRUPO[enf_idx & datos$UNIDAD_SVAE == "Yes"] <- "SVAE"
datos$ENF_GRUPO[enf_idx &
                  datos$UNIDAD_SVAE == "No" &
                  (datos$UNIDAD_SVA == "Yes" | datos$UNIDAD_HEMS == "Yes")] <- "EE"
datos$ENF_GRUPO[enf_idx &
                  datos$UNIDAD_SVAE == "No" &
                  datos$UNIDAD_SVA  == "No" &
                  datos$UNIDAD_HEMS == "No"] <- "ENF_OTRO"

# ---- 7. Variables derivadas: CCAA y especialidad ----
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
datos$CCAA <- factor(datos$CCAA)

datos$ESPECIALIDAD <- ifelse(datos$CAT == "Physician",
                             datos$MED_ESPECIALIDAD, NA)
datos$ESPECIALIDAD <- factor(datos$ESPECIALIDAD)

# ---- 8. Objetos que esperan los scripts de tablas/figuras ----

# Las 1092 respuestas completas, con columna CAT = Physician/Nurse/EMT.
datos_t1 <- datos
datos_s2 <- datos

# Medicos + enfermeras, n = 905.
datos_t2 <- datos[med_enf_idx, ]
datos_t2$CAT <- factor(datos_t2$CAT, levels = c("Physician", "Nurse"))

# Medicos + enfermeras, n = 905, con columna CCAA (objeto independiente de
# datos_t2, igual que en el script original).
datos_ccaa <- datos[med_enf_idx, ]
datos_ccaa$CCAA <- factor(datos_ccaa$CCAA)

# Medicos por CCAA (n = 572) y plantilla oficial por CCAA, para la
# representatividad geografica (figuraS1 / tabla_S4 / Additional file 2).
muestra_ccaa <- datos %>%
  filter(CATEGORIA == "Médico/a") %>%
  count(CCAA, name = "n_muestra")

plantilla_ministerio <- read.csv("data/plantilla_ministerio.csv", stringsAsFactors = FALSE)

cat("00_preparar_datos.R: objetos listos -- datos_t1 (n=", nrow(datos_t1),
    "), datos_t2 (n=", nrow(datos_t2), "), datos_ccaa (n=", nrow(datos_ccaa),
    "), datos_s2 (n=", nrow(datos_s2), "), muestra_ccaa (", nrow(muestra_ccaa),
    " filas), plantilla_ministerio (", nrow(plantilla_ministerio), " filas).\n", sep = "")
