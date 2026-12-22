# ==============================================================================
# PROYECTO GEIH: PENALIZACIÓN POR INFORMALIDAD Y BRECHA DE GÉNERO
# Script 02: unión de módulos y variables
# ------------------------------------------------------------------------------
#   1. AÑOS DE EDUCACIÓN. p3042s1 es el grado aprobado DENTRO de cada nivel
#      (secundaria 1-4, media 1-2; en educación superior, semestres). Antes se
#      sumaba el grado sin el piso del nivel (un bachiller quedaba con 2 años).
#   2. HORAS. inglabo incluye el ingreso de la segunda actividad (p7070), así que
#      las horas incluyen las de la segunda actividad (p7045). Horas mensuales =
#      horas semanales x 4,33 (52/12). p6850 = horas trabajadas la semana pasada.
#   3. INFORMALIDAD. Se conserva la definición del artículo (informal) y se añade
#      la medición oficial del DANE (informal_dane, 17.ª CIET, vigente desde 2021).
#   4. VALORES EXTREMOS. Se marca el recorte de los percentiles 1 y 99 del salario
#      por hora dentro de cada territorio (recorte_p1p99).
#   5. Variables nuevas para robustez: menores de 12 años del hogar, pareja,
#      jefatura, ingreso de otros perceptores, segundo empleo, rama (CIIU a un
#      dígito), ocupación (CIUO a un dígito), zona urbana y capitales del Caribe.
#   6. Ocupado con ingreso válido (antes "participa") y marca de ocupados sin
#      información de ingreso u horas, que se excluyen de la ecuación de selección.
# ==============================================================================

suppressPackageStartupMessages({ library(tidyverse); library(here) })
ruta_bases <- Sys.getenv("RUTA_BASES", here("output_temp"))
num <- function(x) suppressWarnings(as.numeric(x))

caracteristicas <- readRDS(file.path(ruta_bases, "caracteristicas_caribe.rds"))
ocupados        <- readRDS(file.path(ruta_bases, "ocupados_caribe.rds"))

# ---- Variables del hogar (con todos sus miembros, antes de filtrar por edad) ----
hogar <- caracteristicas %>%
  left_join(ocupados %>% select(directorio, secuencia_p, orden, inglabo), by = c("directorio", "secuencia_p", "orden")) %>%
  mutate(ing = replace_na(num(inglabo), 0), menor12 = num(p6040) < 12) %>%
  group_by(directorio, secuencia_p) %>%
  mutate(menores12 = sum(menor12), ing_hogar = sum(ing), perceptores = sum(ing > 0)) %>%
  ungroup() %>% select(directorio, secuencia_p, orden, menores12, ing_hogar, perceptores)

datos_unidos <- caracteristicas %>%
  left_join(ocupados, by = c("directorio", "secuencia_p", "orden")) %>%
  left_join(hogar, by = c("directorio", "secuencia_p", "orden"))
rm(caracteristicas, ocupados); gc()

# ---- Módulo de Migración (GEIH 2025, 12 meses, solo Caribe) ----
# migracion_caribe.rds: unión de los 12 Migración.DTA filtrados por dpto (haven).
# P3373: lugar de nacimiento (1 este municipio, 2 otro municipio, 3 otro país);
# P3373S3: país de nacimiento (862 = Venezuela).
f_mig <- file.path(ruta_bases, "migracion_caribe.rds")
if (file.exists(f_mig)) {
  migracion <- readRDS(f_mig) %>%
    transmute(directorio = num(directorio), secuencia_p = num(secuencia_p), orden = num(orden),
              p3373 = num(p3373), pais_nac = num(p3373s3))
  datos_unidos <- datos_unidos %>% left_join(migracion, by = c("directorio", "secuencia_p", "orden"))
  rm(migracion)
} else {
  warning("No se encontró migracion_caribe.rds: las variables de migración quedan en NA")
  datos_unidos <- datos_unidos %>% mutate(p3373 = NA_real_, pais_nac = NA_real_)
}

# Secciones CIIU Rev. 4 a partir de la división (2 dígitos)
seccion_ciiu <- function(d) cut(d, c(0, 3, 9, 33, 35, 39, 43, 47, 53, 56, 63, 66, 68, 75, 82, 84, 85, 88, 93, 96, 98, 99),
                                labels = c("A", "B", "C", "D", "E", "F", "G", "H", "I", "J", "K", "L", "M", "N", "O", "P", "Q", "R", "S", "T", "U"))

datos_procesados <- datos_unidos %>%
  mutate(
    es_cartagena = ifelse(!is.na(area.x) & area.x == "13", 1, 0),
    nombre_zona  = ifelse(es_cartagena == 1, "Cartagena", "Resto del Caribe"),
    urbano       = as.numeric(num(clase.x) == 1),                   # 1 = cabecera municipal
    capital      = as.numeric(num(area.x) %in% c(8, 13, 20, 23, 44, 47, 70)),  # capitales del Caribe
    migrante_interno        = as.numeric(p3373 == 2),            # nació en otro municipio de Colombia
    migrante_internacional  = as.numeric(p3373 == 3),            # nació en otro país
    venezolano              = as.numeric(p3373 == 3 & pais_nac %in% 862),
    mujer = ifelse(p3271 == 2, 1, 0),
    edad  = num(p6040), nivel = num(p3042), grado = replace_na(num(p3042s1), 0),
    # 1. AÑOS DE EDUCACIÓN (grado dentro del nivel; superior en semestres)
    educacion = case_when(
      nivel %in% c(1, 2)  ~ 0,              # ninguno, preescolar
      nivel == 3          ~ grado,          # primaria: 1.º-5.º
      nivel == 4          ~ 5 + grado,      # secundaria: 6.º-9.º (grado 1-4)
      nivel %in% 5:7      ~ 9 + grado,      # media académica, técnica, normalista (grado 1-2)
      nivel %in% 8:10     ~ 11 + grado / 2, # técnica, tecnológica, universitaria (semestres)
      nivel %in% 11:13    ~ 16 + grado / 2, # especialización, maestría, doctorado (semestres)
      TRUE ~ NA_real_),
    educacion = pmin(educacion, 21)
  ) %>%
  mutate(
    pos = num(p6430), cotiza_pension = num(p6920) %in% c(1, 3),
    afiliado_salud = ifelse(num(p6090) == 1, 1, 0),
    afiliado_pension = ifelse(num(p6920) == 1, 1, 0),
    sin_seguridad_social = ifelse(afiliado_salud == 0 & afiliado_pension == 0, 1, 0),
    empresa_pequena = ifelse(num(p3069) %in% c(1, 2, 3), 1, 0),   # 5 o menos trabajadores
    es_profesional = ifelse(educacion >= 16, 1, 0),
    # 3a. Definición del artículo. Códigos de p6430: 1 obrero o empleado de empresa
    # particular, 2 del gobierno, 3 empleado doméstico, 4 cuenta propia, 5 patrón,
    # 6 trabajador familiar sin remuneración, 7 sin remuneración en empresas de otros
    # hogares, 8 jornalero o peón, 9 otro.
    informal = case_when(
      is.na(pos) ~ NA_real_,
      pos == 2 ~ 0,
      pos %in% c(3, 6, 7, 8) ~ 1,
      pos == 4 & (es_profesional == 0 | sin_seguridad_social == 1) ~ 1,
      pos %in% c(1, 5, 9) & (empresa_pequena == 1 | sin_seguridad_social == 1) ~ 1,
      TRUE ~ 0),
    # 3b. Medición oficial del DANE (17.ª CIET): asalariados, domésticos y jornaleros
    # informales si no cotizan a pensión; cuenta propia y patrones informales si su
    # negocio no tiene registro mercantil ni contabilidad; sin remuneración, informales.
    registro = num(p3065) %in% 1 | num(p6775) %in% 1 | num(p3067) %in% 1,
    informal_dane = case_when(
      is.na(pos) ~ NA_real_,
      pos == 2 ~ 0,
      pos %in% c(6, 7) ~ 1,
      pos %in% c(1, 3, 8, 9) ~ as.numeric(!cotiza_pension),
      pos %in% c(4, 5) ~ as.numeric(!registro)),
    # 2. INGRESO Y HORAS (todas las actividades)
    salario_mensual = num(inglabo),
    segundo_empleo  = as.numeric(num(p7040) %in% 1),
    horas_principal = num(p6850),
    horas_semanales = horas_principal + ifelse(segundo_empleo == 1, replace_na(num(p7045), 0), 0),
    salario_hora = ifelse(horas_semanales > 0, salario_mensual / (horas_semanales * 52 / 12), NA_real_),
    experiencia = pmax(edad - educacion - 6, 0), experiencia_sq = experiencia^2,
    # 5. Variables para la ecuación de selección y robustez
    menores12 = replace_na(menores12, 0),
    pareja = as.numeric(num(p6070) %in% c(1, 2, 3)),
    jefe   = as.numeric(num(p6050) == 1),
    ing_otros = pmax(replace_na(ing_hogar, 0) - replace_na(salario_mensual, 0), 0),
    sin_otros_perceptores = as.numeric(ing_otros == 0),
    ln_ing_otros = log1p(ing_otros),
    rama1 = seccion_ciiu(num(rama2d_r4)),
    ocupacion1 = substr(str_pad(as.character(num(oficio_c8)), 4, pad = "0"), 1, 1)   # gran grupo CIUO-08
  )

# ---- Bases finales ----
datos_pet <- datos_procesados %>%
  filter(edad >= 18 & edad <= 65) %>%
  mutate(
    ocupado = as.numeric(!is.na(pos)),
    ocupado_ingreso = as.numeric(!is.na(salario_hora) & salario_hora > 0 & horas_semanales > 0 & !is.na(educacion)),
    ocupado_sin_info = as.numeric(ocupado == 1 & ocupado_ingreso == 0)) %>%
  group_by(es_cartagena) %>%
  mutate(p01 = quantile(salario_hora[ocupado_ingreso == 1], 0.01),
         p99 = quantile(salario_hora[ocupado_ingreso == 1], 0.99),
         recorte_p1p99 = as.numeric(ocupado_ingreso == 1 & (salario_hora < p01 | salario_hora > p99))) %>%
  ungroup() %>%
  mutate(participa = ocupado_ingreso)   # nombre antiguo, por compatibilidad

datos_limpios_sin_recorte <- datos_pet %>% filter(ocupado_ingreso == 1)
datos_limpios <- datos_limpios_sin_recorte %>% filter(recorte_p1p99 == 0)

saveRDS(datos_pet, file.path(ruta_bases, "datos_pet_rev.rds"))
saveRDS(datos_limpios_sin_recorte, file.path(ruta_bases, "datos_limpios_sin_recorte_rev.rds"))
saveRDS(datos_limpios, file.path(ruta_bases, "datos_limpios_rev.rds"))
message("Ocupados con ingreso válido: ", nrow(datos_limpios_sin_recorte),
        " | tras recorte p1-p99: ", nrow(datos_limpios), " | PET 18-65: ", nrow(datos_pet))

