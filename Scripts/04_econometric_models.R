# ==============================================================================
# PROYECTO GEIH: PENALIZACIÓN POR INFORMALIDAD Y BRECHA DE GÉNERO
# Script 04: cuadros, robustez y figuras
# ------------------------------------------------------------------------------
# Orden: 01_import_and_merge.R -> 02_data_cleaning_.R -> este script.
#   - Escolaridad corregida, horas de todas las actividades, recorte p1-p99
#     del salario por hora dentro de cada territorio (especificación principal).
#   - Cuadro 5: contraste de la combinación lineal b8 + b9 + b10 (multcomp::glht
#     da el mismo resultado; aquí se calcula con la misma matriz agrupada).
#   - VIF del modelo principal.
#   - Cuadro A3: robustez del resultado territorial (sin recorte, solo cabeceras,
#     solo capitales, informalidad oficial DANE, sin segundo empleo, edad en vez de
#     experiencia, controles de rama y ocupación, controles de migración (módulo
#     de Migración de la GEIH), sin nacidos en el exterior, modelo totalmente interactuado,
#     Heckman conjunto).
#   - Heckman con ecuación de selección separada por sexo (un lambda por sexo),
#     para Cartagena, resto del Caribe y el modelo conjunto; tres conjuntos de
#     exclusiones (H1-H3); cotas de Lee.
#   - Oaxaca-Blinder: Reimers (principal), sin informalidad, Neumark (agrupada con
#     dummy de grupo), estructura masculina y corregida por selección.
#   - Regresión cuantílica: contraste de diferencias entre cuantiles y
#     regresiones separadas por sector. Proporción de formales en el mínimo.
#   - Figuras 1 a 5 con un solo estilo (serif, escala de grises).
# Pesos: fex_c18 normalizado a media 1 dentro de la muestra de cada estimación
#   (en el modelo conjunto, sobre la muestra total). Totales: fex_c18 / 12.
# Errores: agrupados por vivienda (directorio), CR1; bootstrap de hogares donde
#   hay regresores estimados o estimadores no lineales.
# ==============================================================================

paquetes <- c("tidyverse", "here", "sandwich", "quantreg", "scales", "car")
for (p in paquetes) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
suppressPackageStartupMessages({
  library(tidyverse); library(here); library(sandwich); library(quantreg); library(scales); library(parallel)
})

ruta_bases  <- Sys.getenv("RUTA_BASES",  here("output_temp"))
ruta_tablas <- Sys.getenv("RUTA_TABLAS", here("output_temp", "tablas_rev"))
ruta_plots  <- Sys.getenv("RUTA_PLOTS",  here("output_plots", "revision"))
for (r in c(ruta_tablas, ruta_plots)) if (!dir.exists(r)) dir.create(r, recursive = TRUE)

# ---- OPCIONES ----------------------------------------------------------------
MODO_RAPIDO <- as.logical(Sys.getenv("MODO_RAPIDO", "FALSE"))
B_CART <- 500   # réplicas bootstrap en Cartagena (Heckman, Oaxaca, robustez)
B_CONJ <- 200   # réplicas para Heckman del resto del Caribe y del modelo conjunto
B_RQ   <- 200   # réplicas de la regresión cuantílica
if (MODO_RAPIDO) { B_CART <- 40; B_CONJ <- 20; B_RQ <- 20 }
# En Windows mclapply no paraleliza: se usa 1 núcleo (mismo resultado, más lento).
NUCLEOS <- if (.Platform$OS.type == "windows") 1L else max(1L, detectCores() - 1L)
SMMLV_2025 <- 1423500; AUX_TRANSPORTE_2025 <- 200000
set.seed(20251)
t0 <- Sys.time()
paso <- function(txt) message(sprintf("[%.1f min] %s", as.numeric(difftime(Sys.time(), t0, units = "mins")), txt))
paso(sprintf("Inicio. B = %d / %d / %d, núcleos = %d", B_CART, B_CONJ, B_RQ, NUCLEOS))

# ------------------------------------------------------------------------------
# 0. Datos
# ------------------------------------------------------------------------------
prep <- function(d) d %>% mutate(fex = as.numeric(fex_c18.x), fex_anual = fex / 12,
                                 lw = log(salario_hora), edad2 = edad^2)
datos      <- prep(readRDS(file.path(ruta_bases, "datos_limpios_rev.rds")))
datos_sr   <- prep(readRDS(file.path(ruta_bases, "datos_limpios_sin_recorte_rev.rds")))
pet_total  <- prep(readRDS(file.path(ruta_bases, "datos_pet_rev.rds")))
norm_w <- function(d) { d$w <- d$fex / mean(d$fex); d }
datos <- norm_w(datos)
datos_cartagena <- norm_w(filter(datos, es_cartagena == 1))
datos_caribe    <- norm_w(filter(datos, es_cartagena == 0))
# Muestra de selección: PET de 18 a 65 años sin ocupados con ingreso u horas
# faltantes ni salarios recortados (la selección modela el empleo con ingreso válido).
pet <- pet_total %>% filter(ocupado_sin_info == 0, recorte_p1p99 == 0) %>%
  mutate(lw = ifelse(ocupado_ingreso == 1, lw, NA_real_))

fmt_es <- function(x) vapply(x, function(v) if (is.na(v)) "" else
  formatC(v, format = "f", digits = if (abs(v) >= 100 || v == round(v)) 0 else if (abs(v) < 0.01) 5 else 4,
          big.mark = ".", decimal.mark = ","), character(1))
guardar <- function(df, nombre) {
  op <- options(scipen = 999); on.exit(options(op))
  df_out <- as.data.frame(df)
  df_out[] <- lapply(df_out, function(x) if (is.numeric(x)) round(x, 6) else x)
  con <- file(file.path(ruta_tablas, nombre), open = "w", encoding = "UTF-8")
  writeChar("\ufeff", con, eos = NULL); utils::write.csv2(df_out, con, row.names = FALSE); close(con)
  v <- as.data.frame(df)
  if (all(c("coef", "p") %in% names(v)))
    v$sig <- ifelse(is.na(v$p), "", ifelse(v$p < 0.01, "***", ifelse(v$p < 0.05, "**", ifelse(v$p < 0.1, "*", ""))))
  num <- vapply(v, is.numeric, logical(1)); v[num] <- lapply(v[num], fmt_es)
  cat("\n==================== ", sub("\\.csv$", "", nombre), " ====================\n", sep = "")
  print(v, row.names = FALSE, right = FALSE)
  invisible(df)
}
pval <- function(b, se) 2 * pnorm(-abs(b / se))
wm <- function(x, w) weighted.mean(x, w, na.rm = TRUE)

# Bootstrap de hogares (paralelo en Linux/Mac)
boot_hogares <- function(dd, fun, B) {
  idx <- split(seq_len(nrow(dd)), as.character(dd$directorio)); ids <- names(idx)
  semillas <- sample.int(1e8, B)
  res <- mclapply(seq_len(B), function(b) {
    set.seed(semillas[b])
    out <- tryCatch(fun(dd[unlist(idx[sample(ids, length(ids), replace = TRUE)], use.names = FALSE), ]),
                    error = function(e) NULL)
    out
  }, mc.cores = NUCLEOS)
  do.call(rbind, res[!vapply(res, is.null, logical(1))])
}

# ------------------------------------------------------------------------------
# 1. Cuadro de filtros (anexo) y Cuadros 1 y 2
# ------------------------------------------------------------------------------
paso("Filtros y descriptivas")
filtros <- pet_total %>% group_by(nombre_zona) %>% summarise(
  `PET de 18 a 65 años` = n(),
  `Ocupados` = sum(ocupado),
  `Ocupados con ingreso y horas válidos` = sum(ocupado_ingreso),
  `Tras recorte p1-p99 del salario por hora` = sum(ocupado_ingreso == 1 & recorte_p1p99 == 0),
  `Muestra de la ecuación de selección` = sum(ocupado_sin_info == 0 & recorte_p1p99 == 0),
  `Percentil 1 (COP por hora)` = first(p01), `Percentil 99 (COP por hora)` = first(p99)) %>%
  pivot_longer(-nombre_zona) %>% pivot_wider(names_from = nombre_zona, values_from = value)
guardar(filtros, "cuadroA0_filtros.csv")

cuadro1 <- datos %>% group_by(nombre_zona) %>% summarise(
  Muestra_N = n(), Poblacion_expandida = sum(fex_anual), Edad = wm(edad, fex),
  Educacion = wm(educacion, fex), Informalidad_pct = wm(informal, fex) * 100,
  Informalidad_DANE_pct = wm(informal_dane, fex) * 100,
  Salario_hora = wm(salario_hora, fex), Salario_mensual = wm(salario_mensual, fex),
  Horas_semana = wm(horas_semanales, fex), Mujeres_pct = wm(mujer, fex) * 100,
  Urbano_pct = wm(urbano, fex) * 100)
guardar(cuadro1, "cuadro1.csv")
cuadro2 <- datos %>% group_by(nombre_zona, mujer) %>% summarise(
  Muestra_N = n(), Poblacion_expandida = sum(fex_anual), Educacion = wm(educacion, fex),
  Informalidad_pct = wm(informal, fex) * 100, Salario_hora = wm(salario_hora, fex),
  Media_ln_salario = wm(lw, fex), Horas_semana = wm(horas_semanales, fex), .groups = "drop")
guardar(cuadro2, "cuadro2.csv")
# Salarios medios por sector y sexo (Figura 2) y mediana de escolaridad por sector
guardar(datos %>% group_by(nombre_zona, informal, mujer) %>%
          summarise(Salario_hora = wm(salario_hora, fex), Educacion = wm(educacion, fex), .groups = "drop"),
        "aux_salarios_sector_sexo.csv")
med_w <- function(x, w) { o <- order(x); x[o][which(cumsum(w[o]) / sum(w) >= 0.5)[1]] }
guardar(datos %>% group_by(informal) %>% summarise(Mediana_educacion = med_w(educacion, fex)), "aux_mediana_educ_sector.csv")

# Salario mínimo: proporción de asalariados formales con ingreso mensual a +-5 %
# del SMMLV 2025 (con o sin auxilio de transporte) y de formales por debajo del mínimo
sm <- datos %>% filter(informal == 0, pos %in% c(1, 2)) %>% mutate(
  en_minimo = abs(salario_mensual / SMMLV_2025 - 1) <= 0.05 |
    abs(salario_mensual / (SMMLV_2025 + AUX_TRANSPORTE_2025) - 1) <= 0.05,
  hasta_1_2 = salario_mensual <= 1.2 * (SMMLV_2025 + AUX_TRANSPORTE_2025))
guardar(sm %>% group_by(nombre_zona) %>% summarise(Pct_en_minimo = 100 * wm(en_minimo, fex),
                                                   Pct_hasta_1_2_minimos = 100 * wm(hasta_1_2, fex)),
        "aux_salario_minimo.csv")
# Valor del mínimo por hora (sin auxilio de transporte; jornada legal de 46 horas hasta
# julio de 2025 y 44 después) en logaritmos, para la Figura 1
log_min_hora <- log(SMMLV_2025 / (c(46, 44) * 52 / 12))

# ------------------------------------------------------------------------------
# 2. Cuadros 3, 4 y 5 (MCO ponderado, errores agrupados)
# ------------------------------------------------------------------------------
paso("Cuadros 3, 4 y 5")
vc <- function(m, dd) vcovCL(m, cluster = dd$directorio, type = "HC1")   # CR1
comb <- function(m, V, terms) { L <- setNames(numeric(length(coef(m))), names(coef(m))); L[terms] <- 1
b <- sum(L * coef(m)); se <- sqrt(as.numeric(t(L) %*% V %*% L)); c(coef = b, se = se, p = pval(b, se)) }
resumen_mco <- function(m, dd, modelo) {
  V <- vc(m, dd); b <- coef(m); se <- sqrt(diag(V)); k <- length(b) - 1
  Fw <- as.numeric(t(b[-1]) %*% solve(V[-1, -1]) %*% b[-1]) / k
  s <- summary(m); G <- length(unique(dd$directorio))
  bind_rows(tibble(modelo, termino = names(b), coef = b, se = se, p = pval(b, se)),
            tibble(modelo, termino = c("N", "Poblacion", "R2", "R2_aj", "F_wald", "Hogares"),
                   coef = c(nobs(m), sum(dd$fex_anual), s$r.squared, s$adj.r.squared, Fw, G), se = NA,
                   p = c(NA, NA, NA, NA, pf(Fw, k, G - 1, lower.tail = FALSE), NA)))
}
f1 <- lw ~ educacion + experiencia + experiencia_sq
f2 <- lw ~ educacion + experiencia + experiencia_sq + mujer + informal
f3 <- lw ~ educacion + experiencia + experiencia_sq + mujer * informal
retornos <- list()
for (z in list(list("cuadro3.csv", datos_cartagena, "Cartagena"), list("cuadro4.csv", datos_caribe, "Resto"))) {
  dd <- z[[2]]; ms <- list(lm(f1, dd, weights = w), lm(f2, dd, weights = w), lm(f3, dd, weights = w))
  guardar(bind_rows(Map(resumen_mco, ms, list(dd, dd, dd), c("(1)", "(2)", "(3)"))), z[[1]])
  m <- ms[[3]]; b <- coef(m); Emed <- med_w(dd$experiencia, dd$fex)
  retornos[[z[[3]]]] <- tibble(zona = z[[3]], exp_mediana = Emed,
                               ret_educ_pct_m1 = 100 * (exp(coef(ms[[1]])["educacion"]) - 1), ret_educ_pct_m3 = 100 * (exp(b["educacion"]) - 1),
                               ret_exp_mediana_pct = 100 * (b["experiencia"] + 2 * b["experiencia_sq"] * Emed),
                               exp_maximo = -b["experiencia"] / (2 * b["experiencia_sq"]),
                               pen_hombre_inf_pct = 100 * (exp(b["informal"]) - 1),
                               pen_mujer_formal_pct = 100 * (exp(b["mujer"]) - 1),
                               pen_mujer_inf_pct = 100 * (exp(b["mujer"] + b["informal"] + b["mujer:informal"]) - 1))
}
guardar(bind_rows(retornos), "aux_retornos_penalizaciones.csv")
m3_cartagena <- lm(f3, datos_cartagena, weights = w)

f_conj <- lw ~ educacion + experiencia + experiencia_sq + mujer * informal * es_cartagena
m_conjunto <- lm(f_conj, data = datos, weights = w)
V_conj <- vc(m_conjunto, datos)
T_TERR <- c("mujer:es_cartagena", "informal:es_cartagena", "mujer:informal:es_cartagena")
pen_resto <- c("mujer", "informal", "mujer:informal")
pen_cart  <- c(pen_resto, T_TERR)
combs <- rbind(`b8+b9+b10` = comb(m_conjunto, V_conj, T_TERR),
               `Pen. mujer informal, resto` = comb(m_conjunto, V_conj, pen_resto),
               `Pen. mujer informal, Cartagena` = comb(m_conjunto, V_conj, pen_cart),
               `Brecha mujer informal vs hombre informal, Cartagena` = comb(m_conjunto, V_conj, c("mujer", "mujer:informal", "mujer:es_cartagena", "mujer:informal:es_cartagena")),
               `Brecha mujer informal vs hombre informal, resto` = comb(m_conjunto, V_conj, c("mujer", "mujer:informal")))
cuadro5 <- bind_rows(resumen_mco(m_conjunto, datos, "Conjunto"),
                     tibble(modelo = "Combinaciones", termino = rownames(combs), coef = combs[, 1], se = combs[, 2], p = combs[, 3]),
                     tibble(modelo = "Porcentajes", termino = c("Pen. mujer informal resto (%)", "Pen. mujer informal Cartagena (%)"),
                            coef = 100 * (exp(combs[2:3, 1]) - 1), se = NA, p = NA))
guardar(cuadro5, "cuadro5.csv")

# VIF del modelo 2 (sin interacciones, que son colineales por construcción)
vif2 <- car::vif(lm(f2, datos_cartagena, weights = w))
guardar(tibble(variable = names(vif2), VIF = as.numeric(vif2)), "aux_vif.csv")

# ------------------------------------------------------------------------------
# 3. Heckman con selección por sexo (y por territorio en el modelo conjunto)
# ------------------------------------------------------------------------------
paso("Heckman")
specs <- list(
  H1 = ~ educacion + edad + menores12,
  H2 = ~ educacion + edad + edad2 + menores12 + pareja,
  H3 = ~ educacion + edad + edad2 + menores12 + pareja + jefe + ln_ing_otros + sin_otros_perceptores)
excl <- list(H1 = "menores12", H2 = c("menores12", "pareja"),
             H3 = c("menores12", "pareja", "jefe", "ln_ing_otros", "sin_otros_perceptores"))
out_cart <- lw ~ educacion + experiencia + experiencia_sq + mujer * informal
# Estima un probit por grupo (sexo, o sexo x territorio), calcula lambda con el
# probit de cada grupo y añade lambda interactuada con cada grupo a la ecuación
# salarial: un theta por sexo (y territorio).
heckman_g <- function(dd, fsel, fout, grupos) {
  dd$w <- dd$fex / mean(dd$fex); dd$g <- interaction(dd[grupos], drop = TRUE, sep = "_")
  dd$lambda <- NA_real_; probits <- list()
  for (gg in levels(dd$g)) {
    s <- dd$g == gg
    pr <- suppressWarnings(glm(update(fsel, ocupado_ingreso ~ .), family = binomial("probit"),
                               data = dd[s, ], weights = w))
    z <- predict(pr, type = "link"); dd$lambda[s] <- dnorm(z) / pnorm(z); probits[[gg]] <- pr
  }
  emp <- dd[dd$ocupado_ingreso == 1, ]
  L <- model.matrix(~ g:lambda - 1, emp); colnames(L) <- paste0("theta_", levels(dd$g))
  X <- model.matrix(fout, emp)
  sal <- lm.wfit(cbind(X, L), emp$lw, emp$fex / mean(emp$fex))
  b <- setNames(sal$coefficients, c(colnames(X), colnames(L)))
  list(b = b, probits = probits, emp = emp, X = cbind(X, L), sal = sal)
}
heck_vec <- function(dd, fsel, fout, grupos, ex) {
  r <- heckman_g(dd, fsel, fout, grupos)
  pv <- unlist(lapply(names(r$probits), function(g) setNames(coef(r$probits[[g]]), paste0("S", g, "_", names(coef(r$probits[[g]]))))))
  c(r$b, pv)
}
tabla_heck <- function(dd, spec, fout, grupos, B, nombre) {
  est <- heck_vec(dd, specs[[spec]], fout, grupos, excl[[spec]])
  bt <- boot_hogares(dd, function(d) heck_vec(d, specs[[spec]], fout, grupos, excl[[spec]]), B)
  se <- apply(bt[, names(est), drop = FALSE], 2, sd, na.rm = TRUE)
  tibble(modelo = nombre, spec = spec, termino = names(est), coef = est, se = se, p = pval(est, se))
}
pet_cart  <- filter(pet, es_cartagena == 1)
pet_resto <- filter(pet, es_cartagena == 0)
heck_cart <- bind_rows(lapply(names(specs), function(s) tabla_heck(pet_cart, s, out_cart, "mujer", B_CART, "Cartagena")))
guardar(heck_cart, "cuadro6_y_A1_heckman_cartagena.csv")
paso("Heckman resto del Caribe y conjunto")
heck_resto <- bind_rows(lapply(names(specs), function(s) tabla_heck(pet_resto, s, out_cart, "mujer", B_CONJ, "Resto")))
guardar(heck_resto, "cuadroA1b_heckman_resto.csv")
out_conj <- lw ~ educacion + experiencia + experiencia_sq + mujer * informal * es_cartagena
heck_conj_fun <- function(d, s) { v <- heck_vec(d, specs[[s]], out_conj, c("mujer", "es_cartagena"), excl[[s]])
c(v, comb8910 = sum(v[T_TERR])) }
heck_conj <- bind_rows(lapply(names(specs), function(s) {
  est <- heck_conj_fun(pet, s); bt <- boot_hogares(pet, function(d) heck_conj_fun(d, s), B_CONJ)
  se <- apply(bt[, names(est), drop = FALSE], 2, sd, na.rm = TRUE)
  tibble(modelo = "Conjunto", spec = s, termino = names(est), coef = est, se = se, p = pval(est, se)) }))
guardar(heck_conj, "cuadroA1c_heckman_conjunto.csv")
# Tamaños de muestra de la selección
guardar(tibble(muestra = c("Cartagena", "Resto", "Conjunto"),
               N_seleccion = c(nrow(pet_cart), nrow(pet_resto), nrow(pet)),
               N_salario = c(sum(pet_cart$ocupado_ingreso), sum(pet_resto$ocupado_ingreso), sum(pet$ocupado_ingreso)),
               Poblacion = c(sum(pet_cart$fex_anual), sum(pet_resto$fex_anual), sum(pet$fex_anual))),
        "aux_heckman_muestras.csv")

# ------------------------------------------------------------------------------
# 4. Cotas de Lee (2009), Cartagena
#   Acotan la brecha media entre hombres y mujeres que estarían ocupados con
#   ingreso válido cualquiera que fuera su sexo ("siempre ocupados"), bajo
#   monotonicidad. Dentro de celdas, la brecha se pondera con la distribución de
#   las mujeres ocupadas por celda, por eso difiere de la brecha simple.
# ------------------------------------------------------------------------------
paso("Cotas de Lee")
media_recortada <- function(x, w, q, cola) { o <- order(x); x <- x[o]; w <- w[o] / sum(w); cw <- cumsum(w)
keep <- if (cola == "sup") cw <= 1 - q + 1e-12 else (cw - w) >= q - 1e-12
weighted.mean(x[keep], w[keep]) }
lee <- function(d) {
  m <- d[d$mujer == 0, ]; f <- d[d$mujer == 1, ]
  Pm <- weighted.mean(m$ocupado_ingreso, m$fex); Pf <- weighted.mean(f$ocupado_ingreso, f$fex)
  me <- m[m$ocupado_ingreso == 1, ]; fe <- f[f$ocupado_ingreso == 1, ]
  mum <- weighted.mean(me$lw, me$fex); muf <- weighted.mean(fe$lw, fe$fex)
  if (Pm >= Pf) { q <- (Pm - Pf) / Pm
  c(obs = mum - muf, inf = media_recortada(me$lw, me$fex, q, "sup") - muf,
    sup = media_recortada(me$lw, me$fex, q, "inf") - muf, Pm = Pm, Pf = Pf)
  } else { q <- (Pf - Pm) / Pf
  c(obs = mum - muf, inf = mum - media_recortada(fe$lw, fe$fex, q, "inf"),
    sup = mum - media_recortada(fe$lw, fe$fex, q, "sup"), Pm = Pm, Pf = Pf) }
}
lee_celdas <- function(d) {
  r <- lapply(split(d, d$celda), function(dd) {
    if (sum(dd$ocupado_ingreso == 1 & dd$mujer == 1) < 20 || sum(dd$ocupado_ingreso == 1 & dd$mujer == 0) < 20) return(NULL)
    c(lee(dd)[1:3], peso = sum(dd$fex[dd$ocupado_ingreso == 1 & dd$mujer == 1])) })
  r <- do.call(rbind, r); w <- r[, "peso"] / sum(r[, "peso"]); colSums(r[, 1:3] * w)
}
pet_cart <- pet_cart %>% mutate(celda = interaction(cut(educacion, c(-1, 5, 11, 15, 30)),
                                                    cut(edad, c(17, 29, 44, 65)), drop = TRUE))
lee_fun <- function(d) c(setNames(lee(d), paste0("LEE_", c("obs", "inf", "sup", "Pm", "Pf"))),
                         setNames(lee_celdas(d), paste0("LEEC_", c("obs", "inf", "sup"))))
lee_est <- lee_fun(pet_cart); lee_bt <- boot_hogares(pet_cart, lee_fun, B_CART)
lee_se <- apply(lee_bt, 2, sd)
# IC 95 % de Imbens y Manski (2004)
im <- function(lo, hi, slo, shi) { cn <- uniroot(function(c) pnorm(c + (hi - lo) / max(slo, shi)) - pnorm(-c) - 0.95, c(0, 5))$root
c(lo - cn * slo, hi + cn * shi) }
guardar(tibble(termino = names(lee_est), coef = lee_est, se = lee_se, p = NA,
               IC_inf = c(NA, im(lee_est[2], lee_est[3], lee_se[2], lee_se[3])[1], NA, NA, NA, NA, im(lee_est[7], lee_est[8], lee_se[7], lee_se[8])[1], NA),
               IC_sup = c(NA, NA, im(lee_est[2], lee_est[3], lee_se[2], lee_se[3])[2], NA, NA, NA, NA, im(lee_est[7], lee_est[8], lee_se[7], lee_se[8])[2])),
        "cuadroA2_lee.csv")

# ------------------------------------------------------------------------------
# 5. Robustez del resultado territorial (Cuadro A3)
# ------------------------------------------------------------------------------
paso("Robustez territorial")
clave_terr <- function(m, dd) { V <- vc(m, dd)
rbind(b7 = c(coef(m)["mujer:informal"], sqrt(V["mujer:informal", "mujer:informal"])),
      b10 = c(coef(m)["mujer:informal:es_cartagena"], sqrt(V["mujer:informal:es_cartagena", "mujer:informal:es_cartagena"])),
      b8910 = comb(m, V, T_TERR)[1:2]) }
rob_spec <- function(dd, f, nombre) { dd <- norm_w(dd); m <- lm(f, dd, weights = w); k <- clave_terr(m, dd)
tibble(especificacion = nombre, termino = rownames(k), coef = k[, 1], se = k[, 2], p = pval(k[, 1], k[, 2]), N = nobs(m)) }
f_conj_edad <- lw ~ educacion + edad + edad2 + mujer * informal * es_cartagena
f_conj_ctrl <- update(f_conj, . ~ . + rama1 + ocupacion1)
f_conj_mig  <- update(f_conj, . ~ . + migrante_interno + migrante_internacional)
f_conj_full <- lw ~ (educacion + experiencia + experiencia_sq + mujer * informal) * es_cartagena
d_dane <- datos %>% mutate(informal = informal_dane)
rob <- bind_rows(
  rob_spec(datos, f_conj, "1. Principal"),
  rob_spec(datos_sr, f_conj, "2. Sin recorte de atípicos"),
  rob_spec(filter(datos, es_cartagena == 1 | urbano == 1), f_conj, "3. Resto: solo cabeceras municipales"),
  rob_spec(filter(datos, capital == 1), f_conj, "4. Resto: solo capitales del Caribe"),
  rob_spec(d_dane, f_conj, "5. Informalidad oficial del DANE"),
  rob_spec(filter(datos, segundo_empleo == 0), f_conj, "6. Sin segundo empleo"),
  rob_spec(datos, f_conj_edad, "7. Edad en lugar de experiencia"),
  rob_spec(datos, f_conj_ctrl, "8. Controles de rama y ocupación"),
  rob_spec(datos, f_conj_mig, "9. Controles de migración"),
  rob_spec(filter(datos, migrante_internacional == 0), f_conj, "10. Sin nacidos en el exterior"),
  rob_spec(datos, f_conj_full, "11. Totalmente interactuado"))
hc <- heck_conj %>% filter(termino %in% c("mujer:informal", "mujer:informal:es_cartagena", "comb8910")) %>%
  mutate(especificacion = paste0("12. Heckman conjunto (", spec, ")"),
         termino = recode(termino, "mujer:informal" = "b7", "mujer:informal:es_cartagena" = "b10", "comb8910" = "b8910"),
         N = sum(pet$ocupado_ingreso)) %>% select(especificacion, termino, coef, se, p, N)
cuadroA3 <- bind_rows(rob, hc)
guardar(cuadroA3, "cuadroA3_robustez_territorial.csv")
# Robustez de la doble penalización en Cartagena (b6), mismas especificaciones
rob_c <- function(dd, f, nombre) { dd <- norm_w(filter(dd, es_cartagena == 1)); m <- lm(f, dd, weights = w); V <- vc(m, dd)
tibble(especificacion = nombre, coef = coef(m)["mujer:informal"], se = sqrt(V["mujer:informal", "mujer:informal"]),
       p = pval(coef, se), mujer = coef(m)["mujer"], N = nobs(m)) }
guardar(bind_rows(rob_c(datos, f3, "Principal"), rob_c(datos_sr, f3, "Sin recorte"), rob_c(d_dane, f3, "Informalidad DANE"),
                  rob_c(filter(datos, segundo_empleo == 0), f3, "Sin segundo empleo"),
                  rob_c(datos, lw ~ educacion + edad + edad2 + mujer * informal, "Edad"),
                  rob_c(datos, update(f3, . ~ . + rama1 + ocupacion1), "Rama y ocupación"),
                  rob_c(datos, update(f3, . ~ . + migrante_interno + migrante_internacional), "Controles de migración"),
                  rob_c(filter(datos, migrante_internacional == 0), f3, "Sin nacidos en el exterior")),
        "aux_robustez_cartagena_b6.csv")

# Migración: composición (ponderada) y coeficientes de los controles en Cartagena y el resto
mig_desc <- datos %>% group_by(nombre_zona, sexo = ifelse(mujer == 1, "Mujeres", "Hombres"), sector = ifelse(informal == 1, "Informal", "Formal")) %>%
  summarise(n = n(), interno = weighted.mean(migrante_interno, fex, na.rm = TRUE),
            internacional = weighted.mean(migrante_internacional, fex, na.rm = TRUE),
            venezolano = weighted.mean(venezolano, fex, na.rm = TRUE), .groups = "drop")
guardar(mig_desc, "aux_migracion_composicion.csv")
m_mig <- lm(f_conj_mig, norm_w(datos), weights = w); V_mig <- vc(m_mig, norm_w(datos))
guardar(tibble(termino = c("migrante_interno", "migrante_internacional"), coef = coef(m_mig)[termino],
               se = sqrt(diag(V_mig)[termino]), p = pval(coef, se)), "aux_migracion_coeficientes.csv")

# ------------------------------------------------------------------------------
# 6. Oaxaca-Blinder (Cartagena): variantes y bootstrap conjunto
# ------------------------------------------------------------------------------
paso("Oaxaca-Blinder")
f_ob    <- lw ~ educacion + experiencia + experiencia_sq + informal
f_ob_si <- lw ~ educacion + experiencia + experiencia_sq
ob_core <- function(h, m, f, ref, yh = h$lw, ym = m$lw) {
  Xh <- model.matrix(f, h); Xm <- model.matrix(f, m)
  bh <- lm.wfit(Xh, yh, h$w)$coefficients; bm <- lm.wfit(Xm, ym, m$w)$coefficients
  xh <- colSums(Xh * h$w) / sum(h$w); xm <- colSums(Xm * m$w) / sum(m$w)
  bstar <- switch(ref, reimers = 0.5 * bh + 0.5 * bm, hombres = bh,
                  neumark = { X <- rbind(Xh, Xm); g <- c(rep(0, nrow(Xh)), rep(1, nrow(Xm)))
                  lm.wfit(cbind(X, g), c(yh, ym), c(h$w, m$w))$coefficients[seq_len(ncol(X))] })
  tot <- sum(xh * bh) - sum(xm * bm); ex <- sum((xh - xm) * bstar)
  c(total = tot, explicado = ex, no_explicado = tot - ex)
}
ob_all <- function(pp) {
  pp$w <- pp$fex / mean(pp$fex); e <- pp[pp$ocupado_ingreso == 1, ]
  h <- e[e$mujer == 0, ]; m <- e[e$mujer == 1, ]
  r <- c(setNames(ob_core(h, m, f_ob, "reimers"), paste0("reimers_", c("total", "explicado", "no_explicado"))),
         setNames(ob_core(h, m, f_ob_si, "reimers"), paste0("sin_inf_", c("total", "explicado", "no_explicado"))),
         setNames(ob_core(h, m, f_ob, "neumark"), paste0("neumark_", c("total", "explicado", "no_explicado"))),
         setNames(ob_core(h, m, f_ob, "hombres"), paste0("hombres_", c("total", "explicado", "no_explicado"))))
  # Corregida por selección (H del Cuadro 6): se resta theta_g * lambda a cada sexo
  hk <- heckman_g(pp, specs[[SPEC_PRINCIPAL]], f_ob, "mujer"); em <- hk$emp
  th <- hk$b[c("theta_0", "theta_1")]
  em$ycorr <- em$lw - ifelse(em$mujer == 1, th[2], th[1]) * em$lambda
  hh <- em[em$mujer == 0, ]; mm <- em[em$mujer == 1, ]; hh$w <- hh$fex / mean(em$fex); mm$w <- mm$fex / mean(em$fex)
  c(r, setNames(ob_core(hh, mm, f_ob, "reimers", hh$ycorr, mm$ycorr), paste0("heckman_", c("total", "explicado", "no_explicado"))))
}
SPEC_PRINCIPAL <- Sys.getenv("SPEC_PRINCIPAL", "H2")
ob_est <- ob_all(pet_cart); ob_bt <- boot_hogares(pet_cart, ob_all, B_CART); ob_se <- apply(ob_bt, 2, sd)
cuadro7 <- tibble(termino = names(ob_est), coef = ob_est, se = ob_se, p = pval(ob_est, ob_se)) %>%
  mutate(variante = sub("_(total|explicado|no_explicado)$", "", termino),
         componente = str_extract(termino, "(total|explicado|no_explicado)$")) %>%
  group_by(variante) %>% mutate(pct = 100 * coef / coef[componente == "total"]) %>% ungroup()
guardar(cuadro7, "cuadro7_y_A4_oaxaca.csv")

# ------------------------------------------------------------------------------
# 7. Regresión cuantílica (Cartagena)
# ------------------------------------------------------------------------------
paso("Regresión cuantílica")
taus <- c(0.10, 0.25, 0.50, 0.75, 0.90)
f_rq <- lw ~ educacion + experiencia + experiencia_sq + informal + mujer + mujer:informal
f_rq_sector <- lw ~ educacion + experiencia + experiencia_sq + mujer
rq_all <- function(dd) { dd$w <- dd$fex / mean(dd$fex)
b <- coef(rq(f_rq, tau = taus, data = dd, weights = w, method = "fn"))
brecha_inf <- b["mujer", ] + b["informal:mujer", ]
bf <- coef(rq(f_rq_sector, tau = taus, data = dd[dd$informal == 0, ], weights = w, method = "fn"))["mujer", ]
bi <- coef(rq(f_rq_sector, tau = taus, data = dd[dd$informal == 1, ], weights = w, method = "fn"))["mujer", ]
c(as.vector(b), brecha_inf,
  dif_mujer_90_50 = b["mujer", 5] - b["mujer", 3], dif_mujer_10_50 = b["mujer", 1] - b["mujer", 3],
  dif_brinf_90_50 = brecha_inf[5] - brecha_inf[3], dif_brinf_10_50 = brecha_inf[1] - brecha_inf[3],
  dif_brinf_10_90 = brecha_inf[1] - brecha_inf[5], dif_mujer_90_10 = b["mujer", 5] - b["mujer", 1],
  bf, bi) }
rq_est <- rq(f_rq, tau = taus, data = datos_cartagena, weights = w, method = "fn"); b_rq <- coef(rq_est)
est <- rq_all(datos_cartagena); bt <- boot_hogares(datos_cartagena, rq_all, B_RQ); se <- apply(bt, 2, sd)
nk <- nrow(b_rq) * length(taus)
cuadro8 <- expand_grid(tau = taus, termino = rownames(b_rq)) %>%
  mutate(coef = est[1:nk], se = se[1:nk], p = pval(coef, se))
guardar(cuadro8, "cuadro8.csv")
ext <- tibble(termino = c(paste0("brecha_informal_tau", taus),
                          c("dif_mujer_90_50", "dif_mujer_10_50", "dif_brinf_90_50", "dif_brinf_10_50", "dif_brinf_10_90", "dif_mujer_90_10"),
                          paste0("mujer_formal_sep_tau", taus), paste0("mujer_informal_sep_tau", taus)),
              coef = est[(nk + 1):length(est)], se = se[(nk + 1):length(est)]) %>% mutate(p = pval(coef, se))
guardar(ext, "cuadroA5_cuantilica_contrastes_y_sectores.csv")

# ------------------------------------------------------------------------------
# 8. Figuras
# ------------------------------------------------------------------------------
paso("Figuras")
coma <- function(acc = 0.01) scales::label_number(accuracy = acc, decimal.mark = ",", big.mark = ".", style_negative = "minus")
pesos <- scales::label_number(accuracy = 1, prefix = "$", big.mark = ".", decimal.mark = ",")
tema_rev <- theme_classic(base_size = 9, base_family = "serif") +
  theme(axis.text = element_text(color = "black"), strip.background = element_blank(),
        strip.text = element_text(face = "bold", size = 9), legend.position = "bottom",
        legend.title = element_blank(), panel.grid.major.y = element_line(color = "grey90", linewidth = 0.3))
guardar_fig <- function(g, nombre, ancho_cm = 11.5, alto_cm = 8) {
  f <- function(ext) file.path(ruta_plots, paste0(nombre, ".", ext))
  ggsave(f("tiff"), g, width = ancho_cm, height = alto_cm, units = "cm", dpi = 600, compression = "lzw", bg = "white")
  ggsave(f("png"),  g, width = ancho_cm, height = alto_cm, units = "cm", dpi = 600, bg = "white")
  tryCatch(ggsave(f("pdf"), g, width = ancho_cm, height = alto_cm, units = "cm", device = cairo_pdf), error = function(e) NULL)
  tryCatch(ggsave(f("eps"), g, width = ancho_cm, height = alto_cm, units = "cm", device = cairo_ps), error = function(e) NULL)
}
sect <- function(x) factor(ifelse(x == 1, "Informal", "Formal"), levels = c("Formal", "Informal"))
sexo <- function(x) factor(ifelse(x == 1, "Mujeres", "Hombres"), levels = c("Hombres", "Mujeres"))

# Figura 1: densidad del ln(salario por hora), eje acotado y mínimo legal por hora
g1 <- ggplot(datos %>% group_by(nombre_zona, informal) %>% mutate(wd = fex / sum(fex)),
             aes(x = lw, linetype = sect(informal), fill = sect(informal), weight = wd)) +
  geom_density(alpha = 0.35, linewidth = 0.4, adjust = 0.8) +
  geom_vline(xintercept = mean(log_min_hora), linetype = "dotted", linewidth = 0.4) +
  facet_wrap(~nombre_zona) + scale_fill_manual(values = c("grey35", "grey80")) +
  scale_x_continuous(limits = c(6, 11), breaks = 6:11, labels = coma(1)) + scale_y_continuous(labels = coma(0.1)) +
  labs(x = "Logaritmo del salario por hora", y = "Densidad") + tema_rev
guardar_fig(g1, "Figura_1_densidad_salarios", alto_cm = 7)

# Figura 2: salario medio por hora según sexo y sector
barras <- datos %>% group_by(nombre_zona, Sexo = sexo(mujer), Sector = sect(informal)) %>%
  summarise(Salario = wm(salario_hora, fex), .groups = "drop")
g2 <- ggplot(barras, aes(Sector, Salario, fill = Sexo)) +
  geom_col(position = position_dodge(0.75), width = 0.7, color = "black", linewidth = 0.3) +
  geom_text(aes(label = pesos(Salario)), position = position_dodge(0.75), vjust = -0.4, size = 1.9, family = "serif") +
  facet_wrap(~nombre_zona) + scale_fill_manual(values = c("grey35", "grey80")) +
  scale_y_continuous(labels = pesos, expand = expansion(mult = c(0, 0.12))) +
  labs(x = NULL, y = "Salario medio por hora (COP)") + tema_rev
guardar_fig(g2, "Figura_2_salario_genero_formalidad", alto_cm = 7.5)

# Figura 3: salario por hora predicho (mediana condicional) según escolaridad
exp_med <- med_w(datos_cartagena$experiencia, datos_cartagena$fex)
esc <- expand.grid(educacion = 0:21, experiencia = exp_med, mujer = 0:1, informal = 0:1) %>%
  mutate(experiencia_sq = experiencia^2)
Xn <- model.matrix(delete.response(terms(m3_cartagena)), esc)
fit <- as.vector(Xn %*% coef(m3_cartagena))
se_cl <- sqrt(rowSums((Xn %*% vc(m3_cartagena, datos_cartagena)) * Xn))
esc <- esc %>% mutate(y = exp(fit), lo = exp(fit - 1.96 * se_cl), hi = exp(fit + 1.96 * se_cl),
                      Sexo = sexo(mujer), Sector = sect(informal))
g3 <- ggplot(esc, aes(educacion, y, linetype = Sexo)) +
  geom_ribbon(aes(ymin = lo, ymax = hi, group = Sexo), fill = "grey85", color = NA) +
  geom_line(linewidth = 0.6) + facet_wrap(~Sector) +
  scale_y_continuous(labels = pesos) + scale_x_continuous(breaks = seq(0, 21, 3)) +
  labs(x = "Años de educación aprobados", y = "Salario por hora predicho (COP)") + tema_rev
guardar_fig(g3, "Figura_3_margenes_predictivos", alto_cm = 7.5)
guardar(esc %>% filter(educacion %in% c(11, 16, 21)) %>% select(educacion, Sexo, Sector, y, lo, hi), "aux_margenes.csv")

# Figura 4: Oaxaca-Blinder (variante principal)
c7 <- cuadro7 %>% filter(variante == "reimers")
ob_fig <- c7 %>% filter(componente != "total") %>%
  mutate(etiqueta = factor(ifelse(componente == "explicado", "Efecto dotación\n(explicado)", "Efecto estructura\n(no explicado)"),
                           levels = c("Efecto dotación\n(explicado)", "Efecto estructura\n(no explicado)")),
         lo = coef - 1.96 * se, hi = coef + 1.96 * se,
         rotulo = paste0(formatC(coef, format = "f", digits = 3, decimal.mark = ","), "\n(",
                         formatC(pct, format = "f", digits = 1, decimal.mark = ","), " %)"))
tot <- c7$coef[c7$componente == "total"]
g4 <- ggplot(ob_fig, aes(etiqueta, coef, fill = etiqueta)) +
  geom_col(width = 0.55, color = "black", linewidth = 0.3) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.12, linewidth = 0.4) +
  geom_hline(yintercept = 0, linewidth = 0.4) + geom_hline(yintercept = tot, linetype = "dashed", linewidth = 0.4) +
  annotate("text", x = 1.5, y = tot, vjust = -0.5, family = "serif", size = 2.7,
           label = paste0("Brecha total = ", formatC(tot, format = "f", digits = 3, decimal.mark = ","))) +
  geom_text(aes(label = rotulo, y = ifelse(coef >= 0, hi, lo), vjust = ifelse(coef >= 0, -0.3, 1.3)),
            family = "serif", size = 2.7, lineheight = 0.9) +
  scale_fill_manual(values = c("grey75", "grey30"), guide = "none") +
  scale_y_continuous(labels = coma(0.01), expand = expansion(mult = 0.18)) +
  labs(x = NULL, y = "Diferencia en ln(salario por hora)") + tema_rev
guardar_fig(g4, "Figura_4_oaxaca", alto_cm = 8.5)

# Figura 5: brecha de género por cuantil en cada sector (modelo conjunto de Cartagena)
mco_f <- coef(m3_cartagena)["mujer"]; mco_i <- mco_f + coef(m3_cartagena)["mujer:informal"]
rq_fig <- bind_rows(
  cuadro8 %>% filter(termino == "mujer") %>% transmute(tau, coef, se, panel = "A. Formal:\nMujer", mco = mco_f),
  ext %>% filter(str_detect(termino, "^brecha_informal")) %>%
    transmute(tau = taus, coef, se, panel = "B. Informal: Mujer +\nMujer × Informal", mco = mco_i)) %>%
  mutate(lo = coef - 1.96 * se, hi = coef + 1.96 * se)
g5 <- ggplot(rq_fig, aes(tau, coef)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = "grey80") + geom_hline(yintercept = 0, linewidth = 0.4) +
  geom_hline(aes(yintercept = mco), linetype = "dashed", linewidth = 0.4) +
  geom_line(linewidth = 0.6) + geom_point(size = 1.5, shape = 21, fill = "white") +
  facet_wrap(~panel) + scale_x_continuous(breaks = taus, labels = coma(0.01)) + scale_y_continuous(labels = coma(0.01)) +
  labs(x = "Cuantil de la distribución salarial (τ)", y = "Brecha de género en ln(salario por hora)") +
  tema_rev + theme(strip.text = element_text(size = 8), panel.spacing.x = unit(0.5, "cm"))
guardar_fig(g5, "Figura_5_cuantilica", alto_cm = 7.5)

paso("Terminado")
cat("\nListo. Cuadros en:", ruta_tablas, "\nFiguras en:", ruta_plots, "\n")
ggsave(here("output_plots", "04_margenes_predictivos_cartagena.png"), grafico_predicciones, width = 9.5, height = 6, dpi = 300)

print("--- ¡Gráfico de márgenes predictivos guardado con éxito! ---")

