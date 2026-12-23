# descriptivos_tres_olas.R: tablas descriptivas del artículo (muestra, grupos de contacto, covariables y faltantes) en las tres olas.
#
# Se escribió el 23-12-2026, después de la confirmación. No contrasta hipótesis y no forma parte del código cerrado. Usa las mismas funciones
# del código cerrado para construir las variables y escribe solo agregados. Las olas 1 y 2 se comparan con descriptivos_por_grupo_olas_1_2.csv.
#
#   Rscript 01_scripts/descriptivos_tres_olas.R
here::i_am("01_scripts/descriptivos_tres_olas.R"); source(here::here("01_scripts", "00_configuracion.R")); for (f in c("elsi.R", "analisis.R")) source(here("01_scripts", "funciones", f))
VARS <- c("am_p", "fa_p", "hijos_p", VAR_BASE, VAR_SALUD)
una <- function(o) {
  d <- construir(leer_ola(o)); au <- d$asistida %in% 0; con <- au & !is.na(d$sint7); com <- con & complete.cases(d[, VARS])
  flujo <- data.frame(ola = o, paso = c("Interviewed", "Assisted interview", "Assisted interview not recorded", "Seven items incomplete", "Analytic sample", "Missing contact or covariates", "Complete cases"),
                      n = c(nrow(d), sum(d$asistida %in% 1), sum(is.na(d$asistida)), sum(au & is.na(d$sint7)), sum(con), sum(con & !com), sum(com)))
  s <- diseno(d); d$con <- as.numeric(con); s <- update(s, con = d$con, g = d$g_p3); sc <- subset(s, con == 1); sz <- subset(sc, !is.na(g))
  media <- function(x, S) sin_aviso_upm(coef(svymean(as.formula(paste0("~", x)), S, na.rm = TRUE))[[1]]); de <- function(x, S) sin_aviso_upm(sqrt(coef(svyvar(as.formula(paste0("~", x)), S, na.rm = TRUE))[[1]]))
  f <- function(x) sin_aviso_upm(as.vector(coef(svyby(as.formula(paste0("~", x)), ~g, sz, svymean, na.rm = TRUE)))); z <- sz$variables
  grupos_t <- data.frame(ola = o, grupo = NIV_G, n = as.vector(table(z$g)), pct = 100 * as.vector(prop.table(svytable(~g, sz))), edad = f("edad"), mujeres = f("mujer"), solo = f("solo"), limitacion = f("lim"), desventaja_inf = f("inf"), sintomas = f("sint7"), dep8 = f("dep8"))
  # Características de la muestra del análisis: n sin ponderar y % o media (DE) con pesos
  car <- do.call(rbind, lapply(c("edad", "sint7", "inf", "mujer", "raza", "region_f", "rural", "rur_inf", "educ", "civil", "solo", "am_p", "fa_p", "hijos_p", "lim", "enf", "vista", "oido", "dx_dep", "dep8"), function(v) { x <- z0 <- sc$variables[[v]]
    if (v %in% c("edad", "sint7", "inf")) return(data.frame(ola = o, variable = v, nivel = "mean (SD)", n = sum(!is.na(x)), valor = media(v, sc), de = de(v, sc)))
    k <- sin_aviso_upm(prop.table(svytable(as.formula(paste0("~", v)), sc))); t <- table(x); data.frame(ola = o, variable = v, nivel = names(k), n = as.vector(t[names(k)]), valor = 100 * as.vector(k), de = NA) }))
  ing <- sin_aviso_upm(as.vector(coef(svyquantile(~exp(loging) - 1, subset(sc, !is.na(loging)), c(.25, .5, .75))))); car <- rbind(car, data.frame(ola = o, variable = "ingreso", nivel = c("P25", "median", "P75"), n = sum(!is.na(sc$variables$loging)), valor = ing, de = NA))
  falt <- data.frame(ola = o, variable = VARS, n = vapply(VARS, function(v) sum(con & is.na(d[[v]])), 0), pct = vapply(VARS, function(v) 100 * mean(is.na(d[[v]][con])), 0), row.names = NULL)
  dis <- data.frame(ola = o, estratos = length(unique(d$stratum)), upm = length(unique(d$upm)), upm_muestra = length(unique(d$upm[con])), gl = degf(sc), peso_min = min(d$calibrated_weight), peso_max = max(d$calibrated_weight), edad_min = min(d$edad[con]), edad_max = max(d$edad[con]), media_sint7 = media("sint7", sc), de_sint7 = de("sint7", sc), media_cesd8 = media("cesd8", sc), dep8 = 100 * media("dep8", sc))
  # Consistencia interna de los siete ítems (alfa de Cronbach, equivalente a KR-20 con ítems sí o no, sin ponderar)
  crudo <- leer_ola(o); D <- cbind(si_no(crudo$r2), si_no(crudo$r3), si_no(crudo$r4), 1 - si_no(crudo$r5), 1 - si_no(crudo$r7), si_no(crudo$r8), si_no(crudo$r9))[con, ]; V <- cov(D); dis$alfa7 <- 7 / 6 * (1 - sum(diag(V)) / sum(V))
  list(flujo = flujo, grupos = grupos_t, caracteristicas = car, faltantes = falt, diseno = dis)
}
R <- mclapply(1:3, una, mc.cores = 3); detener(R, "una ola")
for (x in names(R[[1]])) { T <- do.call(rbind, lapply(R, `[[`, x)); write.csv(T, file.path(RUTAS$tablas, paste0("descriptivos_", x, "_tres_olas.csv")), row.names = FALSE); if (x != "caracteristicas") { cat("\n==", x, "\n"); print(T, digits = 4, row.names = FALSE) } }
A <- read.csv(file.path(RUTAS$tablas, "descriptivos_por_grupo_olas_1_2.csv")); B <- do.call(rbind, lapply(R[1:2], `[[`, "grupos")); stopifnot(identical(as.integer(A$n), as.integer(B$n)), max(abs(A$pct - round(B$pct, 1))) < 1e-9, max(abs(as.matrix(A[, 5:11]) - as.matrix(B[, 5:11]))) < 1e-5)
cat("\nLas olas 1 y 2 coinciden con la tabla de la exploración.\n")
