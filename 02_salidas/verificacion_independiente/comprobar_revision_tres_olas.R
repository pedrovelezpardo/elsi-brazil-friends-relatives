# comprobar_revision_tres_olas.R: repite por otro camino las cifras nuevas de 01_scripts/revision_tres_olas.R, en casos completos y sin imputar.
#   1. «Sin amigos menos sin familiares» se obtiene cambiando la categoría de referencia y con svycontrast(), sin la función combinar().
#   2. H1 dentro de la unidad primaria se obtiene con una variable indicadora por unidad (lm con pesos), sin restar medias.
# Las cifras publicadas usan 20 imputaciones, así que deben parecerse, no coincidir. Se comparan también con la versión de casos completos de las funciones del
# proyecto, que sí debe coincidir. Solo imprime estimaciones.
#   Rscript 02_salidas/verificacion_independiente/comprobar_revision_tres_olas.R
here::i_am("02_salidas/verificacion_independiente/comprobar_revision_tres_olas.R"); source(here::here("01_scripts", "00_configuracion.R")); for (f in c("elsi.R", "analisis.R")) source(here("01_scripts", "funciones", f))
R <- read.csv(file.path(RUTAS$tablas, "revision_tres_olas.csv")); XT <- paste("am_p + fa_p + hijos_p +", BASE, SALUD); XS <- paste("g + hijos_p +", BASE, SALUD)
una <- function(o) {
  d <- if (o == 3) construir(leer_ola(3)) else readRDS(here("02_salidas", "intermedios", sprintf("ola%d.rds", o))); D <- completos(d)[[1]]; prop <- d$asistida %in% 0
  D$ok <- as.numeric(complete.cases(D[, all.vars(as.formula(paste("sint7 ~", XT)))]) & prop); des <- svydesign(ids = ~psu, strata = ~stratum, weights = ~calibrated_weight, data = D, nest = TRUE); options(survey.lonely.psu = "adjust"); s <- subset(des, ok == 1)
  m <- svyglm(as.formula(paste("sint7 ~", XT)), s); b <- names(coef(m)); k <- setNames(rep(0, length(b)), b); k["am_pno_tiene"] <- 1; k["fa_pno_tiene"] <- -1; v <- svycontrast(m, list(x = k)); propio <- combinar(ajustar(list(D), "sint7", XT, prop, nucleos = 1), c(am_pno_tiene = 1, fa_pno_tiene = -1), "x")
  stopifnot(abs(coef(v) - propio$est) < 1e-8, abs(SE(v) - propio$ee) < 1e-8)
  z <- D[D$ok == 1 & !is.na(D$g), ]; q <- lm(as.formula(paste("sint7 ~", XS, "+ factor(upm)")), z, weights = calibrated_weight); c4 <- ajustar_dentro(list(D), "sint7", XS, "upm", prop, 1)[[1]]; pf <- weighted.mean(z$g %in% c("solo_ami", "ninguno"), z$calibrated_weight); h <- function(x) (1 - pf) * x[["gsolo_par"]] + pf * x[["gninguno"]] - pf * x[["gsolo_ami"]]
  stopifnot(abs(h(coef(q)) - h(c4$b)) < 1e-6); pub <- function(a, c) { r <- R[R$ola == o & R$analisis == a & R$contraste == c, ]; sprintf("%.2f (%.2f a %.2f)", r$est, r$li, r$ls) }
  data.frame(ola = o, n = nrow(z), vinculo_completos = sprintf("%.2f (ee %.2f)", coef(v), SE(v)), vinculo_publicado = pub("Vínculo", "sin amigos menos sin familiares"), h1_unidad_completos = sprintf("%.2f", h(coef(q))), h1_unidad_publicado = pub("H1 dentro de la unidad", "H1")) }
options(width = 200); print(do.call(rbind, lapply(1:3, una)), row.names = FALSE); cat("Las dos rutas coinciden en casos completos.\n")
