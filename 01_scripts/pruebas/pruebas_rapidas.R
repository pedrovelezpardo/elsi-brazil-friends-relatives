# pruebas_rapidas.R: comprobaciones con respuesta conocida. El candado las corre al cerrar cada turno en que cambió el código (comprobaciones.yaml).
suppressMessages({here::i_am("01_scripts/pruebas/pruebas_rapidas.R"); source(here::here("01_scripts", "00_configuracion.R")); for (f in c("elsi.R", "analisis.R")) source(here("01_scripts", "funciones", f))})
n <- 0; ok <- function(cond, que) { if (!isTRUE(all(cond))) stop("Falló: ", que, call. = FALSE); n <<- n + 1; cat("  bien:", que, "\n") }; falla <- function(expr) inherits(try(expr, silent = TRUE), "try-error")
# Contacto y grupos
ok(identical(as.character(vinculo(c(1, 1, 0, 1, 9), c(3, 4, 8, 9, 8))), c("contacto", "sin_contacto", "no_tiene", NA, NA)), "vinculo() clasifica contacto, sin contacto, no tiene y no sabe")
ok(identical(as.character(vinculo(c(1, 1), cbind(c(6, 9), c(2, 6)))), c("contacto", NA)), "vinculo() cuenta cualquier vía y deja sin dato si una vía falta y la otra no alcanza")
ok(identical(as.character(vinculo(rep(1, 3), c(2, 3, 5), 2)), c("contacto", "sin_contacto", "sin_contacto")), "vinculo() respeta el corte semanal")
co <- factor(c("contacto", "contacto", "sin_contacto", "no_tiene", NA), c("contacto", "sin_contacto", "no_tiene")); fa <- factor(c("contacto", "no_tiene", "contacto", "sin_contacto", "contacto"), levels(co))
ok(identical(as.character(grupos(co, fa)), c("ambos", "solo_ami", "solo_par", "ninguno", NA)), "grupos() arma los cuatro grupos")
ok(identical(dificultad(c(1, 2, 4, 9), "niveles"), c(0, 1, 1, NA)) && identical(dificultad(c(0, 1, 9), "si_no"), c(0, 1, NA)), "dificultad() lee los dos formatos de función")
ok(falla(codigos(c(1, 7), 0:1, "x")), "codigos() se detiene ante un código no previsto")
# Contrastes en una tabla de medias conocida: ambos 1,0; solo amigos 1,2; solo familiares 1,7; ninguno 1,8
b <- c(gsolo_ami = .2, gsolo_par = .7, gninguno = .8, hijos_pfuera_sin = .1); pf <- .4; ok(abs(sum(b[names(k_h2)] * k_h2) - .5) < 1e-12, "H2 es la diferencia entre ver solo familiares y ver solo amigos")
ok(abs(sum(b[names(k_h1(pf))] * k_h1(pf)) - ((1 - pf) * .7 + pf * (.8 - .2))) < 1e-12, "H1 promedia la diferencia por contacto con amigos")
# Rubin frente a mitools
set.seed(1); aj <- lapply(1:10, function(i) { d <- data.frame(x = rnorm(200)); d$y <- d$x + rnorm(200); m <- lm(y ~ x, d); list(b = coef(m), V = vcov(m), gl = 198, n = 200) }); r <- combinar(aj, c(x = 1), "x"); mt <- mitools::MIcombine(lapply(aj, `[[`, "b"), lapply(aj, `[[`, "V"), df.complete = 198)
ps <- mice::pool.scalar(vapply(aj, function(a) a$b["x"], 0), vapply(aj, function(a) a$V["x", "x"], 0), n = 200, k = 2)
ok(abs(r$est - coef(mt)["x"]) < 1e-10 && abs(r$ee - sqrt(vcov(mt)["x", "x"])) < 1e-10, "combinar() coincide con mitools en la estimación y su error"); ok(abs(r$gl - ps$df) < 1e-6, "combinar() coincide con mice en los grados de libertad de Barnard y Rubin")
# Dentro de grupos: coincide con una regresión con un efecto fijo por hogar
set.seed(2); z <- data.frame(hogar = rep(1:150, each = 2), psu = rep(1:30, each = 10), stratum = 1, calibrated_weight = rep(runif(150, 1, 3), each = 2)); z$x <- rnorm(300) + z$hogar / 100; z$v <- rnorm(300); z$y <- .5 * z$x + z$hogar / 20 + rnorm(300)
a <- ajustar_dentro(list(z), "y", "x + v", "hogar", nucleos = 1)[[1]]; ok(abs(a$b["x"] - coef(lm(y ~ x + v + factor(hogar), z, weights = calibrated_weight))["x"]) < 1e-8, "ajustar_dentro() equivale a un efecto fijo por hogar")
# Decisión, síntesis y robustez
ok(identical(secuencia(c(.1, .1, -.1, .2), c(.5, .6, .5, .4), rep(.3, 4)), c("confirmada", "confirmada", "no confirmada; no concluyente", "no se prueba; se informa como descriptiva")), "secuencia() se detiene en la primera hipótesis no confirmada")
ok(veredicto(-.2, .25, .3) == "no confirmada; descarta una diferencia del tamaño mínimo de interés" && veredicto(-.4, -.1, .3) == "contraria a lo previsto", "veredicto() distingue los otros resultados")
s <- sintesis(c(.2, .4), c(.1, .1), rho = 0); ok(abs(s$est - .3) < 1e-12 && abs(s$ee - sqrt(.005)) < 1e-12, "sintesis() sin correlación es el inverso de la varianza"); ok(sintesis(c(.2, .4), c(.1, .1), rho = .3)$ee > s$ee, "la correlación entre olas amplía el error")
# Prueba condicional: sin diferencia real y con olas correlacionadas, elegir por las olas 1 y 2 infla el error de la ola 3, y el valor condicional lo devuelve al 2,5 %
ok(abs(condicional(c(3, 3, 2.5), 0) - 2.5) < 1e-12, "condicional() sin correlación deja la ola 3 como está"); set.seed(3); Z <- MASS::mvrnorm(2e6, c(0, 0, 0), matrix(c(1, .3, .3, .3, 1, .3, .3, .3, 1), 3)); Z <- Z[Z[, 1] > 2 & Z[, 2] > 2, ]
ok(mean(Z[, 3] > 1.96) > .08 && abs(mean(apply(Z, 1, condicional, rho = .3) > 1.96) - .025) < .008, "condicional() mantiene el error en 2,5 % aunque la hipótesis se haya elegido con las olas 1 y 2")
z <- c(3.7, 3.6, 3); ok(condicional(z, limite_rho(z)) < 1.96 && condicional(z, limite_rho(z) - .002) > 1.96, "limite_rho() encuentra el punto de cambio")
ok(lectura(.1, .5) == "apoya la diferencia" && lectura(-.4, .25) == "descarta una diferencia del tamaño mínimo de interés" && lectura(-.4, .31) == "no concluyente", "lectura() separa apoyo, descarte y duda")
ok(abs(rob_valor((0.097 / 0.023)^2 / 783) - 0.139) < 0.002, "el valor de robustez reproduce el ejemplo de Cinelli y Hazlett (0,139)")
# Candados de la ola 3
reg <- here("03_plan", "REGISTRO_OSF.txt"); fin <- here("03_plan", "CODIGO_FINAL_OLA3.txt")
if (!file.exists(reg)) ok(falla(leer_ola(3)), "la ola 3 no se abre sin el registro") else if (!file.exists(fin)) ok(falla(leer_ola(3)), "los desenlaces de la ola 3 no se abren sin el código final")
if (!file.exists(reg)) ok(falla(revisar_desenlaces(3)), "tampoco se revisan los códigos de la ola 3 sin el registro")
# El paso «preparar» no carga desenlaces, y avisa si falta uno o si trae un código raro, sin mostrar frecuencias
source(here("01_scripts", "funciones", "simular.R")); q <- simular_ola3(400); ar <- tempfile(fileext = ".dta"); haven::write_dta(q, ar)
ok(!any(DESENLACES %in% names(leer_ola(3, ar, simulada = TRUE, desenlaces = FALSE))) && all(DESENLACES %in% names(leer_ola(3, ar, simulada = TRUE))), "la lectura sin desenlaces no los carga")
q2 <- q; q2$P6[1] <- 3; q2$R4 <- NULL; q2$P55 <- NA_real_; haven::write_dta(q2, ar); rv <- revisar_desenlaces(3, ar, simulada = TRUE); ok(all(revisar_desenlaces(3, { haven::write_dta(q, ar); ar }, simulada = TRUE)$revision == "bien"), "revisar_desenlaces() acepta los códigos del cuestionario")
ok(identical(rv$revision[match(c("p6", "r4", "p55", "r5"), rv$variable)], c("códigos no previstos: 3", "no está en la base", "sin datos", "bien")), "revisar_desenlaces() avisa de códigos raros, variables ausentes y columnas vacías")
# La base inventada pasa por construir() y las categorías nuevas quedan bien armadas
names(q) <- tolower(names(q)); q$ola <- 3; names(q)[names(q) == "idhousehold3"] <- "hogar"; names(q)[names(q) == "nresidents"] <- "n_hogar"; u <- construir(q); mx <- pmax(ifelse(q$e17 < 7, q$e17, 0), ifelse(q$e21 < 7, q$e21, 0))
ok(all(u$padres[mx == 0] == "no_sabe") && all(u$padres[mx == 1] == "sin_estudios") && all(u$padres[mx == 2] == "primaria_incompleta") && all(u$padres[mx >= 3] == "primaria_o_mas"), "la educación de los padres toma el nivel más alto conocido")
ok(all(u$am_p[u$fr_am %in% c("f1", "f2", "f3")] == "contacto") && all(u$am_p[u$fr_am %in% c("f4", "f5", "f6")] == "sin_contacto") && all((u$fr_am %in% "no_tiene") == (q$s7 %in% 0)), "las categorías de frecuencia coinciden con el corte mensual")
# Cifras de la muestra, si ya se corrió 01_preparar_datos.R
f <- here("02_salidas", "tablas", "flujo_olas_1_2.csv"); if (file.exists(f)) { t <- read.csv(f); ok(identical(t$n[t$paso == "Entrevistadas"], c(9412L, 9949L)) && all(tapply(seq_len(nrow(t)), t$ola, function(i) t$n[i][1] - t$n[i][2] - t$n[i][3] == t$n[i][4] && t$n[i][4] - t$n[i][5] == t$n[i][6])), "el flujo de la muestra cuadra") }
pe <- perfil(u); ok(all(abs(tapply(pe$valor[pe$nivel != "(promedio)"], pe$variable[pe$nivel != "(promedio)"], sum) - 100) < 1e-8), "perfil() reparte cada covariable en 100 %")
cat(n, "comprobaciones pasaron\n")
