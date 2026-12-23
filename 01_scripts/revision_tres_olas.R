# revision_tres_olas.R: análisis que pidió la revisión independiente del manuscrito (23-12-2026). Se escribieron DESPUÉS de conocer los resultados, no están
# en el registro, no cambian ninguna decisión y se informan como exploratorios.
#
#   1. Vínculo    ¿Se asocia más con los síntomas no tener amigos que no tener familiares fuera del hogar? El artículo comparaba las dos cifras a ojo. Aquí se
#                 estima la diferencia, en el mismo modelo de «Vínculos en tres categorías». Se repite en casos completos.
#   2. Unidad     H1 dentro de la misma unidad primaria, igual que la comprobación C4 de H2, y H1 entre unidades (casos completos), igual que
#                 entre_unidades_tres_olas.R para H2. C4b repite la primera donde la unidad es un sector censal.
#   3. Robustez   Valor de robustez de Cinelli y Hazlett (2020) para H1, con los mismos casos completos y el mismo modelo que el de H2.
#
# La imputación de la ola 3 no se guarda. Se repite con la misma semilla y se comprueba que da el mismo H1, el mismo H2 y el mismo C4 que la confirmación.
#   Rscript 01_scripts/revision_tres_olas.R
here::i_am("01_scripts/revision_tres_olas.R"); source(here::here("01_scripts", "00_configuracion.R")); for (f in c("elsi.R", "analisis.R")) source(here("01_scripts", "funciones", f))
T3 <- read.csv(file.path(RUTAS$tablas, "ola3_tabla.csv")); T12 <- read.csv(file.path(RUTAS$tablas, "exploracion_olas_1_2.csv")); int <- function(x) here("02_salidas", "intermedios", x)
XS <- paste("g + hijos_p +", BASE, SALUD); f <- as.formula(paste("sint7 ~", XS))
una <- function(o) {
  d <- if (o == 3) construir(leer_ola(3)) else readRDS(int(sprintf("ola%d.rds", o))); L <- completar(d, if (o == 3) imputar(d) else readRDS(int(sprintf("imp%d.rds", o)))); prop <- d$asistida %in% 0
  T <- if (o == 3) T3 else T12[T12$ola == o, ]; igual <- function(e, a, k) { r <- T$est[T$analisis == a & T$contraste == k]; stopifnot(length(r) == 1, abs(e$est - r) < 1e-8) }
  p1 <- ajustar(L, "sint7", XS, prop); pf <- pf_de(p1); igual(combinar(p1, k_h1(pf), "H1"), "Síntomas, modelo principal", "H1"); igual(combinar(p1, k_h2, "H2"), "Síntomas, modelo principal", "H2")
  v3 <- ajustar(L, "sint7", paste("am_p + fa_p + hijos_p +", BASE, SALUD), prop); igual(combinar(v3, c(am_pno_tiene = 1), "x"), "Vínculos en tres categorías", "am_no_tiene")
  c4 <- ajustar_dentro(L, "sint7", XS, "upm", prop); igual(combinar(c4, k_h2, "H2"), "C4 Dentro de la misma unidad primaria", "H2"); c4b <- ajustar_dentro(L, "sint7", XS, "upm", prop & d$sector %in% 1)
  D <- completos(d)[[1]]; ok <- complete.cases(D[, all.vars(f)]) & prop; for (v in c("solo_ami", "solo_par", "ninguno")) { x <- as.numeric(D$g == v); m <- tapply((x * D$calibrated_weight)[ok], D$upm[ok], sum) / tapply(D$calibrated_weight[ok], D$upm[ok], sum); D[[paste0("m_", v)]] <- as.numeric(m[D$upm]) }
  vcc <- ajustar(list(D), "sint7", paste("am_p + fa_p + hijos_p +", BASE, SALUD), prop, nucleos = 1)
  k <- ajustar(list(D), "sint7", paste(XS, "+ m_solo_ami + m_solo_par + m_ninguno"), prop, nucleos = 1); w1 <- k_h1(pf_de(k)); ct <- setNames(w1, sub("^g", "m_", names(w1)))
  z <- D[ok, ]; m <- lm(f, z, weights = calibrated_weight); s <- ajustar(list(D), "sint7", XS, prop, nucleos = 1); K <- k_h1(pf_de(s)); tv <- sum(coef(m)[names(K)] * K) / sqrt(drop(t(K) %*% vcov(m)[names(K), names(K)] %*% K)); h <- c(gsolo_par = 1, gsolo_ami = -1); t2 <- sum(coef(m)[names(h)] * h) / sqrt(drop(t(h) %*% vcov(m)[names(h), names(h)] %*% h))
  fila <- function(que, e) cbind(ola = as.character(o), analisis = que, e[, c("contraste", "est", "ee", "li", "ls", "p", "n")]); rv <- function(que, t) data.frame(ola = as.character(o), analisis = que, contraste = "valor de robustez", est = rob_valor(t^2 / m$df.residual), ee = NA, li = NA, ls = NA, p = NA, n = nrow(z))
  rbind(fila("Vínculo", combinar(v3, c(am_pno_tiene = 1, fa_pno_tiene = -1), "sin amigos menos sin familiares")), fila("Vínculo", combinar(v3, c(am_psin_contacto = 1, fa_psin_contacto = -1), "amigos vistos menos, menos familiares vistos menos")),
    fila("Vínculo en casos completos", combinar(vcc, c(am_pno_tiene = 1, fa_pno_tiene = -1), "sin amigos menos sin familiares")),
    fila("H1 dentro de la unidad", combinar(c4, k_h1(pf), "H1")), fila("H1 dentro de la unidad, solo sectores censales", combinar(c4b, k_h1(pf), "H1")), fila("H1 en casos completos", combinar(s, K, "H1")), fila("H1 dentro de la unidad, con medias", combinar(k, w1, "H1")), fila("H1 entre unidades", combinar(k, c(w1, ct), "H1")),
    rv("Robustez de H1", tv), rv("Robustez de H2, para comprobar", t2)) }
R <- do.call(rbind, lapply(1:3, una)); S <- do.call(rbind, lapply(unique(paste(R$analisis, R$contraste, sep = "|")[!is.na(R$ee)]), function(k) { a <- R[paste(R$analisis, R$contraste, sep = "|") == k, ]; cbind(ola = "1 a 3", analisis = a$analisis[1], contraste = a$contraste[1], sintesis(a$est, a$ee)[, c("est", "ee", "li", "ls", "p")], n = NA) }))
R <- rbind(R, S); rownames(R) <- NULL; options(width = 200); print(R, digits = 3, row.names = FALSE, right = FALSE); write.csv(R, file.path(RUTAS$tablas, "revision_tres_olas.csv"), row.names = FALSE)
