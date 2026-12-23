# analisis.R: imputación, modelos, contrastes, comprobaciones, regla de decisión, robustez y curva de especificaciones.
# Las mismas funciones corren la exploración (olas 1 y 2), el ensayo con datos simulados y la confirmación (ola 3).

suppressPackageStartupMessages({library(mice); library(parallel)})

# --- Imputación múltiple ------------------------------------------------------------------------------
# Entra toda la ola. El desenlace participa en la imputación, pero quien no lo tiene observado no entra al análisis
# (imputar y luego excluir). Los faltantes de una entrevista asistida en síntomas solo se usan en la sensibilidad S12.
VAR_IMP <- c("sint7", "soledad", "dx_dep", "salud_mala", "am_p", "fa_p", "hijos_p", VAR_BASE, VAR_SALUD, "lim_mov", "asistida")
imputar <- function(d, m = 20, maxit = 5, semilla = SEMILLA, nucleos = 4, sin_desenlaces = FALSE) {   # sin_desenlaces: ensayo del paso «preparar»
  x <- d[, if (sin_desenlaces) intersect(VAR_IMP, names(d)) else VAR_IMP]; x$log_peso <- log(d$calibrated_weight); ini <- mice(x, maxit = 0, printFlag = FALSE); met <- ini$method
  for (v in names(met)) met[v] <- if (!anyNA(x[[v]])) "" else if (is.factor(x[[v]])) "polyreg" else "pmm"
  partes <- rep(m %/% nucleos, nucleos) + (seq_len(nucleos) <= m %% nucleos)
  r <- mclapply(seq_len(nucleos), function(k) if (partes[k] > 0) mice(x, m = partes[k], maxit = maxit, method = met, predictorMatrix = ini$predictorMatrix, seed = semilla + k, printFlag = FALSE), mc.cores = nucleos)
  detener(r, "la imputación"); unlist(lapply(r, function(z) if (is.null(z)) NULL else lapply(seq_len(z$m), function(i) complete(z, i))), recursive = FALSE)
}
detener <- function(r, que) { malos <- vapply(r, inherits, TRUE, "try-error"); if (any(malos)) stop("Falló ", que, ": ", as.character(r[[which(malos)[1]]])); invisible(TRUE) }
# Una base por imputación. Los desenlaces quedan como se observaron; sint7_imp guarda la versión imputada.
completar <- function(d, imp) lapply(imp, function(x) {
  z <- d; for (v in setdiff(VAR_IMP, c("sint7", "soledad", "dx_dep", "lim_mov", "asistida"))) z[[v]] <- x[[v]]
  z$sint7_imp <- x$sint7; z$g <- grupos(z$am_p, z$fa_p); z$am_no <- as.numeric(z$am_p != "contacto"); z$fa_no <- as.numeric(z$fa_p != "contacto"); z })
completos <- function(d) { d$g <- d$g_p3; d$am_no <- as.numeric(d$am_p != "contacto"); d$fa_no <- as.numeric(d$fa_p != "contacto"); list(d) }   # una sola base, sin imputar

# --- Ajuste de modelos --------------------------------------------------------------------------------
# Regresión lineal con el diseño muestral. El filtro define un dominio, y el resto de la ola queda en el diseño.
ajustar <- function(L, y, x, filtro = NULL, familia = gaussian(), nucleos = 4) {
  f <- as.formula(paste(y, "~", x)); r <- mclapply(L, function(z) sin_aviso_upm({ v <- all.vars(f); z$ok <- as.numeric(complete.cases(z[, v]) & (if (is.null(filtro)) TRUE else filtro %in% TRUE))
    s <- subset(diseno(z), ok == 1); m <- svyglm(f, s, family = familia); gv <- s$variables$g; pf <- if (is.null(gv)) NA else weighted.mean(gv %in% c("solo_ami", "ninguno"), weights(s))
    list(b = coef(m), V = vcov(m), gl = degf(s), n = nrow(s$variables), pf = pf, tab = table(gv)) }), mc.cores = nucleos)
  detener(r, "un modelo"); r }
# Comparación dentro de un grupo (unidad primaria u hogar): cada variable se expresa como desvío de la media ponderada de su grupo.
ajustar_dentro <- function(L, y, x, grupo, filtro = NULL, nucleos = 4) {
  f <- as.formula(paste("~", x)); r <- mclapply(L, function(z) sin_aviso_upm({ ok <- complete.cases(z[, c(y, all.vars(f), grupo)]) & (if (is.null(filtro)) TRUE else filtro %in% TRUE); u <- z[ok, ]; k <- table(u[[grupo]]); u <- u[as.character(u[[grupo]]) %in% names(k)[k >= 2], ]
    M <- cbind(y_ = u[[y]], model.matrix(f, u)[, -1]); w <- u$calibrated_weight; h <- as.character(u[[grupo]]); W <- tapply(w, h, sum); for (j in seq_len(ncol(M))) M[, j] <- M[, j] - (tapply(M[, j] * w, h, sum) / W)[h]
    M <- as.data.frame(M[, colSums(abs(M)) > 1e-8]); names(M) <- make.names(names(M)); vx <- setdiff(names(M), "y_"); M$psu <- u$psu; M$stratum <- u$stratum; M$calibrated_weight <- w; s <- diseno(M)
    m <- svyglm(as.formula(paste("y_ ~ 0 +", paste(vx, collapse = "+"))), s); list(b = coef(m), V = vcov(m), gl = degf(s), n = nrow(u), pf = NA, grupos = length(W)) }), mc.cores = nucleos)
  detener(r, "un modelo dentro de grupos"); r }

# Reglas de Rubin para una combinación lineal K de coeficientes, con los grados de libertad de Barnard y Rubin (1999).
# Con una sola base devuelve la estimación habitual.
combinar <- function(aj, K, nombre, nivel = .95) {
  q <- vapply(aj, function(a) sum(a$b[names(K)] * K), 0); u <- vapply(aj, function(a) drop(t(K) %*% a$V[names(K), names(K), drop = FALSE] %*% K), 0)
  m <- length(q); qb <- mean(q); ub <- mean(u); b <- if (m > 1) var(q) else 0; tt <- ub + (1 + 1 / m) * b; gc <- aj[[1]]$gl; lam <- (1 + 1 / m) * b / tt; gobs <- (gc + 1) / (gc + 3) * gc * (1 - lam)
  g <- if (b > 0) 1 / (lam^2 / (m - 1) + 1 / gobs) else gc; k <- qt(1 - (1 - nivel) / 2, g)
  data.frame(contraste = nombre, est = qb, ee = sqrt(tt), li = qb - k * sqrt(tt), ls = qb + k * sqrt(tt), p = 2 * pt(-abs(qb / sqrt(tt)), g), gl = g, fmi = lam, n = round(mean(vapply(aj, `[[`, 0, "n"))))
}
# Contrastes. h1 compara no ver con ver a los amigos, dejando a cada persona su contacto con familiares (promedio con el
# peso pf de quienes no ven familiares). h2 compara a quien ve solo familiares con quien ve solo amigos.
k_h1 <- function(pf) c(gsolo_par = 1 - pf, gninguno = pf, gsolo_ami = -pf); k_h2 <- c(gsolo_par = 1, gsolo_ami = -1); pf_de <- function(aj) mean(vapply(aj, `[[`, 0, "pf"))

# --- Regla de decisión --------------------------------------------------------------------------------
MINIMO <- 0.30                                                # diferencia mínima de interés, en número de síntomas (0 a 7)
veredicto <- function(li, ls, minimo) if (li > 0) "confirmada" else if (ls < 0) "contraria a lo previsto" else if (ls < minimo) "no confirmada; descarta una diferencia del tamaño mínimo de interés" else "no confirmada; no concluyente"
# Secuencia fija. Cada hipótesis se prueba con alfa bilateral de 0,05 solo si la anterior se confirmó.
secuencia <- function(li, ls, minimo) { abierta <- TRUE; o <- character(length(li)); for (i in seq_along(li)) { if (!abierta) { o[i] <- "no se prueba; se informa como descriptiva"; next }; o[i] <- veredicto(li[i], ls[i], minimo[i]); if (o[i] != "confirmada") abierta <- FALSE }; o }
# Síntesis de varias olas por inverso de la varianza. rho es la correlación supuesta entre estimaciones, porque parte de los entrevistados se repite.
sintesis <- function(est, ee, rho = 0.3, nivel = .95) { w <- (1 / ee^2) / sum(1 / ee^2); e <- sum(w * est); V <- outer(ee, ee) * rho; diag(V) <- ee^2; s <- sqrt(drop(t(w) %*% V %*% w)); k <- qnorm(1 - (1 - nivel) / 2); data.frame(est = e, ee = s, li = e - k * s, ls = e + k * s, p = 2 * pnorm(-abs(e / s))) }
prediccion <- function(est_prev, ee_prev, ee3, nivel = .95) est_prev + c(-1, 1) * qnorm(1 - (1 - nivel) / 2) * sqrt(ee_prev^2 + ee3^2)   # rango esperable para la ola 3
# Dependencia entre olas. Parte de los entrevistados se repite, y un error de muestreo favorable en las olas 1 y 2 puede arrastrarse a la 3.
# condicional() descuenta ese arrastre. Si no hubiera ninguna diferencia real, el valor z de la ola 3, dados los de las olas 1 y 2 y una
# correlación rho entre estimaciones, tendría media rho * (z1 + z2) / (1 + rho) y varianza 1 - 2 * rho^2 / (1 + rho). El resultado de la ola 3
# se sostiene por sí solo si el valor condicional pasa de 1,96. limite_rho() da la menor correlación con la que dejaría de pasar.
condicional <- function(z, rho) (z[3] - rho * (z[1] + z[2]) / (1 + rho)) / sqrt(1 - 2 * rho^2 / (1 + rho))
limite_rho <- function(z, critico = 1.96) { r <- seq(0, .95, .001); k <- which(vapply(r, function(x) condicional(z, x), 0) < critico); if (length(k)) r[k[1]] else NA_real_ }
# Lectura de las comprobaciones, que no son hipótesis confirmatorias. Se aplica a la ola 3 sola. En la síntesis de las tres olas, C2 y C4
# saldrían a favor aunque la ola 3 diera una diferencia contraria (ver lectura_comprobaciones_ola3.csv).
lectura <- function(li, ls, minimo = MINIMO) if (li > 0) "apoya la diferencia" else if (ls < 0) "apunta en sentido contrario" else if (ls < minimo) "descarta una diferencia del tamaño mínimo de interés" else "no concluyente"

# --- Análisis completo de una ola ---------------------------------------------------------------------
analizar_ola <- function(d, imp, nucleos = 4) {
  L <- completar(d, imp); C <- completos(d); prop <- d$asistida %in% 0; A <- function(...) ajustar(..., nucleos = nucleos); R <- list()
  poner <- function(tipo, analisis, aj, contrastes, medida = "síntomas") { for (nm in names(contrastes)) R[[length(R) + 1]] <<- cbind(ola = d$ola[1], tipo = tipo, analisis = analisis, medida = medida, combinar(aj, contrastes[[nm]], nm)) }
  dos <- function(aj) list(H1 = k_h1(pf_de(aj)), H2 = k_h2); XS <- paste("g + hijos_p +", BASE, SALUD); XF <- paste("g + hijos_p +", BASE, SALUD_FUN); sin <- function(x, v) sub(paste0("\\+ ", v, "( |$)"), "", x)
  # Principal
  p1 <- A(L, "sint7", XS, prop); poner("principal", "Síntomas, modelo principal", p1, c(dos(p1), list(solo_ami = c(gsolo_ami = 1), solo_par = c(gsolo_par = 1), ninguno = c(gninguno = 1), hijos_fuera_sin = c(hijos_pfuera_sin = 1), hijos_en_casa = c(hijos_pen_casa = 1), sin_hijos = c(hijos_psin_hijos = 1), lim = c(lim = 1), enf2 = c(enf2 = 1))))
  # Preguntas secundarias, que se informan con su intervalo y sin prueba de confirmación.
  # Hijos: cada vínculo en tres categorías (lo ve cada mes, lo ve menos, no lo tiene), para comparar a quien ve menos a sus amigos con quien ve
  # menos a sus hijos, los dos entre personas que tienen ese vínculo fuera del hogar.
  # Movilidad: el contraste de H1 con la dificultad de movilidad. No es hipótesis porque esa dificultad también puede reducir el contacto.
  v3 <- A(L, "sint7", paste("am_p + fa_p + hijos_p +", BASE, SALUD), prop); poner("secundario", "Vínculos en tres categorías", v3, list(am_menos = c(am_psin_contacto = 1), am_no_tiene = c(am_pno_tiene = 1), fa_menos = c(fa_psin_contacto = 1), fa_no_tiene = c(fa_pno_tiene = 1), hijos_menos = c(hijos_pfuera_sin = 1), amigos_vs_hijos = c(am_psin_contacto = 1, hijos_pfuera_sin = -1), amigos_vs_familiares = c(am_psin_contacto = 1, fa_psin_contacto = -1)))
  p2 <- A(L, "lim_mov", XF); poner("secundario", "Movilidad", p2, list(H1_mov = k_h1(pf_de(p2)), H2_mov = k_h2), "proporción")
  # Comprobaciones: la misma comparación donde las explicaciones rivales predicen otra cosa
  c1 <- A(L, "sint7", XF, prop & d$lim %in% 0); poner("comprobación", "C1 Sin limitación funcional", c1, dos(c1)); c2 <- A(L, "sint7", XS, prop & d$dx_dep %in% 0); poner("comprobación", "C2 Sin diagnóstico de depresión", c2, dos(c2))
  c3 <- A(L, "sint7", XS, prop & d$tiene_ambos == 1); poner("comprobación", "C3 Tienen amigos y familiares", c3, dos(c3)); c4 <- ajustar_dentro(L, "sint7", XS, "upm", prop, nucleos); poner("comprobación", "C4 Dentro de la misma unidad primaria", c4, list(H2 = k_h2))
  if (any(d$sector %in% 1)) { c4b <- ajustar_dentro(L, "sint7", XS, "upm", prop & d$sector %in% 1, nucleos); poner("comprobación", "C4b Solo donde la unidad primaria es un sector censal", c4b, list(H2 = k_h2)) }
  XA <- paste("am_no + fa_no + hijos_p +", BASE, SALUD); c5 <- ajustar_dentro(L, "sint7", XA, "hogar", prop, nucleos); poner("comprobación", "C5 Dentro del mismo hogar", c5, list(H2 = c(am_no = 1, fa_no = -1), amigos = c(am_no = 1), familiares = c(fa_no = 1)))
  c6 <- A(L, "agarre", XF); poner("comprobación", "C6 Fuerza de agarre", c6, dos(c6), "kg")
  # Solo si la base marca a los participantes nuevos, que no pudieron influir en las olas donde se formuló la hipótesis
  if ("nuevo" %in% names(d) && any(d$nuevo %in% 1)) { n1 <- A(L, "sint7", XS, prop & d$nuevo %in% 1); poner("comprobación", "N1 Solo participantes nuevos", n1, dos(n1)) }
  # Sensibilidad
  s1 <- A(L, "sint7", paste("g + hijos_p +", BASE), prop); poner("sensibilidad", "S1 Sin ajustar por salud", s1, dos(s1)); s2 <- A(L, "sint7", XA, prop); poner("sensibilidad", "S2 Modelo aditivo", s2, list(H1 = c(am_no = 1), H2 = c(am_no = 1, fa_no = -1)))
  s3 <- A(C, "sint7", XS, prop); poner("sensibilidad", "S3 Casos completos", s3, dos(s3))
  for (k in c("c3", "p2", "p5")) { Z <- C; Z[[1]]$g <- d[[paste0("g_", k)]]; Z[[1]]$hijos_p <- d[[paste0("hij_", k)]]; aj <- A(Z, "sint7", XS, prop); poner("sensibilidad", c(c3 = "S4 Por cualquier vía, mensual", p2 = "S5 En persona, semanal", p5 = "S6 En persona, anual")[[k]], aj, dos(aj)) }
  for (y in c("cesd8", "s_neg", "s_pos", "dep8")) { aj <- A(L, y, XS, prop); poner("sensibilidad", c(cesd8 = "S7 Con el ítem de soledad (0 a 8)", s_neg = "S8 Ítems negativos (0 a 5)", s_pos = "S9 Ítems positivos invertidos (0 a 2)", dep8 = "S10 Cuatro o más síntomas")[[y]], aj, dos(aj), if (y == "dep8") "proporción" else "síntomas") }
  R[[length(R) + 1]] <- cbind(ola = d$ola[1], tipo = "sensibilidad", analisis = "S11 Cuasibinomial estandarizado", medida = "síntomas", cuasibinomial(C[[1]], prop))
  for (dl in 0:2) { Z <- lapply(L, function(z) { z$y12 <- z$sint7_imp + dl * (z$asistida == 1 & z$g == "solo_ami"); z }); aj <- A(Z, "y12", XS); poner("sensibilidad", sprintf("S12 Con asistidos, delta %d", dl), aj, dos(aj)) }
  s13 <- A(C, "sint7", paste("sem_am + sem_tot + hijos_p +", BASE, SALUD), prop); poner("sensibilidad", "S13 Sustituir un encuentro semanal con familiares por uno con amigos", s13, list(H2 = c(sem_am = -1)))
  if ("sociable" %in% names(d) && any(!is.na(d$sociable))) { s14 <- A(L, "sint7", paste(XS, "+ sociable"), prop); poner("sensibilidad", "S14 Ajusta gusto por la compañía", s14, dos(s14)) }
  s15 <- A(L, "sint7", paste(XS, "+ padres"), prop); poner("sensibilidad", "S15 Ajusta por la educación de los padres", s15, dos(s15))
  s16 <- A(L, "sint7", sin(XS, "solo"), prop); poner("sensibilidad", "S16 Sin la variable vivir solo", s16, dos(s16))   # la lista de residentes de la ola 2 parece incompleta
  for (y in c("marcha", "lim_abvd")) { aj <- A(L, y, XF); poner("función", c(marcha = "F1 Velocidad de marcha", lim_abvd = "F2 Actividades básicas")[[y]], aj, dos(aj), if (y == "marcha") "m/s" else "proporción") }
  # Subgrupos, siempre exploratorios. La variable que define el subgrupo sale del modelo; en los de edad, la curva pasa a ser cuadrática.
  XE <- sub(EDAD, "edad + I(edad^2)", XS, fixed = TRUE); SG <- list(list("E1 Mujeres", d$mujer %in% 1, sin(XS, "mujer")), list("E1 Hombres", d$mujer %in% 0, sin(XS, "mujer")), list("E2 De 50 a 64 años", d$edad < 65, XE), list("E2 De 65 años o más", d$edad >= 65, XE),
    list("E3 Zona urbana", d$rural %in% 0, sin(XS, "rural")), list("E3 Zona rural", d$rural %in% 1, sin(XS, "rural")), list("E4 Vive acompañado", d$solo %in% 0, sin(XS, "solo")), list("E4 Vive solo", d$solo %in% 1, sin(XS, "solo")))
  for (g in SG) { aj <- A(L, "sint7", g[[3]], prop & g[[2]]); poner("exploratorio", g[[1]], aj, dos(aj)) }
  e4 <- A(L, "sint7", sub("^g ", "g * solo ", sin(XS, "solo")), prop); poner("exploratorio", "E4 Contraste, solo menos acompañado", e4, list(H2 = c("gsolo_par:solo" = 1, "gsolo_ami:solo" = -1)))
  # Forma de la asociación: diferencia ajustada frente a verse tres o más veces por semana, para cada frecuencia de contacto en persona
  e5 <- A(C, "sint7", paste("fr_am + fr_fa + hijos_p +", BASE, SALUD), prop); nf <- names(e5[[1]]$b); nf <- nf[grepl("^fr_(am|fa)", nf)]; poner("exploratorio", "E5 Frecuencia de contacto", e5, setNames(lapply(nf, function(v) setNames(1, v)), sub("^fr_am", "amigos_", sub("^fr_fa", "familiares_", nf))))
  r <- do.call(rbind, R); rownames(r) <- NULL; r
}
# Diferencia media estandarizada con un modelo cuasibinomial (respeta el rango de 0 a 7), para quien ve solo familiares frente a solo amigos
cuasibinomial <- function(z, filtro) { x <- paste("g + hijos_p +", BASE, SALUD); v <- c("sint7", all.vars(as.formula(paste("~", x)))); z$ok <- as.numeric(complete.cases(z[, v]) & filtro %in% TRUE); s <- subset(diseno(z), ok == 1); q <- svyglm(as.formula(paste("cbind(sint7, 7 - sint7) ~", x)), s, family = quasibinomial()); w <- weights(s)
  uno <- function(nv) { u <- s$variables; u$g <- factor(nv, NIV_G); M <- model.matrix(delete.response(terms(q)), u, xlev = q$xlevels); p <- plogis(drop(M %*% coef(q))); list(e = 7 * weighted.mean(p, w), g = 7 * colSums(w * p * (1 - p) * M) / sum(w)) }
  a <- uno("solo_par"); b <- uno("solo_ami"); gr <- a$g - b$g; e <- a$e - b$e; ee <- sqrt(drop(t(gr) %*% vcov(q) %*% gr)); g <- degf(s); k <- qt(.975, g); data.frame(contraste = "H2", est = e, ee = ee, li = e - k * ee, ls = e + k * ee, p = 2 * pt(-abs(e / ee), g), gl = g, fmi = 0, n = nrow(s$variables)) }

# --- Confusión no medida: valor de robustez de Cinelli y Hazlett (2020) ---------------------------------
# Qué parte de la varianza residual del contacto y de los síntomas tendría que explicar un factor omitido para llevar la
# diferencia H2 a cero, y qué quedaría si ese factor fuera tan fuerte como cada covariable de comparación (multiplicado por k).
rob_valor <- function(f2, q = 1) { f <- q * sqrt(f2); .5 * (sqrt(f^4 + 4 * f^2) - f^2) }
robustez_h2 <- function(z, filtro, comparar) { x <- paste("hijos_p +", BASE, SALUD); v <- c("sint7", "g", all.vars(as.formula(paste("~", x)))); z <- z[complete.cases(z[, v]) & filtro %in% TRUE, ]; X <- model.matrix(as.formula(paste("~", x)), z)[, -1]; colnames(X) <- make.names(colnames(X)); w <- z$calibrated_weight
  D <- data.frame(y_ = z$sint7, x_ = as.numeric(z$g == "solo_par"), a_ = as.numeric(z$g == "ambos"), n_ = as.numeric(z$g == "ninguno"), X); D$w_ <- w; ct <- paste(c("a_", "n_", colnames(X)), collapse = "+")
  m <- lm(as.formula(paste("y_ ~ x_ +", ct)), D, weights = w_); mx <- lm(as.formula(paste("x_ ~", ct)), D, weights = w_); s <- summary(m)$coefficients; sx <- summary(mx)$coefficients; gl <- m$df.residual
  sal <- data.frame(factor = "valor de robustez", k = NA, r2_contacto = NA, r2_sintomas = NA, h2 = s["x_", 1], rv = rob_valor(s["x_", 3]^2 / gl))
  for (nm in names(comparar)) for (k in comparar[[nm]]) { fy2 <- s[nm, 3]^2 / gl; fx2 <- sx[nm, 3]^2 / mx$df.residual; r2xz <- fx2 / (1 + fx2); rx <- k * fx2; if (rx >= 1 || k * r2xz >= 1) next; fk <- sqrt(k * r2xz) / sqrt(1 - k * r2xz); eta <- (sqrt(k) + abs(fk * sqrt(fx2))) / sqrt(1 - fk^2 * fx2); ry <- min(1, eta^2 * fy2)
    sal <- rbind(sal, data.frame(factor = nm, k = k, r2_contacto = rx, r2_sintomas = ry, h2 = sign(s["x_", 1]) * (abs(s["x_", 1]) - s["x_", 2] * sqrt(gl) * sqrt(ry * rx / (1 - rx))), rv = NA)) }; sal }

# --- ¿Cuánto cambia la diferencia al comparar dentro del hogar? ------------------------------------------
# Mismas personas (hogares con dos o más entrevistados con datos completos) y dos modelos, el habitual y el que compara dentro del hogar.
# El intervalo de la caída sale de un bootstrap de Rao y Wu sobre las unidades primarias. Los dos miembros de un hogar comparten unidad
# primaria, así que la ponderación del bootstrap no cambia las medias del hogar y basta restarlas una vez.
# Los estratos con una sola unidad primaria no se pueden remuestrear y se unen en uno (en la ola 2 son 15).
unir_estratos <- function(d) { u <- unique(d[, c("stratum", "psu")]); k <- table(u$stratum); s <- names(k)[k == 1]; if (length(s) == 1) s <- c(s, names(sort(k[k > 1]))[1]); ifelse(as.character(d$stratum) %in% s, "unidos", as.character(d$stratum)) }
caida_hogar <- function(d, B = 1000, semilla = SEMILLA, nucleos = 4) {
  z <- completos(d)[[1]]; gl <- degf(diseno(z)); z$stratum <- unir_estratos(z); f <- as.formula(paste("~ am_no + fa_no + hijos_p +", BASE, SALUD)); set.seed(semilla); R <- as.matrix(weights(as.svrepdesign(diseno(z), type = "subbootstrap", replicates = B), type = "analysis"))
  ok <- which(z$asistida %in% 0 & complete.cases(z[, c("sint7", all.vars(f))])); k <- table(z$hogar[ok]); ok <- ok[as.character(z$hogar[ok]) %in% names(k)[k >= 2]]; u <- z[ok, ]; w0 <- u$calibrated_weight; X <- cbind(y = u$sint7, model.matrix(f, u)); h <- as.character(u$hogar); Wh <- tapply(w0, h, sum)
  D <- X; for (j in seq_len(ncol(X))) D[, j] <- X[, j] - (tapply(X[, j] * w0, h, sum) / Wh)[h]; D <- D[, colSums(abs(D)) > 1e-8]
  est <- function(w) { s <- w > 0; a <- lm.wfit(X[s, -1], X[s, 1], w[s])$coefficients; b <- lm.wfit(D[s, -1], D[s, 1], w[s])$coefficients; a <- c(a[["am_no"]] - a[["fa_no"]], a[["am_no"]], a[["fa_no"]]); b <- c(b[["am_no"]] - b[["fa_no"]], b[["am_no"]], b[["fa_no"]]); c(a, b, a - b) }
  e <- est(w0); r <- mclapply(seq_len(B), function(i) est(R[ok, i]), mc.cores = nucleos); detener(r, "el bootstrap"); ee <- apply(do.call(rbind, r), 2, sd); q <- qt(.975, gl)
  data.frame(ola = d$ola[1], contraste = rep(c("H2", "amigos", "familiares"), 3), modelo = rep(c("habitual", "dentro del hogar", "caída"), each = 3), est = e, ee = ee, li = e - q * ee, ls = e + q * ee, n = nrow(u), hogares = length(Wh)) }

# --- Curva de especificaciones ------------------------------------------------------------------------
# Todas las combinaciones razonables de medida del contacto, ajuste, población, desenlace y forma del modelo, con casos completos.
curva <- function(d, nucleos = 4) { E <- expand.grid(contacto = c("p2", "p3", "p5", "c2", "c3", "c5"), ajuste = c("base", "base y salud"), poblacion = c("todas", "sin limitación", "sin dx de depresión", "con ambos vínculos"), desenlace = c("sint7", "cesd8"), modelo = c("cuatro grupos", "aditivo"), stringsAsFactors = FALSE)
  prop <- d$asistida %in% 0; de <- sapply(c("sint7", "cesd8"), function(y) { k <- prop & !is.na(d[[y]]); w <- d$calibrated_weight[k]; x <- d[[y]][k]; sqrt(weighted.mean((x - weighted.mean(x, w))^2, w)) })
  r <- mclapply(seq_len(nrow(E)), function(i) sin_aviso_upm({ e <- E[i, ]; z <- d; z$g <- d[[paste0("g_", e$contacto)]]; z$hijos_p <- d[[paste0("hij_", e$contacto)]]; z$am_no <- as.numeric(z$g %in% c("solo_par", "ninguno")); z$fa_no <- as.numeric(z$g %in% c("solo_ami", "ninguno")); z$am_no[is.na(z$g)] <- NA; z$fa_no[is.na(z$g)] <- NA
    fil <- prop & switch(e$poblacion, todas = TRUE, "sin limitación" = d$lim %in% 0, "sin dx de depresión" = d$dx_dep %in% 0, "con ambos vínculos" = d$tiene_ambos == 1); aj <- if (e$ajuste == "base") BASE else paste(BASE, if (e$poblacion == "sin limitación") SALUD_FUN else SALUD); ex <- if (e$modelo == "aditivo") "am_no + fa_no" else "g"
    m <- ajustar(list(z), e$desenlace, paste(ex, "+ hijos_p +", aj), fil, nucleos = 1); k <- combinar(m, if (e$modelo == "aditivo") c(am_no = 1, fa_no = -1) else k_h2, "H2"); cbind(ola = d$ola[1], e, est = k$est / de[[e$desenlace]], li = k$li / de[[e$desenlace]], ls = k$ls / de[[e$desenlace]], n = k$n) }), mc.cores = nucleos, mc.preschedule = FALSE)
  detener(r, "la curva de especificaciones"); do.call(rbind, r) }

# --- Confirmación -------------------------------------------------------------------------------------
# Corre el análisis completo en la ola 3 y arma la tabla de hipótesis con la decisión registrada, el rango que las olas 1 y 2
# hacían esperable, la síntesis de las tres olas y la prueba condicional al arrastre de las olas 1 y 2. T12 es la tabla de la exploración.
HIPOTESIS <- list(c("Síntomas, modelo principal", "H1"), c("Síntomas, modelo principal", "H2")); SECUNDARIAS <- list(c("Vínculos en tres categorías", "amigos_vs_hijos"), c("Movilidad", "H1_mov"))
confirmar <- function(d3, T12, m = 20, nucleos = 4) {
  imp <- imputar(d3, m = m, nucleos = nucleos); T3 <- analizar_ola(d3, imp, nucleos); de <- function(T, k) T[T$analisis == k[1] & T$contraste == k[2], ]
  H <- do.call(rbind, lapply(c(HIPOTESIS, SECUNDARIAS), function(k) { a <- de(T3, k); b <- de(T12, k); if (nrow(a) != 1 || nrow(b) != 2) stop("Falta el contraste ", k[2]); pv <- sintesis(b$est, b$ee); pr <- prediccion(pv$est, pv$ee, a$ee); s <- sintesis(c(b$est, a$est), c(b$ee, a$ee)); z <- c(b$est / b$ee, a$est / a$ee)
    data.frame(hipotesis = k[2], a[, c("est", "ee", "li", "ls", "p", "n")], previo = pv$est, esperable_li = pr[1], esperable_ls = pr[2], sint = s$est, sint_li = s$li, sint_ls = s$ls, z_ola3 = z[3], z_cond_rho_01 = condicional(z, .1), z_cond_rho_02 = condicional(z, .2), z_cond_rho_03 = condicional(z, .3), limite_rho = limite_rho(z)) }))
  h <- seq_along(HIPOTESIS); H$decision <- "secundaria, sin prueba"; H$decision[h] <- secuencia(H$li[h], H$ls[h], rep(MINIMO, length(h))); T <- rbind(T12, T3); k <- paste(T$analisis, T$contraste); n <- table(k)
  S <- do.call(rbind, lapply(names(n)[n == 3], function(x) { a <- T[k == x, ]; cbind(a[1, c("tipo", "analisis", "medida", "contraste")], sintesis(a$est, a$ee)) })); rownames(S) <- NULL; cm <- T3$contraste == "H2" & grepl("^C[1-5] ", T3$analisis); T3$lectura <- ""; T3$lectura[cm] <- mapply(lectura, T3$li[cm], T3$ls[cm])
  R <- rbind(cbind(que = "Ola 3", T3[T3$contraste == "H2" & (T3$analisis == "Síntomas, modelo principal" | grepl("^C[35] ", T3$analisis)), c("analisis", "est", "li", "ls", "lectura")]), cbind(que = "Tres olas", S[S$contraste == "H2" & (S$analisis == "Síntomas, modelo principal" | grepl("^C[35] ", S$analisis)), c("analisis", "est", "li", "ls")], lectura = ""))
  # Síntesis con otras correlaciones supuestas entre olas, para las hipótesis, las preguntas secundarias y las dos comprobaciones del resumen
  cl <- c(HIPOTESIS, SECUNDARIAS, list(c("C3 Tienen amigos y familiares", "H2"), c("C5 Dentro del mismo hogar", "H2"))); DP <- do.call(rbind, lapply(cl, function(k) { a <- de(T, k); do.call(rbind, lapply(c(0, .3, .6), function(r) cbind(analisis = k[1], contraste = k[2], rho = r, sintesis(a$est, a$ee, r)))) }))
  list(hipotesis = H, tabla = T3, sintesis = S, dependencia = DP, resumen = R)   # resumen trae las cifras que el resumen del artículo informa siempre
}
