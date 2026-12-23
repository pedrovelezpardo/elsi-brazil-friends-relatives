# Public copy: run it from the root of the repository. Only the paths differ from the program that was used.
# recalculo.R
# Verificacion independiente del plan de analisis (ELSI-Brazil, olas 1 y 2).
# Escrito SOLO con 03_plan/generador/osf_plantilla.md, los cuestionarios y las bases crudas,
# sin leer 01_scripts/ ni 02_salidas/tablas/. Fecha: 23-12-2026.
#
# Uso (cada orden tarda menos de dos minutos):
#   Rscript recalculo.R cc                    flujo, descriptivos y casos completos
#   Rscript recalculo.R mi <ola> <lote> <m>   imputacion multiple por lotes
#   Rscript recalculo.R final                 combina la imputacion, hace el punto 6 y escribe recalculo.csv
#
# Los archivos intermedios tienen datos de personas: van a la carpeta temporal, nunca al proyecto.
# Las cantidades que empiezan por "ALT" son lecturas alternativas de puntos que el plan no define.

suppressMessages({library(haven); library(survey); library(splines); library(mice)})
options(survey.lonely.psu = "adjust", mc.cores = 1)
args <- commandArgs(TRUE); modo <- if (length(args)) args[1] else "cc"
P   <- getwd()
TMP <- file.path(dirname(tempdir()), "elsi_verificacion")
dir.create(TMP, showWarnings = FALSE, recursive = TRUE); SAL <- file.path(P, "02_salidas/verificacion_independiente")
ruta <- file.path(P, "00_datos_crudos", c("elsi_ola1.dta", "elsi_ola2.dta"))

# ---------------------------------------------------------------- variables ----
construir <- function(w, alt = "") {
  d <- read_dta(ruta[w]); g <- function(x) as.numeric(d[[x]])
  sinNS <- function(x, cod) { x[x %in% cod] <- NA; x }
  # alguno(): 1 si algun componente es 1; 0 si ninguno; NA solo si faltan todos (regla que el
  # plan da para movilidad). Con alt = "estricto", NA si falta alguno y ninguno es 1.
  alguno <- function(m) {
    si <- rowSums(m, na.rm = TRUE) > 0; val <- rowSums(!is.na(m))
    ifelse(si, 1, if (alt == "estricto") ifelse(val < ncol(m), NA, 0) else ifelse(val == 0, NA, 0))
  }
  n <- nrow(d)
  nh <- if (w == 1) g("ar6") else g("nresidents")
  o <- data.frame(ola = rep(w, n), psu = g("psu"), estrato = g("stratum"), peso = g("calibrated_weight"),
                  hogar = g(if (w == 1) "idhousehold" else "idhousehold2"))
  # exposicion
  contacto <- function(filtro, frec) {
    z <- rep(NA_real_, n); z[filtro == 0] <- 0
    z[filtro == 1 & frec %in% 1:3] <- 1; z[filtro == 1 & frec %in% 4:6] <- 0; z
  }
  o$ve_amigos <- contacto(g("s7"), g("s8")); o$ve_fam <- contacto(g("s4"), g("s5"))
  o$tiene_amigos <- sinNS(g("s7"), 9); o$tiene_fam <- sinNS(g("s4"), 9)
  s1 <- g("s1"); s2 <- g("s2"); e11 <- sinNS(g("e11"), 99); h <- rep(NA_character_, n)
  h[s1 == 0 & e11 >= 1 & nh > 1] <- "hogar"          # viven solos: queda NA
  h[s1 != 1 & e11 == 0] <- "sin"
  h[s1 == 1 & s2 %in% 1:3] <- "mensual"; h[s1 == 1 & s2 %in% 4:6] <- "menos"
  if (alt == "hijos_e11") h[e11 == 0] <- "sin"       # contradiccion e11 = 0 con s1 = 1
  o$hijos <- factor(h, c("mensual", "menos", "hogar", "sin"))
  # sintomas
  sm <- function(v) sapply(v, function(x) sinNS(g(x), c(8, 9)))
  neg <- sm(c("r2", "r3", "r4", "r8", "r9")); pos <- 1 - sm(c("r5", "r7"))
  o$asistida <- g("r1"); o$sint <- rowSums(cbind(neg, pos)); o$sint[o$asistida == 1] <- NA
  o$soledad <- sinNS(g("r6"), c(8, 9))
  # dificultad
  dif <- function(v) sapply(v, function(x) { z <- sinNS(g(x), c(8, 9)); if (w == 1) as.numeric(z >= 2) else z })
  mv <- c("p6", "p7", "p8", "p9"); ab <- c("p37", "p40", "p43", "p46", "p49", "p55")
  m <- dif(mv); o$movil <- ifelse(rowSums(!is.na(m)) == 0, NA, as.numeric(rowSums(m, na.rm = TRUE) > 0))
  o$dificultad <- alguno(dif(c(mv, ab)))
  # covariables
  o$edad <- g("age"); o$hombre <- g("sex")
  o$raza <- factor(c(1, 2, 3, 4, 4, NA, NA, NA, NA)[g("e9")], 1:4, c("blanca", "negra", "parda", "otra"))
  o$region <- factor(g("region")); o$rural <- as.numeric(g("area") == 2)
  e22 <- sinNS(g("e22"), 99); corte <- if (alt == "educ14") c(0, 1, 5, 9, 14, 18) else c(0, 1, 5, 9, 13, 18)
  o$educ <- cut(e22, corte, labels = c("nunca", "1-4", "5-8", "secundaria", "superior"))
  o$lning <- log(g("house_income_pc") + 1)
  o$civil <- factor(g("e7"), c(2, 1, 3, 4), c("pareja", "soltero", "separado", "viudo"))
  o$solo <- as.numeric(nh == 1); o$rural15 <- sinNS(g("e6"), 9)
  h3 <- sinNS(g("h3"), c(8, 9)); h4 <- sinNS(g("h4"), if (w == 1) c(888, 999) else c(88, 99))
  h8 <- sinNS(g("h8"), 9); h9 <- sinNS(g("h9"), c(8, 9)); h5 <- sinNS(g("h5"), 9)
  libros <- ifelse(is.na(h8), NA, ifelse(h8 == 0, 1, as.numeric(h9 == 1)))
  inf <- cbind(sinNS(g("h1"), 9) == 0, (h4 + 1) / h3 > 3, h5 %in% c(0, 2) & !is.na(h5), sinNS(g("h6"), 9) == 0,
               libros == 1, sinNS(g("h10"), 9) >= 3, sinNS(g("h11"), 9) >= 3, sinNS(g("h12"), 9) == 1, sinNS(g("h24"), 9) == 1) * 1
  inf[is.na(h5), 3] <- NA
  val <- rowSums(!is.na(inf)); o$infancia <- rowSums(inf, na.rm = TRUE)
  if (alt == "infancia_prorrateada") o$infancia <- o$infancia * 9 / val
  o$infancia[val < 6] <- NA
  # salud
  dx <- function(v) sapply(v, function(x) as.numeric(sinNS(g(x), 9) == 1))   # 2 = solo en el embarazo: ausente
  E <- cbind(dx("n28"), dx("n35"), alguno(dx(c("n46", "n48", "n50"))), dx("n52"), alguno(dx(c("n54", "n55"))),
             dx("n56"), dx("n57"), dx("n58"), dx("n60"), dx("n61"), dx("n62"))
  k <- rowSums(E, na.rm = TRUE); k[rowSums(!is.na(E)) < 9] <- NA
  o$cronicas <- factor(pmin(k, 3), 0:3, c("0", "1", "2", "3+"))
  malo <- function(v) sapply(v, function(x) as.numeric(sinNS(g(x), c(8, 9)) >= 4))
  o$vision <- alguno(malo(c("n6", "n7"))); o$oido <- as.numeric(malo("n16"))
  o$depre <- sinNS(g("n59"), 9); o$salud <- sinNS(g("n1"), 9)
  # otros desenlaces y S15
  f <- sapply(c("mf27", "mf28", "mf29"), function(x) { z <- g(x); z[z < 1 | z > 80] <- NA; z })
  o$agarre <- suppressWarnings(apply(f, 1, max, na.rm = TRUE)); o$agarre[!is.finite(o$agarre)] <- NA
  ep <- function(x) c(1, 2, 3, 3, 3, 3, NA, NA, NA)[g(x)]
  pa <- pmax(ep("e17"), ep("e21"), na.rm = TRUE); pa[is.na(pa)] <- 4
  o$padres <- factor(pa, 1:4, c("sin", "incompleta", "completa+", "no sabe"))
  o
}
derivar <- function(o) {   # cuatro grupos a partir de las dos preguntas de contacto
  a <- o$ve_amigos; f <- o$ve_fam
  o$gA <- as.numeric(a == 1 & f == 0); o$gF <- as.numeric(a == 0 & f == 1); o$gN <- as.numeric(a == 0 & f == 0)
  o$no_am <- 1 - a; o$no_fa <- 1 - f
  o
}
COV   <- c("edad", "hombre", "raza", "region", "rural", "educ", "lning", "civil", "solo", "rural15", "infancia")
SALUD <- c("dificultad", "cronicas", "vision", "oido")
EXPO  <- c("ve_amigos", "ve_fam", "hijos")
esp <- function(v) sub("^edad$", "ns(edad, knots = c(57, 64, 72), Boundary.knots = c(50, 90))", v)
fml <- function(y, expo, cov) as.formula(paste(y, "~", paste(c(expo, esp(cov)), collapse = " + ")))
G4 <- c("gA", "gF", "gN", "hijos"); AD <- c("no_am", "no_fa", "hijos")

# --------------------------------------------------------------- estimacion ----
dis <- function(o) svydesign(ids = ~psu, strata = ~estrato, weights = ~peso, data = o)
fila <- function(ola, cantidad, est, ee = NA, n = NA, gl = Inf)
  data.frame(ola = ola, cantidad = cantidad, estimacion = est, error_estandar = ee,
             lim_inf = est - qt(.975, gl) * ee, lim_sup = est + qt(.975, gl) * ee, n = n)
contraste <- function(m, k) { b <- coef(m); V <- vcov(m); v <- setNames(rep(0, length(b)), names(b)); v[names(k)] <- k
  c(sum(v * b), sqrt(drop(t(v) %*% V %*% v))) }
prop_no_fam <- function(o, usa) with(o[usa, ], weighted.mean(no_fa, peso))
kH1 <- function(p) c(gA = -p, gF = 1 - p, gN = p)
kH2 <- c(gF = 1, gA = -1)
kH3 <- function(p) c(kH1(p), hijosmenos = -1)
completos <- function(o, v) complete.cases(o[, v])

# Estimador propio (sin el paquete survey), para comprobar errores estandar y para C4 y C5.
# Varianza por linealizacion de Taylor con todas las UPM del diseno; los estratos con una sola
# UPM se centran en la media general, que en una regresion es cero.
mcp <- function(X, y, w, estrato, psu, usa) {
  Xs <- X[usa, , drop = FALSE]; ys <- y[usa]; ws <- w[usa]
  q <- qr(Xs * sqrt(ws), tol = 1e-8); Xs <- Xs[, sort(q$pivot[seq_len(q$rank)]), drop = FALSE]
  Ai <- solve(crossprod(Xs * sqrt(ws))); b <- drop(Ai %*% crossprod(Xs, ws * ys)); e <- ys - drop(Xs %*% b)
  t0 <- rowsum(Xs * (ws * e), psu[usa]); up <- !duplicated(psu); U <- psu[up]; S <- estrato[up]
  Tt <- matrix(0, length(U), ncol(Xs)); Tt[match(rownames(t0), U), ] <- t0
  M <- matrix(0, ncol(Xs), ncol(Xs))
  for (s in unique(S)) { z <- Tt[S == s, , drop = FALSE]; k <- nrow(z)
    M <- M + if (k > 1) crossprod(sweep(z, 2, colMeans(z))) * k / (k - 1) else crossprod(z) }
  V <- Ai %*% M %*% Ai; dimnames(V) <- list(colnames(Xs), colnames(Xs)); names(b) <- colnames(Xs)
  list(b = b, V = V, n = sum(usa))
}
ctr <- function(m, k) { v <- setNames(rep(0, length(m$b)), names(m$b)); v[names(k)] <- k; c(sum(v * m$b), sqrt(drop(t(v) %*% m$V %*% v))) }
matriz <- function(o, expo, cov, usa) {   # matriz de diseno en las filas usadas; cero en las demas
  z <- model.matrix(fml("uno", expo, cov), cbind(o, uno = 1)[usa, ])
  X <- matrix(0, nrow(o), ncol(z), dimnames = list(NULL, colnames(z))); X[usa, ] <- z; X
}
dentro <- function(o, y, expo, cov, usa, grupo) {   # efecto fijo: desviacion de la media ponderada del grupo
  gr <- o[[grupo]]; tam <- ave(as.numeric(usa), gr, FUN = sum); usa <- usa & tam >= 2
  X <- matriz(o, expo, cov, usa)[, -1]; yy <- ifelse(usa, o[[y]], 0)
  g <- as.character(gr[usa]); w <- o$peso[usa]; sw <- rowsum(w, g)[g, 1]
  dm <- function(M) M - (rowsum(M * w, g) / as.vector(rowsum(w, g)))[g, , drop = FALSE]
  X[usa, ] <- dm(X[usa, , drop = FALSE]); yy[usa] <- dm(matrix(yy[usa]))
  X <- X[, apply(abs(X), 2, max) > 1e-9, drop = FALSE]
  m <- mcp(X, yy, o$peso, o$estrato, o$psu, usa); m$grupos <- length(unique(g)); m
}

# Las cuatro hipotesis con una base sin faltantes en las filas usadas
hipotesis <- function(o, D, us, um, ola, pre = "", gl = Inf) {
  ps <- prop_no_fam(o, us); m <- svyglm(fml("sint", G4, c(COV, SALUD)), subset(D, us))
  pm <- prop_no_fam(o, um); m4 <- svyglm(fml("movil", G4, c(COV, setdiff(SALUD, "dificultad"))), subset(D, um))
  z <- list(H1 = contraste(m, kH1(ps)), H2 = contraste(m, kH2), H3 = contraste(m, kH3(ps)), H4 = contraste(m4, kH1(pm)),
            bA = contraste(m, c(gA = 1)), bF = contraste(m, c(gF = 1)), bN = contraste(m, c(gN = 1)),
            `Hijos menos de una vez al mes` = contraste(m, c(hijosmenos = 1)),
            `Dos enfermedades frente a ninguna` = contraste(m, c(cronicas2 = 1)))
  r <- do.call(rbind, lapply(names(z), function(k) fila(ola, paste0(pre, k), z[[k]][1], z[[k]][2], if (k == "H4") sum(um) else sum(us), gl)))
  rbind(r, fila(ola, paste0(pre, "p (no ve familiares, muestra de sintomas)"), ps, n = sum(us)),
           fila(ola, paste0(pre, "p (no ve familiares, muestra de movilidad)"), pm, n = sum(um)))
}

# ----------------------------------------------------------- casos completos ----
if (modo == "cc") {
  R <- NULL
  for (w in 1:2) {
    o <- derivar(construir(w)); D <- dis(o); gl <- length(unique(o$psu)) - length(unique(o$estrato))
    noas <- o$asistida == 0; an <- !is.na(o$sint)
    vv <- c(EXPO, COV, SALUD); us <- an & completos(o, vv)
    um <- !is.na(o$movil) & completos(o, setdiff(vv, "dificultad"))
    # 1. flujo
    f <- c(`Flujo: entrevistados` = nrow(o), `Flujo: entrevista asistida` = sum(!noas), `Flujo: sin los siete sintomas` = sum(noas & !an),
           `Flujo: muestra de sintomas` = sum(an), `Flujo: con algun faltante en contacto o covariables` = sum(an & !us),
           `Flujo: casos completos` = sum(us), `Flujo: con movilidad` = sum(!is.na(o$movil)), `Flujo: casos completos movilidad` = sum(um))
    R <- rbind(R, do.call(rbind, lapply(names(f), function(k) fila(w, k, f[[k]], n = nrow(o)))),
               fila(w, "Flujo: % con algun faltante (sin ponderar)", 100 * mean(!us[an]), n = sum(an)))
    for (v in vv) R <- rbind(R, fila(w, paste0("Faltantes en la muestra de sintomas: ", v), sum(is.na(o[an, v])), n = sum(an)))
    # 2. grupos de contacto
    gr <- factor(with(o, ifelse(gA == 1, "2 solo amigos", ifelse(gF == 1, "3 solo familiares", ifelse(gN == 1, "4 ninguno", "1 ambos")))))
    amb <- list(`muestra de sintomas` = an & !is.na(gr), `casos completos` = us, `todos los entrevistados` = !is.na(gr))
    for (a in names(amb)) for (l in levels(gr)) { q <- amb[[a]]
      R <- rbind(R, fila(w, paste0("Grupo ", l, ", % ponderado (", a, ")"), 100 * weighted.mean(gr[q] == l, o$peso[q]), n = sum(gr[q] == l))) }
    R <- rbind(R, fila(w, "ALT p en toda la muestra de sintomas con dato", prop_no_fam(o, an & !is.na(o$no_fa)), n = sum(an & !is.na(o$no_fa))))
    mu <- weighted.mean(o$sint[an], o$peso[an]); de <- sqrt(weighted.mean((o$sint[an] - mu)^2, o$peso[an]))
    R <- rbind(R, fila(w, "Media ponderada de sintomas", mu, n = sum(an)), fila(w, "DE ponderada de sintomas", de, n = sum(an)),
               fila(w, "0.30 sintomas en DE", .30 / de, n = sum(an)))
    # 3. hipotesis
    R <- rbind(R, hipotesis(o, D, us, um, w, "CC ", gl))
    # comprobacion con el estimador propio
    X <- matriz(o, G4, c(COV, SALUD), us); mp <- mcp(X, ifelse(us, o$sint, 0), o$peso, o$estrato, o$psu, us); ps <- prop_no_fam(o, us)
    X4 <- matriz(o, G4, c(COV, setdiff(SALUD, "dificultad")), um); m4 <- mcp(X4, ifelse(um, o$movil, 0), o$peso, o$estrato, o$psu, um)
    for (k in list(list("H1", mp, kH1(ps)), list("H2", mp, kH2), list("H3", mp, kH3(ps)), list("H4", m4, kH1(prop_no_fam(o, um))))) {
      z <- ctr(k[[2]], k[[3]]); R <- rbind(R, fila(w, paste0("Estimador propio ", k[[1]]), z[1], z[2], k[[2]]$n, gl)) }
    # 4. comprobaciones y sensibilidad (H2)
    uno <- function(nom, usa, y = "sint", expo = G4, cov = c(COV, SALUD), k = kH2) {
      z <- contraste(svyglm(fml(y, expo, cov), subset(D, usa)), k); fila(w, nom, z[1], z[2], sum(usa), gl) }
    si <- function(x) !is.na(x) & x; sd1 <- setdiff(SALUD, "dificultad"); k2 <- c(no_am = 1, no_fa = -1)
    R <- rbind(R, uno("C1 sin dificultad funcional", us & o$dificultad == 0, cov = c(COV, sd1)),
      uno("C2 sin diagnostico de depresion", us & si(o$depre == 0)),
      uno("C3 tienen amigos y familiares", us & si(o$tiene_amigos == 1 & o$tiene_fam == 1)))
    # C4: el archivo solo identifica el sector censal en las ciudades grandes (estrato 4; 40 a 58 en la ola 2)
    sector <- if (w == 1) o$estrato == 4 else o$estrato >= 40
    z <- dentro(o, "sint", G4, c(COV, SALUD), us & sector, "psu"); e <- ctr(z, kH2)
    R <- rbind(R, fila(w, "C4 mismo sector censal (solo donde la UPM es un sector)", e[1], e[2], z$n, gl))
    z <- dentro(o, "sint", G4, c(COV, SALUD), us, "psu"); e <- ctr(z, kH2)
    R <- rbind(R, fila(w, "ALT C4 dentro de la UPM, todos los estratos", e[1], e[2], z$n, gl))
    z <- dentro(o, "sint", AD, c(COV, SALUD), us, "hogar"); e <- ctr(z, k2)
    R <- rbind(R, fila(w, "C5 mismo hogar (modelo aditivo)", e[1], e[2], z$n, gl), fila(w, "C5 hogares con dos o mas personas", z$grupos, n = z$n))
    z <- dentro(o, "sint", G4, c(COV, SALUD), us, "hogar"); e <- ctr(z, kH2)
    R <- rbind(R, fila(w, "ALT C5 mismo hogar (cuatro grupos)", e[1], e[2], z$n, gl))
    # C6: el plan no dice con que covariables ni si entran las entrevistas asistidas
    ug <- !is.na(o$agarre) & completos(o, vv)
    R <- rbind(R, uno("C6 fuerza de agarre, kg (todos con medida)", ug, y = "agarre"),
      uno("ALT C6 fuerza de agarre (muestra de sintomas)", ug & an, y = "agarre"),
      uno("ALT C6 fuerza de agarre (sin el indicador de dificultad)", !is.na(o$agarre) & completos(o, setdiff(vv, "dificultad")), y = "agarre", cov = c(COV, sd1)))
    R <- rbind(R, uno("S1 sin covariables de salud", us, cov = COV),
      uno("ALT S1 sin salud, muestra propia", an & completos(o, c(EXPO, COV)), cov = COV),
      uno("S2 modelo aditivo", us, expo = AD, k = k2), uno("S15 educacion de los padres", us, cov = c(COV, SALUD, "padres")))
    # lecturas alternativas de la construccion de variables
    for (al in c("hijos_e11", "estricto", "infancia_prorrateada", "educ14")) {
      oa <- derivar(construir(w, al)); Da <- dis(oa); ua <- !is.na(oa$sint) & completos(oa, vv); va <- !is.na(oa$movil) & completos(oa, setdiff(vv, "dificultad"))
      R <- rbind(R, subset(hipotesis(oa, Da, ua, va, w, paste0("ALT ", al, " "), gl), grepl(" H[1-4]$", cantidad))) }
    cat("ola", w, "gl del diseno:", gl, "\n")
  }
  saveRDS(R, file.path(TMP, "cc.rds")); rownames(R) <- NULL
  options(width = 170); print(format(R, digits = 4), right = FALSE)
}

# ------------------------------------------------------- imputacion multiple ----
if (modo == "mi") {
  w <- as.integer(args[2]); lote <- as.integer(args[3]); M <- as.integer(args[4])
  o <- construir(w); o$lpeso <- log(o$peso)
  S <- ns(o$edad, knots = c(57, 64, 72), Boundary.knots = c(50, 90)); colnames(S) <- paste0("ed", 1:4)
  v <- c("sint", "movil", EXPO, setdiff(COV, "edad"), SALUD, "soledad", "depre", "salud", "asistida", "lpeso")
  Z <- cbind(o[, v], as.data.frame(unclass(S))[, 1:4])
  met <- sapply(Z, function(x) if (!anyNA(x)) "" else if (is.factor(x)) "polyreg" else "pmm")
  t0 <- Sys.time()
  imp <- mice(Z, m = M, maxit = 5, method = met, seed = 7000 * w + lote, printFlag = FALSE)
  saveRDS(lapply(seq_len(M), function(i) complete(imp, i)), file.path(TMP, sprintf("mi_%d_%02d.rds", w, lote)))
  cat("ola", w, "lote", lote, "bases", M, " minutos:", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 2),
      " avisos registrados:", NROW(imp$loggedEvents), "\n")
}

# ------------------------------------------------------- sintesis y potencia ----
sintesis <- function(e, s, rho) { w <- 1 / s^2; K <- matrix(rho, length(e), length(e)); diag(K) <- 1
  c(sum(w * e) / sum(w), sqrt(drop(t(w * s) %*% K %*% (w * s))) / sum(w)) }
if (modo == "final") {
  R <- readRDS(file.path(TMP, "cc.rds"))
  # 5. imputacion: reglas de Rubin y grados de libertad de Barnard y Rubin
  for (w in 1:2) {
    o <- construir(w); gl <- length(unique(o$psu)) - length(unique(o$estrato))
    arch <- sort(list.files(TMP, sprintf("^mi_%d_[0-9]+\\.rds$", w), full.names = TRUE))
    B <- unlist(lapply(arch, readRDS), recursive = FALSE); L <- list()
    for (i in seq_along(B)) { q <- o; q[, intersect(names(B[[i]]), names(o))] <- B[[i]][, intersect(names(B[[i]]), names(o))]
      us <- !is.na(o$sint); um <- !is.na(o$movil); q$sint <- o$sint; q$movil <- o$movil; q <- derivar(q)
      L[[i]] <- hipotesis(q, dis(q), us, um, w, "IM ", gl) }
    m <- length(L); E <- sapply(L, function(x) x$estimacion); V <- sapply(L, function(x) x$error_estandar^2)
    for (j in seq_len(nrow(E))) { b <- var(E[j, ]); u <- mean(V[j, ]); Tt <- u + (1 + 1 / m) * b
      lam <- (1 + 1 / m) * b / Tt; v1 <- (m - 1) / lam^2; v2 <- (gl + 1) / (gl + 3) * gl * (1 - lam)
      R <- rbind(R, fila(w, L[[1]]$cantidad[j], mean(E[j, ]), if (is.na(u)) NA else sqrt(Tt), L[[1]]$n[j], if (is.na(u)) Inf else 1 / (1 / v1 + 1 / v2))) }
    R <- rbind(R, fila(w, "IM numero de bases imputadas", m))
  }
  # 6. sintesis, precision esperada, potencia, z condicional y C5
  N <- c(9412, 9949); N3 <- 10773; sac <- function(k, col) sapply(1:2, function(w) R[[col]][R$ola == w & R$cantidad == k])
  for (pre in c("CC ", "IM ")) for (h in paste0("H", 1:4)) {
    e <- sac(paste0(pre, h), "estimacion"); s <- sac(paste0(pre, h), "error_estandar"); s3 <- s * sqrt(N / N3)
    for (r in c(.3, 0, .6)) { z <- sintesis(e, s, r); R <- rbind(R, fila("1+2", paste0(pre, h, " sintesis, correlacion ", r), z[1], z[2])) }
    d <- sintesis(e, s, .3)[1]; pot <- function(d, s) pnorm(d / s - qnorm(.975)) + pnorm(-d / s - qnorm(.975))
    for (w in 1:2) R <- rbind(R, fila(w, paste0(pre, h, " error estandar esperado en la ola 3"), s3[w]),
      fila(w, paste0(pre, h, " menor diferencia detectable, potencia 80 %"), (qnorm(.975) + qnorm(.8)) * s3[w]),
      fila(w, paste0(pre, h, " potencia (%) si es igual a la sintesis"), 100 * pot(d, s3[w])),
      fila(w, paste0(pre, h, " potencia (%) si es dos tercios"), 100 * pot(2 * d / 3, s3[w])))
    if (h == "H2") { z <- e / s
      R <- rbind(R, fila(1, paste0(pre, "z1 de H2"), z[1]), fila(2, paste0(pre, "z2 de H2"), z[2]))
      for (r in c(.1, .2, .3)) { mu <- r * sum(z) / (1 + r); de <- sqrt(1 - 2 * r^2 / (1 + r))
        R <- rbind(R, fila("3", paste0(pre, "H2 probabilidad (%) de confirmacion falsa, r = ", r), 100 * pnorm(qnorm(.975), mu, de, lower.tail = FALSE)),
                      fila("3", paste0(pre, "H2 z3 necesario, r = ", r), mu + qnorm(.975) * de)) } }
  }
  cz <- c("C1 sin dificultad funcional", "C2 sin diagnostico de depresion", "C3 tienen amigos y familiares",
          "C4 mismo sector censal (solo donde la UPM es un sector)", "ALT C4 dentro de la UPM, todos los estratos", "C5 mismo hogar (modelo aditivo)",
          "C6 fuerza de agarre, kg (todos con medida)", "S1 sin covariables de salud", "S2 modelo aditivo", "S15 educacion de los padres")
  for (k in cz) { z <- sintesis(sac(k, "estimacion"), sac(k, "error_estandar"), .3); R <- rbind(R, fila("1+2", paste0(k, ", sintesis, correlacion 0.3"), z[1], z[2])) }
  e <- sac("C5 mismo hogar (modelo aditivo)", "estimacion"); s <- sac("C5 mismo hogar (modelo aditivo)", "error_estandar"); s3 <- s * sqrt(N / N3)
  for (q in list(list("precision de la ola 1", s3[1]), list("precision de la ola 2", s3[2]), list("precision media", mean(s3)))) {
    f <- function(x) { z <- sintesis(c(e, x), c(s, q[[2]]), .3); z[1] - qnorm(.975) * z[2] }
    x <- uniroot(f, c(-20, 50), tol = 1e-10)$root
    R <- rbind(R, fila("3", paste0("C5 necesario en la ola 3 para IC sobre cero (", q[[1]], ")"), x, q[[2]])) }
  rownames(R) <- NULL
  write.csv(R, file.path(SAL, "recalculo.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  options(width = 170); print(format(R[!grepl("^Falt|^Flujo|^Grupo|^ALT|^CC (b|H.$)|^Estim", R$cantidad), ], digits = 4), right = FALSE)
}
