# elsi.R: lectura, armonización y construcción de variables de ELSI-Brazil para las tres olas.
#
# Lo usan todos los scripts. La misma función construye las olas 1 y 2 (exploratorias) y la 3 (confirmatoria),
# de modo que el código que confirma es el que ya se probó. Los códigos de la ola 3 salen de su cuestionario
# público (auditoria_23-12-2026/fuentes), no de los datos.
#
# Dos candados protegen la ola 3.
#   1. No se abre mientras no exista 03_plan/REGISTRO_OSF.txt con la dirección del registro.
#   2. Se lee sin los desenlaces mientras no exista 03_plan/CODIGO_FINAL_OLA3.txt. Así se ajustan los nombres de
#      las variables sin haber visto ningún resultado. De los desenlaces solo se revisa que estén y que sus códigos
#      sean los del cuestionario (revisar_desenlaces), sin mostrar cuántas personas dieron cada respuesta.

suppressPackageStartupMessages({library(haven); library(survey); library(splines)})
options(survey.lonely.psu = "adjust", survey.adjust.domain.lonely = TRUE)
# Calla solo el aviso de que un estrato queda con una unidad primaria dentro de un subgrupo. El ajuste de arriba ya resuelve ese caso.
sin_aviso_upm <- function(x) withCallingHandlers(x, warning = function(w) if (grepl("only one PSU", conditionMessage(w))) invokeRestart("muffleWarning"))

# --- Lectura ------------------------------------------------------------------------------------------
NOMBRES <- list(                                              # nombre común = nombres posibles en cada ola
  psu = c("psu", "psu3", "upa"), stratum = c("stratum", "stratum3", "estrato"), calibrated_weight = c("calibrated_weight", "calibrated_weight3", "peso_calibrado"),
  hogar = c("idhousehold", "idhousehold2", "idhousehold3", "iddom3"), n_hogar = c("nresidents", "ar6", "nresidents3"), house_income_pc = c("house_income_pc", "house_income_pc3", "rendadompc"),
  age = "age", sex = "sex", region = "region", area = "area")
OPCIONALES <- list(nuevo = character())                       # si la ola 3 marca a los participantes nuevos (1 = nuevo), aquí va el nombre de esa variable
DESENLACES <- c(paste0("r", 2:9), "n59", paste0("p", c(6:9, 37, 40, 43, 46, 49, 55)), "mf27", "mf28", "mf29", "mf35s", "mf38s")

ruta_ola <- function(ola) file.path(RUTAS$crudos, sprintf("elsi_ola%d.dta", ola))
candado <- function(ola, simulada, desenlaces) {
  if (ola != 3 || simulada) return(invisible(TRUE))
  reg <- here::here("03_plan", "REGISTRO_OSF.txt"); fin <- here::here("03_plan", "CODIGO_FINAL_OLA3.txt")
  if (!file.exists(reg) || !any(grepl("osf\\.io", readLines(reg, warn = FALSE))))
    stop("La ola 3 no se abre antes del registro. Falta 03_plan/REGISTRO_OSF.txt con la dirección del registro en OSF.")
  if (desenlaces && !file.exists(fin)) stop("Los desenlaces de la ola 3 no se abren antes de cerrar el código. Falta 03_plan/CODIGO_FINAL_OLA3.txt.")
  invisible(TRUE)
}
# Lee solo las columnas que cumplen la condición. Las demás no llegan a la memoria.
leer_columnas <- function(archivo, cuales) { nm <- names(read_dta(archivo, n_max = 0)); d <- as.data.frame(zap_labels(read_dta(archivo, col_select = tidyselect::all_of(nm[cuales(tolower(nm))])))); names(d) <- tolower(names(d)); d }

leer_ola <- function(ola, archivo = ruta_ola(ola), simulada = FALSE, desenlaces = TRUE) {
  candado(ola, simulada, desenlaces); d <- leer_columnas(archivo, function(v) desenlaces | !v %in% DESENLACES)
  for (v in names(OPCIONALES)) { hay <- intersect(OPCIONALES[[v]], names(d)); if (length(hay)) d[[v]] <- d[[hay[1]]] }
  for (v in names(NOMBRES)) if (!v %in% names(d)) { hay <- intersect(NOMBRES[[v]], names(d))
    if (!length(hay)) stop(sprintf("Ola %d: no encuentro la variable «%s» (busqué %s).", ola, v, paste(NOMBRES[[v]], collapse = ", "))); d[[v]] <- d[[hay[1]]] }
  d$ola <- ola; d
}

# --- Ayudas de codificación ---------------------------------------------------------------------------
codigos <- function(x, permitidos, nombre) {                  # se detiene si aparece un código que el cuestionario no prevé
  raros <- setdiff(unique(x[!is.na(x)]), permitidos)
  if (length(raros)) stop(sprintf("%s trae códigos no previstos en el cuestionario: %s", nombre, paste(head(sort(raros), 10), collapse = ", ")))
  invisible(TRUE)
}
# Códigos que el cuestionario prevé para cada desenlace (olas 1, 2 y 3). Las medidas (mf) se filtran por rango en construir().
codigos_desenlaces <- function(o) { per <- function(f) if (f == "niveles") c(1:4, 8, 9) else c(0, 1, 8, 9)
  c(setNames(rep(list(c(0, 1, 8, 9)), 9), c(paste0("r", 2:9), "n59")), setNames(rep(list(per(FORMATO$mov[o])), 4), MOV), setNames(rep(list(per(FORMATO$abvd[o])), 6), ABVD)) }
# Un renglón por desenlace: «bien», «no está en la base» o los códigos no previstos. Nunca muestra frecuencias.
revisar_desenlaces <- function(ola, archivo = ruta_ola(ola), simulada = FALSE) {
  candado(ola, simulada, desenlaces = FALSE); x <- leer_columnas(archivo, function(v) v %in% DESENLACES); cd <- codigos_desenlaces(ola)
  data.frame(variable = DESENLACES, revision = vapply(DESENLACES, function(v) { if (!v %in% names(x)) return("no está en la base"); u <- unique(x[[v]][!is.na(x[[v]])]); if (!length(u)) return("sin datos"); if (!is.numeric(u)) return("no es numérica")
    raros <- if (v %in% names(cd)) setdiff(u, cd[[v]]) else NULL; if (length(raros)) paste("códigos no previstos:", paste(head(sort(raros), 10), collapse = ", ")) else "bien" }, ""), row.names = NULL)
}
si_no <- function(x) ifelse(x %in% c(0, 1), x, NA_real_)
enfermedad <- function(x) ifelse(x %in% 1, 1, ifelse(x %in% c(0, 2), 0, NA_real_))   # 2 = solo durante el embarazo
# Dificultad en una actividad. Formato «niveles»: 1 ninguna, 2 a 4 alguna. Formato «si_no»: 0 no, 1 sí.
dificultad <- function(x, formato) if (formato == "niveles") ifelse(x %in% 1:4, as.numeric(x >= 2), NA_real_) else ifelse(x %in% 0:1, x, NA_real_)
alguna <- function(M) { o <- as.numeric(rowSums(M, na.rm = TRUE) > 0); o[rowSums(!is.na(M)) == 0] <- NA; o }   # NA solo si faltan todas
MOV <- c("p6", "p7", "p8", "p9"); ABVD <- c("p37", "p40", "p43", "p46", "p49", "p55")
FORMATO <- list(mov = c("niveles", "si_no", "si_no"), abvd = c("niveles", "si_no", "niveles"))                 # olas 1, 2 y 3

# Contacto con un vínculo. hay = tiene ese vínculo. F = frecuencias (1 = tres o más veces por semana, 2 = una o dos por
# semana, 3 = una o dos por mes, 4 = cada dos o tres meses, 5 = una o dos al año, 6 = menos o nunca). Cuenta como contacto
# si alguna frecuencia es al menos la del corte (3 = mensual, 2 = semanal, 5 = anual).
# Devuelve "contacto", "sin_contacto" (tiene el vínculo, pero con menos frecuencia) o "no_tiene".
vinculo <- function(hay, F, corte = 3) {
  F <- as.matrix(F); si <- rowSums(F <= corte & F >= 1, na.rm = TRUE) > 0; no_sabe <- rowSums(!(F %in% 1:6) | is.na(F)) > 0
  factor(ifelse(hay %in% 0, "no_tiene", ifelse(hay %in% 1 & si, "contacto", ifelse(hay %in% 1 & !no_sabe, "sin_contacto", NA))), c("contacto", "sin_contacto", "no_tiene"))
}
# Cuatro grupos según a quién ve: a amigos y familiares, solo a amigos, solo a familiares o a ninguno.
NIV_G <- c("ambos", "solo_ami", "solo_par", "ninguno")
grupos <- function(am, fa) { a <- am == "contacto"; f <- fa == "contacto"; factor(ifelse(a & f, "ambos", ifelse(a, "solo_ami", ifelse(f, "solo_par", "ninguno"))), NIV_G) }

# --- Construcción -------------------------------------------------------------------------------------
construir <- function(d) {
  o <- d$ola[1]; hay_des <- all(paste0("r", 2:9) %in% names(d)); n <- nrow(d)
  codigos(d$sex, 0:1, "sex"); if (any(d$age < 50, na.rm = TRUE)) stop("Hay personas menores de 50 años")
  s <- data.frame(ola = d$ola, psu = d$psu, stratum = d$stratum, calibrated_weight = d$calibrated_weight, asistida = as.numeric(d$r1 == 1))
  # Unidad primaria. Es el municipio en los de hasta 750.000 habitantes y el sector censal en los más grandes, y la base no trae el sector de
  # los primeros. Se distinguen por tamaño. En las olas 1 y 2, la mediana de entrevistados por unidad es de 66 o más en los estratos de
  # municipios y de menos de 20 en los de sectores.
  s$upm <- paste(d$stratum, d$psu); s$hogar <- paste(s$upm, d$hogar); tam <- table(s$upm); s$sector <- as.numeric(tapply(as.vector(tam), sub(" .*", "", names(tam)), median)[as.character(d$stratum)] < 40)
  # Síntomas depresivos en la última semana, ocho ítems de la CES-D. r5 y r7 son positivos y se invierten. r6 es la soledad.
  if (hay_des) {
    cd <- codigos_desenlaces(o); for (v in names(cd)) codigos(d[[v]], cd[[v]], v)
    D <- cbind(r2 = si_no(d$r2), r3 = si_no(d$r3), r4 = si_no(d$r4), r5 = 1 - si_no(d$r5), r6 = si_no(d$r6), r7 = 1 - si_no(d$r7), r8 = si_no(d$r8), r9 = si_no(d$r9))
    s$soledad <- D[, "r6"]; s$sint7 <- rowSums(D[, colnames(D) != "r6"]); s$cesd8 <- rowSums(D); s$dep8 <- as.numeric(s$cesd8 >= 4)
    s$s_neg <- rowSums(D[, c("r2", "r3", "r4", "r8", "r9")]); s$s_pos <- rowSums(D[, c("r5", "r7")]); s$dx_dep <- si_no(d$n59)
    # Función. Alguna dificultad en movilidad (cuatro tareas) o en actividades básicas (seis), y su número.
    fm <- FORMATO$mov[o]; fa <- FORMATO$abvd[o]
    M <- sapply(MOV, function(v) dificultad(d[[v]], fm)); A <- sapply(ABVD, function(v) dificultad(d[[v]], fa))
    s$lim_mov <- alguna(M); s$lim_abvd <- alguna(A); s$lim <- alguna(cbind(M, A)); s$n_lim <- rowSums(cbind(M, A))
    # Medidas. Agarre (kg, el mejor de tres) y marcha (3 m a paso habitual, m/s, la mejor de dos). Los códigos de «no se hizo» quedan fuera por rango.
    g <- sapply(c("mf27", "mf28", "mf29"), function(v) ifelse(d[[v]] >= 1 & d[[v]] <= 80, d[[v]], NA)); w <- sapply(c("mf35s", "mf38s"), function(v) ifelse(d[[v]] >= 1 & d[[v]] <= 60, d[[v]], NA))
    mejor <- function(X, f) { z <- suppressWarnings(apply(X, 1, f, na.rm = TRUE)); z[!is.finite(z)] <- NA; z }
    s$agarre <- mejor(g, max); s$marcha <- 3 / mejor(w, min)
  }
  # Vínculos. Canal p = en persona, c = por cualquier vía. Corte 2 = semanal, 3 = mensual, 5 = anual. El principal es p3.
  for (v in c("s1", "s4", "s7")) codigos(d[[v]], c(0, 1, 9), v); for (v in c("s2", "s3", "s5", "s6", "s8", "s9")) codigos(d[[v]], c(1:6, 8, 9), v)
  s$tiene_ambos <- as.numeric(d$s7 %in% 1 & d$s4 %in% 1); h <- ifelse(d$e11 %in% 99, NA, d$e11); s$solo <- as.numeric(d$n_hogar == 1)
  s$hijos_incoherente <- as.numeric(d$s1 %in% 0 & h %in% 1:98 & s$solo %in% 1)                                # tiene hijos, ninguno vive fuera, pero vive solo
  for (canal in c("p", "c")) for (corte in c(2, 3, 5)) {
    k <- paste0(canal, corte); via <- function(a, b) d[, if (canal == "p") a else c(a, b), drop = FALSE]
    am <- vinculo(d$s7, via("s8", "s9"), corte); fa <- vinculo(d$s4, via("s5", "s6"), corte); v <- vinculo(d$s1, via("s2", "s3"), corte)
    hj <- factor(ifelse(h %in% 0, "sin_hijos", ifelse(d$s1 %in% 0 & h >= 1, "en_casa", ifelse(v == "contacto", "fuera_contacto", ifelse(v == "sin_contacto", "fuera_sin", NA)))), c("fuera_contacto", "fuera_sin", "en_casa", "sin_hijos"))
    hj[s$hijos_incoherente == 1] <- NA; s[[paste0("g_", k)]] <- grupos(am, fa); s[[paste0("hij_", k)]] <- hj; if (k == "p3") { s$am_p <- am; s$fa_p <- fa; s$hijos_p <- hj }
  }
  # Encuentros por semana con amigos y con otros familiares, por punto medio de cada categoría
  fr <- function(hay, x) ifelse(hay %in% 0, 0, ifelse(x %in% 1:6, c(16, 6, 1.5, .33, .125, 0)[x], NA)) / 4; s$sem_am <- fr(d$s7, d$s8); s$sem_fa <- fr(d$s4, d$s5); s$sem_tot <- s$sem_am + s$sem_fa
  # La misma frecuencia como categorías (f1 tres o más veces por semana, f6 menos de una vez al año o nunca), para describir la forma de la asociación
  fc <- function(hay, x) factor(ifelse(hay %in% 0, "no_tiene", ifelse(hay %in% 1 & x %in% 1:6, paste0("f", x), NA)), c(paste0("f", 1:6), "no_tiene")); s$fr_am <- fc(d$s7, d$s8); s$fr_fa <- fc(d$s4, d$s5)
  # Infancia: nueve desventajas recordadas (0 a 9; exige seis válidas) y origen rural
  h4 <- d$h4; h4[h4 %in% if (o == 1) c(888, 999) else c(88, 99)] <- NA; hac <- (h4 + 1) / ifelse(d$h3 %in% 1:5, d$h3, NA)
  I <- cbind(1 - si_no(d$h1), as.numeric(hac > 3), ifelse(d$h5 %in% c(0, 2), 1, ifelse(d$h5 == 1, 0, NA)), 1 - si_no(d$h6),
             ifelse(d$h8 %in% 0 | (d$h8 %in% 1 & d$h9 %in% 1), 1, ifelse(d$h8 %in% 1 & d$h9 %in% 2:4, 0, NA)), ifelse(d$h10 %in% 3:4, 1, ifelse(d$h10 %in% 1:2, 0, NA)),
             ifelse(d$h11 %in% 3:4, 1, ifelse(d$h11 %in% 1:2, 0, NA)), ifelse(d$h12 %in% 1, 1, ifelse(d$h12 %in% c(0, 2), 0, NA)), si_no(d$h24))
  s$inf <- ifelse(rowSums(!is.na(I)) >= 6, rowSums(I, na.rm = TRUE), NA); s$rur_inf <- si_no(d$e6)
  # Educación de los padres: el nivel más alto conocido de los dos. Quien no conoce ninguno queda en su propia categoría.
  for (v in c("e17", "e21")) codigos(d[[v]], c(1:6, 8, 9), v); ep <- pmax(ifelse(d$e17 %in% 1:6, d$e17, NA), ifelse(d$e21 %in% 1:6, d$e21, NA), na.rm = TRUE)
  s$padres <- factor(ifelse(is.na(ep), "no_sabe", c("sin_estudios", "primaria_incompleta", rep("primaria_o_mas", 4))[ep]), c("sin_estudios", "primaria_incompleta", "primaria_o_mas", "no_sabe"))
  # Sociodemográficas
  s$edad <- d$age; s$mujer <- as.numeric(d$sex == 0); s$raza <- factor(ifelse(d$e9 %in% 1:3, d$e9, ifelse(d$e9 %in% 4:5, 4, NA)), 1:4, c("blanca", "negra", "parda", "otra"))
  s$region_f <- factor(d$region, 1:5, c("norte", "nordeste", "sudeste", "sur", "centro_oeste")); s$rural <- as.numeric(d$area == 2)
  s$civil <- factor(ifelse(d$e7 %in% 1:4, d$e7, NA), c(2, 1, 3, 4), c("en_pareja", "soltera", "separada", "viuda"))
  s$educ <- cut(ifelse(d$e22 %in% 1:18, d$e22, NA), c(0, 1, 5, 9, 13, 18), labels = c("nunca", "1a4", "5a8", "media", "superior"))
  s$loging <- ifelse(!is.na(d$house_income_pc) & d$house_income_pc >= 0, log1p(d$house_income_pc), NA)
  # Salud actual: once enfermedades con diagnóstico médico (sin depresión ni demencia), vista, oído y salud percibida
  E <- cbind(enfermedad(d$n28), enfermedad(d$n35), alguna(cbind(enfermedad(d$n46), enfermedad(d$n48), enfermedad(d$n50))), enfermedad(d$n52), alguna(cbind(enfermedad(d$n54), enfermedad(d$n55))),
             enfermedad(d$n56), enfermedad(d$n57), enfermedad(d$n58), enfermedad(d$n60), enfermedad(d$n61), enfermedad(d$n62))
  s$n_enf <- ifelse(rowSums(!is.na(E)) >= 9, rowSums(E, na.rm = TRUE), NA); s$enf <- cut(s$n_enf, c(-1, 0, 1, 2, 11), labels = c("0", "1", "2", "3_o_mas"))
  malo <- function(x) ifelse(x %in% 1:5, as.numeric(x >= 4), NA); s$vista <- alguna(cbind(malo(d$n6), malo(d$n7))); s$oido <- malo(d$n16); s$salud_mala <- ifelse(d$n1 %in% 0:5, as.numeric(d$n1 >= 4), NA)
  if ("s48" %in% names(d)) s$sociable <- factor(ifelse(d$s48 %in% 1:3, d$s48, NA), 3:1, c("siempre", "a_veces", "nunca"))   # la ola 3 no la preguntó
  if ("nuevo" %in% names(d)) s$nuevo <- si_no(d$nuevo)
  stopifnot(nrow(s) == n); s
}
# Distribución ponderada de los vínculos y las covariables, sin desenlaces, para comparar la ola nueva con las anteriores antes de abrirlos.
# Las variables con más de dos valores numéricos van como media y las demás, como porcentaje de cada nivel. «solo_y_pareja» dice cuántos de
# los que viven solos declaran pareja, una señal de que la lista de residentes del hogar está incompleta (pasa en la ola 2).
perfil <- function(d) { w <- d$calibrated_weight; d$solo_y_pareja <- ifelse(d$solo %in% 1, ifelse(d$civil %in% "en_pareja", "en_pareja", "sin_pareja"), NA); do.call(rbind, lapply(c("am_p", "fa_p", "hijos_p", VAR_BASE, VAR_FUN, "padres", "asistida", "solo_y_pareja"), function(v) { x <- d[[v]]
  if (is.numeric(x) && length(unique(x[!is.na(x)])) > 2) return(data.frame(variable = v, nivel = "(promedio)", valor = weighted.mean(x, w, na.rm = TRUE))); k <- tapply(w, as.character(x), sum); data.frame(variable = v, nivel = names(k), valor = 100 * as.vector(k) / sum(k)) })) }

# --- Modelos ------------------------------------------------------------------------------------------
EDAD <- "ns(edad, knots = c(57, 64, 72), Boundary.knots = c(50, 90))"
BASE <- paste(EDAD, "+ mujer + raza + region_f + rural + educ + loging + civil + solo + inf + rur_inf"); SALUD_FUN <- "+ enf + vista + oido"; SALUD <- paste("+ lim", SALUD_FUN)
VAR_BASE <- c("edad", "mujer", "raza", "region_f", "rural", "educ", "loging", "civil", "solo", "inf", "rur_inf"); VAR_FUN <- c("enf", "vista", "oido"); VAR_SALUD <- c("lim", VAR_FUN)
diseno <- function(d) svydesign(ids = ~psu, strata = ~stratum, weights = ~calibrated_weight, data = d, nest = TRUE)
