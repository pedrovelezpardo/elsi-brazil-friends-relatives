# posteriores_ola3.R: comprobaciones escritas DESPUÉS de ver el resultado de la confirmación (23-12-2026). No están en el registro, no cambian
# ninguna decisión y se informan como exploratorias.
#
#   enfermedades   El plan dice que una covariable cuya pregunta cambie sale del modelo y que las olas 1 y 2 se recalculan sin ella. La pregunta de la
#                  enfermedad renal (n61), una de las once del conteo, cambió de redacción en la ola 3. El conteo se dejó en el modelo. Aquí se repiten
#                  H1 y H2 con la lectura literal de la regla (sin el conteo, en las tres olas) y con el conteo de las otras diez (ola 3).
#   lugar          En la ola 3, H2 es de 0,14 en el modelo principal y de 0,36 entre personas de la misma unidad primaria (C4). Aquí se busca si esa
#                  distancia viene de unos pocos lugares. Usa casos completos. De las unidades y estratos solo se imprimen resúmenes.
#
#   estratos       «lugar» mostró que H2 en la ola 3 cambia mucho al quitar un solo estrato. Aquí se describen los estratos que más la mueven, y los mismos
#                  estratos en la ola 2, que usa el mismo diseño. Casos completos.
#
#   captura        El estrato que más mueve H2 es uno de los que tienen ingresos de menos de 50 reales. Aquí se repiten H1 y H2 sin las unidades primarias
#                  donde esos ingresos pasan de cierta proporción. La marca se conocía antes de abrir los desenlaces y no depende de ellos, pero la idea de
#                  usarla para excluir unidades es posterior. Casos completos.
#
#   Rscript 01_scripts/posteriores_ola3.R lugar | enfermedades | estratos | captura
here::i_am("01_scripts/posteriores_ola3.R"); source(here::here("01_scripts", "00_configuracion.R")); for (f in c("elsi.R", "analisis.R")) source(here("01_scripts", "funciones", f))
stopifnot(file.exists(file.path(RUTAS$tablas, "ola3_hipotesis.csv"))); parte <- commandArgs(TRUE)[1]; stopifnot(parte %in% c("lugar", "enfermedades", "estratos", "captura")); XS <- paste("g + hijos_p +", BASE, SALUD); int <- function(x) here("02_salidas", "intermedios", x)
fmt <- function(e, a, b) sprintf("%.2f (%.2f a %.2f)", e, a, b)

if (parte == "enfermedades") {
  sin_enf <- sub("\\+ enf( |$)", "", XS); stopifnot(!grepl("enf", sin_enf)); R <- list(); une <- function(a, que, o) R[[length(R) + 1]] <<- cbind(ola = o, analisis = que, rbind(combinar(a, k_h1(pf_de(a)), "H1"), combinar(a, k_h2, "H2")))
  for (o in 1:2) { d <- readRDS(int(sprintf("ola%d.rds", o))); L <- completar(d, readRDS(int(sprintf("imp%d.rds", o)))); une(ajustar(L, "sint7", sin_enf, d$asistida %in% 0), "Sin el número de enfermedades", o) }
  b <- leer_ola(3); d <- construir(b); n10 <- d$n_enf - as.numeric(enfermedad(b$n61) %in% 1); d$enf <- cut(n10, c(-1, 0, 1, 2, 10), labels = levels(d$enf)); cat("Personas que cambian de categoría al quitar la enfermedad renal:", sum(d$enf != construir(b)$enf, na.rm = TRUE), "de", nrow(d), "\n")
  L <- completar(d, imputar(d)); une(ajustar(L, "sint7", XS, d$asistida %in% 0), "Conteo sin la enfermedad renal", 3); une(ajustar(L, "sint7", sin_enf, d$asistida %in% 0), "Sin el número de enfermedades", 3)
  R <- do.call(rbind, R); z <- R[R$analisis == "Sin el número de enfermedades", ]; S <- do.call(rbind, lapply(c("H1", "H2"), function(k) cbind(ola = "1 a 3", analisis = "Sin el número de enfermedades", contraste = k, sintesis(z$est[z$contraste == k], z$ee[z$contraste == k]))))
  print(data.frame(ola = c(R$ola, S$ola), analisis = c(R$analisis, S$analisis), contraste = c(R$contraste, S$contraste), resultado = fmt(c(R$est, S$est), c(R$li, S$li), c(R$ls, S$ls))), row.names = FALSE, right = FALSE)
  write.csv(merge(R, S, all = TRUE), file.path(RUTAS$tablas, "ola3_posterior_enfermedades.csv"), row.names = FALSE)
}

if (parte == "lugar") {
  icc <- function(y, g) { k <- !is.na(y); y <- y[k]; g <- factor(g[k]); n <- table(g); a <- nlevels(g); N <- length(y); m <- tapply(y, g, mean); sb <- sum(n * (m - mean(y))^2) / (a - 1); sw <- sum((y - m[g])^2) / (N - a); n0 <- (N - sum(n^2) / N) / (a - 1); (sb - sw) / (sb + (n0 - 1) * sw) }
  una <- function(o) { d <- if (o == 3) construir(leer_ola(3)) else readRDS(int(sprintf("ola%d.rds", o))); C <- completos(d); prop <- d$asistida %in% 0; f <- as.formula(paste("sint7 ~", XS)); u <- C[[1]]; u <- u[complete.cases(u[, all.vars(f)]) & prop, ]
    X <- model.matrix(f, u); w <- u$calibrated_weight; y <- u$sint7; A <- crossprod(X, X * w); B <- crossprod(X, y * w); h2 <- function(A, B) { b <- tryCatch(solve(A, B), error = function(e) NULL); if (is.null(b)) NA else b["gsolo_par", 1] - b["gsolo_ami", 1] }; todo <- h2(A, B)
    sin <- function(g) vapply(split(seq_along(y), g), function(i) h2(A - crossprod(X[i, , drop = FALSE], X[i, , drop = FALSE] * w[i]), B - crossprod(X[i, , drop = FALSE], y[i] * w[i])), 0); su <- sin(u$upm); se <- sin(as.character(u$stratum))
    p <- combinar(ajustar(C, "sint7", XS, prop, nucleos = 1), k_h2, "H2"); q <- combinar(ajustar_dentro(C, "sint7", XS, "upm", prop, 1), k_h2, "H2"); stopifnot(abs(p$est - todo) < 1e-8)
    D <- C[[1]]; ok <- rownames(D) %in% rownames(u); for (v in c("solo_ami", "solo_par", "ninguno")) { x <- as.numeric(D$g == v); m <- tapply((x * D$calibrated_weight)[ok], D$upm[ok], sum) / tapply(D$calibrated_weight[ok], D$upm[ok], sum); D[[paste0("m_", v)]] <- as.numeric(m[D$upm]) }
    k <- ajustar(list(D), "sint7", paste(XS, "+ m_solo_ami + m_solo_par + m_ninguno"), prop, nucleos = 1); cw <- combinar(k, k_h2, "x"); cb <- combinar(k, c(m_solo_par = 1, m_solo_ami = -1), "x"); my <- tapply(y, u$upm, mean); ny <- table(u$upm); cero <- tapply(y == 0, u$upm, mean)
    c("Personas" = nrow(u), "Unidades primarias" = length(ny), "H2 principal, casos completos" = fmt(p$est, p$li, p$ls), "H2 dentro de la unidad primaria" = fmt(q$est, q$li, q$ls), "H2 individual, con medias del lugar" = fmt(cw$est, cw$li, cw$ls), "H2 entre lugares (medias del lugar)" = fmt(cb$est, cb$li, cb$ls),
      "H2 principal al quitar una unidad" = sprintf("%.2f a %.2f", min(su, na.rm = TRUE), max(su, na.rm = TRUE)), "H2 principal al quitar un estrato" = sprintf("%.2f a %.2f", min(se, na.rm = TRUE), max(se, na.rm = TRUE)), "Unidades o estratos sin cálculo" = sum(is.na(c(su, se))),
      "CCI de los síntomas por unidad" = sprintf("%.3f", icc(y, u$upm)), "CCI de no ver amigos" = sprintf("%.3f", icc(u$am_no, u$upm)), "CCI de no ver familiares" = sprintf("%.3f", icc(u$fa_no, u$upm)), "Media de síntomas por unidad, P5 a P95" = sprintf("%.2f a %.2f", quantile(my[ny >= 10], .05), quantile(my[ny >= 10], .95)),
      "Unidades con 60 % o más en cero síntomas" = sprintf("%d de %d", sum(cero[ny >= 10] >= .6), sum(ny >= 10))) }
  R <- sapply(1:3, una); colnames(R) <- paste("ola", 1:3); print(as.data.frame(R), right = FALSE); write.csv(data.frame(medida = rownames(R), R, check.names = FALSE), file.path(RUTAS$tablas, "ola3_posterior_lugar.csv"), row.names = FALSE)
}

if (parte == "estratos") {
  una <- function(o) { d <- if (o == 3) construir(leer_ola(3)) else readRDS(int(sprintf("ola%d.rds", o))); f <- as.formula(paste("sint7 ~", XS)); u <- completos(d)[[1]]; u <- u[complete.cases(u[, all.vars(f)]) & d$asistida %in% 0, ]
    X <- model.matrix(f, u); w <- u$calibrated_weight; y <- u$sint7; A <- crossprod(X, X * w); B <- crossprod(X, y * w); h2 <- function(A, B) { b <- solve(A, B); b["gsolo_par", 1] - b["gsolo_ami", 1] }; todo <- h2(A, B)
    r <- do.call(rbind, lapply(split(seq_along(y), as.character(u$stratum)), function(i) { v <- u[i, ]; p <- function(z) round(100 * weighted.mean(z, v$calibrated_weight)); Ai <- crossprod(X[i, , drop = FALSE], X[i, , drop = FALSE] * w[i]); Bi <- crossprod(X[i, , drop = FALSE], y[i] * w[i])
      data.frame(ola = o, estrato = v$stratum[1], personas = nrow(v), unidades = length(unique(v$upm)), pct_peso = round(100 * sum(v$calibrated_weight) / sum(w), 1), H2_sin_el = h2(A - Ai, B - Bi), sintomas = weighted.mean(v$sint7, v$calibrated_weight), pct_cero = p(v$sint7 == 0),
        pct_ambos = p(v$g == "ambos"), pct_solo_ami = p(v$g == "solo_ami"), pct_solo_par = p(v$g == "solo_par"), pct_ninguno = p(v$g == "ninguno"), pct_ingreso_raro = p(v$loging > 0 & v$loging < log1p(50)), region = as.character(v$region_f[1]), sector = v$sector[1]) })); r$cambio <- r$H2_sin_el - todo; attr(r, "todo") <- todo; r }
  R <- lapply(1:3, una); for (o in 1:3) cat("ola", o, "| H2 con todos:", round(attr(R[[o]], "todo"), 3), "| cambio al quitar un estrato, los cinco mayores:", paste(sprintf("%+.3f", R[[o]]$cambio[order(-abs(R[[o]]$cambio))][1:5]), collapse = " "), "\n")
  z <- R[[3]]; top <- z$estrato[order(-abs(z$cambio))][1:5]; options(width = 220); cat("\nLos cinco estratos que más mueven H2 en la ola 3\n"); print(z[match(top, z$estrato), ], digits = 2, row.names = FALSE); cat("\nLos mismos en la ola 2\n"); print(R[[2]][match(top, R[[2]]$estrato), ], digits = 2, row.names = FALSE)
  cat("\nEl resto de la ola 3 (mediana de los otros estratos)\n"); q <- z[!z$estrato %in% top, ]; print(round(sapply(q[c("personas", "pct_peso", "sintomas", "pct_cero", "pct_ambos", "pct_solo_ami", "pct_solo_par", "pct_ninguno", "pct_ingreso_raro")], median), 2)); write.csv(do.call(rbind, R), file.path(RUTAS$tablas, "ola3_posterior_estratos.csv"), row.names = FALSE)
}

if (parte == "captura") {
  d <- construir(leer_ola(3)); C <- completos(d); prop <- d$asistida %in% 0; raro <- !is.na(d$loging) & d$loging > 0 & d$loging < log1p(50); con <- ave(as.numeric(!is.na(d$loging)), d$upm, FUN = sum); pct <- ave(as.numeric(raro), d$upm, FUN = sum) / pmax(con, 1)
  corre <- function(que, fil) { a <- ajustar(C, "sint7", XS, prop & fil, nucleos = 1); h1 <- combinar(a, k_h1(pf_de(a)), "H1"); h2 <- combinar(a, k_h2, "H2"); w <- ajustar_dentro(C, "sint7", XS, "upm", prop & fil, 1); h3 <- combinar(w, k_h2, "H2"); data.frame(que = que, unidades_fuera = length(unique(d$upm[!fil])), personas = h2$n, H1 = fmt(h1$est, h1$li, h1$ls), H2 = fmt(h2$est, h2$li, h2$ls), H2_misma_unidad = fmt(h3$est, h3$li, h3$ls)) }
  R <- rbind(corre("Todas", rep(TRUE, nrow(d))), corre("Sin unidades con 50 % o más de ingresos raros", pct < .5), corre("Sin unidades con 20 % o más", pct < .2), corre("Sin unidades con 10 % o más", pct < .1), corre("Sin ninguna unidad con ingresos raros", pct == 0), corre("Sin las personas con ingresos raros", !raro), corre("Sin el estrato 54", d$stratum != 54), corre("Sin el estrato 35", d$stratum != 35), corre("Sin los estratos 40, 52 y 54", !d$stratum %in% c(40, 52, 54)))
  options(width = 200); print(R, row.names = FALSE, right = FALSE); u <- C[[1]]; u$raro <- raro; u$sucia <- pct >= .2; u <- u[prop & !is.na(u$sint7) & !is.na(u$g), ]
  z <- do.call(rbind, lapply(split(u, ifelse(u$sucia, "unidades con 20 % o más", "las demás")), function(v) { p <- function(x) round(100 * weighted.mean(x, v$calibrated_weight), 1); data.frame(personas = nrow(v), unidades = length(unique(v$upm)), sintomas = round(weighted.mean(v$sint7, v$calibrated_weight), 2), pct_cero = p(v$sint7 == 0), pct_ambos = p(v$g == "ambos"), pct_solo_ami = p(v$g == "solo_ami"), pct_solo_par = p(v$g == "solo_par"), pct_ninguno = p(v$g == "ninguno")) }))
  cat("\n"); print(z, right = FALSE); cat("\nSíntomas medios por grupo (ponderados)\n"); print(round(with(u, tapply(sint7 * calibrated_weight, list(ifelse(sucia, "con 20 % o más", "las demás"), g), sum) / tapply(calibrated_weight, list(ifelse(sucia, "con 20 % o más", "las demás"), g), sum)), 2)); write.csv(R, file.path(RUTAS$tablas, "ola3_posterior_captura.csv"), row.names = FALSE)
}
