# Public copy: run it from the root of the repository. Only the paths differ from the program that was used.
# posterior.R
# Calculos hechos DESPUES de comparar recalculo.csv con las tablas del proyecto (23-12-2026).
# Miden cada diferencia de lectura y sustentan las objeciones. No forman parte del recalculo ciego.
# Usa solo 5 de las 20 bases imputadas de cada ola, para tardar menos de un minuto.
# Uso: Rscript posterior.R posterior      (escribe posterior.csv en esta misma carpeta)

source("02_salidas/verificacion_independiente/recalculo.R")
stopifnot(modo == "posterior")   # con este modo recalculo.R solo define las funciones
aj <- function(q, y, expo, cov, usa) mcp(matriz(q, expo, cov, usa), ifelse(usa, q[[y]], 0), q$peso, q$estrato, q$psu, usa)
rubin <- function(Z, gl) { m <- ncol(Z); u <- mean(Z[2, ]^2); b <- var(Z[1, ]); Tt <- u + (1 + 1 / m) * b
  lam <- (1 + 1 / m) * b / Tt; v <- if (b > 0) 1 / (lam^2 / (m - 1) + 1 / ((gl + 1) / (gl + 3) * gl * (1 - lam))) else gl; c(mean(Z[1, ]), sqrt(Tt), v) }
si <- function(x) !is.na(x) & x
sd1 <- setdiff(SALUD, "dificultad"); vv <- c(EXPO, COV, SALUD); k2 <- c(no_am = 1, no_fa = -1); R <- NULL; J <- list()
for (w in 1:2) {
  o <- construir(w); oc <- derivar(construir(w, "hijos_e11")); gl <- length(unique(o$psu)) - length(unique(o$estrato))
  e11 <- as.numeric(read_dta(ruta[w], col_select = "e11")$e11)
  B <- unlist(lapply(sort(list.files(TMP, sprintf("^mi_%d_[0-9]+\\.rds$", w), full.names = TRUE))[1:2], readRDS), recursive = FALSE)[1:5]
  L <- lapply(B, function(b) { q <- o; v <- setdiff(intersect(names(b), names(o)), c("sint", "movil")); q[, v] <- b[, v]
    q$hijos[e11 == 0] <- "sin"; derivar(q) })          # lectura del proyecto: manda e11 = 0
  an <- !is.na(o$sint); us <- an & completos(oc, vv); sector <- if (w == 1) o$estrato == 4 else o$estrato >= 40; ag <- !is.na(o$agarre)
  D <- list(
    C1 = function(q) ctr(aj(q, "sint", G4, c(COV, sd1), an & si(o$dificultad == 0)), kH2),
    C2 = function(q) ctr(aj(q, "sint", G4, c(COV, SALUD), an & si(o$depre == 0)), kH2),
    C3 = function(q) ctr(aj(q, "sint", G4, c(COV, SALUD), an & si(o$tiene_amigos == 1 & o$tiene_fam == 1)), kH2),
    `C4 por UPM (municipio en los estratos 1 a 3)` = function(q) ctr(dentro(q, "sint", G4, c(COV, SALUD), an, "psu"), kH2),
    `C4 solo sectores censales` = function(q) ctr(dentro(q, "sint", G4, c(COV, SALUD), an & sector, "psu"), kH2),
    C5 = function(q) ctr(dentro(q, "sint", AD, c(COV, SALUD), an, "hogar"), k2),
    `C6 sin el indicador de dificultad` = function(q) ctr(aj(q, "agarre", G4, c(COV, sd1), ag), kH2),
    `C6 con el indicador de dificultad` = function(q) ctr(aj(q, "agarre", G4, c(COV, SALUD), ag), kH2),
    S1 = function(q) ctr(aj(q, "sint", G4, COV, an), kH2), S2 = function(q) ctr(aj(q, "sint", AD, c(COV, SALUD), an), k2),
    S15 = function(q) ctr(aj(q, "sint", G4, c(COV, SALUD, "padres"), an), kH2))
  for (k in names(D)) { z <- rubin(sapply(L, D[[k]]), gl); R <- rbind(R, fila(w, paste0("IM ", k), z[1], z[2], NA, z[3])) }
  # H1, H2 y H3 a la vez, con su covarianza, para la probabilidad de confirmarlas en secuencia
  covar <- function(q, u) { m <- aj(q, "sint", G4, c(COV, SALUD), u); p <- prop_no_fam(q, u)
    K <- sapply(list(kH1(p), kH2, kH3(p)), function(k) { v <- setNames(rep(0, length(m$b)), names(m$b)); v[names(k)] <- k; v }); list(e = drop(m$b %*% K), V = t(K) %*% m$V %*% K) }
  X <- lapply(L, covar, u = an); E <- sapply(X, `[[`, "e"); V <- Reduce(`+`, lapply(X, `[[`, "V")) / length(X) + (1 + 1 / length(X)) * cov(t(E))
  J[[w]] <- list(CC = covar(oc, us), IM = list(e = rowMeans(E), V = V))
  for (i in 1:3) R <- rbind(R, fila(w, paste0("IM H", i, " con e11 = 0 como «sin hijos»"), rowMeans(E)[i], sqrt(V[i, i]), sum(an), gl))
  # vinculo inexistente frente a vinculo poco frecuente (casos completos, modelo aditivo con tres categorias)
  tres <- function(hay, ve) factor(ifelse(hay == 0, "no_tiene", ifelse(ve == 1, "mensual", "menos")), c("mensual", "menos", "no_tiene"))
  oc$am3 <- tres(oc$tiene_amigos, oc$ve_amigos); oc$fa3 <- tres(oc$tiene_fam, oc$ve_fam); m <- aj(oc, "sint", c("am3", "fa3", "hijos"), c(COV, SALUD), us)
  q <- list(`tiene amigos y los ve menos` = c(am3menos = 1), `no tiene amigos` = c(am3no_tiene = 1), `ve menos a familiares` = c(fa3menos = 1), `no tiene familiares fuera` = c(fa3no_tiene = 1),
            `H3 con la misma codificacion en ambos lados` = c(am3menos = 1, hijosmenos = -1), `H2 entre quienes tienen el vinculo` = c(am3menos = 1, fa3menos = -1))
  for (k in names(q)) { z <- ctr(m, q[[k]]); R <- rbind(R, fila(w, paste0("CC tres categorias: ", k), z[1], z[2], m$n, gl)) }
  R <- rbind(R, fila(w, "% ponderado sin amigos entre quienes no los ven", with(oc[us & oc$no_am == 1, ], 100 * weighted.mean(tiene_amigos == 0, peso)), n = sum(us & oc$no_am == 1)),
                fila(w, "% de la muestra de sintomas en estratos donde la UPM es un municipio", 100 * mean(!sector[an]), n = sum(an)))
}
sac <- function(k) { z <- R[R$cantidad == k & R$ola %in% 1:2, ]; list(e = z$estimacion[order(z$ola)], s = z$error_estandar[order(z$ola)]) }
N <- c(9412, 9949); N3 <- 10773; zc <- qnorm(.975)
for (k in unique(R$cantidad[!is.na(R$error_estandar)])) { x <- sac(k); z <- sintesis(x$e, x$s, .3); R <- rbind(R, fila("1+2", paste0(k, ", sintesis, correlacion 0.3"), z[1], z[2])) }
for (k in c("C2", "C3", "C5")) { x <- sac(paste0("IM ", k)); s3 <- mean(x$s * sqrt(N / N3)); th <- sintesis(x$e, x$s, .3)[1]
  f <- function(v) { z <- sintesis(c(x$e, v), c(x$s, s3), .3); z[1] - zc * z[2] }
  R <- rbind(R, fila("3", paste0(k, " probabilidad (%) de apoyar en la ola 3 sola si la diferencia es 0.30"), 100 * pnorm(.30 / s3 - zc)),
             fila("3", paste0(k, " probabilidad (%) de apoyar en la ola 3 sola si es la sintesis propia"), 100 * pnorm(th / s3 - zc)),
             fila("3", paste0(k, " valor en la ola 3 desde el que la sintesis de tres olas apoya"), uniroot(f, c(-20, 50), tol = 1e-10)$root)) }
set.seed(2312); G <- matrix(rnorm(9e5), ncol = 3)
for (ba in c("CC", "IM")) { pr <- sapply(1:3, function(i) sintesis(sapply(J, function(j) j[[ba]]$e[i]), sapply(J, function(j) sqrt(j[[ba]]$V[i, i])), .3)[1]); z2 <- sapply(J, function(j) j[[ba]]$e[2] / sqrt(j[[ba]]$V[2, 2]))
  for (w in 1:2) { V3 <- J[[w]][[ba]]$V * N[w] / N3; s <- sqrt(diag(V3)); T0 <- sweep(G %*% chol(V3), 2, s, "/")
    for (f in c(1, 2 / 3)) { Z <- sweep(T0, 2, f * pr / s, "+") > zc; et <- if (f == 1) "igual a la sintesis" else "dos tercios"
      R <- rbind(R, fila(w, sprintf("%s confirmar H1 y H2 en secuencia (%%), %s", ba, et), 100 * mean(Z[, 1] & Z[, 2])))
      for (r in c(.1, .3)) { nec <- r * sum(z2) / (1 + r) + zc * sqrt(1 - 2 * r^2 / (1 + r)); R <- rbind(R, fila(w, sprintf("%s H2 pasa la prueba condicional (%%), r = %s, %s", ba, r, et), 100 * pnorm(f * pr[2] / s[2] - nec))) } } } }
rownames(R) <- NULL; write.csv(R, file.path(SAL, "posterior.csv"), row.names = FALSE, fileEncoding = "UTF-8")
options(width = 170); print(format(R[, -7], digits = 3), right = FALSE)
