# confirmar_ola3.R: análisis registrado de la ola 3. No lleva número para que el orquestador no lo corra.
#
#   Rscript 01_scripts/confirmar_ola3.R preparar    exige 03_plan/REGISTRO_OSF.txt. Lee la ola 3 sin los desenlaces y comprueba nombres, códigos,
#                                                   faltantes, tamaño de los grupos, covariables frente a las olas anteriores y una imputación de
#                                                   ensayo. De los desenlaces solo dice si están y si sus códigos son los del cuestionario. Aquí se
#                                                   corrigen nombres y códigos de variables, si hace falta.
#   Rscript 01_scripts/confirmar_ola3.R confirmar   exige además 03_plan/CODIGO_FINAL_OLA3.txt, con las huellas SHA-256 del código ya cerrado y de
#                                                   la tabla de las olas 1 y 2 (las escribe huellas_codigo.sh). Se detiene si algo cambió desde
#                                                   entonces o si la confirmación ya se corrió.
here::i_am("01_scripts/confirmar_ola3.R"); source(here::here("01_scripts", "00_configuracion.R")); for (f in c("elsi.R", "analisis.R")) source(here("01_scripts", "funciones", f))
paso <- commandArgs(TRUE)[1]; if (!paso %in% c("preparar", "confirmar")) stop("Indique el paso: preparar o confirmar")
if (paso == "preparar") { d <- construir(leer_ola(3, desenlaces = FALSE)); cat("n =", nrow(d), "| asistidas =", sum(d$asistida), "\n"); print(table(d$g_p3, useNA = "ifany")); print(table(d$hijos_p, useNA = "ifany")); cat("% de faltantes\n"); print(round(100 * colMeans(is.na(d[, c("am_p", "fa_p", "hijos_p", VAR_BASE, VAR_FUN, "padres")])), 1))
  P <- c(lapply(1:2, function(o) readRDS(here("02_salidas", "intermedios", sprintf("ola%d.rds", o)))), list(d)); P <- Reduce(function(a, b) merge(a, b, by = c("variable", "nivel"), all = TRUE, sort = FALSE), lapply(1:3, function(o) setNames(perfil(P[[o]]), c("variable", "nivel", paste0("ola", o))))); cat("Covariables en las tres olas (% o media, con pesos)\n"); print(P, digits = 3); write.csv(P, file.path(RUTAS$tablas, "ola3_covariables_sin_desenlaces.csv"), row.names = FALSE)
  cat("Desenlaces, solo existencia y códigos\n"); print(revisar_desenlaces(3)); i <- imputar(d, m = 4, maxit = 2, sin_desenlaces = TRUE); cat("La imputación de ensayo corre sin los desenlaces:", length(i), "bases, faltantes restantes", sum(vapply(i, function(x) sum(is.na(x)), 0)), "\n"); quit(save = "no") }
CF <- here("03_plan", "CODIGO_FINAL_OLA3.txt"); if (!file.exists(CF)) stop("Falta 03_plan/CODIGO_FINAL_OLA3.txt. Cierre antes el código con huellas_codigo.sh")
HU <- strsplit(grep("^[0-9a-f]{64}  ", readLines(CF), value = TRUE), "  ", fixed = TRUE); if (length(HU) < 5) stop("CODIGO_FINAL_OLA3.txt no trae las huellas del código")
if (file.exists(file.path(RUTAS$tablas, "ola3_hipotesis.csv"))) stop("La confirmación ya se corrió. Sus resultados están en 02_salidas/tablas/ola3_*.csv")
if (!any(grepl("exploracion_olas_1_2.csv", vapply(HU, `[`, "", 2), fixed = TRUE))) stop("Falta la huella de la tabla de las olas 1 y 2")
for (h in HU) if (!file.exists(here(h[2])) || digest::digest(file = here(h[2]), algo = "sha256") != h[1]) stop("El código cambió después de cerrarlo: ", h[2])
cat(length(HU), "archivos coinciden con su huella\n"); d3 <- construir(leer_ola(3)); r <- confirmar(d3, read.csv(file.path(RUTAS$tablas, "exploracion_olas_1_2.csv")))
for (x in names(r)) { write.csv(r[[x]], file.path(RUTAS$tablas, paste0("ola3_", x, ".csv")), row.names = FALSE); cat("\n==", x, "\n"); print(r[[x]], digits = 3) }
write.csv(robustez_h2(completos(d3)[[1]], d3$asistida == 0, list(lim = c(1, 3), mujer = c(1, 3), inf = c(1, 3), enf3_o_mas = 1)), file.path(RUTAS$tablas, "ola3_robustez_h2.csv"), row.names = FALSE); write.csv(curva(d3), file.path(RUTAS$tablas, "ola3_curva.csv"), row.names = FALSE); write.csv(caida_hogar(d3), file.path(RUTAS$tablas, "ola3_caida_hogar.csv"), row.names = FALSE)
REG <- file.path(RUTAS$registro, format(Sys.time(), "ola3_%d-%m-%Y_%H%M%S")); dir.create(REG); registrar_sesion("confirmar_ola3.R", REG)
