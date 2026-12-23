# entre_unidades_tres_olas.R: separa la comparación de H2 en su parte dentro de la unidad primaria y su parte entre unidades (casos completos).
# No está en el registro. Se escribió el 23-12-2026, después de conocer los resultados, para corregir un rótulo: posteriores_ola3.R («lugar») informa
# el coeficiente de las medias de la unidad, que es la diferencia ENTRE unidades MENOS la diferencia DENTRO de la unidad (efecto de contexto).
# Aquí se suman los dos coeficientes del mismo modelo para tener la diferencia entre unidades con su intervalo.
#   Rscript 01_scripts/entre_unidades_tres_olas.R
here::i_am("01_scripts/entre_unidades_tres_olas.R"); source(here::here("01_scripts", "00_configuracion.R")); for (f in c("elsi.R", "analisis.R")) source(here("01_scripts", "funciones", f))
XS <- paste("g + hijos_p +", BASE, SALUD); f <- as.formula(paste("sint7 ~", XS))
una <- function(o) { d <- if (o == 3) construir(leer_ola(3)) else readRDS(here("02_salidas", "intermedios", sprintf("ola%d.rds", o))); D <- completos(d)[[1]]; prop <- d$asistida %in% 0; ok <- complete.cases(D[, all.vars(f)]) & prop
  for (v in c("solo_ami", "solo_par", "ninguno")) { x <- as.numeric(D$g == v); m <- tapply((x * D$calibrated_weight)[ok], D$upm[ok], sum) / tapply(D$calibrated_weight[ok], D$upm[ok], sum); D[[paste0("m_", v)]] <- as.numeric(m[D$upm]) }
  k <- ajustar(list(D), "sint7", paste(XS, "+ m_solo_ami + m_solo_par + m_ninguno"), prop, nucleos = 1); ct <- c(m_solo_par = 1, m_solo_ami = -1)
  cbind(ola = o, rbind(combinar(k, k_h2, "dentro de la unidad, con medias"), combinar(k, ct, "contexto (entre menos dentro)"), combinar(k, c(k_h2, ct), "entre unidades"))) }
R <- do.call(rbind, lapply(1:3, una)); print(R[, c("ola", "contraste", "est", "li", "ls", "p", "n")], digits = 3, row.names = FALSE); write.csv(R, file.path(RUTAS$tablas, "entre_unidades_tres_olas.csv"), row.names = FALSE)
