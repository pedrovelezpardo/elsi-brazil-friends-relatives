# residentes_tres_olas.R: cuántas personas figuran viviendo solas en cada ola y cuántas de ellas dicen tener pareja.
#
# Descriptivo escrito el 23-12-2026, después de la confirmación y no registrado. Comprueba si la lista de residentes incompleta que se vio en la
# ola 2 aparece también en la 3. Solo imprime agregados.
here::i_am("01_scripts/residentes_tres_olas.R"); source(here::here("01_scripts", "00_configuracion.R")); for (f in c("elsi.R", "analisis.R")) source(here("01_scripts", "funciones", f))
una <- function(o) { d <- construir(leer_ola(o)); d$pareja <- as.numeric(d$civil == "en_pareja"); s <- diseno(d); S <- s$variables
  p <- function(f, S) sin_aviso_upm(100 * coef(svymean(f, S, na.rm = TRUE))[[1]])
  data.frame(ola = o, n = nrow(d), solo_n = sum(d$solo == 1, na.rm = TRUE), solo_pct = p(~solo, s), solo_con_pareja_n = sum(d$solo == 1 & d$pareja == 1, na.rm = TRUE),
    solo_con_pareja_pct = p(~pareja, subset(s, solo == 1)), solo_60 = p(~solo, subset(s, edad >= 60)), solo_65 = p(~solo, subset(s, edad >= 65)), pareja_pct = p(~pareja, s)) }
T <- do.call(rbind, mclapply(1:3, una, mc.cores = 3)); write.csv(T, file.path(RUTAS$tablas, "residentes_tres_olas.csv"), row.names = FALSE); print(T, digits = 3)
