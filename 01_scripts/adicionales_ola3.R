# adicionales_ola3.R: dos análisis de sensibilidad que no están en el registro. No cambian ninguna decisión registrada y se informan como no registrados.
#
# Se escribieron el 23-12-2026, después del paso «preparar» y antes de abrir los desenlaces de la ola 3, al encontrar dos errores de captura en la base.
#   X1  En la ola 3, 637 personas tienen un ingreso mensual por persona de más de 0 y menos de 50 reales (58 en la ola 1 y 19 en la 2). Los montos
#       declarados son 2, 3 o 13, así que parecen anotados en miles, en cientos o en salarios mínimos. El análisis registrado usa el ingreso como lo
#       entrega ELSI-Brazil. X1 repite H1 y H2 con esos montos como faltantes, que se imputan con el mismo modelo.
#   X2  En 85 hogares hay más entrevistados que residentes, y sus viviendas se parecen tan poco como las de dos vecinos al azar. X2 repite C5 sin ellos.
# La revisión está en 02_salidas/verificacion_independiente/ingreso_ola3.R y hogar_ola3.R.
#
#   Rscript 01_scripts/adicionales_ola3.R      después de confirmar_ola3.R confirmar, con el código cerrado
adicionales <- function(d3, n_hogar, m = 20, nucleos = 4) {
  XS <- paste("g + hijos_p +", BASE, SALUD); XA <- paste("am_no + fa_no + hijos_p +", BASE, SALUD); prop <- d3$asistida %in% 0
  x <- d3; malo <- !is.na(x$loging) & x$loging > 0 & x$loging < log1p(50); x$loging[malo] <- NA
  a <- ajustar(completar(x, imputar(x, m = m, nucleos = nucleos)), "sint7", XS, prop, nucleos = nucleos)
  ent <- table(d3$hogar)[d3$hogar]; sobra <- as.logical(ave(as.numeric(ent) > n_hogar, d3$hogar, FUN = any))
  b <- ajustar_dentro(completar(d3, imputar(d3, m = m, nucleos = nucleos)), "sint7", XA, "hogar", prop & !sobra, nucleos)
  rbind(cbind(analisis = "X1 Ingresos de menos de 50 reales como faltantes", rbind(combinar(a, k_h1(pf_de(a)), "H1"), combinar(a, k_h2, "H2")), personas_afectadas = sum(malo)),
        cbind(analisis = "X2 C5 sin hogares con más entrevistados que residentes", rbind(combinar(b, c(am_no = 1, fa_no = -1), "H2"), combinar(b, c(am_no = 1), "amigos"), combinar(b, c(fa_no = 1), "familiares")), personas_afectadas = sum(sobra)))
}
if (sys.nframe() == 0L) {
  here::i_am("01_scripts/adicionales_ola3.R"); source(here::here("01_scripts", "00_configuracion.R")); for (f in c("elsi.R", "analisis.R")) source(here("01_scripts", "funciones", f))
  if (!file.exists(file.path(RUTAS$tablas, "ola3_hipotesis.csv"))) stop("Primero se corre confirmar_ola3.R confirmar")
  HU <- strsplit(grep("^[0-9a-f]{64}  ", readLines(here("03_plan", "CODIGO_FINAL_OLA3.txt")), value = TRUE), "  ", fixed = TRUE); for (h in HU) if (!file.exists(here(h[2])) || digest::digest(file = here(h[2]), algo = "sha256") != h[1]) stop("El código cambió después de cerrarlo: ", h[2])
  crudo <- leer_ola(3); r <- adicionales(construir(crudo), crudo$n_hogar); print(r, digits = 3); write.csv(r, file.path(RUTAS$tablas, "ola3_adicionales_no_registradas.csv"), row.names = FALSE)
}
