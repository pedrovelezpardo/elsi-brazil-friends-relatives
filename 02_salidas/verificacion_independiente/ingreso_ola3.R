# ingreso_ola3.R: revisa los valores bajos del ingreso del hogar en la ola 3 antes de abrir los desenlaces.
# Lee solo variables de ingreso, vivienda y sociodemográficas. Ningún desenlace llega a la memoria. Solo imprime conteos.
# Uso, desde la raíz del proyecto:  Rscript 02_salidas/verificacion_independiente/ingreso_ola3.R
here::i_am("02_salidas/verificacion_independiente/ingreso_ola3.R"); source(here::here("01_scripts", "00_configuracion.R")); source(here("01_scripts", "funciones", "elsi.R"))
e <- lapply(1:3, function(o) { x <- read_dta(ruta_ola(o), n_max = 0); setNames(vapply(x, function(v) { l <- attr(v, "label"); if (is.null(l)) "" else l }, ""), tolower(names(x))) })
cat("Variables con «income», «salary», «pension» o «R$» en la etiqueta\n"); for (o in 1:3) { k <- grepl("income|salary|pension|retire|r\\$|wage|earn|benefit", e[[o]], ignore.case = TRUE); cat("\n== ola", o, ":", sum(k), "\n"); print(data.frame(nombre = names(e[[o]])[k], etiqueta = substr(e[[o]][k], 1, 95)), row.names = FALSE, right = FALSE) }
D <- lapply(1:3, function(o) leer_ola(o, desenlaces = FALSE)); tot <- c("house_income", "house_income", "rendadom")
for (o in 1:3) { d <- D[[o]]; v <- intersect(c(tot[o], "house_income", "income_household", "household_income"), names(d)); cat("\n== ola", o, "| total del hogar:", paste(v, collapse = ", "), "\n"); pc <- d$house_income_pc
  cat("Por persona, valores de menos de 50 y cuántas veces salen (los 25 más frecuentes)\n"); k <- sort(table(round(pc[pc < 50 & !is.na(pc)], 3)), decreasing = TRUE); print(head(k, 25)); cat("personas con menos de 50:", sum(pc < 50, na.rm = TRUE), "| entre 0 y 50 sin contar el cero:", sum(pc > 0 & pc < 50, na.rm = TRUE), "\n")
  if (length(v)) { x <- d[[v[1]]]; cat("Total del hogar, valores de menos de 100 y cuántas veces salen\n"); print(head(sort(table(x[x < 100 & !is.na(x)]), decreasing = TRUE), 25)); cat("total entre residentes = por persona (%):", round(100 * mean(abs(x / d$n_hogar - pc) < .01 * pmax(1, pc), na.rm = TRUE), 1), "| vacíos del total:", sum(is.na(x)), "\n") } }

# --- De dónde salen los totales bajos de la ola 3 -------------------------------------------------------
# d28_1 es el total que declara el hogar y d28, el tramo de ingreso que se pregunta cuando no se sabe el total. d1 a d23 son las fuentes de cada residente.
cat("\n\n########## Origen de los totales bajos en la ola 3\n"); d <- D[[3]]; x <- d$rendadom; bajo <- !is.na(x) & x > 0 & d$house_income_pc < 50; cero <- x %in% 0; normal <- !is.na(x) & !bajo & !cero; g <- ifelse(is.na(x), "vacío", ifelse(cero, "cero", ifelse(bajo, "bajo", "normal")))
cat("Grupos de personas\n"); print(table(g)); cat("\nEtiquetas completas\n"); for (v in c("d1", "d2", "d4", "d5", "d8", "d16", "d17", "d22", "d23", "d28_1", "d28", "d29")) cat(v, "=", e[[3]][v], "\n")
cat("\nd28_1 y d28, vacíos por grupo (%)\n"); print(round(100 * sapply(split(d[, c("d28_1", "d28")], g), function(z) colMeans(is.na(z))), 1))
cat("\nCoincide el total con d28_1, por grupo (%)\n"); print(round(100 * tapply(abs(x - d$d28_1) < .01, g, mean, na.rm = TRUE), 1)); cat("\nCoincide el total con d28 (el código del tramo), por grupo (%)\n"); print(round(100 * tapply(x == d$d28, g, mean, na.rm = TRUE), 1))
cat("\nCódigos de d28 en las olas 2 y 3\n"); for (o in 2:3) { cat("ola", o, "\n"); print(table(D[[o]]$d28, useNA = "always")) }
cat("\nValores de d28_1 en los totales bajos (los 20 más frecuentes)\n"); print(head(sort(table(d$d28_1[bajo], useNA = "always"), decreasing = TRUE), 20))
cat("\nQué declaran esos hogares en la pregunta cualitativa d29, por grupo (% de cada código)\n"); print(round(100 * prop.table(table(g, d$d29), 1), 1))
cat("\nCon ingresos por salario (d1) o por jubilación (d4), por grupo (%)\n"); print(round(100 * sapply(split(d[, c("d1", "d4")], g), function(z) colMeans(z == 1, na.rm = TRUE)), 1))
cat("\nMedianas de los montos individuales declarados, por grupo\n"); print(sapply(split(d[, c("d2", "d5", "d8", "d17", "d23")], g), function(z) vapply(z, function(y) median(y[y > 0 & !y %in% c(8, 9, 88, 99, 888, 999, 8888, 9999, 88888, 99999, 888888, 999999)], na.rm = TRUE), 0)))
cat("\nCómo se reparten los totales bajos por estado de los municipios (estratos con más y menos casos)\n"); k <- sort(tapply(bajo, d$stratum, mean), decreasing = TRUE); print(round(100 * head(k, 8), 1)); print(round(100 * tail(k, 8), 1)); cat("región:\n"); print(round(100 * tapply(bajo, d$region, mean), 1))
cat("\nEducación superior o media (%), por grupo\n"); print(round(100 * tapply(d$e22 %in% 10:18, g, mean), 1))

# --- Dónde poner el corte -------------------------------------------------------------------------------
cat("\n\n########## Personas por tramo del ingreso por persona, en las tres olas\n"); cortes <- c(0, 10, 20, 30, 40, 50, 60, 80, 100, 150, 200, 300); k <- sapply(D, function(d) table(cut(d$house_income_pc, cortes))); colnames(k) <- paste0("ola", 1:3); print(k)
