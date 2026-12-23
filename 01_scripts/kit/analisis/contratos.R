# Contratos de datos y pruebas numéricas para el código de análisis (kit de Pedro).
#
# Cada función comprueba una condición que, si falla, deja resultados equivocados sin dar error, y en ese caso se
# detiene con un error de clase "contrato_roto" y un mensaje en español que dice qué falló y con qué valores.
#
# Public copy: some comments about other work were removed. The code is the same as in the registered file.
#
# Uso:
#   source("~/herramientas/kit-investigacion/analisis/contratos.R")
#   datos <- union_validada(visitas, citocinas, by = "SampleID", relacion = "one-to-one", nombre = "visitas y citocinas")
#   n_por_grupo(datos, "grupo", esperado = 1970)
#   razon <- division_segura(ganancia, base, nombre = "amplificación")
#   resultado("n_por_grupo", 1970, detalle = "tras exclusiones")
#
# Solo usa R base; union_validada() usa dplyr, que está instalado.

contrato_roto <- function(mensaje) {
  stop(structure(class = c("contrato_roto", "error", "condition"), list(message = mensaje, call = NULL)))
}

.pre <- function(nombre) if (nzchar(nombre)) paste0(nombre, ": ") else ""

.muestra <- function(x, n = 5) {
  x <- as.character(x)
  paste0(paste(utils::head(x, n), collapse = ", "), if (length(x) > n) sprintf(" y %d más", length(x) - n) else "")
}

# ---------------------------------------------------------------- tablas

columnas_unicas <- function(datos, nombre = "") {
  # Con nombres repetidos, datos[["col"]] toma la primera y un modelo puede usar la que no es sin avisar.
  rep <- unique(names(datos)[duplicated(names(datos))])
  if (length(rep)) contrato_roto(sprintf("%scolumnas repetidas: %s. Renombra antes de seguir.", .pre(nombre), .muestra(rep)))
  invisible(datos)
}

.clave <- function(datos, cols) do.call(paste, c(lapply(datos[cols], as.character), sep = "\r"))

union_validada <- function(x, y, by, tipo = c("left", "inner", "full"),
                           relacion = c("one-to-one", "many-to-one", "one-to-many", "many-to-many"),
                           min_coincidencia = 1, permitir_solapadas = FALSE, nombre = "") {
  # Une dos tablas y comprueba la unión: claves sin repetir según la relación, la proporción de filas de x que
  # encuentran pareja, que no se pierdan ni se dupliquen filas y que no haya columnas con el mismo nombre fuera de la
  # clave.
  tipo <- match.arg(tipo)
  relacion <- match.arg(relacion)
  bx <- if (is.null(names(by))) by else ifelse(nzchar(names(by)), names(by), by)
  byy <- unname(by)
  if (nrow(x) == 0 || nrow(y) == 0) {
    contrato_roto(sprintf("%suna de las tablas está vacía (x %d filas, y %d).", .pre(nombre), nrow(x), nrow(y)))
  }
  kx <- .clave(x, bx)
  ky <- .clave(y, byy)
  coinciden <- kx %in% ky
  tasa <- mean(coinciden)
  if (tasa < min_coincidencia) {
    contrato_roto(sprintf(paste0("%ssolo %d de %d filas de x (%.1f %%) encuentran pareja; se pedía al menos %.0f %%. ",
                                 "Claves sin pareja: %s. Claves de y: %s. Revisa que la clave se arme igual en las dos tablas ",
                                 "(tipo, mayúsculas, ceros a la izquierda, separadores, la columna correcta)."),
                          .pre(nombre), sum(coinciden), length(kx), 100 * tasa, 100 * min_coincidencia,
                          .muestra(gsub("\r", "|", kx[!coinciden])), .muestra(gsub("\r", "|", ky))))
  }
  solapadas <- setdiff(intersect(names(x), names(y)), c(bx, byy))
  if (length(solapadas) && !permitir_solapadas) {
    contrato_roto(sprintf(paste0("%scolumnas con el mismo nombre en las dos tablas, fuera de la clave: %s. dplyr les pondría ",
                                 ".x y .y; renómbralas antes o usa permitir_solapadas = TRUE."), .pre(nombre), .muestra(solapadas)))
  }
  unir <- switch(tipo, left = dplyr::left_join, inner = dplyr::inner_join, full = dplyr::full_join)
  res <- tryCatch(unir(x, y, by = by, relationship = relacion),
                  error = function(e) contrato_roto(sprintf("%sla unión no es %s: %s", .pre(nombre), relacion, conditionMessage(e))))
  if (nrow(res) == 0) contrato_roto(sprintf("%sla unión quedó vacía.", .pre(nombre)))
  if (tipo == "left" && relacion %in% c("one-to-one", "many-to-one") && nrow(res) != nrow(x)) {
    contrato_roto(sprintf("%sla unión tiene %d filas y x tiene %d.", .pre(nombre), nrow(res), nrow(x)))
  }
  columnas_unicas(res, nombre)
}

n_por_grupo <- function(datos, grupo, esperado = NULL, total = NULL, nombre = "") {
  # Cuenta filas por grupo y las compara con el diseño (un número para todos o un vector con nombres) y con el total.
  cuentas <- table(datos[[grupo]], useNA = "ifany")
  d <- stats::setNames(as.integer(cuentas), names(cuentas))
  if (!is.null(total) && sum(d) != total) {
    contrato_roto(sprintf("%sel total es %d y se esperaba %d (por grupo: %s).", .pre(nombre), sum(d), as.integer(total),
                          paste(names(d), d, sep = " = ", collapse = ", ")))
  }
  if (!is.null(esperado)) {
    if (!is.null(names(esperado))) {
      obtenido <- d[names(esperado)]
      obtenido[is.na(obtenido)] <- 0L
      malos <- names(esperado)[obtenido != esperado]
      sobran <- setdiff(names(d), names(esperado))
      if (length(malos) || length(sobran)) {
        contrato_roto(sprintf("%sn por grupo distinto del diseño: %s%s.", .pre(nombre),
                              paste(malos, obtenido[malos], "en vez de", esperado[malos], collapse = "; "),
                              if (length(sobran)) paste0("; grupos que no estaban en el diseño: ", .muestra(sobran)) else ""))
      }
    } else if (any(d != esperado)) {
      malos <- d[d != esperado]
      contrato_roto(sprintf("%sse esperaban %d por grupo y hay %s.", .pre(nombre), as.integer(esperado),
                            paste(names(malos), malos, sep = " = ", collapse = ", ")))
    }
  }
  invisible(d)
}

sin_faltantes <- function(datos, columnas = names(datos), max_prop = 0, nombre = "") {
  props <- vapply(columnas, function(c) mean(is.na(datos[[c]])), numeric(1))
  malas <- props[props > max_prop]
  if (length(malas)) {
    contrato_roto(sprintf("%sfaltantes por encima de %.1f %%: %s.", .pre(nombre), 100 * max_prop,
                          paste(names(malas), sprintf("%.1f %%", 100 * malas), sep = " = ", collapse = ", ")))
  }
  invisible(props)
}

en_rango <- function(x, minimo = -Inf, maximo = Inf, nombre = "") {
  fuera <- is.na(x) | x < minimo | x > maximo
  if (any(fuera)) {
    contrato_roto(sprintf("%s%d de %d valores fuera de [%s, %s]: %s.", .pre(nombre), sum(fuera), length(x), minimo, maximo,
                          .muestra(signif(x[fuera], 4))))
  }
  invisible(x)
}

# ---------------------------------------------------------------- números

division_segura <- function(num, den, escala = NULL, rel = 1e-6, nombre = "") {
  # Divide solo si el denominador está por encima del ruido numérico: |den| > rel * escala, donde la escala es la
  # magnitud típica de la cantidad (por defecto |num|).
  ref <- pmax(abs(if (is.null(escala)) num else escala), .Machine$double.xmin)
  malo <- abs(den) <= rel * ref
  if (any(malo)) {
    contrato_roto(sprintf(paste0("%sel denominador (%s) está en el ruido numérico frente a la escala de la cantidad (%s; ",
                                 "umbral relativo %g). El cociente no significa nada: repórtalo como indeterminado o cambia la medida."),
                          .pre(nombre), .muestra(signif(rep_len(den, length(malo))[malo], 3), 3), signif(max(ref), 3), rel))
  }
  num / den
}

rango_estable <- function(matriz, brecha_min = 1e3, tol = NULL, nombre = "") {
  # Rango numérico, solo si está bien definido: entre el último valor singular que cuenta y el primero que no tiene que
  # haber una brecha de al menos brecha_min.
  s <- svd(as.matrix(matriz), nu = 0, nv = 0)$d
  if (!length(s) || s[1] == 0) return(0L)
  if (is.null(tol)) tol <- max(dim(as.matrix(matriz))) * .Machine$double.eps * s[1]
  r <- sum(s > tol)
  if (r > 0 && r < length(s)) {
    brecha <- s[r] / max(s[r + 1], .Machine$double.xmin)
    if (brecha < brecha_min) {
      barrido <- vapply(c(0.01, 0.1, 1, 10, 100), function(f) sum(s > tol * f), integer(1))
      contrato_roto(sprintf(paste0("%sel rango (%d) no está bien definido: entre el valor singular %d (%.3g) y el %d (%.3g) ",
                                   "la brecha es de %.3g, y se pide %g. Rango según la tolerancia (0,01 a 100 veces): %s."),
                            .pre(nombre), r, r, s[r], r + 1, s[r + 1], brecha, brecha_min, paste(barrido, collapse = ", ")))
    }
  }
  r
}

converge <- function(f, pasos, tol_rel = 1e-3, nombre = "") {
  # Evalúa f(h) con pasos cada vez más chicos y exige que el resultado se estabilice: la última diferencia relativa no
  # pasa de tol_rel y las diferencias no crecen.
  pasos <- sort(pasos, decreasing = TRUE)
  if (length(pasos) < 3) stop("hacen falta al menos tres pasos")
  valores <- lapply(pasos, function(h) as.numeric(f(h)))
  difs <- vapply(seq_len(length(valores) - 1), function(i) max(abs(valores[[i + 1]] - valores[[i]])), numeric(1))
  relativa <- difs[length(difs)] / max(max(abs(valores[[length(valores)]])), .Machine$double.xmin)
  if (relativa > tol_rel || difs[length(difs)] > difs[length(difs) - 1]) {
    contrato_roto(sprintf("%sel resultado no converge al achicar el paso (%s): diferencias sucesivas %s, relativa final %.3g (se pide <= %g).",
                          .pre(nombre), paste(signif(pasos, 3), collapse = ", "), paste(signif(difs, 3), collapse = ", "), relativa, tol_rel))
  }
  list(valor = valores[[length(valores)]], diferencias = difs)
}

# ---------------------------------------------------------------- texto, clasificaciones y servicios

probar_patron <- function(patron, deben = character(), no_deben = character(), perl = TRUE) {
  # Prueba una expresión regular con ejemplos de los dos lados antes de usarla para filtrar o renombrar.
  no_encuentra <- deben[!grepl(patron, deben, perl = perl)]
  encuentra <- no_deben[grepl(patron, no_deben, perl = perl)]
  if (length(no_encuentra) || length(encuentra)) {
    contrato_roto(sprintf("el patrón «%s» no hace lo esperado: no encuentra %s; encuentra %s.", patron,
                          .muestra(no_encuentra), .muestra(encuentra)))
  }
  invisible(patron)
}

concordancia <- function(clasificar, referencia, minimo = 1, nombre = "") {
  # Compara una regla de clasificación con una tabla de referencia (vector con nombres: elemento = clase esperada).
  if (!length(referencia)) stop("la referencia está vacía")
  obtenido <- vapply(names(referencia), function(k) as.character(clasificar(k)), character(1))
  distintos <- names(referencia)[obtenido != referencia]
  acuerdo <- 1 - length(distintos) / length(referencia)
  if (acuerdo < minimo) {
    contrato_roto(sprintf(paste0("%sla clasificación coincide con la referencia en %.1f %% (%d de %d). Difieren (obtenido, ",
                                 "esperado): %s. Usa una tabla explícita en vez de una regla sobre el nombre."),
                          .pre(nombre), 100 * acuerdo, length(referencia) - length(distintos), length(referencia),
                          paste(sprintf("%s (%s, %s)", distintos, obtenido[distintos], referencia[distintos]), collapse = "; ")))
  }
  acuerdo
}

# ---------------------------------------------------------------- resultados con nombre

resultado <- function(nombre, valor, archivo = file.path("02_salidas", "resultados.csv"), unidad = "", detalle = "",
                      script = NA_character_) {
  # Guarda una cifra con su nombre en el archivo de resultados del proyecto (una fila por nombre; la última reemplaza
  # a la anterior). Las cifras del documento salen de aquí, con nombre explícito, y no de un print cuyo rótulo puede
  # quedar mal puesto; /qc-manuscrito compara el documento con este archivo.
  dir.create(dirname(archivo), showWarnings = FALSE, recursive = TRUE)
  filas <- if (file.exists(archivo)) utils::read.csv(archivo, colClasses = "character", encoding = "UTF-8") else
    data.frame(nombre = character(), valor = character(), unidad = character(), detalle = character(),
               script = character(), fecha = character())
  filas <- filas[filas$nombre != nombre, , drop = FALSE]
  if (is.na(script)) {
    archivo_script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
    script <- if (length(archivo_script)) basename(archivo_script[1]) else "interactivo"
  }
  nueva <- data.frame(nombre = nombre, valor = if (is.numeric(valor)) format(valor, digits = 15) else as.character(valor),
                      unidad = unidad, detalle = detalle, script = script, fecha = format(Sys.time(), "%d-%m-%Y %H:%M"))
  filas <- rbind(filas, nueva)
  filas <- filas[order(filas$nombre), , drop = FALSE]
  utils::write.csv(filas, archivo, row.names = FALSE, fileEncoding = "UTF-8")
  invisible(valor)
}
