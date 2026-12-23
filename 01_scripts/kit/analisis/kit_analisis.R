# kit_analisis.R: funciones comunes para los análisis de Pedro (kit de investigación).
#
# Uso en cualquier proyecto (la plantilla 01_scripts/00_configuracion.R ya lo hace):
#   source("~/herramientas/kit-investigacion/analisis/kit_analisis.R")
#
# Contenido:
#   normalidad()        regla documentada para decidir entre media (DE) y mediana [P25, P75]
#   describir()         descriptivos de varias variables con esa regla y su registro de decisiones
#   graficos_qq()       gráficos Q-Q de varias variables en una figura, para mirar la normalidad
#   comparar()          prueba bivariada elegida por tipo de variable y supuestos, con tamaño de
#                       efecto e IC 95 %; forzar = "parametrica" o "no_parametrica" cambia la elección
#   comparar_varios()   varias comparaciones a la vez, con la corrección de Holm
#   tabla1()            tabla descriptiva de la muestra (gtsummary) a Word
#   reportar_modelo()   coeficientes con IC 95 % y diagnóstico de cualquier modelo que lea el
#                       paquete parameters (lineales, logísticos, de conteo, mixtos, aditivos...)
#   tabla_modelos()     varios modelos lado a lado (crudo y ajustado, por ejemplo) a Word
#   tabla_word()        cualquier data.frame a una tabla de Word en estilo APA 7
#   documento_resultados()  tablas y figuras en un solo Word: suplementario o copia de lectura
#   base_consolidada()  base del análisis en Excel, ordenada por ID, con su diccionario
#   registrar_sesion()  versiones de R, de los paquetes y del kit con que se corrió un script
#   congelar_kit()      copia del kit dentro del proyecto, para publicar el código o enviarlo
# y, desde figuras/figuras_kit.R: KIT, tema_kit(), escala_kit_color(), etiquetas_directas() y
# guardar_figura().
#
# Valores por defecto que Pedro aprobó el 09-11-2026
# (docs/auditoria_analisis/propuesta_analisis_08-11-2026.md): tamaño de efecto con IC 95 % en toda
# comparación, corrección de Holm para comparaciones múltiples, dos decimales para estadísticos,
# valores p con tres (p < 0,001 por debajo) y tablas en estilo APA 7. Son un piso de calidad y no
# una orden: cada decisión automática se puede cambiar, y el registro dice quién la tomó y por qué.
# El idioma de tablas y figuras sale de options(kit.idioma = getOption("kit.idioma", "es")); con "en" van en inglés.
#
# Cada función que decide algo devuelve también un «registro»: qué exige el método, cómo se
# verificó, qué resultó y qué se decidió, como pide el CLAUDE.md. Las tablas de Word usan solo los
# estilos de plantillas/word/referencia_kit.docx, sin formato directo.

.kit_dir <- local({
  # Carpeta del kit: la de este archivo, sea el kit central o la copia congelada de un proyecto.
  d <- NULL
  for (i in rev(seq_len(sys.nframe()))) {
    f <- sys.frame(i)$ofile
    if (!is.null(f)) { d <- dirname(dirname(normalizePath(f))); break }
  }
  if (is.null(d)) d <- path.expand(Sys.getenv("KIT_INVESTIGACION", "~/herramientas/kit-investigacion"))
  d
})
source(file.path(.kit_dir, "figuras", "figuras_kit.R"))
.REFERENCIA_DOCX <- file.path(.kit_dir, "plantillas", "word", "referencia_kit.docx")

suppressPackageStartupMessages({
  for (.p in c("effectsize", "gtsummary", "officer", "performance", "parameters", "car", "rstatix", "writexl")) {
    if (!requireNamespace(.p, quietly = TRUE)) stop("Falta el paquete ", .p, ". Ver entorno/instalar_librerias.sh.")
  }
})

# ------------------------------------------------------------------ formato de números

.dec <- function(idioma) if (identical(idioma, "en")) "." else ","

fmt_num <- function(x, d = 2, idioma = getOption("kit.idioma", "es")) {
  ifelse(is.na(x), "", formatC(round(x, d), format = "f", digits = d, decimal.mark = .dec(idioma)))
}

fmt_p <- function(p, idioma = getOption("kit.idioma", "es")) {
  # APA 7: tres decimales; por debajo de 0,001 se escribe < 0,001. En inglés sin el cero inicial.
  vapply(p, function(v) {
    if (is.na(v)) return("")
    s <- if (v < 0.001) paste0("< ", fmt_num(0.001, 3, idioma)) else fmt_num(v, 3, idioma)
    if (identical(idioma, "en")) s <- sub("^(< )?0\\.", "\\1.", s)
    s
  }, character(1))
}

p_texto <- function(p, idioma = getOption("kit.idioma", "es")) {
  # «p = 0,012» o «p < 0,001», listo para el texto.
  f <- fmt_p(p, idioma)
  ifelse(substr(f, 1, 1) == "<", paste0("p ", f), paste0("p = ", f))
}

fmt_ic <- function(bajo, alto, d = 2, idioma = getOption("kit.idioma", "es")) {
  paste0("[", fmt_num(bajo, d, idioma), if (identical(idioma, "en")) ", " else "; ", fmt_num(alto, d, idioma), "]")
}

# ------------------------------------------------------------------ normalidad

.forma <- function(x) {
  # Asimetría y curtosis en exceso con las fórmulas de SPSS y SAS (tipo 2), y sus errores estándar.
  n <- length(x); d <- x - mean(x)
  m2 <- mean(d^2); m3 <- mean(d^3); m4 <- mean(d^4)
  g1 <- m3 / m2^1.5; g2 <- m4 / m2^2 - 3
  G1 <- sqrt(n * (n - 1)) / (n - 2) * g1
  G2 <- ((n + 1) * g2 + 6) * (n - 1) / ((n - 2) * (n - 3))
  se1 <- sqrt(6 * n * (n - 1) / ((n - 2) * (n + 1) * (n + 3)))
  se2 <- 2 * se1 * sqrt((n^2 - 1) / ((n - 3) * (n + 5)))
  list(asimetria = G1, curtosis = G2, z_asimetria = G1 / se1, z_curtosis = G2 / se2)
}

normalidad <- function(x, nombre = NULL) {
  # Regla según el tamaño de muestra, de Kim (2013), Restor Dent Endod 38(1):52,
  # doi:10.5395/rde.2013.38.1.52 (comprobado en el texto, guardado en analisis/fuentes/):
  #   n < 50:        |z| de asimetría y de curtosis < 1,96;
  #   50 <= n < 300: |z| < 3,29;
  #   n >= 300:      |asimetría| < 2 y curtosis (sin restar 3) < 7, es decir, curtosis en exceso < 4.
  # Criterio añadido del kit: con n < 50 se exige además Shapiro-Wilk p >= 0,05. Shapiro-Wilk se
  # informa siempre (hasta n = 5000) como apoyo. Un p > 0,05 no demuestra normalidad; por eso en
  # muestras medianas y grandes manda la forma de la distribución.
  if (is.null(nombre)) nombre <- deparse(substitute(x))
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 8) {
    return(data.frame(variable = nombre, n = n, asimetria = NA, curtosis = NA, z_asimetria = NA,
                      z_curtosis = NA, shapiro_p = NA, criterio = "n < 8: no se puede evaluar",
                      normal = FALSE, decision = "mediana [P25, P75]", stringsAsFactors = FALSE))
  }
  f <- .forma(x)
  sw <- if (n <= 5000 && stats::sd(x) > 0) stats::shapiro.test(x)$p.value else NA_real_
  if (n < 50) {
    criterio <- "n < 50: |z| < 1,96 y Shapiro-Wilk p >= 0,05"
    normal <- abs(f$z_asimetria) < 1.96 && abs(f$z_curtosis) < 1.96 && (is.na(sw) || sw >= 0.05)
  } else if (n < 300) {
    criterio <- "50 <= n < 300: |z| < 3,29"
    normal <- abs(f$z_asimetria) < 3.29 && abs(f$z_curtosis) < 3.29
  } else {
    criterio <- "n >= 300: |asimetría| < 2 y curtosis (sin restar 3) < 7"
    normal <- abs(f$asimetria) < 2 && (f$curtosis + 3) < 7
  }
  data.frame(variable = nombre, n = n, asimetria = f$asimetria, curtosis = f$curtosis,
             z_asimetria = f$z_asimetria, z_curtosis = f$z_curtosis, shapiro_p = sw,
             criterio = criterio, normal = isTRUE(normal),
             decision = if (isTRUE(normal)) "media (DE)" else "mediana [P25, P75]",
             stringsAsFactors = FALSE)
}

.es_numerica <- function(x) is.numeric(x) && length(unique(stats::na.omit(x))) > 5

describir <- function(datos, variables = names(datos), idioma = getOption("kit.idioma", "es")) {
  # Devuelve list(tabla, registro). Numéricas: media (DE) o mediana [P25, P75] según normalidad().
  # Categóricas: n (%) por nivel. Siempre informa los faltantes.
  filas <- list(); registro <- list()
  for (v in variables) {
    x <- datos[[v]]
    faltan <- sum(is.na(x))
    if (.es_numerica(x)) {
      nr <- normalidad(x, v)
      registro[[v]] <- nr
      xv <- x[is.finite(x)]
      valor <- if (nr$normal) paste0(fmt_num(mean(xv), 2, idioma), " (", fmt_num(stats::sd(xv), 2, idioma), ")")
               else paste0(fmt_num(stats::median(xv), 2, idioma), " ", fmt_ic(stats::quantile(xv, .25), stats::quantile(xv, .75), 2, idioma))
      filas[[length(filas) + 1]] <- data.frame(variable = v, nivel = "", estadistico = nr$decision,
                                               valor = valor, n = nr$n, faltantes = faltan, stringsAsFactors = FALSE)
    } else {
      tab <- table(x, useNA = "no")
      for (nivel in names(tab)) {
        filas[[length(filas) + 1]] <- data.frame(variable = v, nivel = nivel, estadistico = "n (%)",
          valor = paste0(tab[[nivel]], " (", fmt_num(100 * tab[[nivel]] / sum(tab), 1, idioma), ")"),
          n = sum(tab), faltantes = faltan, stringsAsFactors = FALSE)
      }
    }
  }
  list(tabla = do.call(rbind, filas), registro = if (length(registro)) do.call(rbind, registro) else NULL)
}

graficos_qq <- function(datos, variables, nombre = "qq_normalidad", carpeta = getOption("kit.figuras", "02_salidas/figuras")) {
  largos <- do.call(rbind, lapply(variables, function(v) {
    x <- datos[[v]][is.finite(datos[[v]])]
    data.frame(variable = v, valor = (x - mean(x)) / stats::sd(x))
  }))
  g <- ggplot(largos, aes(sample = valor)) + stat_qq(size = 0.6, colour = KIT$azul) +
    stat_qq_line(colour = KIT$verde) + facet_wrap(~ variable) +
    labs(x = "Cuantiles teóricos", y = "Cuantiles observados (z)") + tema_kit()
  guardar_figura(g, nombre, carpeta, ancho = "dos")
}

# ------------------------------------------------------------------ comparaciones bivariadas

.efecto <- function(nombre, objeto) {
  df <- as.data.frame(objeto)
  col <- setdiff(names(df), c("CI", "CI_low", "CI_high", "Parameter", "Group"))[1]
  list(nombre = nombre, valor = df[[col]][1], bajo = df$CI_low[1], alto = df$CI_high[1])
}

.ic_spearman <- function(r, n) {
  # Bonett y Wright (2000), Psychometrika 65(1):23-28, doi:10.1007/BF02294183: error estándar de
  # la z de Fisher para la rho de Spearman.
  z <- atanh(r); se <- sqrt((1 + r^2 / 2) / (n - 3))
  tanh(z + c(-1, 1) * stats::qnorm(0.975) * se)
}

comparar <- function(datos, y, grupo = NULL, x = NULL, id = NULL, forzar = NULL, idioma = getOption("kit.idioma", "es")) {
  # Una comparación bivariada. Casos:
  #   y numérica y grupo de 2 niveles: t de Welch con g de Hedges, o Mann-Whitney con r biserial.
  #   y numérica y grupo de 3 o más: ANOVA (o de Welch si las varianzas difieren) con omega cuadrado,
  #     o Kruskal-Wallis con épsilon cuadrado; con su prueba post hoc.
  #   y numérica medida dos veces (grupo = momento, id = sujeto): t pareada con d_z, o Wilcoxon de
  #     rangos con signo con r biserial.
  #   y categórica y grupo categórico: chi cuadrado sin corrección o exacta de Fisher, con V de
  #     Cramér (y razón de momios en tablas de 2 x 2).
  #   y y x numéricas: Pearson o Spearman, con su IC 95 %.
  # forzar = "parametrica" o "no_parametrica" reemplaza lo que dice la regla de normalidad, por
  # ejemplo para un análisis de sensibilidad o por un criterio del analista; el registro lo anota.
  # Devuelve list(resultado = data.frame de una fila, registro = texto, post_hoc = data.frame o NULL).
  if (!is.null(forzar)) forzar <- match.arg(forzar, c("parametrica", "no_parametrica"))
  reg <- character(); post <- NULL; forzada <- !is.null(forzar)
  decidir <- function(regla) {
    if (!forzada) return(regla)
    elegida <- forzar == "parametrica"
    reg <<- c(reg, sprintf("Decisión del analista: versión %s (forzar = «%s»); la regla del kit indicaba la %s.",
                           if (elegida) "paramétrica" else "no paramétrica", forzar, if (regla) "paramétrica" else "no paramétrica"))
    elegida
  }
  motivo <- function(texto) if (!forzada) reg <<- c(reg, texto)
  if (!is.null(x)) {
    d <- stats::na.omit(datos[, c(y, x)])
    ny <- normalidad(d[[y]], y); nx <- normalidad(d[[x]], x)
    reg <- c(reg, sprintf("Normalidad de %s: %s; de %s: %s (%s).", y, ny$decision, x, nx$decision, ny$criterio))
    if (decidir(ny$normal && nx$normal)) {
      ct <- stats::cor.test(d[[y]], d[[x]], method = "pearson")
      ef <- list(nombre = "r de Pearson", valor = unname(ct$estimate), bajo = ct$conf.int[1], alto = ct$conf.int[2])
      prueba <- "Correlación de Pearson"; est <- sprintf("t(%d) = %s", ct$parameter, fmt_num(ct$statistic, 2, idioma))
    } else {
      ct <- suppressWarnings(stats::cor.test(d[[y]], d[[x]], method = "spearman", exact = FALSE))
      ic <- .ic_spearman(unname(ct$estimate), nrow(d))
      ef <- list(nombre = "rho de Spearman", valor = unname(ct$estimate), bajo = ic[1], alto = ic[2])
      prueba <- "Correlación de Spearman"; est <- sprintf("S = %s", fmt_num(ct$statistic, 0, idioma))
    }
    motivo(sprintf("Se eligió %s porque %s.", prueba,
                   if (prueba == "Correlación de Pearson") "las dos variables cumplen la regla de normalidad"
                   else "al menos una variable no la cumple"))
    p <- ct$p.value; n <- nrow(d)
  } else if (!is.null(id)) {
    d <- datos[!is.na(datos[[y]]) & !is.na(datos[[grupo]]) & !is.na(datos[[id]]), c(id, grupo, y)]
    niveles <- levels(factor(d[[grupo]]))
    if (length(niveles) != 2) stop("La comparación pareada necesita exactamente dos momentos en «", grupo, "».")
    ancho <- stats::reshape(d, idvar = id, timevar = grupo, direction = "wide")
    a <- ancho[[paste0(y, ".", niveles[1])]]; b <- ancho[[paste0(y, ".", niveles[2])]]
    completos <- stats::complete.cases(a, b); a <- a[completos]; b <- b[completos]
    nd <- normalidad(b - a, paste0("diferencia ", niveles[2], " - ", niveles[1]))
    reg <- c(reg, sprintf("Normalidad de las diferencias: %s (%s).", nd$decision, nd$criterio))
    if (decidir(nd$normal)) {
      tt <- stats::t.test(b, a, paired = TRUE)
      dz <- mean(b - a) / stats::sd(b - a)
      ic <- dz + c(-1, 1) * stats::qnorm(0.975) * sqrt(1 / length(a) + dz^2 / (2 * length(a)))
      ef <- list(nombre = "d_z", valor = dz, bajo = ic[1], alto = ic[2])
      prueba <- "t pareada"; est <- sprintf("t(%d) = %s", tt$parameter, fmt_num(tt$statistic, 2, idioma)); p <- tt$p.value
    } else {
      wt <- suppressWarnings(stats::wilcox.test(b, a, paired = TRUE, exact = FALSE))
      ef <- .efecto("r biserial de rangos", effectsize::rank_biserial(b, a, paired = TRUE, verbose = FALSE))
      prueba <- "Wilcoxon de rangos con signo"; est <- sprintf("V = %s", fmt_num(wt$statistic, 0, idioma)); p <- wt$p.value
    }
    n <- length(a)
    motivo(sprintf("Se eligió la %s porque las diferencias %s la regla de normalidad.", prueba,
                   if (nd$normal) "cumplen" else "no cumplen"))
  } else if (.es_numerica(datos[[y]])) {
    d <- stats::na.omit(datos[, c(y, grupo)])
    d[[grupo]] <- droplevels(factor(d[[grupo]]))
    niveles <- levels(d[[grupo]]); k <- length(niveles)
    nor <- lapply(niveles, function(l) normalidad(d[[y]][d[[grupo]] == l], paste0(y, " en ", l)))
    reg <- c(reg, paste0("Normalidad por grupo: ", paste(vapply(nor, function(r) paste0(r$variable, " = ", r$decision), ""), collapse = "; "),
                         " (", nor[[1]]$criterio, ")."))
    todos <- decidir(all(vapply(nor, function(r) r$normal, logical(1))))
    f <- stats::as.formula(paste0("`", y, "` ~ `", grupo, "`"))
    if (k == 2 && todos) {
      tt <- stats::t.test(f, data = d, var.equal = FALSE)
      ef <- .efecto("g de Hedges", effectsize::hedges_g(f, data = d, pooled_sd = FALSE, verbose = FALSE))
      prueba <- "t de Welch"; est <- sprintf("t(%s) = %s", fmt_num(tt$parameter, 2, idioma), fmt_num(tt$statistic, 2, idioma)); p <- tt$p.value
      motivo("Se eligió la t de Welch porque los dos grupos cumplen la regla de normalidad; no supone varianzas iguales.")
    } else if (k == 2) {
      wt <- suppressWarnings(stats::wilcox.test(f, data = d, exact = FALSE))
      ef <- .efecto("r biserial de rangos", effectsize::rank_biserial(f, data = d, verbose = FALSE))
      prueba <- "Mann-Whitney"; est <- sprintf("W = %s", fmt_num(wt$statistic, 0, idioma)); p <- wt$p.value
      motivo("Se eligió Mann-Whitney porque al menos un grupo no cumple la regla de normalidad.")
    } else if (todos) {
      lev <- car::leveneTest(f, data = d, center = stats::median)
      p_lev <- lev[["Pr(>F)"]][1]
      reg <- c(reg, sprintf("Homogeneidad de varianzas (Brown-Forsythe): p = %s.", fmt_p(p_lev, idioma)))
      if (p_lev >= 0.05) {
        modelo <- stats::aov(f, data = d)
        s <- summary(modelo)[[1]]
        ef <- .efecto("omega cuadrado", effectsize::omega_squared(modelo, partial = FALSE, alternative = "two.sided", verbose = FALSE))
        prueba <- "ANOVA"; est <- sprintf("F(%d, %d) = %s", s$Df[1], s$Df[2], fmt_num(s$`F value`[1], 2, idioma)); p <- s$`Pr(>F)`[1]
        th <- stats::TukeyHSD(modelo)[[1]]
        post <- data.frame(comparacion = rownames(th), diferencia = th[, "diff"], bajo = th[, "lwr"], alto = th[, "upr"],
                           p_ajustado = th[, "p adj"], metodo = "Tukey", row.names = NULL)
        reg <- c(reg, if (!forzada) "Se eligió el ANOVA porque todos los grupos cumplen la normalidad y las varianzas no difieren; post hoc de Tukey."
                      else "Las varianzas no difieren: ANOVA con post hoc de Tukey.")
      } else {
        ow <- stats::oneway.test(f, data = d, var.equal = FALSE)
        ef <- .efecto("omega cuadrado", effectsize::omega_squared(ow, alternative = "two.sided", verbose = FALSE))
        prueba <- "ANOVA de Welch"; est <- sprintf("F(%s, %s) = %s", fmt_num(ow$parameter[1], 0, idioma), fmt_num(ow$parameter[2], 2, idioma),
                                                     fmt_num(ow$statistic, 2, idioma)); p <- ow$p.value
        gh <- rstatix::games_howell_test(d, f)
        post <- data.frame(comparacion = paste(gh$group2, gh$group1, sep = "-"), diferencia = gh$estimate, bajo = gh$conf.low,
                           alto = gh$conf.high, p_ajustado = gh$p.adj, metodo = "Games-Howell")
        reg <- c(reg, "Se eligió el ANOVA de Welch porque las varianzas difieren; post hoc de Games-Howell.")
      }
    } else {
      kw <- stats::kruskal.test(f, data = d)
      ef <- .efecto("épsilon cuadrado", effectsize::rank_epsilon_squared(f, data = d, alternative = "two.sided", verbose = FALSE))
      prueba <- "Kruskal-Wallis"; est <- sprintf("H(%d) = %s", kw$parameter, fmt_num(kw$statistic, 2, idioma)); p <- kw$p.value
      dn <- rstatix::dunn_test(d, f, p.adjust.method = "holm")
      post <- data.frame(comparacion = paste(dn$group2, dn$group1, sep = "-"), diferencia = NA, bajo = NA, alto = NA,
                         p_ajustado = dn$p.adj, metodo = "Dunn con Holm")
      reg <- c(reg, if (!forzada) "Se eligió Kruskal-Wallis porque al menos un grupo no cumple la normalidad; post hoc de Dunn con Holm."
                    else "Post hoc de Dunn con Holm.")
    }
    n <- nrow(d)
  } else {
    d <- stats::na.omit(datos[, c(y, grupo)])
    tab <- table(d[[grupo]], d[[y]])
    if (forzada) {
      reg <- c(reg, "forzar no aplica a dos variables categóricas: se siguió la regla de Cochran.")
      forzada <- FALSE
    }
    esperados <- suppressWarnings(stats::chisq.test(tab, correct = FALSE)$expected)
    pocos <- mean(esperados < 5); alguno_menor1 <- any(esperados < 1)
    reg <- c(reg, sprintf("Frecuencias esperadas: %s %% de las celdas por debajo de 5; mínima %s.",
                          fmt_num(100 * pocos, 0, idioma), fmt_num(min(esperados), 2, idioma)))
    if (pocos > 0.2 || alguno_menor1) {
      ft <- tryCatch(stats::fisher.test(tab), error = function(e) {
        set.seed(20261109); stats::fisher.test(tab, simulate.p.value = TRUE, B = 1e5)
      })
      prueba <- "Exacta de Fisher"; est <- ""; p <- ft$p.value
      reg <- c(reg, "Se eligió la exacta de Fisher porque más del 20 % de las celdas espera menos de 5 casos o alguna menos de 1 (regla de Cochran).")
    } else {
      ch <- stats::chisq.test(tab, correct = FALSE)
      prueba <- "Chi cuadrado"; est <- sprintf("X2(%d) = %s", ch$parameter, fmt_num(ch$statistic, 2, idioma)); p <- ch$p.value
      reg <- c(reg, "Se eligió chi cuadrado sin corrección porque las frecuencias esperadas cumplen la regla de Cochran.")
    }
    ef <- .efecto("V de Cramér", effectsize::cramers_v(tab, adjust = FALSE, alternative = "two.sided", verbose = FALSE))
    if (all(dim(tab) == 2)) {
      or <- .efecto("razón de momios", effectsize::oddsratio(tab, verbose = FALSE))
      reg <- c(reg, sprintf("Razón de momios: %s %s.", fmt_num(or$valor, 2, idioma), fmt_ic(or$bajo, or$alto, 2, idioma)))
    }
    n <- sum(tab)
  }
  resultado <- data.frame(variable = y, frente_a = if (!is.null(x)) x else grupo, n = n, prueba = prueba,
                          estadistico = est, p = p, efecto = ef$nombre, valor_efecto = ef$valor,
                          ic_bajo = ef$bajo, ic_alto = ef$alto,
                          eleccion = if (forzada) paste("forzada:", forzar) else "regla del kit", stringsAsFactors = FALSE)
  list(resultado = resultado, registro = paste(reg, collapse = " "), post_hoc = post)
}

comparar_varios <- function(datos, variables, grupo, forzar = NULL, idioma = getOption("kit.idioma", "es")) {
  # Compara cada variable con el grupo y corrige los valores p con Holm. El p ajustado es el principal.
  res <- lapply(variables, function(v) comparar(datos, v, grupo, forzar = forzar, idioma = idioma))
  tabla <- do.call(rbind, lapply(res, `[[`, "resultado"))
  tabla$p_holm <- stats::p.adjust(tabla$p, method = "holm")
  tabla$informe <- paste0(tabla$prueba, ": ", tabla$estadistico, ifelse(tabla$estadistico == "", "", ", "),
                          sub("^p", "p (Holm)", p_texto(tabla$p_holm, idioma)), "; ", tabla$efecto, " = ",
                          fmt_num(tabla$valor_efecto, 2, idioma), " ", fmt_ic(tabla$ic_bajo, tabla$ic_alto, 2, idioma))
  list(tabla = tabla, registros = stats::setNames(lapply(res, `[[`, "registro"), variables),
       post_hoc = stats::setNames(lapply(res, `[[`, "post_hoc"), variables))
}

# ------------------------------------------------------------------ tablas de Word
#
# Las tablas se escriben en WordprocessingML con los estilos de plantillas/word/referencia_kit.docx:
# el estilo de tabla «Table» (APA 7: línea arriba, bajo los encabezados y al final) y los párrafos
# «Kit número», «Kit título», «Kit nota» y «Kit celda». Ningún texto lleva formato directo, así que
# cambiar un estilo en Word cambia todas las tablas a la vez.

.W <- 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"'

.xml_texto <- function(x) {
  x <- ifelse(is.na(x), "", as.character(x))
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

.run <- function(texto, estilo = NULL) {
  paste0("<w:r>", if (is.null(estilo)) "" else sprintf('<w:rPr><w:rStyle w:val="%s"/></w:rPr>', estilo),
         '<w:t xml:space="preserve">', .xml_texto(texto), "</w:t></w:r>")
}

.parrafo <- function(texto, estilo, inicio_cursiva = NULL) {
  # Párrafo con un estilo de la referencia. inicio_cursiva va con el estilo de carácter «Kit cursiva»,
  # por ejemplo «Nota.» al comienzo de la nota de una tabla.
  cuerpo <- if (is.null(inicio_cursiva)) .run(texto) else paste0(.run(inicio_cursiva, "KitCursiva"), .run(paste0(" ", texto)))
  sprintf('<w:p %s><w:pPr><w:pStyle w:val="%s"/></w:pPr>%s</w:p>', .W, estilo, cuerpo)
}

# Símbolos estadísticos que APA 7 escribe en cursiva cuando encabezan una columna.
.SIMBOLOS_CURSIVA <- c("p", "n", "N", "M", "DE", "SD", "EE", "SE", "t", "F", "r", "B", "b", "z", "U", "H", "V")

.texto_tabla <- function(tabla, idioma) {
  # Todo a texto: columnas p o p_algo con fmt_p(), enteros sin decimales y el resto con dos.
  tabla <- as.data.frame(tabla, stringsAsFactors = FALSE, check.names = FALSE)
  for (j in seq_along(tabla)) {
    v <- tabla[[j]]
    tabla[[j]] <- if (is.numeric(v) && grepl("^p($|_)", names(tabla)[j])) fmt_p(v, idioma)
                  else if (is.numeric(v) && all(is.na(v) | v == round(v))) ifelse(is.na(v), "", format(v, scientific = FALSE, trim = TRUE))
                  else if (is.numeric(v)) fmt_num(v, 2, idioma)
                  else ifelse(is.na(v), "", as.character(v))
  }
  tabla
}

.tabla_xml <- function(cuerpo, encabezados = names(cuerpo), sangria = NULL, grupos = NULL) {
  # cuerpo: data.frame de texto. sangria: filas que van con sangría (los niveles de una variable).
  # grupos = list(etiquetas, anchos): fila de arriba que agrupa columnas, con línea bajo cada grupo.
  k <- ncol(cuerpo); n <- nrow(cuerpo)
  if (is.null(sangria)) sangria <- rep(FALSE, n)
  largo <- vapply(seq_len(k), function(j) max(1, nchar(c(encabezados[j], cuerpo[[j]])), na.rm = TRUE), numeric(1))
  anchos <- as.integer(round(pmin(pmax(largo * 100 + 250, 700), 4800)))
  # Los bordes de los encabezados van en cada celda: línea bajo cada grupo y bajo los encabezados, y
  # ninguna bajo la celda vacía de la fila de grupos. Así se ve igual en Word y en LibreOffice, que
  # aplica la línea de la primera fila del estilo aunque la tabla la desactive.
  bordes <- c(linea = '<w:tcBorders><w:bottom w:val="single" w:sz="8" w:space="0" w:color="000000"/></w:tcBorders>',
              ninguna = '<w:tcBorders><w:bottom w:val="nil"/></w:tcBorders>')
  celda <- function(texto, estilo, j, span = 1, borde = "", cursiva = FALSE) {
    sprintf('<w:tc><w:tcPr><w:tcW w:w="%d" w:type="dxa"/>%s%s<w:vAlign w:val="bottom"/></w:tcPr><w:p><w:pPr><w:pStyle w:val="%s"/></w:pPr>%s</w:p></w:tc>',
            sum(anchos[j:(j + span - 1)]), if (span > 1) sprintf('<w:gridSpan w:val="%d"/>', as.integer(span)) else "",
            if (nzchar(borde)) bordes[[borde]] else "", estilo, .run(texto, if (cursiva) "KitCursiva" else NULL))
  }
  fila <- function(celdas, encabezado = FALSE) {
    paste0("<w:tr><w:trPr><w:cantSplit/>", if (encabezado) "<w:tblHeader/>" else "", "</w:trPr>",
           paste(celdas, collapse = ""), "</w:tr>")
  }
  filas <- character()
  if (!is.null(grupos)) {
    inicio <- cumsum(c(1, utils::head(grupos$anchos, -1)))
    filas <- c(filas, fila(vapply(seq_along(grupos$etiquetas), function(g)
      celda(grupos$etiquetas[g], if (inicio[g] == 1) "KitCeldaPrimera" else "KitEncabezado", inicio[g],
            grupos$anchos[g], borde = if (nzchar(grupos$etiquetas[g])) "linea" else "ninguna"), ""), TRUE))
  }
  filas <- c(filas, fila(vapply(seq_len(k), function(j)
    celda(encabezados[j], if (j == 1) "KitCeldaPrimera" else "KitEncabezado", j, borde = "linea",
          cursiva = encabezados[j] %in% .SIMBOLOS_CURSIVA), ""), TRUE))
  for (i in seq_len(n)) {
    filas <- c(filas, fila(vapply(seq_len(k), function(j)
      celda(cuerpo[[j]][i], if (j > 1) "KitCelda" else if (isTRUE(sangria[i])) "KitCeldaSangria" else "KitCeldaPrimera", j), "")))
  }
  paste0('<w:tbl ', .W, '><w:tblPr><w:tblStyle w:val="Table"/><w:tblW w:w="0" w:type="auto"/><w:tblLayout w:type="autofit"/>',
         '<w:tblLook w:val="0000" w:firstRow="0" w:lastRow="0" w:firstColumn="0" w:lastColumn="0" w:noHBand="1" w:noVBand="1"/>',
         '</w:tblPr><w:tblGrid>', paste(sprintf('<w:gridCol w:w="%d"/>', anchos), collapse = ""), '</w:tblGrid>',
         paste(filas, collapse = ""), '</w:tbl>')
}

.como_tabla <- function(tabla, titulo = NULL, nota = NULL, encabezados = NULL, sangria = NULL, grupos = NULL, idioma) {
  # Recibe un data.frame o la salida de tabla1() o tabla_modelos(), que ya trae su versión para Word.
  if (is.list(tabla) && !is.data.frame(tabla) && !is.null(tabla$word)) {
    t <- tabla$word
  } else {
    t <- list(cuerpo = .texto_tabla(tabla, idioma), encabezados = encabezados %||% names(tabla), sangria = sangria, grupos = grupos)
  }
  t$titulo <- titulo %||% t$titulo
  t$nota <- paste(c(nota, t$nota), collapse = " ")
  t
}

.agregar_tabla <- function(doc, t, etiqueta, idioma) {
  doc <- officer::body_add_xml(doc, .parrafo(etiqueta, "KitNumero"))
  if (!is.null(t$titulo)) doc <- officer::body_add_xml(doc, .parrafo(t$titulo, "KitTitulo"))
  doc <- officer::body_add_xml(doc, .tabla_xml(t$cuerpo, t$encabezados %||% names(t$cuerpo), t$sangria, t$grupos))
  officer::body_add_xml(doc, if (is.null(t$nota) || !nzchar(t$nota)) .parrafo("", "KitNota")
                             else .parrafo(t$nota, "KitNota", if (identical(idioma, "en")) "Note." else "Nota."))
}

tabla_word <- function(tabla, archivo, titulo = NULL, nota = NULL, numero = 1, encabezados = NULL,
                       sangria = NULL, grupos = NULL, idioma = getOption("kit.idioma", "es")) {
  # Una tabla en estilo APA 7 en su propio archivo de Word: número en negrita, título en cursiva,
  # solo líneas horizontales y nota. tabla es un data.frame (las columnas p o p_algo se escriben con
  # fmt_p(), los enteros sin decimales y el resto con dos) o la salida de tabla1() o tabla_modelos().
  # sangria marca las filas con sangría; grupos = list(etiquetas, anchos) agrega una fila que agrupa
  # columnas. numero puede ser 1, 2… o "S1" para el material suplementario.
  t <- .como_tabla(tabla, titulo, nota, encabezados, sangria, grupos, idioma)
  doc <- officer::read_docx(.REFERENCIA_DOCX)
  doc <- .agregar_tabla(doc, t, paste(if (identical(idioma, "en")) "Table" else "Tabla", numero), idioma)
  dir.create(dirname(archivo), showWarnings = FALSE, recursive = TRUE)
  print(doc, target = archivo)
  invisible(archivo)
}

.NOMBRES_PRUEBAS <- list(
  es = c(t.test = "t de Welch", oneway.test = "ANOVA de Welch", wilcox.test = "U de Mann-Whitney",
         kruskal.test = "H de Kruskal-Wallis", chisq.test.no.correct = "chi cuadrado de Pearson",
         chisq.test = "chi cuadrado con corrección de Yates", fisher.test = "exacta de Fisher"),
  en = c(t.test = "Welch t test", oneway.test = "Welch ANOVA", wilcox.test = "Mann-Whitney U test",
         kruskal.test = "Kruskal-Wallis H test", chisq.test.no.correct = "Pearson chi-square test",
         chisq.test = "chi-square test with Yates correction", fisher.test = "Fisher exact test"))

.gtsummary_word <- function(t1, normales, no_normales, categoricas, idioma) {
  # La tabla de gtsummary como texto para .tabla_xml(), con sus encabezados limpios, la sangría de
  # los niveles y una nota que dice qué estadístico y qué prueba lleva cada tipo de variable.
  es <- !identical(idioma, "en")
  cab <- t1$table_styling$header
  visibles <- cab$column[!cab$hide]
  cuerpo <- as.data.frame(gtsummary::as_tibble(t1, col_labels = FALSE), stringsAsFactors = FALSE)[, visibles, drop = FALSE]
  # gtsummary deja marcas de Markdown en las celdas (__mpg__ con bold_labels()); se quitan.
  cuerpo[] <- lapply(cuerpo, function(v) gsub("\\*\\*", "", gsub("^__(.*)__$", "\\1", ifelse(is.na(v), "", as.character(v)))))
  enc <- trimws(gsub("\\*\\*|__", "", cab$label[match(visibles, cab$column)]))
  enc <- sub("^(Global|Overall)", "Total", enc)
  enc <- ifelse(grepl("\\n", enc), sub("^(.*?)\\s*\\n\\s*N = (.*)$", "\\1 (n = \\2)", enc), enc)
  enc[visibles == "stat_0"] <- sub("\\(n = ", "(N = ", enc[visibles == "stat_0"])
  enc[visibles == "label"] <- "Variable"
  enc[visibles == "p.value"] <- "p"
  est <- character()
  if (length(normales)) est <- c(est, if (es) "media (DE) en las variables numéricas con distribución normal en todos los grupos" else "mean (SD) for numeric variables normally distributed in every group")
  if (length(no_normales)) est <- c(est, if (es) paste("mediana [P25; P75] en", if (length(normales)) "las demás numéricas" else "las variables numéricas") else paste("median [Q1, Q3] for", if (length(normales)) "the other numeric variables" else "numeric variables"))
  if (categoricas) est <- c(est, if (es) "n (%) en las categóricas" else "n (%) for categorical variables")
  nota <- if (length(est)) paste0(if (es) "Estadísticos: " else "Statistics: ", paste(est, collapse = "; "), ".") else NULL
  if (!is.null(t1$table_body$test_name)) {
    pr <- unique(stats::na.omit(t1$table_body$test_name))
    nombres <- .NOMBRES_PRUEBAS[[if (es) "es" else "en"]]
    pr <- ifelse(pr %in% names(nombres), nombres[pr], pr)
    if (length(pr)) nota <- paste(nota, paste0(if (es) "Valores p: " else "p values: ", paste(pr, collapse = ", "), "."))
  }
  list(cuerpo = cuerpo, encabezados = enc, sangria = t1$table_body$row_type != "label", nota = nota)
}

tabla1 <- function(datos, por = NULL, variables = setdiff(names(datos), por), archivo = NULL,
                   titulo = NULL, nota = NULL, numero = 1, idioma = getOption("kit.idioma", "es")) {
  # Tabla descriptiva de la muestra. El estadístico de cada variable numérica sale de normalidad()
  # dentro de cada grupo (todos normales: media (DE) y t de Welch o ANOVA de Welch; si no, mediana
  # [P25, P75] y Mann-Whitney o Kruskal-Wallis). Las categóricas, n (%) con chi cuadrado o Fisher.
  # Devuelve list(tabla = objeto de gtsummary, registro, word); con archivo, la escribe en Word.
  numericas <- variables[vapply(variables, function(v) .es_numerica(datos[[v]]), logical(1))]
  registro <- list()
  normales <- character()
  for (v in numericas) {
    grupos <- if (is.null(por)) list(datos[[v]]) else split(datos[[v]], datos[[por]])
    nr <- do.call(rbind, lapply(names(grupos) %||% "total", function(g) normalidad(if (is.null(por)) datos[[v]] else grupos[[g]], paste0(v, " en ", g))))
    registro[[v]] <- nr
    if (all(nr$normal)) normales <- c(normales, v)
  }
  no_normales <- setdiff(numericas, normales)
  estad <- list()
  if (length(normales)) estad <- c(estad, list(stats::as.formula(paste0("c(", paste0("`", normales, "`", collapse = ", "), ") ~ '{mean} ({sd})'"))))
  sep <- if (identical(idioma, "en")) ", " else "; "
  if (length(no_normales)) estad <- c(estad, list(stats::as.formula(paste0("c(", paste0("`", no_normales, "`", collapse = ", "), ") ~ '{median} [{p25}", sep, "{p75}]'"))))
  estad <- c(estad, list(gtsummary::all_categorical() ~ "{n} ({p}%)"))
  tipos <- if (length(numericas)) list(stats::as.formula(paste0("c(", paste0("`", numericas, "`", collapse = ", "), ") ~ 'continuous'"))) else NULL
  if (identical(idioma, "en")) gtsummary::theme_gtsummary_language("en", set_theme = TRUE)
  else gtsummary::theme_gtsummary_language("es", decimal.mark = ",", big.mark = ".", set_theme = TRUE)
  on.exit(gtsummary::reset_gtsummary_theme(), add = TRUE)
  t1 <- gtsummary::tbl_summary(datos[, c(por, variables), drop = FALSE], by = if (is.null(por)) NULL else tidyselect::all_of(por),
                               statistic = estad, type = tipos,
                               digits = list(gtsummary::all_continuous() ~ 2, gtsummary::all_categorical() ~ c(0, 1)),
                               missing = "ifany")
  if (!is.null(por)) {
    k <- length(unique(stats::na.omit(datos[[por]])))
    pruebas <- list()
    if (length(normales)) pruebas <- c(pruebas, list(stats::as.formula(paste0("c(", paste0("`", normales, "`", collapse = ", "), ") ~ '", if (k == 2) "t.test" else "oneway.test", "'"))))
    if (length(no_normales)) pruebas <- c(pruebas, list(stats::as.formula(paste0("c(", paste0("`", no_normales, "`", collapse = ", "), ") ~ '", if (k == 2) "wilcox.test" else "kruskal.test", "'"))))
    t1 <- gtsummary::add_p(t1, test = if (length(pruebas)) pruebas else NULL, pvalue_fun = function(p) fmt_p(p, idioma))
    t1 <- gtsummary::add_overall(t1)
  }
  t1 <- gtsummary::bold_labels(t1)
  word <- .gtsummary_word(t1, normales, no_normales, length(setdiff(variables, numericas)) > 0, idioma)
  word$titulo <- titulo
  word$nota <- paste(c(nota, word$nota), collapse = " ")
  res <- list(tabla = t1, registro = if (length(registro)) do.call(rbind, registro) else NULL, word = word)
  if (!is.null(archivo)) tabla_word(res, archivo, numero = numero, idioma = idioma)
  res
}

# ------------------------------------------------------------------ modelos

reportar_modelo <- function(modelo, archivo_diagnostico = NULL, exponenciar = NULL, errores = NULL, vcov_args = NULL,
                            idioma = getOption("kit.idioma", "es")) {
  # Coeficientes con IC 95 % (exponenciados en modelos logísticos y de conteo) y diagnóstico, para
  # cualquier modelo que lea el paquete parameters. Si un modelo lineal muestra heterocedasticidad,
  # los IC se recalculan con errores robustos HC3. errores reemplaza esa regla: "clasicos", "HC3",
  # "HC1" o "CR2" (por conglomerados, con vcov_args = list(cluster = datos$grupo)), entre otros.
  # Devuelve list(coeficientes, estimador, errores, diagnostico = data.frame con lo exigido, cómo se
  # verificó, qué resultó y qué se decidió).
  fam <- tryCatch(stats::family(modelo), error = function(e) NULL)
  enlace <- if (is.null(fam)) "identity" else fam$link
  if (is.null(exponenciar)) exponenciar <- enlace %in% c("logit", "log")
  diag <- list()
  agregar <- function(exige, como, resultado, decision) {
    diag[[length(diag) + 1]] <<- data.frame(supuesto = exige, como_se_verifico = como, resultado = resultado,
                                            decision = decision, stringsAsFactors = FALSE)
  }
  vcov_tipo <- NULL
  es_lineal <- inherits(modelo, "lm") && !inherits(modelo, "glm")
  if (es_lineal) {
    rn <- normalidad(stats::residuals(modelo), "residuos")
    agregar("Normalidad de los residuos", rn$criterio, rn$decision,
            if (rn$normal) "Se cumple."
            else if (rn$n >= 100) "No se cumple: con n >= 100 los IC de los coeficientes siguen siendo aproximadamente válidos; revisar casos atípicos."
            else "No se cumple con n < 100: revisar casos atípicos y considerar una transformación o IC por bootstrap.")
    het <- tryCatch(performance::check_heteroscedasticity(modelo), error = function(e) NULL)
    p_het <- if (is.null(het)) NA_real_ else suppressWarnings(as.numeric(attr(het, "pvalue") %||% het)[1])
    agregar("Varianza constante de los residuos", "Breusch-Pagan", paste0("p = ", fmt_p(p_het, idioma)),
            if (!is.na(p_het) && p_het < 0.05) "No se cumple: IC con errores robustos HC3." else "Se cumple.")
    if (!is.na(p_het) && p_het < 0.05) vcov_tipo <- "HC3"
  }
  if (length(stats::coef(modelo)) > 2) {
    vif <- tryCatch(as.data.frame(performance::check_collinearity(modelo)), error = function(e) NULL)
    if (!is.null(vif)) {
      mx <- max(vif$VIF, na.rm = TRUE)
      agregar("Ausencia de colinealidad", "Factor de inflación de la varianza (VIF)", paste0("VIF máximo = ", fmt_num(mx, 2, idioma)),
              if (mx >= 5) "Colinealidad preocupante (VIF >= 5): revisar los predictores." else "Se cumple (VIF < 5).")
    }
  }
  ext <- tryCatch(performance::check_outliers(modelo, method = "cook"), error = function(e) NULL)
  if (!is.null(ext)) agregar("Casos influyentes", "Distancia de Cook", paste0(sum(as.logical(ext)), " casos influyentes"),
                             if (sum(as.logical(ext)) > 0) "Repetir el modelo sin esos casos como análisis de sensibilidad." else "Ninguno.")
  if (!is.null(fam) && fam$family == "binomial") {
    hl <- tryCatch(performance::performance_hosmer(modelo), error = function(e) NULL)
    if (!is.null(hl)) agregar("Calibración", "Hosmer-Lemeshow", paste0("p = ", fmt_p(hl$p.value, idioma)),
                              if (hl$p.value < 0.05) "Mala calibración." else "Calibración aceptable.")
  }
  if (!is.null(fam) && fam$family %in% c("poisson", "quasipoisson") || inherits(modelo, "negbin")) {
    od <- tryCatch(performance::check_overdispersion(modelo), error = function(e) NULL)
    if (!is.null(od)) agregar("Sin sobredispersión", "Razón de dispersión", paste0(fmt_num(od$dispersion_ratio, 2, idioma), ", p = ", fmt_p(od$p_value, idioma)),
                              if (od$p_value < 0.05) "Hay sobredispersión: usar binomial negativa." else "Se cumple.")
  }
  if (!is.null(fam) && !es_lineal && requireNamespace("DHARMa", quietly = TRUE)) {
    set.seed(20261109)
    sim <- tryCatch(DHARMa::simulateResiduals(modelo, n = 1000, plot = FALSE), error = function(e) NULL)
    if (!is.null(sim)) {
      u <- DHARMa::testUniformity(sim, plot = FALSE)$p.value
      agregar("Ajuste de la distribución supuesta", "Residuos simulados (DHARMa), prueba de uniformidad", paste0("p = ", fmt_p(u, idioma)),
              if (u < 0.05) "Los residuos se desvían de lo esperado: revisar la familia o el enlace." else "Se cumple.")
    }
  }
  regla <- if (is.null(vcov_tipo)) "clásicos" else "robustos HC3"
  if (!is.null(errores)) {
    agregar("Errores estándar", "Elección del analista", errores,
            sprintf("Se usan errores %s en lugar de los que indicaba la regla (%s).", errores, regla))
    vcov_tipo <- if (identical(errores, "clasicos")) NULL else errores
  }
  mp <- parameters::model_parameters(modelo, exponentiate = exponenciar, ci = 0.95, vcov = vcov_tipo, vcov_args = vcov_args, verbose = FALSE)
  nombre_est <- attr(mp, "coefficient_name") %||% "Coefficient"
  coefs <- as.data.frame(mp)
  col_est <- if (nombre_est %in% names(coefs)) nombre_est
             else intersect(c("Coefficient", "Odds Ratio", "IRR", "Prevalence Ratio", "Risk Ratio", "Hazard Ratio"), names(coefs))[1]
  tabla <- data.frame(termino = coefs$Parameter, estimacion = coefs[[col_est]], ic_bajo = coefs$CI_low,
                      ic_alto = coefs$CI_high, p = coefs$p, stringsAsFactors = FALSE)
  tabla$informe <- paste0(fmt_num(tabla$estimacion, 2, idioma), " ", fmt_ic(tabla$ic_bajo, tabla$ic_alto, 2, idioma), ", ", p_texto(tabla$p, idioma))
  if (!is.null(archivo_diagnostico) && es_lineal) {
    dir.create(dirname(archivo_diagnostico), showWarnings = FALSE, recursive = TRUE)
    grDevices::quartz(type = "pdf", file = archivo_diagnostico, width = 7, height = 7, family = KIT$fuente)
    graphics::par(mfrow = c(2, 2)); plot(modelo); grDevices::dev.off()
  }
  list(coeficientes = tabla, estimador = nombre_est,
       errores = if (is.null(errores)) regla else if (is.null(vcov_tipo)) "clásicos (elección del analista)"
                 else paste(vcov_tipo, "(elección del analista)"),
       diagnostico = if (length(diag)) do.call(rbind, diag) else NULL)
}

# ------------------------------------------------------------------ tablas de modelos

.ABREVIATURAS <- list(
  es = c("Coefficient" = "B", "Odds Ratio" = "OR", "IRR" = "RTI", "Risk Ratio" = "RR", "Prevalence Ratio" = "RP", "Hazard Ratio" = "HR"),
  en = c("Coefficient" = "B", "Odds Ratio" = "OR", "IRR" = "IRR", "Risk Ratio" = "RR", "Prevalence Ratio" = "PR", "Hazard Ratio" = "HR"))
.DEFINICIONES <- list(
  es = c(B = "coeficiente no estandarizado", OR = "razón de momios", RTI = "razón de tasas de incidencia",
         RR = "riesgo relativo", RP = "razón de prevalencias", HR = "razón de riesgos instantáneos"),
  en = c(B = "unstandardized coefficient", OR = "odds ratio", IRR = "incidence rate ratio",
         RR = "risk ratio", PR = "prevalence ratio", HR = "hazard ratio"))

.est_ic <- function(est, bajo, alto, idioma) {
  ifelse(is.na(est), "", ifelse(is.na(bajo) | is.na(alto), fmt_num(est, 2, idioma),
                                paste(fmt_num(est, 2, idioma), fmt_ic(bajo, alto, 2, idioma))))
}

tabla_modelos <- function(modelos, archivo = NULL, titulo = NULL, nota = NULL, numero = 2, etiquetas = NULL,
                          exponenciar = NULL, errores = NULL, idioma = getOption("kit.idioma", "es")) {
  # Varios modelos lado a lado, por ejemplo el crudo y el ajustado, o el principal y el de
  # sensibilidad. Cada modelo pasa por reportar_modelo(), así que trae su diagnóstico y, si hace
  # falta, errores robustos. Por modelo van la estimación con su IC 95 % y el valor p; al pie, el n
  # (y el R² ajustado de los lineales). modelos es una lista con nombres; etiquetas =
  # c(termino = "Nombre en la tabla"). Sirve con cualquier modelo que lea el paquete parameters.
  # Devuelve list(tabla, registros, word); con archivo, escribe la tabla en Word.
  if (!identical(class(modelos), "list")) modelos <- list(modelos)
  es <- !identical(idioma, "en")
  if (is.null(names(modelos)) || any(!nzchar(names(modelos)))) names(modelos) <- paste(if (es) "Modelo" else "Model", seq_along(modelos))
  rep <- lapply(modelos, reportar_modelo, exponenciar = exponenciar, errores = errores, idioma = idioma)
  terminos <- unique(unlist(lapply(rep, function(r) r$coeficientes$termino)))
  filas <- ifelse(terminos == "(Intercept)", if (es) "Intercepto" else "Intercept", terminos)
  if (!is.null(etiquetas)) filas <- ifelse(terminos %in% names(etiquetas), unname(etiquetas[terminos]), filas)
  cuerpo <- data.frame(Variable = filas, stringsAsFactors = FALSE, check.names = FALSE)
  for (m in names(rep)) {
    co <- rep[[m]]$coeficientes[match(terminos, rep[[m]]$coeficientes$termino), ]
    cuerpo[[paste(m, "estimacion")]] <- .est_ic(co$estimacion, co$ic_bajo, co$ic_alto, idioma)
    cuerpo[[paste(m, "p")]] <- fmt_p(co$p, idioma)
  }
  cuerpo[nrow(cuerpo) + 1, ] <- c("n", unlist(lapply(modelos, function(mo)
    c(tryCatch(as.character(stats::nobs(mo)), error = function(e) ""), ""))))
  lineales <- vapply(modelos, function(mo) inherits(mo, "lm") && !inherits(mo, "glm"), logical(1))
  if (any(lineales)) {
    cuerpo[nrow(cuerpo) + 1, ] <- c(if (es) "R² ajustado" else "Adjusted R²", unlist(lapply(seq_along(modelos), function(i)
      c(if (lineales[i]) fmt_num(summary(modelos[[i]])$adj.r.squared, 2, idioma) else "", ""))))
  }
  abrev <- vapply(rep, function(r) { a <- .ABREVIATURAS[[if (es) "es" else "en"]][r$estimador]; if (is.na(a)) r$estimador else unname(a) }, "")
  encabezados <- c("Variable", as.vector(rbind(paste0(abrev, " [", if (es) "IC 95 %" else "95% CI", "]"), "p")))
  defs <- .DEFINICIONES[[if (es) "es" else "en"]]
  usadas <- unique(abrev[abrev %in% names(defs)])
  nota_auto <- paste0(paste(c(paste0(usadas, ": ", defs[usadas]), if (es) "IC: intervalo de confianza" else "CI: confidence interval"), collapse = "; "), ".")
  for (m in names(rep)) if (rep[[m]]$errores != "clásicos") {
    nota_auto <- paste(nota_auto, sprintf(if (es) "%s: IC con errores estándar %s." else "%s: CIs with %s standard errors.", m, rep[[m]]$errores))
  }
  word <- list(cuerpo = cuerpo, encabezados = encabezados, sangria = NULL,
               grupos = list(etiquetas = c("", names(modelos)), anchos = c(1, rep(2, length(modelos)))),
               titulo = titulo, nota = paste(c(nota, nota_auto), collapse = " "))
  res <- list(tabla = cuerpo, registros = lapply(rep, `[[`, "diagnostico"), word = word)
  if (!is.null(archivo)) tabla_word(res, archivo, numero = numero, idioma = idioma)
  res
}

# ------------------------------------------------------------------ documento de resultados

.vista_previa <- function(figura) {
  base <- sub("(_vista_previa)?\\.(pdf|svg|eps|tiff?|png)$", "", figura, ignore.case = TRUE)
  png <- paste0(base, "_vista_previa.png")
  if (!file.exists(png)) stop("No encuentro ", png, ". Guarde la figura con guardar_figura(), que deja la vista previa.")
  png
}

.tamano_png <- function(png) {
  con <- file(png, "rb"); on.exit(close(con))
  cab <- as.integer(readBin(con, "raw", 24))
  c(sum(cab[17:20] * 256^(3:0)), sum(cab[21:24] * 256^(3:0)))
}

documento_resultados <- function(elementos, archivo, titulo = NULL, suplementario = FALSE,
                                 salto_de_pagina = suplementario, idioma = getOption("kit.idioma", "es")) {
  # Tablas, figuras y texto en un solo Word, en el orden dado, con numeración APA 7. Con
  # suplementario = TRUE numera Tabla S1, Figura S1… y sirve de material suplementario en un solo
  # archivo; con FALSE sirve de copia de lectura de los resultados, con todo incrustado. Cada
  # elemento es una lista con uno de estos campos:
  #   tabla    un data.frame o la salida de tabla1() o tabla_modelos(), con titulo y nota (y, para un
  #            data.frame, encabezados, sangria o grupos);
  #   figura   la ruta de una figura guardada con guardar_figura(), con o sin extensión; se incrusta su
  #            vista previa de 300 ppp, con titulo y nota;
  #   seccion  un título de sección;
  #   texto    un párrafo.
  es <- !identical(idioma, "en"); s <- if (suplementario) "S" else ""
  doc <- officer::read_docx(.REFERENCIA_DOCX)
  if (!is.null(titulo)) doc <- officer::body_add_xml(doc, .parrafo(titulo, "Title"))
  nt <- 0; nf <- 0
  for (i in seq_along(elementos)) {
    e <- elementos[[i]]
    if (!is.null(e$tabla)) {
      nt <- nt + 1
      t <- .como_tabla(e$tabla, e$titulo, e$nota, e$encabezados, e$sangria, e$grupos, idioma)
      doc <- .agregar_tabla(doc, t, paste0(if (es) "Tabla " else "Table ", s, nt), idioma)
    } else if (!is.null(e$figura)) {
      nf <- nf + 1
      png <- .vista_previa(e$figura); px <- .tamano_png(png)
      w <- px[1] / 300; h <- px[2] / 300
      if (w > 6.5) { h <- h * 6.5 / w; w <- 6.5 }
      doc <- officer::body_add_xml(doc, .parrafo(paste0(if (es) "Figura " else "Figure ", s, nf), "KitNumero"))
      if (!is.null(e$titulo)) doc <- officer::body_add_xml(doc, .parrafo(e$titulo, "KitTitulo"))
      doc <- officer::body_add_img(doc, src = png, width = w, height = h, style = "Kit figura")
      doc <- officer::body_add_xml(doc, if (is.null(e$nota)) .parrafo("", "KitNota") else .parrafo(e$nota, "KitNota", if (es) "Nota." else "Note."))
    } else if (!is.null(e$seccion)) {
      doc <- officer::body_add_xml(doc, .parrafo(e$seccion, "Heading1"))
    } else if (!is.null(e$texto)) {
      doc <- officer::body_add_xml(doc, .parrafo(e$texto, "BodyText"))
    }
    if (salto_de_pagina && i < length(elementos)) doc <- officer::body_add_break(doc)
  }
  dir.create(dirname(archivo), showWarnings = FALSE, recursive = TRUE)
  print(doc, target = archivo)
  invisible(archivo)
}

# ------------------------------------------------------------------ base consolidada

base_consolidada <- function(datos, id, archivo, etiquetas = NULL) {
  # Excel con dos hojas: los datos ordenados por ID y el diccionario (tipo, etiqueta, válidos,
  # faltantes y valores posibles de cada variable).
  datos <- datos[order(datos[[id]]), , drop = FALSE]
  dic <- do.call(rbind, lapply(names(datos), function(v) {
    x <- datos[[v]]
    valores <- if (is.factor(x) || is.character(x) || is.logical(x)) paste(sort(unique(as.character(stats::na.omit(x)))), collapse = "; ")
               else if (is.numeric(x)) paste0(signif(min(x, na.rm = TRUE), 4), " a ", signif(max(x, na.rm = TRUE), 4)) else ""
    data.frame(variable = v, tipo = class(x)[1],
               etiqueta = if (!is.null(etiquetas) && v %in% names(etiquetas)) etiquetas[[v]] else (attr(x, "label") %||% ""),
               validos = sum(!is.na(x)), faltantes = sum(is.na(x)),
               porcentaje_faltantes = round(100 * mean(is.na(x)), 1), valores = valores, stringsAsFactors = FALSE)
  }))
  dir.create(dirname(archivo), showWarnings = FALSE, recursive = TRUE)
  writexl::write_xlsx(list(datos = datos, diccionario = dic), archivo)
  invisible(archivo)
}

# ------------------------------------------------------------------ reproducibilidad

.version_kit <- function() {
  # «commit abc1234 del 09-11-2026», con aviso si hay cambios sin commit; en una copia congelada,
  # la versión que quedó anotada al congelarla.
  v <- file.path(.kit_dir, "VERSION_KIT.txt")
  if (file.exists(v)) return(paste("copia congelada:", readLines(v, n = 2)[2]))
  git <- function(...) tryCatch(suppressWarnings(system2("git", c("-C", shQuote(.kit_dir), ...), stdout = TRUE, stderr = FALSE)),
                                error = function(e) character())
  r <- git("log", "-1", shQuote("--date=format:%d-%m-%Y"), shQuote("--format=%h del %cd"))
  if (!length(r)) return("sin versión de Git")
  cambios <- git("status", "--porcelain", "--", "analisis", "figuras", "plantillas/word")
  paste0("commit ", r, if (length(cambios)) " (con cambios sin commit en el kit)" else "")
}

registrar_sesion <- function(script = NULL, carpeta = getOption("kit.registro", file.path("02_salidas", "registro"))) {
  # Deja en 02_salidas/registro/ la versión de R, de cada paquete cargado y del kit con que se corrió
  # un script, para que toda salida tenga su registro de versiones. 00_configuracion.R lo llama al
  # terminar cada script que corre el orquestador.
  dir.create(carpeta, showWarnings = FALSE, recursive = TRUE)
  nombre <- if (is.null(script)) "interactiva" else tools::file_path_sans_ext(basename(script))
  archivo <- file.path(carpeta, paste0("sesion_", nombre, ".txt"))
  writeLines(c(paste("Script:", script %||% "(sesión interactiva)"), paste("Fecha:", format(Sys.time(), "%d-%m-%Y %H:%M")),
               paste("Kit:", .version_kit()), "", utils::capture.output(utils::sessionInfo())), archivo)
  invisible(archivo)
}

congelar_kit <- function(destino = file.path("01_scripts", "kit")) {
  # Copia en el proyecto los archivos del kit que usa el código, con su versión, para que el código
  # publicado o enviado a coautores corra sin el kit. 00_configuracion.R usa esa copia si existe.
  # No reemplaza una copia anterior: si ya hay una, se mueve antes a versiones_anteriores/.
  if (dir.exists(destino)) stop("Ya hay una copia del kit en ", destino, ". Muévala a versiones_anteriores/ antes de congelar otra.")
  archivos <- c("analisis/kit_analisis.R", "figuras/figuras_kit.R", "figuras/estilo_kit.py", "plantillas/word/referencia_kit.docx")
  for (a in archivos) {
    dir.create(file.path(destino, dirname(a)), showWarnings = FALSE, recursive = TRUE)
    if (!file.copy(file.path(.kit_dir, a), file.path(destino, a))) stop("No se pudo copiar ", a)
  }
  writeLines(c("Copia congelada del kit de investigación de Pedro Velez-Pardo.",
               .version_kit(), paste("Congelada el", format(Sys.Date(), "%d-%m-%Y")), "", "Archivos:", archivos),
             file.path(destino, "VERSION_KIT.txt"))
  invisible(destino)
}
