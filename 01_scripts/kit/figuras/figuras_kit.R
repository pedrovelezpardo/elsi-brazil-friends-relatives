# figuras_kit.R: estilo y exportación de figuras del kit de investigación de Pedro, en R.
#
# Uso en cualquier proyecto (kit_analisis.R ya lo carga):
#   source("~/herramientas/kit-investigacion/figuras/figuras_kit.R")
#   g <- ggplot(datos, aes(x, y)) + geom_point(colour = KIT$azul) + tema_kit()
#   guardar_figura(g, "dispersion_peso", ancho = "una")
#
# Contenido:
#   KIT                    paleta, anchos de columna y letra
#   tema_kit()             tema de ggplot con las reglas del CLAUDE.md
#   escala_kit_color(), escala_kit_relleno()   la paleta del kit para grupos
#   etiquetas_directas()   el nombre de cada serie al final de su línea, en lugar de una leyenda
#   guardar_figura()       PDF, SVG, EPS, TIFF y vista previa, al ancho de columna, con coma decimal
#                          en los ejes si el idioma es español
#
# El idioma sale de options(kit.idioma = "es"), que fija 00_configuracion.R del proyecto; con «en»
# los números van con punto decimal. El orden de los niveles de un factor decide el color: el primer
# nivel va en azul y el segundo en verde.
#
# Reglas del CLAUDE.md: Arial, todo en negro, azul #002060 y verde #00A39A, etiquetas directas en vez
# de leyendas y ninguna línea vertical de cuadrícula. La exportación sigue la receta de
# entorno/ENTORNO.md, probada en este Mac:
#   PDF   quartz, con Arial incrustada y el texto seleccionable (cairo_pdf falla aquí)
#   SVG   svglite, con el texto como texto
#   EPS   rsvg a partir del SVG; el texto queda en contornos y no depende de las fuentes de la imprenta
#   TIFF  ragg, 600 ppp con compresión LZW
# más una vista previa en PNG a 300 ppp, para revisar que nada se monte y para incrustar en Word.
# Anchos: una columna 85 mm, una y media 120 mm, dos columnas 174 mm, o un número en mm. Los de
# cada revista están en su ficha de revistas/.

suppressPackageStartupMessages({
  for (.p in c("ggplot2", "ragg", "svglite", "rsvg")) {
    if (!requireNamespace(.p, quietly = TRUE)) stop("Falta el paquete ", .p, ". Ver entorno/instalar_librerias.sh.")
  }
  library(ggplot2)
})

`%||%` <- function(a, b) if (is.null(a)) b else a

KIT <- list(
  azul = "#002060", verde = "#00A39A", gris = "#7F7F7F", gris_claro = "#D9D9D9",
  paleta = c("#002060", "#00A39A", "#7F7F7F", "#5B9BD5", "#C55A11", "#70AD47"),
  anchos_mm = c(una = 85, una_y_media = 120, dos = 174),
  fuente = "Arial"
)

tema_kit <- function(base = 9, fuente = KIT$fuente) {
  # Arial, todo en negro, sin cuadrícula vertical ni menor y sin leyenda.
  theme_minimal(base_size = base, base_family = fuente) +
    theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
          panel.grid.major.y = element_line(colour = KIT$gris_claro, linewidth = 0.3),
          axis.line = element_line(colour = "black", linewidth = 0.4), axis.ticks = element_line(colour = "black", linewidth = 0.3),
          text = element_text(colour = "black"), axis.text = element_text(colour = "black"),
          strip.text = element_text(face = "bold", colour = "black"), legend.position = "none",
          plot.title.position = "plot")
}

escala_kit_color <- function(...) scale_colour_manual(values = KIT$paleta, ...)
escala_kit_relleno <- function(...) scale_fill_manual(values = KIT$paleta, ...)

etiquetas_directas <- function(datos, x, y, grupo, separacion = 0.02, tam_pt = 8, fuente = KIT$fuente) {
  # Capa de texto con el nombre de cada grupo junto al último punto de su serie. x, y y grupo son
  # nombres de columnas. Para que la etiqueta no se corte, el gráfico necesita espacio a la derecha:
  # + coord_cartesian(clip = "off") + theme(plot.margin = margin(5, 40, 5, 5)).
  fin <- do.call(rbind, lapply(split(datos, datos[[grupo]], drop = TRUE), function(d) d[which.max(d[[x]]), , drop = FALSE]))
  fin$.x_etiqueta <- fin[[x]] + separacion * diff(range(datos[[x]], na.rm = TRUE))
  geom_text(data = fin, aes(x = .data$.x_etiqueta, y = .data[[y]], label = .data[[grupo]], colour = .data[[grupo]]),
            hjust = 0, size = tam_pt / ggplot2::.pt, family = fuente, inherit.aes = FALSE)
}

guardar_figura <- function(grafico, nombre, carpeta = getOption("kit.figuras", "02_salidas/figuras"), ancho = "una", alto_mm = NULL,
                           formatos = c("pdf", "svg", "eps", "tiff"), vista_previa = TRUE,
                           idioma = getOption("kit.idioma", "es")) {
  # Devuelve, invisibles, las rutas de los archivos en el orden PDF, SVG, EPS, TIFF y vista previa.
  # En español los números de los ejes llevan coma decimal (OutDec solo mientras se dibuja).
  op <- options(OutDec = if (identical(idioma, "en")) "." else ","); on.exit(options(op), add = TRUE)
  ancho_mm <- if (is.numeric(ancho)) ancho else KIT$anchos_mm[[ancho]]
  if (is.null(alto_mm)) alto_mm <- round(ancho_mm * 0.75)
  w <- ancho_mm / 25.4; h <- alto_mm / 25.4
  dir.create(carpeta, showWarnings = FALSE, recursive = TRUE)
  ruta <- function(ext) file.path(carpeta, paste0(nombre, ext))
  rutas <- character()
  if ("pdf" %in% formatos) {
    grDevices::quartz(type = "pdf", file = ruta(".pdf"), width = w, height = h, family = KIT$fuente)
    print(grafico); grDevices::dev.off(); rutas <- c(rutas, ruta(".pdf"))
  }
  if (any(c("svg", "eps") %in% formatos)) {
    f_svg <- if ("svg" %in% formatos) ruta(".svg") else tempfile(fileext = ".svg")
    svglite::svglite(f_svg, width = w, height = h); print(grafico); grDevices::dev.off()
    if ("svg" %in% formatos) rutas <- c(rutas, f_svg)
    if ("eps" %in% formatos) { rsvg::rsvg_eps(f_svg, ruta(".eps")); rutas <- c(rutas, ruta(".eps")) }
    if (!"svg" %in% formatos) unlink(f_svg)
  }
  if ("tiff" %in% formatos) {
    ragg::agg_tiff(ruta(".tiff"), width = w, height = h, units = "in", res = 600, compression = "lzw")
    print(grafico); grDevices::dev.off(); rutas <- c(rutas, ruta(".tiff"))
  }
  if (vista_previa) {
    ragg::agg_png(ruta("_vista_previa.png"), width = w, height = h, units = "in", res = 300)
    print(grafico); grDevices::dev.off(); rutas <- c(rutas, ruta("_vista_previa.png"))
  }
  invisible(rutas)
}
