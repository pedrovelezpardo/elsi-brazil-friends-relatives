# 00_configuracion.R: lo común a todos los scripts de R de vínculos sociales, depresión y función en ELSI-Brazil.
#
# Cada script empieza con
#   here::i_am("01_scripts/01_nombre.R")
#   source(here::here("01_scripts", "00_configuracion.R"))
# La primera línea declara dónde está el script, para que here() encuentre la raíz del proyecto
# aunque la carpeta no tenga .git ni .Rproj (como las del Escritorio de iCloud).
# El orquestador 00_correr_todo.sh corre los scripts numerados en orden y, al terminar cada uno,
# deja su registro de versiones con registrar_sesion(). Si se corre un script a mano, puede
# cerrarse con registrar_sesion("01_nombre.R").

suppressPackageStartupMessages(library(here))  # rutas relativas a la raíz del proyecto, nunca absolutas

# Funciones del kit: la copia congelada del proyecto si existe (la que viaja con el código publicado
# o enviado a coautores; se crea con congelar_kit()), o el kit central de este computador.
local({
  copia <- here("01_scripts", "kit", "analisis")
  central <- file.path(Sys.getenv("KIT_INVESTIGACION", path.expand("~/herramientas/kit-investigacion")), "analisis")
  donde <- if (file.exists(file.path(copia, "kit_analisis.R"))) copia else central
  for (a in c("kit_analisis.R", "contratos.R")) {   # contratos.R trae resultado() y las comprobaciones que frenan errores
    if (!file.exists(file.path(donde, a))) stop("No encuentro ", a, " del kit de análisis. En el computador de Pedro, corra congelar_kit() para dejar una copia en 01_scripts/kit.")
    source(file.path(donde, a))
  }
})

RUTAS <- list(
  crudos   = here("00_datos_crudos"),
  tablas   = here("02_salidas", "tablas"),
  figuras  = here("02_salidas", "figuras"),
  registro = here("02_salidas", "registro")
)
invisible(lapply(RUTAS[c("tablas", "figuras", "registro")], dir.create, showWarnings = FALSE, recursive = TRUE))

options(
  kit.idioma = "es",                 # "en" para sacar tablas y figuras en el idioma del manuscrito
  kit.figuras = RUTAS$figuras,       # donde guardar_figura() deja las figuras
  kit.registro = RUTAS$registro,     # donde registrar_sesion() deja las versiones
  mc.cores = 4                       # máximo cuatro núcleos
)

SEMILLA <- 20261109                  # la única semilla del proyecto; se cambia solo aquí
set.seed(SEMILLA)
