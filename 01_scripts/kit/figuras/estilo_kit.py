"""Estilo de figuras del kit en Python: la misma paleta, letra y exportación que figuras_kit.R.

Uso en un proyecto:
    import os, sys
    sys.path.insert(0, os.path.expanduser("~/herramientas/kit-investigacion/figuras"))
    import estilo_kit as ek
    import matplotlib.pyplot as plt

    ek.aplicar_estilo()
    fig, ax = plt.subplots(figsize=ek.tamano("una"))
    ax.plot(x, y, color=ek.AZUL)
    ek.etiqueta_directa(ax, x[-1], y[-1], "Grupo A", color=ek.AZUL)
    ek.guardar_figura(fig, "nombre", carpeta="02_salidas/figuras")

Si el proyecto tiene la copia congelada del kit (congelar_kit() en R), la ruta es
01_scripts/kit/figuras.

Reglas del CLAUDE.md: Arial, azul #002060 y verde #00A39A, etiquetas directas en vez de leyendas, sin
cuadrícula vertical. Exporta PDF y EPS con la letra incrustada y el texto editable (Type 42), SVG con el
texto como texto y TIFF de 600 ppp con LZW, al ancho de columna: una columna 85 mm, una y media 120 mm,
dos columnas 174 mm, o un número en mm. La vista previa en PNG a 300 ppp sirve para revisar que nada se
monte y para incrustar la figura en Word. En español (idioma="es", el valor por defecto) los números de
los ejes llevan coma decimal; para el manuscrito en inglés, idioma="en". El orden en que se dibujan las
series decide el color: la primera va en azul y la segunda en verde.
"""
import os

import matplotlib as mpl
import matplotlib.pyplot as plt  # noqa: F401  (se importa aquí para que el estilo quede listo al usarlo)
from matplotlib import ticker as mticker

AZUL, VERDE, GRIS, GRIS_CLARO = "#002060", "#00A39A", "#7F7F7F", "#D9D9D9"
PALETA = [AZUL, VERDE, GRIS, "#5B9BD5", "#C55A11", "#70AD47"]
ANCHOS_MM = {"una": 85, "una_y_media": 120, "dos": 174}


def aplicar_estilo(base=9):
    mpl.rcParams.update({
        "font.family": "Arial", "font.size": base,
        "axes.prop_cycle": mpl.cycler(color=PALETA),
        "axes.spines.top": False, "axes.spines.right": False,
        "axes.edgecolor": "black", "axes.labelcolor": "black", "axes.linewidth": 0.6,
        "xtick.color": "black", "ytick.color": "black", "text.color": "black",
        "axes.grid": True, "axes.grid.axis": "y", "grid.color": GRIS_CLARO, "grid.linewidth": 0.4,
        "legend.frameon": False,
        "figure.constrained_layout.use": True,
        "pdf.fonttype": 42, "ps.fonttype": 42, "svg.fonttype": "none",
    })


def tamano(ancho="una", alto_mm=None):
    """(ancho, alto) en pulgadas para plt.subplots(figsize=...)."""
    a = ancho if isinstance(ancho, (int, float)) else ANCHOS_MM[ancho]
    return a / 25.4, (alto_mm if alto_mm else round(a * 0.75)) / 25.4


def etiqueta_directa(ax, x, y, texto, color="black", dx=4, dy=0):
    """Etiqueta al final de una serie, en lugar de una leyenda."""
    ax.annotate(texto, (x, y), xytext=(dx, dy), textcoords="offset points", color=color, va="center")


class _FormatoComa(mticker.ScalarFormatter):
    """El formateador de ejes de matplotlib, con coma decimal."""

    def __call__(self, x, pos=None):
        return super().__call__(x, pos).replace(".", ",")


def coma_decimal(fig):
    """Pone coma decimal en los ejes numéricos que usan el formateador por defecto de matplotlib."""
    for ax in fig.axes:
        for eje in (ax.xaxis, ax.yaxis):
            if type(eje.get_major_formatter()) is mticker.ScalarFormatter:
                eje.set_major_formatter(_FormatoComa())


def guardar_figura(fig, nombre, carpeta="02_salidas/figuras", formatos=("pdf", "svg", "eps", "tiff"), vista_previa=True,
                   idioma="es"):
    """Guarda la figura en cada formato y devuelve las rutas, en el orden de formatos y luego la vista previa.

    En español (idioma="es") los números de los ejes llevan coma decimal.
    """
    if idioma == "es":
        coma_decimal(fig)
    os.makedirs(carpeta, exist_ok=True)
    rutas = []
    for f in formatos:
        ruta = os.path.join(carpeta, f"{nombre}.{f}")
        if f == "tiff":
            fig.savefig(ruta, dpi=600, pil_kwargs={"compression": "tiff_lzw"})
        else:
            fig.savefig(ruta)
        rutas.append(ruta)
    if vista_previa:
        ruta = os.path.join(carpeta, f"{nombre}_vista_previa.png")
        fig.savefig(ruta, dpi=300)
        rutas.append(ruta)
    return rutas
