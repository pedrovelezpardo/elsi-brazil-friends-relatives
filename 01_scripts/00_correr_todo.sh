#!/usr/bin/env bash
# 00_correr_todo.sh: corre el análisis de vínculos sociales, depresión y función en ELSI-Brazil de principio a fin, en orden.
#
# Uso, desde cualquier carpeta:
#   ./01_scripts/00_correr_todo.sh
#
# Corre cada script numerado de 01_scripts/ (01_*.R, 02_*.py…) en una sesión nueva, con nice y con
# máximo cuatro núcleos, y se detiene en el primero que falle. Cada corrida deja su propia carpeta,
# 02_salidas/registro/<DD-MM-AAAA_HHMMSS>/, que nunca se reemplaza:
#   corrida.txt          lo que imprimió cada script y cuánto tardó
#   sesion_<script>.txt  versiones de R o Python, de los paquetes y del kit con que corrió el script
#   salidas.tsv          la huella SHA-256 de cada tabla, figura y base que quedó en 02_salidas/
# Así cada salida queda ligada a la corrida y a las versiones que la produjeron.

set -euo pipefail
cd "$(dirname "$0")/.."
export OMP_NUM_THREADS=4 OPENBLAS_NUM_THREADS=4 MKL_NUM_THREADS=4 VECLIB_MAXIMUM_THREADS=4

PY="${PY:-$HOME/herramientas/py-ciencia/bin/python}"
[ -x "$PY" ] || PY="$(command -v python3)"
REG="02_salidas/registro/$(date +%d-%m-%Y_%H%M%S)"
mkdir -p "$REG"
CORRIDA="$REG/corrida.txt"
echo "Corrida del $(date '+%d-%m-%Y %H:%M:%S') en $(pwd)" > "$CORRIDA"

for s in $(ls 01_scripts | grep -E '^[0-9]{2}_.+\.(R|py)$' | grep -v '^00_' | sort); do
  echo "== $s" | tee -a "$CORRIDA"
  inicio=$(date +%s)
  case "$s" in
    *.R)
      nice -n 15 Rscript -e "source('01_scripts/$s'); registrar_sesion('$s', '$REG')" 2>&1 | tee -a "$CORRIDA" ;;
    *.py)
      nice -n 15 "$PY" "01_scripts/$s" 2>&1 | tee -a "$CORRIDA"
      { echo "Script: $s"; echo "Fecha: $(date '+%d-%m-%Y %H:%M')"; "$PY" --version; "$PY" -m pip freeze; } > "$REG/sesion_${s%.py}.txt" ;;
  esac
  echo "   ($(( $(date +%s) - inicio )) s)" | tee -a "$CORRIDA"
done

if command -v shasum >/dev/null; then HUELLA="shasum -a 256"; else HUELLA="sha256sum"; fi
find 02_salidas -type f ! -path "02_salidas/registro/*" ! -name ".DS_Store" | sort | while read -r f; do
  printf "%s\t%s\n" "$($HUELLA "$f" | cut -d' ' -f1)" "$f"
done > "$REG/salidas.tsv"
echo "Listo. Registro en $REG/"
