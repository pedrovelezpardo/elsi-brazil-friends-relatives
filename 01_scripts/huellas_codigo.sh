#!/usr/bin/env bash
# huellas_codigo.sh: escribe la huella SHA-256 de cada archivo de código, con su ruta desde la raíz del proyecto.
#
#   ./01_scripts/huellas_codigo.sh 03_plan/huellas_codigo_v1.txt      antes del registro
#   ./01_scripts/huellas_codigo.sh 03_plan/CODIGO_FINAL_OLA3.txt      después del paso «preparar» y antes de abrir los desenlaces de la ola 3
#
# Incluye la tabla con las estimaciones de las olas 1 y 2, que confirmar_ola3.R lee para la síntesis y para descontar el arrastre.
# No reemplaza un archivo que ya exista.
set -euo pipefail
cd "$(dirname "$0")/.."
[ $# -eq 1 ] || { echo "Indique el archivo de salida"; exit 1; }
TABLA="02_salidas/tablas/exploracion_olas_1_2.csv"; [ -f "$TABLA" ] || { echo "Falta $TABLA. Corra antes 00_correr_todo.sh."; exit 1; }
[ ! -e "$1" ] || { echo "Ya existe $1. No lo reemplazo."; exit 1; }
{ echo "Huellas SHA-256 del código. $(date '+%d-%m-%Y %H:%M:%S %z')"
  { find 01_scripts -type f ! -name ".DS_Store" | LC_ALL=C sort; echo "$TABLA"; } | while read -r f; do shasum -a 256 "$f"; done; } > "$1"
echo "$(grep -c '^[0-9a-f]\{64\}  ' "$1") archivos en $1"
