#!/usr/bin/env bash
# Mantenimiento: comprueba que el mini PC no tiene nada fuera del repositorio.
# Compara por contenido (rsync -n, sumas de control) el repositorio con
# ~/autonomo/codigo y lista: archivos distintos, archivos que sobran en el
# mini PC (incluidos los de la lista de exclusión) y lo que haya en
# ~/autonomo fuera de codigo/, bandeja/ y los cerrojos. Sale con 1 si hay algo.
set -euo pipefail
raiz="$(cd "$(dirname "$0")/../../../.." && pwd)"
h="${MINIPC_SSH:-minipc}"
dif="$(rsync -rcn --delete --delete-excluded --prune-empty-dirs \
    --filter="merge $raiz/procesos/90_mantener/minipc/autonomo/filtro.txt" \
    --filter='P /VERSION_CODIGO' --itemize-changes \
    "$raiz/" "$h":autonomo/codigo/ | grep -v '^\.d' || true)"
fuera="$(ssh "$h" 'cd ~/autonomo && ls -A | grep -vxE "codigo|bandeja|caja|.*\.lock" || true')"
if [ -z "$dif$fuera" ]; then
    echo "OK: el mini PC solo tiene lo del repositorio."
    exit 0
fi
[ -n "$dif" ] && { echo "Distinto o sobrante en codigo/:"; echo "$dif"; }
[ -n "$fuera" ] && { echo "Fuera de codigo/ y bandeja/:"; echo "$fuera"; }
exit 1
