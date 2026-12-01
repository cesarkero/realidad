#!/usr/bin/env bash
# Trae de vuelta un audio archivado en el mini PC y comprueba su sha256 contra
# el manifiesto.
# Uso: procesos/90_mantener/minipc/traer_audio.sh
#      <ruta_relativa_a_fuentes/MEDIOS | pie_xxxxxxxxxxxxxxxx>
# (con pie_... trae todos los audios de esa pieza que figuren en el manifiesto)
set -euo pipefail
RAIZ="$(cd "$(dirname "$(readlink -f "$0")")/../../.." && pwd)"
MED="$RAIZ/fuentes/MEDIOS"
MAN="$RAIZ/data/medios/_archivo_minipc.csv"
# alias ssh y carpeta remota: procesos/local.env.sh (2026-11-25)
[ -f "$RAIZ/procesos/local.env.sh" ] && . "$RAIZ/procesos/local.env.sh"
SSH="${MINIPC_SSH:-}"
ARCH="${MINIPC_ARCHIVO:-archivo_realidad/MEDIOS}"
[ -n "$SSH" ] || {
    echo "falta MINIPC_SSH en procesos/local.env.sh: no se trae nada" >&2
    exit 1
}
arg="${1:?uso: traer_audio.sh <ruta_relativa|pie_xxxx>}"
mapfile -t filas < <(
    python3 -I - "$MAN" "$arg" << 'PY'
import csv, sys
man, a = sys.argv[1:3]
for r in csv.DictReader(open(man, encoding="utf-8")):
    if r["destino"] and (
            r["ruta_relativa"] == a
            or ("/" + a) in ("/" + r["ruta_relativa"].split("/")[-1])
            or r["ruta_relativa"].split("/")[-1].startswith(a + ".")):
        print(r["ruta_relativa"] + "\t" + r["sha256"])
PY
)
[ "${#filas[@]}" -gt 0 ] || {
    echo "No está en el manifiesto: $arg" >&2
    exit 1
}
for f in "${filas[@]}"; do
    rel="${f%%$'\t'*}"
    h="${f##*$'\t'}"
    dst="$MED/$rel"
    [ -e "$dst" ] && {
        echo "ya existe: $rel"
        continue
    }
    mkdir -p "$(dirname "$dst")"
    rsync -a --partial -e ssh "$SSH:$ARCH/$rel" "$dst.trayendo"
    if [ "$(sha256sum "$dst.trayendo" | cut -d' ' -f1)" = "$h" ]; then
        mv "$dst.trayendo" "$dst"
        echo "traído y verificado: $rel"
    else
        rm -f "$dst.trayendo"
        echo "sha256 NO coincide: $rel" >&2
        exit 2
    fi
done
