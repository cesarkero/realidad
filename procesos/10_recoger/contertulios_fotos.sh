#!/usr/bin/env bash
# Fotos de Wikidata de los contertulios sin foto (2026-11-13, asistente:claude).
# Sin red: solo el extracto local de Wikidata. Idempotente. Sale con código !=
# 0 si algo falla.
#   1. nombres sin foto (sin ente_id ni foto_wd) de web/datos/tertulias.json
#   2. procesos/10_recoger/firmas_wikidata.R (coincidencia por nombre en el
#      extracto; R/firmas_wikidata.R)
#   3. procesos/30_analizar/contertulios_filtrar.R (filtro de seguridad,
#      fusiona con el TSV existente)
#   (los dos pasos, en R desde el 2026-11-24: notas/plan_limpieza.md, «Ronda 5»)
#   4. reemplaza fuentes/TERTULIAS/contertulios_wikidata.tsv solo si la
#      salida es válida
# Uso: procesos/10_recoger/contertulios_fotos.sh (antes de
#      tertulias_exportar())
set -euo pipefail
RAIZ="$(cd "$(dirname "$(readlink -f "${BASH_SOURCE[0]}")")/../.." && pwd)"
cd "$RAIZ"
EXTRACTO="fuentes/WIKIDATA/extracto"
JSON="web/datos/tertulias.json"
DEST="fuentes/TERTULIAS/contertulios_wikidata.tsv"
for f in "$EXTRACTO/personas_nombres.tsv.gz" "$EXTRACTO/ficha.tsv.gz" "$JSON" \
    "$DEST"; do
    [ -s "$f" ] || {
        echo "contertulios_fotos: falta $f" >&2
        exit 2
    }
done
T="$(mktemp -d "$RAIZ/fuentes/TERTULIAS/.tmp_fotos.XXXXXX")"
trap 'rm -rf "$T"' EXIT

python3 -I - "$JSON" "$T/firmas.txt" << 'PY'
import json, sys
v = json.load(open(sys.argv[1], encoding="utf-8"))["vinculos"]
n = sorted({x["nombre"] for x in v
            if not x.get("ente_id") and not x.get("foto_wd")})
open(sys.argv[2], "w", encoding="utf-8").write("\n".join(n) + "\n")
print(f"contertulios_fotos: {len(n)} nombres sin foto", file=sys.stderr)
PY
Rscript procesos/10_recoger/firmas_wikidata.R "$EXTRACTO" "$T/firmas.txt" \
    "$T/nuevo.tsv"
Rscript procesos/30_analizar/contertulios_filtrar.R "$T/nuevo.tsv" "$JSON" \
    "$DEST" "$T/salida.tsv" 2> "$T/filtro.log" || {
    cat "$T/filtro.log" >&2
    exit 3
}
tail -n 3 "$T/filtro.log" >&2 || true

# Validación: cabecera, no vacía y ninguna firma del TSV actual se pierde sin
#             motivo
python3 -I - "$DEST" "$T/salida.tsv" << 'PY'
import csv, sys
def leer(p):
    with open(p, encoding="utf-8", newline="") as f:
        r = csv.DictReader(f, delimiter="\t")
        cab = r.fieldnames
        return cab, {x["firma"]: x for x in r}
ca, a = leer(sys.argv[1]); cb, b = leer(sys.argv[2])
if cb != ca: sys.exit(f"cabecera distinta: {cb}")
if not b: sys.exit("salida vacía")
perdidas = sorted(set(a) - set(b))
if perdidas: sys.exit("se perderían filas: " + ", ".join(perdidas))
if any(not x["archivo"] or not x["qid"] for x in b.values()):
    sys.exit("filas sin qid o archivo")
print(f"contertulios_fotos: {len(a)} -> {len(b)} filas", file=sys.stderr)
PY
if cmp -s "$T/salida.tsv" "$DEST"; then
    echo "contertulios_fotos: sin cambios" >&2
else
    cp "$DEST" "$DEST.previo"
    mv "$T/salida.tsv" "$DEST"
    echo "contertulios_fotos: actualizado $DEST" >&2
fi
