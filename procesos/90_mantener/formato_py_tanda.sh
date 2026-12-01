#!/bin/bash
# Tanda de formato de Python (2026-11-25; notas/flujos.md, «Formato del
# código de Python»).
#
# Uso: formato_py_tanda.sh <carpeta> <archivo.py>…
#        prepara la tanda en <carpeta> (antes/ y nuevo/), sin tocar el
#        repositorio, y dice de cada archivo si sale «igual» y cuántas líneas
#        de más de 80 le quedan
#      formato_py_tanda.sh --instalar <carpeta>
#        copia previa en procesos/90_mantener/_copias/<fecha>_formato_py/ y
#        cambia (cp + mv, seguro aunque el script esté corriendo) solo los
#        archivos «igual» que no han cambiado desde que se preparó la tanda
#
# Pasos: formato_py_partir.py --comentarios, ruff format y dos veces
# formato_py_partir.py + ruff format; compara con formato_py_comprobar.py.
set -u
cd "$(dirname "$(readlink -f "$0")")/../.." || exit 1
RUFF=.venv/bin/ruff
PARTIR=procesos/90_mantener/formato_py_partir.py
COMPROBAR=procesos/90_mantener/formato_py_comprobar.py
[ -x "$RUFF" ] || {
    echo "falta $RUFF (pip install ruff en .venv)" >&2
    exit 2
}

largas() { LC_ALL=C.UTF-8 awk 'length > 80' "$1" | wc -l; }

if [ "${1:-}" = "--instalar" ]; then
    D=${2:?falta la carpeta de la tanda}
    C=procesos/90_mantener/_copias/$(date +%F)_formato_py
    n=0
    while read -r f; do
        python3 -I "$COMPROBAR" "$D/antes/$f" "$D/nuevo/$f" > /dev/null \
            || {
                echo "no se instala (distinto): $f"
                continue
            }
        cmp -s "$D/antes/$f" "$f" || {
            echo "no se instala (cambiado desde la tanda): $f"
            continue
        }
        cmp -s "$f" "$D/nuevo/$f" && continue
        mkdir -p "$C/$(dirname "${f#procesos/}")"
        [ -f "$C/${f#procesos/}" ] || cp -p "$f" "$C/${f#procesos/}"
        cp -p "$f" "$f.nuevo" && cp "$D/nuevo/$f" "$f.nuevo" \
            && mv "$f.nuevo" "$f" && n=$((n + 1))
    done < "$D/lista.txt"
    echo "instalados: $n (copia previa en $C)"
    exit 0
fi

D=${1:?falta la carpeta de la tanda}
shift
[ $# -gt 0 ] || {
    echo "faltan archivos" >&2
    exit 2
}
mkdir -p "$D"
: > "$D/lista.txt"
for f in "$@"; do
    f=${f#./}
    mkdir -p "$D/antes/$(dirname "$f")" "$D/nuevo/$(dirname "$f")"
    cp -p "$f" "$D/antes/$f"
    python3 -I "$PARTIR" --comentarios "$f" > "$D/nuevo/$f"
    printf '%s\n' "$f" >> "$D/lista.txt"
done
mapfile -t NUEVOS < <(sed "s|^|$D/nuevo/|" "$D/lista.txt")
"$RUFF" format -q --config .ruff.toml "${NUEVOS[@]}"
for _ in 1 2; do
    for x in "${NUEVOS[@]}"; do
        python3 -I "$PARTIR" "$x" > "$D/tmp.py" && cat "$D/tmp.py" > "$x"
    done
    "$RUFF" format -q --config .ruff.toml "${NUEVOS[@]}"
done
while read -r f; do
    r=$(python3 -I "$COMPROBAR" "$D/antes/$f" "$D/nuevo/$f" | head -1)
    printf '%-8s %4s → %3s  %s\n' "${r%%:*}" "$(largas "$D/antes/$f")" \
        "$(largas "$D/nuevo/$f")" "$f"
done < "$D/lista.txt"
