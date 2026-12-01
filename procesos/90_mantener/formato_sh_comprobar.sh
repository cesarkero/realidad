#!/bin/bash
# Comprueba que un cambio de formato en un script de shell no cambia el código
# (2026-11-25; el equivalente de formato_comprobar.R para R).
#
#   procesos/90_mantener/formato_sh_comprobar.sh <antes.sh> <despues.sh>
#
# Compara el árbol sintáctico de los dos scripts («shfmt --to-json») sin
# posiciones ni comentarios: si coincide, solo ha cambiado el aspecto
# (sangría, espacios, líneas partidas con «\», comentarios). Además pasa
# «bash -n» al nuevo y lista sus líneas de más de 80 caracteres. Sale con 0 si
# es igual y 1 si no.
set -u
[ $# -eq 2 ] || {
    echo "uso: $0 <antes.sh> <despues.sh>" >&2
    exit 2
}
command -v shfmt > /dev/null || {
    echo "falta shfmt" >&2
    exit 2
}
antes=$1
despues=$2

# árbol sin posiciones ni comentarios, una clave por línea
arbol() {
    shfmt --to-json < "$1" | python3 -I -c '
import json, sys
def limpio(x):
    if isinstance(x, dict):
        return {k: limpio(v) for k, v in x.items()
                if k not in ("Comments", "Last")
                and not (isinstance(v, dict) and {"Offset", "Line"} <= set(v))}
    if isinstance(x, list):
        return [limpio(v) for v in x]
    return x
print(json.dumps(limpio(json.load(sys.stdin)), indent=1, sort_keys=True))' \
        2> /dev/null
}

bash -n "$despues" || {
    echo "ERROR: bash -n falla en $despues"
    exit 1
}
if diff -q <(arbol "$antes") <(arbol "$despues") > /dev/null; then
    echo "igual: $despues"
else
    echo "DISTINTO: $despues (cambia el código, no solo el aspecto)"
    diff <(arbol "$antes") <(arbol "$despues") | head -20
    exit 1
fi
largas=$(LC_ALL=C.UTF-8 awk 'length > 80 {printf "%d (%d) ", FNR, length}' \
    "$despues")
[ -z "$largas" ] || echo "  líneas de más de 80 (línea y longitud): $largas"
exit 0
