#!/usr/bin/env bash
# Recoge en este PC los lotes nuevos de la bandeja del mini PC: los trae
# comprimidos (rsync -z) a data/minipc/bandeja/<lote>/, verifica sha256 con
# minipc_bandeja_verificar() y dice qué entraría en la base y dónde.
# NUNCA escribe en la base (solo la lee, en modo solo lectura, para contar lo
# nuevo) ni borra nada en el mini PC.
# Uso: recoger.sh [--solo-listar]   (sin nada que escribir: solo lista lotes)
#      Por defecto trae y verifica; la unión a la base está sin activar.
set -euo pipefail
raiz="$(cd "$(dirname "$0")/../../../.." && pwd)"
h="${MINIPC_SSH:-minipc}"
dest="$raiz/data/minipc/bandeja"
reg="$dest/_recogidos.txt"
mkdir -p "$dest"
touch "$reg"
# Lotes terminados (con marca LISTO) en el mini PC.
lotes="$(ssh -o ConnectTimeout=10 "$h" \
    'cd ~/autonomo/bandeja 2>/dev/null && for d in */; do
        [ -f "$d/LISTO" ] && echo "${d%/}"; done' || true)"
nuevos="$(printf '%s\n' "$lotes" | grep . | grep -vxFf "$reg" || true)"
[ -z "$nuevos" ] && { echo "Sin lotes nuevos."; exit 0; }
destino_base() { # tarea -> dónde entraría en la base (propuesta, sin aplicar)
    case "$1" in
        feeds_comprobar) echo "tabla pieza, con .guardar_piezas(con, canal_id, items/<canal>.csv, accion = \"minipc\") del descubrimiento (salta URL ya vistas)" ;;
        pruebas_paquete) echo "ninguna: informe de tests" ;;
        *) echo "SIN REGLA: no entra hasta que el principal la defina" ;;
    esac
}
while read -r l; do
    echo "== $l"
    if [ "${1:-}" = "--solo-listar" ]; then
        ssh "$h" "cat ~/autonomo/bandeja/$l/manifiesto.tsv" | head -5
        continue
    fi
    rsync -az --no-links "$h":"autonomo/bandeja/$l/" "$dest/$l/"
    ( cd "$dest/$l" && sha256sum -c --quiet SHA256SUMS ) ||
        { echo "FALLA sha256: $l no se marca como recogido" >&2; continue; }
    Rscript -e "suppressMessages(pkgload::load_all('$raiz', quiet=TRUE));
        v <- minipc_bandeja_verificar('$dest/$l');
        cat(sprintf('   manifiesto: %d archivos, %d ok\n', nrow(v), sum(v\$ok)));
        quit(status = !all(v\$ok))" ||
        { echo "FALLA manifiesto: $l" >&2; continue; }
    tarea="$(sed 's/^[^_]*_//' <<<"$l")"
    if [ "$tarea" = "feeds_comprobar" ]; then # solo lectura de la base
        Rscript -e "suppressMessages(pkgload::load_all('$raiz', quiet=TRUE));
            setwd('$raiz'); n <- minipc_items_nuevos('$dest/$l');
            cat(sprintf('   %d canales, %d ítems, %d serían piezas nuevas\\n',
                nrow(n), sum(n\$items), sum(n\$nuevos)))" ||
            echo "   (no se pudo contar contra la base, solo lectura)"
    fi
    echo "   entraría en la base (EN SECO, sin escribir): $(destino_base "$tarea")"
    echo "$l" >>"$reg"
done <<<"$nuevos"
