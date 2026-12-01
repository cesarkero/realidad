#!/bin/bash
# Lanzador de vast.ai (2026-11-11; clave VAST_AI_API_KEY en el .env privado).
# Mismo patrón que procesos/90_mantener/api_lanzar.sh.
# Uso:  procesos/20_transcribir/vast_lanzar.sh
#       procesos/20_transcribir/vast_<algo>.py <argumentos>
# - Solo ejecuta scripts procesos/20_transcribir/vast_*.py del proyecto, con
#   python3 -I.
# - Toma SOLO VAST_AI_API_KEY de $PRIV/.env (carpeta privada) dentro de un
#   subproceso: la clave no se imprime ni se registra,
#   y si aparece en la salida se sustituye por [CLAVE].
# - Registro: data/vast/lanzador.log (sin las consultas `vast_ctl.py json`,
#   de solo lectura, que el monitor hace cada pocos minutos).
# Claude invoca este script, pero nunca lee ni imprime el archivo de claves.
set -uo pipefail
cd "$(dirname "$(readlink -f "$0")")/../.." || exit 1
# claves y datos privados, fuera del repositorio (2026-11-21)
PRIV="${REALIDAD_PRIVADO:-$HOME/.realidad-privado}"

script=${1:-}
shift || true
# solo procesos/20_transcribir/vast_<letras, cifras o _>.py: sin subcarpetas ni
# «..» (el comodín de case admitiría
# «procesos/20_transcribir/vast_x/../../otro.py»)
[[ "$script" =~ ^procesos/20_transcribir/vast_[a-z0-9_]+\.py$ ]] || {
    echo "vast_lanzar: solo se permiten scripts" \
        "procesos/20_transcribir/vast_<nombre>.py" >&2
    exit 2
}
[ -f "$script" ] || {
    echo "vast_lanzar: no existe $script" >&2
    exit 2
}
[ -f "$PRIV/.env" ] || {
    echo "vast_lanzar: no encuentro el archivo de claves $PRIV/.env" \
        "(carpeta privada: variable REALIDAD_PRIVADO;" \
        "ver README, «Claves y datos privados»)" >&2
    exit 2
}

# topes máximos fijos (2026-11-11, revisión de seguridad): por mucho que se
# pida, no más de 8 $, 12 h ni 4 máquinas
# por lanzamiento; «destruir» solo instancias del proyecto lo comprueba
# procesos/20_transcribir/vast_ctl.py por etiqueta
prev=""
for a in "$@"; do
    # la forma «--opcion=valor» se saltaba la comprobación (revisión de
    # seguridad, 2026-11-25); las abreviaturas
    # las rechaza argparse (allow_abbrev=False en los scripts)
    case "$a" in
        --tope-usd=* | --tope-horas=* | --maquinas=*)
            echo "vast_lanzar: escribe «${a%%=*} valor», sin «=»" >&2
            exit 2
            ;;
    esac
    case "$prev" in
        --tope-usd) [[ "$a" =~ ^[0-9]+(\.[0-9]+)?$ ]] \
            && awk -v x="$a" 'BEGIN{exit !(x>0 && x<=8)}' || {
            echo "vast_lanzar: --tope-usd debe ser > 0 y <= 8" >&2
            exit 2
        } ;;
        --tope-horas) [[ "$a" =~ ^[0-9]+(\.[0-9]+)?$ ]] \
            && awk -v x="$a" 'BEGIN{exit !(x>0 && x<=12)}' || {
            echo "vast_lanzar: --tope-horas debe ser > 0 y <= 12" >&2
            exit 2
        } ;;
        --maquinas) [[ "$a" =~ ^[1-4]$ ]] || {
            echo "vast_lanzar: --maquinas debe ser 1-4" >&2
            exit 2
        } ;;
    esac
    prev=$a
done

log=data/vast/lanzador.log
mkdir -p data/vast
# la consulta del monitor (solo lectura) no se registra: llenaba el registro
# con dos líneas cada pocos minutos (2026-11-30)
[ "$script $*" = "procesos/20_transcribir/vast_ctl.py json" ] && log=/dev/null
echo "$(date -Is) · $script $*" >> "$log"
(
    clave=$(
        set -a
        . "$PRIV/.env" > /dev/null 2>&1
        printf '%s' "${VAST_AI_API_KEY:-}"
    )
    [ -n "$clave" ] || {
        echo "vast_lanzar: el archivo de claves no define VAST_AI_API_KEY" >&2
        exit 2
    }
    export VAST_AI_API_KEY="$clave"
    python3 -I "$script" "$@" 2>&1 | TAPAR="$clave" python3 -I -c '
import os, sys
k = os.environ.pop("TAPAR", "")
for l in sys.stdin:
    sys.stdout.write(l.replace(k, "[CLAVE]") if k else l); sys.stdout.flush()'
    exit "${PIPESTATUS[0]}"
) 2>&1 | tee -a "$log"
exit "${PIPESTATUS[0]}"
