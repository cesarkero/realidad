#!/bin/bash
# Lanzador de tareas de la API de Anthropic (aprobado por el
# usuario: «pregúntame cada lanzamiento").
# Uso:  procesos/90_mantener/api_lanzar.sh procesos/30_analizar/api_<algo>.py
#       <argumentos> --tope <USD>
#       procesos/90_mantener/api_lanzar.sh --comprobar (¿está el archivo de
#       claves? sin leerlo)
# - Solo ejecuta scripts procesos/30_analizar/api_*.py del proyecto, con
#   .venv/bin/python -I.
# - Exige --tope (salvo --estimar, que no usa la red).
# - Toma SOLO ANTHROPIC_API_KEY de $PRIV/.env (carpeta privada) dentro de un
#   subproceso: la clave no se imprime ni se registra,
#   y cualquier cosa con forma de clave se tapa en la salida.
# - Registro: data/api/lanzador.log (orden, hora, salida filtrada).
# Claude invoca este script, pero nunca lee ni imprime el archivo de claves.
# Cada lanzamiento con gasto lo confirma el usuario.
set -uo pipefail
cd "$(dirname "$(readlink -f "$0")")/../.."
# claves y datos privados, fuera del repositorio y de Insync
PRIV="${REALIDAD_PRIVADO:-$HOME/.realidad-privado}"

# --comprobar: solo dice si el archivo de claves está en la
# carpeta privada; no lo lee ni gasta nada
if [ "${1:-}" = "--comprobar" ]; then
    [ -f "$PRIV/.env" ] && {
        echo "api_lanzar: archivo de claves encontrado en la carpeta privada"
        exit 0
    }
    echo "api_lanzar: no encuentro el archivo de claves $PRIV/.env" \
        "(variable REALIDAD_PRIVADO)" >&2
    exit 2
fi

script=${1:-}
shift || true
# solo procesos/30_analizar/api_<letras, cifras o _>.py: sin subcarpetas ni
# «..»
[[ "$script" =~ ^procesos/30_analizar/api_[a-z0-9_]+\.py$ ]] || {
    echo "api_lanzar: solo se permiten scripts" \
        "procesos/30_analizar/api_<nombre>.py" >&2
    exit 2
}
[ -f "$script" ] || {
    echo "api_lanzar: no existe $script" >&2
    exit 2
}

# --tope <USD> con un número mayor que 0 (también --tope=<USD>), salvo
# --estimar, que no carga la clave ni gasta
tope=""
estimar=0
sig=0
for a in "$@"; do
    if [ $sig -eq 1 ]; then
        tope=$a
        sig=0
    fi
    case $a in
        --tope) sig=1 ;;
        --tope=*) tope=${a#--tope=} ;;
        --estimar) estimar=1 ;;
    esac
done
if [ $estimar -eq 0 ] && ! awk -v t="$tope" \
    'BEGIN { exit !(t ~ /^[0-9]+([.][0-9]+)?$/ && t + 0 > 0) }'; then
    echo "api_lanzar: falta --tope <USD> con un número mayor que 0" \
        "(o --estimar)" >&2
    exit 2
fi

log=data/api/lanzador.log
mkdir -p data/api
echo "$(date -Is) · $script $*" >> "$log"

if [ $estimar -eq 1 ]; then
    .venv/bin/python -I "$script" "$@" 2>&1 | tee -a "$log"
    exit "${PIPESTATUS[0]}"
fi

[ -f "$PRIV/.env" ] || {
    echo "api_lanzar: no encuentro el archivo de claves $PRIV/.env" \
        "(carpeta privada: variable REALIDAD_PRIVADO;" \
        "ver README, «Claves y datos privados»)" >&2
    exit 2
}
(
    clave=$(
        set -a
        . "$PRIV/.env" > /dev/null 2>&1
        printf '%s' "${ANTHROPIC_API_KEY:-}"
    )
    [ -n "$clave" ] || {
        echo "api_lanzar: el archivo de claves no define ANTHROPIC_API_KEY" >&2
        exit 2
    }
    export ANTHROPIC_API_KEY="$clave"
    unset clave
    exec .venv/bin/python -I "$script" "$@"
) 2>&1 | sed -u -E 's/sk-ant-[A-Za-z0-9_-]+/[CLAVE]/g' | tee -a "$log"
exit "${PIPESTATUS[0]}"
