#!/bin/bash
# Lanzador de los scripts de correo de contacto (triaje
# del correo de contacto@realidad.eu).
# Uso:  procesos/80_atender/correo_lanzar.sh
#       procesos/80_atender/correo_<algo>.py <argumentos>
# - Solo ejecuta scripts procesos/80_atender/correo_*.py del proyecto, con
#   .venv/bin/python -I.
# - Toma SOLO las variables REALIDAD_IMAP_*, REALIDAD_SMTP_SERVIDOR y
#   REALIDAD_CORREO_REMITENTE de $PRIV/.env (carpeta privada) dentro de un
#   subproceso: la clave no se imprime ni se registra.
# - Claude invoca este script, pero nunca lee ni imprime el archivo de claves.
# Registro: $PRIV/PETICIONES/correo.log (orden, hora y salida).
set -uo pipefail
umask 077
cd "$(dirname "$(readlink -f "$0")")/../.."
# claves y datos privados, fuera del repositorio
PRIV="${REALIDAD_PRIVADO:-$HOME/.realidad-privado}"

script=${1:-}
shift || true
# solo procesos/80_atender/correo_<letras, cifras o _>.py: sin subcarpetas ni
# «..» (revisión de `seguridad`)
[[ "$script" =~ ^procesos/80_atender/correo_[a-z0-9_]+\.py$ ]] || {
    echo "correo_lanzar: solo se permiten scripts" \
        "procesos/80_atender/correo_<nombre>.py" >&2
    exit 2
}
[ -f "$script" ] || {
    echo "correo_lanzar: no existe $script" >&2
    exit 2
}
[ -f "$PRIV/.env" ] || {
    echo "correo_lanzar: no encuentro el archivo de claves $PRIV/.env" \
        "(carpeta privada: variable REALIDAD_PRIVADO;" \
        "ver README, «Claves y datos privados»)" >&2
    exit 2
}

log="$PRIV/PETICIONES/correo.log"
mkdir -p "$PRIV/PETICIONES"
echo "$(date -Is) · $script $*" >> "$log"
chmod 600 "$log"
(
    eval "$(
        set -a
        . "$PRIV/.env" > /dev/null 2>&1
        for v in REALIDAD_IMAP_SERVIDOR REALIDAD_IMAP_USUARIO \
            REALIDAD_IMAP_CLAVE REALIDAD_IMAP_CARPETA REALIDAD_SMTP_SERVIDOR \
            REALIDAD_CORREO_REMITENTE; do
            printf 'export %s=%q\n' "$v" "${!v:-}"
        done
    )"
    exec .venv/bin/python -I "$script" "$@"
) 2>&1 | tee -a "$log"
exit "${PIPESTATUS[0]}"
