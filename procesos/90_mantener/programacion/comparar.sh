#!/bin/bash
# Programación del equipo (2026-11-24; plantillas desde el 2026-11-25):
#   - crontab.plantilla: las líneas del proyecto en el crontab del usuario;
#   - realidad-arranque.plantilla.service: la unidad de systemd --user que
#     arranca los servicios al encender el equipo.
# Las plantillas llevan __RAIZ__ en lugar de la ruta del repositorio; aquí se
# rellena con la ruta real. Los demás servicios (realidad-*) no tienen
# archivo: los crea procesos/90_mantener/arrancar_systemd.sh.
#
# Uso:  comparar.sh             enseña las diferencias entre lo instalado y
#                               las plantillas (no cambia nada)
#       comparar.sh --guardar   copia lo instalado a las plantillas
#       comparar.sh --instalar  instala las plantillas: antes, copia del
#                               crontab entero y de la unidad en
#                               procesos/90_mantener/_copias/
#                               <fecha>_programacion_<hora>/;
#                               del crontab solo sustituye las líneas del
#                               proyecto (las que llevan la ruta exacta del
#                               repositorio); las demás no se tocan
# Revisión de seguridad del 2026-11-25: escape de la ruta, sin espacios, sin
# instalar si falla la copia o «crontab -l», y sin plantillas vacías.
set -u
cd "$(dirname "$(readlink -f "$0")")" || exit 1
RAIZ=$(cd ../../.. && pwd)
case "$RAIZ" in
    *[[:space:]]*)
        echo "ERROR: la ruta del repositorio tiene espacios" >&2
        exit 1
        ;;
esac
UNIDAD=~/.config/systemd/user/realidad-arranque.service
CRON=crontab.plantilla
SERV=realidad-arranque.plantilla.service
# la ruta, escapada para sed (con «|» de separador) y para grep -E
R_SED=$(printf '%s' "$RAIZ" | sed 's/[][\.*^$|&]/\\&/g')
R_ERE=$(printf '%s' "$RAIZ" | sed 's/[][\.*^$|(){}+?]/\\&/g')
DEL_PROYECTO="(^|[ =:])${R_ERE}([ /]|$)"
# marcas del bloque del proyecto en el crontab
INI="# --- realidad (hemeroteca) · quitar este bloque para desactivar ---"
FIN="# --- fin realidad ---"

rellenar() { sed "s|__RAIZ__|$R_SED|g" "$1"; }
rellenar_cron() { rellenar "$CRON" | grep -v '^#'; }
rellenar_serv() { rellenar "$SERV" | grep -v '^#'; }
# crontab entero; falla (y no sigue) si «crontab -l» da un error distinto
# de «no hay crontab»
crontab_entero() {
    local x
    if ! x=$(LC_ALL=C crontab -l 2>&1); then
        case "$x" in
            *"no crontab"*) x="" ;;
            *)
                echo "ERROR: crontab -l: $x" >&2
                return 1
                ;;
        esac
    fi
    printf '%s\n' "$x"
}

case "${1:-}" in
    --guardar)
        act=$(crontab_entero) || exit 1
        cron=$(printf '%s\n' "$act" \
            | grep -E "$DEL_PROYECTO" \
            | sed "s|$R_SED|__RAIZ__|g")
        [ -n "$cron" ] || {
            echo "ERROR: el crontab no tiene líneas del proyecto" >&2
            exit 1
        }
        [ -s "$UNIDAD" ] || {
            echo "ERROR: no existe $UNIDAD: no se guarda" >&2
            exit 1
        }
        {
            grep '^#' "$CRON"
            printf '%s\n' "$cron"
        } > "$CRON.nuevo" && mv "$CRON.nuevo" "$CRON"
        {
            grep '^#' "$SERV"
            grep -v '^#' "$UNIDAD" | sed "s|$R_SED|__RAIZ__|g"
        } \
            > "$SERV.nuevo" && mv "$SERV.nuevo" "$SERV"
        echo "guardado en $(pwd)"
        exit 0
        ;;
    --instalar)
        act=$(crontab_entero) || exit 1
        nuevo=$(rellenar_cron)
        [ -n "$nuevo" ] || {
            echo "ERROR: plantilla del crontab vacía: no se instala" >&2
            exit 1
        }
        umask 077
        d="../_copias/$(date +%F)_programacion_$(date +%H%M%S)"
        mkdir -p "$d" || exit 1
        printf '%s\n' "$act" > "$d/crontab_antes.txt" || exit 1
        if [ -f "$UNIDAD" ]; then cp "$UNIDAD" "$d/" || exit 1; fi
        echo "copia previa en $(cd "$d" && pwd)"
        echo "--- crontab (- instalado, + plantilla):"
        diff <(printf '%s\n' "$act" | grep -E "$DEL_PROYECTO") \
            <(printf '%s\n' "$nuevo")
        # las demás líneas, tal cual; las del proyecto, entre las dos marcas
        {
            printf '%s\n' "$act" \
                | grep -vE "$DEL_PROYECTO" \
                | grep -vxF "$INI" \
                | grep -vxF "$FIN" \
                | grep -v '^$'
            printf '%s\n' "$INI" "$nuevo" "$FIN"
        } \
            | crontab - || {
            echo "ERROR: no se pudo instalar el crontab" >&2
            exit 1
        }
        echo "--- unidad (- instalada, + plantilla):"
        diff "$UNIDAD" <(rellenar_serv)
        mkdir -p "$(dirname "$UNIDAD")" || exit 1
        rellenar_serv > "$UNIDAD" || exit 1
        systemctl --user daemon-reload
        systemctl --user enable realidad-arranque.service 2> /dev/null
        echo "instalado"
        exit 0
        ;;
esac

act=$(crontab_entero) || exit 1
dif=0
diff <(printf '%s\n' "$act" | grep -E "$DEL_PROYECTO") <(rellenar_cron) \
    > /dev/null \
    || {
        echo "crontab: distinto (- instalado, + plantilla)"
        diff <(printf '%s\n' "$act" | grep -E "$DEL_PROYECTO") <(rellenar_cron)
        dif=1
    }
diff "$UNIDAD" <(rellenar_serv) > /dev/null \
    || {
        echo "unidad de arranque: distinta (- instalada, + plantilla)"
        diff "$UNIDAD" <(rellenar_serv)
        dif=1
    }
[ $dif = 0 ] && echo "igual que en el repositorio"
exit $dif
