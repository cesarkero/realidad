#!/bin/bash
# Arranca los servicios locales del proyecto como unidades de systemd --user:
# sobreviven a los reinicios de la sesión de Claude Code y de VS Code (con
# setsid nohup morían con ella).
# Idempotente: no relanza lo que ya está activo.
# Ver estado: systemctl --user list-units 'realidad-*' Parar:
# procesos/90_mantener/parar_todo.sh, o systemctl --user stop realidad-<nombre>
# Con nombres, arranca solo esas unidades y no toca los marcadores
# PARAR: así relanzan procesos/90_mantener/vigia.py y
# procesos/10_recoger/yt_probar.sh (`bash
# procesos/90_mantener/arrancar_systemd.sh cola-medios`). La retranscripción
# (rehacer1, rehacer2), el etiquetador (etiquetar) y la web local y la
# beta (web-lan, web-wg, web-beta) solo con nombre.
# Sin la nube (gasto) ni el BORME: se lanzan a mano si hacen falta.
# Direcciones y puertos: de procesos/local.env.sh (excluido del
# repositorio; plantilla local.env.ejemplo.sh).
cd "$(dirname "$(readlink -f "$0")")/../.." || exit 1
R=$(pwd)
# desde cron (vigía, diario) no viene definido
export XDG_RUNTIME_DIR="${XDG_RUNTIME_DIR:-/run/user/$(id -u)}"
SOLO=" $* "
[ -f procesos/local.env.sh ] && . procesos/local.env.sh
: "${WEB_IP_LAN:=127.0.0.1}" "${WEB_IP_WG:=}" "${WEB_PUERTO:=8000}" \
    "${BETA_IP:=127.0.0.1}" "${BETA_PUERTO:=8001}" "${ETIQUETAR_PUERTO:=8002}"
# Configuración local de la web: datos/monitor_conf.json y
# datos/peticiones_conf.json, que lee la web servida en casa (nunca se publican:
# publicar_minipc.sh y publicar_hora.sh los excluyen). Salen de local.env.sh;
# sin puerto de propuestas no hay peticiones_conf.json y el formulario abre el
# correo, como en la web pública.
conf_web() { # $1 nombre  $2 contenido (vacío = quitarlo)
    local d
    for d in web/datos web/_site/datos; do
        [ -d "$d" ] || continue
        if [ -z "$2" ]; then
            rm -f "$d/$1"
        elif [ "$(cat "$d/$1" 2> /dev/null)" != "$2" ]; then
            printf '%s\n' "$2" > "$d/$1"
        fi
    done
}
MON_PUERTO=${MONITOR_URL:-http://127.0.0.1:8003}
MON_PUERTO=${MON_PUERTO##*:}
MON_PUERTO=${MON_PUERTO%%/*}
conf_web monitor_conf.json "{\"monitor\": \"http://$WEB_IP_LAN:$MON_PUERTO\"}"
PET_URL="http://$WEB_IP_LAN:$PETICIONES_PUERTO"
conf_web peticiones_conf.json \
    "${PETICIONES_PUERTO:+{\"recepcion\": \"$PET_URL\"\}}"
# Carpeta privada: claves y datos privados fuera del repositorio y
# de Insync; se pasa a todas las unidades.
PRIV="${REALIDAD_PRIVADO:-$HOME/.realidad-privado}"
uni() { # $1 nombre  $2… orden (bash -c)
    [ "$SOLO" = "  " ] || [[ "$SOLO" == *" $1 "* ]] || return 0
    local n="realidad-$1"
    shift
    if systemctl --user is-active --quiet "$n"; then
        echo "   ya activo: $n"
    else
        systemctl --user reset-failed "$n" 2> /dev/null
        systemd-run --user --collect --quiet --unit="$n" \
            -p WorkingDirectory="$R" -p Environment="REALIDAD_PRIVADO=$PRIV" \
            bash -c "$*" \
            && echo "   lanzado: $n"
    fi
}
[ $# -eq 0 ] && rm -f procesos/PARAR_MONITOR procesos/PARAR_ASR \
    procesos/PARAR_ASR.* procesos/PARAR_CPU procesos/PARAR_COLA \
    data/medios/mitines_yt.PARAR fuentes/EMISORES/PARAR
# Caja del mini PC (fase 2): lo que recogió mientras el PC estaba
# apagado entra en la base antes de la cola de medios; si falla o tarda, se
# sigue (la caja queda para la próxima vez: importar dos veces no duplica)
# (solo sin nombres; antes, con nombres, avisaba de «no importada» sin
# haberlo intentado)
if [ $# -eq 0 ]; then
    timeout 600 \
        procesos/90_mantener/minipc/autonomo/importar_caja.sh --aplicar \
        >> data/registros/medios/minipc_caja.log 2>&1 \
        || echo "   caja del mini PC: no importada (ver minipc_caja.log)"
fi
# uni junta sus argumentos con espacios: cada orden, partida en trozos
# La web local, por WireGuard y la beta, solo con nombre desde el 2026-12-02
# (usuario: «por defecto ya no es necesario que la web esté lanzada en local
# […] lo mismo para la beta»): `arrancar_systemd.sh web-lan web-wg web-beta`.
if [ $# -gt 0 ]; then
    uni web-lan "cd web && exec python3 -m http.server $WEB_PUERTO" \
        "--bind $WEB_IP_LAN --directory _site"
    [ -n "$WEB_IP_WG" ] \
        && uni web-wg "cd web && exec python3 -m http.server $WEB_PUERTO" \
            "--bind $WEB_IP_WG --directory _site"
    uni web-beta "cd web && exec python3 -m http.server $BETA_PUERTO" \
        "--bind $BETA_IP --directory ../sitio_beta"
fi
uni monitor "exec python3 -I procesos/90_mantener/monitor.py" \
    ">> data/registros/medios/monitor.log 2>&1"
uni peticiones "mkdir -p '$PRIV/PETICIONES'" \
    "&& exec python3 -I procesos/80_atender/peticiones.py" \
    ">> '$PRIV/PETICIONES/servicio.log' 2>&1"
uni verificador "exec .venv/bin/python -I procesos/30_analizar/verificador.py" \
    ">> data/verificador/servicio.log 2>&1"
uni cola-cpu "exec procesos/30_analizar/cola_cpu.sh" \
    ">> data/registros/cpu/cola_cpu.log 2>&1"
uni asr0 "exec procesos/20_transcribir/asr_servidor.sh 0"
uni asr1 "exec procesos/20_transcribir/asr_servidor.sh 1"
uni cola-medios "exec procesos/20_transcribir/cola_medios.sh" \
    ">> data/registros/medios/cola.log 2>&1"
uni mitines-yt "exec Rscript procesos/10_recoger/mitines_yt.R" \
    ">> data/registros/medios/mitines_yt.out 2>&1"
uni emisores "exec procesos/10_recoger/emisores_bucle.sh" \
    ">> fuentes/EMISORES/bucle.log 2>&1"
uni senado "exec procesos/10_recoger/senado_noche.sh" \
    ">> fuentes/SENADO/noche.log 2>&1"
# solo con nombre: la retranscripción (terminada; el vigía la relanza si
# aparece una lista nueva) y el etiquetador de SOCIAL-LAB y de la revisión al
# azar (escucha en la LAN y en WireGuard; sin uso desde el 13-11, así que no
# arranca con el resto desde el 2026-11-30)
if [ $# -gt 0 ]; then
    uni etiquetar "exec python3 -I procesos/30_analizar/etiquetar.py" \
        "$ETIQUETAR_PUERTO"
    uni rehacer1 "exec procesos/20_transcribir/rehacer_asr.sh 1 0"
    uni rehacer2 "exec procesos/20_transcribir/rehacer_asr.sh 2 1"
    exit 0
fi
