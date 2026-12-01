#!/bin/bash
# Tarea de cada hora: AHORA (diario.R hora), publicación en el servidor
# (publicar_hora.sh) y Wayback (diario.R wayback), en ese orden.
# La lanzan el cron (minuto 5) y la unidad de arranque nada más encender el
# equipo (procesos/90_mantener/programacion/).
#
# Cerrojo data/.hora.lock: si ya corre otra, sale sin hacer nada. Los procesos
# hijos no heredan el cerrojo («flock -o»). Sin «set -e» a propósito: un paso
# que falla no para los siguientes, pero deja su código en su registro.
set -u
YO=$(readlink -f "$0")
cd "$(dirname "$YO")/../.." || exit 1
# dentro del cerrojo solo si lo tomó el proceso padre (flock, con el PID de
# esta misma llamada): una variable heredada no basta para saltarlo
if [ "${TAREA_HORA_CERROJO:-}" != "$PPID" ]; then
    TAREA_HORA_CERROJO=$$ exec flock -n -o data/.hora.lock "$YO" "$@"
fi
# paso <registro> <nombre> <orden…>: ejecuta y, si falla, lo apunta
paso() {
    local log=$1 nombre=$2
    shift 2
    "$@" >> "$log" 2>&1 \
        || echo "$(date -Is) tarea_hora: $nombre acabó con código $?" >> "$log"
}
paso data/registros/medios/cron.log "diario.R hora" \
    /usr/bin/Rscript procesos/40_publicar/diario.R hora
paso data/registros/medios/publicar.log "publicar_hora.sh" \
    procesos/40_publicar/publicar_hora.sh
paso data/registros/medios/cron.log "diario.R wayback" \
    /usr/bin/Rscript procesos/40_publicar/diario.R wayback
