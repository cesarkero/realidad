#!/bin/bash
# Bucle de la cola de medios con las dos GPU (Whisper beam 1 + voces + HECHOS)
# hasta la fecha `cola_medios_fin` de modelo/calendario.csv (vacía = sin fin),
# releída en cada vuelta (cambiarla no exige reiniciar). YouTube: MAX_YT vídeos
# por tanda (procesar.R), pausa entre descargas y, al primer bloqueo,
# yt_pausa() lo corta solo; procesos/10_recoger/yt_probar.sh lo reabre cuando
# vuelve a funcionar. flock -o: la exportación de DICEN en segundo plano no
# hereda el cerrojo. Lo lanza la unidad realidad-cola-medios
# (procesos/90_mantener/arrancar_systemd.sh); registro:
# data/registros/medios/cola.log.
cd "$(dirname "$(readlink -f "$0")")/../.." || exit 1
fin() { awk -F, -v k="$1" '$1 == k {print $2}' modelo/calendario.csv; }
pendientes() {
    python3 -I - << 'PY'
import sqlite3
c = sqlite3.connect('file:data/realidad.sqlite?mode=ro', uri=True,
                    timeout=120)
a = c.execute(
    "select count(*) from pieza where estado='capturar'"
    " and tipo_pieza is not null and url not like '%youtu%'"
).fetchone()[0]
import os
y = 0 if os.path.exists('data/medios/.yt_bloqueo') else c.execute(
    "select count(*) from pieza where estado='capturar'"
    " and tipo_pieza is not null and tipo_pieza != 'mitin'"
    " and url like '%youtu%'"
).fetchone()[0]
b = c.execute(
    "select count(*) from fuente f join pieza p on p.fuente_id=f.id"
    " where p.tipo_pieza is not null"
    " and not exists (select 1 from transcripcion t where t.fuente_id=f.id)"
    " and not exists (select 1 from nube_lote n where n.fuente_id=f.id"
    " and n.estado='subida')"
).fetchone()[0]
print(a+b+y)
PY
}
# b no cuenta las fuentes en nube_lote «subida» (igual que PENDIENTES de
# procesar.R): sin bucles vacíos. Sin pendientes (p. ej. YouTube en pausa) no
# sale: espera 30 min y vuelve a mirar. Sale solo en la fecha de fin, si la hay
# (vacía = sin fin).
while f=$(fin cola_medios_fin) && [[ -z "$f" || "$(date +%F)" < "$f" ]]; do
    n=$(pendientes)
    if [ "$n" -gt 0 ]; then
        echo "$(date -Is) pendientes: $n"
        flock -o -w 3600 data/.cron.lock \
            /usr/bin/Rscript procesos/20_transcribir/procesar.R 200 \
            >> data/registros/medios/cron.log 2>&1
        sleep 120
    else
        pausa=$([ -e data/medios/.yt_bloqueo ] && echo ' (YouTube en pausa)')
        echo "$(date -Is) sin pendientes$pausa; espero 30 min"
        sleep 1800
    fi
done
echo fin
