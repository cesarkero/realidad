#!/bin/bash
# Lee Telegram (t.me/s/<canal>) y Bluesky (API pública) de los emisores de
# mítines cada 3 h (2026-11-10; aprobado por el usuario). Solo metadatos.
# procesos/10_recoger/emisores_leer.R (emisores_leer(), R/emisores_leer.R; antes
# emisores_leer.py, ronda 4 del 2026-11-24) respeta la pausa .bloqueo (403/429).
# Parar: touch fuentes/EMISORES/PARAR (el bucle sale al despertar). Hasta la
# fecha `emisores_fin` de modelo/calendario.csv (vacía = sin fin; releída en
# cada vuelta). Lo lanza la unidad realidad-emisores
# (procesos/90_mantener/arrancar_systemd.sh); registro:
# fuentes/EMISORES/bucle.log.
cd "$(dirname "$(readlink -f "$0")")/../.." || exit 1
mkdir -p fuentes/EMISORES
exec 9> fuentes/EMISORES/.bucle.lock
flock -n 9 || {
    echo "ya corre"
    exit 0
}
rm -f fuentes/EMISORES/PARAR
fin() { awk -F, -v k="$1" '$1 == k {print $2}' modelo/calendario.csv; }
# 2026-11-24: al arrancar (p. ej. tras reiniciar la unidad), espera a que pasen
# 3 h desde la última pasada (mensajes.csv)
ult=$(stat -c %Y fuentes/EMISORES/mensajes.csv 2> /dev/null || echo 0)
while [ ! -e fuentes/EMISORES/PARAR ] \
    && [ $(($(date +%s) - ult)) -lt 10800 ]; do sleep 300; done
# sin fecha (vacía) = sin fin
while [ ! -e fuentes/EMISORES/PARAR ] && f=$(fin emisores_fin) \
    && [[ -z "$f" || "$(date +%F)" < "$f" ]]; do
    echo "$(date '+%F %T') pasada"
    flock -n fuentes/EMISORES/.lock Rscript \
        procesos/10_recoger/emisores_leer.R 2>&1 | tail -3
    # 36 x 5 min = 3 h
    for _ in $(seq 1 36); do
        [ -e fuentes/EMISORES/PARAR ] && break
        sleep 300
    done
done
echo "$(date '+%F %T') parado"
