#!/bin/bash
# Retranscripción con GPU de vast.ai: el cargador de R (elige, reserva y carga
# en la base). Ver procesos/20_transcribir/rehacer_vast.R. Lanzar (con el
# orquestador ya en marcha o justo después; espera hasta 15 min a su latido):
#   systemd-run --user --collect --unit=realidad-tarea-rehacer-vast \
#       -p WorkingDirectory="$PWD" procesos/20_transcribir/rehacer_vast.sh \
#       [trabajador=v1] [en_vuelo=12] [max=0]
#   procesos/20_transcribir/vast_lanzar.sh
#   procesos/20_transcribir/vast_rehacer.py --maquinas 4 --tope-usd 8
#   --tope-horas 12 --fondo
# Parar:  touch procesos/PARAR_REHACER.<trabajador> (o PARAR_REHACER, todos,
#         también los locales)
cd "$(dirname "$(readlink -f "$0")")/../.." || exit 1
N=${1:-v1}
V=${2:-12}
M=${3:-0}
rm -f procesos/PARAR_REHACER.$N
mkdir -p data/medios/rehacer data/vast/cola/en_curso
flock -n data/.rehacer.lock.$N nice -n 5 /usr/bin/Rscript \
    procesos/20_transcribir/rehacer_vast.R "$N" "$V" "$M" >> \
    data/medios/rehacer/rehacer.out 2>&1
