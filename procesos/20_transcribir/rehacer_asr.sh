#!/bin/bash
# Retranscripción de lo que salió sin puntuar (2026-11-10). Ver
# procesos/20_transcribir/rehacer_asr.R.
# Lanzar: procesos/90_mantener/arrancar_systemd.sh rehacer1 rehacer2
#         (unidades realidad-rehacer1: trabajador 1 en la GPU 0, y
#         realidad-rehacer2: trabajador 2, que cede ante la cola, en la GPU 1;
#         el vigía las relanza si aparece una lista nueva). A mano:
#         procesos/20_transcribir/rehacer_asr.sh [trabajador=1] [gpu=la más
#         libre]
# Parar:  touch procesos/PARAR_REHACER (todos) o procesos/PARAR_REHACER.<n>
#         (uno); acaban la fuente en curso
cd "$(dirname "$(readlink -f "$0")")/../.." || exit 1
N=${1:-1}
G=${2:-}
rm -f procesos/PARAR_REHACER procesos/PARAR_REHACER.$N
mkdir -p data/medios/rehacer
flock -n data/.rehacer.lock.$N nice -n 5 /usr/bin/Rscript \
    procesos/20_transcribir/rehacer_asr.R "$N" "$G" >> \
    data/medios/rehacer/rehacer.out 2>&1
