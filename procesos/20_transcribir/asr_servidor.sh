#!/bin/bash
# Servidor de ASR de una GPU: dos procesos, uno con Whisper y otro con pyannote,
# cada uno cargado una vez (procesos/20_transcribir/asr_servidor.py; medidas y
# decisión en notas/plan_optimizacion.md, 2026-11-11).
# Lo lanzan las unidades realidad-asr0 y realidad-asr1
# (procesos/90_mantener/arrancar_systemd.sh).
# Parar:  touch procesos/PARAR_ASR.<gpu> (o procesos/PARAR_ASR, todas): acaban
#         lo que tienen en curso;
#         los clientes (procesos/20_transcribir/transcribir.py,
#         procesos/20_transcribir/diarizar.py) vuelven a cargar el modelo ellos
#         solos.
# Registro: data/registros/medios/asr_servidor.<gpu>.log · Estado:
#           data/.asr_gpu<gpu>.<carril>.estado.json
cd "$(dirname "$(readlink -f "$0")")/../.." || exit 1
G=${1:?falta la GPU (0 o 1)}
export CUDA_VISIBLE_DEVICES=$G HF_HUB_OFFLINE=1
# cada carril con su cerrojo; la parada se borra solo con un cerrojo cogido (si
# ya corre, no se le quita). Espera hasta 2 min: tras un reinicio, el proceso
# anterior tarda en soltarlo (2026-11-30: con -n salía sin registro).
for C in whisper voces; do
    orden="rm -f procesos/PARAR_ASR.$G;"
    orden+=" exec .venv/bin/python -I procesos/20_transcribir/asr_servidor.py"
    orden+=" $G $C"
    flock -w 120 -E 75 data/.asr_servidor.lock.$G.$C bash -c "$orden" \
        >> data/registros/medios/asr_servidor.$G.log 2>&1 &
done
for _ in whisper voces; do
    wait -n
    [ $? -eq 75 ] && echo "$(date "+%F %T") [gpu$G] cerrojo ocupado" \
        >> data/registros/medios/asr_servidor.$G.log
done
