#!/bin/bash
# Parar los procesos locales del proyecto (sobre systemd; la
# versión del 10-11 mandaba señales a mano).
# Uso (en tu terminal): procesos/90_mantener/parar_todo.sh
# Volver a arrancar: procesos/90_mantener/arrancar_systemd.sh (borra los
# marcadores).
# Los que tienen marcador PARAR acaban lo que tienen en curso y salen solos;
# con el marcador, el vigía tampoco los relanza.
# La cola de medios no tiene marcador propio: se para ya y la tanda a medias se
# repite al volver. Nada pierde trabajo hecho.
cd "$(dirname "$(readlink -f "$0")")/../.."
export XDG_RUNTIME_DIR="${XDG_RUNTIME_DIR:-/run/user/$(id -u)}"
echo "1) Parada ordenada: ASR, cola de CPU, monitor, retranscripción," \
    "mítines de YouTube y emisores"
touch procesos/PARAR_COLA procesos/PARAR_ASR procesos/PARAR_CPU \
    procesos/PARAR_MONITOR procesos/PARAR_REHACER \
    data/medios/mitines_yt.PARAR fuentes/EMISORES/PARAR
echo "2) Cola de medios (bucle y tanda en curso)"
systemctl --user stop realidad-cola-medios 2> /dev/null && echo "   parada"
echo "3) Siguen (webs, propuestas, verificador, Senado, tareas y los" \
    "que aún acaban su trabajo):"
systemctl --user list-units 'realidad-*' --no-legend --plain \
    | awk '{print "   " $1}'
echo "   Para uno: systemctl --user stop <unidad>"
