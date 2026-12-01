#!/bin/bash
# Prueba de YouTube mientras dura la pausa (2026-11-13, usuario: opción 1;
# asistente:claude). La llama procesos/40_publicar/diario.R cada hora y prueba
# cada 3 h como mínimo (desde el 2026-11-17; antes, una vez al día). El
# «bloqueo» de YouTube es un 403 al bajar el audio (falta el permiso que genera
# el navegador), no un veto de la IP. En vez de esperar 7 días a ciegas: se
# actualiza yt-dlp y se piden 3 s de audio de UN vídeo ya archivado. Si
# funciona, se levanta la pausa (se borra el marcador; la hora queda en
# data/registros/medios/yt_prueba.log) y se arranca la cola de medios si no
# corre. Sin cookies, sin cuenta, sin complementos que imiten al navegador
# (regla del proyecto). Una sola petición por prueba.
cd "$(dirname "$(readlink -f "$0")")/../.." || exit 1
M=data/medios # marcas de YouTube (2026-11-24: antes fuentes/MEDIOS)
MARCA=$M/.yt_bloqueo
LOG=data/registros/medios/yt_prueba.log
[ -e "$MARCA" ] || exit 0
HOY=$(date +%F)
# 2026-11-17 (usuario: «los bloqueos me parecen excesivos»): cada 3 h como
# mínimo (antes, una vez al día por versión).
ULT=$(stat -c %Y "$M/.yt_prueba" 2> /dev/null || echo 0)
[ $(($(date +%s) - ULT)) -lt 10800 ] && exit 0 # probado hace menos de 3 h
# yt-dlp se actualiza solo cuando toca probar (2026-11-30; antes, en cada
# llamada del diario mientras durase la pausa)
.venv/bin/pip install -q -U --pre yt-dlp > /dev/null 2>&1
VER=$(.venv/bin/yt-dlp --version 2> /dev/null)
URL=$(head -1 modelo/medios/yt_prueba.txt)
T=$(mktemp -d)
# deno del entorno, como .venv_bin()
export PATH="$PWD/.venv/bin:$PATH"
if timeout 180 .venv/bin/yt-dlp -q --no-warnings --no-playlist -f \
    "worstaudio/worst" \
    --download-sections "*0-3" -o "$T/p.%(ext)s" "$URL" > "$T/salida" 2>&1 \
    && ls "$T"/p.* > /dev/null 2>&1; then
    # se borra (2026-11-25; antes se renombraba con la fecha): la hora queda
    # en el registro
    rm -f "$MARCA"
    echo "$(date -Is) yt-dlp $VER: prueba OK, pausa levantada" >> "$LOG"
    # si la unidad de la cola no está activa, se arranca (idempotente;
    # 2026-11-19: por systemd, ya no con setsid)
    bash procesos/90_mantener/arrancar_systemd.sh cola-medios >> "$LOG" 2>&1
else
    causa=$(grep -m1 -o 'HTTP Error [0-9]*[^|]*' "$T/salida" \
        || tail -c 160 "$T/salida" | tr '\n' ' ')
    echo "$(date -Is) yt-dlp $VER: sigue fallando: $causa" >> "$LOG"
fi
echo "$HOY $VER" > "$M/.yt_prueba"
rm -rf "$T"
