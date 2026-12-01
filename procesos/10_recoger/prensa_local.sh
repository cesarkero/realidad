#!/bin/bash
# Prensa local y regional: recoge la pasada anterior del mini PC y lanza la
# siguiente (una vez al día; lo llama procesos/40_publicar/diario.R).
# El mini PC solo escribe ficheros (XML con sha256 + titulares_AAAAMMDD.tsv);
# aquí se traen comprimidos a data/minipc/prensa_local/.
# Catálogo: modelo/prensa/catalogo_local.csv (estado=permitido). Si el mini PC
#           no responde, no hace nada.
# Alias ssh del mini PC: MINIPC_SSH en procesos/local.env.sh (excluido del
# repositorio; 2026-11-17).
cd "$(dirname "$(readlink -f "$0")")/../.." || exit 1
[ -f procesos/local.env.sh ] && . procesos/local.env.sh
MP=${MINIPC_SSH:-}
[ -n "$MP" ] || {
    echo "prensa_local: sin MINIPC_SSH en procesos/local.env.sh; nada que hacer"
    exit 0
}
D=data/minipc/prensa_local
mkdir -p "$D"
ssh -o ConnectTimeout=8 -o BatchMode=yes "$MP" 'true' 2> /dev/null || {
    echo "prensa_local: mini PC sin respuesta"
    exit 0
}
# HECHO solo se borra si la recogida salió bien (2026-11-30); si falla, la
# pasada se recoge la próxima vez
if ssh "$MP" 'test -f ~/trabajos/prensa_local/HECHO'; then
    if rsync -az --remove-source-files "$MP":trabajos/prensa_local/salida/ \
        "$D"/; then
        ssh "$MP" 'rm -f ~/trabajos/prensa_local/HECHO'
        echo "prensa_local: recogido en $D"
    else
        echo "prensa_local: falló la recogida; se reintenta la próxima vez"
    fi
fi
ssh "$MP" 'mkdir -p ~/trabajos/prensa_local/salida'
rsync -az procesos/90_mantener/minipc/tareas/prensa_local/bajar.py \
    procesos/90_mantener/minipc/tareas/prensa_local/orden.sh \
    "$MP":trabajos/prensa_local/
rsync -az modelo/prensa/catalogo_local.csv \
    "$MP":trabajos/prensa_local/catalogo.csv
# ssh junta sus argumentos con espacios
ssh "$MP" 'cd ~/trabajos/prensa_local && chmod +x orden.sh' \
    '&& (setsid nohup nice -n 10 ./orden.sh >/dev/null 2>&1 &)'
echo "prensa_local: pasada lanzada"
