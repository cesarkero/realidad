#!/bin/bash
# Estado del mini PC: una línea por trabajo + una de máquina. Lo ejecuta el PC
# principal.
#   procesos/90_mantener/minipc/estado.sh
# Alias ssh: MINIPC_SSH en procesos/local.env.sh; sin él no se conecta.
RAIZ="$(cd "$(dirname "$(readlink -f "$0")")/../../.." && pwd)"
[ -f "$RAIZ/procesos/local.env.sh" ] && . "$RAIZ/procesos/local.env.sh"
[ -n "${MINIPC_SSH:-}" ] || {
    echo "minipc: SIN MINIPC_SSH"
    exit 1
}
# Carpeta de trabajos remota (relativa al home): MINIPC_TRABAJOS, por defecto
# «trabajos».
# Va como argumento de bash -s, entre comillas; el heredoc es literal.
ssh -o ConnectTimeout=8 -o BatchMode=yes "$MINIPC_SSH" \
    bash -s -- "${MINIPC_TRABAJOS:-trabajos}" << 'REMOTO' || {
cd -- "$HOME/$1" 2> /dev/null || {
    echo "sin carpeta de trabajos"
    exit 0
}
# CPU % y red entre dos lecturas separadas 1 s
c1=$(awk '/^cpu /{print $2+$3+$4+$6+$7+$8, $2+$3+$4+$5+$6+$7+$8}' /proc/stat)
r1=$(awk -F'[: ]+' 'NR>2 && $2!="lo"{s+=$3} END{print s+0}' /proc/net/dev)
sleep 1
c2=$(awk '/^cpu /{print $2+$3+$4+$6+$7+$8, $2+$3+$4+$5+$6+$7+$8}' /proc/stat)
r2=$(awk -F'[: ]+' 'NR>2 && $2!="lo"{s+=$3} END{print s+0}' /proc/net/dev)
cpupct=$(echo "$c1 $c2" \
    | awk '{d=$4-$2; v=0; if (d>0) v=100*($3-$1)/d; printf "%.0f", v}')
red=$(echo "$r1 $r2" | awk '{printf "%.2f", ($2-$1)/1048576}')
nproc_act=$(for d in */; do
    [ -f "${d}orden.sh" ] && ! [ -f "${d}HECHO" ] && ! [ -f "${d}ERROR" ] \
        && ! flock -n "${d}.lock" true 2> /dev/null && echo x
done | wc -l)
cpu=$(awk '{printf "%.1f", $1}' /proc/loadavg)
n=$(nproc)
ram=$(free -m | awk '/Mem/{printf "%d/%dMB", $3, $2}')
disco=$(df -BG --output=avail ~ | tail -1 | tr -d ' G')
parar=$([ -f PARAR ] && echo SI || echo no)
echo "MAQUINA cpu=${cpupct}% carga=$cpu/$n red_mbs=$red" \
    "trabajos_activos=$nproc_act ram=$ram disco_libre=${disco}GB parar=$parar"
for d in */; do
    id=${d%/}
    [ -f "$id/orden.sh" ] || continue
    if [ -f "$id/HECHO" ]; then
        e=HECHO
    elif [ -f "$id/ERROR" ]; then
        e=ERROR
    elif flock -n "$id/.lock" true 2> /dev/null; then
        e=PARADO
    else
        e=CORRIENDO
    fi
    npdf=$(ls "$id"/salida 2> /dev/null | grep -vc '\.tmp$')
    mb=$(du -sm "$id" | cut -f1)
    err=$(grep -c -E ' (403|429|5[0-9][0-9]) ' "$id/trabajo.log" 2> /dev/null)
    err=${err:-0}
    # edad = último cambio de cualquier fichero del trabajo (el log puede
    # llamarse trabajo.log, peinar.log...); sin dato -> vacío
    ult=$(find "$id" -type f -printf '%T@\n' 2> /dev/null \
        | sort -n | tail -1 | cut -d. -f1)
    if [ -n "$ult" ] && [ "$ult" -gt 0 ]; then
        edad=$((($(date +%s) - ult) / 60))
    else
        edad=""
    fi
    # hechos = peticiones registradas (registro_peticiones.csv sin cabecera), si
    # el trabajo lo escribe
    hechos=$(cat "$id"/registro_peticiones.csv "$id"/*/registro_peticiones.csv \
        "$id"/*/*/registro_peticiones.csv 2> /dev/null | wc -l)
    [ "$hechos" -gt 0 ] && hechos=$((hechos - 1)) && hx=" hechos=$hechos" \
        || hx=""
    colg=""
    [ "$e" = CORRIENDO ] && [ -n "$edad" ] && [ "$edad" -gt 30 ] \
        && colg=" COLGADO?"
    echo "$id estado=$e$colg ficheros=$npdf${hx} tam=${mb}MB" \
        "http_err=$err ult_log=${edad:+hace_${edad}min}"
    # causa de un ERROR: primera línea de NOTA
    [ "$e" = ERROR ] && [ -f "$id/NOTA" ] \
        && echo "NOTA $id $(head -n1 "$id/NOTA" | cut -c1-200)"
done
REMOTO
    echo "minipc: SIN CONEXION"
    exit 1
}
