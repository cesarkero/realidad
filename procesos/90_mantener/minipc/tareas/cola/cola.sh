#!/bin/bash
# Cola permanente del mini PC. Recorre ~/trabajos/COLA.txt (un id por linea, en
# orden), ejecuta el primero sin HECHO/ERROR con orden.sh (cerrojo por trabajo),
# reintenta 3 veces con pausa y vuelve a leer la lista cada 5 min: añadir una
# linea = trabajo nuevo. Parada: touch ~/trabajos/PARAR. Cerrojo propio:
# ~/trabajos/.cola.lock
# 2026-11-11: si no hay nada pendiente, corre relleno/relleno.sh (refresco
# ligero, como mucho cada 6 h) y anota "ocioso" en cola.log.
cd ~/trabajos
exec 8> .cola.lock
flock -n 8 || exit 0
while [ ! -f PARAR ]; do
    hecho_algo=0
    while read -r id _; do
        [ -z "$id" ] && continue
        case "$id" in \#*) continue ;; esac
        d=~/trabajos/$id
        [ -f "$d/orden.sh" ] || continue
        [ -f "$d/HECHO" ] || [ -f "$d/ERROR" ] && continue
        n=$(cat "$d/intentos" 2> /dev/null || echo 0)
        if [ "$n" -ge 3 ]; then
            echo "fallo 3 veces $(date -Is)" > "$d/ERROR"
            continue
        fi
        echo $((n + 1)) > "$d/intentos"
        echo "$(date -Is) inicio $id intento $((n + 1))" >> cola.log
        setsid nice -n 10 bash "$d/orden.sh" 8>&-
        rc=$?
        echo "$(date -Is) fin $id rc=$rc" >> cola.log
        hecho_algo=1
        [ $rc -ne 0 ] && sleep 300 8>&-
        [ -f PARAR ] && break
    done < COLA.txt
    if [ $hecho_algo -eq 0 ]; then
        u=$(cat relleno/ultimo 2> /dev/null || echo 0)
        if [ -x relleno/relleno.sh ] && [ $(($(date +%s) - u)) -ge 21600 ]; then
            echo "$(date -Is) ocioso: inicio relleno" >> cola.log
            setsid nice -n 19 bash relleno/relleno.sh 8>&-
            echo "$(date -Is) fin relleno rc=$?" >> cola.log
        else sleep 300 8>&-; fi
    fi
done
