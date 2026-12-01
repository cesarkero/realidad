#!/bin/bash
# Segundo carril: CPU pesada, paralelo a cola.sh (descargas con pausa). Lee
# ~/trabajos/COLA_CPU.txt; mismas reglas que cola.sh.
# Cerrojo propio ~/trabajos/.cola_cpu.lock. Parada: touch ~/trabajos/PARAR.
# Registro cola_cpu.log.
cd ~/trabajos
exec 7> .cola_cpu.lock
flock -n 7 || exit 0
while [ ! -f PARAR ]; do
    hecho=0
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
        echo "$(date -Is) inicio $id intento $((n + 1))" >> cola_cpu.log
        setsid nice -n 10 bash "$d/orden.sh" 7>&-
        rc=$?
        echo "$(date -Is) fin $id rc=$rc" >> cola_cpu.log
        hecho=1
        [ $rc -ne 0 ] && sleep 300 7>&-
        [ -f PARAR ] && break
    done < COLA_CPU.txt
    [ $hecho -eq 0 ] && sleep 300 7>&-
done
