#!/bin/bash
# Cola de CPU en baja carga (2026-11-10). Sin coste: solo CPU local, sin red
# nueva ni API. Arranca una tarea cuando: hora 19:00–07:59 o carga(1 min) < 12,
# y siempre carga < 16. Una tarea a la vez, nice 19 + ionice idle, cada tarea
# como mucho una vez al día.
#   Lo lanza la unidad realidad-cola-cpu (procesos/90_mantener/
#   arrancar_systemd.sh); registro: data/registros/cpu/cola_cpu.log
#   Parar:  touch procesos/PARAR_CPU   (termina la tarea en curso y sale)
cd "$(dirname "$(readlink -f "$0")")/../.." || exit 1
mkdir -p data/registros/cpu/hecho
exec 8> data/.cpu.lock
flock -n 8 || {
    echo "cola_cpu.sh ya corre: salgo"
    exit 0
}
rm -f procesos/PARAR_CPU
NUCLEOS=$(nproc)

carga() { awk '{print int($1)}' /proc/loadavg; }
ventana() {
    local h=$((10#$(date +%H)))
    [ "$h" -ge 19 ] || [ "$h" -lt 8 ]
}
puede() {
    local c
    c=$(carga)
    [ "$c" -lt 16 ] && { ventana || [ "$c" -lt 12 ]; }
}
hecha() { [ -f "data/registros/cpu/hecho/$1.$(date +%F)" ]; }
R_INI="devtools::load_all(quiet=TRUE);"
R_INI+=" con <- db_conectar();"
R_INI+=" DBI::dbExecute(con, 'PRAGMA busy_timeout=300000');"
R_INI+=" options(mc.cores = 4);"
R1() { nice -n 19 ionice -c3 /usr/bin/Rscript -e "$R_INI $1"; }

# --- tareas, en orden de utilidad -------------------------------------------
# 2026-11-30: sale la carga de Diarios XIV y anteriores
# (procesos/10_recoger/congreso_diarios_historicos.R): hecha, 763 de 781 PDF;
# los 18 restantes no dan turnos y se repasaban cada noche sin cargar nada
# anuncios frente a voto, mismo día, contraste por contexto, promesas
t_verdad_recalculo() {
    local x="contraste_anunciado_votado(con, nucleos = 4);"
    x+=" contraste_anuncio_mismo_dia(con); contraste_auto(con);"
    x+=" promesas_detectar(con, nucleos = 4); promesas_comprobar(con)"
    R1 "$x"
}
# Declaraciones de Intereses nuevas sin OCR (sale enseguida si no hay)
t_intereses_ocr() {
    R1 "print(intereses_cargar(con, procesos = 4))"
}
TAREAS="verdad_recalculo intereses_ocr"
# -----------------------------------------------------------------------------

while [ ! -f procesos/PARAR_CPU ]; do
    for t in $TAREAS; do
        [ -f procesos/PARAR_CPU ] && break
        hecha "$t" && continue
        puede || break
        echo "$(date -Is) empieza $t (carga $(carga)/$NUCLEOS)"
        if "t_$t"; then
            touch "data/registros/cpu/hecho/$t.$(date +%F)"
            echo "$(date -Is) fin $t"
        else echo "$(date -Is) ERROR $t (se reintenta en la próxima vuelta)"; fi
    done
    find data/registros/cpu/hecho -type f -mtime +7 -delete
    sleep 600
done
echo "$(date -Is) parada pedida: salgo"
