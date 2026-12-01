#!/bin/bash
# Senado de noche (2026-11-14, asistente:claude). El robots.txt del Senado pide
# Crawl-delay 60 y visitas solo de 02:00 a 06:00. senado_actualizar() (senadores
# y Diarios de Sesiones nuevos) salía del diario, que corre de 7 a 23 h con 1 s
# de pausa: incumplía las dos cosas. Ahora corre aquí, una vez por noche a
# partir de las 02:10, con .SENADO_PAUSA = 60 (R/conector_senado.R) y un tope
# que acaba antes de las 06:00.
# Lo lanza la unidad realidad-senado (procesos/90_mantener/arrancar_systemd.sh);
# registro: fuentes/SENADO/noche.log. Parar: touch fuentes/SENADO/.parar_noche
cd "$(dirname "$(readlink -f "$0")")/../.." || exit 1
exec 9> data/.senado_noche.lock
flock -n 9 || exit 0
R_SENADO='suppressMessages(devtools::load_all(quiet = TRUE));'
R_SENADO+=' source("procesos/_params.R"); con <- db_conectar();'
R_SENADO+=' DBI::dbExecute(con, "PRAGMA busy_timeout = 120000");'
R_SENADO+=' senado_actualizar(con, dir = "fuentes/SENADO",'
R_SENADO+=' legislatura = LEGISLATURA)'
while [ ! -e fuentes/SENADO/.parar_noche ]; do
    # esperar a las 02:10 del día siguiente (o de hoy si aún no han dado)
    dia=$([ "$(date +%H%M)" -lt 0210 ] && echo today || echo tomorrow)
    objetivo=$(date -d "$dia 02:10" +%s)
    while [ "$(date +%s)" -lt "$objetivo" ] \
        && [ ! -e fuentes/SENADO/.parar_noche ]; do sleep 300; done
    [ -e fuentes/SENADO/.parar_noche ] && break
    # hasta las 05:50 como mucho
    tope=$(($(date -d "today 05:50" +%s) - $(date +%s)))
    echo "$(date -Is) senado_actualizar (tope ${tope} s)"
    timeout "$tope" /usr/bin/Rscript -e "$R_SENADO" \
        && echo "$(date -Is) hecho" \
        || echo "$(date -Is) terminó con error o por tope"
done
echo "$(date -Is) fin"
