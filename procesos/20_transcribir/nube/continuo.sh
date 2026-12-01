#!/bin/bash
# Transcripción continua en la nube (2026-11-09; sustituyó a lote.sh y
# lotes.sh, archivados en procesos/99_archivo/20_transcribir/nube/).
# Uso: systemd-run --user --collect --unit=realidad-tarea-nube
#      procesos/20_transcribir/nube/continuo.sh [horas_por_subida]
#      [minimo_en_cola]
#
# En vez de «subir lote → esperar a que la máquina acabe → recoger», cada 10
# min:
#   1. si en pendiente/ quedan menos de MINIMO audios, sube otra tanda de HORAS
#      (nube_lote_preparar): la máquina no se queda sin trabajo ni se reinicia;
#   2. se asegura de que estén encendidas NUBE_MAQUINAS máquinas
#      (procesos/local.env.sh, se relee en cada ciclo;
#      (1 por defecto; con más cuota de GPU, 2…). Si Google paró una (spot o el
#      tope de 8 h), la vuelve a arrancar;
#   3. recoge lo terminado (nube_recoger), sin esperar a que la máquina se
#      apague.
# Los trabajadores se reservan cada audio en el bucket (reserva atómica), así
# que varias máquinas no repiten trabajo. Cada máquina se apaga sola tras 15 min
# sin audios. Para pararlo: touch procesos/20_transcribir/nube/PARAR (acaba el
# ciclo; las máquinas terminan lo que tengan y se apagan solas). Canales primero
# y fuera: modelo/medios/nube.csv (lo lee nube_lote_preparar).
cd "$(dirname "$(readlink -f "$0")")/../../.." || exit 1
HORAS=${1:-30}
MINIMO=${2:-25}
TRAB=${TRAB:-3}
LOG=data/registros/medios/nube.log
[ -f procesos/local.env.sh ] && . procesos/local.env.sh
B=gs://${GCS_BUCKET:-$(gcloud config get-value project 2> \
    /dev/null)-transcribir}
R_INI="devtools::load_all(quiet=TRUE);"
R_INI+=" con <- db_conectar();"
R_INI+=" DBI::dbExecute(con, 'PRAGMA busy_timeout=300000');"
R() { Rscript -e "$R_INI $1" >> $LOG 2>&1; }
estado() { gcloud compute instances list --filter="name=$1" \
    --format="value(status)" 2> /dev/null; }

# una sola copia (2026-11-10)
exec 9> data/.continuo.lock
flock -n 9 || {
    echo "continuo.sh ya corre: salgo"
    exit 0
}
rm -f procesos/20_transcribir/nube/PARAR
echo "$(date -Is) continuo: subidas de $HORAS h si quedan < $MINIMO" \
    "audios · $TRAB trabajadores por máquina" >> $LOG
AGOTADO=0 # instante en que no había nada que subir (se reintenta cada hora)
# tope de arranques de máquina al día (2026-11-25, revisión de seguridad): si el
# trabajador falla en bucle, cada arranque se paga; al pasarlo, continuo se para
# y lo anota por máquina y día (8 h de tope por arranque)
MAX_ARRANQUES=${MAX_ARRANQUES:-6}
DIA=""
ARRANQUES=0
while [ ! -e procesos/20_transcribir/nube/PARAR ]; do
    # NUBE_MAQUINAS se puede cambiar mientras corre
    [ -f procesos/local.env.sh ] && . procesos/local.env.sh
    N=${NUBE_MAQUINAS:-1}
    [[ "$N" =~ ^[1-9]$ ]] || N=1
    PEND=$(gcloud storage ls "$B/pendiente/" 2> /dev/null | grep -vc '/$')
    if [ "$PEND" -lt "$MINIMO" ] \
        && [ $(($(date +%s) - AGOTADO)) -gt 3600 ]; then
        prep="x <- nube_lote_preparar(con, horas = $HORAS);"
        R "$prep if (is.null(x)) quit(status = 3)"
        [ $? -eq 3 ] && AGOTADO=$(date +%s)
        PEND=$(gcloud storage ls "$B/pendiente/" 2> /dev/null | grep -vc '/$')
    fi
    ENCENDIDAS=0
    for i in $(seq 1 "$N"); do
        S=$(estado "transcriptor-$i")
        case "$S" in
            RUNNING | STAGING | PROVISIONING) ENCENDIDAS=$((ENCENDIDAS + 1)) ;;
            *) if [ "$PEND" -gt 0 ]; then
                [ "$(date +%F)" = "$DIA" ] || {
                    DIA=$(date +%F)
                    ARRANQUES=0
                }
                if [ "$ARRANQUES" -ge $((MAX_ARRANQUES * N)) ]; then
                    echo "$(date -Is) TOPE: $ARRANQUES arranques hoy;" \
                        "continuo se para (revisar el trabajador en" \
                        "$B/registro/)" >> $LOG
                    touch procesos/20_transcribir/nube/PARAR
                    break
                fi
                ARRANQUES=$((ARRANQUES + 1))
                echo "$(date -Is) arrancar transcriptor-$i" \
                    "(estaba: ${S:-no existe})" >> $LOG
                procesos/20_transcribir/nube/crear_vm.sh \
                    "transcriptor-$i" "$TRAB" >> "$LOG" 2>&1 \
                    && ENCENDIDAS=$((ENCENDIDAS + 1)) \
                    || echo "$(date -Is) no se pudo arrancar" \
                        "transcriptor-$i (sin L4 libre o sin cuota):" \
                        "se reintenta" >> $LOG
            fi ;;
        esac
    done
    # la carga en la base va aparte (tarda si la tanda local ocupa la base) para
    # no
    # dejar de reintentar el arranque; nunca dos recogidas a la vez (2026-11-10)
    pgrep -f 'nube_recoge[r]\(con\)' > /dev/null || { R "nube_recoger(con)" & }
    HECHO=$(gcloud storage ls "$B/hecho/" 2> /dev/null | grep -c '\.json$')
    if [ "$AGOTADO" -gt 0 ] && [ "$PEND" -eq 0 ] && [ "$ENCENDIDAS" -eq 0 ] \
        && [ "$HECHO" -eq 0 ]; then
        echo "$(date -Is) continuo: no queda nada atrasado que subir" >> $LOG
        break
    fi
    sleep 600
done
rm -f procesos/20_transcribir/nube/PARAR
echo "$(date -Is) continuo terminado" >> $LOG
