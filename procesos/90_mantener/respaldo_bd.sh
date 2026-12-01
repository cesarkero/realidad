#!/bin/bash
# Respaldo diario de la base en otro disco, contra la corrupción
# o la pérdida del disco de trabajo.
#
# 1. Copia en caliente con la API de respaldo de SQLite (instantánea
#    coherente; en WAL no bloquea a quien escribe).
# 2. PRAGMA integrity_check sobre la copia (si falla, no rota nada y avisa).
# 3. Comprime con zstd y la sube al destino como .part; comprueba el sha256
#    leyendo lo escrito y renombra.
# 4. Rotación: 7 diarias, 4 semanales (domingo), 6 mensuales (día 1). Las
#    «hitos» (antes de migraciones) no se rotan.
# Nunca se abre la base sobre la red: allí solo hay ficheros .zst.
# 5. Con cada diaria, el código y las reglas en
#    codigo/realidad_codigo_AAAAMMDD.tar.zst (se guardan 14).
#
# Uso: procesos/90_mantener/respaldo_bd.sh            (cron diario)
#      procesos/90_mantener/respaldo_bd.sh si_toca    (cada hora: solo si la
#          última diaria tiene más de 26 h, p. ej. si el equipo estaba
#          apagado a la hora del cron)
#      procesos/90_mantener/respaldo_bd.sh hito <nombre> (copia que no se rota,
#      p. ej. antes de una migración)
# Parar: touch procesos/PARAR_RESPALDO
# Restaurar: ver LEEME.md en el destino.
# Destinos: procesos/local.env.sh (plantilla local.env.ejemplo.sh).
#   RESPALDO_DEST     carpeta del respaldo; vacía = no se respalda
#   RESPALDO_MONTAJE  punto de montaje que debe estar montado; vacío = no se
#                     comprueba
#   RESPALDO_DRIVE    tercera copia de la diaria; vacía = no se hace
# Cada destino necesita el marcador .realidad_respaldo: sin él no
# se escribe ni se rota allí (la rotación borra los realidad_*.sqlite.zst que
# sobren, y una variable mal puesta borraría lo que no es suyo).
set -uo pipefail
umask 077 # copias y tar solo para el usuario
cd "$(dirname "$(readlink -f "$0")")/../.."
ROOT=$(pwd)
[ -f procesos/local.env.sh ] && . procesos/local.env.sh
DEST=${RESPALDO_DEST:-}
MONTAJE=${RESPALDO_MONTAJE:-}
TMP=$ROOT/data/copias/.respaldo_tmp
LOG=$ROOT/data/registros/respaldo/respaldo.log
mkdir -p "$(dirname "$LOG")" "$TMP"
log() { echo "$(date -Is) $*" | tee -a "$LOG"; }

[ -f procesos/PARAR_RESPALDO ] && {
    log "PARAR_RESPALDO presente: no se hace"
    exit 0
}
if [ -z "$DEST" ]; then
    log "PARADO: falta RESPALDO_DEST en procesos/local.env.sh" \
        "(plantilla: local.env.ejemplo.sh); no se respalda"
    exit 3
fi
if { [ -n "$MONTAJE" ] && ! mountpoint -q "$MONTAJE"; } \
    || [ ! -d "$DEST" ]; then
    log "ERROR: destino no disponible ($DEST); no se respalda"
    exit 3
fi
if [ ! -f "$DEST/.realidad_respaldo" ]; then
    log "PARADO: falta el marcador $DEST/.realidad_respaldo; no se respalda"
    exit 3
fi

modo=${1:-diaria}
nombre=${2:-}
if [ "$modo" = si_toca ]; then
    ultima=$(ls -1t "$DEST"/bd/diaria/realidad_*.sqlite.zst 2> /dev/null \
        | head -1)
    [ -n "$ultima" ] \
        && [ $(($(date +%s) - $(stat -c %Y "$ultima"))) -lt $((26 * 3600)) ] \
        && exit 0
    log "la última diaria tiene más de 26 h: se hace ahora"
    modo=diaria
fi
hoy=$(date +%F)
ts=$(date +%Y%m%d-%H%M)
base="realidad_${ts}"
[ "$modo" = hito ] && {
    [[ "$nombre" =~ ^[a-z0-9_]+$ ]] || {
        log "ERROR: hito necesita nombre [a-z0-9_]"
        exit 2
    }
    base="realidad_${ts}_${nombre}"
}

copia=$TMP/$base.sqlite
rm -f "$TMP"/*.sqlite "$TMP"/*.zst
t0=$(date +%s)
nice -n 10 ionice -c3 python3 -I - "$ROOT/data/realidad.sqlite" "$copia" << \
    'EOF' || {
import sqlite3, sys
s = sqlite3.connect(f"file:{sys.argv[1]}?mode=ro", uri=True, timeout=60)
d = sqlite3.connect(sys.argv[2])
s.backup(d)                     # de una vez: instantánea coherente
d.close(); s.close()
EOF
    log "ERROR: fallo al copiar"
    rm -f "$copia"
    exit 4
}
PY_CHK="import sqlite3,sys; print(sqlite3.connect(sys.argv[1])"
PY_CHK+=".execute('PRAGMA integrity_check').fetchone()[0])"
chk=$(python3 -I -c "$PY_CHK" "$copia" 2>&1)
if [ "$chk" != ok ]; then
    mkdir -p "$ROOT/data/copias/sospechosas"
    mv "$copia" "$ROOT/data/copias/sospechosas/"
    log "ERROR: integrity_check de la copia = $chk" \
        "(guardada en data/copias/sospechosas; no se rota nada)"
    exit 5
fi
tam=$(stat -c %s "$copia")
nice -n 10 zstd -q -T0 -9 --rm "$copia" -o "$TMP/$base.sqlite.zst" || {
    log "ERROR: zstd"
    exit 6
}
sha=$(sha256sum "$TMP/$base.sqlite.zst" | cut -d' ' -f1)

case "$modo" in hito) sub=bd/hitos ;; *) sub=bd/diaria ;; esac
mkdir -p "$DEST/$sub" "$DEST/bd/semanal" "$DEST/bd/mensual"
cp "$TMP/$base.sqlite.zst" "$DEST/$sub/$base.sqlite.zst.part" || {
    log "ERROR: copia al destino"
    exit 7
}
sha2=$(sha256sum "$DEST/$sub/$base.sqlite.zst.part" | cut -d' ' -f1)
[ "$sha" = "$sha2" ] || {
    rm -f "$DEST/$sub/$base.sqlite.zst.part"
    log "ERROR: sha256 distinto en destino"
    exit 8
}
mv "$DEST/$sub/$base.sqlite.zst.part" "$DEST/$sub/$base.sqlite.zst"
echo "$sha  $base.sqlite.zst" > "$DEST/$sub/$base.sqlite.zst.sha256"
# 6. Tercera copia en RESPALDO_DRIVE: la diaria comprimida y
#    comprobada, nunca la base viva (cambia cada minuto y su -wal dejaría
#    copias a medias). Se guardan las 2 últimas. Un fallo aquí se anota pero
#    no invalida el respaldo principal.
DRIVE=${RESPALDO_DRIVE:-}
if [ "$modo" = diaria ] && [ -z "$DRIVE" ]; then
    log "sin RESPALDO_DRIVE en procesos/local.env.sh: sin tercera copia"
elif [ "$modo" = diaria ] && [ ! -f "$DRIVE/.realidad_respaldo" ]; then
    log "ERROR: falta el marcador $DRIVE/.realidad_respaldo: sin tercera copia"
elif [ "$modo" = diaria ]; then
    mkdir -p "$DRIVE"
    if cp "$TMP/$base.sqlite.zst" "$DRIVE/.$base.sqlite.zst.part" \
        && [ "$(sha256sum "$DRIVE/.$base.sqlite.zst.part" | cut -d' ' -f1)" \
            = "$sha" ]; then
        mv "$DRIVE/.$base.sqlite.zst.part" "$DRIVE/$base.sqlite.zst"
        echo "$sha  $base.sqlite.zst" > "$DRIVE/$base.sqlite.zst.sha256"
        ls -1t "$DRIVE"/realidad_*.sqlite.zst \
            | tail -n +3 \
            | while read -r f; do rm -f "$f" "$f.sha256"; done
        log "ok drive $DRIVE/$base.sqlite.zst"
    else
        rm -f "$DRIVE/.$base.sqlite.zst.part"
        log "ERROR: copia en Drive ($DRIVE)"
    fi
fi
zt=$(stat -c %s "$TMP/$base.sqlite.zst")
rm -f "$TMP/$base.sqlite.zst"

if [ "$modo" = diaria ]; then
    # semanal (domingo) y mensual (día 1): copia dentro del destino, sin volver
    # a subir
    if [ "$(date +%u)" = 7 ]; then
        cp "$DEST/$sub/$base.sqlite.zst"{,.sha256} "$DEST/bd/semanal/"
    fi
    if [ "$(date +%d)" = 01 ]; then
        cp "$DEST/$sub/$base.sqlite.zst"{,.sha256} "$DEST/bd/mensual/"
    fi
    rota() {
        ls -1t "$1"/realidad_*.sqlite.zst 2> /dev/null \
            | tail -n +$(($2 + 1)) \
            | while read -r f; do rm -f "$f" "$f.sha256"; done
    }
    rota "$DEST/bd/diaria" 7
    rota "$DEST/bd/semanal" 4
    rota "$DEST/bd/mensual" 6
    # código, reglas y notas (pocos MB): un fallo aquí se anota pero no invalida
    # la copia de la base
    mkdir -p "$DEST/codigo"
    cod="$DEST/codigo/realidad_codigo_$(date +%Y%m%d).tar.zst"
    if {
        git ls-files -co --exclude-standard
        find notas .claude/agents -type f
        ls bitacora.md
        true
    } 2> /dev/null \
        | tar -cf - -T - \
        | zstd -q -T0 -9 > "$cod.part" \
        && mv "$cod.part" "$cod"; then
        ls -1t "$DEST"/codigo/realidad_codigo_*.tar.zst \
            | tail -n +15 \
            | xargs -r rm -f
        mb_cod=$(($(stat -c %s "$cod") / 1048576))
        log "ok código $(basename "$cod") · $mb_cod MB"
    else
        rm -f "$cod.part"
        log "ERROR: copia del código"
    fi
fi
CAB="fecha_hora,modo,fichero,bytes_sqlite,bytes_zst,sha256,integrity_check"
CAB+=",segundos"
[ -f "$DEST/bd/registro.csv" ] || echo "$CAB" > "$DEST/bd/registro.csv"
seg=$(($(date +%s) - t0))
echo "$(date -Is),$modo,$sub/$base.sqlite.zst,$tam,$zt,$sha,$chk,$seg" \
    >> "$DEST/bd/registro.csv"
log "ok $modo $sub/$base.sqlite.zst · $((tam / 1048576)) MB →" \
    "$((zt / 1048576)) MB · $seg s"
