#!/bin/bash
# Relleno de baja prioridad (lo lanza cola.sh solo cuando no hay nada pendiente,
# como mucho cada 6 h): refresca lo reciente de fuentes ya aprobadas. Sin
# claves, sin base. Sale a ~/trabajos/relleno/AAAAMMDD_HHMM/.
cd ~/trabajos/relleno || exit 0
exec 9> .lock
flock -n 9 || exit 0
D=$(date +%Y%m%d_%H%M)
mkdir -p $D
H=$(date +%Y-%m)
P=$(date -d '1 month ago' +%Y-%m)
# nota: omite los ya existentes en esa carpeta (nueva), asi que baja los 2
# meses
python3 -I ../archivo_sitemaps/bajar.py $D/sitemaps_nuevos $P $H 3 >> $D/log \
    2>&1
# primeras paginas del archivo de El mati (las 300 piezas mas recientes)
mkdir -p $D/3cat
python3 -I - $D/3cat >> $D/log 2>&1 << 'PY'
import sys,time,urllib.request,hashlib,os
for p in (1,2,3):
    time.sleep(2)
    u = ('https://api.3cat.cat/audios?_format=json&ordre=-data_publicacio'
         '&version=2.0&items_pagina=100&programaradio_id=1566&pagina=%d' % p)
    try:
        b = urllib.request.urlopen(urllib.request.Request(
            u, headers={'User-Agent': 'realidad-proyecto/0.1 (investigacion)'}
        ), timeout=90).read()
    except Exception as e:
        print('ERR', e)
        break
    open(os.path.join(sys.argv[1], 'p%04d.json' % p), 'wb').write(b)
    print(p, hashlib.sha256(b).hexdigest())
PY
(cd $D && find . -type f ! -name SHA256SUMS | sort \
    | xargs sha256sum > SHA256SUMS)
date +%s > ultimo
# se conservan las 8 ultimas corridas
ls -d 20* | head -n -8 | xargs -r rm -r
