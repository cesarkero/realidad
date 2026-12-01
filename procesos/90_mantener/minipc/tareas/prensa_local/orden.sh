#!/bin/bash
# Pasada diaria de prensa local en el mini PC. Salida:
# salida/titulares_AAAAMMDD.tsv + xml/*.gz + manifiesto_sha256.tsv
cd ~/trabajos/prensa_local
exec 9> .lock
flock -n 9 || exit 1
rm -f HECHO
mkdir -p salida
python3 -I bajar.py catalogo.csv salida 5 >> trabajo.log 2>&1
rc=$?
[ $rc -eq 0 ] && touch HECHO
exit $rc
