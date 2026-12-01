#!/bin/bash
# Descubrimiento de sitemaps/RSS de prensa local (solo lectura de robots.txt y
# 1 sitemap por host; pausa 5 s). Sale: salida/catalogo_descubierto.csv
cd ~/trabajos/prensa_descubrir
exec 9> .lock
flock -n 9 || exit 1
mkdir -p salida
python3 -I descubrir.py dominios.csv salida 5 >> trabajo.log 2>&1 || exit $?
(cd salida && find . -type f | sort | xargs sha256sum > ../SHA256SUMS)
cp SHA256SUMS salida/
touch HECHO
