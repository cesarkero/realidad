#!/usr/bin/env bash
# Baja las referencias del Consejo de Ministros de 2011 a hoy, año a año.
# Reanudable (lo ya bajado se salta). Lanzar con:
#   systemd-run --user --collect --unit=realidad-tarea-referencias-cm \
#     bash procesos/30_analizar/referencias_cm_bajar.sh
cd "$(dirname "$0")/../.." || exit 1
for a in $(seq 2011 2026); do
    [ "$a" = 2025 ] && continue
    Rscript procesos/30_analizar/referencias_cm.R bajar "$a"
done
echo FIN
