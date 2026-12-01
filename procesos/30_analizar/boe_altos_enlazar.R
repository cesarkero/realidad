# Lanzador del enlace de candidatos con altos cargos del BOE II.A
# (2026-11-24; sustituye a procesos/99_archivo/py/boe_altos_enlazar.py).
#   Rscript procesos/30_analizar/boe_altos_enlazar.R [--cargar]
# Desde la raíz del proyecto. Detalle en boe_altos_enlazar()
# (R/boe_altos_enlazar.R). Deshacer la carga:
# DELETE FROM persona_fuente WHERE creado_por = 'regla:fuentes-boe-v1'
suppressMessages(devtools::load_all(".", quiet = TRUE))
invisible(boe_altos_enlazar(cargar = "--cargar" %in% commandArgs(TRUE)))
