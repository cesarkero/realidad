# Lanzador del enlace de los eurodiputados con Wikidata, la base y las listas
# de 2026 (2026-11-24; sustituye a procesos/99_archivo/py/pe_enlazar.py).
#   Rscript procesos/30_analizar/pe_enlazar.R [--cargar]
# Desde la raíz del proyecto, después de procesos/10_recoger/pe_meps.R csv.
# Detalle en pe_enlazar() (R/pe_enlazar.R). Deshacer la carga:
# DELETE FROM persona_fuente WHERE creado_por = 'regla:fuentes-pe-v1'
suppressMessages(devtools::load_all(".", quiet = TRUE))
invisible(pe_enlazar(cargar = "--cargar" %in% commandArgs(TRUE)))
