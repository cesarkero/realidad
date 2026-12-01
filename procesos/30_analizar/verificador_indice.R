# Lanzador del índice local de verificaciones (2026-11-24; sustituye a
# procesos/99_archivo/py/verificador_indice.py).
#   Rscript procesos/30_analizar/verificador_indice.R [--silencio]
# Desde la raíz del proyecto. Una pasada; el servicio del verificador
# (procesos/30_analizar/verificador.py) la repite cada 6 h. Detalle en
# verificador_indice() (R/verificador_indice.R).
suppressMessages(devtools::load_all(".", quiet = TRUE))
invisible(verificador_indice(verbose = !"--silencio" %in% commandArgs(TRUE)))
