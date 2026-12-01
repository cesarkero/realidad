# Lanzador del filtro de las fotos de los contertulios (2026-11-24;
# sustituye a procesos/99_archivo/py/contertulios_filtrar.py).
#   Rscript procesos/30_analizar/contertulios_filtrar.R <nuevo.tsv> \
#       <tertulias.json> <existente.tsv> <salida.tsv>
# Desde la raíz del proyecto. Detalle en contertulios_filtrar()
# (R/contertulios_filtrar.R).
suppressMessages(devtools::load_all(".", quiet = TRUE))
a <- commandArgs(TRUE)
if (length(a) != 4) stop("Uso: <nuevo.tsv> <tertulias.json> <existente.tsv> ",
                         "<salida.tsv>")
invisible(contertulios_filtrar(a[1], a[2], a[3], a[4]))
