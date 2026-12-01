# Lanzador de las fotos de Wikidata para firmas y contertulios (2026-11-24;
# sustituye a procesos/99_archivo/py/firmas_wikidata.py).
#   Rscript procesos/10_recoger/firmas_wikidata.R <extracto> <firmas.txt> \
#       <salida.tsv>
#   Rscript procesos/10_recoger/firmas_wikidata.R --refiltrar <entrada.tsv> \
#       <salida.tsv>
# Desde la raíz del proyecto. Detalle en firmas_wikidata() y
# firmas_refiltrar() (R/firmas_wikidata.R).
suppressMessages(devtools::load_all(".", quiet = TRUE))
a <- commandArgs(TRUE)
if (length(a) != 3) stop("Uso: <extracto> <firmas.txt> <salida.tsv>")
if (a[1] == "--refiltrar") {
    invisible(firmas_refiltrar(a[2], a[3]))
} else {
    invisible(firmas_wikidata(a[1], a[2], a[3]))
}
