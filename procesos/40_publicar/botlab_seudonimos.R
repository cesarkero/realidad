# Lanzador de los seudónimos de SOCIAL-LAB (2026-11-24; sustituye a
# procesos/99_archivo/py/botlab_seudonimos.py). Lo llama diario.R; a mano:
#   Rscript procesos/40_publicar/botlab_seudonimos.R
#       regenera data/botlab/seudonimos.tsv y da las cifras
#   Rscript procesos/40_publicar/botlab_seudonimos.R --de youtube UC…
#       seudónimo de una cuenta (id o @usuario)
#   Rscript procesos/40_publicar/botlab_seudonimos.R --inverso Perfil-XXXXXX
#       a qué cuenta corresponde (solo local)
# Desde la raíz del proyecto. Detalle en botlab_seudonimos()
# (R/botlab_seudonimos.R). La sal nunca se imprime.
suppressMessages(devtools::load_all(".", quiet = TRUE))
a <- commandArgs(TRUE)
if (length(a) && a[1] == "--de") {
    invisible(botlab_seudonimo_buscar(red = a[2], cuenta = a[3]))
} else if (length(a) && a[1] == "--inverso") {
    invisible(botlab_seudonimo_buscar(seudonimo = a[2]))
} else {
    invisible(botlab_seudonimos())
}
