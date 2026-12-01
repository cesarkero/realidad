# Lanzador del paquete de pruebas de un perfil de SOCIAL-LAB (2026-11-24;
# sustituye a procesos/99_archivo/py/botlab_pruebas.py). Uso interno: no se
# publica.
#   Rscript procesos/90_mantener/botlab_pruebas.R <base.sqlite> \
#       <autor (@nombre)> <carpeta destino>
# Desde la raíz del proyecto. Detalle en botlab_pruebas()
# (R/botlab_pruebas.R).
suppressMessages(devtools::load_all(".", quiet = TRUE))
a <- commandArgs(TRUE)
if (length(a) != 3) stop("Uso: <base.sqlite> <autor (@nombre)> <destino>")
invisible(botlab_pruebas(a[1], a[2], a[3]))
