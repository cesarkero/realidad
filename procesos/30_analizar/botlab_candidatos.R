# Lanzador de los candidatos a entes nuevos de las citas de SOCIAL-LAB
# (2026-11-24; sustituye a procesos/99_archivo/py/botlab_candidatos.py).
#   Rscript procesos/30_analizar/botlab_candidatos.R [min_cuentas]
# Desde la raíz del proyecto; por defecto, 5 cuentas distintas. Escribe
# data/botlab/menciones/candidatos.tsv (botlab_candidatos(), en
# R/botlab_candidatos.R).
suppressMessages(devtools::load_all(".", quiet = TRUE))
a <- commandArgs(TRUE)
invisible(botlab_candidatos(if (length(a)) as.integer(a[1]) else 5))
