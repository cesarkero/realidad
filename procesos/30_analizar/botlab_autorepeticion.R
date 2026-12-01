# Lanzador de la autorrepetición y dispersión de SOCIAL-LAB (2026-11-24;
# sustituye a procesos/99_archivo/py/botlab_autorepeticion.py,
# regla:autorepeticion-v2).
#   Rscript procesos/30_analizar/botlab_autorepeticion.R [salida.tsv] (desde la
#   raíz del proyecto; segundos)
# Escribe data/botlab/autorepeticion.tsv (autor, mensajes, texto, autorep,
# disp). Solo lee la base (RO).
Sys.setlocale("LC_CTYPE", "C.UTF-8")
suppressMessages(devtools::load_all(".", quiet = TRUE))
salida <- commandArgs(TRUE)[1]
if (is.na(salida)) salida <- "data/botlab/autorepeticion.tsv"
invisible(botlab_autorepeticion(salida = salida))
