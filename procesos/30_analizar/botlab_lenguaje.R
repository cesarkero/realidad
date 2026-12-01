# Lanzador del uso del lenguaje de SOCIAL-LAB (2026-11-19; sustituye a
# procesos/99_archivo/py/botlab_lenguaje.py, regla:lenguaje-v2). Lo llama
# diario.R una vez al día:
#   system2("Rscript", "procesos/30_analizar/botlab_lenguaje.R") (desde la raíz
#   del proyecto; ~2 min con 20 núcleos)
# Escribe data/botlab/lenguaje/{mensajes.tsv, comunes.txt}, igual que la versión
# de Python (comprobado byte a byte). Núcleos: BOTLAB_NUCLEOS (20 por defecto).
# Necesita el paquete `hunspell` y los diccionarios del sistema
# /usr/share/hunspell/{es_ES,en_US,fr_FR}.
Sys.setlocale("LC_CTYPE", "C.UTF-8")
suppressMessages(devtools::load_all(".", quiet = TRUE))
nuc <- suppressWarnings(as.integer(Sys.getenv("BOTLAB_NUCLEOS", "20")))
if (is.na(nuc) || nuc < 1L) nuc <- 20L
salida <- commandArgs(TRUE)[1]
if (is.na(salida)) salida <- "data/botlab/lenguaje/mensajes.tsv"
invisible(botlab_lenguaje(salida = salida, nucleos = nuc))
