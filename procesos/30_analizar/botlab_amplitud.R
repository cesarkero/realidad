# Lanzador de Amplitud de SOCIESCORE (2026-11-19): ecosistemas de canales y
# Amplitud de cada cuenta. Lo llama diario.R una vez al día:
#   system2("Rscript", "procesos/30_analizar/botlab_amplitud.R")
#   (desde la raíz del proyecto; unos 20-30 s)
# Escribe data/botlab/amplitud/{cuentas.tsv, ecosistemas.json, hecho.txt}.
# Núcleos: variable BOTLAB_NUCLEOS (8 por defecto).
suppressMessages(devtools::load_all(".", quiet = TRUE))
nuc <- suppressWarnings(as.integer(Sys.getenv("BOTLAB_NUCLEOS", "8")))
if (is.na(nuc) || nuc < 1L) nuc <- 8L
invisible(botlab_amplitud(nucleos = nuc))
