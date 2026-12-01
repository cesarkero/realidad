# Lanzador de los eurodiputados españoles (2026-11-24; sustituye a
# procesos/99_archivo/py/pe_meps.py).
#   Rscript procesos/10_recoger/pe_meps.R listas|detalle|orgs|actividad|csv
# Desde la raíz del proyecto. Detalle en pe_meps() (R/pe_meps.R). Después:
# Rscript procesos/30_analizar/pe_enlazar.R --cargar
suppressMessages(devtools::load_all(".", quiet = TRUE))
etapa <- commandArgs(TRUE)[1]
if (is.na(etapa)) stop("Falta la etapa: listas, detalle, orgs, actividad o csv")
invisible(pe_meps(etapa))
