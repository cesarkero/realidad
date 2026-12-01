# Lanzador de la cobertura de datos de las listas de 2026 (2026-11-24;
# sustituye a procesos/99_archivo/py/fuentes_cobertura.py).
#   Rscript procesos/30_analizar/fuentes_cobertura.R
# Desde la raíz del proyecto. Imprime tablas y escribe
# fuentes/FUENTES/cobertura_2026.csv (fuentes_cobertura(), en
# R/fuentes_cobertura.R).
suppressMessages(devtools::load_all(".", quiet = TRUE))
invisible(fuentes_cobertura())
