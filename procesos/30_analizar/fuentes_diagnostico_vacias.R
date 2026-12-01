# Lanzador del diagnóstico de fichas vacías de las listas de 2026
# (2026-11-24; sustituye a
# procesos/99_archivo/py/fuentes_diagnostico_vacias.py).
#   Rscript procesos/30_analizar/fuentes_diagnostico_vacias.R
# Desde la raíz del proyecto. Escribe
# fuentes/FUENTES/diagnostico_vacias_2026.csv (fuentes_diagnostico_vacias(),
# en R/fuentes_cobertura.R).
suppressMessages(devtools::load_all(".", quiet = TRUE))
invisible(fuentes_diagnostico_vacias())
