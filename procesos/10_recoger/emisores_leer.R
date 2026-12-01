# Lanzador de la lectura de los emisores de mítines (2026-11-24; sustituye a
# procesos/99_archivo/py/emisores_leer.py).
#   Rscript procesos/10_recoger/emisores_leer.R [--sin-red]
# Desde la raíz del proyecto; lo llama emisores_bucle.sh cada 3 h. Detalle en
# emisores_leer() (R/emisores_leer.R). --sin-red: solo rehace emisores.json.
suppressMessages(devtools::load_all(".", quiet = TRUE))
invisible(emisores_leer(sin_red = "--sin-red" %in% commandArgs(TRUE)))
