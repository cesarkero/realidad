#!/usr/bin/env Rscript
# Pasada incremental de la pestaña Cooperación. La lanza
# procesos/40_publicar/diario.R en la pasada completa de cada día (con
# --ejecucion los domingos).
#   Rscript procesos/10_recoger/cooperacion_vigilar.R                 # BOE +
#   Consejo de Ministros + IATI + reexporta
#   Rscript procesos/10_recoger/cooperacion_vigilar.R --solo-descarga # sin
#   reexportar (apto para el mini PC: sin claves ni base)
#   Rscript procesos/10_recoger/cooperacion_vigilar.R --ejecucion     # además,
#   busca rastros de ejecución (GDELT, 15 s de pausa)
# Respeta robots.txt, pausas y el User-Agent realidad-proyecto/0.1
# (investigacion). La BDNS no se toca (solo a mano).
a <- commandArgs(TRUE)
suppressMessages(devtools::load_all(quiet = TRUE))
cooperacion_vigilar(exportar = !("--solo-descarga" %in% a),
    ejecucion = "--ejecucion" %in% a)
