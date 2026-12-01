# Quién habla en cada transcripción (regla:voz-v1): ver voces() en
# R/voces.R. Antes voces.py; R desde el 2026-11-25.
# Uso, desde la raíz:
#   Rscript procesos/30_analizar/voces.R              transcripciones nuevas
#   Rscript procesos/30_analizar/voces.R --todo       regenera lo no verificado
#   Rscript procesos/30_analizar/voces.R --publicar   reaplica `aplicada`
#   Rscript procesos/30_analizar/voces.R --corroborar
# Lo llama procesos/30_analizar/posproceso.R al final de cada tanda.
args <- commandArgs(TRUE)
modo <- if ("--publicar" %in% args) "publicar" else
    if ("--corroborar" %in% args) "corroborar" else
    if ("--todo" %in% args) "todo" else "nuevas"
suppressMessages(devtools::load_all(quiet = TRUE))
voces(modo)
