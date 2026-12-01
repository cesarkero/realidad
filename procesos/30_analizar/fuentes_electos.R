# Cruce de fuentes oficiales en bloque con los candidatos de 2026
# (regla:fuentes-electos-v1): ver R/fuentes_electos.R. Antes
# fuentes_electos.py; R desde el 2026-11-25.
# Uso, desde la raíz:
#   Rscript procesos/30_analizar/fuentes_electos.R [madrid] [bop] [--cargar]
args <- commandArgs(TRUE)
modos <- setdiff(args, "--cargar")
if (!length(args)) {
    stop("uso: fuentes_electos.R [madrid] [bop] [--cargar]")
}
suppressMessages(devtools::load_all(quiet = TRUE))
for (m in modos) fuentes_electos(m)
if ("--cargar" %in% args) fuentes_electos_cargar()
