# Lanzador del peinado de fuentes (2026-11-24; sustituye a
# procesos/99_archivo/py/fuentes_peinar.py y fuentes_red.py).
#   Rscript procesos/10_recoger/fuentes_peinar.R [sitio ...] [--csv=ruta]
#       [--profundizar] [--solo-parsear]
# Desde la raíz del proyecto. Detalle en fuentes_peinar() (R/fuentes_peinar.R).
# En el mini PC, sin devtools, carga solo R/formato_salida.R,
# R/fuentes_red.R y R/fuentes_peinar.R (y lee inst/extdata/
# html5_entidades.tsv); necesita httr2, jsonlite, digest, data.table y
# stringi (apt: r-cran-httr2 r-cran-jsonlite r-cran-digest r-cran-data.table
# r-cran-stringi).
a <- commandArgs(TRUE)
if (requireNamespace("devtools", quietly = TRUE) &&
        file.exists("DESCRIPTION")) {
    suppressMessages(devtools::load_all(".", quiet = TRUE))
} else {
    .raiz <- function() getOption("realidad.raiz", getwd())
    for (f in c("formato_salida", "fuentes_red", "fuentes_peinar")) {
        source(file.path("R", paste0(f, ".R")))
    }
}
csv <- sub("^--csv=", "", a[startsWith(a, "--csv=")])
invisible(fuentes_peinar(
    sitios = a[!startsWith(a, "--")],
    csv = if (length(csv)) csv[1] else NULL,
    profundizar = "--profundizar" %in% a,
    solo_parsear = "--solo-parsear" %in% a
))
