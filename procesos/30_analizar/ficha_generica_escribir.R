# Escribe en `afirmacion` los `coincide` firmes de regla:ficha-generica-v1
# (2026-12-14). Uso (con flock; ver notas/flujos.md):
#   flock -w 600 data/.diario.lock Rscript ficha_generica_escribir.R \
#       <dir_datos> <dir_copia> [seco|escribir]
# Lee <dir_datos>/fichas_nivelA.jsonl y propuesta_filas_nivelA.csv (los
# ids revisados como «dudoso» o «incorrecto» no se escriben). Autor
# `regla:ficha-generica-v1`; nada queda verificado por una persona.
suppressMessages(devtools::load_all(quiet = TRUE))
a <- commandArgs(TRUE)
modo <- if (length(a) > 2) a[3] else "seco"
con <- DBI::dbConnect(RSQLite::SQLite(), "data/realidad.sqlite",
    flags = if (modo == "seco") RSQLite::SQLITE_RO else
        RSQLite::SQLITE_RW)
fi <- ficha_leer(file.path(a[1], "fichas_nivelA.jsonl"))
o <- contraste_ficha_generica(con, fi)
pr <- utils::read.csv(file.path(a[1], "propuesta_filas_nivelA.csv"),
    stringsAsFactors = FALSE)
excluir <- pr$afirmacion_id[grepl("^(dudoso|incorrecto)",
    pr$revision_asistente)]
cat("candidatas coincide:", sum(o$estado %in% "coincide"),
    "| excluidas por revisión:", length(excluir), "\n")
if (modo == "seco") {
    ok <- o[o$estado %in% "coincide" & !o$id %in% excluir, ]
    cita <- vapply(ok$id, function(i) !is.null(.puerta_contraste(con, i,
        "coincide", "regla:ficha-generica-v1")), NA)
    cat("pasarían:", sum(!cita), "| caen en la puerta:", sum(cita), "\n")
} else {
    dir.create(a[2], FALSE, TRUE)
    w <- ficha_generica_escribir(con, o, file.path(a[2],
        "afirmacion_previa.tsv"), excluir)
    cat("escritas:", nrow(w), "| caídas en la puerta:",
        length(attr(w, "puerta")), "\n")
}
