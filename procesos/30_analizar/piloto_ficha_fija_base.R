# Línea base del piloto «ficha fija» (2026-12-13): cuántas frases de la
# muestra resuelven HOY las reglas de texto (smi-v4, afiliacion-v3,
# comercio-exterior-v1, epa-temporalidad-v1), sin ficha. Solo lectura.
# Uso: Rscript piloto_ficha_fija_base.R <dir>
suppressMessages(devtools::load_all(quiet = TRUE))
D <- commandArgs(TRUE)[1]
fi <- ficha_leer(file.path(D, "fichas_ollama.jsonl"))
con <- DBI::dbConnect(RSQLite::SQLite(), "data/realidad.sqlite",
    flags = RSQLite::SQLITE_RO)
.of_doc_ro <- function(con, organismo, url, titulo, serie, ext, pagina,
    pausa = 3) {
    p <- DBI::dbGetQuery(con, paste0("SELECT d.id FROM acervo_documento d ",
        "WHERE substr(d.url, 1, ?) = ? ORDER BY d.url DESC"),
        params = list(nchar(url) + 1L, paste0(url, "#")))
    if (!nrow(p)) stop("sin copia archivada de ", url)
    p$id[1]
}
assignInNamespace(".of_doc", .of_doc_ro, "realidad")
h <- .smi4_serie()
a <- utils::read.csv(
    "data/contraste_medicion_2026-12-11/ficha_piloto/serie_afiliacion.csv")
afi <- stats::setNames(a$afiliados, a$mes)
S_cx <- .cx_series(con)
S_tp <- .tp_series(con)
R <- list(
    smi = function(x, e) .smi4_juzgar(x, e, h, NULL),
    afi = function(x, e) .afi3_juzgar(x, e, afi, ficha = NULL),
    cx = function(x, e) .cx_juzgar(x, e, S_cx, NULL),
    tp = function(x, e) .tp_juzgar(x, e, S_tp, NULL))
out <- do.call(rbind, lapply(names(fi), function(id) {
    z <- fi[[id]]
    e <- substr(z$fecha, 1, 10)
    est <- vapply(names(R), function(r) {
        s <- tryCatch(R[[r]](z$literal, e), error = function(err)
            list(estado = NA))
        s$estado %||% NA_character_
    }, "")
    k <- which(!is.na(est))[1]
    data.frame(id = id, regla = unname(names(R)[k]), estado_texto = unname(est[k]))
}))
utils::write.csv(out, file.path(D, "base_reglas_texto.csv"), row.names = FALSE)
cat("Resueltas hoy por las reglas de texto:", sum(!is.na(out$estado_texto)),
    "de", nrow(out), "\n")
print(table(out$regla, out$estado_texto, useNA = "no"))
