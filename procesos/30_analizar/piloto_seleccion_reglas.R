# Pasa las fichas del piloto de selección por las reglas con ficha (smi-v4,
# afiliacion-v3, comercio-exterior-v1, epa-temporalidad-v1), en seco (2026-12-13).
# Base solo lectura. Uso: Rscript piloto_seleccion_reglas.R <fichas> <dir>
suppressMessages(devtools::load_all(quiet = TRUE))
a <- commandArgs(TRUE)
fi <- ficha_leer(a[1])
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
s <- utils::read.csv("data/contraste_medicion_2026-12-11/ficha_piloto/v2/serie_afiliacion.csv")
afi <- stats::setNames(s$afiliados, s$mes)
S_cx <- .cx_series(con)
S_tp <- .tp_series(con)
reglas <- list(
    "smi-v4" = function(x, e, fc) .smi4_juzgar(x, e, h, fc),
    "afiliacion-v3" = function(x, e, fc) .afi3_juzgar(x, e, afi, ficha = fc),
    "comercio-exterior-v1" = function(x, e, fc) .cx_juzgar(x, e, S_cx, fc),
    "epa-temporalidad-v1" = function(x, e, fc) .tp_juzgar(x, e, S_tp, fc))
out <- list()
for (r in names(reglas)) for (id in names(fi)) {
    z <- fi[[id]]
    fc <- ficha_entrada(z$ficha)
    g <- function(f) tryCatch(reglas[[r]](z$literal, z$fecha, f),
        error = function(e) list(estado = NA, motivo = paste("error", e)))
    t <- g(NULL); c <- g(fc)
    out[[length(out) + 1]] <- data.frame(regla = r, id = id,
        ind_ficha = if (is.null(z$ficha)) "" else z$ficha$indicador,
        estado_texto = t$estado %||% NA, estado_ficha = c$estado %||% NA,
        motivo_ficha = c$motivo %||% NA, nota_ficha = c$nota %||% NA,
        literal = z$literal)
}
o <- do.call(rbind, out)
utils::write.csv(o, file.path(a[2], "reglas_ficha.csv"), row.names = FALSE)
print(table(o$regla, o$estado_ficha, useNA = "ifany"))
print(table(o$regla, o$estado_texto, useNA = "ifany"))
