# Mide en seco las reglas smi-v4, afiliacion-v3, comercio-exterior-v1 y
# epa-temporalidad-v1 con y sin ficha (2026-12-11). Base solo en lectura;
# sin API ni modelos. Uso: Rscript procesos/30_analizar/reglas_ficha_medir.R
suppressMessages(devtools::load_all(quiet = TRUE))
M <- "data/contraste_medicion_2026-12-11/"
fi <- ficha_leer(paste0(M, "ficha_piloto/v2/fichas_haiku.jsonl"))
con <- DBI::dbConnect(RSQLite::SQLite(), "data/realidad.sqlite",
    flags = RSQLite::SQLITE_RO)
DBI::dbExecute(con, "PRAGMA busy_timeout=300000")
# sin descargas ni altas: usa la última copia archivada de cada serie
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
a <- utils::read.csv(paste0(M, "ficha_piloto/v2/serie_afiliacion.csv"))
afi <- stats::setNames(a$afiliados, a$mes)
S_cx <- .cx_series(con)
S_tp <- .tp_series(con)
lab <- utils::read.csv(paste0(M, "triaje_cita_organismo_muestra200.csv"))
tec <- utils::read.csv(paste0(M, "techo_reglas_muestras.csv"))
reglas <- list(
    "smi-v4" = list(ind = "salario mínimo", serie = "SMI", f = function(x, e,
        fc) .smi4_juzgar(x, e, h, fc)),
    "afiliacion-v3" = list(ind = "afiliación a la Seguridad Social",
        serie = "afiliacion SS", f = function(x, e, fc)
            .afi3_juzgar(x, e, afi, ficha = fc)),
    "comercio-exterior-v1" = list(ind = "comercio exterior",
        serie = NA, f = function(x, e, fc) .cx_juzgar(x, e, S_cx, fc)),
    "epa-temporalidad-v1" = list(ind = "temporalidad", serie = NA,
        f = function(x, e, fc) .tp_juzgar(x, e, S_tp, fc)))
out <- list()
for (r in names(reglas)) for (id in names(fi)) {
    z <- fi[[id]]
    fc <- ficha_entrada(z$ficha)
    s <- tryCatch(reglas[[r]]$f(z$literal, z$fecha, NULL),
        error = function(e) list(estado = NA, motivo = paste("error", e)))
    c <- tryCatch(reglas[[r]]$f(z$literal, z$fecha, fc),
        error = function(e) list(estado = NA, motivo = paste("error", e)))
    out[[length(out) + 1]] <- data.frame(regla = r, id = id,
        muestra = z$muestra, ind_ficha = if (is.null(z$ficha)) "" else
            z$ficha$indicador, estado_texto = s$estado %||% NA,
        motivo_texto = s$motivo, estado_ficha = c$estado %||% NA,
        motivo_ficha = c$motivo, nota_ficha = c$nota, literal = z$literal)
}
o <- do.call(rbind, out)
o$clase <- lab$clase[match(o$id, lab$id)]
o$serie_lab <- lab$serie[match(o$id, lab$id)]
o$techo_res <- vapply(o$id, function(i) any(vapply(
    strsplit(tec$ids_resolubles_.6.hex.tras.afi_., " "), function(h6)
        substr(i, 5, 10) %in% h6, NA)), NA)
utils::write.csv(o, paste0(M, "reglas_ficha/resultado.csv"),
    row.names = FALSE)
for (r in names(reglas)) {
    d <- o[o$regla == r, ]
    cat("\n==", r, "\n")
    cat("sin ficha:", sum(!is.na(d$estado_texto)),
        "| con ficha:", sum(!is.na(d$estado_ficha)),
        "| ambas:", sum(!is.na(d$estado_texto) & !is.na(d$estado_ficha)),
        "\n")
    print(d[!is.na(d$estado_texto) | !is.na(d$estado_ficha),
        c("id", "muestra", "clase", "serie_lab", "techo_res", "estado_texto",
            "estado_ficha")])
    pool <- d[grepl(reglas[[r]]$ind, d$ind_ficha, fixed = TRUE) &
        is.na(d$estado_ficha), ]
    cat("Sin resolver con ficha, de indicador de la regla:", nrow(pool), "\n")
    print(sort(table(pool$motivo_ficha), decreasing = TRUE))
}
