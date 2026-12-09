#!/usr/bin/env Rscript
# patrones_acentos.R — ¿qué patrones del paquete cambian al tratarlos como
# Unicode? (2026-12-05, usuario: «adelante»).
#
# El fallo: con `perl = TRUE`, PCRE no reconoce `\b` después de una vocal
# acentuada, así que «cerró», «subió» o «bajó» nunca casan en un patrón que
# acabe en `\b`. Se arregla cerrando el grupo con `(?!\p{L})` (quirúrgico)
# o anteponiendo `(*UCP)` al patrón (cambia también `\w` y `\d`: revisar
# antes caso por caso).
#
# Este guion NO cambia nada: reconstruye los patrones constantes de R/*.R
# (cadenas y paste0 de cadenas) y dice cuáles darían un resultado distinto
# con (*UCP) sobre 4.000 frases reales de la base, para decidir con datos.
#
#   Rscript procesos/90_mantener/patrones_acentos.R
#
# Arreglado así el 2026-12-05: `hecho` y `no_hecho` de `contraste_ipc()`
# (R/contraste_series.R). El resto, pendiente de revisar uno a uno
# (notas/plan_contraste.md).
suppressMessages(devtools::load_all(".", quiet = TRUE))
con <- db_conectar()
on.exit(DBI::dbDisconnect(con))
txt <- DBI::dbGetQuery(con, paste0(
    "SELECT literal FROM afirmacion WHERE literal IS NOT NULL ",
    "ORDER BY RANDOM() LIMIT 4000"))$literal

texto <- function(e) {
    if (is.character(e)) return(paste(e, collapse = ""))
    if (is.call(e) && as.character(e[[1]])[1] %in% c("paste0", "paste")) {
        ps <- lapply(as.list(e)[-1], texto)
        if (any(vapply(ps, is.null, TRUE))) return(NULL)
        return(paste(unlist(ps), collapse = ""))
    }
    NULL
}
pat <- list()
for (f in list.files("R", "\\.R$", full.names = TRUE)) {
    ex <- tryCatch(parse(f, keep.source = TRUE), error = function(e) NULL)
    if (is.null(ex)) next
    rf <- attr(ex, "srcref")
    rec <- function(e, ln) {
        if (!is.call(e)) return(invisible(NULL))
        p <- texto(if (length(e) >= 3) e[[3]] else NULL)
        if (!is.null(p) && nchar(p) > 12 && grepl("\\\\b", p))
            pat[[paste(f, ln, substr(p, 1, 40))]] <<-
                list(archivo = f, linea = ln, patron = p)
        for (i in seq_along(e)) tryCatch(rec(e[[i]], ln),
            error = function(x) NULL)
    }
    for (i in seq_along(ex))
        rec(ex[[i]], if (is.null(rf)) NA else rf[[i]][1])
}
cat("patrones constantes con \\b:", length(pat), "\n\n")
res <- list()
for (p in pat) {
    if (grepl("(*UCP)", p$patron, fixed = TRUE)) next
    a <- tryCatch(grepl(p$patron, txt, perl = TRUE, ignore.case = TRUE),
        error = function(e) NULL)
    b <- tryCatch(grepl(paste0("(*UCP)", p$patron), txt, perl = TRUE,
        ignore.case = TRUE), error = function(e) NULL)
    if (is.null(a) || is.null(b) || length(a) != length(b)) next
    d <- sum(a != b)
    if (d > 0) res[[length(res) + 1L]] <- data.frame(
        archivo = basename(p$archivo), linea = p$linea, frases = d,
        patron = substr(p$patron, 1, 60), stringsAsFactors = FALSE)
}
if (!length(res)) {
    cat("ningún patrón cambia con (*UCP)\n")
} else {
    d <- do.call(rbind, res)
    d <- d[order(-d$frases), ]
    cat("patrones que cambian con (*UCP) (de", length(txt), "frases):\n\n")
    print(utils::head(d, 25), row.names = FALSE)
}
