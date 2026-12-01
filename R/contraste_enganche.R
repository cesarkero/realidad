# =============================================================================
# contraste_enganche.R — Salida de la API (procesos/30_analizar/api_fuentes.py)
# → reglas fijas
#
# La API solo propone una serie (`serie_clave`, un enum cerrado del catálogo
# modelo/fuentes/series.csv). El contraste lo hace siempre una regla
# determinista `regla:<serie>-vN`, la misma para todas las frases de la serie.
# modelo/contraste/reglas_serie.csv dice qué regla sirve a cada serie y si hay
# conector (si), solo a mano (mano: robots.txt o acceso denegado) o pendiente.
#
#   contraste_api_leer() lee el caché de veredictos
#   (data/api/fuentes_cache.jsonl)
#   contraste_api_plan(con) por serie: frases, pendientes, regla o motivo; la
#   cola
#                             de conectores ordenada por impacto. No escribe
#                             nada.
#   contraste_api_aplicar(con) lanza las reglas de las series que la API ha
#   señalado
#                             (las mismas de siempre) y cuenta cuántas frases
#                             señaladas se resuelven. No lanza la API ni gasta.
# =============================================================================

#' @export
contraste_api_leer <- function(cache = file.path(.raiz(),
    "data/api/fuentes_cache.jsonl")) {
    if (!file.exists(cache)) return(data.frame())
    f <- lapply(readLines(cache, warn = FALSE, encoding = "UTF-8"),
        function(l) {
            x <- tryCatch(jsonlite::fromJSON(l, simplifyVector = FALSE),
                error = function(e) NULL)
            if (is.null(x) || is.null(x$res)) return(NULL)
            r <- x$res
            data.frame(id = x$id, modelo = x$modelo %||% NA_character_,
                contrastable = isTRUE(r$contrastable),
                categoria = r$categoria %||% NA_character_,
                serie_clave = r$serie_clave %||% "ninguna",
                periodo = r$periodo %||% NA_character_,
                valor_dicho = r$valor_dicho %||% NA_character_,
                stringsAsFactors = FALSE)
        })
    f <- do.call(rbind, f)
    if (is.null(f)) data.frame() else f[!duplicated(f$id, fromLast = TRUE), ]
}

#' @export
contraste_reglas_serie <- function()
    utils::read.csv(file.path(.raiz(), "modelo/contraste/reglas_serie.csv"),
        stringsAsFactors = FALSE, na.strings = character(0))

#' @export
contraste_api_plan <- function(con,
        cache = file.path(.raiz(), "data/api/fuentes_cache.jsonl")) {
    r <- contraste_reglas_serie()
    v <- contraste_api_leer(cache)
    if (!nrow(v)) return(data.frame())
    est <- DBI::dbGetQuery(con,
        "SELECT id, estado FROM afirmacion WHERE tipo = 'dato'")
    v <- merge(v, est, by = "id")
    v <- v[v$serie_clave != "ninguna", ]
    t <- as.data.frame(table(serie = v$serie_clave, pendiente = v$estado ==
        "pendiente"), stringsAsFactors = FALSE)
    t <- stats::reshape(t, idvar = "serie", timevar = "pendiente",
        direction = "wide")
    names(t) <- sub("Freq.TRUE", "pendientes",
        sub("Freq.FALSE", "ya_contrastadas", names(t)))
    for (k in c("pendientes", "ya_contrastadas")) if (!k %in%
            names(t)) t[[k]] <- 0L
    r1 <- r[!duplicated(r$serie), c("serie", "regla", "conector", "nota")]
    t <- merge(t, r1, by = "serie", all.x = TRUE)
    t$conector[is.na(t$conector)] <- "sin_fila"
    t[order(-t$pendientes), ]
}

#' @export
contraste_api_aplicar <- function(con,
        cache = file.path(.raiz(), "data/api/fuentes_cache.jsonl")) {
    r <- contraste_reglas_serie()
    v <- contraste_api_leer(cache)
    claves <- unique(v$serie_clave[v$serie_clave != "ninguna"])
    f <- unique(r$funcion[r$serie %in% claves & r$conector == "si"])
    ids <- v$id[v$serie_clave %in% r$serie[r$conector == "si"]]
    antes <- DBI::dbGetQuery(con,
        "SELECT id FROM afirmacion WHERE estado = 'pendiente'")$id
    for (fn in f) tryCatch(get(fn, envir = asNamespace("realidad"))(con),
        error = function(e) message("Contraste ", fn, ": ",
            conditionMessage(e)))
    despues <- DBI::dbGetQuery(con,
        "SELECT id FROM afirmacion WHERE estado = 'pendiente'")$id
    pend_antes <- intersect(ids, antes)
    message(
        sprintf(
            paste0("API → reglas: %d frases señaladas con serie con ",
                "conector; %d pendientes antes, %d resueltas por regla."),
            length(ids), length(pend_antes),
            length(setdiff(pend_antes, despues))))
    invisible(list(señaladas = length(ids),
        resueltas = length(setdiff(pend_antes, despues))))
}
