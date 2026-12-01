# =============================================================================
# municipios_es.R — Gazetero de municipios de España
# =============================================================================

#' Gazetero de municipios de España desde el extracto local de Wikidata
#'
#' Sin SPARQL ni API: lee `fuentes/WIKIDATA/extracto/entidades.jsonl.gz` y
#' escribe `fuentes/WIKIDATA/municipios_es.tsv` (nombre, nombre_norm, qid,
#' lat, lon, sitelinks, oficial), con cada nombre en es, gl, ca, eu, en y
#' alias. Lo usan `emisores_leer()` y `R/mitines.R` (respaldo de
#' `lugares_p625.tsv`). Municipio: descripción que empieza por municipio,
#' capital, ciudad, villa o concejo, con P17 = Q29 y P625 (regla:mitin-v1).
#'
#' Si dos nombres de la misma entidad dan el mismo nombre normalizado, se
#' queda el primero (etiquetas y después alias); el Python de antes elegía
#' al azar entre ellos (orden de un `set`). Entre entidades distintas se
#' conserva la regla del Python, que comparaba los sitelinks con la longitud
#' de la fila anterior (un error: debía compararlos con sus sitelinks).
#' @param entrada extracto de entidades (jsonl.gz)
#' @param salida TSV de salida
#' @return número de nombres, invisible
#' @export
municipios_es <- function(entrada = file.path(.raiz(), "fuentes", "WIKIDATA",
                                              "extracto",
                                              "entidades.jsonl.gz"),
                          salida = file.path(.raiz(), "fuentes", "WIKIDATA",
                                             "municipios_es.tsv")) {
    con <- gzfile(entrada, "r", encoding = "UTF-8")
    lin <- readLines(con, warn = FALSE)
    close(con)
    lin <- lin[grepl("\"P625\"", lin, fixed = TRUE) &
                   grepl("\"Q29\"", lin, fixed = TRUE)]
    rx_desc <- "(*UCP)^(municipio|capital|ciudad|villa|concejo)\\b"
    # número como lo escribía str() de Python: entero tal cual, real corto
    num <- function(v) {
        if (is.integer(v)) as.character(v) else .py_float(v)
    }
    filas <- new.env(hash = TRUE, size = 20000L)
    for (l in lin) {
        d <- jsonlite::parse_json(l, simplifyVector = FALSE)
        desc <- d[["descripcion"]]
        if (is.null(desc)) desc <- ""
        if (!grepl(rx_desc, stringi::stri_trans_tolower(desc), perl = TRUE)) {
            next
        }
        dec <- d[["declaraciones"]]
        p17 <- vapply(dec[["P17"]], function(x) as.character(x[["v"]])[1], "")
        if (!"Q29" %in% p17 || !length(dec[["P625"]])) next
        ll <- dec[["P625"]][[1]][["v"]]
        lat <- num(ll[[1]])
        lon <- num(ll[[2]])
        et <- d[["etiquetas"]]
        oficial <- if (!is.null(et[["es"]]) && nzchar(et[["es"]])) {
            et[["es"]]
        } else if (length(et)) {
            et[[1]]
        } else {
            ""
        }
        sl <- if (is.null(d[["sitelinks"]])) 0L else d[["sitelinks"]]
        nombres <- c(unlist(Filter(is.character, et)),
                     unlist(Filter(is.character, d[["alias"]])))
        for (n in unique(unname(nombres))) {
            k <- .mun_norm(n)
            if (!nzchar(k)) next
            prev <- filas[[k]]
            # OJO: el Python comparaba los sitelinks con la longitud (índice
            # 4 de su fila) y no con los sitelinks; se conserva para dar el
            # mismo archivo (notas/plan_limpieza.md, «Ronda 4»)
            if (is.null(prev) || sl > prev[["lon"]]) {
                filas[[k]] <- list(lon = as.numeric(ll[[2]]),
                                   f = c(n, k, d[["id"]], lat, lon,
                                         as.character(sl), oficial))
            }
        }
    }
    claves <- .orden_c(ls(filas, all.names = TRUE))
    out <- vapply(claves, function(k) {
        paste(filas[[k]][["f"]], collapse = "\t")
    }, "", USE.NAMES = FALSE)
    .escribir_lineas(c(paste("nombre", "nombre_norm", "qid", "lat", "lon",
                             "sitelinks", "oficial", sep = "\t"), out), salida)
    message(length(out), " nombres")
    invisible(length(out))
}

# Nombre normalizado: sin tildes, en minúsculas, solo [a-z0-9'] y espacios
.mun_norm <- function(s) {
    s <- stringi::stri_trans_nfd(s)
    s <- gsub("\\p{Mn}", "", s, perl = TRUE)
    s <- stringi::stri_trans_tolower(s)
    s <- gsub("[^a-z0-9' ]+", " ", s, perl = TRUE)
    .py_strip(gsub(" +", " ", s))
}
