# =============================================================================
# ratios_wikidata.R — Cargos (P39) y centros de estudio (P69) de Wikidata
# para RATIOS
#
# Lo lee .rt_wd_leer() (R/metapolitica.R).
# =============================================================================

# `fecha()` del .py: AAAA-MM-DD del primer valor de un calificador de fecha
.wd_fecha10 <- function(q, p) {
    v <- q[[p]]
    if (!length(v) || !is.character(v[[1]])) return("")
    s <- v[[1]]
    if (substr(s, 1, 1) %in% c("+", "-", "")) substr(s, 2, 11) else ""
}

# Valores de texto de una propiedad, unidos por «|»
.wd_lista <- function(dc, p) {
    v <- lapply(dc[[p]], function(s) s[["v"]])
    paste(unlist(Filter(is.character, v)), collapse = "|")
}

# Etiqueta en español, si no en mul, si no en inglés (como `a or b or c`)
.wd_etiqueta <- function(e) {
    for (k in c("es", "mul", "en")) {
        if (length(e[[k]]) && nzchar(e[[k]])) return(e[[k]])
    }
    ""
}

#' Cargos (P39) y centros de estudio (P69) de Wikidata para RATIOS
#'
#' Lee el extracto local del volcado de Wikidata (sin SPARQL ni API) y, para
#' las personas de la lista (QID de la base: verificado o única propuesta),
#' escribe en `salida`:
#' - `wd_p39_p69.tsv`: qid, prop (P39|P69), valor (QID), desde, hasta
#'   (P580/P582) y grado (P512, títulos académicos del P69, separados por |);
#' - `wd_items.tsv`: para cada cargo o centro, qid, etiqueta (es > mul >
#'   en), p31, p279, p17 y p1454 (separados por |);
#' - `manifiesto.json`: sha256 de lo leído y de lo escrito.
#'
#' Solo copia datos: la clasificación (parlamento autonómico, titularidad
#' del centro) la hacen reglas públicas en R/metapolitica.R y
#' modelo/ratios/.
#' @param extracto carpeta del extracto
#' @param qids archivo con un QID por línea
#' @param salida carpeta de salida (por defecto fuentes/RATIOS)
#' @return invisible: número de filas P39/P69
#' @export
ratios_wikidata <- function(extracto = "fuentes/WIKIDATA/extracto", qids,
                            salida = "fuentes/RATIOS") {
    dir.create(salida, showWarnings = FALSE, recursive = TRUE)
    quiero <- trimws(readLines(qids, encoding = "UTF-8", warn = FALSE))
    quiero <- unique(quiero[nzchar(quiero)])
    filas <- list()
    items <- character(0)
    .jsonl_trozos(file.path(extracto, "personas.jsonl.gz"), function(l) {
        l <- l[.wd_qid_linea(l) %in% quiero]
        for (linea in l) {
            d <- jsonlite::parse_json(linea, bigint_as_char = TRUE)
            dc <- d[["declaraciones"]]
            for (prop in c("P39", "P69")) {
                for (s in dc[[prop]]) {
                    v <- s[["v"]]
                    if (!is.character(v) || !startsWith(v, "Q")) next
                    qq <- s[["q"]]
                    gr <- unlist(Filter(is.character, qq[["P512"]]))
                    filas[[length(filas) + 1L]] <<- c(
                        d[["id"]], prop, v, .wd_fecha10(qq, "P580"),
                        .wd_fecha10(qq, "P582"), paste(gr, collapse = "|")
                    )
                    items <<- c(items, v)
                }
            }
        }
    })
    items <- unique(items)
    f1 <- file.path(salida, "wd_p39_p69.tsv")
    .escribir_lineas(c(
        "qid\tprop\tvalor\tdesde\thasta\tgrado",
        vapply(filas, paste, "", collapse = "\t")
    ), f1)
    out <- character(0)
    .jsonl_trozos(file.path(extracto, "entidades.jsonl.gz"), function(l) {
        l <- l[.wd_qid_linea(l) %in% items]
        for (linea in l) {
            d <- jsonlite::parse_json(linea, bigint_as_char = TRUE)
            dc <- d[["declaraciones"]]
            et <- gsub("\t", " ", .wd_etiqueta(d[["etiquetas"]]), fixed = TRUE)
            out <<- c(out, paste(c(
                d[["id"]], et, .wd_lista(dc, "P31"), .wd_lista(dc, "P279"),
                .wd_lista(dc, "P17"), .wd_lista(dc, "P1454")
            ), collapse = "\t"))
        }
    })
    f2 <- file.path(salida, "wd_items.tsv")
    .escribir_lineas(c("qid\tetiqueta\tp31\tp279\tp17\tp1454", out), f2)
    fuente <- jsonlite::fromJSON(
        file.path(extracto, "manifiesto.json")
    )[["fuente"]]
    man <- list(
        fuente = fuente, personas = length(quiero), filas = length(filas),
        items = length(items),
        sha256_entrada = list(
            personas.jsonl.gz = .sha256_archivo(
                file.path(extracto, "personas.jsonl.gz")
            ),
            entidades.jsonl.gz = .sha256_archivo(
                file.path(extracto, "entidades.jsonl.gz")
            )
        ),
        sha256 = list(
            wd_p39_p69.tsv = .sha256_archivo(f1),
            wd_items.tsv = .sha256_archivo(f2)
        )
    )
    .escribir_lineas(.py_json_ind(man, 2L, ascii = TRUE),
                     file.path(salida, "manifiesto.json"), eol = "")
    message(length(filas), " filas P39/P69, ", length(items),
            " cargos o centros")
    invisible(length(filas))
}
