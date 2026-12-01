# =============================================================================
# wikidata_tablas.R — Tablas planas de las personas del extracto de Wikidata
#
# Las lee R/wikidata_extracto.R.
# =============================================================================

# Propiedades que van a personas_decl.tsv.gz, en este orden
.WT_PROPS <- c(
    "P21", "P27", "P19", "P20", "P569", "P570", "P102", "P39", "P106", "P108",
    "P463", "P69", "P1416", "P2389", "P488", "P496", "P2397", "P2002",
    "P12361", "P856", "P18"
)
.WT_ESPANA <- c("Q29", "Q13474305", "Q80702")

# `str(v)` de Python para un valor leído de JSON
.wd_py_str <- function(v) {
    if (is.null(v)) return("None")
    if (is.logical(v)) return(if (v) "True" else "False")
    if (is.integer(v)) return(as.character(v))
    if (is.numeric(v)) return(.py_float(v))
    as.character(v)
}

# `limpio()` del .py: vacío si falta, listas unidas por «,», sin tabuladores
# ni saltos de línea
.wd_limpio <- function(v) {
    if (is.null(v)) return("")
    s <- if (is.list(v)) {
        paste(vapply(v, .wd_py_str, ""), collapse = ",")
    } else {
        .wd_py_str(v)
    }
    gsub("[\t\n]", " ", s)
}

# Primer valor de un calificador (P580, P582) o NULL
.wd_q1 <- function(q, p) {
    v <- q[[p]]
    if (length(v)) v[[1]] else NULL
}

#' Tablas planas de las personas del extracto de Wikidata
#'
#' Lee `personas.jsonl.gz` del extracto local (de
#' `procesos/10_recoger/wikidata_extraer.py`, sin red) y escribe en la misma
#' carpeta:
#' - `personas_nombres.tsv.gz`: qid, etiqueta en español, en mul,
#'   descripción en español, alias en español (separados por «|») y si tiene
#'   P27 España;
#' - `personas_decl.tsv.gz`: una fila por declaración de las propiedades de
#'   `.WT_PROPS`, con su valor, inicio (P580) y fin (P582).
#'
#' El contenido es el mismo que daba el .py (los .gz difieren solo en la
#' cabecera de gzip).
#' @param dir carpeta del extracto
#' @return invisible: número de personas
#' @export
wikidata_tablas <- function(dir = "fuentes/WIKIDATA/extracto") {
    fn <- gzfile(file.path(dir, "personas_nombres.tsv.gz"), "wb",
                 compression = 1)
    on.exit(close(fn), add = TRUE)
    fd <- gzfile(file.path(dir, "personas_decl.tsv.gz"), "wb", compression = 1)
    on.exit(close(fd), add = TRUE)
    escribe <- function(con, l) {
        writeBin(charToRaw(enc2utf8(paste0(l, "\n", collapse = ""))), con)
    }
    escribe(fn, "qid\tetiqueta_es\tetiqueta_mul\tdescripcion\talias\tespana")
    escribe(fd, "qid\tprop\tvalor\tinicio\tfin")
    n <- 0L
    .jsonl_trozos(file.path(dir, "personas.jsonl.gz"), function(lineas) {
        nom <- character(length(lineas))
        dec <- vector("list", length(lineas))
        for (i in seq_along(lineas)) {
            x <- jsonlite::parse_json(lineas[i], bigint_as_char = TRUE)
            q <- x[["id"]]
            d <- x[["declaraciones"]]
            e <- x[["etiquetas"]]
            p27 <- vapply(d[["P27"]], function(c) .wd_py_str(c[["v"]]), "")
            es <- as.integer(any(p27 %in% .WT_ESPANA))
            nom[i] <- paste(c(
                q, .wd_limpio(e[["es"]]), .wd_limpio(e[["mul"]]),
                .wd_limpio(x[["descripcion"]]),
                .wd_limpio(paste(unlist(x[["alias"]]), collapse = "|")),
                as.character(es)
            ), collapse = "\t")
            fil <- character(0)
            for (p in .WT_PROPS) {
                for (c in d[[p]]) {
                    qu <- c[["q"]]
                    fil <- c(fil, paste(c(
                        q, p, .wd_limpio(c[["v"]]),
                        .wd_limpio(.wd_q1(qu, "P580")),
                        .wd_limpio(.wd_q1(qu, "P582"))
                    ), collapse = "\t"))
                }
            }
            dec[[i]] <- fil
        }
        escribe(fn, nom)
        d2 <- unlist(dec)
        if (length(d2)) escribe(fd, d2)
        n <<- n + length(lineas)
    })
    message(n, " personas")
    invisible(n)
}
