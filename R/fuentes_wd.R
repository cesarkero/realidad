# =============================================================================
# fuentes_wd.R — Personas del extracto local de Wikidata cuyo nombre coincide
# con alguien de las listas de 2026, y lo que publican
#
# Lo lee R/fuentes_personas.R.
# =============================================================================

# `norm()` del .py: sin apóstrofos, NFKD sin marcas, minúsculas y solo
# letras a-z separadas por un espacio (vectorizada)
.fwd_norm <- function(s) {
    s[is.na(s)] <- ""
    s <- gsub("[’'`´]", "", s, perl = TRUE)
    s <- stringi::stri_trans_nfkd(s)
    # sin las marcas con clase de combinación (`unicodedata.combining()`)
    s <- stringi::stri_replace_all_regex(s, "\\P{ccc=0}", "")
    s <- stringi::stri_trans_tolower(s)
    s <- gsub("[^a-z ]", " ", s, perl = TRUE)
    trimws(gsub(" +", " ", s))
}

# Declaraciones sin fecha de fin (P582): cuenta, web o partido vigentes
.fwd_vigentes <- function(d, p) {
    Filter(function(x) is.null(x[["q"]]) || is.null(x[["q"]][["P582"]]), d[[p]])
}

#' Personas de Wikidata con el nombre de un candidato de 2026
#'
#' Sin red: extrae del extracto local de Wikidata las personas cuya
#' etiqueta o alias coincide (normalizado) con alguien de las listas de 2026
#' (`web/datos/listas/2026.json`), con lo que publican (web, redes, partido
#' y cargos) y las etiquetas de sus partidos, cargos y circunscripciones.
#' Escribe `wd_candidatos.json` y su sha256 (`wd_candidatos.sha256`).
#' @param extracto carpeta del extracto
#' @param listas JSON de las listas de 2026
#' @param salida carpeta de salida
#' @return invisible: número de personas
#' @export
fuentes_wd <- function(extracto = "fuentes/WIKIDATA/extracto",
                       listas = "web/datos/listas/2026.json",
                       salida = "fuentes/FUENTES") {
    lst <- jsonlite::fromJSON(listas, simplifyVector = FALSE)
    nombres <- character(0)
    for (p in lst[["provincias"]]) {
        for (cam in c("congreso", "senado")) {
            for (c in p[[cam]]) {
                tu <- c(c[["t"]], c[["u"]])
                nombres <- c(nombres, vapply(tu, function(t) t[["n"]], ""))
            }
        }
    }
    claves <- unique(.fwd_norm(nombres))
    message(length(claves), " claves")
    # 1) qid por nombre (etiqueta o alias)
    lin <- readLines(gzfile(file.path(extracto, "personas_nombres.tsv.gz")),
                     encoding = "UTF-8", warn = FALSE)[-1]
    p <- stringi::stri_split_fixed(lin, "\t")
    p <- p[lengths(p) >= 5]
    q <- vapply(p, `[`, "", 1)
    al <- strsplit(vapply(p, `[`, "", 5), "|", fixed = TRUE)
    nom <- c(vapply(p, `[`, "", 2), vapply(p, `[`, "", 3), unlist(al))
    fila <- c(seq_along(q), seq_along(q), rep(seq_along(q), lengths(al)))
    ok <- nzchar(nom)
    n2 <- .fwd_norm(nom[ok])
    fila <- fila[ok]
    dentro <- n2 %in% claves
    q2k <- split(n2[dentro], q[fila[dentro]])
    message(length(q2k), " qids con nombre coincidente")
    # 2) declaraciones
    recs <- list()
    qs_lab <- character(0)
    .jsonl_trozos(file.path(extracto, "personas.jsonl.gz"), function(l) {
        l <- l[.wd_qid_linea(l) %in% names(q2k)]
        for (linea in l) {
            o <- jsonlite::parse_json(linea, bigint_as_char = TRUE)
            d <- o[["declaraciones"]]
            qid <- o[["id"]]
            e <- o[["etiquetas"]]
            et <- if (length(e[["es"]]) && nzchar(e[["es"]])) {
                e[["es"]]
            } else if (length(e[["mul"]]) && nzchar(e[["mul"]])) {
                e[["mul"]]
            } else if (length(e)) {
                e[[1]]
            } else {
                NULL
            }
            r <- list(
                qid = qid, etiqueta = et, descripcion = o[["descripcion"]],
                claves = as.list(.orden_c(unique(q2k[[qid]]))),
                eswiki = o[["enlaces"]][["eswiki"]],
                sitelinks = length(o[["enlaces"]])
            )
            for (pp in c("P856", "P2002", "P2003", "P2013", "P2397",
                         "P7085")) {
                v <- lapply(.fwd_vigentes(d, pp), function(x) x[["v"]])
                if (length(v)) r[[pp]] <- v
            }
            r["P102"] <- list(lapply(d[["P102"]], function(x) x[["v"]]))
            cargos <- lapply(d[["P39"]], function(x) {
                qq <- x[["q"]]
                qs_lab <<- c(qs_lab, x[["v"]], unlist(qq[["P768"]]))
                list(v = x[["v"]], desde = .wd_q1(qq, "P580"),
                     hasta = .wd_q1(qq, "P582"),
                     dist = if (length(qq[["P768"]])) qq[["P768"]] else list())
            })
            r["P39"] <- list(cargos)
            qs_lab <<- c(qs_lab, unlist(r[["P102"]]))
            recs[[qid]] <<- r
        }
    })
    qs_lab <- unique(qs_lab)
    message(length(recs), " personas")
    # 3) etiquetas de partidos, cargos y circunscripciones
    f_et <- file.path(extracto, "etiquetas.tsv.gz")
    hdr <- stringi::stri_split_fixed(readLines(gzfile(f_et), n = 1,
                                               encoding = "UTF-8"), "\t")[[1]]
    lab <- list()
    if (length(qs_lab)) {
        pat <- tempfile(fileext = ".txt")
        writeLines(paste0(qs_lab, "\t"), pat)
        el <- system2("sh", c("-c", shQuote(sprintf(
            "zcat %s | tail -n +2 | LC_ALL=C grep -F -f %s", shQuote(f_et),
            shQuote(pat)
        ))), stdout = TRUE)
        unlink(pat)
        Encoding(el) <- "UTF-8"
        pe <- stringi::stri_split_fixed(el, "\t")
        for (x in pe) {
            if (x[1] %in% qs_lab && is.null(lab[[x[1]]])) {
                lab[[x[1]]] <- as.list(x[-1])
            }
        }
    }
    message(length(lab), " de ", length(qs_lab), " etiquetas")
    out <- list(
        generado = format(Sys.time(), "%Y-%m-%dT%H:%M"),
        cabecera_etiquetas = as.list(hdr),
        etiquetas = if (length(lab)) {
            lab
        } else {
            stats::setNames(list(), character(0))
        },
        personas = unname(recs)
    )
    b <- .py_json_ind(out)
    dir.create(salida, showWarnings = FALSE, recursive = TRUE)
    f <- file.path(salida, "wd_candidatos.json")
    .escribir_lineas(b, f, eol = "")
    .escribir_lineas(paste0(.sha256_archivo(f), "  wd_candidatos.json"),
                     file.path(salida, "wd_candidatos.sha256"))
    message("ok ", file.size(f))
    invisible(length(recs))
}
