# =============================================================================
# estudios_wikidata.R — Estudios (P69) de personas verificadas y ficha de sus
# centros, del extracto local de Wikidata
#
# Lo leen las funciones de R/estudios.R.
# =============================================================================

.EW_PROPS <- c("P31", "P279", "P17", "P1454", "P749", "P127", "P140", "P361")

# `anio()` del .py: los cuatro primeros dígitos de una fecha de Wikidata
.ew_anio <- function(v) {
    if (!length(v) || !is.character(v[[1]])) return("")
    s <- sub("^\\++", "", v[[1]])
    a <- substr(s, 1, 4)
    if (grepl("^[0-9]+$", a)) a else ""
}

# `limpio()` del .py
.ew_limpio <- function(x) gsub("[\t\n]", " ", x)

# Un texto del JSON o "" (como `d.get(k, "")`)
.ew_txt <- function(x) if (is.null(x)) "" else x

# QID que son valor de una propiedad, unidos por «|» (como
# `"|".join(s.get("v", "") for s in … if str(s.get("v", "")).startswith("Q"))`)
.ew_qs <- function(dc, p) {
    v <- vapply(dc[[p]], function(s) {
        if (is.null(s[["v"]])) "" else .wd_py_str(s[["v"]])
    }, "")
    paste(v[startsWith(v, "Q")], collapse = "|")
}

# Etiqueta (segunda columna) de etiquetas.tsv.gz para los QID pedidos, con
# zcat y grep como .wd_tsv(); si un QID se repite, vale la última fila
.ew_etiquetas_tsv <- function(ruta, qids) {
    if (!length(qids)) return(character(0))
    pat <- tempfile(fileext = ".txt")
    on.exit(unlink(pat))
    writeLines(paste0(qids, "\t"), pat)
    lin <- system2("sh", c("-c", shQuote(sprintf(
        "zcat %s | LC_ALL=C grep -F -f %s", shQuote(ruta), shQuote(pat)
    ))), stdout = TRUE)
    Encoding(lin) <- "UTF-8"
    p <- strsplit(lin, "\t", fixed = TRUE)
    id <- vapply(p, `[`, "", 1)
    et <- vapply(p, function(x) if (length(x) >= 2) x[2] else "", "")
    ok <- id %in% qids
    out <- et[ok]
    names(out) <- id[ok]
    out[!duplicated(names(out), fromLast = TRUE)]
}

#' Estudios (P69) de personas verificadas y ficha de sus centros
#'
#' Lee solo el extracto local del volcado de Wikidata (sin SPARQL ni API):
#' - `personas.jsonl.gz`: P69 (educado en) con P580/P582 (desde/hasta), P512
#'   (título) y P812 (especialidad);
#' - `entidades.jsonl.gz`: ficha del centro (P31, P279, P17, P1454, P749,
#'   P127, P140, P361);
#' - `etiquetas.tsv.gz`: etiquetas en español de clases, organizaciones y
#'   títulos que falten.
#'
#' Escribe en `salida`: `estudios_wd.tsv`, `centros_wd.tsv`,
#' `etiquetas_wd.tsv`, `educacion_wd.tsv` y `manifiesto.json` (sha256).
#' `educacion_wd.tsv`: todas las entidades del extracto cuya
#' clase P31 está en `clases` y los «padres» (P749, P361, P127) de los
#' centros, hasta 2 niveles. Sirve para reconocer por nombre exacto un
#' centro sin QID («Cornell University») y para heredar la titularidad de
#' la institución madre («Escuela de Derecho Harvard» → Universidad de
#' Harvard).
#' @param extracto carpeta del extracto
#' @param qids archivo con un QID por línea
#' @param salida carpeta de salida
#' @param clases CSV con la columna `clase`
#' @return invisible: el manifiesto (lista)
#' @export
estudios_wikidata <- function(extracto = "fuentes/WIKIDATA/extracto", qids,
                              salida,
                              clases = "modelo/verdad/estudios_clases_wd.csv") {
    cl <- unique(.csv_leer(clases)[["clase"]])
    dir.create(salida, showWarnings = FALSE, recursive = TRUE)
    qs <- trimws(readLines(qids, encoding = "UTF-8", warn = FALSE))
    qs <- unique(qs[nzchar(qs)])
    filas <- list()
    centros <- character(0)
    otros <- character(0)
    .jsonl_trozos(file.path(extracto, "personas.jsonl.gz"), function(l) {
        l <- l[.wd_qid_linea(l) %in% qs]
        for (linea in l) {
            d <- jsonlite::parse_json(linea, bigint_as_char = TRUE)
            for (st in d[["declaraciones"]][["P69"]]) {
                q <- st[["q"]]
                c <- .ew_txt(st[["v"]])
                if (!startsWith(c, "Q")) next
                centros <<- c(centros, c)
                gs <- unlist(Filter(is.character, q[["P512"]]))
                es <- unlist(Filter(is.character, q[["P812"]]))
                otros <<- c(otros, gs, es)
                filas[[length(filas) + 1L]] <<- c(
                    d[["id"]], c, .ew_anio(q[["P580"]]), .ew_anio(q[["P582"]]),
                    paste(gs, collapse = "|"), paste(es, collapse = "|"),
                    .ew_txt(st[["r"]])
                )
            }
        }
    })
    centros <- unique(centros)
    # entidades: ficha corta de todas (para el recorrido a los padres)
    ids <- character(0)
    etiq <- character(0)
    todo <- list()
    .jsonl_trozos(file.path(extracto, "entidades.jsonl.gz"), function(l) {
        n <- length(l)
        id <- character(n)
        et1 <- character(n)
        td <- vector("list", n)
        for (k in seq_len(n)) {
            d <- jsonlite::parse_json(l[k], bigint_as_char = TRUE)
            et <- d[["etiquetas"]]
            id[k] <- d[["id"]]
            et1[k] <- .wd_etiqueta(et)
            dc <- d[["declaraciones"]]
            td[[k]] <- c(.ew_txt(et[["es"]]), .ew_txt(et[["en"]]),
                         .ew_txt(et[["ca"]]), .ew_txt(et[["mul"]]),
                         vapply(.EW_PROPS, function(p) .ew_qs(dc, p), "",
                                USE.NAMES = FALSE))
        }
        ids <<- c(ids, id)
        etiq <<- c(etiq, et1)
        todo <<- c(todo, td)
    })
    # como en un dict de Python: si un id se repite, vale el último
    ult <- !duplicated(ids, fromLast = TRUE)
    names(etiq) <- ids
    etiq <- etiq[ult]
    names(todo) <- ids
    todo <- todo[ult]
    ficha <- lapply(todo[intersect(names(todo), centros)], function(v) {
        v[c(1:3, 5:length(v))]
    })
    for (v in ficha) {
        for (x in v[-(1:3)]) {
            otros <- c(otros, strsplit(x, "|", fixed = TRUE)[[1]])
        }
    }
    otros <- unique(otros[nzchar(otros)])
    cand <- unique(c(otros, setdiff(centros, names(ficha))))
    tiene <- cand %in% names(etiq) & nzchar(etiq[cand])
    tiene[is.na(tiene)] <- FALSE
    falta <- cand[!tiene]
    if (length(falta)) {
        e2 <- .ew_etiquetas_tsv(file.path(extracto, "etiquetas.tsv.gz"), falta)
        etiq[names(e2)] <- e2
    }
    et_de <- function(x) {
        v <- etiq[x]
        v[is.na(v)] <- ""
        unname(v)
    }
    p31 <- vapply(todo, `[`, "", 5)
    edu <- names(todo)[vapply(strsplit(p31, "|", fixed = TRUE), function(z) {
        any(z %in% cl)
    }, TRUE)]
    padres <- character(0)
    nivel <- unique(c(centros, edu))
    kp <- 4L + match(c("P749", "P361", "P127"), .EW_PROPS)
    for (vuelta in 1:2) {
        nuevo <- character(0)
        for (i in nivel) {
            v <- todo[[i]]
            if (!is.null(v)) {
                for (k in kp) {
                    nuevo <- c(nuevo, strsplit(v[k], "|", fixed = TRUE)[[1]])
                }
            }
        }
        nuevo <- setdiff(unique(nuevo[nzchar(nuevo)]), c(padres, edu))
        padres <- c(padres, nuevo)
        nivel <- nuevo
    }
    props_min <- tolower(.EW_PROPS)
    todos_edu <- .orden_c(unique(c(edu, padres)))
    lin_edu <- character(0)
    for (i in todos_edu) {
        v <- todo[[i]]
        if (is.null(v)) next
        lin_edu <- c(lin_edu, paste0(
            i, "\t", paste(.ew_limpio(v), collapse = "\t"), "\t",
            if (i %in% edu) "clase" else "padre"
        ))
    }
    f_edu <- file.path(salida, "educacion_wd.tsv")
    .escribir_lineas(c(paste0(
        "centro\tes\ten\tca\tmul\t", paste(props_min, collapse = "\t"),
        "\tmotivo"
    ), lin_edu), f_edu)
    f_est <- file.path(salida, "estudios_wd.tsv")
    .escribir_lineas(c(
        "qid\tcentro\tdesde\thasta\tgrado\tespecialidad\trango",
        vapply(filas, paste, "", collapse = "\t")
    ), f_est)
    lin_c <- vapply(.orden_c(centros), function(c) {
        v <- ficha[[c]]
        if (is.null(v)) v <- c(et_de(c), "", "", rep("", length(.EW_PROPS)))
        paste0(c, "\t", paste(.ew_limpio(v), collapse = "\t"))
    }, "", USE.NAMES = FALSE)
    f_cen <- file.path(salida, "centros_wd.tsv")
    .escribir_lineas(c(paste0(
        "centro\tes\ten\tca\t", paste(props_min, collapse = "\t")
    ), lin_c), f_cen)
    todas <- .orden_c(unique(c(otros, centros)))
    f_et <- file.path(salida, "etiquetas_wd.tsv")
    .escribir_lineas(c(
        "qid\tetiqueta",
        if (length(todas)) paste0(todas, "\t", .ew_limpio(et_de(todas)))
    ), f_et)
    m1 <- jsonlite::fromJSON(file.path(extracto, "manifiesto.json"))
    m2 <- jsonlite::fromJSON(file.path(extracto, "manifiesto_entidades.json"))
    sh <- function(m, n) {
        if (is.null(m[["sha256"]][[n]])) "" else m[["sha256"]][[n]]
    }
    man <- list(
        fuente = m1[["fuente"]], personas_pedidas = length(qs),
        filas_p69 = length(filas), centros = length(centros),
        centros_con_ficha = length(ficha), educacion = length(edu),
        padres = length(padres),
        sha256_entrada = list(
            personas.jsonl.gz = sh(m1, "personas.jsonl.gz"),
            entidades.jsonl.gz = sh(m2, "entidades.jsonl.gz"),
            etiquetas.tsv.gz = sh(m1, "etiquetas.tsv.gz")
        ),
        sha256 = list(
            estudios_wd.tsv = .sha256_archivo(f_est),
            centros_wd.tsv = .sha256_archivo(f_cen),
            etiquetas_wd.tsv = .sha256_archivo(f_et),
            educacion_wd.tsv = .sha256_archivo(f_edu)
        )
    )
    .escribir_lineas(.py_json_ind(man, 2L), file.path(salida,
                                                      "manifiesto.json"),
                     eol = "")
    cat(.py_json_ind(man), "\n", sep = "")
    invisible(man)
}
