# =============================================================================
# firmas_wikidata.R — Foto de Wikidata para las firmas de OPINIÓN
# y para los contertulios sin foto
#
# Lanzador: procesos/10_recoger/firmas_wikidata.R (lo llama
# procesos/10_recoger/contertulios_fotos.sh).
# =============================================================================

.FW_OFICIOS <- c(
    Q1930187 = "periodista", Q1086863 = "columnista", Q36180 = "escritor",
    Q6625963 = "novelista", Q11774202 = "ensayista", Q49757 = "poeta",
    Q947873 = "presentador de televisión", Q2722764 = "locutor de radio",
    Q15981151 = "periodista de opinión", Q1607826 = "editor",
    Q188094 = "economista", Q201788 = "historiador", Q4964182 = "filósofo",
    Q1238570 = "politólogo", Q2306091 = "sociólogo",
    Q1622272 = "profesor universitario", Q40348 = "abogado",
    Q245068 = "humorista", Q82955 = "político",
    Q1371378 = "crítico literario", Q4220892 = "crítico de cine",
    Q333634 = "traductor", Q2526255 = "director de cine",
    Q28389 = "guionista", Q3589290 = "corresponsal",
    Q42909 = "periodista (genérico)", Q4263842 = "crítico",
    Q13590141 = "comentarista"
)
.FW_NUCLEO <- c(
    "periodista", "columnista", "escritor", "novelista", "ensayista", "poeta",
    "periodista de opinión", "crítico", "crítico literario", "comentarista",
    "editor", "corresponsal", "periodista (genérico)", "crítico de cine"
)
.FW_ACAD <- c(
    "economista", "historiador", "filósofo", "politólogo", "sociólogo",
    "profesor universitario", "abogado"
)
.FW_DESC_OK <- c(
    "periodista", "escritor", "articulista", "columnista", "poeta",
    "ensayista", "economista", "catedrático", "profesor", "historiador",
    "filósofo", "jurista", "antropólogo", "politólogo", "sociólogo", "analista"
)
.FW_CAB <- c("firma", "qid", "archivo", "ocupaciones", "descripcion",
             "creado_por")

# qid de modelo/opinion/firmas_excluir.tsv (firma, medio, qid, motivo)
.fw_excluidos <- function() {
    ruta <- file.path(.raiz(), "modelo", "opinion", "firmas_excluir.tsv")
    d <- .csv_leer(ruta, sep = "\t", comillas = FALSE)
    if (is.null(d)) return(character(0))
    d[["qid"]][nzchar(d[["qid"]])]
}

# `.fw_aceptable()` (revisión jurídica): oficio de
# prensa o escritura (NUCLEO) o académico (ACAD), y fuera quien Wikidata
# describe como político sin otra profesión de las que escriben columnas
.fw_aceptable <- function(ocupaciones, desc, qid = "",
                          excluidos = .fw_excluidos()) {
    if (qid %in% excluidos) return(FALSE)
    if (!any(ocupaciones %in% c(.FW_NUCLEO, .FW_ACAD))) return(FALSE)
    d <- stringi::stri_trans_tolower(if (is.na(desc)) "" else desc)
    !(grepl("polític", d, fixed = TRUE) &&
          !any(vapply(.FW_DESC_OK, grepl, TRUE, x = d, fixed = TRUE)))
}

# `norma()` del .py: minúsculas, sin marcas diacríticas, «.» como espacio y
# espacios simples (vectorizada)
.fw_norma <- function(s) {
    s[is.na(s)] <- ""
    s <- stringi::stri_trans_nfd(stringi::stri_trans_tolower(s))
    s <- gsub("\\p{Mn}", "", s, perl = TRUE)
    s <- gsub(".", " ", s, fixed = TRUE)
    .py_strip(.py_espacios(s))
}

# Escribe la tabla de firmas como `csv.writer(delimiter="\t")` (fin de
# línea \r\n)
.fw_escribir <- function(filas, ruta) {
    df <- if (length(filas)) {
        as.data.frame(do.call(rbind, filas), stringsAsFactors = FALSE)
    } else {
        as.data.frame(matrix(character(0), 0, 6), stringsAsFactors = FALSE)
    }
    names(df) <- .FW_CAB
    .csv_escribir(df, ruta, sep = "\t")
}

#' Aplica solo el filtro de la regla v2 a un TSV de firmas ya hecho
#'
#' Como `firmas_wikidata.py --refiltrar entrada salida`.
#' @param entrada TSV con las columnas de `firmas_wikidata()`
#' @param salida TSV de salida
#' @return invisible: filas que quedan
#' @export
firmas_refiltrar <- function(entrada, salida) {
    d <- .csv_leer(entrada, sep = "\t", comillas = FALSE)
    ex <- .fw_excluidos()
    filas <- list()
    for (i in seq_len(nrow(d))) {
        r <- d[i, ]
        oc <- strsplit(r[["ocupaciones"]], "|", fixed = TRUE)[[1]]
        if (.fw_aceptable(oc, r[["descripcion"]], r[["qid"]], ex)) {
            filas[[length(filas) + 1L]] <- unlist(r[, .FW_CAB, with = FALSE])
        }
    }
    .fw_escribir(filas, salida)
    message(nrow(d), " -> ", length(filas))
    invisible(length(filas))
}

#' Foto de Wikidata para las firmas de OPINIÓN y los contertulios
#'
#' Las firmas que no están en la base (periodistas, columnistas) no tienen
#' foto. Se buscan en el extracto local del volcado de Wikidata (sin SPARQL
#' ni API, que prohíben sus robots.txt):
#' 1. nombre: la firma, sin tildes ni mayúsculas, igual a la etiqueta en
#'    español, la etiqueta multilingüe o un alias de una persona del
#'    extracto;
#' 2. sin dudas: una sola persona con ese nombre (o una sola marcada como de
#'    España si hay varias);
#' 3. de oficio compatible: alguna ocupación (P106) de `.FW_OFICIOS`;
#' 4. con foto (P18);
#' 5. firma de dos palabras o más, y persona viva o muerta después de 2015
#'    (P570);
#' 6. revisión jurídica (exactitud art. 5.1.d RGPD):
#'    `.fw_aceptable()`.
#'
#' Escribe un TSV con firma, qid, archivo, ocupaciones y descripción. Es
#' una coincidencia por nombre hecha por el asistente: asistente:claude,
#' sin verificar. Si dos firmas eligen a la misma persona, se queda la
#' última (como en el .py, donde ese orden dependía del azar de los
#' conjuntos).
#' @param extracto carpeta del extracto
#' @param firmas archivo con una firma por línea
#' @param salida TSV de salida
#' @return invisible: filas escritas
#' @export
firmas_wikidata <- function(extracto = "fuentes/WIKIDATA/extracto", firmas,
                            salida) {
    fi <- .py_strip(readLines(firmas, encoding = "UTF-8", warn = FALSE))
    fi <- fi[nzchar(fi)]
    nf <- .fw_norma(fi)
    dos <- lengths(strsplit(nf, " ", fixed = TRUE)) >= 2 & nzchar(nf)
    # como un dict: la última firma con el mismo nombre normalizado gana
    buscadas <- fi[dos]
    names(buscadas) <- nf[dos]
    buscadas <- buscadas[!duplicated(names(buscadas), fromLast = TRUE)]
    lin <- readLines(gzfile(file.path(extracto, "personas_nombres.tsv.gz")),
                     encoding = "UTF-8", warn = FALSE)[-1]
    p <- strsplit(lin, "\t", fixed = TRUE)
    col <- function(k) {
        vapply(p, function(x) if (length(x) >= k) x[k] else "", "")
    }
    q <- col(1)
    al <- strsplit(col(5), "|", fixed = TRUE)
    nal <- lengths(al)
    largo <- data.frame(
        fila = c(seq_along(q), seq_along(q), rep(seq_along(q), nal)),
        n = c(.fw_norma(col(2)), .fw_norma(col(3)), .fw_norma(unlist(al))),
        stringsAsFactors = FALSE
    )
    largo <- largo[largo[["n"]] %in% names(buscadas), ]
    largo <- unique(largo[order(largo[["fila"]]), ])
    espana <- col(6) == "1"
    desc <- col(4)
    cand <- split(largo[["fila"]],
                  factor(largo[["n"]], levels = unique(largo[["n"]])))
    elegido <- list()
    for (n in names(cand)) {
        cs <- cand[[n]]
        if (length(cs) > 1) cs <- cs[espana[cs]]
        if (length(cs) == 1) {
            elegido[[q[cs]]] <- c(buscadas[[n]], desc[cs])
        }
    }
    # ficha.tsv.gz: foto (P18, la primera), ocupaciones (P106) y muerte (P570)
    f <- .wd_tsv("ficha.tsv.gz", names(elegido), dir = extracto)
    foto <- list()
    ocup <- list()
    muerte <- list()
    for (i in seq_len(nrow(f))) {
        k <- f[["qid"]][i]
        v <- f[["valor"]][i]
        if (is.na(v)) v <- ""
        if (f[["prop"]][i] == "P18" && is.null(foto[[k]])) {
            foto[[k]] <- v
        } else if (f[["prop"]][i] == "P106") {
            ocup[[k]] <- unique(c(ocup[[k]], v))
        } else if (f[["prop"]][i] == "P570") {
            muerte[[k]] <- substr(sub("^\\++", "", v), 1, 4)
        }
    }
    ex <- .fw_excluidos()
    orden <- order(vapply(elegido, `[`, "", 1), method = "radix")
    filas <- list()
    for (k in names(elegido)[orden]) {
        firma <- elegido[[k]][1]
        d <- elegido[[k]][2]
        oc <- intersect(ocup[[k]], names(.FW_OFICIOS))
        o <- .orden_c(unname(.FW_OFICIOS[oc]))
        m <- muerte[[k]]
        vivo <- is.null(m) || !grepl("^[0-9]+$", m) || as.integer(m) >= 2015
        if (!is.null(foto[[k]]) && length(o) && vivo &&
                .fw_aceptable(o, d, k, ex)) {
            filas[[length(filas) + 1L]] <- c(
                firma, k, foto[[k]], paste(o, collapse = "|"), d,
                "asistente:claude"
            )
        }
    }
    .fw_escribir(filas, salida)
    message(length(fi), " firmas · ", length(cand),
            " con nombre en Wikidata · ", length(elegido), " sin dudas · ",
            length(filas), " con oficio compatible y foto")
    invisible(length(filas))
}
