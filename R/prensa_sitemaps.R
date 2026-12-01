# =============================================================================
# prensa_sitemaps.R — Titulares de diarios desde sus sitemaps de noticias
# =============================================================================

#' Titulares de diarios desde sus sitemaps de noticias (Google News)
#'
#' Catálogo: `modelo/prensa/sitemaps.csv` (medio, sitemap); añadir un medio
#' es una línea. Respeta robots.txt (reglas de `urllib.robotparser`, como
#' antes), User-Agent del proyecto, una sola petición por medio y pausa de
#' 5 s. Archiva cada XML con su sha256 en
#' `fuentes/MEDIOS/prensa/<medio>/<AAAAMMDD_HHMM>.xml` y en el manifiesto, y
#' acumula los titulares (medio, fecha, título, dirección y sha256 del XML)
#' en `fuentes/MEDIOS/prensa/titulares.tsv`, sin repetir dirección. Sin base
#' de datos. Lo llama el diario (`procesos/40_publicar/diario.R`).
#' @param catalogo CSV de sitemaps
#' @param base carpeta de archivo y de `titulares.tsv`
#' @param pausa segundos tras cada medio
#' @return número de titulares nuevos, invisible
#' @export
prensa_sitemaps <- function(
        catalogo = file.path(.raiz(), "modelo", "prensa", "sitemaps.csv"),
        base = file.path(.raiz(), "fuentes", "MEDIOS", "prensa"),
        pausa = 5) {
    dir.create(base, showWarnings = FALSE, recursive = TRUE)
    tsv <- file.path(base, "titulares.tsv")
    vistas <- new.env(hash = TRUE, parent = emptyenv())
    previo <- .csv_leer(tsv, sep = "\t")
    for (u in previo$url) assign(u, TRUE, envir = vistas)
    filas <- list()
    nuevos <- 0L
    cat_ <- .csv_leer(catalogo)
    for (k in seq_len(nrow(cat_))) {
        medio <- cat_$medio[k]
        sm <- cat_$sitemap[k]
        datos <- tryCatch({
            if (!isTRUE(.robots_url_ok(sm))) {
                message("robots.txt no lo permite: ", medio)
                NULL
            } else {
                httr2::request(sm) |>
                    httr2::req_user_agent(.UA_PROYECTO) |>
                    httr2::req_timeout(60) |>
                    httr2::req_perform() |>
                    httr2::resp_body_raw()
            }
        }, error = function(e) {
            message("sin respuesta: ", medio, " ", conditionMessage(e))
            NULL
        })
        if (is.null(datos)) next
        sha <- .sha256_raw(datos)
        ahora <- format(Sys.time(), "%Y%m%d_%H%M")
        d <- file.path(base, gsub("(*UCP)\\W+", "_", medio, perl = TRUE))
        dir.create(d, showWarnings = FALSE)
        writeBin(datos, file.path(d, paste0(ahora, ".xml")))
        .escribir_lineas(paste(medio, ahora, sha, sm, sep = "\t"),
                         file.path(base, "manifiesto_sha256.tsv"),
                         append = TRUE)
        n <- 0L
        for (x in .ps_titulares(datos)) {
            if (!exists(x[1], envir = vistas, inherits = FALSE)) {
                assign(x[1], TRUE, envir = vistas)
                n <- n + 1L
                filas[[length(filas) + 1L]] <- c(
                    medio, substr(x[2], 1, 10), gsub("[\t\n]", " ", x[3]),
                    x[1], sha
                )
            }
        }
        message(medio, " nuevos ", n)
        nuevos <- nuevos + n
        Sys.sleep(pausa)
    }
    nuevo <- !file.exists(tsv)
    m <- matrix(unlist(filas), ncol = 5, byrow = TRUE,
                dimnames = list(NULL, c("medio", "fecha", "titulo", "url",
                                        "sha256_xml")))
    df <- as.data.frame(m, stringsAsFactors = FALSE)
    .csv_escribir(df, tsv, sep = "\t", eol = "\n", cabecera = nuevo,
                  append = TRUE)
    message("total nuevos ", nuevos)
    invisible(nuevos)
}

# (loc, fecha, título) de cada hijo de la raíz de un sitemap, como hacía
# ElementTree: el primer <loc>, la última fecha de publicación y el último
# título (texto hasta el primer hijo, sin espacios a los lados)
.ps_titulares <- function(datos) {
    doc <- xml2::read_xml(datos, options = c("NOCDATA", "HUGE"))
    out <- list()
    texto <- function(e) {
        ts <- character(0)
        for (h in xml2::xml_contents(e)) {
            ty <- xml2::xml_type(h)
            if (ty == "element") break
            if (ty %in% c("text", "cdata")) ts <- c(ts, xml2::xml_text(h))
        }
        .py_strip(paste(ts, collapse = ""))
    }
    for (u in xml2::xml_children(xml2::xml_root(doc))) {
        loc <- pub <- tit <- NULL
        for (e in c(list(u), xml2::xml_find_all(u, ".//*"))) {
            t <- xml2::xml_name(e)
            if (t == "loc" && is.null(loc)) {
                loc <- texto(e)
            } else if (t == "publication_date") {
                pub <- texto(e)
            } else if (t == "title") {
                tit <- texto(e)
            }
        }
        if (!is.null(loc) && nzchar(loc) && !is.null(tit) && nzchar(tit)) {
            out[[length(out) + 1L]] <- c(loc, if (is.null(pub)) "" else pub,
                                         tit)
        }
    }
    out
}
