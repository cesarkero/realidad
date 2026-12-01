# =============================================================================
# verificador_indice.R — Índice local de verificaciones publicadas por
# verificadores (capa 4 del verificador)
#
# Lo llama cada 6 h el servicio del verificador
# (procesos/30_analizar/verificador.py) con el lanzador
# procesos/30_analizar/verificador_indice.R.
# =============================================================================

.VI_FUENTES <- data.frame(
    medio = c("maldita", "newtral", "newtral", "efe", "verificat"),
    nombre = c("feed", "feed", "news-sitemap", "feed", "post-sitemap1"),
    url = c("https://maldita.es/feed", "https://newtral.es/feed",
            "https://www.newtral.es/news-sitemap.xml",
            "https://verifica.efe.com/feed/",
            "https://www.verificat.cat/post-sitemap1.xml"),
    tipo = c("rss", "rss", "newsmap", "rss", "sitemap"),
    stringsAsFactors = FALSE
)

# `limpia()` del .py: sin etiquetas, sin entidades y con espacios simples
.vi_limpia <- function(s) {
    if (is.null(s) || is.na(s)) s <- ""
    .py_strip(.py_espacios(.html_unescape(gsub("<[^>]+>", " ", s,
                                               perl = TRUE))))
}

# `.text` de ElementTree: el texto (y CDATA) antes del primer hijo, o NULL
# si no hay nodo
.vi_texto <- function(n) {
    if (inherits(n, "xml_missing")) return(NULL)
    out <- ""
    for (k in xml2::xml_contents(n)) {
        t <- xml2::xml_type(k)
        if (t %in% c("text", "cdata")) {
            out <- paste0(out, xml2::xml_text(k))
        } else if (t == "element") {
            break
        }
    }
    out
}

# `findtext()` de ElementTree: el texto del primer nodo que casa, o ""
.vi_findtext <- function(n, xpath, ns = character(0)) {
    t <- .vi_texto(xml2::xml_find_first(n, xpath, ns))
    if (is.null(t)) "" else t
}

.VI_NS <- c(s = "http://www.sitemaps.org/schemas/sitemap/0.9",
            n = "http://www.google.com/schemas/sitemap-news/0.9")

# Entradas de un RSS, un news-sitemap o un sitemap (en este, el título sale
# del slug: aproximado)
.vi_items <- function(datos, tipo) {
    doc <- xml2::read_xml(datos, options = "HUGE")
    if (tipo == "rss") {
        return(lapply(xml2::xml_find_all(doc, "//item"), function(it) {
            ca <- vapply(xml2::xml_find_all(it, "category"), function(c) {
                .vi_limpia(.vi_texto(c))
            }, "")
            list(titulo = .vi_limpia(.vi_findtext(it, "title")),
                 enlace = .py_strip(.vi_findtext(it, "link")),
                 fecha = .vi_findtext(it, "pubDate"),
                 resumen = substr(.vi_limpia(.vi_findtext(it, "description")),
                                  1, 600),
                 categorias = as.list(utils::head(ca, 8)))
        }))
    }
    raiz <- xml2::xml_root(doc)
    urls <- xml2::xml_find_all(raiz, "./s:url", .VI_NS)
    if (tipo == "newsmap") {
        return(lapply(urls, function(u) {
            list(titulo = .vi_limpia(.vi_findtext(u, "n:news/n:title", .VI_NS)),
                 enlace = .py_strip(.vi_findtext(u, "s:loc", .VI_NS)),
                 fecha = .vi_findtext(u, "n:news/n:publication_date", .VI_NS),
                 resumen = "", categorias = list())
        }))
    }
    out <- list()
    for (u in urls) {
        loc <- .py_strip(.vi_findtext(u, "s:loc", .VI_NS))
        slug <- sub("^.*/", "", sub("/+$", "", loc))
        slug <- gsub("-", " ", slug, fixed = TRUE)
        if (nchar(slug) > 25) {
            out[[length(out) + 1L]] <- list(
                titulo = slug, enlace = loc,
                fecha = .vi_findtext(u, "s:lastmod", .VI_NS), resumen = "",
                categorias = list("(título tomado del slug)")
            )
        }
    }
    out
}

# Archiva una respuesta con su sha256 en fuentes/VERIFICADORES/<medio>/
.vi_archivar <- function(raiz, medio, nombre, datos) {
    d <- file.path(raiz, "fuentes/VERIFICADORES", medio)
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
    ahora <- Sys.time()
    ruta <- file.path(d, sprintf("%s_%s.xml", format(ahora, "%Y-%m-%d_%H%M"),
                                 nombre))
    writeBin(datos, ruta)
    sha <- digest::digest(datos, algo = "sha256", serialize = FALSE)
    mf <- file.path(d, "manifiesto_sha256.json")
    m <- if (file.exists(mf)) {
        jsonlite::fromJSON(mf, simplifyVector = FALSE)
    } else {
        list(carpeta = paste0("fuentes/VERIFICADORES/", medio),
             archivos = list())
    }
    iso <- format(ahora, "%Y-%m-%dT%H:%M:%S")
    m[["generado"]] <- iso
    m[["generado_por"]] <- "R/verificador_indice.R"
    m[["archivos"]][[length(m[["archivos"]]) + 1L]] <- list(
        ruta = basename(ruta), bytes = length(datos), modificado = iso,
        sha256 = sha
    )
    .escribir_lineas(.py_json_ind(m, 1L), mf, eol = "")
    sha
}

#' Índice local de verificaciones publicadas (capa 4 del verificador)
#'
#' Fuente SECUNDARIA: Maldita, Newtral, EFE Verifica y Verificat. Se leen
#' solo las rutas que su robots.txt permite (feeds RSS y sitemaps; Verificat
#' veta */feed/: solo su sitemap), con el User-Agent del proyecto, pausa de
#' 3 s y pocas peticiones. Cada respuesta se archiva con su sha256 en
#' `fuentes/VERIFICADORES/<medio>/` (`manifiesto_sha256.json`) y de ella se
#' extraen título, enlace, fecha, resumen y categorías a
#' `data/verificador/verificaciones.jsonl` (sin duplicados). El servicio del
#' verificador repite la pasada cada 6 h.
#' @param raiz raíz del proyecto
#' @param fuentes tabla de fuentes (medio, nombre, url, tipo)
#' @param pausa segundos tras cada petición
#' @param verbose escribir lo hecho
#' @return invisible: verificaciones nuevas
#' @export
verificador_indice <- function(raiz = .raiz(), fuentes = .VI_FUENTES,
                               pausa = 3, verbose = TRUE) {
    salida <- file.path(raiz, "data/verificador/verificaciones.jsonl")
    dir.create(dirname(salida), recursive = TRUE, showWarnings = FALSE)
    vistos <- character(0)
    if (file.exists(salida)) {
        l <- readLines(salida, encoding = "UTF-8", warn = FALSE)
        vistos <- unique(vapply(l, function(x) {
            jsonlite::parse_json(x)[["enlace"]]
        }, "", USE.NAMES = FALSE))
    }
    nuevos <- 0L
    for (i in seq_len(nrow(fuentes))) {
        f <- fuentes[i, ]
        r <- tryCatch({
            resp <- httr2::request(f$url) |>
                httr2::req_user_agent(.UA_PROYECTO) |>
                httr2::req_timeout(60) |>
                httr2::req_perform()
            datos <- httr2::resp_body_raw(resp)
            sha <- .vi_archivar(raiz, f$medio, f$nombre, datos)
            its <- .vi_items(datos, f$tipo)
            lin <- character(0)
            for (it in its) {
                if (nzchar(it$enlace) && !it$enlace %in% vistos) {
                    vistos <- c(vistos, it$enlace)
                    it$medio <- f$medio
                    it$fuente_url <- f$url
                    it$sha256_archivo <- sha
                    it$capturado <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S")
                    it$tipo_fuente <- "secundaria"
                    lin <- c(lin, .py_json_ind(it))
                }
            }
            if (length(lin)) .escribir_lineas(lin, salida, append = TRUE)
            nuevos <- nuevos + length(lin)
            if (verbose) {
                cat(sprintf("%s/%s: %d bytes sha256 %s…\n", f$medio, f$nombre,
                            length(datos), substr(sha, 1, 12)))
            }
            TRUE
        }, error = function(e) {
            message(f$medio, "/", f$nombre, ": error ", conditionMessage(e))
            FALSE
        })
        Sys.sleep(pausa)
    }
    if (verbose) {
        cat(sprintf("verificaciones nuevas: %d; total %d\n", nuevos,
                    length(vistos)))
    }
    invisible(nuevos)
}
