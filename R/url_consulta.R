# =============================================================================
# Página legible del organismo para una descarga oficial
# (regla:url-consulta-v1; sin verificar). «Con: …» de un
# contraste enlaza a la descarga (API, JSON) archivada; el visitante necesita
# además la página donde se entiende qué se consulta. Orden de mando: 1) columna
# `url_consulta` de modelo/fuentes/series.csv (a mano, manda); 2) la página ya
# guardada con el documento (acervo_documento.pagina); 3) deducción por patrón
# (Eurostat, INE, REE, BCE, BOE). Sin ninguna, NA: no se inventa.
# =============================================================================

#' Página legible a partir de la URL de descarga (función pura)
#'
#' @param url URL de la descarga (API o fichero).
#' @param pagina Página ya conocida del documento (acervo_documento.pagina); si
#' existe y no está vacía, se respeta.
#' @param serie Clave de la serie en modelo/fuentes/series.csv; si trae
#' `url_consulta`, manda sobre todo lo demás.
#' @return Cadena (URL) o NA_character_ si no se puede dar con seguridad.
#' @export
url_consulta <- function(url, pagina = NA_character_, serie = NA_character_,
                         series = .url_consulta_series()) {
    n <- max(length(url), length(pagina), length(serie))
    url <- rep_len(as.character(url), n)
    pagina <- rep_len(as.character(pagina), n)
    serie <- rep_len(as.character(serie), n)
    vapply(seq_len(n), function(i) {
        s <- if (!is.na(serie[i])) series[[serie[i]]] else NULL
        if (!is.null(s) && nzchar(s)) return(s)
        if (!is.na(pagina[i]) &&
            nzchar(pagina[i])) return(sub("#.*$", "", pagina[i]))
        .url_consulta_deducir(sub("#.*$", "", url[i]))
    }, "")
}

.url_consulta_series <- function(ruta = "modelo/fuentes/series.csv") {
    if (!file.exists(ruta)) return(list())
    s <- utils::read.csv(ruta, encoding = "UTF-8", stringsAsFactors = FALSE,
                         colClasses = "character")
    if (!"url_consulta" %in% names(s)) return(list())
    s <- s[nzchar(s$url_consulta), , drop = FALSE]
    stats::setNames(as.list(s$url_consulta), s$clave)
}

.url_consulta_deducir <- function(u) {
    if (is.na(u) || !nzchar(u)) return(NA_character_)
    g <- function(p) { m <- regmatches(u, regexec(p, u, perl = TRUE))[[1]]
                       if (length(m) > 1) m[2] else NA_character_ }
    x <-
        g(paste0("^https?://ec\\.europa\\.eu/eurostat/api/dissemination/statis",
                 "tics/1\\.0/data/([A-Za-z0-9_]+)"))
    if (!is.na(x))
        return(sprintf(paste0("https://ec.europa.eu/eurostat/databrowser/view/",
                              "%s/default/table?lang=es"), tolower(x)))
    x <- g("^https?://servicios\\.ine\\.es/wstempus/js/ES/DATOS_TABLA/(\\d+)")
    if (!is.na(x)) return(sprintf("https://www.ine.es/jaxiT3/Tabla.htm?t=%s",
                                  x))
    x <-
        g(paste0("^https?://servicios\\.ine\\.es/wstempus/js/ES/DATOS_SERIE/(",
                 "[A-Za-z0-9]+)"))
    if (!is.na(x)) return(sprintf("https://www.ine.es/consul/serie.do?s=%s", x))
    x <- g("^https?://apidatos\\.ree\\.es/es/datos/([a-z0-9_-]+/[a-z0-9_-]+)")
    if (!is.na(x)) return(sprintf("https://www.ree.es/es/datos/%s", x))
    x <-
        g("^https?://data-api\\.ecb\\.europa\\.eu/service/data/([A-Za-z0-9_]+)")
    if (!is.na(x)) return(sprintf("https://data.ecb.europa.eu/data/datasets/%s",
                                  x))
    x <-
        g(paste0("^https?://www\\.boe\\.es/diario_boe/(?:xml|txt)\\.php\\?id=(",
                 "BOE-[A-Z]-\\d{4}-\\d+)"))
    if (!is.na(x)) return(sprintf("https://www.boe.es/buscar/act.php?id=%s", x))
    NA_character_
}
