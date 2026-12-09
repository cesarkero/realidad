# =============================================================================
# certificados.R  —  Autoridades de certificación que un servidor no envía
#
# 2026-12-05. Algunos servidores oficiales mandan solo su certificado y no la
# cadena completa: falta el intermedio y la verificación falla («unable to get
# local issuer certificate»). Los navegadores lo suplen solos; curl y httr2,
# no. Le pasa al INE (www.ine.es: le falta «AC Componentes Informáticos» de la
# FNMT) y, según `notas/plan_fuentes.md`, al Parlamento Vasco y a Baleares.
#
# **No se desactiva nunca la verificación.** Se construye un almacén que es el
# del sistema MÁS los intermedios que faltan, guardados en PEM dentro de
# `fuentes/CERTIFICADOS/` (son públicos y verificables: cada uno lo firma una
# raíz que ya está en el sistema). Con eso la cadena se completa y el
# certificado del servidor se comprueba igual que cualquier otro.
#
#   ca_almacen()   →  ruta del almacén (lo rehace si hay PEM nuevos)
#   req_ca()       →  añade ese almacén a una petición de httr2
# =============================================================================

.CA_DIR <- "fuentes/CERTIFICADOS"
.CA_BUNDLE <- "data/ca_intermedios.pem"

# almacén del sistema (primero el que exista)
.ca_sistema <- function() {
    v <- c("/etc/ssl/certs/ca-certificates.crt",
        "/etc/pki/tls/certs/ca-bundle.crt",
        "/etc/ssl/cert.pem")
    v <- v[file.exists(v)]
    if (!length(v)) NA_character_ else v[1]
}

#' Almacén de CA del sistema más los intermedios que faltan
#'
#' Se rehace si algún PEM de `fuentes/CERTIFICADOS/` es más nuevo que el
#' almacén. Devuelve NA si no hay intermedios o no se encuentra el del
#' sistema: entonces se usa el del sistema, como siempre.
#' @export
ca_almacen <- function(dir = .CA_DIR, salida = .CA_BUNDLE) {
    pem <- list.files(dir, "\\.pem$", full.names = TRUE)
    sis <- .ca_sistema()
    if (!length(pem) || is.na(sis)) return(NA_character_)
    if (!file.exists(salida) ||
            max(file.mtime(c(pem, sis))) > file.mtime(salida)) {
        dir.create(dirname(salida), showWarnings = FALSE, recursive = TRUE)
        writeLines(unlist(lapply(c(sis, pem), readLines, warn = FALSE)),
            salida)
    }
    normalizePath(salida)
}

#' Petición de httr2 con ese almacén
#'
#' Igual que `httr2::request()`, pero con el almacén ampliado si hace falta.
#' @export
req_ca <- function(url) {
    r <- httr2::request(url)
    ca <- tryCatch(ca_almacen(), error = function(e) NA_character_)
    if (!is.na(ca)) r <- httr2::req_options(r, cainfo = ca)
    r
}
