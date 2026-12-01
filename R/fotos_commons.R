# =============================================================================
# fotos_commons.R  —  Copia propia de las imágenes de Wikimedia Commons
#
# (notas/plan_juridico.md, revisión 9, R24): upload. y
# thumb.wikimedia.org ponen cookies de terceros (WMF-Uniq, NetworkProbeLimit,
# GeoIP). La web sirve una copia sin alterar de cada miniatura desde
# web/datos/fotos/commons/<sha1 de la URL sin consulta>.<ext>, y así no hace
# falta aviso de cookies. Autor, licencia y página del archivo siguen en los
# JSON (los exportadores no los tocan) y además en el índice
# web/datos/fotos/commons/indice.csv
# (url_original, archivo, sha256, autor, licencia, url_pagina, fecha).
#
# Los exportadores llaman a .foto_local(url): la ruta local si ya está; si no,
# descarga unas pocas (pausa, User-Agent del proyecto, sin cookies) y, si no
# puede, deja la URL original, que queda como pendiente para la siguiente.
# robots.txt de upload.wikimedia.org: solo prohíbe
# /wikipedia/commons/archive/; thumb.wikimedia.org no tiene robots.txt propio.
# Solo jpg, png, gif y webp (un SVG servido desde la web podría llevar código).
#
# Deshacer: quitar las llamadas a .foto_local() de los exportadores (vuelven
# las URL de Commons) y borrar web/datos/fotos/commons/.
# =============================================================================

.COMMONS_EXT <- c("jpg", "jpeg", "png", "gif", "webp")

.commons_dir <- function() file.path(.raiz(), "web", "datos", "fotos",
                                     "commons")

# URL de Commons que se puede copiar (host de imágenes y extensión admitida)
.commons_copiable <- function(u) {
    limpio <- sub("\\?.*$", "", u)
    !is.na(u) &
        grepl("^https://(upload|thumb)\\.wikimedia\\.org/wikipedia/commons/",
              u) &
        !grepl("/wikipedia/commons/archive/", limpio) &
        tolower(tools::file_ext(limpio)) %in% .COMMONS_EXT
}

# Nombre local: sha1 de la URL sin la consulta (?utm_…), con su extensión
.commons_archivo <- function(u) {
    limpio <- sub("\\?.*$", "", u)
    paste0(vapply(limpio, digest::digest, "", algo = "sha1", serialize = FALSE,
                  USE.NAMES = FALSE),
           ".", tolower(tools::file_ext(limpio)))
}

#' Copiar a la web imágenes de Wikimedia Commons
#'
#' Descarga (o copia de `origen`, un archivo local ya archivado) las que aún no
#' están en `web/datos/fotos/commons/`, una cada `pausa` segundos, sin cookies,
#' y apunta cada una en `indice.csv`. Solo guarda respuestas 200 de imagen. Ante
#' un 429 respeta Retry-After hasta `insistir` veces (carga inicial); si no,
#' para y lo que falte queda para la siguiente exportación. Sin red, para
#' enseguida.
#' @param url URL de upload/thumb.wikimedia.org.
#' @param autor,licencia,pagina Crédito de cada imagen (para el índice).
#' @param origen Copia local ya verificada (se copia en vez de descargar).
#' @param max Máximo de descargas en esta llamada.
#' @param insistir Ante un 429, cuántas veces esperar (Retry-After o 2 min) y
#' seguir; 0 = parar.
#' @return Invisible: número de imágenes nuevas.
#' @export
commons_copiar <- function(url, autor = NA, licencia = NA, pagina = NA,
                           origen = NA, pausa = 1.5, max = Inf,
                           insistir = 0) {
    n <- length(url); if (!n) return(invisible(0L))
    d <- data.frame(url = url, autor = rep_len(autor, n),
                    licencia = rep_len(licencia, n),
                    pagina = rep_len(pagina, n), origen = rep_len(origen, n),
                        stringsAsFactors = FALSE)
    d <- d[.commons_copiable(d$url), ]
    if (!nrow(d)) return(invisible(0L))
    dir <- .commons_dir()
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    d$archivo <- .commons_archivo(d$url)
    d <- d[!duplicated(d$archivo) & !file.exists(file.path(dir, d$archivo)), ]
    # origen NA lógico rompía file.exists
    d$local <- !is.na(d$origen) & file.exists(as.character(d$origen))
    d <- d[order(!d$local), ]   # primero las ya archivadas (sin red)
    indice <- file.path(dir, "indice.csv")
    descargas <- 0L; nuevas <- 0L; esperas <- 0L
    for (i in seq_len(nrow(d))) {
        ruta <- file.path(dir, d$archivo[i]); tmp <- paste0(ruta, ".part")
        if (d$local[i]) {
            file.copy(d$origen[i], tmp, overwrite = TRUE)
        } else {
            if (descargas >= max) break
            repeat {
                descargas <- descargas + 1L
                resp <- tryCatch(httr2::request(d$url[i]) |>
                                 httr2::req_user_agent(.UA_PROYECTO) |>
                                     httr2::req_timeout(30) |>
                                         httr2::req_error(is_error = function(r)
                                         FALSE) |>
                                     httr2::req_perform(),
                                         error = function(e) NULL)
                Sys.sleep(pausa)
                if (is.null(resp) || httr2::resp_status(resp) != 429) break
                espera <- suppressWarnings(as.numeric(httr2::resp_header(resp,
                    "retry-after")))
                espera <- if (length(espera) && !is.na(espera)) espera else 120
                esperas <- esperas + 1L
                message(format(Sys.time()), " Commons: 429 tras ", descargas,
                        " descargas (Retry-After ", espera, " s)")
                if (esperas > insistir) break
                Sys.sleep(espera)
            }
            if (is.null(resp) || httr2::resp_status(resp) == 429) {
                message("Commons: ",
                        if (is.null(resp)) "sin red" else "parada por 429",
                        "; lo pendiente, otra vez")
                break
            }
            if (httr2::resp_status(resp) == 200 &&
                grepl("^image/(jpeg|png|gif|webp)",
                      httr2::resp_content_type(resp)))
                writeBin(httr2::resp_body_raw(resp), tmp)
            else message("Commons: ", httr2::resp_status(resp), " ", d$url[i])
        }
        if (!file.exists(tmp)) next
        sha <- digest::digest(file = tmp, algo = "sha256") # el original
        .foto_sin_metadatos(tmp)
        file.rename(tmp, ruta)
        fila <- data.frame(url_original = d$url[i], archivo = d$archivo[i],
                           sha256 = sha,
                                                   autor = d$autor[i],
                           licencia = d$licencia[i], url_pagina = d$pagina[i],
                               fecha = .ahora())
        utils::write.table(fila, indice, sep = ",", row.names = FALSE,
                           qmethod = "double", append = file.exists(indice),
                               col.names = !file.exists(indice),
                               fileEncoding = "UTF-8")
        nuevas <- nuevas + 1L
    }
    if (nuevas) message("Commons: ", nuevas,
                        " imágenes nuevas copiadas a la web")
    invisible(nuevas)
}

# Ruta que escriben los exportadores: la copia local si existe (descarga hasta
# `max_nuevas` que falten; options(realidad.fotos_nuevas = 0) para no pedir
# nada); si no, la URL original. Lo que no es de Commons pasa igual.
.foto_local <- function(url, autor = NA, licencia = NA, pagina = NA,
                        max_nuevas = getOption("realidad.fotos_nuevas", 20)) {
    url <- as.character(url)
    ok <- .commons_copiable(url)
    if (!any(ok)) return(url)
    arch <- rep(NA_character_, length(url))
    arch[ok] <- .commons_archivo(url[ok])
    dir <- .commons_dir()
    falta <- ok & !file.exists(file.path(dir, arch))
    if (any(falta) && max_nuevas > 0) {
        n <- length(url)
        commons_copiar(url[falta], rep_len(autor, n)[falta],
                       rep_len(licencia, n)[falta],
                       rep_len(pagina, n)[falta], max = max_nuevas)
    }
    hay <- ok & file.exists(file.path(dir, arch))
    url[hay] <- paste0("datos/fotos/commons/", arch[hay])
    url
}

# Quita los metadatos de una foto antes de publicarla: correos y GPS del
# fotógrafo viajaban en el EXIF (revisión de web/, 2026-11-30). Se quedan el
# perfil de color, la orientación y Artist/Copyright si no llevan correo.
# El sha256 del índice es el del original descargado.
.foto_sin_metadatos <- function(f) {
    if (!nzchar(Sys.which("exiftool"))) {
        warning("exiftool no está instalado: ", f, " sale con metadatos")
        return(invisible(FALSE))
    }
    st <- system2("exiftool", c(
        "-q", "-overwrite_original", "-P", "-all=", "-tagsFromFile", "@",
        "-ICC_Profile", "-Orientation",
        shQuote("-Artist<${Artist;$_=undef if /@/}"),
        shQuote("-Copyright<${Copyright;$_=undef if /@/}"),
        shQuote(f)
    ), stdout = FALSE, stderr = FALSE)
    invisible(identical(st, 0L))
}
