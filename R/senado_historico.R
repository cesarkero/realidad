# Senadores de legislaturas pasadas (XII-XIV) para enlazar los Diarios ya
# cargados. Misma ficha XML de datos abiertos que senado_cargar_senadores();
# cada ficha trae TODAS las legislaturas del senador, de modo que las ya
# descargadas para la XV sirven aquí sin pedir nada. Solo se piden las de
# quienes no repitieron en la XV. Con .SENADO_PAUSA (60 s) y solo dentro
# del tramo que pide el robots.txt (02:00-06:00). 2026-11-30, asistente:claude.

# Lista de la página «senadores desde 1977» ya archivada (la más reciente):
# data.frame literal, ultima (última legislatura), idweb.
.senado_lista_local <- function(dir) {
    p <- sort(list.files(dir, pattern = "^[0-9]{8}$"), decreasing = TRUE)
    p <- p[file.exists(file.path(dir, p, "senadores_desde_1977.html"))]
    if (!length(p)) stop("Sin lista de senadores archivada en ", dir)
    html <- paste(readLines(file.path(dir, p[1], "senadores_desde_1977.html"),
                            encoding = "UTF-8", warn = FALSE),
                  collapse = "\n")
    m <- regmatches(html, gregexpr(
        paste0("title=\"Acceso a la ficha de ([^\"]+)\" ",
               "href=\"[^\"]*\\?legis=([0-9]+)&(?:amp;)?id1=([0-9]+)\""), html,
        perl = TRUE, useBytes = TRUE))[[1]]
    Encoding(m) <- "UTF-8"
    unique(data.frame(
        literal = .senado_entidades(sub(paste0(
            "^title=\"Acceso a la ficha de ([^\"]+)\".*$"), "\\1", m)),
        ultima  = as.integer(sub(".*\\?legis=([0-9]+)&.*", "\\1", m)),
        idweb   = sub(".*id1=([0-9]+)\"$", "\\1", m)))
}

# Ficha ya archivada de un senador (la más reciente, XML mejor que HTML).
.senado_ficha_local <- function(dir, idweb) {
    f <- list.files(dir, pattern = sprintf("^ficha_%s\\.(xml|html)$", idweb),
                    recursive = TRUE, full.names = TRUE)
    f <- f[file.size(f) > 0]
    if (!length(f)) return(NA_character_)
    f <- f[order(!grepl("\\.xml$", f), -as.numeric(file.mtime(f)))]
    f[1]
}

#' Senadores de las legislaturas XII-XIV: descargar fichas y cargarlas
#'
#' Reutiliza las fichas ya archivadas; pide las que faltan (una por
#' senador, 60 s entre peticiones, solo de 02:00 a 06:00 salvo
#' `ventana = FALSE`), carga los senadores de cada legislatura y enlaza de
#' nuevo los turnos de los Diarios. Se reanuda solo (lo descargado no se
#' repite).
#'
#' @param max_peticiones Tope de fichas nuevas en esta pasada.
#' @param ventana Si TRUE, para al salir de 02:00-06:00.
#' @return Invisible: lista con `descargadas`, `pendientes`.
#' @export
senado_historico <- function(con, dir = "fuentes/SENADO/senadores",
                             legislaturas = c("XIV", "XIII", "XII"),
                             max_peticiones = 250L, ventana = TRUE,
                             forzar_carga = FALSE) {
    nums <- vapply(legislaturas, .senado_num_leg, integer(1))
    lista <- .senado_lista_local(dir)
    lista <- lista[lista$ultima %in% nums | (lista$ultima > min(nums)), ]
    lista$ruta <- vapply(lista$idweb, function(i) .senado_ficha_local(dir, i),
                         character(1))
    falta <- lista[is.na(lista$ruta) & lista$ultima %in% nums, ]
    falta <- falta[order(-falta$ultima), ]
    nuevas <- 0L
    sub_dir <- file.path(dir, format(Sys.Date(), "%Y%m%d"))
    for (i in seq_len(min(nrow(falta), max_peticiones))) {
        h <- as.integer(format(Sys.time(), "%H"))
        if (ventana && !(h >= 2 && h < 6)) {
            message("Fuera de 02:00-06:00: paro (", nrow(falta) - nuevas,
                    " fichas pendientes)")
            break
        }
        id <- falta$idweb[i]; n <- falta$ultima[i]
        dir.create(sub_dir, showWarnings = FALSE, recursive = TRUE)
        ruta <- file.path(sub_dir, sprintf("ficha_%s.xml", id))
        .senado_get(sprintf(
            "%s/web/ficopendataservlet?tipoFich=1&cod=%s&legis=%d",
            .SENADO_BASE, id, n), ruta)
        if (!file.exists(ruta) || file.size(ruta) == 0) {
            unlink(ruta)
            ruta <- file.path(sub_dir, sprintf("ficha_%s.html", id))
            .senado_get(sprintf(paste0(
                "%s/web/composicionorganizacion/senadores/composicionsenado/",
                "fichasenador/index.html?legis=%d&id1=%s"),
                .SENADO_BASE, n, id), ruta)
        }
        if (file.exists(ruta) && file.size(ruta) > 0) nuevas <- nuevas + 1L
    }
    lista$ruta <- vapply(lista$idweb, function(i) .senado_ficha_local(dir, i),
                         character(1))
    pend <- sum(is.na(lista$ruta) & lista$ultima %in% nums)
    if (nuevas > 0 || forzar_carga) {
        for (leg in legislaturas) {
            n <- .senado_num_leg(leg)
            d <- lista[lista$ultima >= n & !is.na(lista$ruta), ]
            d$formato <- sub("^.*\\.", "", d$ruta)
            d <- d[d$formato == "xml" | d$ultima == n, ]
            d$url <- sprintf(paste0("%s/web/ficopendataservlet?tipoFich=1&",
                                    "cod=%s&legis=%d"), .SENADO_BASE, d$idweb,
                             d$ultima)
            d$sha256 <- vapply(d$ruta, digest::digest, character(1),
                               file = TRUE, algo = "sha256")
            d$fecha_captura <- format(file.mtime(d$ruta),
                                      "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
            d$url[d$formato == "html"] <- sprintf(paste0(
                "%s/web/composicionorganizacion/senadores/composicionsenado/",
                "fichasenador/index.html?legis=%d&id1=%s"), .SENADO_BASE,
                d$ultima[d$formato == "html"], d$idweb[d$formato == "html"])
            senado_cargar_senadores(con, d, leg)
            senado_reenlazar(con, leg)
        }
    }
    message("Senadores históricos: ", nuevas, " fichas nuevas, ", pend,
            " pendientes")
    invisible(list(descargadas = nuevas, pendientes = pend))
}
