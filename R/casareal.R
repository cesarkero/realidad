# =============================================================================
# casareal.R  —  Discursos oficiales de la Casa de S.M. el Rey (texto íntegro)
#
# casareal.es publica el texto de cada discurso («Palabras de S.M. el Rey en…»)
# en /ES/Actividades/Paginas/actividades_discursos_detalle.aspx?data=<id>. La
# página trae:
#   <h1 class="mainTitle">   título
#   <span class="date">      «Lugar, dd.mm.aaaa»
#   <div class="wysiwyg"><p> el texto, un párrafo por <p>
#   <meta name="fechaInicio">  AAAA-MM-DD   · <iframe youtube.com/embed/<id>>
#   vídeo del mismo acto
# Es la fuente primaria del discurso: mejor que transcribir su audio. Por
# defecto (`modo = "archivo"`) se archiva el HTML con su sha256, el texto en
# .txt y una fila en fuentes/CASAREAL/discursos_indice.csv (id, url, fecha,
# título, lugar, palabras, id del vídeo de YouTube del mismo acto, que permite
# enlazar con la pieza del canal yt_casareal). NO toca la base. Con `modo =
# "db"` lo guarda además en las tablas de La Moncloa (`transcripcion_oficial` +
# `_turno`, origen `casareal`, tipo `discurso`), pero antes hay que filtrar por
# `origen_id = 'lamoncloa'` en R/promesas.R y R/compromisos.R, que leen todos
# los turnos de esas tablas sin mirar el origen (propuesta en
# notas/plan_hechos.md).
#
# Los identificadores son correlativos (6500 ≈ feb-2023, 6864 = 18-11-2026; sin
# hueco visible), así que se recorre hacia atrás desde el más reciente hasta
# `desde`.
# robots.txt de casareal.es: sin restricciones; User-Agent del proyecto, pausa
# de 2 s.
# `modo = "seco"` no guarda nada y devuelve lo que leería.
#
# API: casareal_discursos(modo, desde, max, con, dir, pausa), .cr_parse(html)
# =============================================================================

.CR_BASE <-
    paste0(
        "https://www.casareal.es/ES/Actividades/Paginas/",
        "actividades_discursos_detalle.aspx?data="
    )

# Extrae título, fecha, lugar, párrafos y vídeo de la página de un discurso
# (NULL si el id no existe)
.cr_parse <- function(html) {
    doc <- xml2::read_html(html)
    h1 <- xml2::xml_find_first(doc, "//h1[@class='mainTitle']")
    if (inherits(h1, "xml_missing")) return(NULL)
    meta <- function(n) {
        v <- xml2::xml_attr(
            xml2::xml_find_first(doc, sprintf("//meta[@name='%s']", n)),
            "content"
        )
        if (is.na(v)) NA_character_ else v
    }
    limpia <- function(x) trimws(gsub("\\s+", " ", gsub("[​ ]", " ", x)))
    p <- limpia(
        xml2::xml_text(xml2::xml_find_all(doc, "//div[@class='wysiwyg']//p"))
    )
    p <- p[nzchar(p)]
    fecha <- meta("fechaInicio")
    if (is.na(fecha)) { # respaldo: «Lugar, dd.mm.aaaa» en span.date
        d <- regmatches(
            xml2::xml_text(xml2::xml_find_first(doc, "//span[@class='date']")),
            regexpr(
                "[0-9]{2}\\.[0-9]{2}\\.[0-9]{4}",
                xml2::xml_text(
                    xml2::xml_find_first(doc, "//span[@class='date']")
                )
            )
        )
        if (length(d)) fecha <- format(as.Date(d, "%d.%m.%Y"))
    }
    yt <- xml2::xml_attr(
        xml2::xml_find_first(
            doc, "//iframe[contains(@src,'youtube.com/embed/')]"
        ),
        "src"
    )
    yid <- if (is.na(yt))
        NA_character_ else sub("^.*/embed/([A-Za-z0-9_-]{11}).*$", "\\1", yt)
    list(
        titulo = limpia(xml2::xml_text(h1)), fecha = fecha,
        lugar = meta("localizacion"), parrafos = p,
        youtube_id = yid, palabras = sum(lengths(strsplit(p, "\\s+")))
    )
}

# Quién habla, según el título («Palabras de Su Majestad el Rey…»)
.cr_hablante <- function(titulo) {
    if (grepl("Princesa de Asturias", titulo)) "S.A.R. la Princesa de Asturias"
    else if (grepl("Infanta", titulo)) "S.A.R. la Infanta Doña Sofía"
    else if (grepl("(Su Majestad )?la Reina", titulo)) "S.M. la Reina"
    else if (grepl("(Su Majestad )?el Rey", titulo)) "S.M. el Rey"
    else NA_character_
}

#' Discursos oficiales de la Casa Real: texto íntegro
#'
#' Reanudable: lo ya archivado (por url, en el índice CSV) no se repite. Recorre
#' los identificadores hacia atrás desde el más reciente y para al llegar a
#' `desde` o tras 15 huecos seguidos.
#'
#' @param modo `"archivo"` (HTML + txt + índice CSV), `"db"` (además, tablas de
#'   transcripción oficial; pide `con`) o `"seco"` (solo devuelve el resultado).
#' @param desde Fecha mínima (AAAA-MM-DD). @param max Máximo de páginas nuevas.
#' @param id_max Primer identificador (por defecto el mayor de la página de
#' discursos).
#' @return data.frame con lo leído (invisible).
#' @export
casareal_discursos <- function(
  modo = c("archivo", "db", "seco"), desde = "2023-08-17", max = Inf,
  con = NULL, id_max = NULL, dir = "fuentes/CASAREAL", pausa = 2
) {
    modo <- match.arg(modo)
    if (modo == "db" && is.null(con)) stop("modo = \"db\" necesita `con`")
    pedir <- function(u) httr2::request(u) |>
        httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_timeout(60) |>
        httr2::req_retry(max_tries = 3) |>
        httr2::req_perform()
    indice <- file.path(dir, "discursos_indice.csv")
    ya <- if (modo != "seco" && file.exists(indice))
        utils::read.csv(
            indice, colClasses = "character", encoding = "UTF-8"
        )$url
    else character(0)
    if (is.null(id_max)) {
        l <- httr2::resp_body_string(
            pedir(
                paste0(
                    "https://www.casareal.es/ES/Actividades/Paginas/",
                    "actividades_discursos.aspx"
                )
            )
        )
        ids <- as.integer(
            regmatches(
                l,
                gregexpr(
                    "(?<=discursos_detalle\\.aspx\\?data=)[0-9]+", l,
                    perl = TRUE
                )
            )[[1]]
        )
        if (!length(ids))
            stop("casareal.es: la página de discursos no lista ninguno")
        id_max <- max(ids)
        Sys.sleep(pausa)
    }
    if (modo != "seco")
        dir.create(
            file.path(dir, "discursos"), recursive = TRUE, showWarnings = FALSE
        )
    res <- list()
    nuevas <- 0L
    huecos <- 0L
    for (id in seq.int(id_max, 1L)) {
        if (nuevas >= max || huecos >= 15L) break
        url <- paste0(.CR_BASE, id)
        if (url %in% ya) {
            huecos <- 0L
            next
        }
        r <- tryCatch(pedir(url), error = function(e) NULL)
        Sys.sleep(pausa)
        d <- if (is.null(r)) NULL else .cr_parse(httr2::resp_body_string(r))
        if (is.null(d) || is.na(d$fecha) || !length(d$parrafos)) {
            huecos <- huecos + 1L
            next
        }
        huecos <- 0L
        if (d$fecha < desde) break
        fila <- data.frame(
            id_casareal = id, url = url, fecha = d$fecha, titulo = d$titulo,
            lugar = d$lugar, palabras = d$palabras, youtube_id = d$youtube_id,
            stringsAsFactors = FALSE
        )
        if (modo != "seco") {
            ruta <- file.path(
                dir, "discursos", paste0("discurso_", id, ".html")
            )
            writeBin(httr2::resp_body_raw(r), ruta)
            writeLines(
                c(d$titulo, paste0(d$lugar, " · ", d$fecha), "", d$parrafos),
                sub("\\.html$", ".txt", ruta), useBytes = TRUE
            )
            fila$sha256_html <- digest::digest(file = ruta, algo = "sha256")
            fila$ruta_html <- ruta
            utils::write.table(fila, indice,
                sep = ",", row.names = FALSE, col.names = !file.exists(indice),
                append = file.exists(indice),
                qmethod = "double", fileEncoding = "UTF-8"
            )
        }
        if (modo == "db") {
            tid <- nuevo_id("tof")
            hab <- .cr_hablante(d$titulo)
            .transaccion(con, {
                .insertar(con, "transcripcion_oficial", list(
                    id = tid, origen_id = "casareal", tipo = "discurso",
                    url = url, titulo = d$titulo, fecha = d$fecha,
                    ruta_html = normalizePath(ruta),
                    sha256_html = fila$sha256_html, palabras = d$palabras,
                    video_pagina = if (is.na(d$youtube_id))
                        NA_character_ else
                        paste0(
                            "https://www.youtube.com/watch?v=", d$youtube_id
                        ),
                    descubierto_en = .ahora()
                ))
                DBI::dbAppendTable(
                    con, "transcripcion_oficial_turno",
                    data.frame(
                        transcripcion_oficial_id = tid,
                        n = seq_along(d$parrafos), hablante = hab,
                        texto = d$parrafos
                    )
                )
            })
        }
        res[[length(res) + 1L]] <- fila
        nuevas <- nuevas + 1L
    }
    message(sprintf("Casa Real: %d discursos nuevos (modo %s)", nuevas, modo))
    invisible(if (length(res)) do.call(rbind, res) else data.frame())
}

#' Cargar en la base los discursos ya archivados (sin volver a pedirlos)
#'
#' Lee `fuentes/CASAREAL/discursos_indice.csv` y los HTML archivados; salta lo
#' que ya está en `transcripcion_oficial` (por url). Requiere el filtro
#' `origen_id = 'lamoncloa'` en promesas y compromisos.
#' @export
casareal_cargar_db <- function(con, dir = "fuentes/CASAREAL") {
    ix <- utils::read.csv(
        file.path(dir, "discursos_indice.csv"), colClasses = "character",
        encoding = "UTF-8"
    )
    ya <- DBI::dbGetQuery(
        con,
        "SELECT url FROM transcripcion_oficial WHERE origen_id = 'casareal'"
    )$url
    n <- 0L
    for (i in which(!ix$url %in% ya)) {
        d <- .cr_parse(
            paste(
                readLines(ix$ruta_html[i], warn = FALSE, encoding = "UTF-8"),
                collapse = "\n"
            )
        )
        if (is.null(d) || !length(d$parrafos)) next
        tid <- nuevo_id("tof")
        .transaccion(con, {
            .insertar(con, "transcripcion_oficial", list(
                id = tid, origen_id = "casareal", tipo = "discurso",
                url = ix$url[i], titulo = d$titulo, fecha = d$fecha,
                ruta_html = normalizePath(ix$ruta_html[i]),
                sha256_html = ix$sha256_html[i], palabras = d$palabras,
                video_pagina = if (is.na(d$youtube_id))
                    NA_character_ else
                    paste0("https://www.youtube.com/watch?v=", d$youtube_id),
                descubierto_en = .ahora()
            ))
            DBI::dbAppendTable(
                con, "transcripcion_oficial_turno",
                data.frame(
                    transcripcion_oficial_id = tid, n = seq_along(d$parrafos),
                    hablante = .cr_hablante(d$titulo), texto = d$parrafos
                )
            )
        })
        n <- n + 1L
    }
    message("Casa Real: ", n, " discursos cargados en la base")
    invisible(n)
}
