# =============================================================================
# partidos_web.R  —  Mítines: reglas públicas y notas de las webs de partidos
#
#   mitin_regla()     ¿el título o la descripción indican un mitin o un acto
#                     de campaña? Reglas públicas en modelo/medios/mitin.csv
#                     (regla:mitin-v1). La usan procesos/10_recoger/mitines_yt.R
#                     y partidos_notas().
#   partidos_notas()  notas de prensa de las webs de los partidos (sin GPU):
#                     índice (RSS o HTML), página archivada con sha256, texto
#                     extraído (.txt, con su sha256) y alta como fuente
#                     `texto`. Las webs y lo que permite cada una, en
#                     modelo/partidos/webs.csv; las que están tras un anti-bot
#                     quedan como «solo a mano» y no se tocan.
#
# Lo que publican los partidos son crónicas del acto con citas literales, no
# transcripciones: se marca así en la nota de cada fuente. Todo es candidato.
# =============================================================================


#' ¿Mitin o acto de campaña? (regla:mitin-v1)
#'
#' Casa si alguna regla `incluye` casa (en el título, o en título y
#' descripción según `campo`) y ninguna `excluye`.
#' @return data.frame: `es` (lógico) y `regla` (ids que casaron, o NA).
#' @export
mitin_regla <- function(
  titulo, descripcion = NA_character_, reglas = "modelo/medios/mitin.csv"
) {
    rg <- if (is.data.frame(reglas))
        reglas else
        utils::read.csv(reglas, colClasses = "character", encoding = "UTF-8")
    titulo[is.na(titulo)] <- ""
    descripcion <- rep_len(descripcion, length(titulo))
    descripcion[is.na(descripcion)] <- ""
    inc <- rep(FALSE, length(titulo))
    exc <- inc
    quien <- rep(NA_character_, length(titulo))
    for (k in seq_len(nrow(rg))) {
        texto <- if (rg$campo[k] == "ambos")
            paste(titulo, descripcion) else titulo
        hit <- grepl(paste0("(?i)", rg$patron[k]), texto, perl = TRUE)
        if (rg$accion[k] == "excluye") exc <- exc | hit
        else {
            quien[hit & is.na(quien)] <- rg$id[k]
            inc <- inc | hit
        }
    }
    data.frame(
        es = inc & !exc, regla = ifelse(inc & !exc, quien, NA_character_)
    )
}

.pedir_web <- function(url, ruta = NULL) {
    r <- httr2::request(url) |>
        httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_timeout(60) |>
        httr2::req_error(is_error = function(r) FALSE)
    if (is.null(ruta))
        httr2::req_perform(r) else httr2::req_perform(r, path = ruta)
}

# Índice de una web: RSS (link, título, fecha) o enlaces de una página HTML
# que casan con `patron_enlace` (sin título ni fecha: salen de la página).
.partido_indice <- function(w, ruta) {
    r <- .pedir_web(w$indice, ruta)
    if (httr2::resp_status(r) != 200)
        stop("índice ", w$indice, ": HTTP ", httr2::resp_status(r))
    if (w$metodo == "rss") {
        x <- xml2::read_xml(ruta)
        xml2::xml_ns_strip(x)
        it <- xml2::xml_find_all(x, "//item")
        txt <- function(xp) trimws(xml2::xml_text(xml2::xml_find_first(it, xp)))
        return(data.frame(
            url = txt("./link"), titulo = txt("./title"),
            publicado_en = .iso_utc(txt("./pubDate"))
        ))
    }
    h <- xml2::read_html(ruta)
    u <- xml2::url_absolute(
        xml2::xml_attr(xml2::xml_find_all(h, "//a[@href]"), "href"), w$indice
    )
    u <- unique(sub("#.*$", "", u))
    u <- u[grepl(w$patron_enlace, u, perl = TRUE)]
    data.frame(url = u, titulo = NA_character_, publicado_en = NA_character_)
}

#' Notas de prensa de las webs de los partidos
#'
#' Lee el índice de cada web `activo` de `webs`, y archiva las notas nuevas
#' desde `desde`: HTML con sha256 en `dir/<id>/`, texto extraído en `.txt`
#' (sha256 en la nota de la fuente) y alta como fuente `texto` del partido
#' (`descubierto_via = partido_web:<id>`). Marca si es la crónica de un acto
#' de campaña con [mitin_regla()]. Reanudable (las URL ya archivadas se
#' saltan) y con pausa entre peticiones. Las webs `solo_a_mano` no se piden.
#' @param max_por_web Notas nuevas como mucho por web y llamada.
#' @return data.frame por web: nuevas, actos, error (invisible).
#' @export
partidos_notas <- function(
  con, webs = "modelo/partidos/webs.csv", reglas = "modelo/medios/mitin.csv",
  dir = "fuentes/PARTIDOS", desde = "2026-10-06", max_por_web = 40, pausa = 5
) {
    w <- utils::read.csv(webs, colClasses = "character", encoding = "UTF-8")
    w <- w[w$estado == "activo", ]
    rg <- utils::read.csv(reglas, colClasses = "character", encoding = "UTF-8")
    entes <- DBI::dbGetQuery(
        con, "SELECT id, nombre FROM ente WHERE tipo = 'partido'"
    )
    res <- list()
    for (i in seq_len(nrow(w))) {
        wi <- w[i, ]
        d <- file.path(dir, wi$id)
        dir.create(
            file.path(d, "indices"), recursive = TRUE, showWarnings = FALSE
        )
        ente <- entes$id[match(wi$partido, entes$nombre)]
        out <- tryCatch(
            {
                ri <- file.path(
                    d, "indices",
                    paste0(
                        format(Sys.time(), "%Y%m%dT%H%M%S"),
                        if (wi$metodo == "rss") ".xml" else ".html"
                    )
                )
                ix <- .partido_indice(wi, ri)
                # el índice también se archiva: qué publicó la web y cuándo
                write.table(
                    data.frame(
                        archivo = basename(ri),
                        sha256 = digest::digest(file = ri, algo = "sha256"),
                        leido_en = .ahora()
                    ),
                    file.path(d, "indices", "manifiesto_sha256.csv"),
                    sep = ",", row.names = FALSE,
                    col.names = !file.exists(
                        file.path(d, "indices", "manifiesto_sha256.csv")
                    ),
                    append = TRUE
                )
                ix <- ix[
                    !is.na(ix$url) &
                        (is.na(ix$publicado_en) | ix$publicado_en >= desde),
                ]
                ya <- if (nrow(ix)) DBI::dbGetQuery(con, sprintf(
                    paste0("SELECT url_original FROM fuente WHERE ",
                            "url_original IN (%s)"),
                    .lista_sql(ix$url)
                ))$url_original else character(0)
                ix <- utils::head(
                    ix[!ix$url %in% ya, ], as.integer(max_por_web)
                )
                nuevas <- 0L
                actos <- 0L
                for (k in seq_len(nrow(ix))) {
                    Sys.sleep(pausa)
                    ruta <- file.path(
                        d,
                        paste0(
                            format(Sys.Date(), "%Y%m%d"), "_",
                            substr(
                                digest::digest(ix$url[k], algo = "md5"), 1, 10
                            ),
                            ".html"
                        )
                    )
                    r <- .pedir_web(ix$url[k], ruta)
                    if (httr2::resp_status(r) != 200) {
                        unlink(ruta)
                        message(
                            "Partidos ", wi$id, ": HTTP ",
                            httr2::resp_status(r), " ", ix$url[k]
                        )
                        next
                    }
                    h <- xml2::read_html(ruta)
                    meta <- function(p)
                        xml2::xml_attr(
                            xml2::xml_find_first(
                                h, sprintf("//meta[@property='%s']", p)
                            ),
                            "content"
                        )
                    titulo <- ix$titulo[k]
                    if (is.na(titulo)) titulo <- meta("og:title")
                    if (is.na(titulo))
                        titulo <- xml2::xml_text(
                            xml2::xml_find_first(h, "//title")
                        )
                    titulo <- trimws(
                        sub(
                            paste0(
                                "\\s+[-|]\\s+(Partido Popular|EAJ-PNV|EH ",
                                "Bildu|BNG|Junts|Coalición Canaria)\\s*$"
                            ),
                            "", titulo
                        )
                    )
                    titulo <- sub("^Albistea \\| EHBildu \\| ", "", titulo)
                    fecha <- ix$publicado_en[k]
                    if (is.na(fecha))
                        fecha <- .iso_utc(meta("article:published_time"))
                    sin_fecha <- is.na(fecha)
                    if (sin_fecha) fecha <- .ahora()
                    if (fecha < desde) {
                        unlink(ruta)
                        next
                    }
                    cuerpo <- xml2::xml_find_first(h, wi$xpath_cuerpo)
                    tx <- if (inherits(cuerpo, "xml_missing")) character(0) else
                        trimws(
                            gsub(
                                "\\s+", " ",
                                xml2::xml_text(
                                    xml2::xml_find_all(
                                        cuerpo,
                                        ".//p|.//li|.//blockquote|.//h2|.//h3"
                                    )
                                )
                            )
                        )
                    tx <- tx[nchar(tx) > 25]
                    rtxt <- sub("\\.html$", ".txt", ruta)
                    writeLines(c(titulo, "", tx), rtxt, useBytes = TRUE)
                    acto <- mitin_regla(
                        titulo, paste(utils::head(tx, 3), collapse = " "), rg
                    )
                    nota <- paste0(
                        paste0(
                            "Nota de prensa de la web del partido: crónica ",
                            "con citas literales, no transcripción. "
                        ),
                        "Texto extraído (", sum(nchar(tx)), " caracteres): ",
                        basename(rtxt), ", sha256 ",
                        digest::digest(file = rtxt, algo = "sha256"), ".",
                        if (sin_fecha)
                            " La página no da la fecha: se usa la de captura."
                        else "", if (isTRUE(acto$es))
                            paste0(
                                paste0(
                                    " Crónica de un acto de campaña ",
                                    "(regla:mitin-v1, "
                                ),
                                acto$regla, ")."
                            )
                        else "", if (!length(tx))
                            paste0(
                                " Sin texto extraído: revisar xpath_cuerpo en ",
                                "modelo/partidos/webs.csv."
                            )
                        else ""
                    )
                    .transaccion(con, {
                        f <- alta_fuente(
                            con, "texto", ix$url[k],
                            paste0("partido_web:", wi$id), titulo = titulo,
                            medio_id = if (is.na(ente))
                                NULL else ente, fecha_publicacion = fecha,
                            fecha_captura = .ahora(),
                            sha256 = digest::digest(
                                file = ruta, algo = "sha256"
                            ),
                            ruta_archivo = normalizePath(ruta), notas = nota
                        )
                        .historial(
                            con, "fuente", f, "partido_web",
                            list(web = wi$id, acto = isTRUE(acto$es))
                        )
                    })
                    nuevas <- nuevas + 1L
                    actos <- actos + isTRUE(acto$es)
                }
                data.frame(
                    web = wi$id, nuevas = nuevas, actos = actos,
                    error = NA_character_
                )
            },
            error = function(e)
                data.frame(
                    web = wi$id, nuevas = 0L, actos = 0L,
                    error = conditionMessage(e)
                )
        )
        res[[i]] <- out
        Sys.sleep(pausa)
    }
    res <- do.call(rbind, res)
    message(sprintf(
        paste0(
            "Partidos (webs): %d notas nuevas (%d de actos) en %d webs · %d ",
            "con error"
        ),
        sum(res$nuevas), sum(res$actos), nrow(res), sum(!is.na(res$error))
    ))
    invisible(res)
}
