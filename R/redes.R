# =============================================================================
# redes.R  —  Publicaciones en redes: Bluesky (API pública, sin clave)
#
# canal (plataforma bluesky) → publicacion (texto literal de la API) + JSON
# bruto archivado con sha256 en fuentes/REDES/<canal>/.
#
#   redes_bluesky(): recorre el feed de cada cuenta hacia atrás hasta llegar
#     a lo ya guardado (diario) o al principio (primera vez: histórico
#     completo). Guarda originales, respuestas, citas y republicaciones; en
#     las republicaciones el texto es de otra cuenta (ver
#     015_publicaciones.sql).
#
# X y Mastodon usarán la misma tabla; X espera la clave del responsable.
#
# API pública:
#   redes_bluesky()
# =============================================================================

.BSKY_API <- "https://public.api.bsky.app/xrpc/app.bsky.feed.getAuthorFeed"

# Cuenta (handle o did) a partir de la URL del perfil
.bsky_actor <- function(url)
    sub("/+$", "", sub("^https?://bsky\\.app/profile/", "", url))

# URL pública de una publicación a partir de su at://did/app.bsky.feed.post/rkey
.bsky_url <- function(uri) {
    p <- strsplit(sub("^at://", "", uri), "/", fixed = TRUE)[[1]]
    sprintf("https://bsky.app/profile/%s/post/%s", p[1], p[3])
}

# Una página del feed: lista con el JSON en texto y ya leído
.bsky_pagina <- function(actor, cursor = NULL, limite = 100) {
    req <- httr2::request(.BSKY_API) |>
        httr2::req_url_query(actor = actor, limit = limite,
            filter = "posts_with_replies", cursor = cursor) |>
        httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_retry(max_tries = 4, retry_on_failure = TRUE) |>
        httr2::req_timeout(60)
    txt <- httr2::resp_body_string(httr2::req_perform(req))
    list(txt = txt, j = jsonlite::fromJSON(txt, simplifyVector = FALSE))
}

# Filas de `publicacion` a partir de los elementos de una página
.bsky_filas <- function(feed, canal_id) {
    if (!length(feed)) return(NULL)
    do.call(rbind, lapply(feed, function(f) {
        p <- f$post
        r <- p$record
        repost <- identical(f$reason$`$type`, "app.bsky.feed.defs#reasonRepost")
        cita <- p$embed$record$uri %||% p$embed$record$record$uri %||%
            NA_character_
        tipo <- if (repost) "republicacion" else if (!is.null(r$reply))
            "respuesta"
        else if (!is.na(cita)) "cita" else "original"
        data.frame(
            canal_id = canal_id, red = "bluesky",
            # una republicación es un acto de la cuenta: identidad propia
            uri_red = if (repost)
            paste0("repost:", canal_id, ":", p$uri) else p$uri,
            url = .bsky_url(p$uri), autor_red = p$author$did,
            autor_nombre = p$author$handle %||% NA_character_, tipo = tipo,
            texto = r$text %||% NA_character_, idioma = if (length(r$langs))
            paste(unlist(r$langs), collapse = ",") else NA_character_,
            publicado_en = r$createdAt %||% NA_character_,
            republicado_en = if (repost) f$reason$indexedAt %||%
            NA_character_ else NA_character_,
            responde_a = r$reply$parent$uri %||% NA_character_, cita_a = cita,
            enlace = p$embed$external$uri %||% NA_character_,
            metricas = as.character(jsonlite::toJSON(list(
                respuestas = p$replyCount, republicaciones = p$repostCount,
                citas = p$quoteCount, me_gusta = p$likeCount),
                auto_unbox = TRUE)),
            metricas_en = .ahora())
    }))
}

#' Leer publicaciones de las cuentas de Bluesky
#'
#' Para cada cuenta de `canal` (plataforma bluesky, no dada de baja) pide su
#' feed a la API pública y retrocede página a página hasta la primera
#' publicación ya guardada. Mientras no se haya llegado una vez al principio
#' del feed (histórico completo, anotado en historial), sigue hasta él
#' aunque encuentre publicaciones ya guardadas: así un histórico interrumpido
#' se completa en la siguiente pasada. Cada página nueva se archiva tal cual
#' con su sha256.
#'
#' @param canales ids de canal; `NULL` = todas las cuentas no dadas de baja.
#' @param dir Carpeta del archivo bruto.
#' @param claves Claves de nombres para las menciones (medios_claves()).
#' @return data.frame por canal: nuevas, con_mencion, error.
#' @export
redes_bluesky <- function(con, canales = NULL, dir = "fuentes/REDES",
        claves = medios_claves(con),
        max_paginas = Inf, pausa = 0.5) {
    cs <- DBI::dbGetQuery(con,
        paste0("SELECT id, url FROM canal WHERE plataforma = 'bluesky' AND ",
            "estado <> 'baja'"))
    if (!is.null(canales)) cs <- cs[cs$id %in% canales, ]
    res <- list()
    for (i in seq_len(nrow(cs))) {
        d <- file.path(dir, cs$id[i])
        dir.create(d, showWarnings = FALSE, recursive = TRUE)
        sello <- format(Sys.time(), "%Y%m%dT%H%M%S", tz = "UTC")
        cursor <- NULL
        n <- 0L
        m <- 0L
        err <- NA_character_
        # hasta haber llegado una vez al principio, no se para en lo ya visto
        completo <- DBI::dbGetQuery(con, "SELECT count(*) n
            FROM historial
            WHERE tabla = 'canal' AND registro_id = ? AND accion =
                'redes_historico_completo'",
            params = list(cs$id[i]))$n > 0
        for (pag in seq_len(min(max_paginas, 1e6))) {
            pg <- tryCatch(.bsky_pagina(.bsky_actor(cs$url[i]), cursor),
                error = function(e) conditionMessage(e))
            if (is.character(pg)) { err <- pg
                break }
            x <- .bsky_filas(pg$j$feed, cs$id[i])
            if (is.null(x)) break
            ruta <- file.path(d, sprintf("%s_p%03d.json", sello, pag))
            writeLines(pg$txt, ruta, useBytes = TRUE)
            ya <- DBI::dbGetQuery(con,
                sprintf("SELECT uri_red FROM publicacion WHERE uri_red IN (%s)",
                    .lista_sql(x$uri_red)))$uri_red
            nuevas <- x[!x$uri_red %in% ya & !duplicated(x$uri_red), ]
            if (nrow(nuevas)) {
                nuevas$id <- vapply(seq_len(nrow(nuevas)), function(k)
                    nuevo_id("pub"), "")
                nuevas$ruta_json <- normalizePath(ruta)
                nuevas$sha256_json <- digest::digest(file = ruta,
                    algo = "sha256")
                nuevas$descubierto_en <- .ahora()
                # menciones solo en texto propio (no en republicaciones)
                propias <- nuevas[nuevas$tipo != "republicacion", ]
                mm <- .menciones(data.frame(id = propias$id,
                    titulo = propias$texto,
                    descripcion = rep(NA_character_, nrow(propias))),
                    claves)
                .transaccion(con, {
                    DBI::dbAppendTable(con, "publicacion", nuevas)
                    if (!is.null(mm))
                        DBI::dbAppendTable(con, "publicacion_ente",
                            data.frame(publicacion_id = mm$pieza_id,
                                ente_id = mm$ente_id, clave = mm$clave))
                })
                n <- n + nrow(nuevas)
                m <- m + length(unique(mm$pieza_id))
                # página sin nada nuevo: no se guarda dos veces
            } else unlink(ruta)
            cursor <- pg$j$cursor
            if (is.null(cursor)) {
                if (!completo)
                    .historial(con, "canal", cs$id[i],
                        "redes_historico_completo")
                break
            }
            if (length(ya) && completo) break
            Sys.sleep(pausa)
        }
        if (n) .historial(con, "canal", cs$id[i], "redes",
            list(nuevas = n, con_mencion = m))
        res[[i]] <- data.frame(canal = cs$id[i], nuevas = n, con_mencion = m,
            error = err)
        Sys.sleep(pausa)
    }
    res <- do.call(rbind, res)
    message(sprintf(paste0("Bluesky: %d publicaciones nuevas en %d cuentas · ",
        "%d con error"),
        sum(res$nuevas), sum(res$nuevas > 0), sum(!is.na(res$error))))
    invisible(res)
}
