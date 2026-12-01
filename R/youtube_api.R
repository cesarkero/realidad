# =============================================================================
# youtube_api.R  —  SOCIAL-LAB: comentarios y perfiles de YouTube (Data API v3)
#
# API oficial con clave (YT_API_KEY en .env) y cuota gratuita diaria (10.000
# unidades; se reinicia a medianoche de California). Es otro canal distinto de
# yt-dlp: no descarga vídeos ni usa cookies. Se gasta como mucho `cuota_max`
# al día, contada en consulta_api ANTES de cada llamada.
#
# Muestra pensada para no sesgar (ver notas/plan_botlab.md):
#   - todos los canales de YouTube activos del catálogo, sin filtro de tema;
#   - por canal y ventana de 30 días: los más comentados, otros al azar y
#     otros pequeños (pocos comentarios), porque las campañas también empujan
#     vídeos pequeños y en los virales la multitud real las tapa;
#   - unas pocas búsquedas al día con los términos que irrumpen en HOY, para
#     traer vídeos de fuera del catálogo sin elegirlos a mano;
#   - comentarios en orden cronológico (no los «destacados»), todos hasta el
#     tope, con sus respuestas;
#   - dos visitas por vídeo (al día y a la semana): lo que desaparece cuenta;
#   - perfil de cada autor y nueva consulta a los 30, 90 y 180 días.
#
# Lo que la API no permite ver (y la web debe decir): quién da «me gusta»,
# los chats de directos y las publicaciones de comunidad.
#
# API pública:
#   youtube_diario()         →  todo lo anterior con un tope de cuota
#   youtube_elegir_videos()  →  muestra estratificada por canal
#   youtube_buscar()         →  vídeos de fuera del catálogo (términos de HOY)
#   youtube_comentarios()    →  una visita a los comentarios de un vídeo
#   youtube_perfiles()       →  perfiles de autores (nuevos y reconsultas)
#   youtube_id_handle()      →  id de canal a partir de su @identificador
# =============================================================================

.YT_API <- "https://www.googleapis.com/youtube/v3/"
.YT_REGLAS <- "botlab-yt-v1"

# Inicio del día de cuota (medianoche de California) en UTC
.yt_dia_cuota <- function() {
    d <- format(Sys.time(), "%Y-%m-%d", tz = "America/Los_Angeles")
    format(
        as.POSIXct(d, tz = "America/Los_Angeles"), "%Y-%m-%dT%H:%M:%SZ",
        tz = "UTC"
    )
}

#' Unidades de cuota de YouTube gastadas hoy (día de cuota de Google)
#' @export
youtube_cuota_hoy <- function(con) {
    DBI::dbGetQuery(con, "SELECT COALESCE(SUM(unidades), 0) u
        FROM consulta_api
        WHERE red = 'youtube' AND hecha_en >= ?",
        params = list(.yt_dia_cuota()))$u
}

# Una llamada a la API: comprueba el tope, archiva el JSON bruto (gz) con su
# sha256 y la anota en consulta_api. Errores: CUOTA_PROPIA (nuestro tope),
# CUOTA_YT (la de Google) o YT_API; `tolerar` devuelve NULL para esos motivos.
.yt_get <- function(
    con, endpoint, params, unidades = 1, dir, cuota_max, tolerar = character(0)
) {
    if (youtube_cuota_hoy(con) + unidades > cuota_max) stop("CUOTA_PROPIA")
    if (!.clave("YT_API_KEY")) stop("Falta YT_API_KEY en .env.")
    r <- httr2::request(paste0(.YT_API, endpoint)) |>
        httr2::req_url_query(!!!params, key = Sys.getenv("YT_API_KEY")) |>
        httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_retry(
            max_tries = 3,
            is_transient = function(r) httr2::resp_status(r) %in% c(500, 503)
        ) |>
        httr2::req_error(is_error = function(r) FALSE) |>
        httr2::req_timeout(60) |>
        httr2::req_perform()
    txt <- httr2::resp_body_string(r)
    st <- httr2::resp_status(r)
    d <- file.path(dir, format(Sys.Date()))
    dir.create(d, showWarnings = FALSE, recursive = TRUE)
    ruta <- file.path(d, sprintf("%s_%s.json.gz", endpoint, nuevo_id("q")))
    gz <- gzfile(ruta, "w")
    writeLines(txt, gz, useBytes = TRUE)
    close(gz)
    sha <- digest::digest(file = ruta, algo = "sha256")
    DBI::dbExecute(con, "INSERT INTO consulta_api (id, red, endpoint,
            parametros, unidades, estado_http, ruta_json, sha256_json,
            hecha_en)
        VALUES (?, 'youtube', ?, ?, ?, ?, ?, ?, ?)",
        params = list(
            nuevo_id("api"), endpoint,
            as.character(jsonlite::toJSON(params, auto_unbox = TRUE)),
            unidades, st, normalizePath(ruta), sha, .ahora()
        )
    )
    j <- jsonlite::fromJSON(txt, simplifyVector = FALSE)
    if (st >= 400) {
        motivo <- j$error$errors[[1]]$reason %||% as.character(st)
        if (
            motivo %in%
                c("quotaExceeded", "dailyLimitExceeded", "rateLimitExceeded")
        ) stop("CUOTA_YT")
        if (motivo %in% tolerar) return(structure(list(), motivo = motivo))
        stop(sprintf("YT_API %s %s: %s", st, motivo, j$error$message %||% ""))
    }
    Sys.sleep(0.2)
    structure(j, ruta = normalizePath(ruta), sha256 = sha)
}

# Estadísticas de hasta 50 vídeos por llamada
.yt_videos <- function(con, ids, dir, cuota_max) {
    res <- lapply(split(ids, ceiling(seq_along(ids) / 50)), function(x) {
        j <- .yt_get(con, "videos", list(
            part = "snippet,statistics", id = paste(x, collapse = ","),
            maxResults = 50
        ), 1, dir, cuota_max)
        lapply(j$items, function(v) data.frame(
            id = v$id, canal_yt = v$snippet$channelId,
            canal_nombre = v$snippet$channelTitle %||% NA,
            titulo = v$snippet$title %||% NA,
            publicado_en = v$snippet$publishedAt %||% NA,
            comentarios_n = as.integer(v$statistics$commentCount %||% NA),
            # as.numeric: más de 2.147 millones de vistas (Ibai, Xataka)
            # desbordan el entero
            vistas = as.numeric(v$statistics$viewCount %||% NA),
            me_gusta = as.integer(v$statistics$likeCount %||% NA)
        ))
    })
    do.call(rbind, unlist(res, recursive = FALSE))
}

# Semilla reproducible para el azar de un canal en un día
.yt_semilla <- function(...) strtoi(
    substr(digest::digest(paste(...)), 1, 7), 16L
)

#' Elegir vídeos del catálogo: muestra estratificada por canal
#'
#' Para cada canal de YouTube activo, mira los vídeos de los últimos `dias`
#' (lista de subidas del canal) y completa, si faltan, `por_canal` vídeos de
#' cada estrato: los más comentados, al azar y pequeños (cuartil inferior de
#' comentarios, con al menos `min_comentarios`). Sin filtro de tema.
#'
#' Panel de profundidad: los `panel` canales con más comentaristas distintos
#' en la base (últimos `dias`) toman `por_panel` vídeos de cada estrato en vez
#' de `por_canal`, para que los mismos autores se repitan y lleguen al mínimo
#' de las señales de comportamiento. Mismos estratos y reglas; queda marcado
#' en `reglas` («panel») para poder separarlo en el análisis.
#'
#' Cada canal se lista como mucho una vez por día de cuota, aunque el proceso
#' diario se ejecute varias veces (listar es lo que más cuota gastaba).
#'
#' Panel dirigido: los canales de `dirigido` (modelo/botlab/panel_dirigido.csv,
#' elegidos a mano por ser polarizadores) entran con `por_panel` aunque no
#' estén en el catálogo, marcados en `reglas` como «panel dirigido».
#' @export
youtube_elegir_videos <- function(con, dir = "fuentes/REDES/youtube", dias = 30,
                                  por_canal = c(
                                      mas_comentado = 2, azar = 2, pequeno = 2
                                  ),
                                  panel = 12, por_panel = c(
                                      mas_comentado = 14, azar = 13,
                                      pequeno = 13
                                  ),
                                  min_comentarios = 5, cuota_max = 5000,
                                  dirigido = NULL) {
    cs <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT id, url, url_feed FROM canal ",
            "WHERE plataforma = 'youtube' AND estado ", "= 'activo'"
        )
    )
    cs$yt <- vapply(paste(cs$url, cs$url_feed), function(u) {
        m <- regmatches(u, regexpr("UC[A-Za-z0-9_-]{22}", u))
        if (length(m)) m else NA_character_
    }, "", USE.NAMES = FALSE)
    cs <- cs[!is.na(cs$yt), c("id", "yt")]
    dir_yt <- .yt_dirigido(dirigido, "canal")$canal_yt
    nuevos <- setdiff(dir_yt, cs$yt)
    if (length(nuevos)) cs <- rbind(
        cs, data.frame(id = NA_character_, yt = nuevos)
    )
    desde <- Sys.time() - dias * 86400
    desde_txt <- format(desde, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    pan <- DBI::dbGetQuery(con, "SELECT v.canal_id
        FROM yt_comentario c
        JOIN yt_video v ON v.id = c.video_id
        WHERE v.canal_id IS NOT NULL AND v.publicado_en >= ?
        GROUP BY v.canal_id
        ORDER BY COUNT(DISTINCT c.autor_yt) DESC
        LIMIT ?",
        params = list(desde_txt, panel)
    )$canal_id
    # listas de subidas ya pedidas por esta función en el día de cuota
    # (Medios pide las mismas con otra `part`: no cuentan)
    hechas <- DBI::dbGetQuery(con, "SELECT parametros
        FROM consulta_api
        WHERE red = 'youtube' AND endpoint = 'playlistItems' AND hecha_en >= ?",
        params = list(.yt_dia_cuota()))$parametros
    listadas <- unique(unlist(lapply(hechas, function(p) {
        x <- tryCatch(jsonlite::fromJSON(p), error = function(e) NULL)
        if (identical(x$part, "contentDetails")) x$playlistId
    })))
    n <- 0L
    saltados <- 0L
    for (i in seq_len(nrow(cs))) {
        if (sub("^UC", "UU", cs$yt[i]) %in% listadas) {
            saltados <- saltados + 1L
            next
        }
        es_dirigido <- cs$yt[i] %in% dir_yt
        en_panel <- es_dirigido || (!is.na(cs$id[i]) && cs$id[i] %in% pan)
        k_canal <- if (en_panel) por_panel else por_canal
        reglas <- sprintf(
            "%s (%s %s; %d días)", .YT_REGLAS,
            if (es_dirigido) "panel dirigido" else if (
                en_panel
            ) "panel" else "por canal",
            paste(k_canal, collapse = "/"), dias
        )
        ids <- character(0)
        token <- NULL
        for (pag in 1:4) { # 200 subidas como mucho
            j <- .yt_get(con, "playlistItems", list(
                part = "contentDetails", maxResults = 50, pageToken = token,
                playlistId = sub("^UC", "UU", cs$yt[i])
            ),
            1, dir, cuota_max, tolerar = c("playlistNotFound", "notFound")
            )
            if (!length(j$items)) break
            f <- vapply(
                j$items,
                function(x) x$contentDetails$videoPublishedAt %||%
                    NA_character_,
                ""
            )
            ids <- c(
                ids, vapply(j$items, function(x) x$contentDetails$videoId, "")
            )
            token <- j$nextPageToken
            if (
                is.null(token) ||
                    any(
                        as.POSIXct(
                            f, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"
                        ) < desde,
                        na.rm = TRUE
                    )
            ) break
        }
        if (!length(ids)) next
        v <- .yt_videos(con, unique(ids), dir, cuota_max)
        if (is.null(v)) next
        v$t <- as.POSIXct(
            v$publicado_en, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"
        )
        v <- v[
            !is.na(v$t) &
                v$t >= desde &
                !is.na(v$comentarios_n) &
                v$comentarios_n >= min_comentarios,
        ]
        ya <- DBI::dbGetQuery(con, sprintf("SELECT id, estrato
            FROM yt_video
            WHERE id IN (%s) OR (canal_yt = ? AND publicado_en >= ?)",
            .lista_sql(v$id)),
            params = list(
                cs$yt[i], format(desde, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
            )
        )
        libres <- v[!v$id %in% ya$id, ]
        falta <- k_canal - table(factor(ya$estrato, levels = names(k_canal)))[
            names(k_canal)
        ]
        set.seed(.yt_semilla(cs$id[i] %|NA|% cs$yt[i], Sys.Date()))
        elegir <- list()
        tomar <- function(cand, k, estrato) {
            cand <- cand[!cand$id %in% unlist(lapply(elegir, `[[`, "id")), ]
            if (k <= 0 || !nrow(cand)) return(NULL)
            x <- utils::head(cand, k)
            x$estrato <- estrato
            x
        }
        elegir$mas_comentado <- tomar(
            libres[order(-libres$comentarios_n), ],
            falta[["mas_comentado"]], "mas_comentado"
        )
        q1 <- stats::quantile(v$comentarios_n, 0.25)
        peq <- libres[libres$comentarios_n <= q1, ]
        elegir$pequeno <- tomar(
            peq[sample(nrow(peq)), ], falta[["pequeno"]], "pequeno"
        )
        elegir$azar <- tomar(
            libres[sample(nrow(libres)), ], falta[["azar"]], "azar"
        )
        x <- do.call(rbind, elegir)
        if (is.null(x) || !nrow(x)) next
        x$canal_id <- cs$id[i]
        x$termino <- NA_character_
        x$elegido_en <- .ahora()
        x$reglas <- reglas
        DBI::dbAppendTable(con, "yt_video", x[, c(
            "id", "canal_id", "canal_yt", "canal_nombre", "titulo",
            "publicado_en",
            "comentarios_n", "vistas", "me_gusta", "estrato", "termino",
            "elegido_en", "reglas"
        )])
        n <- n + nrow(x)
    }
    message(sprintf(
        paste0(
            "YouTube: %d vídeos elegidos en %d canales ",
            "(%d en el panel; %d ya listados hoy)"
        ),
        n, nrow(cs), length(pan), saltados
    ))
    invisible(n)
}

# Panel dirigido (modelo/botlab/panel_dirigido.csv), filtrado por tipo
.yt_dirigido <- function(archivo, tipo) {
    vacio <- data.frame(nombre = character(0), canal_yt = character(0))
    if (is.null(archivo) || !file.exists(archivo)) return(vacio)
    d <- utils::read.csv(archivo, colClasses = "character", encoding = "UTF-8")
    d <- d[d$tipo == tipo, ]
    if (tipo == "canal") d <- d[grepl("^UC[A-Za-z0-9_-]{22}$", d$canal_yt), ]
    d
}

#' Vídeos de fuera del catálogo, con los términos que irrumpen en HOY
#'
#' Una búsqueda (100 unidades) por término no buscado en los últimos 7 días,
#' como mucho `max_busquedas` por día de cuota (aunque el proceso diario se
#' ejecute varias veces); de los resultados de canales que no están en el
#' catálogo se elige el más comentado y el resto al azar.
#' @param terminos Términos a buscar; por defecto, las ideas fuerza de la
#'   última foto de `hoy` (web/datos/hoy.json).
#' @export
youtube_buscar <- function(
    con, terminos = NULL, hoy = "web/datos/hoy.json",
    dir = "fuentes/REDES/youtube", max_busquedas = 3, por_termino = 3, dias = 7,
    min_comentarios = 5, cuota_max = 5000, dirigido = NULL
) {
    if (is.null(terminos)) {
        terminos <- character(0)
        if (file.exists(hoy)) {
            h <- jsonlite::fromJSON(hoy, simplifyVector = FALSE)
            terminos <- vapply(h$serie[[length(h$serie)]]$ideas, `[[`, "", "id")
        }
        # una persona del panel dirigido primero (las ya buscadas en 7 días se
        # saltan abajo)
        terminos <- c(.yt_dirigido(dirigido, "persona")$nombre, terminos)
    }
    # personas del panel: valen también los vídeos de canales del catálogo
    personas <- .yt_dirigido(dirigido, "persona")$nombre
    hechas <- DBI::dbGetQuery(con, "SELECT parametros
        FROM consulta_api
        WHERE red = 'youtube' AND endpoint = 'search' AND hecha_en >= ?",
        params = list(format(Sys.time() - 7 * 86400, "%Y-%m-%dT%H:%M:%SZ",
            tz = "UTC")))
    ya <- vapply(
        hechas$parametros, function(p) jsonlite::fromJSON(p)$q %||% "", ""
    )
    hoy_n <- DBI::dbGetQuery(con, "SELECT COUNT(*) n
        FROM consulta_api
        WHERE red = 'youtube' AND endpoint = 'search' AND hecha_en >= ?",
        params = list(.yt_dia_cuota()))$n
    terminos <- utils::head(
        setdiff(terminos, ya), max(0, max_busquedas - hoy_n)
    )
    catalogo <- DBI::dbGetQuery(
        con, "SELECT url, url_feed FROM canal WHERE plataforma = 'youtube'"
    )
    catalogo <- unlist(regmatches(
        paste(catalogo$url, catalogo$url_feed),
        gregexpr("UC[A-Za-z0-9_-]{22}", paste(catalogo$url, catalogo$url_feed))
    ))
    n <- 0L
    for (q in terminos) {
        # idioma y región solo orientan a YouTube; la categoría «Noticias y
        # política» (25) sí filtra:
        # sin ella entraban reseñas de cine, canales infantiles o política de
        # otros países
        j <- .yt_get(
            con, "search", list(
                part = "snippet", q = q, type = "video", regionCode = "ES",
                relevanceLanguage = "es", videoCategoryId = "25",
                maxResults = 25,
                publishedAfter = format(
                    Sys.time() - dias * 86400, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"
                )
            ),
            100, dir, cuota_max
        )
        ids <- vapply(j$items, function(x) x$id$videoId %||% NA_character_, "")
        ids <- ids[!is.na(ids)]
        if (!length(ids)) next
        v <- .yt_videos(con, ids, dir, cuota_max)
        v <- v[
            (q %in% personas | !v$canal_yt %in% catalogo) &
                !is.na(v$comentarios_n) &
                v$comentarios_n >= min_comentarios,
        ]
        v <- v[
            !v$id %in%
                DBI::dbGetQuery(
                    con,
                    sprintf(
                        "SELECT id FROM yt_video WHERE id IN (%s)",
                        .lista_sql(v$id)
                    )
                )$id,
        ]
        if (!nrow(v)) next
        set.seed(.yt_semilla(q, Sys.Date()))
        top <- v[which.max(v$comentarios_n), ]
        resto <- v[-which.max(v$comentarios_n), ]
        x <- rbind(
            top, utils::head(resto[sample(nrow(resto)), ], por_termino - 1)
        )
        x$canal_id <- NA_character_
        x$estrato <- "busqueda"
        x$termino <- q
        x$elegido_en <- .ahora()
        x$reglas <- sprintf("%s (búsqueda HOY; %d días)", .YT_REGLAS, dias)
        DBI::dbAppendTable(con, "yt_video", x[, c(
            "id", "canal_id", "canal_yt", "canal_nombre", "titulo",
            "publicado_en",
            "comentarios_n", "vistas", "me_gusta", "estrato", "termino",
            "elegido_en", "reglas"
        )])
        n <- n + nrow(x)
    }
    message(sprintf(
        "YouTube: %d búsquedas, %d vídeos de fuera del catálogo",
        length(terminos), n
    ))
    invisible(n)
}

# Fila de yt_comentario a partir de un comentario de la API
.yt_fila <- function(c, video, padre, respuestas, ruta, sha, ahora) {
    s <- c$snippet
    data.frame(
        id = c$id, video_id = video, padre_id = padre,
        autor_yt = s$authorChannelId$value %||% NA_character_,
        autor_nombre = s$authorDisplayName %||% NA_character_,
        texto = s$textOriginal %||% s$textDisplay %||% NA_character_,
        publicado_en = s$publishedAt %||% NA_character_,
        editado_en = if (!identical(
            s$updatedAt, s$publishedAt
        )) s$updatedAt %||% NA_character_ else NA_character_,
        me_gusta = as.integer(s$likeCount %||% NA), respuestas_n = respuestas,
        visto_primero = ahora, visto_ultimo = ahora,
        desaparecido_en = NA_character_, ruta_json = ruta, sha256_json = sha
    )
}

#' Leer (una visita) los comentarios de un vídeo
#'
#' Todos los comentarios en orden cronológico y sus respuestas, hasta `max`.
#' Si la visita llega al final, los comentarios guardados que ya no aparecen
#' se marcan como desaparecidos.
#' @export
youtube_comentarios <- function(
    con, video, dir = "fuentes/REDES/youtube", max = 5000, cuota_max = 5000
) {
    ahora <- .ahora()
    filas <- list()
    token <- NULL
    total <- 0L
    completa <- FALSE
    hilos_largos <- list()
    repeat {
        j <- .yt_get(con, "commentThreads", list(
            part = "snippet,replies", videoId = video, order = "time",
            maxResults = 100, textFormat = "plainText", pageToken = token
        ),
        1, dir, cuota_max,
        tolerar = c("commentsDisabled", "videoNotFound", "forbidden")
        )
        if (!is.null(attr(j, "motivo"))) {
            completa <- TRUE
            break
        }
        ruta <- attr(j, "ruta")
        sha <- attr(j, "sha256")
        for (h in j$items) {
            tl <- h$snippet$topLevelComment
            nr <- as.integer(h$snippet$totalReplyCount %||% 0L)
            filas[[length(filas) + 1]] <- .yt_fila(
                tl, video, NA_character_, nr, ruta, sha, ahora
            )
            rs <- h$replies$comments %||% list()
            for (r in rs) filas[[length(filas) + 1]] <- .yt_fila(
                r, video, tl$id, NA_integer_, ruta, sha, ahora
            )
            if (nr > length(rs)) hilos_largos[[length(
                hilos_largos
            ) + 1]] <- tl$id
        }
        total <- total + length(j$items)
        token <- j$nextPageToken
        if (is.null(token)) {
            completa <- TRUE
            break
        }
        if (total >= max) break
    }
    # Respuestas de los hilos con más de las 5 que trae commentThreads
    for (p in hilos_largos) {
        token <- NULL
        repeat {
            j <- .yt_get(con, "comments", list(
                part = "snippet", parentId = p, maxResults = 100,
                textFormat = "plainText", pageToken = token
            ), 1, dir, cuota_max)
            for (r in j$items) filas[[length(filas) + 1]] <- .yt_fila(
                r, video, p, NA_integer_, attr(j, "ruta"), attr(j, "sha256"),
                ahora
            )
            token <- j$nextPageToken
            if (is.null(token)) break
        }
    }
    x <- do.call(rbind, filas)
    if (!is.null(x)) x <- x[!duplicated(x$id), ]
    previos <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT id FROM yt_comentario WHERE ",
            "video_id = ? AND desaparecido_en IS ", "NULL"
        ),
        params = list(video)
    )$id
    nuevos <- if (is.null(x)) x else x[!x$id %in% previos & !x$id %in%
        DBI::dbGetQuery(
            con, "SELECT id FROM yt_comentario WHERE video_id = ?",
            params = list(video)
        )$id, ]
    desap <- if (completa) setdiff(previos, x$id) else character(0)
    n_visita <- DBI::dbGetQuery(
        con, "SELECT COUNT(*) n FROM yt_visita WHERE video_id = ?",
        params = list(video)
    )$n + 1L
    .transaccion(con, {
        if (!is.null(nuevos) && nrow(nuevos)) DBI::dbAppendTable(
            con, "yt_comentario", nuevos
        )
        vistos <- if (is.null(x)) character(0) else intersect(x$id, previos)
        if (length(vistos)) {
            k <- match(vistos, x$id)
            DBI::dbExecute(con, "UPDATE yt_comentario
                SET visto_ultimo = ?, me_gusta = ?, editado_en = COALESCE(?,
                    editado_en)
                WHERE id = ?",
                params = list(rep(ahora, length(k)), x$me_gusta[k],
                    x$editado_en[k], vistos))
        }
        if (length(desap))
            DBI::dbExecute(
                con,
                sprintf(
                    paste0(
                        "UPDATE yt_comentario SET desaparecido_en ",
                        "= ? WHERE id IN (%s)"
                    ),
                    .lista_sql(desap)
                ),
                params = list(ahora)
            )
        DBI::dbExecute(con, "INSERT INTO yt_visita (id, video_id, n, hecha_en,
                completa, comentarios, nuevos, desaparecidos)
            VALUES (?, ?, ?, ?, ?, ?, ?, ?)",
            params = list(
                nuevo_id("ytv"), video, n_visita, ahora, as.integer(completa),
                NROW(x), NROW(nuevos), length(desap)
            )
        )
    })
    invisible(list(
        comentarios = NROW(x), nuevos = NROW(nuevos),
        desaparecidos = length(desap), completa = completa
    ))
}

# Vídeos que tocan visita: la 1.ª al día de publicarse; la 2.ª a la semana
# (y al menos 3 días después de la primera). Primero las segundas.
.yt_pendientes <- function(con) {
    ahora <- Sys.time()
    f <- function(s) format(ahora - s * 86400, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    DBI::dbGetQuery(con, "
        SELECT v.id, COUNT(x.id) visitas
        FROM yt_video v
        LEFT JOIN yt_visita x ON x.video_id = v.id
        GROUP BY v.id, v.publicado_en
        HAVING (COUNT(x.id) = 0 AND v.publicado_en <= ?) OR (COUNT(x.id) = 1
            AND v.publicado_en <= ? AND MAX(x.hecha_en) <= ?)
        ORDER BY COUNT(x.id) DESC, v.publicado_en DESC",
        params = list(f(1), f(7), f(3)))
}

#' Perfiles de los autores de comentarios (nuevos y reconsultas)
#'
#' Autores sin perfil, y reconsulta de los que cumplen 30, 90 o 180 días desde
#' que se vieron por primera vez. Una cuenta que ya no devuelve la API queda
#' como `no_existe` (cerrada por su dueño o por YouTube).
#' @param extra Ids de canal que se añaden aunque no hayan comentado en los
#'   vídeos recogidos (van primero).
#' @export
youtube_perfiles <- function(
    con, dir = "fuentes/REDES/youtube", max = 20000, cuota_max = 5000,
    extra = character(0)
) {
    nuevos <- DBI::dbGetQuery(con, "SELECT DISTINCT autor_yt id
        FROM yt_comentario c
        WHERE autor_yt IS NOT NULL AND NOT EXISTS (SELECT 1 FROM perfil_red p
            WHERE p.red = 'youtube' AND p.id_red = c.autor_yt)")$id
    ya <- DBI::dbGetQuery(
        con, "SELECT id_red FROM perfil_red WHERE red = 'youtube'"
    )$id_red
    nuevos <- unique(c(setdiff(extra, ya), nuevos))
    f <- function(s) format(
        Sys.time() - s * 86400, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"
    )
    reconsulta <- unique(unlist(lapply(c(30, 90, 180), function(k)
        DBI::dbGetQuery(con,
        "
        SELECT p.id_red id
        FROM perfil_red p
        JOIN perfil_foto f ON f.red = p.red AND f.id_red = p.id_red
        WHERE p.red = 'youtube' AND p.descubierto_en <= ?
        GROUP BY p.id_red, p.descubierto_en
        HAVING MAX(f.capturado_en) < strftime('%Y-%m-%dT%H:%M:%SZ',
            p.descubierto_en, ?)",
        params = list(f(k), sprintf("+%d days", k))
    )$id)))
    ids <- utils::head(
        unique(c(extra, nuevos, setdiff(reconsulta, nuevos))), max
    )
    n <- 0L
    for (x in split(ids, ceiling(seq_along(ids) / 50))) {
        j <- .yt_get(
            con, "channels", list(
                part = "snippet,statistics", id = paste(x, collapse = ","),
                maxResults = 50
            ),
            1, dir, cuota_max
        )
        ahora <- .ahora()
        it <- j$items
        vistos <- vapply(it, `[[`, "", "id")
        p <- do.call(rbind, lapply(it, function(c) data.frame(
            red = "youtube", id_red = c$id,
            nombre = c$snippet$title %||% NA_character_,
            usuario = c$snippet$customUrl %||% NA_character_,
            alta = c$snippet$publishedAt %||% NA_character_,
            descripcion = c$snippet$description %||% NA_character_,
            # la API no distingue la foto generada por YouTube de una propia
            # (/ytc/ aparece también en canales grandes): no se adivina
            foto_defecto = NA_integer_,
            pais = c$snippet$country %||% NA_character_, descubierto_en = ahora
        )))
        fo <- data.frame(
            red = "youtube", id_red = x, capturado_en = ahora,
            estado = ifelse(x %in% vistos, "activa", "no_existe"),
            seguidores = NA_integer_, publicaciones = NA_integer_,
            vistas = NA_integer_,
            ruta_json = attr(j, "ruta"), sha256_json = attr(j, "sha256")
        )
        for (c in it) {
            k <- match(c$id, fo$id_red)
            fo$seguidores[k] <- as.integer(c$statistics$subscriberCount %||% NA)
            fo$publicaciones[k] <- as.integer(c$statistics$videoCount %||% NA)
            fo$vistas[k] <- as.numeric(c$statistics$viewCount %||% NA)
        }
        .transaccion(con, {
            if (!is.null(p)) DBI::dbAppendTable(
                con, "perfil_red", p[p$id_red %in% nuevos, , drop = FALSE]
            )
            # autores nuevos que ya no existen: se registran igualmente
            faltan <- setdiff(intersect(x, nuevos), vistos)
            if (length(faltan)) DBI::dbAppendTable(
                con, "perfil_red",
                data.frame(
                    red = "youtube", id_red = faltan, nombre = NA_character_,
                    usuario = NA_character_, alta = NA_character_,
                    descripcion = NA_character_, foto_defecto = NA_integer_,
                    pais = NA_character_, descubierto_en = ahora
                )
            )
            DBI::dbAppendTable(con, "perfil_foto", fo)
        })
        n <- n + length(x)
    }
    message(sprintf(
        "YouTube: %d perfiles (%d nuevos, %d reconsultas)", n, min(
            length(nuevos), n
        ),
        max(0, n - length(nuevos))
    ))
    invisible(n)
}

#' Id de un canal de YouTube a partir de su @identificador (1 unidad)
#' @export
youtube_id_handle <- function(
    con, handle, dir = "fuentes/REDES/youtube", cuota_max = 5000
) {
    j <- .yt_get(
        con, "channels", list(part = "id", forHandle = sub("^@?", "@", handle)),
        1, dir, cuota_max
    )
    if (length(j$items)) j$items[[1]]$id else NA_character_
}

#' Recogida diaria del SOCIAL-LAB en YouTube, con tope de cuota
#'
#' Elige vídeos (catálogo y búsquedas), hace las visitas pendientes y lee los
#' perfiles de los autores nuevos. Reserva `reserva_perfiles` de la cuota para
#' los perfiles. Se para sin error al llegar al tope o a la cuota de Google.
#' @return data.frame con lo hecho (invisible).
#' @export
youtube_diario <- function(
    con, dir = "fuentes/REDES/youtube", cuota_max = 5000,
    reserva_perfiles = 0.15, hoy = "web/datos/hoy.json", max_comentarios = 5000,
    dirigido = NULL
) {
    if (!.clave("YT_API_KEY")) {
        message("YouTube SOCIAL-LAB: falta YT_API_KEY en .env.")
        return(invisible(NULL))
    }
    parar <- function(e) {
        if (conditionMessage(e) %in% c("CUOTA_PROPIA", "CUOTA_YT")) message(
            "YouTube SOCIAL-LAB: ", conditionMessage(e)
        )
        else message("YouTube SOCIAL-LAB error: ", conditionMessage(e))
        invisible(NULL)
    }
    tope_videos <- cuota_max * (1 - reserva_perfiles)
    tryCatch(
        youtube_elegir_videos(
            con, dir, cuota_max = tope_videos, dirigido = dirigido
        ),
        error = parar
    )
    tryCatch(
        youtube_buscar(
            con, hoy = hoy, dir = dir, cuota_max = tope_videos,
            dirigido = dirigido
        ),
        error = parar
    )
    visitas <- 0L
    coment <- 0L
    tryCatch(
        {
            for (v in .yt_pendientes(con)$id) {
                r <- youtube_comentarios(
                    con, v, dir, max = max_comentarios, cuota_max = tope_videos
                )
                visitas <- visitas + 1L
                coment <- coment + r$comentarios
            }
        },
        error = parar
    )
    tryCatch(youtube_perfiles(con, dir, cuota_max = cuota_max), error = parar)
    hecho <- data.frame(
        visitas = visitas, comentarios = coment, cuota = youtube_cuota_hoy(con)
    )
    message(sprintf(
        "YouTube SOCIAL-LAB: %d visitas, %d comentarios · cuota hoy %d de %d",
        visitas, coment, hecho$cuota, cuota_max
    ))
    invisible(hecho)
}
