# =============================================================================
# captura_web.R  —  Audio de vídeos de las webs de las cadenas autonómicas (sin
# YouTube)
#
# Telemadrid, Canal Sur y À Punt usan el mismo gestor de contenidos: su RSS
# general
# (`/rss/`) enumera las noticias y cada página de vídeo declara el reproductor
# en
# un VideoObject (JSON-LD) con `contentUrl` o `embedUrl`:
#   - Brightcove (Telemadrid y À Punt): se pide la pista de solo audio con
#     yt-dlp
#     al reproductor, que es lo que haría el navegador;
#   - lista HLS propia (Canal Sur, static.canalsur.es/…/playlist.m3u8): ffmpeg
#     copia
#     el audio sin recodificar, como en `.rtve_audio_hls()`;
#   - MP4 directo: igual, con ffmpeg.
# Respeta robots.txt (las tres solo cierran /api/ y, Telemadrid y Canal Sur,
# bots de
# IA con nombre), pausa la hace la cola y el User-Agent es el del proyecto. Lo
# que
# no tiene vídeo (la mayoría de las noticias del RSS) falla con «sin vídeo» y no
# vuelve a intentarse. Las pruebas de los nombres están en notas/plan_hechos.md.
#
# API: .es_web_video(url), .web_video_fuente(url), .web_audio(url, d, id)
# La llama pieza_capturar() (R/captura.R) cuando la pieza no trae audio y su
# dirección es de uno de estos dominios.
# =============================================================================

.WEB_VIDEO_HOSTS <- c("telemadrid.es", "canalsur.es", "apuntmedia.es")

# TRUE si la dirección es una página de las webs con reproductor propio
.es_web_video <- function(url) {
    h <- tolower(sub("^https?://([^/:]+).*$", "\\1", url))
    vapply(
        h,
        function(x) any(
            x == .WEB_VIDEO_HOSTS |
                endsWith(x, paste0(".", .WEB_VIDEO_HOSTS))
        ),
        logical(1), USE.NAMES = FALSE
    )
}

# Reproductor de una página: lista(url, tipo = brightcove|hls|mp4, duracion_s,
# subido)
# o NULL si la página no declara vídeo.
.web_video_fuente <- function(url, html = NULL) {
    if (is.null(html))
        html <- httr2::request(url) |>
            httr2::req_user_agent(.UA_PROYECTO) |>
            httr2::req_timeout(60) |>
            httr2::req_retry(max_tries = 3) |>
            httr2::req_perform() |>
            httr2::resp_body_string()
    html <- gsub("\\\\/", "/", html)
    vo <- regmatches(
        html,
        gregexpr(
            "\"@type\"\\s*:\\s*\"VideoObject\".{0,2500}",
            html, perl = TRUE
        )
    )[[1]]
    if (!length(vo)) return(NULL)
    # solo el primer VideoObject: es el de la página (los siguientes son los
    # relacionados)
    v <- vo[1]
    campo <- function(k) {
        m <- regmatches(
            v, regexec(paste0("\"", k, "\"\\s*:\\s*\"([^\"]+)\""), v)
        )[[1]]
        if (length(m) == 2) m[2] else NA_character_
    }
    u <- campo("contentUrl")
    if (is.na(u)) u <- campo("embedUrl")
    if (is.na(u)) return(NULL)
    d <- campo("duration")
    ds <- if (is.na(d)) NA_real_ else {
        m <- regmatches(
            d,
            regexec(
                "P(?:(\\d+)D)?T?(?:(\\d+)H)?(?:(\\d+)M)?(?:(\\d+)S)?", d,
                perl = TRUE
            )
        )[[1]]
        n <- suppressWarnings(as.numeric(m[-1]))
        n[is.na(n)] <- 0
        n[1] * 86400 + n[2] * 3600 + n[3] * 60 + n[4]
    }
    tipo <- if (grepl("brightcove", u)) "brightcove" else if (
        grepl("\\.m3u8(\\?|$)", u)
    ) "hls" else if (grepl("\\.mp4(\\?|$)", u)) "mp4" else NA_character_
    if (is.na(tipo)) return(NULL)
    list(url = u, tipo = tipo, duracion_s = ds, subido = campo("uploadDate"))
}

# Descarga la pista de audio de un vídeo de estas webs a <d>/<id>.<ext>;
# devuelve la ruta.
.web_audio <- function(url, d, id) {
    src <- .web_video_fuente(url)
    if (is.null(src)) stop("Web sin vídeo declarado (VideoObject): ", url)
    if (src$tipo == "brightcove") {
        st <- system2(.venv_bin("yt-dlp"), c(
            "-f", shQuote(
                "bestaudio/worst"
            ), "--no-playlist", "--no-warnings", "--no-progress",
            "--extractor-retries", "0", "--retries", "2", "--user-agent",
            shQuote(.UA_PROYECTO),
            "-o", shQuote(file.path(d, paste0(id, ".%(ext)s"))), shQuote(
                src$url
            )
        ),
        stdout = TRUE, stderr = TRUE
        )
        if (!is.null(attr(st, "status")))
            stop(
                "yt-dlp falló con el reproductor de ", url, " · ",
                substr(
                    paste(
                        utils::tail(grep("ERROR", st, value = TRUE), 1),
                        collapse = ""
                    ),
                    1, 300
                )
            )
        audio <- list.files(
            d, paste0("^", id, "\\.(m4a|mp4|webm|opus|mp3|ogg|aac|ts)$"),
            full.names = TRUE
        )[1]
    } else {
        audio <- file.path(d, paste0(id, ".m4a"))
        st <- system2("ffmpeg", c(
            "-nostdin", "-v", "error", "-y", "-user_agent", shQuote(
                .UA_PROYECTO
            ), "-i", shQuote(src$url),
            "-vn", "-c:a", "copy", "-bsf:a", "aac_adtstoasc", shQuote(audio)
        ), stdout = TRUE, stderr = TRUE)
        if (
            !is.null(attr(st, "status")) ||
                !file.exists(audio) ||
                file.size(audio) < 2e4
        )
            stop(
                "ffmpeg no pudo copiar el audio de ", url, ": ",
                paste(utils::tail(st, 2), collapse = " ")
            )
    }
    if (is.na(audio) || !file.exists(audio)) stop(
        "No se descargó el audio de ", url
    )
    audio
}
