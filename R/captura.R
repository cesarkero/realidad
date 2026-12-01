# =============================================================================
# captura.R  —  Captura, archivo y transcripción de piezas de medios
#
# pieza (estado 'capturar') → fuente archivada → transcripción candidata
#
#   pieza_capturar(): descarga el audio ORIGINAL sin recodificar (si el
#     canal da el fichero de audio —pódcast, radio de RTVE— ese fichero; si
#     no —YouTube— la mejor pista de audio vía yt-dlp; el vídeo de RTVE no,
#     porque su API está prohibida por robots.txt), los metadatos (info.json) y
#     los subtítulos que publique el
#     propio canal (no los automáticos). sha256 del audio, petición de copia
#     a Wayback y alta de la fuente. Copia en fuentes/MEDIOS/<canal>/.
#   transcribir_fuente(): faster-whisper en local
#   (procesos/20_transcribir/transcribir.py); el
#     JSON se archiva con su sha256 y los segmentos van a la base. Todo lo
#     que salga de aquí es candidato (ver 014_transcripcion.sql).
#
# Herramientas del entorno local .venv (py/requirements.txt).
#
# API pública:
#   yt_pausa(), medios_fechar(), cola_automatica(), pieza_capturar(),
#   capturar_cola(), wayback_pendientes(),
#   transcribir_fuente(), diarizar_transcripcion(),
#   declaracion_desde_transcripcion()
# =============================================================================

#' Pausa de YouTube tras un bloqueo
#'
#' YouTube es una fuente que no se puede perder: si pide «confirmar que no
#' eres un bot», se anota la hora en `<marca>` y ninguna tarea programada
#' vuelve a pedirle nada (ni vídeos, ni fechas, ni rastreo) hasta pasadas
#' `horas`. Sin cookies ni cuenta: se espera.
#' @param bloquear TRUE para anotar un bloqueo ahora.
#' @return TRUE si YouTube está en pausa.
#' @export
yt_pausa <- function(marca = file.path(.raiz(), "data", "medios",
                         ".yt_bloqueo"),
                     horas = 168, bloquear = FALSE) {
    if (bloquear) { file.create(marca)
        return(TRUE) }
    file.exists(marca) &&
        difftime(Sys.time(), file.mtime(marca), units = "hours") < horas
}

# User-Agent único del proyecto en toda petición a servidores ajenos (sin
# correo ni contacto): lo usan todos los conectores del paquete.
.UA_PROYECTO <- "realidad-proyecto/0.1 (investigacion)"

# Nombre de archivo local a partir de una URL ajena: el último tramo, solo con
# [A-Za-z0-9._-] (lo demás, «_») y nunca «.», «..» ni vacío.
.nombre_archivo <- function(url) {
    x <- gsub("[^A-Za-z0-9._-]", "_", basename(url))
    ifelse(x %in% c("", ".", ".."), "_", x)
}

# Raíz del proyecto (donde están .venv/ y py/): options(realidad.raiz), que
# fija _params.R; por defecto, el directorio de trabajo.
.raiz <- function() getOption("realidad.raiz", getwd())

# Carpeta privada: claves y datos privados (archivo de
# claves, peticiones, cuentas retiradas) fuera del repositorio y de cualquier
# carpeta sincronizada. Ver README.
.dir_privado <- function() Sys.getenv("REALIDAD_PRIVADO",
    path.expand("~/.realidad-privado"))

.venv_bin <- function(x) {
    bin <- file.path(getOption("realidad.venv", file.path(.raiz(), ".venv")),
        "bin")
    f <- file.path(bin, x)
    if (!file.exists(f)) stop("No encuentro ", f,
        ": crea el entorno con py/requirements.txt.")
    # yt-dlp necesita deno (del mismo entorno) en el PATH para YouTube
    if (!bin %in% strsplit(Sys.getenv("PATH"), ":", fixed = TRUE)[[1]])
        Sys.setenv(PATH = paste(bin, Sys.getenv("PATH"), sep = ":"))
    f
}

# Pide a Wayback (Save Page Now) una copia de la URL, con el User-Agent del
# proyecto. Devuelve list(url = copia o NA, estado = código HTTP o NA,
# limite = TRUE si Wayback dice que se ha pasado el límite (429 o su página
# de «too many / reached the limit»), motivo).
.wayback_pedir <- function(url, timeout = 120) {
    r <- tryCatch(httr2::request(paste0("https://web.archive.org/save/",
        url)) |>
        httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_timeout(timeout) |>
        httr2::req_error(is_error = function(r) FALSE) |>
        httr2::req_perform(), error = function(e) e)
    if (inherits(r, "error"))
        return(list(url = NA_character_, estado = NA_integer_, limite = FALSE,
            motivo = conditionMessage(r)))
    st <- httr2::resp_status(r)
    copia <- NA_character_
    if (st < 400) {
        loc <- httr2::resp_header(r, "content-location")
        copia <- if (!is.null(loc)) paste0("https://web.archive.org", loc)
        else if (grepl("^https://web.archive.org/web/",
            r$url)) r$url else NA_character_
    }
    # solo se mira el cuerpo si no hay copia: con copia, el cuerpo es la página
    # archivada
    cuerpo <- if (is.na(copia)) tryCatch(substr(httr2::resp_body_string(r), 1,
        20000), error = function(e) "") else ""
    limite <- st == 429 ||
        grepl(
            paste0("too many|reached the limit|daily limit|rate limit|limit ",
                "of active sessions"), cuerpo, ignore.case = TRUE)
    list(url = copia, estado = st, limite = limite,
        motivo = if (is.na(copia)) paste0("HTTP ", st,
            if (limite) " (límite)") else NA_character_)
}

# Copia en Wayback o NA (es un respaldo independiente: si falla no bloquea la
# captura).
.wayback_guardar <- function(url) .wayback_pedir(url)$url

#' Pedir a Wayback las copias pendientes (archivado diferido)
#'
#' La captura no espera a Wayback (`pieza_capturar(..., wayback = FALSE)`:
#' esperar subía cada pieza de 9 s a 46–101 s). Esta función, que
#' llama `procesos/40_publicar/diario.R` cada hora, recorre las fuentes sin
#' `url_wayback` con una URL original pública, primero las más recientes, y
#' pide la copia a Save Page Now con el User-Agent del proyecto, con `pausa`
#' segundos entre peticiones. Para al primer 429 o aviso de límite de
#' Wayback, tras `max_fallos` fallos seguidos o al pasar `max_min` minutos.
#' Una fuente que falla por su culpa (404 y otros 4xx) se anota en `historial`
#' (`wayback_fallo`) y no se reintenta hasta pasados `reintentar_dias`. Los
#' fallos de Wayback (5xx, sobre todo 520, y tiempos agotados) no marcan la
#' fuente. Si una ronda para por fallos de Wayback o por su
#' límite, se espera (marcador `data/medios/.wayback_espera`) hasta que se
#' reinicie su cupo diario, a las 00:10 UTC, y como mucho `espera_max_h` horas:
#' el registro del 19 al 24-11 muestra que Save Page Now da entre 40 y 155
#' copias al día pasadas las 00:00 UTC y después responde 520 hasta el día
#' siguiente.
#' @param max Máximo de peticiones en esta llamada.
#' @param pausa Segundos entre dos peticiones.
#' @param tipos Tipos de fuente que se archivan (por defecto, los medios, que
#'   son los que antes pedía la captura; NULL = todos).
#' @param espera_max_h Horas máximas de espera tras agotar el cupo.
#' @return Número de copias nuevas (invisible).
#' @export
wayback_pendientes <- function(con, max = 30, pausa = 5,
    tipos = c("audio", "video"), max_min = 40, max_fallos = 3,
    reintentar_dias = 7, espera_max_h = 6) {
    marca <- file.path(.raiz(), "data", "medios", ".wayback_espera")
    if (file.exists(marca)) {
        hasta <- as.POSIXct(readLines(marca, warn = FALSE)[1], tz = "UTC",
            format = "%Y-%m-%dT%H:%M:%SZ")
        if (!is.na(hasta) && Sys.time() < hasta) {
            message("Wayback en espera hasta las ",
                format(hasta, "%d-%m %H:%M", tz = "Europe/Madrid"),
                " (cupo diario agotado)")
            return(invisible(0L))
        }
    }
    desde <- format(Sys.time() - reintentar_dias * 86400, "%Y-%m-%dT%H:%M:%SZ",
        tz = "UTC")
    sql <- sprintf(paste0("SELECT f.id, f.url_original FROM fuente f
                    WHERE f.url_wayback IS NULL AND f.url_original LIKE ",
        "'http%%' %s
                      AND NOT EXISTS (SELECT 1 FROM historial h WHERE h.tabla ",
        "= 'fuente' AND h.registro_id = f.id
                                        AND h.accion = 'wayback_fallo' AND ",
        "h.momento > ?
                                        AND h.datos NOT LIKE '%%HTTP 5%%' AND ",
        "h.datos NOT LIKE '%%Failed to perform%%')
                    ORDER BY COALESCE(f.fecha_publicacion, f.fecha_captura, ",
        "f.creado_en) DESC
                    LIMIT %d"),
    if (length(tipos)) sprintf("AND f.tipo IN (%s)",
        .lista_sql(tipos)) else "", as.integer(max) * 3L)
    x <- DBI::dbGetQuery(con, sql, params = list(desde))
    # pública: http(s) y no una dirección local ni el propio Wayback
    x <- x[grepl("^https?://", x$url_original) &
        !grepl(
            paste0("^https?://(localhost|127\\.|10\\.|192\\.168\\.|",
                    "172\\.(1[6-9]|2[0-9]|3[01])\\.|web\\.archive\\.org)"),
            x$url_original, ignore.case = TRUE), , drop = FALSE]
    x <- utils::head(x, max)
    hechas <- 0L
    fallos <- 0L
    pedidas <- 0L
    seguidos <- 0L
    parada <- NA_character_
    cupo <- FALSE
    t0 <- Sys.time()
    for (k in seq_len(nrow(x))) {
        if (k > 1) Sys.sleep(pausa)
        if (difftime(Sys.time(), t0,
            units = "mins") > max_min) { parada <- "tiempo"
            break }
        w <- .wayback_pedir(x$url_original[k])
        pedidas <- pedidas + 1L
        if (!is.na(w$url)) {
            .transaccion(con, {
                DBI::dbExecute(con,
                    paste0("UPDATE fuente SET url_wayback = ? WHERE id = ? ",
                        "AND url_wayback IS NULL"),
                    params = list(w$url, x$id[k]))
                .historial(con, "fuente", x$id[k], "wayback",
                    list(url_wayback = w$url))
            })
            hechas <- hechas + 1L
            seguidos <- 0L
            next
        }
        if (isTRUE(w$limite)) { parada <- paste("límite de Wayback:", w$motivo)
            cupo <- TRUE
            break }
        # fallo de Wayback, no de la fuente: no se marca
        de_wayback <- is.na(w$estado) || w$estado >= 500
        if (!de_wayback) .historial(con, "fuente", x$id[k], "wayback_fallo",
            list(motivo = w$motivo))
        fallos <- fallos + 1L
        seguidos <- seguidos + 1L
        if (seguidos >= max_fallos) { parada <- paste(seguidos,
            "fallos seguidos, el último:", w$motivo)
        cupo <- de_wayback
        break }
    }
    if (isTRUE(cupo)) {
        manana <- as.POSIXct(paste(format(Sys.time() + 86400, "%Y-%m-%d",
            tz = "UTC"), "00:10:00"), tz = "UTC")
        hasta <- min(manana, Sys.time() + espera_max_h * 3600)
        dir.create(dirname(marca), showWarnings = FALSE, recursive = TRUE)
        writeLines(format(hasta, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), marca)
        parada <- paste0(parada, "; espera hasta las ",
            format(hasta, "%H:%M", tz = "Europe/Madrid"))
    } else if (hechas > 0 && file.exists(marca)) unlink(marca)
    message(sprintf("Wayback diferido: %d copias, %d fallos de %d pedidas%s",
        hechas, fallos, pedidas,
        if (is.na(parada)) "" else paste0(" (parada: ", parada, ")")))
    invisible(hechas)
}

# Audio en calidad de voz: Opus 24 kbps mono 16 kHz (unos 11 MB por hora).
# Devuelve la ruta nueva y una nota con el sha256 del original.
.a_voz <- function(audio, kbps = 24) {
    sha_o <- digest::digest(file = audio, algo = "sha256")
    mb_o <- file.size(audio) / 1e6
    destino <- sub("\\.[A-Za-z0-9]+$", ".voz.opus", audio)
    st <- system2("ffmpeg",
        c("-nostdin", "-loglevel", "error", "-y", "-i", shQuote(audio), "-vn",
            "-ac", "1", "-ar", "16000",
            "-c:a", "libopus", "-b:a", paste0(kbps, "k"), "-application",
            "voip",
            shQuote(destino)))
    if (st != 0 || !file.exists(destino) || file.size(destino) < 1000) {
        unlink(destino)
        return(list(ruta = audio, nota = NA_character_))
    }
    unlink(audio)
    list(ruta = destino,
        nota = sprintf(
            paste0("Guardado en calidad de voz (Opus %d kbps mono); original ",
                "descargado: %s, %.1f MB, sha256 %s."),
            kbps, basename(audio), mb_o, sha_o))
}

#' Pasar a calidad de voz el audio de una fuente ya transcrita
#'
#' Se transcribe y se separan voces sobre el original: una prueba
#' (notas/plan_hechos.md) mostró que con Opus a 24 o 32 kbps
#' cambia en torno al 1 % de las palabras, alguna cifra («9» → «2») y algo
#' la separación de voces; con el original, nada. Después, para ahorrar
#' disco, se guarda en Opus; la nota conserva el sha256 del original, para
#' cotejarlo con la descarga oficial.
#' @export
fuente_a_voz <- function(con, fuente_id) {
    f <- DBI::dbGetQuery(con,
        "SELECT id, ruta_archivo, notas FROM fuente WHERE id = ?",
        params = list(fuente_id))
    if (nrow(f) != 1 || is.na(f$ruta_archivo) || !file.exists(f$ruta_archivo) ||
        grepl("\\.voz\\.opus$", f$ruta_archivo))
        return(invisible(FALSE))
    v <- .a_voz(f$ruta_archivo)
    if (is.na(v$nota)) return(invisible(FALSE))
    DBI::dbExecute(con,
        paste0("UPDATE fuente SET ruta_archivo = ?, sha256 = ?, notas = ? ",
            "WHERE id = ?"),
        params = list(normalizePath(v$ruta),
            digest::digest(file = v$ruta, algo = "sha256"),
            paste(stats::na.omit(c(f$notas, v$nota)), collapse = " "),
            fuente_id))
    .historial(con, "fuente", fuente_id, "a_calidad_de_voz",
        list(nota = v$nota))
    invisible(TRUE)
}

# Fecha real de un directo o estreno de YouTube (UTC, ISO) a partir del
# info.json que ya baja yt-dlp: `release_timestamp` es el inicio de la emisión;
# `timestamp` y `upload_date` son de cuando se programó o se subió. NA si no
# es un directo (se queda la fecha de publicación de siempre).
.fecha_emision <- function(info) {
    vivo <- isTRUE(info$was_live) ||
        isTRUE(info$live_status %in% c("was_live", "post_live"))
    r <- suppressWarnings(as.numeric(info$release_timestamp))
    if (!vivo || !length(r) || is.na(r)) return(NA_character_)
    format(as.POSIXct(r, origin = "1970-01-01", tz = "UTC"),
        "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

#' Capturar y archivar una pieza
#'
#' @param id Pieza en estado `capturar`.
#' @param dir Carpeta raíz del archivo de medios.
#' @param wayback Pedir copia a Wayback Machine.
#' @return id de la fuente creada (invisible).
#' @export
pieza_capturar <- function(con, id, dir = "fuentes/MEDIOS", wayback = TRUE) {
    p <- DBI::dbGetQuery(con,
        paste0(
            "SELECT p.*, c.plataforma, c.ente_id, c.origen_id, c.estado AS ",
            "canal_estado
                               FROM pieza p JOIN canal c ON c.id = p.canal_id ",
            "WHERE p.id = ?"), params = list(id))
    if (nrow(p) != 1 ||
        p$estado != "capturar") stop("No hay pieza en cola de captura con id ",
        id)
    if (p$canal_estado !=
        "activo") stop("El canal de la pieza no está comprobado.")
    d <- file.path(dir, p$canal_id)
    dir.create(d, showWarnings = FALSE, recursive = TRUE)

    # El vídeo de RTVE no se pide por su API (www.rtve.es/api/, prohibida en
    # robots.txt): se toma la pista de solo audio de su emisión en
    # ztnr.rtve.es, cuyo robots.txt no existe. El audio de RNE, por
    # el MP3 que da su RSS. En el RSS de vídeo, url_media es la imagen.
    rtve_video <- grepl("^https?://(www\\.)?rtve\\.es/play/videos/.*/[0-9]+/?$",
        p$url) &&
        (is.na(p$url_media) || grepl("img\\.rtve\\.es", p$url_media))
    # En el RSS de Antena 3 y laSexta, url_media es la foto: se baja la página
    # con yt-dlp, como si no la hubiera.
    if (!rtve_video && !is.na(p$url_media) && grepl(
        "\\.(jpe?g|png|webp|gif|avif)(\\?.*)?$", p$url_media,
        ignore.case = TRUE)) p$url_media <- NA_character_
    if (rtve_video) {
        audio <- .rtve_audio_hls(p$url, d, id)
        fecha <- p$publicado_en
        tipo <- "video"
        nota <-
            paste0("Archivada la pista de solo audio de la emisión ",
                "(ztnr.rtve.es), sin vídeo.")
    } else if (is.na(p$url_media) && .es_web_video(p$url)) {
        # webs de Telemadrid, Canal Sur y À Punt, sin YouTube
        # (R/captura_web.R)
        audio <- .web_audio(p$url, d, id)
        fecha <- p$publicado_en
        tipo <- "video"
        nota <-
            paste0("Archivada la pista de solo audio del reproductor oficial ",
                "de la web del medio (sin YouTube), sin vídeo.")
    } else if (is.na(p$url_media)) {
        st <- system2(.venv_bin("yt-dlp"), c(
            # /worst: laSexta y Antena 3 solo dan vídeo con audio.
            "-f", shQuote("bestaudio[ext=webm]/bestaudio/worst"),
            "--no-playlist", "--no-warnings", "--no-progress",
            # sin reintentos de extracción; ante
            # «not a bot» no se insiste
            "--extractor-retries", "0", "--retries", "2",
            "--write-info-json", "--write-subs", "--sub-langs",
            shQuote("es.*,ca.*,gl.*,eu.*"),
            "-o", shQuote(file.path(d, paste0(id, ".%(ext)s"))),
            shQuote(p$url)), stdout = TRUE, stderr = TRUE)
        # solo lo de YouTube cuenta para el marcador y el registro de
        # YouTube
        es_yt <- grepl("^https?://([a-z0-9-]+\\.)*(youtube\\.com|youtu\\.be)/",
            p$url)
        if (!is.null(attr(st, "status"))) {
            # YouTube limita por IP: se señala para que el lote deje de insistir
            bloqueo <- es_yt &&
                any(grepl("confirm you.re not a bot|HTTP Error 429", st))
            if (es_yt) .yt_actividad("cola", id, p$url,
                if (bloqueo) "bloqueo" else "fallo")
            if (bloqueo) stop("BLOQUEO_YT: ", p$url)
            err <- grep("ERROR", st, value = TRUE)
            stop("yt-dlp falló con ", p$url, " · ",
                substr(if (length(err)) err[1] else utils::tail(st, 1), 1, 400))
        }
        audio <- list.files(d,
            paste0("^", id, "\\.(webm|m4a|mp4|opus|mp3|ogg)$"),
            full.names = TRUE)[1]
        if (es_yt) .yt_actividad("cola", id, p$url, "ok",
            if (is.na(audio)) NA else file.size(audio))
        info <- jsonlite::fromJSON(file.path(d, paste0(id, ".info.json")))
        fecha <- if (!is.null(info$timestamp)) format(as.POSIXct(info$timestamp,
            origin = "1970-01-01", tz = "UTC"),
        "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
        else if (!is.null(info$upload_date)) format(as.Date(info$upload_date,
            "%Y%m%d")) else p$publicado_en
        fecha_directo <- .fecha_emision(info)
        if (!is.na(fecha_directo)) fecha <- fecha_directo
        tipo <- "video"
        nota <-
            paste0("Archivada la pista de audio original (sin vídeo) para ",
                "ahorrar espacio; metadatos en .info.json.")
    } else {
        ext <- tolower(sub(".*\\.([A-Za-z0-9]{2,4})(\\?.*)?$", "\\1",
            p$url_media))
        audio <- file.path(d,
            paste0(id, ".", if (nchar(ext) <= 4) ext else "mp3"))
        httr2::request(p$url_media) |>
            httr2::req_user_agent(.UA_PROYECTO) |>
            httr2::req_timeout(600) |> httr2::req_retry(max_tries = 3) |>
            httr2::req_perform(path = audio)
        fecha <- p$publicado_en
        tipo <- "audio"
        nota <- NA_character_
    }
    if (is.na(audio) || !file.exists(audio)) stop("No se descargó el audio de ",
        p$url)

    es_directo <- exists("fecha_directo", inherits = FALSE) &&
        !is.na(fecha_directo)
    wb <- if (wayback) .wayback_guardar(p$url) else NA_character_
    fid <- .transaccion(con, {
        f <- alta_fuente(con, tipo, p$url, paste0("canal:", p$canal_id),
            titulo = p$titulo, medio_id = p$ente_id, fecha_publicacion = fecha,
            fecha_captura = .ahora(),
            sha256 = digest::digest(file = audio, algo = "sha256"),
            ruta_archivo = normalizePath(audio), url_wayback = wb, notas = nota,
            origen_id = p$origen_id)
        DBI::dbExecute(con,
            paste0("UPDATE pieza SET estado = 'capturada', fuente_id = ?, ",
                "publicado_en = ", if (es_directo) "?" else
                    "COALESCE(publicado_en, ?)", " WHERE id = ?"),
            params = list(f, fecha, id))
        .historial(con, "pieza", id, "capturada",
            list(fuente_id = f, wayback = wb))
        f
    })
    invisible(fid)
}

# Pista de solo audio de un vídeo de RTVE: ztnr.rtve.es/ztnr/<id>.m3u8 redirige
# a la lista HLS de la emisión, que trae una variante solo de audio (AAC);
# ffmpeg la copia sin recodificar.
.rtve_audio_hls <- function(url, d, id) {
    num <- sub(".*/([0-9]+)/?$", "\\1", url)
    pedir <- function(u) httr2::request(u) |>
        httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_timeout(60) |> httr2::req_retry(max_tries = 3) |>
        httr2::req_perform()
    r <- pedir(paste0("https://ztnr.rtve.es/ztnr/", num, ".m3u8"))
    # la redirección pide la lista sin la variante de audio
    # (hls_no_audio_only=true): se pide la misma sin ese parámetro
    r <- pedir(paste0(sub("\\?.*$", "", r$url), "?idasset=", num))
    lista <- strsplit(httr2::resp_body_string(r), "\n")[[1]]
    # las emisiones antiguas nombran la pista por idioma
    # (-audio_spa=93371.m3u8): se aceptan las dos formas
    var <- grep("^[^#].*-audio(_[a-z]+)?=[0-9]+\\.m3u8", lista, value = TRUE)
    var <- var[!grepl("video=", var)][1]
    if (is.na(var)) stop("RTVE: sin variante de solo audio en ", url)
    base <- sub("[^/]*$", "", sub("\\?.*$", "", r$url))
    audio <- file.path(d, paste0(id, ".m4a"))
    st <- system2("ffmpeg",
        c("-nostdin", "-v", "error", "-y", "-user_agent",
            shQuote(.UA_PROYECTO),
            "-i", shQuote(paste0(base, var)), "-vn", "-c:a", "copy",
            shQuote(audio)),
        stdout = TRUE, stderr = TRUE)
    if (!is.null(attr(st, "status")) || !file.exists(audio) ||
        file.size(audio) < 1e5)
        stop("RTVE: ffmpeg no pudo copiar el audio de ", url, ": ",
            paste(utils::tail(st, 2), collapse = " "))
    audio
}

# Reglas de captura; `plataformas` es opcional (vacío = todas)
.reglas_captura <- function(reglas) {
    rg <- utils::read.csv(reglas, colClasses = "character", encoding = "UTF-8")
    for (v in c("plataformas", "mencion_en", "excluir_canales", "min_min",
        "solo_canales")) {
        if (is.null(rg[[v]])) rg[[v]] <- ""
        rg[[v]][is.na(rg[[v]])] <- ""
    }
    rg
}

#' Poner en cola de captura las piezas que cumplen las reglas automáticas
#'
#' Reglas públicas en `modelo/medios/captura_auto.csv`: tipos de pieza
#' (`*` = cualquiera, también sin tipo), plataformas (vacío = todas), si
#' debe nombrar a algún ente (`mencion_en = titulo`: en el título, que es
#' donde va el invitado; vacío = título o descripción), si solo de canales
#' propios, desde qué fecha, duración máxima y mínima (`min_min`), solo
#' ciertos canales (`solo_canales`) y canales excluidos
#' (`excluir_canales`, ids separados por |: los que ya publican
#' transcripción oficial). Archivar y transcribir es trabajo técnico (copia de
#' respaldo de lo detectado); ninguna declaración sale de aquí sin persona.
#' Solo canales activos y piezas con fecha: las del histórico de YouTube
#' llegan sin ella y se fechan antes con [medios_fechar()].
#'
#' @param max Máximo de piezas que se ponen en cola en esta llamada.
#' @return Número de piezas puestas en cola (invisible).
#' @export
cola_automatica <- function(con, reglas = "modelo/medios/captura_auto.csv",
    max = Inf, aplicar = TRUE) {
    rg <- .reglas_captura(reglas)
    version <- paste0("auto:captura-",
        substr(digest::digest(file = reglas, algo = "sha256"), 1, 8))
    ids <- character(0)
    for (k in seq_len(nrow(rg))) {
        r <- rg[k, ]
        sql <- sprintf(
            "SELECT p.id FROM pieza p JOIN canal c ON c.id = p.canal_id
                        WHERE p.estado = 'pendiente' AND c.estado = 'activo'
                          %s %s %s %s
                          AND p.publicado_en >= '%s'
                          AND (p.duracion_s IS NULL OR p.duracion_s <= %d) %s
                        ORDER BY p.publicado_en DESC",
            if (r$tipos == "*") "" else sprintf("AND p.tipo_pieza IN (%s)",
                .lista_sql(strsplit(r$tipos, "|", fixed = TRUE)[[1]])),
            if (r$plataformas == "") "" else sprintf("AND c.plataforma IN (%s)",
                .lista_sql(strsplit(r$plataformas, "|", fixed = TRUE)[[1]])),
            if (r$con_mencion ==
                "1") sprintf(
                paste0("AND EXISTS (SELECT 1 FROM pieza_ente pe WHERE ",
                    "pe.pieza_id = p.id %s)"),
                if (r$mencion_en ==
                    "titulo") "AND pe.campo = 'titulo'" else "") else "",
            if (r$solo_propio == "1") "AND c.propio = 1" else "",
            r$desde, as.integer(r$max_min) * 60L,
            # duración mínima: deja fuera los cortes de un programa (exige
            # duración conocida)
            if (nzchar(r$min_min)) sprintf("AND p.duracion_s >= %d",
                as.integer(r$min_min) * 60L) else "")
        if (nzchar(r$solo_canales))
            sql <- sub("ORDER BY", sprintf("AND p.canal_id IN (%s) ORDER BY",
                .lista_sql(strsplit(r$solo_canales, "|", fixed = TRUE)[[1]])),
            sql, fixed = TRUE)
        if (nzchar(r$excluir_canales))
            sql <- sub("ORDER BY",
                sprintf("AND p.canal_id NOT IN (%s) ORDER BY",
                    .lista_sql(strsplit(r$excluir_canales, "|",
                        fixed = TRUE)[[1]])), sql, fixed = TRUE)
        ids <- union(ids, DBI::dbGetQuery(con, sql)$id)
    }
    ids <- utils::head(ids, max)
    if (aplicar && length(ids)) .transaccion(con, {
        DBI::dbExecute(con,
            sprintf(
                paste0("UPDATE pieza SET estado = 'capturar', revisado_por = ",
                    "?, revisado_en = ?
                                     WHERE id IN (%s)"), .lista_sql(ids)),
            params = list(version, .ahora()))
        .historial(con, "pieza", "*", "cola_automatica",
            list(piezas = length(ids), reglas = version))
    })
    message(sprintf("Cola automática (%s): %d piezas", version, length(ids)))
    invisible(length(ids))
}

#' Fechar piezas de YouTube sin fecha (solo metadatos, sin descargar)
#'
#' El listado del histórico no trae la fecha de cada vídeo. Para las piezas
#' que podrían entrar en la cola automática (tipo de alguna regla y, según la
#' regla, con mención o de canal propio) se consulta con yt-dlp la fecha de
#' publicación, sin descargar nada.
#' @export
medios_fechar <- function(con, reglas = "modelo/medios/captura_auto.csv",
    max = Inf) {
    rg <- .reglas_captura(reglas)
    rg <- rg[rg$tipos != "*" &
        (rg$plataformas == "" | grepl("youtube", rg$plataformas)), ]
    tipos <- unique(unlist(strsplit(rg$tipos, "|", fixed = TRUE)))
    p <- DBI::dbGetQuery(con,
        sprintf(paste0(
            "SELECT p.id, p.url FROM pieza p JOIN canal c ON c.id = p.canal_id
        WHERE p.publicado_en IS NULL AND p.estado = 'pendiente' AND c.estado ",
            "= 'activo'
          AND c.plataforma = 'youtube' AND p.tipo_pieza IN (%s)
          AND (c.propio = 1 OR EXISTS (SELECT 1 FROM pieza_ente pe WHERE ",
            "pe.pieza_id = p.id))"),
        .lista_sql(tipos)))
    p <- utils::head(p, max)
    if (!nrow(p)) return(invisible(0L))
    lista <- tempfile(fileext = ".txt")
    writeLines(p$url, lista)
    out <- system2(.venv_bin("yt-dlp"),
        c("--skip-download", "--no-warnings", "--ignore-errors",
            "--sleep-requests", "4",
            "--print", shQuote("%(id)s\t%(timestamp)s\t%(upload_date)s"),
            "-a", shQuote(lista)), stdout = TRUE, stderr = FALSE)
    x <- do.call(rbind, strsplit(out[grepl("\t", out)], "\t"))
    if (is.null(x)) return(invisible(0L))
    ts <- suppressWarnings(as.numeric(x[, 2]))
    fecha <- ifelse(!is.na(ts),
        format(as.POSIXct(ts, origin = "1970-01-01", tz = "UTC"),
            "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        ifelse(grepl("^\\d{8}$", x[, 3]),
            format(as.Date(x[, 3], "%Y%m%d"), "%Y-%m-%dT00:00:00Z"), NA))
    url <- paste0("https://www.youtube.com/watch?v=", x[, 1])
    ok <- !is.na(fecha)
    .transaccion(con, {
        for (k in which(ok))
            DBI::dbExecute(con,
                paste0("UPDATE pieza SET publicado_en = ? WHERE url = ? AND ",
                    "publicado_en IS NULL"),
                params = list(fecha[k], url[k]))
        .historial(con, "pieza", "*", "fechado",
            list(consultadas = nrow(p), fechadas = sum(ok)))
    })
    message(sprintf("Fechado: %d de %d piezas", sum(ok), nrow(p)))
    invisible(sum(ok))
}

#' Capturar todas las piezas en cola
#' @export
capturar_cola <- function(con, dir = "fuentes/MEDIOS", wayback = TRUE,
    max = Inf) {
    ids <- DBI::dbGetQuery(con,
        paste0("SELECT id FROM pieza WHERE estado = 'capturar' ORDER BY ",
            "revisado_en"))$id
    ids <- utils::head(ids, max)
    ok <- vapply(ids,
        function(i) tryCatch({ pieza_capturar(con, i, dir, wayback)
            TRUE },
        error = function(e) { message(i, ": ", conditionMessage(e))
            FALSE }),
        logical(1))
    message(sprintf("Captura: %d de %d piezas", sum(ok), length(ids)))
    invisible(ids[ok])
}

#' Transcribir una fuente capturada (faster-whisper, local)
#'
#' @param modelo Modelo de Whisper. `large-v3-turbo` (por defecto): 5,5 veces
#'   más rápido que `large-v3` con el mismo texto salvo
#'   puntuación y matices.
#' @param idioma Lengua (`es`, `ca`, `gl`, `eu`) o `auto` (audio mixto). `NULL`
#'   (por defecto): la del canal en
#'   `modelo/transcripcion/idioma_canal.csv` ([idioma_fuente()]), «es» si no
#'   está.
#' @param modelo `NULL`: el elegido para esa lengua en
#'   `modelo/transcripcion/modelos_asr.csv`.
#' @param diarizar Separar voces con pyannote (necesita `HF_TOKEN`).
#' @param json Resultado ya calculado (p. ej. en la nube,
#'   procesos/20_transcribir/nube/): se copia junto al audio y se carga sin usar
#'   la GPU local.
#' @return id de la transcripción (invisible).
#' @export
transcribir_fuente <- function(con, fuente_id, modelo = NULL, idioma = NULL,
    diarizar = FALSE, json = NULL) {
    if (is.null(idioma) || is.null(modelo)) {
        li <- idioma_fuente(con, fuente_id)
        if (is.null(idioma)) idioma <- li$idioma
        if (is.null(modelo)) modelo <- if (idioma ==
            li$idioma) li$modelo else if (idioma ==
            "auto") "auto" else idioma_modelo(idioma)
        lenguas <- li$lenguas
    } else lenguas <- ""
    f <- DBI::dbGetQuery(con,
        "SELECT id, ruta_archivo FROM fuente WHERE id = ?",
        params = list(fuente_id))
    if (nrow(f) != 1 || is.na(f$ruta_archivo) || !file.exists(f$ruta_archivo))
        stop("Fuente sin archivo local: ", fuente_id)
    sal <- sub("\\.[^.]+$",
        sprintf(".%s.transcripcion.json", gsub("[^A-Za-z0-9.-]", "_", modelo)),
        f$ruta_archivo)
    st <- if (!is.null(json)) as.integer(!file.copy(json, sal,
        overwrite = TRUE)) else
        system2(.venv_bin("python"),
            c("-I", shQuote(file.path(.raiz(), "procesos", "20_transcribir",
                "transcribir.py")),
            shQuote(f$ruta_archivo), shQuote(sal), "--modelo", modelo,
            "--idioma", idioma,
            if (idioma == "auto" && nzchar(lenguas)) c("--lenguas", lenguas),
            if (diarizar) "--diarizar"))
    if (st != 0 || !file.exists(sal)) stop("La transcripción falló para ",
        fuente_id)
    j <- jsonlite::fromJSON(sal, simplifyVector = FALSE)
    sg <- j$segmentos
    tid <- nuevo_id("tra")
    .transaccion(con, {
        .insertar(con, "transcripcion", c(list(
            id = tid, fuente_id = fuente_id, modelo = j$modelo,
            herramienta = j$herramienta,
            idioma = j$idioma, diarizada = as.integer(isTRUE(j$diarizada)),
            ruta_json = normalizePath(sal),
            sha256_json = digest::digest(file = sal, algo = "sha256"),
            duracion_s = j$duracion_s), .firma()))
        if (length(sg)) DBI::dbAppendTable(con, "transcripcion_segmento",
            data.frame(
                transcripcion_id = tid, n = seq_along(sg),
                t_inicio = vapply(sg, function(s) s$inicio, 0),
                t_fin = vapply(sg, function(s) s$fin, 0),
                texto = vapply(sg, function(s) s$texto, ""),
                hablante_local = vapply(sg, function(s) s$hablante %||%
                    NA_character_, ""),
                prob_media = vapply(sg, function(s) s$prob_media, 0)))
    })
    message(sprintf("Transcripción %s: %d segmentos, %.0f min", tid, length(sg),
        (j$duracion_s %||% 0) / 60))
    invisible(tid)
}

# Registro de cada descarga con yt-dlp: cuándo,
# proceso, resultado y bytes, para ver si los bloqueos de YouTube dependen de la
# hora o de las horas abiertas. Los mítines ya lo anotan en su propio estado
# (data/medios/mitines_yt.estado.csv). Nunca hace fallar la descarga.
.yt_actividad <- function(proceso, pieza, url, resultado, bytes = NA) {
    f <- file.path(.raiz(), "data", "medios", "yt_actividad.csv")
    try(suppressWarnings(
        utils::write.table(data.frame(cuando = format(Sys.time(),
            "%Y-%m-%dT%H:%M:%S"), proceso = proceso, pieza = pieza,
        host = sub("^https?://([^/]+).*", "\\1", url), resultado = resultado,
        bytes = bytes),
        f, sep = ",", row.names = FALSE, col.names = !file.exists(f),
        append = TRUE,
        quote = FALSE)),
    silent = TRUE)
}

# Claves: el fichero .env de la carpeta privada (.dir_privado(); formato
# Renviron, fuera de git y de Insync). Solo se cargan en el entorno; nunca se
# imprimen ni se guardan en registros.
.claves <- function() {
    f <- file.path(.dir_privado(), ".env")
    # suppressWarnings: el aviso de R por una línea mal formada la copia entera
    # al registro.
    if (file.exists(f) && !dir.exists(f)) suppressWarnings(readRenviron(f))
    invisible(NULL)
}

# ¿Hay valor para la clave `nombre`? (lo busca en .env si no está ya)
.clave <- function(nombre) {
    if (!nzchar(Sys.getenv(nombre))) .claves()
    nzchar(Sys.getenv(nombre))
}

.hf_token <- function() .clave("HF_TOKEN")

#' Separar voces en una transcripción ya hecha (pyannote, local)
#'
#' No repite Whisper: escucha el audio archivado solo para separar voces y
#' etiqueta los segmentos existentes (SPEAKER_00…) por solape de tiempos. El
#' JSON diarizado se guarda aparte con su sha256; el anterior queda en el
#' historial. Necesita `HF_TOKEN` (en `.env`).
#' @return id de la transcripción (invisible).
#' @export
diarizar_transcripcion <- function(con, transcripcion_id, json = NULL) {
    if (is.null(json) && !.hf_token()) stop("Falta HF_TOKEN en .env.")
    t <- DBI::dbGetQuery(con,
        paste0(
            "SELECT t.id, t.ruta_json, t.sha256_json, t.diarizada, ",
            "f.ruta_archivo
                               FROM transcripcion t JOIN fuente f ON f.id = ",
            "t.fuente_id WHERE t.id = ?"),
        params = list(transcripcion_id))
    if (nrow(t) != 1) stop("No existe la transcripción ", transcripcion_id)
    if (t$diarizada == 1) return(invisible(transcripcion_id))
    if (!file.exists(t$ruta_archivo) ||
        !file.exists(t$ruta_json)) stop("Falta el audio o el JSON de ",
        transcripcion_id)
    sal <- sub("\\.json$", ".voces.json", t$ruta_json)
    # json: voces ya separadas (nube); si no, pyannote en local
    st <- if (!is.null(json)) as.integer(!file.copy(json, sal,
        overwrite = TRUE)) else
        system2(.venv_bin("python"),
            c("-I", shQuote(file.path(.raiz(), "procesos", "20_transcribir",
                "diarizar.py")),
            shQuote(t$ruta_archivo), shQuote(t$ruta_json), shQuote(sal)))
    if (st != 0 || !file.exists(sal)) stop("La diarización falló para ",
        transcripcion_id)
    sg <- jsonlite::fromJSON(sal, simplifyVector = FALSE)$segmentos
    h <- vapply(sg, function(s) s$hablante %||% NA_character_, "")
    .transaccion(con, {
        DBI::dbExecute(con,
            paste0("UPDATE transcripcion SET diarizada = 1, ruta_json = ?, ",
                "sha256_json = ? WHERE id = ?"),
            params = list(normalizePath(sal),
                digest::digest(file = sal, algo = "sha256"), transcripcion_id))
        DBI::dbExecute(con,
            paste0("UPDATE transcripcion_segmento SET hablante_local = ? ",
                "WHERE transcripcion_id = ? AND n = ?"),
            params = list(h, rep(transcripcion_id, length(sg)), seq_along(sg)))
        .historial(con, "transcripcion", transcripcion_id, "diarizada",
            list(json_anterior = t$ruta_json, sha256_anterior = t$sha256_json,
                voces = length(unique(stats::na.omit(h)))))
    })
    message(sprintf("Diarización %s: %d voces", transcripcion_id,
        length(unique(stats::na.omit(h)))))
    invisible(transcripcion_id)
}

#' Crear una declaración a partir de una transcripción
#'
#' El texto lo escribe o corrige quien escucha el original: la transcripción
#' solo sirve para localizar el momento. Nace con `origen_texto = 'whisper'`
#' y como candidata. Sin contexto guardado: el contexto se publica y aquí
#' sería texto de un modelo; la web enlaza al original en su segundo. No hay
#' verificación automática (no hay texto oficial con el que comparar): si
#' `verificar = TRUE` queda verificada a nombre de `verificador` (nivel 2).
#'
#' @param t_inicio,t_fin Segundos dentro del audio original.
#' @export
declaracion_desde_transcripcion <- function(con, transcripcion_id, texto,
    hablante_id, t_inicio, t_fin, temas = character(0), sobre = character(0),
    verificar = FALSE,
    verificador = usuario_actual()) {
    tr <- DBI::dbGetQuery(con,
        "SELECT fuente_id, duracion_s FROM transcripcion WHERE id = ?",
        params = list(transcripcion_id))
    if (nrow(tr) != 1) stop("No existe la transcripción ", transcripcion_id)
    texto <- trimws(texto)
    if (!nzchar(texto)) stop("El texto está vacío.")
    if (is.null(t_inicio) || is.null(t_fin) || is.na(t_inicio) ||
        is.na(t_fin) || t_fin <= t_inicio ||
        t_inicio < 0 || (!is.na(tr$duracion_s) && t_fin > tr$duracion_s + 1))
        stop(
            paste0("Marca de tiempo no válida: inicio y fin deben estar ",
                "dentro del audio."))
    id <- .transaccion(con, {
        id <- alta_declaracion(con, tr$fuente_id, hablante_id, texto,
            origen_texto = "whisper",
            t_inicio = t_inicio, t_fin = t_fin)
        DBI::dbExecute(con,
            "UPDATE declaracion SET comprobacion = ? WHERE id = ?",
            params = list("transcripción automática: escuchar el original", id))
        if (length(temas)) asignar_tema(con, id, temas)
        if (length(sobre)) asignar_sobre(con, id, sobre)
        id
    })
    if (verificar) verificar_declaracion(con, id, verificador)
    id
}
