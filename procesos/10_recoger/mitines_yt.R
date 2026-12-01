# =============================================================================
# mitines_yt.R  —  Descargador de YouTube a ritmo de reproducción: mítines de
#                  los canales oficiales de los partidos (excepción aprobada
#                  por el usuario el 2026-11-10, «con revisión y cuidado para
#                  no bloquear YouTube») y, detrás, el resto de la cola.
#
# Lo lanza la unidad realidad-mitines-yt (procesos/90_mantener/
# arrancar_systemd.sh); salida en data/registros/medios/mitines_yt.out.
#
#   - Canales: solo los oficiales de partido en estado «activo» (CANALES); se
#     descubren por su feed RSS público (youtube.com/feeds/videos.xml), cada
#     3 horas, con 10-20 s de pausa entre feeds.
#   - Mítines: vídeos desde la disolución (6-10-2026) cuyo título o
#     descripción indiquen mitin o acto de campaña (modelo/medios/mitin.csv,
#     mitin_regla(), regla:mitin-v1), al menos 12 h después de publicarse.
#   - Orden: 1) mítines de canales oficiales (por turnos: primero el partido
#     con menos archivados); 2) el resto de mítines en cola; 3) entrevistas y
#     debates; 4) ruedas de prensa; 5) lo demás de la cola «capturar»; 6) los
#     vídeos de prensa de mitines_yt.prensa.csv. La cola general
#     (procesar.R) también baja YouTube, como mucho MAX_YT vídeos por tanda.
#   - Ritmo: una descarga a la vez, solo audio y sin --limit-rate (el
#     servidor cierra las conexiones lentas); tras cada vídeo se espera lo
#     que dura su audio más 1-5 min al azar, de 8:00 a 24:00. Presupuesto
#     diario en HORAS de audio (12 h; 14 h tras 48 h sin avisos).
#     «Aviso» = fila «bloqueo» o marcador .yt_bloqueo: reinicia el escalado.
#     mitines_yt.tope es un techo manual de vídeos al día (0 = nada; se lee
#     en caliente).
#   - Errores: bloqueo real (Sign in to confirm, 429, 403/formato/extracción
#     ANTES de empezar a bajar) = pausa de 7 días; error DURANTE la descarga
#     = «fallo» del vídeo, se reintenta pasadas 24 h (se reanuda el .part),
#     pausa de 20-30 min y 3 seguidos bloquean; error no entendido =
#     «desconocido», pausa de 45-60 min y 2 seguidos bloquean. Se guarda el
#     final de la salida de yt-dlp. Cada descarga va a
#     mitines_yt.descargas.csv y el RESUMEN diario la suma.
#   - yt-dlp del .venv, sin cookies ni sesión; parámetros propios (más
#     reintentos y trozos de 1 MB que pieza_capturar()).
#   - Al primer síntoma de bloqueo llama a yt_pausa(bloquear = TRUE), que
#     crea data/medios/.yt_bloqueo, y no pide nada a YouTube hasta que pase
#     la pausa. Respeta el marcador también si lo puso otro proceso.
#   - Cada audio se archiva con sha256 como cualquier fuente (y copia en
#     Wayback). Registro: data/registros/medios/mitines_yt.log, con un
#     resumen al cambiar de día.
#
# Además, también con YouTube en pausa: notas de prensa de las webs de los
# partidos cada 6 h (partidos_notas(), R/partidos_web.R), agendas cada 3 h
# (agenda_partidos()) y directo.json cada 5 min (directo_exportar()).
#
# Parada: touch data/medios/mitines_yt.PARAR (se borra al arrancar de nuevo).
# Hasta la fecha `mitines_yt_fin` de modelo/calendario.csv (vacía = sin fin;
# releída en cada vuelta; con fecha, corre hasta el día anterior).
# Un solo proceso: si el PID de mitines_yt.pid sigue vivo y es este script,
# no se arranca otro.
# =============================================================================

source("procesos/_params.R")
devtools::load_all(ROOT, quiet = TRUE)

# audio y listados (fuente)
DM       <- file.path(DIR_RAW, "MEDIOS")
# estado y marcas (2026-11-24)
DE       <- file.path(DIR_DATA, "medios")
PARAR    <- file.path(DE, "mitines_yt.PARAR")
TOPE_F   <- file.path(DE, "mitines_yt.tope")
LOG      <- file.path(DIR_DATA, "registros", "medios", "mitines_yt.log")
ESTADO   <- file.path(DE, "mitines_yt.estado.csv")     # un intento por fila
LISTADOS <- file.path(DM, "listados", "mitines_yt")
CANALES  <- c("yt_pp", "yt_psoe", "yt_sumar", "yt_ucrvpumrjs0qy1xlzeu0ss1q",
    "yt_erc", "yt_junts", "yt_pnv", "yt_bildu", "yt_bng",
    "yt_ucugfrov7dosdlofaosu1uyq", "yt_uctk7s89rj9x9nv9eqcmu9lg",
    "yt_ucxwjku4g_17xqz97rcb6u5g",
    # ERC, Podemos y CC (2026-11-12); Ciudadanos y CUP (2026-11-15, usuario) #
    # solo los «activo» en canales.csv
    "yt_ucpqhmcz59xailbshv0hguuw", "yt_ucv7am5usjtjirvna6srchcq")
CAMPANA  <- "2026-10-06"
# minutos entre descargas (desde que acaba la anterior), al azar; sin
# --limit-rate (el servidor cierra las conexiones lentas, 2026-11-12): el 1×
# se logra esperando, tras cada vídeo, lo que dura su audio
ESPERA   <- c(1, 5)
# DASH/https antes que HLS (aguanta mejor lo lento)
FORMATO  <-
    "bestaudio[protocol=https][ext=webm]/bestaudio[protocol=https]/bestaudio"
ESPERA_FALLO <- c(20, 30)    # minutos tras un fallo de descarga del vídeo
ESPERA_DESC  <- c(45, 60)    # minutos tras un error no entendido
# un vídeo con «fallo» no se reintenta hasta pasadas estas horas
FALLO_H  <- 24
# una línea de texto para el monitor
REGIMEN  <- file.path(DE, "mitines_yt.regimen")
HORAS    <- c(8, 24)         # ventana de descarga (hora local)
# presupuesto diario en HORAS de audio, escalado sin avisos
NIVELES  <- data.frame(horas = c(0, 48), tope = c(12, 14))
INICIO_F <- file.path(DE, "mitines_yt.escala_inicio")
DESCARGAS <- file.path(DE, "mitines_yt.descargas.csv")
PIDF     <- file.path(DE, "mitines_yt.pid")
# fuera de mítines, no se piden piezas de más de 4 h
MAX_S    <- 4 * 3600
FEED_H   <- 3                # horas entre lecturas de los feeds
EDAD_H   <- 12               # horas mínimas desde la publicación
UA       <- "realidad-proyecto/0.1 (investigacion)"
REGLAS   <- file.path(DIR_MODELO, "medios", "mitin.csv")
# síntomas de bloqueo o de cambio en YouTube: se para al primero
BLOQUEO  <-
    paste0("confirm you.re not a bot|Sign in to confirm|HTTP Error 429|Too ",
        "Many Requests|HTTP Error 403|Requested format is not available|nsig|n ",
        "challenge|Unable to extract|blocked")
# errores propios del vídeo, que no son bloqueo
DEL_VIDEO <-
    paste0("Private video|Video unavailable|has been ",
        "removed|members-only|Join this channel|account associated with this ",
        "video has been terminated")
# visitas que da el feed RSS (0 = aún sin emitir); sin peticiones extra
VISTAS   <- file.path(DE, "mitines_yt.vistas.csv")
# horas de margen tras la hora prevista de un directo antes de reintentarlo
POST_H   <- 6
VIVO_RE  <- "(?i)(\\bdirecto\\b|\\ben\\s+vivo\\b|\U0001F534|\U0001F7E2)"
# un título «en directo» publicado hace menos y sin visitas conocidas puede ser
# un programado
RECIENTE_H <- 72
ESPERAR  <- "Premieres in|live event will begin|This live event|is_upcoming"

dir.create(LISTADOS, recursive = TRUE, showWarnings = FALSE)
if (file.exists(PARAR)) unlink(PARAR)
if (!file.exists(TOPE_F)) writeLines("50", TOPE_F)
if (!file.exists(INICIO_F))
    writeLines(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), INICIO_F)

anotar <- function(...)
    cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), paste0(...), "\n", file = LOG,
        append = TRUE)
# fecha de fin: `mitines_yt_fin` de modelo/calendario.csv; vacía, sin la clave
# o ilegible = sin fin (la recogida no se para por un error del calendario).
# Aquí y no con .calendario(), que no admite la fecha vacía (2026-11-30).
fin_fecha <- function() tryCatch({
    c <- utils::read.csv(file.path(DIR_MODELO, "calendario.csv"),
        colClasses = "character")
    f <- trimws(c$fecha[c$clave == "mitines_yt_fin"])
    if (length(f) != 1 || is.na(f) || !nzchar(f)) as.Date(NA) else as.Date(f)
}, error = function(e) as.Date(NA))
# referencia del escalado: el último aviso (fila «bloqueo», marcador
# .yt_bloqueo) o el inicio del régimen
ref_escala <- function() {
    t <- as.POSIXct(readLines(INICIO_F, warn = FALSE)[1])
    e <- if (file.exists(ESTADO))
        utils::read.csv(ESTADO, colClasses = "character") else NULL
    if (!is.null(e) && any(e$resultado == "bloqueo"))
        t <- max(t, as.POSIXct(max(e$cuando[e$resultado == "bloqueo"])))
    mk <- file.path(DE, ".yt_bloqueo")
    if (file.exists(mk)) t <- max(t, file.mtime(mk))
    t
}
nivel_auto <- function() {
    h <- max(0, as.numeric(difftime(Sys.time(), ref_escala(), units = "hours")))
    NIVELES$tope[max(which(NIVELES$horas <= h))] }
# techo manual de vídeos/día
tope <- function() {
    x <- suppressWarnings(as.integer(readLines(TOPE_F, warn = FALSE)[1]))
    if (is.na(x)) 50L else max(0L, min(x, 50L)) }
audio_hoy <- function() {
    d <- if (file.exists(DESCARGAS)) utils::read.csv(DESCARGAS) else NULL
    if (is.null(d) || !nrow(d)) return(0)
    sum(d$duracion_s[substr(d$cuando, 1, 10) == format(Sys.Date())],
        na.rm = TRUE) / 3600 }
escribir_regimen <- function()
    writeLines(sprintf(paste0("a ritmo de reproducción (1×: tras cada vídeo ",
        "se espera lo que dura), hasta %g h de audio al día (hoy %.1f h), de ",
        "%d a ",
        "%d h"), nivel_auto(), audio_hoy(), HORAS[1], HORAS[2]), REGIMEN)
en_ventana <- function() { h <- as.numeric(format(Sys.time(), "%H"))
    h >= HORAS[1] && h < HORAS[2] }

# una sola descarga a la vez: si el PID anotado en mitines_yt.pid sigue vivo y
# su orden es este script, no se arranca otro (se esperan 5 min a que acabe el
# viejo). 2026-11-30: antes, pgrep -f, que también veía un `less`, un `tail` o
# un editor con el script abierto.
otro <- function() {
    if (!file.exists(PIDF)) return(NA_integer_)
    p <- suppressWarnings(as.integer(readLines(PIDF, warn = FALSE)[1]))
    if (is.na(p) || p == Sys.getpid()) return(NA_integer_)
    cmd <- tryCatch(readBin(sprintf("/proc/%d/cmdline", p), "raw", 4096),
        error = function(e) raw(0), warning = function(w) raw(0))
    cmd[cmd == as.raw(0)] <- as.raw(32)
    if (grepl("mitines_yt[.]R", rawToChar(cmd))) p else NA_integer_
}
for (k in 1:10) { if (is.na(otro())) break
    if (k == 10)
        stop("Hay otro mitines_yt.R vivo (PID ", otro(),
            "): no se arranca un segundo.")
    Sys.sleep(30) }
writeLines(as.character(Sys.getpid()), PIDF)
estado <- function() if (file.exists(ESTADO))
    utils::read.csv(ESTADO, colClasses = "character") else
    data.frame(cuando = character(0), pieza = character(0),
        canal = character(0), resultado = character(0), detalle = character(0))
apuntar <- function(pieza, canal, resultado, detalle = "") {
    write.table(data.frame(cuando = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        pieza = pieza, canal = canal, resultado = resultado,
        detalle = substr(gsub("[\r\n,]+", " ", detalle), 1, 900)),
        ESTADO, sep = ",", row.names = FALSE, col.names = !file.exists(ESTADO),
        append = TRUE)
}
listo <- function() !file.exists(PARAR) && !yt_pausa()
bloquear <- function(motivo) {
    yt_pausa(bloquear = TRUE)
    anotar("BLOQUEO: ", motivo,
        paste0(" → yt_pausa(bloquear = TRUE), marcador .yt_bloqueo; no se ",
            "pide nada a YouTube hasta que pase la pausa (168 h)."))
}

resumen <- function(dia) {
    e <- estado()
    e <- e[substr(e$cuando, 1, 10) == dia, ]
    d <- if (file.exists(DESCARGAS)) utils::read.csv(DESCARGAS) else NULL
    if (!is.null(d)) d <- d[substr(d$cuando, 1, 10) == dia, ]
    audio <- if (!is.null(d) && nrow(d))
        sprintf(paste0(" · audio %.1f h · %.0f MB · %.0f s de descarga · ",
            "%.2f× tiempo real"), sum(d$duracion_s, na.rm = TRUE) / 3600,
            sum(d$bytes) / 1e6, sum(d$segundos),
            sum(d$duracion_s, na.rm = TRUE) /
            sum(d$segundos)) else ""
    anotar(sprintf(paste0("RESUMEN %s · techo %d vídeos (presupuesto %g h) · ",
        "intentos %d · archivados %d · descartados %d · esperan %d · bloqueos ",
        "%d%s · por canal: %s"),
        dia, tope(), nivel_auto(), sum(e$resultado == "intento"),
        sum(e$resultado == "ok"), sum(e$resultado == "descartado"),
        sum(e$resultado == "espera"), sum(e$resultado == "bloqueo"), audio,
        if (nrow(e))
        paste(names(table(e$canal[e$resultado == "ok"])),
            table(e$canal[e$resultado == "ok"]), sep = "=",
            collapse = " ") else "-"))
}

canales_activos <- function(con) DBI::dbGetQuery(con, sprintf(
    paste0("SELECT id, url_feed FROM canal WHERE id IN (%s) AND estado = ",
        "'activo' AND plataforma = 'youtube' AND propio = 1"),
    .lista_sql(CANALES)))

# Feeds públicos de los canales activos; sin reintentos (un 429 es bloqueo).
leer_feeds <- function(con) {
    cs <- canales_activos(con)
    claves <- medios_claves(con,
        alias = file.path(DIR_MODELO, "medios", "alias.csv"))
    reglas <- utils::read.csv(file.path(DIR_MODELO, "medios", "tipo_pieza.csv"),
        colClasses = "character", encoding = "UTF-8")
    nuevas <- 0L
    for (i in seq_len(nrow(cs))) {
        if (!listo()) return(invisible(FALSE))
        r <- tryCatch(httr2::request(cs$url_feed[i]) |>
            httr2::req_user_agent(UA) |> httr2::req_timeout(60) |>
            httr2::req_error(is_error = function(r) FALSE) |>
            httr2::req_perform(),
            error = function(e) e)
        if (inherits(r, "error")) {
            anotar("feed ", cs$id[i], ": ", conditionMessage(r))
            next }
        st <- httr2::resp_status(r)
        if (st %in% c(429, 403)) {
            bloquear(sprintf("feed %s HTTP %d", cs$id[i], st))
            return(invisible(FALSE)) }
        if (st != 200) { anotar("feed ", cs$id[i], ": HTTP ", st)
            next }
        ruta <- file.path(LISTADOS,
            sprintf("%s_%s.xml", cs$id[i], format(Sys.time(), "%Y%m%dT%H%M%S")))
        writeBin(httr2::resp_body_raw(r), ruta)
        write.table(data.frame(archivo = basename(ruta),
            sha256 = digest::digest(file = ruta, algo = "sha256"),
            leido_en = .ahora()),
            file.path(LISTADOS, "manifiesto_sha256.csv"), sep = ",",
            row.names = FALSE,
            col.names = !file.exists(file.path(LISTADOS,
                "manifiesto_sha256.csv")), append = TRUE)
        x <- xml2::read_xml(ruta)
        xml2::xml_ns_strip(x)
        en <- xml2::xml_find_all(x, "//entry")
        if (length(en)) {
            # visitas del feed: un directo programado aún no emitido tiene views
            # = 0 (no cuesta ninguna petición)
            vv <-
                suppressWarnings(as.numeric(xml2::xml_attr(xml2::xml_find_first(en, ".//*[local-name()='statistics']"), "views")))
            write.table(data.frame(url = xml2::xml_attr(xml2::xml_find_first(en,
                "./link[@rel='alternate']"), "href"), views = vv,
                leido_en = format(Sys.time(), "%Y-%m-%d %H:%M:%S")), VISTAS,
                sep = ",", row.names = FALSE,
                col.names = !file.exists(VISTAS), append = TRUE)
            txt <- function(xp) {
                v <- xml2::xml_text(xml2::xml_find_first(en, xp))
                ifelse(is.na(v), NA_character_, trimws(v)) }
            it <- data.frame(url = xml2::xml_attr(xml2::xml_find_first(en,
                "./link[@rel='alternate']"), "href"),
                url_media = NA_character_, titulo = txt("./title"),
                descripcion = txt(".//*[local-name()='group']/*[local-name()='description']"),
                publicado_en = .iso_utc(txt("./published")),
                duracion_s = NA_integer_)
            nuevas <- nuevas +
                .guardar_piezas(con, cs$id[i], it, claves, reglas)$nuevas
        }
        Sys.sleep(stats::runif(1, 10, 20))
    }
    anotar(sprintf("feeds leídos: %d canales, %d piezas nuevas", nrow(cs),
        nuevas))
    invisible(TRUE)
}

# hora prevista de un acto anunciado en la descripción («Viernes, 13 de
# noviembre – 20:00 h»), hora de Madrid; NA si no se lee
.MESES <- c("enero","febrero","marzo","abril","mayo","junio","julio","agosto",
    "septiembre","octubre","noviembre","diciembre")
desc_inicio <- function(desc, pub) {
    out <- rep(as.POSIXct(NA_character_, tz = "Europe/Madrid"), length(desc))
    for (i in seq_along(desc)) {
        d <- desc[i]
        if (is.na(d)) next
        m <- regmatches(d,
            regexec(paste0("(?i)\\b(\\d{1,2})\\s+de\\s+(",
                paste(.MESES, collapse = "|"), ")\\b"), d, perl = TRUE))[[1]]
        if (length(m) < 3) next
        h <- regmatches(d,
            regexec("(?<![0-9])([01]?[0-9]|2[0-3])[:.]([0-5][0-9])\\s*h", d,
                perl = TRUE))[[1]]
        hh <- if (length(h) == 3)
            sprintf("%02d:%s", as.integer(h[2]), h[3]) else "23:59"
        t <- as.POSIXct(sprintf("%s-%02d-%02d %s", substr(pub[i], 1, 4),
            match(tolower(m[3]), .MESES), as.integer(m[2]), hh),
            tz = "Europe/Madrid")
        if (!is.na(t) && t >=
                as.POSIXct(pub[i], format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC") -
                86400) out[i] <- t
    }
    out
}

# instante previsto de lo que dio ESPERAR («will begin in N hours»; sin dato, 24
# h): última anotación por pieza
espera_inicio <- function(e) {
    w <- e[e$resultado == "espera", ]
    if (!nrow(w))
        return(data.frame(pieza = character(0),
            inicio = as.POSIXct(character(0))))
    h <- vapply(w$detalle, function(z) { x <- .directo_horas(z)
        if (is.na(x)) 24 else x }, 0, USE.NAMES = FALSE)
    o <- data.frame(pieza = w$pieza, inicio = as.POSIXct(w$cuando) + h * 3600)
    o[!duplicated(o$pieza, fromLast = TRUE), ]
}

# Mítines candidatos, por turnos entre partidos (el que menos tiene archivados
# primero)
candidato <- function(con) {
    cs <- canales_activos(con)$id
    if (!length(cs)) return(NULL)
    p <- DBI::dbGetQuery(con, sprintf(
        "SELECT id, canal_id, url, titulo, descripcion, publicado_en FROM pieza
         WHERE canal_id IN (%s) AND estado IN ('pendiente', 'capturar') AND url LIKE '%%youtube.com/%%'
           AND publicado_en >= ? AND publicado_en <= strftime('%%Y-%%m-%%dT%%H:%%M:%%SZ', 'now', ?)",
        .lista_sql(cs)), params = list(CAMPANA, sprintf("-%d hours", EDAD_H)))
    if (!nrow(p)) return(NULL)
    p <- p[mitin_regla(p$titulo, p$descripcion, REGLAS)$es, ]
    e <- estado()
    # lo que dio ESPERAR no se reintenta hasta POST_H horas después de su hora
    # prevista (ya emitido y convertido en vídeo)
    ei <- espera_inicio(e)
    p <- p[!p$id %in%
        ei$pieza[as.numeric(difftime(Sys.time(), ei$inicio, units = "hours")) <
            POST_H], ]
    # programados a futuro, sin pedir nada: (a) la descripción anuncia una fecha
    # aún no pasada (+POST_H);
    # (b) título «en directo», visitas 0 en el último feed, o sin dato y
    # publicado hace menos de RECIENTE_H
    p <- sin_fallos(p)
    if (!nrow(p)) return(NULL)
    p$ini <- desc_inicio(p$descripcion, p$publicado_en)
    viv <- grepl(VIVO_RE, p$titulo, perl = TRUE)
    vi <- if (file.exists(VISTAS)) {
        v <- utils::read.csv(VISTAS,
            colClasses = c("character", "numeric", "character"))
        v <- v[order(v$leido_en), ]
        v[!duplicated(v$url, fromLast = TRUE), ] } else NULL
    vis <- if (is.null(vi))
        rep(NA_real_, nrow(p)) else vi$views[match(p$url, vi$url)]
    edad <- as.numeric(difftime(Sys.time(),
        as.POSIXct(p$publicado_en, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        units = "hours"))
    futuro <- viv & !is.na(p$ini) &
        as.numeric(difftime(Sys.time(), p$ini, units = "hours")) < POST_H
    sinemitir <- viv &
        ((!is.na(vis) & vis == 0) | (is.na(vis) & edad < RECIENTE_H))
    p <- p[!(futuro | sinemitir), ]
    if (!nrow(p)) return(NULL)
    hechos <- DBI::dbGetQuery(con, sprintf("SELECT canal_id, count(*) n FROM pieza WHERE canal_id IN (%s) AND estado = 'capturada'
                                            AND tipo_pieza = 'mitin' AND publicado_en >= ? GROUP BY canal_id", .lista_sql(cs)),
        params = list(CAMPANA))
    p$n <- hechos$n[match(p$canal_id, hechos$canal_id)]
    p$n[is.na(p$n)] <- 0L
    p$nivel <- 1L
    p <- p[order(p$n, -xtfrm(p$publicado_en)), ]
    if (nrow(p)) return(p[1, ])
    NULL
}

# Resto de la cola «capturar» de YouTube (ya tipada por reglas), por prioridad:
# 2 mítines, 3 entrevistas y debates,
# 4 ruedas de prensa, 5 lo demás; dentro de cada nivel, lo más reciente primero.
# Mismos filtros de directos y esperas.
candidato_cola <- function(con) {
    p <- DBI::dbGetQuery(con, "SELECT p.id, p.canal_id, p.url, p.titulo, p.descripcion, p.publicado_en, p.tipo_pieza, p.duracion_s
         FROM pieza p JOIN canal c ON c.id = p.canal_id
         WHERE p.estado = 'capturar' AND p.url LIKE '%youtube.com/%' AND p.url_media IS NULL
           AND c.estado = 'activo' AND c.plataforma = 'youtube'
           AND (p.duracion_s IS NULL OR p.duracion_s <= ?) AND p.publicado_en <= strftime('%Y-%m-%dT%H:%M:%SZ', 'now', ?)",
        params = list(MAX_S, sprintf("-%d hours", EDAD_H)))
    if (!nrow(p)) return(NULL)
    e <- estado()
    ei <- espera_inicio(e)
    p <- p[!p$id %in%
        ei$pieza[as.numeric(difftime(Sys.time(), ei$inicio, units = "hours")) <
            POST_H], ]
    p <- sin_fallos(p)
    if (!nrow(p)) return(NULL)
    viv <- grepl(VIVO_RE, p$titulo, perl = TRUE)
    vi <- if (file.exists(VISTAS)) {
        v <- utils::read.csv(VISTAS,
            colClasses = c("character", "numeric", "character"))
        v <- v[order(v$leido_en), ]
        v[!duplicated(v$url, fromLast = TRUE), ] } else NULL
    vis <- if (is.null(vi))
        rep(NA_real_, nrow(p)) else vi$views[match(p$url, vi$url)]
    edad <- as.numeric(difftime(Sys.time(),
        as.POSIXct(p$publicado_en, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        units = "hours"))
    p <- p[!(viv &
        ((!is.na(vis) & vis == 0) | (is.na(vis) & edad < RECIENTE_H))), ]
    if (!nrow(p)) return(NULL)
    p$nivel <- ifelse(p$tipo_pieza == "mitin", 2L,
        ifelse(p$tipo_pieza %in% c("entrevista", "debate"), 3L,
            ifelse(p$tipo_pieza == "rueda_prensa", 4L, 5L)))
    p <- p[order(p$nivel, -xtfrm(p$publicado_en)), ]
    p[1, ]
}

# Nivel 6 (el último): vídeos de prensa que VERDAD propone transcribir para
# corroborar enlaces (2026-11-12, aprobado por el usuario).
# Lista en mitines_yt.prensa.csv (hasta 3 vídeos por persona, de las 50 con
# menos enlaces corroborados; orden = rango de la ficha más vacía).
# Piezas ya existentes en la base (estado pendiente o capturar); mismos filtros
# de directos, esperas, duración y ritmo que el resto.
candidato_prensa <- function(con) {
    f <- file.path(DE, "mitines_yt.prensa.csv")
    if (!file.exists(f)) return(NULL)
    l <- utils::read.csv(f, colClasses = "character")
    l$rango <- as.integer(l$rango)
    p <- DBI::dbGetQuery(con, sprintf("SELECT p.id, p.canal_id, p.url, p.titulo, p.descripcion, p.publicado_en, p.tipo_pieza, p.duracion_s
         FROM pieza p JOIN canal c ON c.id = p.canal_id
         WHERE p.id IN (%s) AND p.estado IN ('pendiente', 'capturar') AND p.url LIKE '%%youtube.com/%%' AND p.url_media IS NULL
           AND c.estado = 'activo' AND c.plataforma = 'youtube'
           AND (p.duracion_s IS NULL OR p.duracion_s <= ?) AND p.publicado_en <= strftime('%%Y-%%m-%%dT%%H:%%M:%%SZ', 'now', ?)",
        .lista_sql(l$pieza)),
        params = list(MAX_S, sprintf("-%d hours", EDAD_H)))
    if (!nrow(p)) return(NULL)
    e <- estado()
    ei <- espera_inicio(e)
    p <- p[!p$id %in%
        ei$pieza[as.numeric(difftime(Sys.time(), ei$inicio, units = "hours")) <
            POST_H], ]
    p <- p[!grepl(VIVO_RE, p$titulo, perl = TRUE), ]
    p <- sin_fallos(p)
    if (!nrow(p)) return(NULL)
    p$nivel <- 6L
    p <- p[order(l$rango[match(p$id, l$pieza)], -xtfrm(p$publicado_en)), ]
    p[1, ]
}

# Descarte con autoría de regla (no a nombre del usuario)
descartar <- function(con, id, motivo) .transaccion(con, {
    DBI::dbExecute(con,
        paste0("UPDATE pieza SET estado = 'descartada', revisado_por = ",
            "'regla:mitin-v1', revisado_en = ? WHERE id = ?"),
        params = list(.ahora(), id))
    .historial(con, "pieza", id, "descartada",
        list(motivo = paste("mitines_yt:", motivo)))
})

# FINAL de la salida de yt-dlp: líneas ERROR/WARNING y los últimos 600
# caracteres (el principio solo trae «Downloading…»)
final_salida <- function(txt) {
    l <- strsplit(txt, " | ", fixed = TRUE)[[1]]
    e <- l[grepl("ERROR|WARNING", l)]
    paste(c(utils::tail(e, 4),
        paste0("…", substr(txt, max(1, nchar(txt) - 599), nchar(txt)))),
        collapse = " || ")
}
# bloqueo de verdad: la página o la API piden confirmar, o limitan
REAL <-
    paste0("confirm you.re not a bot|Sign in to confirm|HTTP Error 429|Too ",
        "Many Requests")
# ¿hay que parar tras la última fila? 2 «desconocido» seguidos, o 3
# «fallo»/«desconocido» seguidos
parar_por_racha <- function() {
    e <- estado()
    r <- e$resultado[!e$resultado %in% c("intento")]
    if (!length(r)) return(FALSE)
    a <- rev(r)
    k2 <- length(a) >= 2 && all(a[1:2] == "desconocido")
    k3 <- length(a) >= 3 && all(a[1:3] %in% c("fallo", "desconocido"))
    k2 || k3
}
# quita de los candidatos lo que dio «fallo» hace menos de FALLO_H horas
sin_fallos <- function(p) {
    e <- estado()
    f <- e[e$resultado == "fallo" &
        as.numeric(difftime(Sys.time(), as.POSIXct(e$cuando),
            units = "hours")) <
        FALLO_H, ]
    p[!p$id %in% f$pieza, , drop = FALSE]
}

# Descarga y archivo: solo audio y sin cookies, como pieza_capturar(), pero con
# parámetros propios (más reintentos, trozos de 1 MB) y un filtro que no hace
# peticiones de más: ni directos ni, en el nivel 1, piezas de menos de 8
# minutos (clips).
capturar <- function(con, p) {
    d <- file.path(DM, p$canal_id)
    dir.create(d, showWarnings = FALSE, recursive = TRUE)
    t0 <- Sys.time()
    out <- suppressWarnings(system2(.venv_bin("yt-dlp"), c(
        "-f", shQuote(FORMATO), "--no-playlist", "--no-progress",
        "--http-chunk-size", "1M", "--continue", "--retries", "10",
        "--fragment-retries", "10",
        "--retry-sleep", "http:exp=5:120", "--retry-sleep",
        "fragment:exp=5:120", "--extractor-retries", "1",
        "--write-info-json", "--write-subs", "--sub-langs",
        shQuote("es.*,ca.*,gl.*,eu.*"), "--match-filter",
        shQuote(if (p$nivel == 1L)
            paste0("duration >= 480 & live_status != is_live & live_status != ",
                "is_upcoming & live_status != post_live") else "live_status != is_live & live_status != is_upcoming & live_status != post_live"),
        "-o", shQuote(file.path(d, paste0(p$id, ".%(ext)s"))), shQuote(p$url)),
        stdout = TRUE, stderr = TRUE))
    st <- attr(out, "status")
    txt <- paste(out, collapse = " | ")
    audio <- list.files(d, paste0("^", p$id, "\\.(webm|m4a|mp4|opus|mp3|ogg)$"),
        full.names = TRUE)[1]
    if (!is.null(st) && st != 0) {
        if (grepl(DEL_VIDEO, txt)) {
            descartar(con, p$id,
                paste("el vídeo no está disponible:", substr(txt, 1, 200)))
            return(list(resultado = "descartado", detalle = txt))
        }
        # la hora prevista va al final
        if (grepl(ESPERAR, txt))
            return(list(resultado = "espera",
                detalle = sub("^.*(ERROR:)", "\\1", txt)))
        fin <- final_salida(txt)
        if (grepl(REAL, txt)) return(list(resultado = "bloqueo", detalle = fin))
        bajando <- grepl("\\[download\\] (Destination|Resuming)", txt) ||
            file.exists(file.path(d, paste0(p$id, ".webm.part")))
        # error tras empezar a bajar (403 de un trozo, corte, tiempo agotado):
        # fallo de ese vídeo, no bloqueo global
        if (bajando) return(list(resultado = "fallo", detalle = fin))
        # 403 o extracción antes de bajar: la página o la API
        if (grepl(BLOQUEO, txt))
            return(list(resultado = "bloqueo", detalle = fin))
        return(list(resultado = "desconocido", detalle = fin))
    }
    if (is.na(audio) || !file.exists(audio)) {
        if (grepl("does not pass filter", txt) && p$nivel > 1L)
            return(list(resultado = "espera",
                detalle = "en directo (filtro !is_live); se reintenta más tarde"))
        if (grepl("does not pass filter", txt)) {
            # regla general (2026-11-15, usuario; asistente:claude): yt-dlp no
            # dice cuál de las condiciones falló (menos de 8 min,
            # directo, estreno o directo recién acabado, que aún no tiene
            # audio). Un directo o un estreno de un acto no es un clip:
            # se reintenta dos veces (24 h entre intentos) antes de descartar.
            # Vale para todos los partidos.
            pr <- estado()
            prev <- sum(pr$pieza == p$id & pr$resultado == "espera" &
                grepl("^filtro", pr$detalle))
            if (prev < 2L)
                return(list(resultado = "espera",
                    detalle = sprintf(paste0("filtro (posible directo, ",
                        "estreno o ",
                        "posdirecto): se reintenta, intento %d de 2"), prev +
                        1L)))
            descartar(con, p$id,
                "dura menos de 8 minutos o está en directo (tras 2 reintentos)")
            return(list(resultado = "descartado",
                detalle = paste0("filtro: menos de 8 min o en directo (tras 2 ",
                    "reintentos)")))
        }
        return(list(resultado = "desconocido",
            detalle = paste("sin audio tras yt-dlp:", final_salida(txt))))
    }
    info <- jsonlite::fromJSON(file.path(d, paste0(p$id, ".info.json")))
    fecha <- if (!is.null(info$timestamp))
        format(as.POSIXct(info$timestamp, origin = "1970-01-01", tz = "UTC"),
            "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    else p$publicado_en
    pc <- DBI::dbGetQuery(con,
        paste0("SELECT c.ente_id, c.origen_id FROM pieza p JOIN canal c ON ",
            "c.id = p.canal_id WHERE p.id = ?"), params = list(p$id))
    seg <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    # el resto: archivado diferido (wayback_pendientes)
    wb <- if (p$nivel == 1L) .wayback_guardar(p$url) else NA_character_
    regla <- if (p$nivel == 1L)
        mitin_regla(p$titulo, p$descripcion, REGLAS)$regla else NA_character_
    nota <- if (p$nivel == 1L)
        paste0(paste0("Archivada la pista de audio original (sin vídeo); ",
            "metadatos en .info.json. "),
            paste0("Excepción de mítines de YouTube ",
                "(procesos/10_recoger/mitines_yt.R, regla:mitin-v1, "), regla,
            ").")
    else paste0("Archivada la pista de audio original (sin vídeo); metadatos ",
        "en .info.json. Descargador único de YouTube a ritmo de reproducción ",
        "(procesos/10_recoger/mitines_yt.R).")
    write.table(data.frame(cuando = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        pieza = p$id, canal = p$canal_id, nivel = p$nivel,
        tipo = p$tipo_pieza %||% NA_character_,
        duracion_s = round(info$duration %||% NA_real_),
        bytes = file.size(audio), segundos = round(seg),
        x_tiempo_real = round((info$duration %||% NA_real_) / seg, 2),
        kB_s = round(file.size(audio) / 1024 / seg, 1)),
        DESCARGAS, sep = ",", row.names = FALSE,
        col.names = !file.exists(DESCARGAS), append = TRUE)
    .transaccion(con, {
        f <- alta_fuente(con, "video", p$url, paste0("canal:", p$canal_id),
            titulo = p$titulo, medio_id = pc$ente_id, fecha_publicacion = fecha,
            fecha_captura = .ahora(),
            sha256 = digest::digest(file = audio, algo = "sha256"),
            ruta_archivo = normalizePath(audio), url_wayback = wb, notas = nota,
            origen_id = pc$origen_id)
        DBI::dbExecute(con, "UPDATE pieza SET estado = 'capturada', fuente_id = ?, publicado_en = COALESCE(publicado_en, ?),
                             tipo_pieza = COALESCE(tipo_pieza, ?), regla_tipo = COALESCE(regla_tipo, ?),
                             revisado_por = COALESCE(revisado_por, ?), revisado_en = COALESCE(revisado_en, ?)
                             WHERE id = ?", params = list(f, fecha, if (p$nivel == 1L) "mitin" else NA_character_, if (p$nivel == 1L) "mitin_yt" else NA_character_,
                                 if (p$nivel == 1L)
                                 "regla:mitin-v1" else NA_character_,
                                 if (p$nivel == 1L)
                                 .ahora() else NA_character_, p$id))
        .historial(con, "pieza", p$id, "capturada",
            list(fuente_id = f, wayback = wb, via = "mitines_yt",
                origen = if (p$nivel == 6L)
                "propuesta VERDAD: corroborar prensa"))
    })
    list(resultado = "ok",
        detalle = sprintf(paste0("%s · nivel %d · %.0f min · %.1f MB · %.0f s ",
            "· %.2f× tiempo real · %.1f kB/s"), basename(audio), p$nivel,
            (info$duration %||% NA) / 60, file.size(audio) / 1e6, seg,
            (info$duration %||% NA) / seg, file.size(audio) / 1024 / seg))
}

# --- bucle -------------------------------------------------------------------
con <- db_conectar(DB_SQLITE)
anotar("--- arranque (PID ", Sys.getpid(), ") · presupuesto ", nivel_auto(),
    " h de audio/día (escalado desde ", format(ref_escala(), "%d-%m %H:%M"),
    ": 12 → 14 h; techo manual ", tope(),
    " vídeos) · sin límite de velocidad (espera = duración del audio)  · ",
    HORAS[1], "–", HORAS[2], " h · canales activos: ",
    paste(canales_activos(con)$id, collapse = ", "), if (yt_pausa())
    paste0(" · YouTube en pausa (marcador del ",
        format(file.mtime(file.path(DE, ".yt_bloqueo")), "%d-%m %H:%M"),
        "): se espera a que pase, hasta el ",
        format(file.mtime(file.path(DE, ".yt_bloqueo")) + 168 * 3600,
            "%d-%m %H:%M")) else "")
ultimo_feed <- as.POSIXct("2000-01-01")
ultimo_texto <- as.POSIXct("2000-01-01")
ultimo_directo <- as.POSIXct("2000-01-01")
ultima_agenda <- as.POSIXct("2000-01-01")
dia <- format(Sys.Date())
aviso_pausa <- as.POSIXct("2000-01-01")
espera_min <- stats::runif(1, ESPERA[1], ESPERA[2])
# tras reiniciar: si lo último fue un vídeo archivado, se sigue esperando su
# duración
{ d <- if (file.exists(DESCARGAS)) utils::read.csv(DESCARGAS) else NULL
    e0 <- estado()
    if (!is.null(d) && nrow(d) && nrow(e0) && tail(e0$resultado, 1) == "ok" &&
            tail(e0$pieza, 1) == tail(d$pieza, 1) &&
            !is.na(tail(d$duracion_s, 1)))
        espera_min <- tail(d$duracion_s, 1) / 60 +
        stats::runif(1, ESPERA[1], ESPERA[2]) }
repeat {
    if (file.exists(PARAR)) { anotar("parada por ", basename(PARAR))
        break }
    fin <- fin_fecha()
    if (!is.na(fin) && Sys.Date() >= fin) {
        anotar("fecha mitines_yt_fin (", format(fin), ") alcanzada: se termina")
        break }
    if (format(Sys.Date()) != dia) { resumen(dia)
        dia <- format(Sys.Date()) }
    escribir_regimen()
    # notas de las webs de los partidos (texto, sin YouTube ni GPU): cada 6
    # horas, también con YouTube en pausa
    if (difftime(Sys.time(), ultimo_texto, units = "hours") >= 6) {
        r <- tryCatch(partidos_notas(con,
            webs = file.path(DIR_MODELO, "partidos", "webs.csv"),
            reglas = REGLAS,
            dir = file.path(DIR_RAW, "PARTIDOS")), error = function(e) e)
        if (inherits(r, "error"))
            anotar("webs de partidos: ", conditionMessage(r))
        else anotar("webs de partidos: ",
            paste(sprintf("%s=%d%s", r$web, r$nuevas,
                ifelse(is.na(r$error), "", paste0(" (", r$error, ")"))),
                collapse = " "))
        ultimo_texto <- Sys.time()
    }
    # agendas oficiales de los partidos (PP, PNV): actos previstos ->
    # web/datos/hechos/agenda.json (regla:agenda-v1, R/agenda_partidos.R).
    # Cada 3 horas, solo texto, con robots.txt y pausa; no toca YouTube. También
    # con YouTube en pausa.
    if (difftime(Sys.time(), ultima_agenda, units = "hours") >= 3) {
        r <- tryCatch(agenda_partidos(agendas = file.path(DIR_MODELO,
            "partidos", "agendas.csv"),
            dir_raw = file.path(DIR_RAW, "PARTIDOS", "agenda")),
            error = function(e) e)
        if (inherits(r, "error"))
            anotar("agenda de partidos: ",
                conditionMessage(r)) else anotar("agenda de partidos: ",
                    length(r$eventos), " actos")
        ultima_agenda <- Sys.time()
    }
    # directos de los partidos (web/datos/hechos/directo.json; regla:directo-v1,
    # R/directo.R): cada 5 minutos,
    # solo lee la base y este log; no hace ninguna petición (ni a YouTube ni a
    # otro sitio). También con YouTube en pausa.
    if (difftime(Sys.time(), ultimo_directo, units = "mins") >= 5) {
        r <- tryCatch(directo_exportar(con), error = function(e) e)
        if (inherits(r, "error")) anotar("directo.json: ", conditionMessage(r))
        ultimo_directo <- Sys.time()
    }
    if (yt_pausa()) {
        if (difftime(Sys.time(), aviso_pausa, units = "hours") > 6) {
            anotar(paste0("YouTube en pausa (marcador .yt_bloqueo): no se ",
                "pide nada; se mira cada 10 minutos."))
            aviso_pausa <- Sys.time()
        }
        Sys.sleep(600)
        next
    }
    tryCatch({
        if (difftime(Sys.time(), ultimo_feed, units = "hours") >= FEED_H) {
            leer_feeds(con)
            ultimo_feed <- Sys.time() }
        e <- estado()
        # cuenta cada intento (también si acaba en error de R): el tope y la
        # espera no se saltan nunca
        int <- e[e$resultado == "intento", ]
        hoy <- int[substr(int$cuando, 1, 10) == format(Sys.Date()), ]
        ultimo <- if (nrow(int))
            max(as.POSIXct(int$cuando)) else as.POSIXct("2000-01-01")
        # la pausa cuenta desde que acaba la última descarga
        if (nrow(e)) ultimo <- max(ultimo, as.POSIXct(max(e$cuando)))
        if (listo() && en_ventana() && nrow(hoy) < tope() && audio_hoy() <
                nivel_auto() && difftime(Sys.time(), ultimo, units = "mins") >=
                espera_min) {
            p <- candidato(con)
            if (is.null(p)) p <- candidato_cola(con)
            if (is.null(p)) p <- candidato_prensa(con)
            if (!is.null(p)) {
                apuntar(p$id, p$canal_id, "intento")
                anotar("descarga ", p$id, " (", p$canal_id, ", nivel ", p$nivel,
                    if (!is.na(p$tipo_pieza %||% NA))
                    paste0(", ", p$tipo_pieza) else "", ", intento ",
                    nrow(hoy) + 1, ", audio hoy ",
                    sprintf("%.1f/%g h", audio_hoy(), nivel_auto()), ") ",
                    p$url, " · ", substr(p$titulo, 1, 100))
                r <- capturar(con, p)
                apuntar(p$id, p$canal_id, r$resultado, r$detalle)
                anotar("  → ", r$resultado, ": ", substr(r$detalle, 1, 900))
                if (r$resultado == "bloqueo")
                    bloquear(substr(r$detalle, 1, 300))
                else if (r$resultado %in% c("fallo", "desconocido") &&
                        parar_por_racha())
                    bloquear(paste("racha de fallos:",
                        substr(r$detalle, 1, 300)))
                espera_min <- switch(r$resultado,
                    fallo = stats::runif(1, ESPERA_FALLO[1], ESPERA_FALLO[2]),
                    desconocido = stats::runif(1, ESPERA_DESC[1],
                        ESPERA_DESC[2]),
                    # ritmo de reproducción: se espera lo que dura el audio
                    { dd <- if (r$resultado == "ok" && file.exists(DESCARGAS))
                        utils::read.csv(DESCARGAS) else NULL
                        (if (!is.null(dd) && nrow(dd) &&
                                !is.na(tail(dd$duracion_s, 1)))
                            tail(dd$duracion_s, 1) / 60 else 0) +
                            stats::runif(1, ESPERA[1], ESPERA[2]) })
                escribir_regimen()
            }
        }
    }, error = function(e) anotar("error: ", conditionMessage(e)))
    Sys.sleep(60)
}
DBI::dbDisconnect(con)
