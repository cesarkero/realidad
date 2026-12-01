# =============================================================================
# emisores_leer.R — Mítines y directos anunciados por las cuentas oficiales
# en Telegram y Bluesky (regla:emisor-mitin-v1)
# =============================================================================

#' Mítines y directos anunciados por las cuentas oficiales (Telegram y
#' Bluesky)
#'
#' Lee los mensajes públicos de Telegram (vista `t.me/s/<canal>`) y Bluesky
#' (API pública sin credenciales) de las cuentas de
#' `modelo/medios/emisores_mitin.csv` con `lectura = posible` y detecta los
#' mítines o directos anunciados (regla:emisor-mitin-v1; sin verificar). Solo
#' metadatos (texto, fecha y enlaces), una pasada cada 3 h, sin vídeo ni
#' audio.
#' User-Agent del proyecto, pausa de 3,5 s, parada al primer 403/429 con el
#' marcador `fuentes/EMISORES/.bloqueo` (6 h). Archiva cada respuesta con su
#' sha256 en `fuentes/EMISORES/<red>/<fecha>/` y acumula los mensajes en
#' `fuentes/EMISORES/mensajes.csv`. Salida: `web/datos/hechos/emisores.json`
#' (y en `web/_site`, si existe). Lo lanza `emisores_bucle.sh`.
#' @param sin_red solo rehace `emisores.json` con lo acumulado
#' @param ahora momento de la pasada (para pruebas)
#' @param telegram,bluesky direcciones de las dos fuentes
#' @param pausa segundos tras cada cuenta
#' @param salidas carpetas de `emisores.json`
#' @return número de actos detectados, invisible
#' @export
emisores_leer <- function(
        sin_red = FALSE, ahora = Sys.time(), telegram = "https://t.me/s/",
        bluesky = "https://public.api.bsky.app/xrpc/", pausa = 3.5,
        salidas = file.path(.raiz(), c("web/datos/hechos",
                                       "web/_site/datos/hechos"))) {
    owd <- setwd(.raiz())
    on.exit(setwd(owd))
    raw <- "fuentes/EMISORES"
    dir.create(raw, showWarnings = FALSE, recursive = TRUE)
    ahora <- as.POSIXct(ahora, tz = "UTC")
    em <- .csv_leer("modelo/medios/emisores_mitin.csv")
    cuentas <- em[em$red %in% c("telegram", "bluesky") &
                      em$lectura == "posible", ]
    mf <- file.path(raw, "mensajes.csv")
    campos <- c("clave", "red", "cuenta", "partido", "tipo", "fecha", "texto",
                "url", "enlaces", "archivo", "sha256", "leido_en")
    hist <- .csv_leer(mf)
    if (is.null(hist)) {
        hist <- data.table::as.data.table(stats::setNames(
            rep(list(character(0)), length(campos)), campos
        ))
    }
    hist <- as.data.frame(hist)[campos]
    leidos <- nuevos <- errores <- 0L
    log <- character(0)
    n_cuentas <- nrow(cuentas)
    if (!sin_red) {
        b <- .em_bloqueado(raw, ahora)
        if (!is.null(b)) {
            message("pausa activa desde ", b, " ( 6 h): no se pide nada")
            n_cuentas <- 0L
        }
        for (k in seq_len(n_cuentas)) {
            if (!is.null(.em_bloqueado(raw, ahora))) {
                log <- c(log, "parada: bloqueo")
                break
            }
            red <- cuentas$red[k]
            ident <- cuentas$identificador[k]
            if (red == "telegram") {
                url <- paste0(telegram, ident)
                ext <- "html"
            } else {
                url <- paste0(bluesky, "app.bsky.feed.getAuthorFeed?actor=",
                              .quote_plus(ident),
                              "&limit=30&filter=posts_no_replies")
                ext <- "json"
            }
            ruta <- sprintf("%s/%s/%s/%s_%s.%s", raw, red,
                            format(ahora, "%Y%m%d", tz = "UTC"),
                            gsub("[^A-Za-z0-9_.-]", "_", ident),
                            format(ahora, "%H%M%S", tz = "UTC"), ext)
            x <- .em_pedir(url, ruta, raw)
            if (is.null(x$cuerpo)) {
                errores <- errores + 1L
                log <- c(log, sprintf("%s:%s %s", red, ident, x$msg))
            } else {
                ms <- tryCatch(
                    if (red == "telegram") .em_telegram(x$cuerpo) else
                        .em_bluesky(x$cuerpo),
                    error = function(e) {
                        errores <<- errores + 1L
                        log <<- c(log, sprintf("%s:%s no se entiende (%s)",
                                               red, ident,
                                               conditionMessage(e)))
                        list()
                    }
                )
                leidos <- leidos + length(ms)
                for (m in ms) {
                    clave <- paste0(red, "|", m$id)
                    j <- match(clave, hist$clave)
                    if (is.na(j)) {
                        nuevos <- nuevos + 1L
                        j <- nrow(hist) + 1L
                    }
                    hist[j, ] <- c(
                        clave, red, ident, cuentas$partido[k],
                        cuentas$tipo[k], m$fecha, gsub("\r", "", m$texto,
                                                       fixed = TRUE),
                        m$url, paste(m$enlaces, collapse = " "),
                        sub(paste0("^", raw, "/"), "", ruta), x$msg,
                        .em_iso(Sys.time())
                    )
                }
            }
            Sys.sleep(pausa)
        }
        o <- order(hist$fecha, method = "radix")
        .csv_escribir(hist[o, campos], mf)
    }
    ev <- .em_eventos(hist, ahora)
    emi <- list()
    for (k in which(em$tipo == "oficial del partido")) {
        p <- em$partido[k]
        emi[[p]] <- c(emi[[p]], list(list(red = em$red[k], url = em$url[k],
                                          lectura = em$lectura[k])))
    }
    ini <- vapply(ev, function(z) z$inicio, "")
    res <- list(generado = .em_iso(ahora), regla = "regla:emisor-mitin-v1",
                autor = "asistente:claude", verificado = FALSE,
                emisores = emi,
                eventos = ev[order(ini, method = "radix")])
    js <- .py_json(res)
    for (d in salidas[dir.exists(salidas)]) {
        tmp <- file.path(d, ".emisores.json.tmp")
        .escribir_lineas(js, tmp, eol = "")
        file.rename(tmp, file.path(d, "emisores.json"))
    }
    message(sprintf(paste("cuentas %d · mensajes leídos %d (nuevos %d) ·",
                          "acumulados %d · actos detectados %d · errores %d%s"),
                    n_cuentas, leidos, nuevos, nrow(hist), length(ev),
                    errores, if (length(log)) {
                        paste0(" · ", paste(log, collapse = "; "))
                    } else ""))
    invisible(length(ev))
}

.em_iso <- function(t) format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

# Fecha ISO 8601 con zona («+00:00», «Z» o ninguna = UTC) → POSIXct UTC
.em_fecha <- function(s) {
    s <- sub("Z$", "+00:00", s)
    tz <- regmatches(s, regexpr("[+-][0-9]{2}:[0-9]{2}$", s))
    base <- sub("[+-][0-9]{2}:[0-9]{2}$", "", s)
    t <- as.POSIXct(sub("\\.[0-9]+$", "", base), format = "%Y-%m-%dT%H:%M:%S",
                    tz = "UTC")
    if (length(tz)) {
        sg <- if (substr(tz, 1, 1) == "-") -1 else 1
        t <- t - sg * (as.integer(substr(tz, 2, 3)) * 3600 +
                           as.integer(substr(tz, 5, 6)) * 60)
    }
    t
}

.em_bloqueado <- function(raw, ahora) {
    f <- file.path(raw, ".bloqueo")
    if (!file.exists(f)) return(NULL)
    t <- tryCatch(.em_fecha(strsplit(readLines(f, 1, warn = FALSE),
                                     " ")[[1]][1]),
                  error = function(e) NA)
    if (length(t) && !is.na(t) && ahora < t + 6 * 3600) t else NULL
}

# Pide y archiva; 403/429 dejan el marcador de pausa. list(cuerpo, msg):
# sin cuerpo, msg es el error; con cuerpo, el sha256
.em_pedir <- function(url, ruta, raw) {
    r <- tryCatch(
        httr2::request(url) |>
            httr2::req_headers(`User-Agent` = .UA_PROYECTO, Accept = "*/*") |>
            httr2::req_timeout(30) |>
            httr2::req_error(is_error = function(resp) FALSE) |>
            httr2::req_perform(),
        error = function(e) e
    )
    if (inherits(r, "error")) return(list(msg = conditionMessage(r)))
    cod <- httr2::resp_status(r)
    if (cod %in% c(403L, 429L)) {
        cat(sprintf("%s HTTP %d %s\n", .em_iso(Sys.time()), cod, url),
            file = file.path(raw, ".bloqueo"))
        return(list(msg = sprintf("HTTP %d (marcador de pausa creado)", cod)))
    }
    if (cod != 200L) return(list(msg = sprintf("HTTP %d", cod)))
    cuerpo <- httr2::resp_body_raw(r)
    dir.create(dirname(ruta), showWarnings = FALSE, recursive = TRUE)
    writeBin(cuerpo, ruta)
    sha <- .sha256_raw(cuerpo)
    base <- dirname(dirname(ruta))
    mf <- file.path(base, "manifiesto_sha256.csv")
    nuevo <- !file.exists(mf)
    .csv_escribir(data.frame(
        archivo = sub(paste0("^", base, "/"), "", ruta), url = url,
        sha256 = sha, leido_en = .em_iso(Sys.time())
    ), mf, cabecera = nuevo, append = TRUE)
    list(cuerpo = cuerpo, msg = sha)
}

.em_telegram <- function(cuerpo) {
    s <- rawToChar(cuerpo)
    Encoding(s) <- "UTF-8"
    if (!validUTF8(s)) s <- iconv(s, "UTF-8", "UTF-8", sub = "")
    marca <- "<div class=\"tgme_widget_message_wrap"
    pos <- gregexpr(marca, s, fixed = TRUE, useBytes = TRUE)[[1]]
    if (pos[1] < 0) return(list())
    b <- charToRaw(s)
    fin <- c(pos[-1] - 1L, length(b))
    out <- list()
    for (j in seq_along(pos)) {
        blk <- rawToChar(b[pos[j]:fin[j]])
        Encoding(blk) <- "UTF-8"
        m <- .rx_todas("data-post=\"([^\"]+)\"", blk)
        tx <- .rx_todas(paste0("(?s)class=\"tgme_widget_message_text[^\"]*\"",
                               "[^>]*>(.*?)</div>"), blk)
        tm <- .rx_todas("<time[^>]*datetime=\"([^\"]+)\"", blk)
        if (!length(m) || !length(tm)) next
        if (length(tx)) {
            t0 <- tx[2, 1]
            texto <- .html_unescape(gsub("(*UCP)<br\\s*/?>", "\n", t0,
                                         perl = TRUE))
            texto <- .py_strip(.html_unescape(gsub("<[^>]+>", "", texto,
                                                   perl = TRUE)))
            h <- .rx_todas("href=\"(https?://[^\"]+)\"", t0)
            enl <- if (length(h)) .html_unescape(h[2, ]) else character(0)
        } else {
            texto <- ""
            enl <- character(0)
        }
        out[[length(out) + 1L]] <- list(
            id = m[2, 1], fecha = .em_iso(.em_fecha(tm[2, 1])), texto = texto,
            url = paste0("https://t.me/", m[2, 1]), enlaces = enl
        )
    }
    out
}

.em_bluesky <- function(cuerpo) {
    j <- jsonlite::parse_json(.texto_utf8(cuerpo))
    out <- list()
    for (it in j[["feed"]]) {
        p <- it[["post"]]
        rec <- p[["record"]]
        if (is.null(rec)) rec <- list()
        rz <- it[["reason"]]
        if (!is.null(rz) && length(rz)) next
        rk <- sub("^.*/", "", p[["uri"]])
        h <- p[["author"]][["handle"]]
        enl <- character(0)
        for (fc in rec[["facets"]]) {
            for (f in fc[["features"]]) {
                if (!is.null(f[["uri"]]) && nzchar(f[["uri"]])) {
                    enl <- c(enl, f[["uri"]])
                }
            }
        }
        ex <- p[["embed"]][["external"]][["uri"]]
        if (!is.null(ex) && nzchar(ex)) enl <- c(enl, ex)
        ca <- rec[["createdAt"]]
        if (is.null(ca)) ca <- ""
        tx <- rec[["text"]]
        out[[length(out) + 1L]] <- list(
            id = paste0(h, "/", rk), fecha = paste0(substr(ca, 1, 19), "Z"),
            texto = if (is.null(tx)) "" else tx,
            url = sprintf("https://bsky.app/profile/%s/post/%s", h, rk),
            enlaces = enl
        )
    }
    out
}

# --- detección (regla:emisor-mitin-v1) -------------------------------------

.em_env <- new.env(parent = emptyenv())

.em_reglas <- function() {
    if (!is.null(.em_env$r)) return(.em_env$r)
    meses <- list()
    for (l in c(
        paste("enero febrero marzo abril mayo junio julio agosto",
              "septiembre octubre noviembre diciembre"),
        paste("xaneiro febreiro marzo abril maio xuño xullo agosto",
              "setembro outubro novembro decembro"),
        paste("gener febrer març abril maig juny juliol agost setembre",
              "octubre novembre desembre"),
        paste("urtarrilaren otsailaren martxoaren apirilaren maiatzaren",
              "ekainaren uztailaren abuztuaren irailaren urriaren",
              "azaroaren abenduaren")
    )) {
        w <- strsplit(l, " ")[[1]]
        for (i in seq_along(w)) meses[[w[i]]] <- i
    }
    # Días como en el Python, con sus valores (jueves = 4 y viernes = 5 por
    # el orden de su primera lista) y su orden: gana el primero que casa
    dias <- c(lunes = 0, martes = 1, "miércoles" = 2, miercoles = 2,
              jueves = 4, viernes = 5, "sábado" = 5, sabado = 5, domingo = 6,
              dilluns = 0, dimarts = 1, dimecres = 2, dijous = 3,
              divendres = 4, diumenge = 6, luns = 0, xoves = 3, venres = 4,
              astelehena = 0, osteguna = 3, ostirala = 4, larunbata = 5)
    nm <- names(meses)
    nm <- nm[order(-nchar(nm), method = "radix")]
    lug <- list()
    f <- "fuentes/WIKIDATA/lugares_p625.tsv"
    if (file.exists(f)) {
        d <- .csv_leer(f, sep = "\t")
        for (i in seq_len(nrow(d))) {
            lug[[stringi::stri_trans_tolower(d$lugar[i])]] <- list(
                d$lugar[i], as.numeric(d$lat[i]), as.numeric(d$lon[i]),
                d$qid[i]
            )
        }
    }
    f <- "modelo/hechos/mitin_lugar_nombre.csv"
    if (file.exists(f)) {
        d <- .csv_leer(f)
        for (k in stringi::stri_trans_tolower(d[[1]])) {
            if (!k %in% names(lug)) lug[k] <- list(NULL)
        }
    }
    gaz <- list()
    f <- "fuentes/WIKIDATA/municipios_es.tsv"
    if (file.exists(f)) {
        d <- .csv_leer(f, sep = "\t")
        gaz <- stats::setNames(lapply(seq_len(nrow(d)), function(i) {
            list(d$nombre[i], as.numeric(d$lat[i]), as.numeric(d$lon[i]),
                 d$qid[i])
        }), d$nombre_norm)
    }
    w <- "[\\wáéíóúñü'\u2019-]+"
    n <- paste0("[A-ZÁÉÍÓÚÑ]", w)
    .em_env$r <- list(
        meses = meses, dias = dias, lug = lug, gaz = gaz,
        acto = paste0(
            "(?i)\\b(mitin|m[ií]tines|acto (p[uú]blico|central|de ",
            "campa[ñn]a|electoral|de cierre|de inicio|de presentaci[oó]n)|",
            "gran acto|acte (p[uú]blic|central|de campanya)|ekitaldi\\w*|",
            "cierre de campa[ñn]a|inicio de campa[ñn]a|encuentro con|",
            "nos vemos en)\\b"
        ),
        fuerte = paste0(
            "(?i)(s[ií]guelo|sigue|seguimos|segueix|podes seguir|",
            "jarrai\\w*)\\W+.{0,50}?(en directo|directo|retransmisi\\w+|",
            "en directe|zuzenean)|\\bzuzenean\\b|\U0001F534 ?(directo|",
            "en directo|zuzenean|en directe)"
        ),
        directo = paste0(
            "(?i)(\\ben directo\\b|\\ben vivo\\b|\\bdirecto\\b|",
            "\\bretransmi\\w+|\\bseguimos en directo|",
            "\\bsigue(?:lo)? en directo|\\bzuzenean\\b|\U0001F534|\U0001F7E2)"
        ),
        no = paste0(
            "(?i)\\b(f[oó]r[ou]m|foro|desayuno|rueda de prensa|entrevista|",
            "roda de premsa|prentsaurrekoa|comparecencia|resumen|recordamos|",
            "as[ií] fue|crónica)\\b"
        ),
        hora2 = paste0(
            "(?i)(?:\\ba las )?\\b(\\d{1,2})[:.](\\d{2})\\s*h?\\b|",
            "\\ba las (\\d{1,2})\\b|\\b(\\d{1,2})\\s*(?:h|horas|hores|",
            "ordu\\w*)\\b"
        ),
        fecha = paste0("(?i)\\b(\\d{1,2}) (?:de |d['\u2019])?(",
                       paste(nm, collapse = "|"), ")\\b"),
        lugar = paste0(
            "\\b(?:en|desde) ((?:", n, ")(?: (?:de|del|la|el|de la|de los|",
            "las|los) ", n, "| ", n, ")*)"
        ),
        lugar2 = paste0("\\b(a|de|do|da|d['\u2019]) (", n, "(?: ", n,
                        ")*(?: (?:del|de la|de) ", n, "(?: ", n,
                        ")*)?)(?=[\\s.,#\\n]|$)"),
        token = "[\\wáéíóúñüàèòçïÁÉÍÓÚÑÜÀÈÒÇÏ'\u2019-]+"
    )
    .em_env$r
}

.EM_LUGAR_NO <- c("Directo", "España", "Madrid_", "La", "El", "Los", "Las",
                  "Un", "Una", "Twitter", "Instagram", "Telegram", "YouTube",
                  "Youtube", "Cuatro", "Twitch", "Bluesky", "RTVE",
                  "Facebook")
.EM_PREP <- c("en", "a", "de", "do", "da", "desde", "d", "al", "ao", "cap")

.em_hay <- function(rx, t) grepl(paste0("(*UCP)", rx), t, perl = TRUE)

.em_quita_acentos <- function(s) {
    gsub("\\p{Mn}", "", stringi::stri_trans_nfd(s), perl = TRUE)
}

.em_norm_l <- function(s) {
    s <- stringi::stri_trans_tolower(.em_quita_acentos(s))
    s <- gsub("[^a-z0-9' ]+", " ", s, perl = TRUE)
    .py_strip(.py_espacios(s))
}

.em_lugar_gazetero <- function(t, r) {
    tk <- .rx_todas(r$token, t)
    if (!length(tk)) return(NULL)
    tk <- tk[1, ]
    for (i in seq_along(tk)) {
        w <- tk[i]
        if (!gsub("'", "", .em_norm_l(w), fixed = TRUE) %in% .EM_PREP &&
                !endsWith(stringi::stri_trans_tolower(w), "d'")) next
        for (n in c(4, 3, 2, 1)) {
            if (i + n > length(tk)) next
            c0 <- tk[(i + 1):(i + n)]
            if (!stringi::stri_detect_regex(substr(c0[1], 1, 1),
                                            "^\\p{Uppercase}$")) next
            k <- .em_get(r$gaz, .em_norm_l(paste(c0, collapse = " ")))
            if (!is.null(k) && !(n == 1 && nchar(c0[1]) < 4)) return(k)
        }
    }
    NULL
}

# Si el mensaje anuncia un acto o un directo: list(inicio, lugar, coord,
# directo, regla); si no, NULL
.em_detecta <- function(texto, publicado) {
    r <- .em_reglas()
    t <- .py_espacios(texto)
    if (.em_hay(r$no, t) && !.em_hay(r$acto, t)) return(NULL)
    acto <- .rx_todas(r$acto, t)
    if (!length(acto)) acto <- .rx_todas(r$fuerte, t)
    dire <- .em_hay(r$directo, t)
    if (!length(acto)) return(NULL)
    pubm <- as.POSIXlt(publicado, tz = "Europe/Madrid")
    pdia <- as.Date(format(pubm, "%Y-%m-%d"))
    dia <- NULL
    m <- .rx_todas(r$fecha, t)
    if (length(m)) {
        d <- as.integer(m[2, 1])
        mes <- r$meses[[stringi::stri_trans_tolower(m[3, 1])]]
        y <- pubm$year + 1900L + (if (mes < pubm$mon + 1L - 6L) 1L else 0L)
        dia <- tryCatch(as.Date(sprintf("%04d-%02d-%02d", y, mes, d)),
                        error = function(e) NULL)
        if (!is.null(dia) && is.na(dia)) dia <- NULL
        if (!is.null(dia) && as.numeric(dia - pdia) > 45) dia <- NULL
    }
    if (is.null(dia)) {
        tl <- .em_quita_acentos(stringi::stri_trans_tolower(t))
        if (.em_hay("\\bhoy\\b|\\bavui\\b|\\bgaur\\b", tl)) {
            dia <- pdia
        } else if (.em_hay("\\bmanana\\b|\\bdema\\b|\\bbihar\\b", tl)) {
            dia <- pdia + 1
        } else {
            for (k in seq_along(r$dias)) {
                n <- .em_quita_acentos(names(r$dias)[k])
                if (.em_hay(sprintf("\\b(este |el |dijous |)%s\\b", n), tl)) {
                    wd <- (as.integer(format(pdia, "%u")) - 1L)
                    dia <- pdia + (r$dias[[k]] - wd) %% 7
                    break
                }
            }
        }
    }
    hh <- NULL
    m <- .rx_todas(r$hora2, t)
    if (length(m)) {
        g <- m[-1, 1]
        h <- as.integer(if (nzchar(g[1])) g[1] else if (nzchar(g[3])) g[3]
                        else g[4])
        mi <- if (nzchar(g[2])) as.integer(g[2]) else 0L
        if (h >= 0 && h < 24 && mi < 60) hh <- c(h, mi)
    }
    if (is.null(dia) || is.null(hh)) {
        if (!(dire && is.null(dia) && is.null(hh))) return(NULL)
        inicio <- publicado
    } else {
        inicio <- as.POSIXct(sprintf("%s %02d:%02d:00", format(dia), hh[1],
                                     hh[2]), tz = "Europe/Madrid")
        attr(inicio, "tzone") <- "UTC"
    }
    lug <- NULL
    for (mm in .em_cols(.rx_todas(r$lugar, t))) {
        c0 <- .py_strip(mm[2])
        if (strsplit(c0, " ")[[1]][1] %in% .EM_LUGAR_NO) next
        lug <- c0
        break
    }
    if (is.null(lug)) {
        for (mm in .em_cols(.rx_todas(r$lugar2, t))) {
            c0 <- .py_strip(mm[3])
            if (strsplit(c0, " ")[[1]][1] %in% .EM_LUGAR_NO ||
                    c0 %in% c("Galiza", "Catalunya", "Euskadi", "España")) {
                next
            }
            if (mm[2] == "a" &&
                    !stringi::stri_trans_tolower(c0) %in% names(r$lug)) next
            lug <- c0
        }
    }
    if (!is.null(lug) && grepl(paste0(
        "^(Mar|Palau|Palacio|Auditorio|Pabell[oó]n|Plaza|Teatro|Recinto|",
        "Centro|Sala) (de|del|de la) "
    ), lug, perl = TRUE)) {
        lug <- sub("^\\S+ (?:de|del|de la) ", "", lug, perl = TRUE)
    }
    coord <- NULL
    if (!is.null(lug)) {
        k <- .em_get(r$lug, stringi::stri_trans_tolower(lug))
        if (is.null(k)) k <- .em_get(r$gaz, .em_norm_l(lug))
        if (!is.null(k)) coord <- list(lat = k[[2]], lon = k[[3]],
                                       qid = k[[4]])
    }
    if (is.null(coord)) {
        k <- .em_lugar_gazetero(t, r)
        if (!is.null(k)) {
            lug <- k[[1]]
            coord <- list(lat = k[[2]], lon = k[[3]], qid = k[[4]])
        }
    }
    list(inicio = inicio, lugar = lug, coord = coord, directo = dire,
         regla = acto[1, 1])
}

.em_get <- function(l, k) if (k %in% names(l)) l[[k]] else NULL

.em_cols <- function(m) {
    if (!length(m)) return(list())
    lapply(seq_len(ncol(m)), function(j) m[, j])
}

# Actos de los últimos 14 días (solo cuentas de partido o de dirigente), con
# un acto anunciado por varias fuentes unido en uno
.em_eventos <- function(hist, ahora) {
    ev <- list()
    desde <- ahora - 14 * 86400
    rx_enl <- paste0("youtu|twitch|kick\\.com|tiktok|x\\.com|instagram|",
                     "facebook|t\\.me|bsky|rtve|directo")
    for (j in seq_len(nrow(hist))) {
        r <- hist[j, ]
        if (r$partido == "varios") next
        pub <- .em_fecha(r$fecha)
        if (pub < desde) next
        d <- .em_detecta(r$texto, pub)
        if (is.null(d)) next
        if (d$inicio < ahora - 6 * 3600) next
        enl <- strsplit(r$enlaces, "\\s+", perl = TRUE)[[1]]
        enl <- enl[nzchar(enl) & grepl(rx_enl, enl, perl = TRUE)]
        ev[[length(ev) + 1L]] <- list(
            id = paste0("em_", substr(digest::digest(r$clave, algo = "md5",
                                                      serialize = FALSE),
                                      1, 12)),
            partido = r$partido, inicio = .em_iso(d$inicio),
            titulo = substr(.py_espacios(r$texto), 1, 240),
            lugar = d$lugar, coord = d$coord,
            url = if (d$directo && length(enl)) enl[1] else r$url,
            enlace_mensaje = r$url,
            directo = d$directo && (ahora - pub) < as.difftime(4, units =
                                                                   "hours"),
            origen = paste((if (r$red == "telegram") "Telegram" else
                "Bluesky"), "de", r$partido),
            archivo = r$archivo, sha256 = r$sha256, leido_en = r$leido_en,
            regla = "regla:emisor-mitin-v1", verificado = FALSE
        )
    }
    if (!length(ev)) return(list())
    o <- order(vapply(ev, function(z) z$partido, ""),
               vapply(ev, function(z) z$inicio, ""), method = "radix")
    uni <- list()
    kls <- character(0)
    for (z in ev[o]) {
        kl <- if (!is.null(z$lugar)) .em_norm_l(z$lugar) else
            substr(.em_norm_l(z$titulo), 1, 60)
        fz <- list(origen = z$origen, url = z$url, archivo = z$archivo,
                   sha256 = z$sha256, leido_en = z$leido_en)
        hecho <- FALSE
        for (u in seq_along(uni)) {
            if (uni[[u]]$partido == z$partido && kls[u] == kl &&
                    uni[[u]]$directo == z$directo &&
                    abs(as.numeric(difftime(.em_fecha(uni[[u]]$inicio),
                                            .em_fecha(z$inicio),
                                            units = "secs"))) <= 1800) {
                uni[[u]]$fuentes <- c(uni[[u]]$fuentes, list(fz))
                hecho <- TRUE
                break
            }
        }
        if (!hecho) {
            z$fuentes <- list(fz)
            uni[[length(uni) + 1L]] <- z
            kls <- c(kls, kl)
        }
    }
    for (u in seq_along(uni)) {
        if (length(uni[[u]]$fuentes) > 1) {
            uni[[u]]$origen <- paste(vapply(uni[[u]]$fuentes,
                                            function(f) f$origen, ""),
                                     collapse = " + ")
        }
    }
    uni
}
