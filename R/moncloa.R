# =============================================================================
# moncloa.R  —  Transcripciones oficiales de La Moncloa y cotejo con Whisper
#
#   moncloa_transcripciones()  ruedas de prensa tras el Consejo de Ministros:
#                              texto oficial por turnos y vídeo del mismo acto
#                              en el servidor de La Moncloa (no YouTube)
#   moncloa_cotejo()           experimento: transcribe en local el audio de una
#                              muestra y lo alinea palabra a palabra con lo
#                              publicado (procesos/20_transcribir/cotejar.py)
#   cotejo_exportar()          web/datos/cotejo.json para la pestaña del
#                              experimento
#
# El archivo de La Moncloa se consulta con el mismo formulario de mes y año que
# usa su web (ASP.NET). Cada página se archiva con su sha256.
# =============================================================================

.MON <- "https://www.lamoncloa.gob.es"
.MON_RUEDAS <- "/consejodeministros/ruedas/Paginas/index.aspx"
.MON_VIDEOS <- "/multimedia/videos/consejoministros/Paginas/index.aspx"

.mon_req <- function(url, cookies) {
    httr2::request(url) |>
        httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_cookie_preserve(cookies) |>
        httr2::req_timeout(60) |> httr2::req_retry(max_tries = 3)
}

# Enlaces del archivo de un índice de La Moncloa para un mes:
# → data.frame url, fecha (AAAA-MM-DD), titulo
.mon_listado <- function(indice, anio, mes) {
    cookies <- tempfile()
    on.exit(unlink(cookies))
    url <- paste0(.MON, indice)
    doc <- .mon_req(url, cookies) |> httr2::req_perform() |>
        httr2::resp_body_html()
    inp <- xml2::xml_find_all(doc,
        "//form//input[@name][not(@type) or @type='hidden' or @type='text']")
    campos <- stats::setNames(as.list(xml2::xml_attr(inp, "value")),
        xml2::xml_attr(inp, "name"))
    campos[is.na(campos)] <- ""
    sel <- xml2::xml_attr(xml2::xml_find_all(doc, "//select[@name]"), "name")
    campos[grep("ddlMonth$", sel, value = TRUE)] <- as.character(mes)
    campos[grep("ddlYear$", sel, value = TRUE)] <- as.character(anio)
    btn <- xml2::xml_attr(xml2::xml_find_first(doc, "//input[@id='btnSearch']"),
        "name")
    campos[[btn]] <- "Buscar"
    res <- .mon_req(url, cookies) |> httr2::req_body_form(!!!campos) |>
        httr2::req_perform() |> httr2::resp_body_html()
    a <- xml2::xml_find_all(res,
        paste0("//a[@title][contains(@href, '/Paginas/2') or contains(@href, ",
            "'/Paginas/1')]"))
    href <- xml2::xml_attr(a, "href")
    tit <- xml2::xml_attr(a, "title")
    ok <- grepl("^/.+/Paginas/\\d{4}/.+\\.aspx$", href) &
        grepl("^\\d{1,2}/\\d{2}/\\d{4}\\.", tit)
    if (!any(ok)) return(data.frame(url = character(0), fecha = character(0),
        titulo = character(0)))
    f <- as.Date(sub("^(\\d{1,2}/\\d{2}/\\d{4})\\..*$", "\\1", tit[ok]),
        "%d/%m/%Y")
    x <- data.frame(url = paste0(.MON, href[ok]), fecha = format(f),
        titulo = trimws(sub("^[^.]+\\.\\s*", "", tit[ok])))
    x[!duplicated(x$url), ]
}

# Turnos de una página de transcripción: «Hablante.- texto» (o «. -»); los
# párrafos sin marca siguen al turno anterior. Se omite la nota final de
# edición.
.mon_turnos <- function(doc) {
    p <- xml2::xml_text(xml2::xml_find_all(doc,
        "//section[@id='contentArticleBody']//p"))
    p <- trimws(gsub("\\s+", " ", p))
    p <- p[nzchar(p) & !grepl("^\\(Transcripción editada", p)]
    hab <- character(0)
    txt <- character(0)
    for (x in p) {
        # «Portavoz.-», «Portavoz. -», «Fernando H. Valls (La Vanguardia).-»
        m <- regmatches(x,
            regexec(
                paste0("^-?\\s*([^.]{2,160}?(?:\\.[^-][^.]{0,",
                        "80}?)?)\\s?\\.\\s?-\\s*(.*)$"), x, perl = TRUE))[[1]]
        if (length(m) == 3) { hab <- c(hab, trimws(m[2]))
            txt <- c(txt, m[3]) }
        else if (length(txt)) txt[length(txt)] <- paste(txt[length(txt)], x)
        else { hab <- c(hab, NA_character_)
            txt <- c(txt, x) }
    }
    data.frame(n = seq_along(txt), hablante = hab, texto = txt)
}

#' Transcripciones oficiales de las ruedas de prensa del Consejo de Ministros
#'
#' Recorre el archivo de La Moncloa mes a mes, archiva cada transcripción
#' (HTML con sha256), la guarda por turnos y busca el vídeo del mismo día en el
#' servidor de vídeo de La Moncloa. Reanudable: lo ya guardado no se repite.
#'
#' @param desde,hasta meses «AAAA-MM».
#' @export
moncloa_transcripciones <- function(con, desde = "2025-01",
    hasta = format(Sys.Date(), "%Y-%m"),
    dir = "fuentes/MONCLOA", pausa = 1) {
    dir.create(file.path(dir, "ruedas"), recursive = TRUE, showWarnings = FALSE)
    meses <- seq(as.Date(paste0(desde, "-01")), as.Date(paste0(hasta, "-01")),
        by = "month")
    nuevas <- 0L
    videos <- 0L
    for (m in as.list(meses)) {
        an <- as.integer(format(m, "%Y"))
        me <- as.integer(format(m, "%m"))
        lis <- tryCatch(.mon_listado(.MON_RUEDAS, an, me),
            error = function(e) { message("Moncloa ", format(m, "%Y-%m"), ": ",
                conditionMessage(e))
            NULL })
        if (is.null(lis) || !nrow(lis)) next
        ya <- DBI::dbGetQuery(con,
            sprintf("SELECT url FROM transcripcion_oficial WHERE url IN (%s)",
                .lista_sql(lis$url)))$url
        for (i in which(!lis$url %in% ya)) {
            Sys.sleep(pausa)
            r <- tryCatch(.mon_req(lis$url[i], tempfile()) |>
                httr2::req_perform(), error = function(e) NULL)
            if (is.null(r)) next
            ruta <- file.path(dir, "ruedas",
                paste0(sub("\\.aspx$", "", basename(lis$url[i])), ".html"))
            writeBin(httr2::resp_body_raw(r), ruta)
            tu <- .mon_turnos(xml2::read_html(ruta))
            if (!nrow(tu)) next
            id <- nuevo_id("tof")
            .transaccion(con, {
                .insertar(con, "transcripcion_oficial", list(
                    id = id, origen_id = "lamoncloa", tipo = "rueda_consejo",
                    url = lis$url[i], titulo = lis$titulo[i],
                    fecha = lis$fecha[i], ruta_html = normalizePath(ruta),
                    sha256_html = digest::digest(file = ruta, algo = "sha256"),
                    palabras = sum(lengths(strsplit(tu$texto, "\\s+"))),
                    descubierto_en = .ahora()))
                DBI::dbAppendTable(con, "transcripcion_oficial_turno",
                    cbind(transcripcion_oficial_id = id, tu))
            })
            nuevas <- nuevas + 1L
        }
        # Vídeo del mismo día (servidor propio de La Moncloa)
        sin <- DBI::dbGetQuery(con,
            paste0("SELECT id, fecha FROM transcripcion_oficial
                                     WHERE video_m3u8 IS NULL AND ",
                "substr(fecha, 1, 7) = ?"), params = list(format(m, "%Y-%m")))
        if (!nrow(sin)) next
        vid <- tryCatch(.mon_listado(.MON_VIDEOS, an, me),
            error = function(e) NULL)
        if (is.null(vid)) next
        vid <- vid[grepl("rueda", vid$url, ignore.case = TRUE), ]
        for (k in seq_len(nrow(sin))) {
            v <- vid[vid$fecha == sin$fecha[k], ]
            if (!nrow(v)) next
            Sys.sleep(pausa)
            html <- tryCatch(.mon_req(v$url[1], tempfile()) |>
                httr2::req_perform() |> httr2::resp_body_string(),
            error = function(e) "")
            m3 <- regmatches(html,
                regexpr("//smultimedia\\.lamoncloa\\.gob\\.es/[^\"' ]+?\\.m3u8",
                    html))
            if (!length(m3)) next
            DBI::dbExecute(con,
                paste0("UPDATE transcripcion_oficial SET video_pagina = ?, ",
                    "video_m3u8 = ? WHERE id = ?"),
                params = list(v$url[1], paste0("https:", m3), sin$id[k]))
            videos <- videos + 1L
        }
    }
    .historial(con, "transcripcion_oficial", "*", "moncloa",
        list(desde = desde, hasta = hasta, nuevas = nuevas, videos = videos))
    message(sprintf(
        "La Moncloa: %d transcripciones nuevas, %d con vídeo enlazado", nuevas,
        videos))
    invisible(nuevas)
}

# Lista de variantes HLS → la de menor ancho de banda (el audio es el mismo)
.mon_variante_ligera <- function(m3u8) {
    l <- tryCatch(readLines(m3u8, warn = FALSE),
        error = function(e) character(0))
    i <- grep("^#EXT-X-STREAM-INF", l)
    if (!length(i)) return(m3u8)
    bw <- as.numeric(sub(".*BANDWIDTH=(\\d+).*", "\\1", l[i]))
    paste0(sub("[^/]+$", "", m3u8), l[i[which.min(bw)] + 1])
}

#' Experimento: cotejar la transcripción oficial con la de Whisper en local
#'
#' Elige una muestra de ruedas de prensa con vídeo (repartida en el tiempo,
#' semilla fija), descarga solo el audio del vídeo de La Moncloa, lo transcribe
#' con Whisper (una tarea por GPU, en paralelo) y alinea palabra a palabra.
#'
#' @param n tamaño de la muestra (se suman a las ya cotejadas hasta llegar a n).
#' @export
moncloa_cotejo <- function(con, n = 24, modelo = "large-v3-turbo",
    dir = "fuentes/MONCLOA", semilla = 2026) {
    dir.create(file.path(dir, "audio"), recursive = TRUE, showWarnings = FALSE)
    ya <- DBI::dbGetQuery(con,
        "SELECT oficial_id FROM cotejo_transcripcion WHERE modelo = ?",
        params = list(modelo))$oficial_id
    cand <- DBI::dbGetQuery(con,
        "SELECT id, fecha, video_m3u8 FROM transcripcion_oficial
                                  WHERE video_m3u8 IS NOT NULL ORDER BY fecha")
    cand <- cand[!cand$id %in% ya, ]
    faltan <- n - length(ya)
    if (faltan <= 0 || !nrow(cand)) return(invisible(0L))
    # Muestra repartida en el tiempo: una por tramo de fechas, al azar dentro
    # del tramo
    set.seed(semilla)
    tramo <- cut(seq_len(nrow(cand)), min(faltan, nrow(cand)), labels = FALSE)
    elegidas <- cand[vapply(split(seq_len(nrow(cand)), tramo),
        function(i) i[sample.int(length(i), 1)], 1L), ]

    # 1. Audio (red, 4 a la vez): solo la pista de sonido de la variante más
    #    ligera del vídeo, en Opus
    elegidas$audio <- file.path(normalizePath(file.path(dir, "audio")),
        paste0(elegidas$id, ".opus"))
    invisible(parallel::mclapply(seq_len(nrow(elegidas)), function(i) {
        if (file.exists(elegidas$audio[i])) return(TRUE)
        tmp <- paste0(elegidas$audio[i], ".part.opus")
        # sin respuesta del servidor en 30 s, se corta (y se reintenta otro día)
        st <- system2("ffmpeg",
            c("-nostdin", "-v", "error", "-y", "-rw_timeout", "30000000",
                "-i", shQuote(.mon_variante_ligera(elegidas$video_m3u8[i])),
                "-vn", "-ac", "1", "-c:a", "libopus", "-b:a", "32k",
                shQuote(tmp)))
        if (st == 0) file.rename(tmp,
            elegidas$audio[i]) else { message("Audio fallido: ", elegidas$id[i])
            unlink(tmp) }
    }, mc.cores = 4))
    elegidas <- elegidas[file.exists(elegidas$audio), ]

    # 2. Whisper: una tarea por GPU a la vez
    gpus <- max(1L,
        length(grep("^GPU", system2("nvidia-smi", "-L", stdout = TRUE))))
    elegidas$auto <- sub("\\.opus$", sprintf(".%s.json", modelo),
        elegidas$audio)
    hechas <- parallel::mclapply(seq_len(nrow(elegidas)), function(i) {
        Sys.setenv(CUDA_VISIBLE_DEVICES = (i - 1L) %% gpus)
        if (!file.exists(elegidas$auto[i]))
            system2(.venv_bin("python"),
                c("-I", shQuote(file.path(.raiz(), "procesos", "20_transcribir",
                    "transcribir.py")),
                shQuote(elegidas$audio[i]), shQuote(elegidas$auto[i]),
                "--modelo", modelo),
                stdout = FALSE, stderr = FALSE)
        file.exists(elegidas$auto[i])
    }, mc.cores = gpus, mc.preschedule = TRUE)
    elegidas <- elegidas[unlist(hechas), ]

    # 3. Alineación palabra a palabra (CPU, en paralelo; sin base de datos en
    # los hijos)
    elegidas$oficial <- sub("\\.opus$", ".oficial.json", elegidas$audio)
    elegidas$cotejo <- sub("\\.opus$", sprintf(".%s.cotejo.json", modelo),
        elegidas$audio)
    for (i in seq_len(nrow(elegidas)))
        jsonlite::write_json(list(turnos = DBI::dbGetQuery(con,
            paste0(
                "SELECT hablante, texto FROM transcripcion_oficial_turno ",
                "WHERE ",
                "transcripcion_oficial_id = ? ORDER BY n"),
            params = list(elegidas$id[i]))), elegidas$oficial[i],
        auto_unbox = TRUE)
    res <- parallel::mclapply(seq_len(nrow(elegidas)), function(i) {
        st <- system2(.venv_bin("python"),
            c("-I", shQuote(file.path(.raiz(), "procesos", "20_transcribir",
                "cotejar.py")),
            shQuote(elegidas$oficial[i]), shQuote(elegidas$auto[i]),
            shQuote(elegidas$cotejo[i])))
        if (st == 0 &&
            file.exists(elegidas$cotejo[i])) elegidas$cotejo[i] else NULL
    }, mc.cores = max(1L, parallel::detectCores() %/% 2L))

    n_ok <- 0L
    for (i in seq_len(nrow(elegidas))) {
        sal <- res[[i]]
        if (is.null(sal) || inherits(sal, "try-error")) next
        j <- jsonlite::fromJSON(sal, simplifyVector = FALSE)$total
        .transaccion(con, .insertar(con, "cotejo_transcripcion", list(
            id = nuevo_id("cot"), oficial_id = elegidas$id[i], modelo = modelo,
            ruta_audio = elegidas$audio[i],
            sha256_audio = digest::digest(file = elegidas$audio[i],
                algo = "sha256"),
            ruta_auto = elegidas$auto[i],
            sha256_auto = digest::digest(file = elegidas$auto[i],
                algo = "sha256"),
            palabras_oficial = j$palabras_oficial,
            palabras_auto = j$palabras_auto, iguales = j$iguales,
            sustituidas = j$sustituidas, solo_oficial = j$solo_oficial,
            solo_audio = j$solo_audio, ruta_json = sal,
            sha256_json = digest::digest(file = sal, algo = "sha256"),
            hecho_en = .ahora())))
        n_ok <- n_ok + 1L
    }
    .historial(con, "cotejo_transcripcion", "*", "cotejo",
        list(modelo = modelo, nuevas = n_ok, semilla = semilla))
    message(sprintf("Cotejo: %d ruedas de prensa nuevas (%s)", n_ok, modelo))
    invisible(n_ok)
}

#' Exportar el experimento de cotejo para la web
#'
#' Escribe `cotejo.json`: totales, intervalo de confianza (bootstrap por rueda
#' de prensa), reparto por tipo de hablante y de desacuerdo, cada rueda y los
#' tramos largos que no coinciden, con el segundo del vídeo.
#' @export
cotejo_exportar <- function(con, dir = "web/datos", modelo = "large-v3-turbo",
    semilla = 2026, tramos = 40) {
    x <- DBI::dbGetQuery(con,
        paste0(
            "SELECT c.*, o.fecha, o.url, o.video_pagina, o.titulo FROM ",
            "cotejo_transcripcion c
                               JOIN transcripcion_oficial o ON o.id = ",
            "c.oficial_id WHERE c.modelo = ? ORDER BY o.fecha"),
        params = list(modelo))
    if (!nrow(x)) return(invisible(NULL))
    js <- lapply(x$ruta_json, jsonlite::fromJSON, simplifyVector = FALSE)
    suma <- function(cols) as.list(colSums(x[, cols]))
    tot <- suma(c("palabras_oficial", "palabras_auto", "iguales", "sustituidas",
        "solo_oficial", "solo_audio"))
    # Bootstrap por rueda: la incertidumbre viene de qué ruedas tocaron, no de
    # cada palabra
    set.seed(semilla)
    b <- replicate(4000, { i <- sample.int(nrow(x), replace = TRUE)
        sum(x$iguales[i]) / sum(x$palabras_oficial[i]) })
    acum <- function(f) Reduce(function(a, j) mapply(`+`, a, f(j),
        SIMPLIFY = FALSE), js[-1], f(js[[1]]))
    tipos <- lapply(c("gobierno", "periodista"),
        function(t) acum(function(j) j$por_tipo[[t]]))
    names(tipos) <- c("gobierno", "periodista")
    cats <- lapply(c("sustituidas", "solo_oficial", "solo_audio"),
        function(l) acum(function(j) j$categorias[[l]]))
    names(cats) <- c("sustituidas", "solo_oficial", "solo_audio")
    tr <- do.call(c,
        lapply(seq_along(js), function(i) lapply(js[[i]]$tramos, function(t)
            c(t, list(fecha = x$fecha[i], video = x$video_pagina[i],
                oficial_url = x$url[i])))))
    tr <- tr[order(-vapply(tr, function(t) t$palabras, 0))]
    out <- list(
        modelo = modelo, generado = .ahora(), ruedas = nrow(x),
        horas = round(sum(vapply(js, function(j) j$total$duracion_s %||% 0,
            0)) / 3600, 1),
        total = tot, coincidencia = tot$iguales / tot$palabras_oficial,
        ic95 = unname(stats::quantile(b, c(.025, .975))),
        por_tipo = tipos, categorias = cats,
        cada_rueda = lapply(seq_len(nrow(x)), function(i) list(
            fecha = x$fecha[i], url = x$url[i], video = x$video_pagina[i],
            palabras = x$palabras_oficial[i],
            coincidencia = x$iguales[i] / x$palabras_oficial[i],
            sustituidas = x$sustituidas[i],
            solo_oficial = x$solo_oficial[i], solo_audio = x$solo_audio[i])),
        tramos_solo_audio = utils::head(Filter(function(t) t$lado ==
            "solo_audio", tr), tramos),
        tramos_solo_oficial = utils::head(Filter(function(t) t$lado ==
            "solo_oficial", tr), tramos))
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    jsonlite::write_json(out, file.path(dir, "cotejo.json"), auto_unbox = TRUE,
        digits = 6, null = "null")
    message(sprintf("Cotejo exportado: %d ruedas, coincidencia %.1f %%",
        nrow(x), 100 * out$coincidencia))
    invisible(out)
}

#' Currículum oficial de los miembros del Gobierno (La Moncloa)
#'
#' Lee las biografías enlazadas desde «Composición del Gobierno» y la del
#' presidente, archiva cada página (sha256) y guarda sus entradas como
#' trayectoria con La Moncloa como fuente, junto a la del Congreso. Sirve para
#' quien no ha sido diputado (ministros que solo comparecen) y como segunda
#' fuente oficial para quien sí. La persona se enlaza si el nombre de la página
#' coincide sin ambigüedad con una sola persona de la base.
#' @export
moncloa_biografias <- function(con, dir = "fuentes/MONCLOA",
    reglas = "modelo/trayectoria/reglas.csv", pausa = 1) {
    dir.create(file.path(dir, "biografias"), recursive = TRUE,
        showWarnings = FALSE)
    idx <- .mon_req(paste0(.MON,
        "/gobierno/composiciondelgobierno/Paginas/index.aspx"), tempfile()) |>
        httr2::req_perform() |> httr2::resp_body_html()
    href <- unique(xml2::xml_attr(xml2::xml_find_all(idx,
        "//a[contains(@href, '/biografias-')]"), "href"))
    href <- c(sub("^https://www\\.lamoncloa\\.gob\\.es", "", href),
        "/presidente/biografia/Paginas/index.aspx")
    rg <- trayectoria_reglas(reglas)
    per <- DBI::dbGetQuery(con,
        "SELECT id, nombre FROM ente WHERE tipo = 'persona' AND es_ejemplo = 0")
    clave <- function(x) strsplit(gsub("[^a-z ]", " ", .sin_tildes(x)),
        "\\s+")[[1]]
    hoy <- format(Sys.Date(), "%Y")
    n <- 0L
    sin <- character(0)
    for (h in unique(href)) {
        Sys.sleep(pausa)
        url <- paste0(.MON, h)
        r <- tryCatch(.mon_req(url, tempfile()) |> httr2::req_perform(),
            error = function(e) NULL)
        if (is.null(r)) next
        ruta <- file.path(dir, "biografias",
            paste0(sub("\\.aspx$", "", gsub("/", "_", sub("^/", "", h))),
                ".html"))
        writeBin(httr2::resp_body_raw(r), ruta)
        doc <- xml2::read_html(ruta)
        titulo <- trimws(xml2::xml_text(xml2::xml_find_first(doc, "//h1")))
        p <- trimws(gsub("\\s+", " ",
            xml2::xml_text(xml2::xml_find_all(doc,
                paste0("//section[@id='contentArticleBody']//p | ",
                    "//section[@id='contentArticleBody']//li")))))
        p <- unique(p[nchar(p) > 3 &
            !grepl(
                paste0("^(Formación académica|Trayectoria ",
                    "(política|profesional).*|Biografía)$"), p)])
        if (!length(p)) next
        # persona: todas las palabras del nombre de la página están en su
        # nombre, y solo en uno
        nombre <- sub(
            paste0("^(El |La ",
                ")?(presidente|presidenta|vicepresidente|vicepresidenta|",
                "ministro|ministra)[^,]*,\\s*"), "", titulo, ignore.case = TRUE)
        k <- clave(nombre)
        k <- k[nchar(k) > 2]
        m <- per$id[vapply(per$nombre, function(x) length(k) >= 2 &&
            all(k %in% clave(x)), NA)]
        if (length(m) != 1) { sin <- c(sin, titulo)
            next }
        fu <- fuente_por_url(con, url)
        sha <- digest::digest(file = ruta, algo = "sha256")
        .transaccion(con, {
            if (is.na(fu)) fu <- alta_fuente(con, "documento_oficial", url,
                descubierto_via = "conector:lamoncloa",
                titulo = paste("La Moncloa: biografía,", titulo),
                fecha_captura = .ahora(),
                sha256 = sha, ruta_archivo = normalizePath(ruta),
                origen_id = "lamoncloa",
                licencia = "La Moncloa")
            DBI::dbExecute(con,
                "DELETE FROM trayectoria WHERE ente_id = ? AND fuente_id = ?",
                params = list(m, fu))
            cl <- trayectoria_clasificar(p, rg)
            DBI::dbAppendTable(con, "trayectoria", data.frame(
                id = replicate(length(p), nuevo_id("tra")), ente_id = m,
                fuente_id = fu, orden = 1000L + seq_along(p), texto_literal = p,
                anios = vapply(p, trayectoria_anios, "", fin = hoy,
                    USE.NAMES = FALSE),
                ambito = cl$ambito, regla_orden = cl$regla_orden,
                creado_en = .ahora()))
            .historial(con, "trayectoria", m, "biografia_moncloa",
                list(fuente_id = fu, entradas = length(p)))
        })
        n <- n + 1L
    }
    if (length(sin)) message("La Moncloa, sin persona enlazada: ",
        paste(sin, collapse = "; "))
    message(sprintf("La Moncloa: %d biografías del Gobierno cargadas", n))
    invisible(n)
}
