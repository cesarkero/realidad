# Agendas oficiales de los partidos: actos PREVISTOS de campaña
# (regla:agenda-v1; sin verificar)
#
# Lee la agenda pública de las webs de partido que la publican
# (modelo/partidos/agendas.csv), con robots.txt, User-Agent del
# proyecto y pausa. Cada lectura se archiva tal cual con sha256 en
# fuentes/PARTIDOS/agenda/<id>/ (manifiesto_sha256.csv).
# Se quedan los actos que son mítines o actos de campaña según la misma regla de
# títulos que los vídeos (mitin_regla(),
# modelo/medios/mitin.csv). Los eventos se acumulan en
# fuentes/PARTIDOS/agenda/eventos.csv (la agenda de la web solo guarda unos
# días).
# Escribe web/datos/hechos/agenda.json: previstos (desde ahora) y celebrados
# (últimos 7 días, para medir lo que falta).
# El lugar: el que da la agenda; si no, la regla de lugares de los mítines.
# Coordenadas: caché P625 (sin red).
# Webs con anti-bots o sin agenda: «solo a mano» (no se sortea nada).

.agenda_pp <- function(ruta, base) {
    t <- paste(readLines(ruta, warn = FALSE, encoding = "UTF-8"),
        collapse = "\n")
    m <- regmatches(t,
        regexpr("var arr_events = \\[.*?\\]</script>", t, perl = TRUE))
    if (!length(m)) stop("PP: no se encuentra arr_events (¿cambió la página?)")
    j <- jsonlite::fromJSON(sub("</script>$", "",
        sub("^var arr_events = ", "", m)), simplifyVector = FALSE)
    do.call(rbind,
        lapply(j, function(e)
            data.frame(inicio = e$startDate, titulo = e$title,
                lugar = e$where %||%
                "",
                url = base, tipo = "", stringsAsFactors = FALSE)))
}

.agenda_pnv <- function(ruta, base) {
    h <- xml2::read_html(ruta)
    ev <- xml2::xml_find_all(h,
        "//div[contains(@class,'row-agenda-listado')][@itemtype]")
    if (!length(ev)) return(NULL)
    f <- function(e, xp, at = NULL) { n <- xml2::xml_find_first(e, xp)
        if (inherits(n, "xml_missing")) "" else if (is.null(at))
            trimws(xml2::xml_text(n)) else xml2::xml_attr(n, at) }
    do.call(rbind, lapply(ev, function(e) {
        href <- f(e, ".//h3//a", "href")
        data.frame(inicio = sub("T", " ",
            paste0(f(e, ".//*[@itemprop='startDate']", "content"), ":00")),
            titulo = paste(f(e, ".//h3"),
                f(e, ".//*[@itemprop='description']")),
            lugar = f(e, ".//*[@itemprop='location']"), url = if (nzchar(href))
            paste0("https://www.eaj-pnv.eus", href) else base,
            tipo = sub("^.*/agenda/[0-9]+/([a-z]+)/.*$", "\\1", href),
            stringsAsFactors = FALSE)
    }))
}

#' Lee las agendas de los partidos y escribe `agenda.json` (actos previstos y
#' celebrados). Sin base de datos.
#' @param agendas CSV de agendas (id, partido, url, metodo, estado)
#' @param dir_raw archivo de las lecturas; @param dir_json salida; @param pausa
#' segundos entre webs
#' @param pedir si FALSE, no pide nada: solo reescribe agenda.json desde
#' eventos.csv
#' @export
agenda_partidos <- function(agendas = "modelo/partidos/agendas.csv",
        dir_raw = "fuentes/PARTIDOS/agenda",
        dir_json = "web/datos/hechos", pausa = 5, ahora = Sys.time(),
        pedir = TRUE,
        extracto = "", salida_extra = "web/_site/datos/hechos") {
    dir.create(dir_raw, recursive = TRUE, showWarnings = FALSE)
    ag <- utils::read.csv(agendas, colClasses = "character", encoding = "UTF-8")
    ag <- ag[ag$estado == "activo", ]
    evf <- file.path(dir_raw, "eventos.csv")
    hist <- if (file.exists(evf))
        utils::read.csv(evf, colClasses = "character",
            encoding = "UTF-8") else NULL
    nuevos <- list()
    log <- character(0)
    for (i in if (pedir) seq_len(nrow(ag)) else integer(0)) {
        a <- ag[i, ]
        d <- file.path(dir_raw, a$id)
        dir.create(d, showWarnings = FALSE)
        ruta <- file.path(d, paste0(format(ahora, "%Y%m%dT%H%M%S"), ".html"))
        r <- tryCatch(.pedir_web(a$url, ruta), error = function(e) NULL)
        if (is.null(r) || httr2::resp_status(r) != 200) {
            log <- c(log,
                paste0(a$id, ": HTTP ", if (is.null(r))
                    "error" else httr2::resp_status(r)))
            unlink(ruta)
            Sys.sleep(pausa)
            next }
        sha <- digest::digest(file = ruta, algo = "sha256")
        mf <- file.path(d, "manifiesto_sha256.csv")
        utils::write.table(data.frame(archivo = basename(ruta), sha256 = sha,
            leido_en = format(ahora, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")), mf,
            sep = ",", row.names = FALSE, col.names = !file.exists(mf),
            append = file.exists(mf))
        ev <- tryCatch(switch(a$metodo, pp = .agenda_pp(ruta, a$url),
            pnv = .agenda_pnv(ruta, a$url)), error = function(e) {
                log <<- c(log, paste0(a$id, ": ", conditionMessage(e)))
                NULL })
        if (!is.null(ev) && nrow(ev)) {
            es <- mitin_regla(ev$titulo, NA_character_)$es
            # actos de partido que no son de campaña (foros, aniversarios,
            # homenajes, funerales…)
            es <- es &
                !grepl(paste0("(?i)(f[oó]rum|aniversario|c[ií]rculo ",
                    "de|homenaje|funeral|misa|premios?|jornadas?|congreso ",
                    "estatal|d[ií]a de la memoria|toma de posesi[oó]n|",
                    "desayuno)"),
                    ev$titulo, perl = TRUE)
            if (a$metodo == "pnv") es <- es |
                (ev$tipo == "actos" &
                    !grepl("(?i)declaraciones|entrevista|rueda de prensa",
                        ev$titulo, perl = TRUE))
            ev <- ev[es, , drop = FALSE]
            if (nrow(ev))
                nuevos[[length(nuevos) + 1]] <- cbind(partido = a$partido, ev,
                    archivo = file.path(a$id, basename(ruta)), sha256 = sha,
                    leido_en = format(ahora, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                    stringsAsFactors = FALSE)
        }
        log <- c(log,
            sprintf("%s: %d actos", a$id, if (is.null(ev)) 0L else nrow(ev)))
        Sys.sleep(pausa)
    }
    if (length(nuevos)) { n <- do.call(rbind, nuevos)
        hist <- if (is.null(hist))
            n else rbind(hist, n[, names(hist), drop = FALSE]) }
    if (is.null(hist)) return(invisible(NULL))
    # un evento = partido + inicio + título; se conserva la lectura más reciente
    # (puede cambiar hora o lugar)
    hist$clave <- paste(hist$partido, hist$inicio, substr(hist$titulo, 1, 80))
    hist <- hist[!duplicated(hist$clave, fromLast = TRUE), ]
    utils::write.csv(hist[, setdiff(names(hist), "clave")], evf,
        row.names = FALSE, fileEncoding = "UTF-8")
    ini <- as.POSIXct(hist$inicio, tz = "Europe/Madrid")
    ahora_p <- as.POSIXct(ahora)
    hist <- hist[!is.na(ini) & ini >= ahora_p - 7 * 86400, , drop = FALSE]
    ini <- as.POSIXct(hist$inicio, tz = "Europe/Madrid")
    R <- mitin_reglas()
    nom <- vapply(seq_len(nrow(hist)), function(i) {
        l <- trimws(sub("Ver mapa$", "", hist$lugar[i]))
        l <- if (grepl("\\(([^)]+)\\)\\s*$", l))
            sub("^.*\\(([^)]+)\\)\\s*$", "\\1", l) else l
        if (nzchar(l)) return(l)
        z <- .mitin_lugar(hist$titulo[i], NA_character_, character(0), R)
        z$nombre %||% NA_character_ }, "")
    co <- vector("list", nrow(hist))
    k <- which(!is.na(nom) & nzchar(nom))
    if (length(k)) co[k] <- .mitin_coordenadas(nom[k], extracto = extracto)
    it <- lapply(seq_len(nrow(hist)), function(i) list(
        id = paste0("ag_",
            substr(digest::digest(paste(hist$partido[i], hist$inicio[i],
                hist$titulo[i]), algo = "md5"), 1, 12)),
        partido = hist$partido[i],
        inicio = format(ini[i], "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        titulo = hist$titulo[i],
        lugar = if (is.na(nom[i]) || !nzchar(nom[i])) NULL else nom[i],
        coord = if (is.null(co[[i]]))
        NULL else list(lat = co[[i]]$lat, lon = co[[i]]$lon, qid = co[[i]]$qid),
        url = hist$url[i], archivo = hist$archivo[i], sha256 = hist$sha256[i],
        leido_en = hist$leido_en[i],
        regla = "regla:agenda-v1", verificado = FALSE))
    o <- order(vapply(it, function(z) z$inicio, ""))
    res <- list(generado = format(ahora, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        regla = "regla:agenda-v1", autor = "asistente:claude",
        verificado = FALSE,
        fuentes = lapply(seq_len(nrow(ag)), function(i)
            list(partido = ag$partido[i], url = ag$url[i])), eventos = it[o])
    for (d in c(dir_json,
        if (!is.null(salida_extra) && dir.exists(salida_extra)) salida_extra)) {
        if (!dir.exists(d)) next
        tmp <- file.path(d, ".agenda.json.tmp")
        jsonlite::write_json(res, tmp, auto_unbox = TRUE, null = "null",
            digits = NA)
        file.rename(tmp, file.path(d, "agenda.json"))
    }
    message("Agenda: ", paste(log, collapse = " · "), " · ", length(it),
        " actos en agenda.json")
    invisible(res)
}
