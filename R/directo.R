# Directos de campaña (regla:directo-v1)
#
# Qué actos de los partidos están «en directo» o «a punto de empezar», SIN pedir
# nada a YouTube ni a nadie:
# solo lee la base (piezas de los feeds RSS públicos de los canales oficiales ya
# leídos por mitines_yt.R,
# fuentes de las webs de partido de partidos_web.R) y el log/estado de
# mitines_yt.R (los «→ espera: … live event
# will begin in 4 hours»). Escribe directo.json (pequeño, sin tocar
# campana.json) y lo copia a web/_site si existe.
# Reglas fijas (todo sin verificar):
#   A. título con DIRECTO / EN VIVO / 🔴 / 🟢 y publicado hace menos de 4 h → «en
#   directo»
#   B. mitines_yt.R anotó «espera … will begin in N unidades» → hora prevista =
#   anotación + N;
#      programado si falta hasta 24 h; «en directo» desde la hora prevista y
#      durante 4 h
#   Caduca sola (4 h) o cuando la pieza pasa a capturada/descartada. Solo
#   canales y webs de partidos.
#   El lugar sale de la misma regla que los mítines (mitin_lugar.csv + alias) y
#   sus coordenadas, de la caché
#   P625 del extracto local (fuentes/WIKIDATA/lugares_p625.tsv); si el lugar no
#   está, no hay punto (línea sobre el mapa).
#   La TV (RTVE Canal 24 Horas en directo) es solo un enlace fijo a su página.

.DIRECTO_RE <- "(?i)(\\bdirecto\\b|\\ben\\s+vivo\\b|\U0001F534|\U0001F7E2)"
.DIRECTO_H  <- 4        # horas que dura un directo
.DIRECTO_PROG_H <- 24   # con cuánta antelación se avisa de un programado

# «will begin in 4 hours / 25 minutes / 2 days», «Premieres in 3 hours» -> horas
# (NA si no se entiende)
.directo_horas <- function(txt) {
    m <- regmatches(txt,
        regexpr(paste0("(?i)(?:begin|premieres?)\\s+in\\s+(an?|",
                        "\\d+)\\s+(minutes?|hours?|days?)"), txt, perl = TRUE))
    if (!length(m)) return(NA_real_)
    p <- strsplit(tolower(m), "\\s+")[[1]]
    n <- p[length(p) - 1]
    u <- p[length(p)]
    n <- if (n %in% c("a", "an")) 1 else as.numeric(n)
    n * c(minute = 1 / 60, hour = 1, day = 24)[sub("s$", "", u)]
}

# anotaciones de espera del log de mitines_yt.R: pieza -> instante previsto (el
# último intento de cada una)
.directo_log <- function(log = "data/registros/medios/mitines_yt.log") {
    if (!file.exists(log))
        return(data.frame(pieza = character(0),
            inicio = as.POSIXct(character(0))))
    l <- readLines(log, warn = FALSE, encoding = "UTF-8")
    pz <- NA_character_
    out <- list()
    for (z in l) {
        if (grepl("^\\S+ \\S+ descarga pie_", z)) {
            pz <- sub("^\\S+ \\S+ descarga (pie_\\w+).*", "\\1", z)
            next }
        if (grepl("^\\S+ \\S+\\s+→ espera:", z) && !is.na(pz)) {
            h <- .directo_horas(z)
            if (!is.na(h))
                out[[length(out) + 1]] <- data.frame(pieza = pz,
                    inicio = as.POSIXct(substr(z, 1, 19), tz = "") + h * 3600)
            pz <- NA_character_
        }
    }
    if (!length(out))
        return(data.frame(pieza = character(0),
            inicio = as.POSIXct(character(0))))
    o <- do.call(rbind, out)
    o[!duplicated(o$pieza, fromLast = TRUE), ]
}

#' Escribe `<dir>/directo.json` (y lo copia a `web/_site/datos/hechos/` si
#' existe). Sin red.
#' @param extracto ruta del extracto de Wikidata
#' (fuentes/WIKIDATA/extracto/entidades.jsonl.gz) para buscar lugares nuevos;
#' por defecto "": solo la caché de coordenadas (mitines_yt.R la llama cada 5
#' min).
#' @export
directo_exportar <- function(con, dir = "web/datos/hechos", ahora = Sys.time(),
        extracto = "", log = "data/registros/medios/mitines_yt.log",
        salida_extra = "web/_site/datos/hechos") {
    R <- mitin_reglas()
    ahora_utc <- format(as.POSIXct(ahora, tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ",
        tz = "UTC")
    desde <- format(as.POSIXct(ahora - 36 * 3600, tz = "UTC"),
        "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    P <- R$partidos
    sigla_de <- function(canal, nombre) {
        s <- P$sigla[vapply(strsplit(P$canales, "[ ;|]+"), function(v)
            canal %in% v, NA)]
        if (length(s)) return(s[1])
        for (q in P$sigla)
            if (grepl(paste0("(?i)\\b", q, "\\b"), nombre, perl = TRUE))
            return(q)
        NA_character_
    }
    cs <- DBI::dbGetQuery(con,
        paste0("SELECT id, nombre FROM canal WHERE plataforma = 'youtube' AND ",
            "propio = 1 AND estado = 'activo'"))
    cs$sigla <- vapply(seq_len(nrow(cs)), function(i)
        sigla_de(cs$id[i], cs$nombre[i]), "")
    cs <- cs[!is.na(cs$sigla) & cs$id != "yt_moncloa", ]
    it <- list()
    if (nrow(cs)) {
        p <- DBI::dbGetQuery(con, sprintf("SELECT id, canal_id, url, titulo,
                descripcion, publicado_en
            FROM pieza
            WHERE canal_id IN (%s) AND estado IN ('pendiente', 'capturar') AND
                publicado_en >= ?", .lista_sql(cs$id)), params = list(desde))
        lg <- .directo_log(log)
        for (i in seq_len(nrow(p))) {
            pub <- as.POSIXct(p$publicado_en[i], format = "%Y-%m-%dT%H:%M:%SZ",
                tz = "UTC")
            ini <- lg$inicio[match(p$id[i], lg$pieza)]
            titulo_dir <- grepl(.DIRECTO_RE, p$titulo[i], perl = TRUE)
            est <- NA_character_
            regla <- NA_character_
            inicio <- NA
            aprox <- FALSE
            # B: la espera anotada por mitines_yt
            if (!is.na(ini)) {
                falta <- as.numeric(difftime(ini, ahora, units = "hours"))
                if (falta > 0 && falta <= .DIRECTO_PROG_H) { est <- "programado"
                    inicio <- ini
                    aprox <- TRUE
                    regla <- "espera" }
                else if (falta <= 0 && falta > -.DIRECTO_H) {
                    est <- "en directo"
                    inicio <- ini
                    aprox <- TRUE
                    regla <- "espera" }
            }
            if (is.na(est) && is.na(ini) && titulo_dir &&
                    as.numeric(difftime(ahora, pub, units = "hours")) <
                    .DIRECTO_H &&
                    as.numeric(difftime(ahora, pub, units = "hours")) >= 0) {
                est <- "en directo"
                regla <- "titulo"
                inicio <- pub }
            if (is.na(est)) next
            it[[length(it) + 1]] <- list(id = p$id[i],
                partido = cs$sigla[match(p$canal_id[i], cs$id)],
                titulo = p$titulo[i], url = p$url[i],
                origen = "canal de YouTube del partido", estado = est,
                inicio = inicio, aprox = aprox, regla_in = regla,
                desc = p$descripcion[i])
        }
    }
    # webs de partido (texto ya archivado por partidos_web.R): solo si el título
    # anuncia «en directo»
    w <- DBI::dbGetQuery(con, "SELECT id, titulo, url_original url,
            fecha_captura, descubierto_via
        FROM fuente
        WHERE descubierto_via LIKE 'partido_web:%' AND fecha_captura >= ?",
        params = list(format(as.POSIXct(ahora - .DIRECTO_H * 3600, tz = "UTC"),
            "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")))
    if (nrow(w)) {
        wb <- utils::read.csv("modelo/partidos/webs.csv",
            colClasses = "character", encoding = "UTF-8")
        for (i in which(grepl("(?i)\\b(en\\s+)?directo\\b|\\ben\\s+vivo\\b",
            w$titulo, perl = TRUE))) {
            q <- wb$partido[match(sub("^partido_web:", "",
                w$descubierto_via[i]), wb$id)]
            it[[length(it) + 1]] <- list(id = w$id[i], partido = q,
                titulo = w$titulo[i], url = w$url[i],
                origen = "web del partido",
                estado = "en directo", inicio = w$fecha_captura[i],
                aprox = FALSE, regla_in = "web", desc = NA_character_)
        }
    }
    lug <- lapply(it, function(z) {
        l <- .mitin_lugar(z$titulo, z$desc, character(0), R)
        l$nombre %||% NA_character_ })
    nom <- unlist(lug)
    co <- vector("list", length(it))
    if (length(it) && any(!is.na(nom))) {
        k <- which(!is.na(nom))
        co[k] <- .mitin_coordenadas(nom[k], extracto = extracto)
    }
    # mítines descubiertos de la convocatoria en curso que aún no están
    # analizados (puntos huecos en el mapa; sin ficha)
    el <- .mitin_leer("mitin_elecciones.csv")
    hoy <- as.character(as.Date(ahora))
    pend <- list()
    act <- el[as.character(el$desde) <= hoy & hoy <= as.character(el$fecha), ,
        drop = FALSE]
    if (nrow(act) && nrow(cs)) {
        q <- DBI::dbGetQuery(con, sprintf("SELECT p.id, p.canal_id, p.url,
                p.titulo, p.descripcion, p.publicado_en, p.estado
            FROM pieza p
            WHERE p.canal_id IN (%s) AND p.tipo_pieza = 'mitin' AND
                p.publicado_en >= ? AND p.publicado_en <= ? AND (p.estado IN
                ('pendiente', 'capturar') OR (p.estado = 'capturada' AND NOT
                EXISTS (SELECT 1 FROM transcripcion t WHERE t.fuente_id =
                p.fuente_id)))", .lista_sql(cs$id)),
            params = list(paste0(min(as.character(act$desde)), "T00:00:00Z"),
                paste0(max(as.character(act$fecha)), "T23:59:59Z")))
        q <- q[!q$id %in% vapply(it, function(z) z$id, ""), , drop = FALSE]
        nq <- vapply(seq_len(nrow(q)), function(i) {
            l <- .mitin_lugar(q$titulo[i], q$descripcion[i], character(0), R)
            l$nombre %||% NA_character_ }, "")
        cq <- vector("list", nrow(q))
        k <- which(!is.na(nq))
        if (length(k)) cq[k] <- .mitin_coordenadas(nq[k], extracto = extracto)
        pend <- lapply(seq_len(nrow(q)), function(i)
            list(id = q$id[i], partido = cs$sigla[match(q$canal_id[i], cs$id)],
                titulo = q$titulo[i],
                url = q$url[i], fecha = substr(q$publicado_en[i], 1, 10),
                lugar = if (is.na(nq[i])) NULL else nq[i],
                coord = if (is.null(cq[[i]]))
                NULL else list(lat = cq[[i]]$lat, lon = cq[[i]]$lon,
                    qid = cq[[i]]$qid),
                analizado = FALSE, regla = "regla:directo-v1 (pendiente)"))
    }
    fmt <- function(x) if (inherits(x, "POSIXt"))
        format(as.POSIXct(x), "%Y-%m-%dT%H:%M:%SZ",
            tz = "UTC") else as.character(x)
    dir_l <- lapply(seq_along(it), function(i) { z <- it[[i]]
        list(id = z$id, partido = z$partido, titulo = z$titulo, url = z$url,
            lugar = if (is.na(nom[i])) NULL else nom[i],
            coord = if (is.null(co[[i]]))
            NULL else list(lat = co[[i]]$lat, lon = co[[i]]$lon,
                qid = co[[i]]$qid),
            estado = z$estado, inicio = fmt(z$inicio), aprox = z$aprox,
            caduca = fmt(as.POSIXct(z$inicio, tz = "UTC") + .DIRECTO_H * 3600),
            origen = z$origen,
            regla = paste0("regla:directo-v1 (", z$regla_in, ")"),
            verificado = FALSE) })
    o <- order(vapply(dir_l, function(z) z$estado != "en directo", NA),
        vapply(dir_l, function(z) z$inicio, ""))
    res <- list(generado = ahora_utc, regla = "regla:directo-v1",
        directos = dir_l[o], pendientes = pend,
        tv = list(nombre = "RTVE Canal 24 Horas",
            url = paste0("https://www.rtve.es/play/videos/directo/canales-line",
                          "ales/24h/")))
    for (d in c(dir, if (!is.null(salida_extra) && dir.exists(salida_extra))
        salida_extra)) {
        if (!dir.exists(d)) next
        tmp <- file.path(d, ".directo.json.tmp")
        jsonlite::write_json(res, tmp, auto_unbox = TRUE, null = "null",
            digits = NA)
        file.rename(tmp, file.path(d, "directo.json"))
    }
    invisible(res)
}
