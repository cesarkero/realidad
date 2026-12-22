# =============================================================================
# programas_enlaces.R — dos enlaces por programa electoral (2026-12-20)
# `url_original` (la del partido) y `url_archivo` (Internet Archive), para que
# la página Programas no dependa solo de Wayback. Se añaden a los JSON de
# web/datos/programas/ sin tocar el resto del fichero. Autoría:
# regla:programa-enlaces-v1 (sin verificar).
# =============================================================================

.WB <- "^https?://web\\.archive\\.org/web/[0-9a-z_]+/"

#' Captura de Wayback de una URL, con caché en data/programas/enlaces_archivo.csv
#' (una consulta a la API de disponibilidad por URL, con pausa y el
#' User-Agent del proyecto; si la API falla se anota «sin_respuesta» y se
#' reintenta la próxima vez). Devuelve la URL de la captura o NA.
#' `fecha` (AAAA-MM-DD, la de la elección): pide la captura más cercana a esa
#' fecha, no la última, que puede ser otra versión del PDF (2026-12-20).
#' @noRd
.wayback_de <- function(url, cache, fecha = NA_character_) {
    fr <- if (is.na(fecha)) "sin_fecha" else gsub("-", "", fecha)
    ok_c <- cache$estado %in% c("hallada", "sin_captura") &
        cache$fecha_ref %in% fr
    if (url %in% cache$url_original[ok_c]) {
        return(list(u = cache$url_archivo[match(url, cache$url_original)],
            cache = cache))
    }
    Sys.sleep(2)
    r <- tryCatch(
        httr2::request("https://archive.org/wayback/available") |>
            httr2::req_url_query(url = url,
                timestamp = if (fr != "sin_fecha") fr else NULL) |>
            httr2::req_user_agent("realidad-proyecto/0.1 (investigacion)") |>
            httr2::req_timeout(30) |> httr2::req_perform() |>
            httr2::resp_body_json(),
        error = function(e) NULL)
    if (is.null(r)) {
        est <- "sin_respuesta"; u <- NA_character_
    } else {
        s <- r$archived_snapshots$closest
        ok <- !is.null(s) && isTRUE(s$available)
        est <- if (ok) "hallada" else "sin_captura"
        u <- if (ok) sub("^http://", "https://", s$url) else NA_character_
    }
    cache <- cache[cache$url_original != url, ]
    cache <- rbind(cache, data.frame(url_original = url, url_archivo = u,
        estado = est, comprobado_en = format(Sys.time(), "%Y-%m-%d"),
        fecha_ref = fr))
    list(u = u, cache = cache)
}

#' Añade url_original y url_archivo a los JSON de programas
#' @param consultar si TRUE, pregunta a la API de Wayback por los programas
#'   que solo tienen la URL del partido
#' @export
programas_enlaces <- function(con, dir = "web/datos", consultar = TRUE) {
    d <- file.path(dir, "programas")
    f_cache <- "data/programas/enlaces_archivo.csv"
    cache <- if (file.exists(f_cache)) utils::read.csv(f_cache,
        stringsAsFactors = FALSE) else data.frame(url_original = character(),
        url_archivo = character(), estado = character(),
        comprobado_en = character(), fecha_ref = character())
    # cachés anteriores al 2026-12-20 no guardaban la fecha: se vuelven a pedir
    if (is.null(cache$fecha_ref)) cache$fecha_ref <- NA_character_
    cache$fecha_ref <- as.character(cache$fecha_ref)
    fu <- DBI::dbGetQuery(con, "SELECT f.url_original, f.url_wayback,
        COALESCE(f.url_wayback, f.url_original) AS u, p.fecha_eleccion
        FROM programa_electoral p JOIN fuente f ON f.id = p.fuente_id")
    fs <- setdiff(list.files(d, "\\.json$", full.names = TRUE),
        file.path(d, c("indice.json", "estado_29n.json")))
    res <- character()
    for (f in fs) {
        x <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"),
            collapse = "\n")
        m <- regmatches(x, regexec('"programa_url":("(?:[^"\\\\]|\\\\.)*"|null)', x,
            perl = TRUE))[[1]]
        if (length(m) < 2) next
        u <- jsonlite::fromJSON(m[2])
        orig <- arch <- NA_character_
        if (!is.na(u)) {
            k <- match(u, fu$u)
            if (!is.na(k)) { orig <- fu$url_original[k]; arch <- fu$url_wayback[k] }
            else if (grepl(.WB, u)) arch <- u
            else orig <- u
            if (isTRUE(grepl(.WB, orig))) { arch <- orig; orig <- NA_character_ }
            if (is.na(orig) && isTRUE(grepl(.WB, arch)))
                orig <- sub(.WB, "", arch)
            if (is.na(arch) && !is.na(orig)) {
                fe <- fu$fecha_eleccion[match(orig, fu$url_original)]
                if (is.na(fe) && !is.na(k)) fe <- fu$fecha_eleccion[k]
                fr <- if (is.na(fe)) "sin_fecha" else gsub("-", "", fe)
                ok <- cache$estado == "hallada" & cache$fecha_ref %in% fr
                h <- match(orig, cache$url_original[ok])
                if (!is.na(h)) arch <- cache$url_archivo[ok][h]
                else if (consultar) {
                    w <- .wayback_de(orig, cache, fe)
                    cache <- w$cache
                    arch <- w$u
                }
            }
        }
        j <- function(v) if (is.na(v)) "null" else as.character(
            jsonlite::toJSON(v, auto_unbox = TRUE))
        x <- sub(',"url_original":("(?:[^"\\\\]|\\\\.)*"|null),"url_archivo":("(?:[^"\\\\]|\\\\.)*"|null)', "", x, perl = TRUE)
        nuevo <- sprintf('%s,"url_original":%s,"url_archivo":%s', m[1], j(orig), j(arch))
        x <- sub(m[1], nuevo, x, fixed = TRUE)
        writeLines(x, f, useBytes = TRUE)
        res <- c(res, paste0(!is.na(orig), !is.na(arch)))
    }
    dir.create(dirname(f_cache), showWarnings = FALSE, recursive = TRUE)
    utils::write.csv(cache, f_cache, row.names = FALSE)
    message("Enlaces de programas (original+archivo): ",
        paste(names(table(res)), table(res), collapse = " · "))
    invisible(table(res))
}
