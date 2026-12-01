# =============================================================================
# obra_prensa.R  —  Columnas y tribunas de opinión firmadas por cargos públicos
#
# Lee cada día los feeds de las secciones de opinión de los medios
# (modelo/obra/columnas_feeds.csv), archiva el XML con su sha256 y guarda en
# `obra` las piezas cuya firma es una persona de la base:
#   nombre_completo  la firma es su nombre y sus dos apellidos;
#   nombre_corto     nombre y primer apellido, solo si nadie más en la base se
#                    llama así (se publica avisando: podría ser un homónimo
#                    ajeno a la política).
# Solo título, fecha, medio y enlace: el texto se lee en el original.
# Los feeds dan las últimas piezas, así que esto recoge de hoy en adelante.
# =============================================================================

.sin_tildes <- function(x) tolower(iconv(x, "UTF-8", "ASCII//TRANSLIT"))

# Firmas posibles de cada persona: «Nombre Apellido1 Apellido2» y, si es
# única, «Nombre Apellido1» (a partir del nombre de catálogo del Congreso)
.firmas_personas <- function(con) {
    d <- DBI::dbGetQuery(con, "SELECT DISTINCT ente_id, valor
        FROM ente_identificador
        WHERE sistema IN ('congreso_diputado', 'senado_senador')")
    p <- strsplit(d$valor, ",\\s*")
    ok <- lengths(p) == 2
    d <- d[ok, ]
    p <- p[ok]
    nombre <- trimws(vapply(p, `[`, "", 2))
    ape <- trimws(vapply(p, `[`, "", 1))
    completo <- paste(nombre, ape)
    ape1 <- vapply(strsplit(ape, "\\s+"), function(w) {
        k <- 1
        while (k < length(w) && tolower(w[k]) %in%
            c("de", "del", "la", "las", "los", "y", "i")) k <- k + 1
        paste(w[seq_len(k)], collapse = " ")
    }, "")
    corto <- paste(nombre, ape1)
    # Nombre compuesto: muchas veces se usa solo el segundo («María Valentina» →
    # «Valentina Martínez Ferro»)
    nn <- strsplit(nombre, "\\s+")
    dos_n <- lengths(nn) == 2
    segundo <- vapply(nn, function(w) w[length(w)], "")
    f <- rbind(
        data.frame(firma = .sin_tildes(completo), ente_id = d$ente_id,
            tipo = "nombre_completo"),
        data.frame(firma = .sin_tildes(paste(segundo, ape))[dos_n],
            ente_id = d$ente_id[dos_n], tipo = "nombre_completo"),
        data.frame(firma = .sin_tildes(corto), ente_id = d$ente_id,
            tipo = "nombre_corto")
    )
    f <- f[!duplicated(f[, c("firma", "ente_id")]), ]
    # una firma que valga para dos personas distintas no se usa
    n <- tapply(f$ente_id, f$firma, function(x) length(unique(x)))
    f <- f[n[f$firma] == 1, ]
    f[order(f$tipo != "nombre_completo"),
        ][!duplicated(f$firma[order(f$tipo != "nombre_completo")]), ]
}

#' Columnas y tribunas de opinión de las personas de la base
#'
#' @param feeds CSV con `id`, `medio`, `url_feed`.
#' @return Número de piezas nuevas (invisible).
#' @export
obra_columnas <- function(con, feeds = "modelo/obra/columnas_feeds.csv",
    dir = "fuentes/OBRA/prensa") {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    fe <- utils::read.csv(feeds, colClasses = "character", encoding = "UTF-8")
    fi <- .firmas_personas(con)
    nuevas <- 0L
    leidas <- 0L
    for (k in seq_len(nrow(fe))) {
        r <- tryCatch(
            httr2::request(fe$url_feed[k]) |>
                httr2::req_user_agent(.UA_PROYECTO) |>
                httr2::req_timeout(60) |> httr2::req_retry(max_tries = 2) |>
            httr2::req_perform(),
            error = function(e) {
                message("Columnas ", fe$id[k], ": ", conditionMessage(e))
                NULL
            }
        )
        if (is.null(r)) next
        ruta <- file.path(dir,
            sprintf("%s_%s.xml", fe$id[k], format(Sys.time(), "%Y%m%d%H%M%S")))
        writeBin(httr2::resp_body_raw(r), ruta)
        x <- tryCatch(xml2::read_xml(ruta), error = function(e) NULL)
        if (is.null(x)) next
        xml2::xml_ns_strip(x)
        it <- xml2::xml_find_all(x, "//item")
        txt <- function(xp) vapply(it, function(n) {
            v <- xml2::xml_text(xml2::xml_find_first(n, xp))
            if (is.na(v)) NA_character_ else trimws(v)
        }, "")
        # por nombre local: con prefijo (dc:creator) xml_ns_strip() no basta
        a <- data.frame(
            titulo = txt("./title"), url = txt("./link"),
            autor = txt("./*[local-name()='creator']"),
            autor2 = txt("./author"), fecha = .iso_utc(txt("./pubDate"))
        )
        a$autor[is.na(a$autor)] <- a$autor2[is.na(a$autor)]
        leidas <- leidas + nrow(a)
        # una pieza puede tener varias firmas («A y B», «A, B»)
        filas <- list()
        for (i in which(!is.na(a$autor) & !is.na(a$url))) {
            for (f in trimws(strsplit(a$autor[i], ",|\\s+y\\s+|;")[[1]])) {
                m <- fi[fi$firma == .sin_tildes(f), ]
                if (nrow(m)) filas[[length(filas) + 1]] <- data.frame(
                    ente_id = m$ente_id[1], coincidencia = m$tipo[1],
                    nombre_registro = f,
                    titulo = a$titulo[i], url = a$url[i], fecha = a$fecha[i]
                )
            }
        }
        if (!length(filas)) next
        f <- do.call(rbind, filas)
        # solo con algo más que el nombre (regla:firma-ente-v1 de
        # opinion.R)
        f <- f[!is.na(.firma_ente_valida(con, f$nombre_registro, f$ente_id,
            rep(fe$medio[k], nrow(f)), f$fecha)), ]
        if (!nrow(f)) next
        ya <- DBI::dbGetQuery(con, sprintf(
            paste0("SELECT ente_id || '|' || registro AS k FROM obra WHERE ",
                "fuente = 'prensa' AND registro IN (%s)"),
            .lista_sql(f$url)
        ))$k
        f <- f[!paste(f$ente_id, f$url, sep = "|") %in% ya, ]
        if (!nrow(f)) next
        sha <- digest::digest(file = ruta, algo = "sha256")
        .transaccion(con, DBI::dbAppendTable(con, "obra", data.frame(
            id = vapply(seq_len(nrow(f)), function(j) nuevo_id("obr"), ""),
            ente_id = f$ente_id, fuente = "prensa",
            registro = f$url, tipo = "columna", titulo = f$titulo,
            anio = substr(f$fecha, 1, 4), fecha = f$fecha,
            editorial = fe$medio[k], rol = "autor",
            nombre_registro = f$nombre_registro, coincidencia = f$coincidencia,
            estado = "candidata", url = f$url, ruta_xml = normalizePath(ruta),
            sha256_xml = sha, descubierto_en = .ahora()
        )))
        nuevas <- nuevas + nrow(f)
    }
    .historial(con, "obra", "*", "obra_columnas",
        list(feeds = nrow(fe), piezas_leidas = leidas, nuevas = nuevas))
    message(sprintf(paste0("Columnas: %d piezas leídas en %d feeds · %d ",
        "firmadas por personas de la base"), leidas, nrow(fe), nuevas))
    invisible(nuevas)
}
