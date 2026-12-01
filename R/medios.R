# =============================================================================
# medios.R  —  Medios, radio, YouTube y canales propios: descubrimiento
#
# 1. Canales: modelo/medios/canales.csv (versionado) → tabla canal.
#    Solo entra como «activo» un canal cuya oficialidad se comprobó
#    (comprobado_via: p.ej. la web del partido que enlaza al canal).
# 2. Descubrir: lee el feed de cada canal (Atom de YouTube, RSS de podcast)
#    y guarda cada elemento nuevo como `pieza`, con los metadatos que da el
#    propio canal. El feed de YouTube solo trae los 15 últimos vídeos: hay
#    que ejecutarlo a diario para no perder nada.
# 3. Clasificar (deterministas, en CSV editables):
#      tipo_pieza.csv → entrevista, rueda de prensa, debate... por el título
#      claves de entes → diputados de la legislatura en curso por su nombre
#      exacto, más alias.csv para nombres cortos inequívocos («Feijóo»)
#
# Una pieza no es una fuente ni una declaración: es una cola de trabajo para
# decidir qué capturar. Quién habla y qué dice sale después del audio
# original, transcrito como candidato y verificado por una persona.
#
# API pública:
#   canales_leer()          →  data.frame validado
#   canales_sincronizar()   →  CSV → tabla canal (altas y cambios, con
#   historial)
#   medios_claves()         →  claves de nombre → ente
#   medios_descubrir()      →  feeds → piezas nuevas (+ entes mencionados)
#   medios_menciones_recalcular() → menciones de todas las piezas, de nuevo
#   pieza_marcar()          →  pendiente → capturar / descartada
#   medios_historico()      →  archivo completo de cada canal (YouTube con
#   yt-dlp, RTVE y Atresplayer por su API)
# =============================================================================

.CANAL_COLUMNAS <- c(
    "id", "plataforma", "nombre", "url", "feed", "ente", "ente_tipo",
    "propio", "comprobado_via", "estado", "notas"
)

.CANAL_ORIGEN <- c(
    youtube = "youtube", podcast = "podcasts_rss", x = "x",
    bluesky = "bluesky", mastodon = "mastodon"
)

#' Leer y validar el catálogo de canales
#'
#' @param ruta Ruta de `canales.csv`.
#' @return data.frame con todas las columnas como texto (vacío = `""`).
#' @export
canales_leer <- function(ruta = "modelo/medios/canales.csv") {
    df <- utils::read.csv(ruta,
        colClasses = "character", na.strings = character(0),
        encoding = "UTF-8", check.names = FALSE
    )
    faltan <- setdiff(.CANAL_COLUMNAS, names(df))
    if (length(faltan)) stop(
        "Faltan columnas en ", ruta, ": ", paste(faltan, collapse = ", ")
    )

    errores <- character(0)
    if (anyDuplicated(df$id))
        errores <- c(
            errores,
            paste(
                "id duplicado:",
                paste(unique(df$id[duplicated(df$id)]), collapse = ", ")
            )
        )
    if (anyDuplicated(df$url))
        errores <- c(
            errores,
            paste(
                "url duplicada:",
                paste(unique(df$url[duplicated(df$url)]), collapse = ", ")
            )
        )
    malos <- df$id[!grepl("^[a-z0-9_]+$", df$id)]
    if (length(malos)) errores <- c(
        errores, paste("id no válido:", paste(malos, collapse = ", "))
    )
    malos <- df$id[!df$estado %in% c("activo", "pendiente", "baja")]
    if (length(malos)) errores <- c(
        errores, paste("estado no válido:", paste(malos, collapse = ", "))
    )
    malos <- df$id[df$estado == "activo" & !nzchar(df$comprobado_via)]
    if (length(malos)) errores <- c(
        errores,
        paste("activo sin comprobado_via:", paste(malos, collapse = ", "))
    )
    if (length(errores)) stop(paste(errores, collapse = "\n"))
    df
}

#' Volcar el catálogo de canales a la base
#'
#' El ente de cada canal se busca por nombre exacto y se crea (con
#' `ente_tipo`) si no existe, como en [origenes_sincronizar()].
#' @export
canales_sincronizar <- function(con, ruta = "modelo/medios/canales.csv") {
    df <- canales_leer(ruta)
    vac <- function(x) if (nzchar(x)) x else NA_character_
    campos <- c(
        "plataforma", "nombre", "url", "url_feed", "origen_id", "ente_id",
        "propio", "comprobado_via", "estado", "notas"
    )
    origenes <- DBI::dbGetQuery(con, "SELECT id FROM origen")$id

    acciones <- character(nrow(df))
    .transaccion(con, for (i in seq_len(nrow(df))) {
        r <- df[i, ]
        o <- if (grepl("rtve\\.es/api/", r$feed)) "rtve" else unname(
            .CANAL_ORIGEN[r$plataforma]
        )
        fila <- list(
            plataforma = r$plataforma, nombre = r$nombre, url = r$url,
            url_feed = vac(r$feed),
            origen_id = if (!is.na(o) && o %in% origenes) o else NA_character_,
            ente_id = .origen_ente(con, r$ente, r$ente_tipo),
            propio = as.integer(r$propio == "1"),
            comprobado_via = vac(
                r$comprobado_via
            ), estado = r$estado, notas = vac(r$notas)
        )
        previo <- DBI::dbGetQuery(
            con, "SELECT * FROM canal WHERE id = ?", params = list(r$id)
        )
        if (!nrow(previo)) {
            .insertar(
                con, "canal",
                c(list(id = r$id), fila, list(sincronizado_en = .ahora()))
            )
            acciones[i] <- "alta"
            next
        }
        cambiados <- campos[!mapply(
            identical,
            lapply(
                fila[campos], function(x) if (is.na(x)) NA else as.character(x)
            ),
            lapply(
                previo[1, campos],
                function(x) if (is.na(x)) NA else as.character(x)
            )
        )]
        if (length(cambiados)) {
            DBI::dbExecute(con, sprintf(
                "UPDATE canal SET %s, sincronizado_en = ? WHERE id = ?",
                paste0(cambiados, " = ?", collapse = ", ")
            ),
            params = c(unname(fila[cambiados]), list(.ahora(), r$id))
            )
            .historial(con, "canal", r$id, "cambio", fila[cambiados])
            acciones[i] <- "cambio"
        } else acciones[i] <- "igual"
    })
    message(
        "Canales: ",
        paste(
            sprintf("%s %d", names(table(acciones)), table(acciones)),
            collapse = ", "
        )
    )
    invisible(data.frame(id = df$id, accion = acciones))
}

#' Claves de nombre para detectar menciones de entes
#'
#' De cada diputado con mandato desde `desde` (por defecto todas las
#' legislaturas, para etiquetar también el archivo antiguo; identificador del
#' Congreso
#' «Apellidos, Nombre») salen tres claves: nombre completo, «Nombre
#' Apellido1» (solo si ese apellido no es frecuente) y «Apellido1 Apellido2».
#' Las claves que comparten dos personas
#' se descartan. Se añaden los alias manuales de `alias.csv`.
#'
#' @return data.frame `clave`, `ente_id`, `via` (auto / alias).
#' @export
medios_claves <- function(
    con, desde = "1977-01-01", alias = "modelo/medios/alias.csv"
) {
    d <- DBI::dbGetQuery(con, "SELECT DISTINCT i.ente_id, i.valor
        FROM ente_identificador i
        JOIN ente_vinculo v ON v.ente_a = i.ente_id AND v.tipo = 'diputado'
        WHERE i.sistema = 'congreso_diputado' AND (v.hasta IS NULL OR v.hasta
            >= ?)",
        params = list(desde)
    )
    partes <- strsplit(d$valor, ",\\s*")
    ape <- vapply(partes, `[`, "", 1)
    nom <- vapply(partes, function(p) if (length(p) > 1) p[2] else "", "")
    # El Congreso deja la partícula tras el nombre («Fernando Alonso, Daniel
    # de»):
    # va con el primer apellido («Daniel de Fernando Alonso»), no con el nombre
    pt <- ifelse(grepl(
        "(?i)\\s(de|del|de la|de las|de los)$", nom, perl = TRUE
    ),
    sub(
        "(?i)^.*?\\s((de|del|de la|de las|de los))$", "\\1", nom, perl = TRUE
    ), ""
    )
    nom <- trimws(substr(nom, 1, nchar(nom) - nchar(pt)))
    con_pt <- nzchar(pt)
    junta <- function(...) trimws(gsub("\\s+", " ", paste(...)))
    ap <- strsplit(ape, "\\s+")
    # «Illa i Roca», «Ortega y Gasset»: la conjunción
    # entre los dos apellidos no es un apellido; sin ella salen las claves
    # cortas («Salvador Illa»). Antes, 146 de 153 fichas así no tenían
    # ninguna mención.
    ap <- lapply(ap, function(a)
        if (length(a) == 3 && tolower(a[2]) %in% c("i", "y")) a[-2] else a)
    # «Apellido1» no siempre es una palabra («de la Iglesia»): solo se usan
    # las claves cortas cuando hay exactamente dos apellidos de una palabra.
    dos <- lengths(ap) == 2
    # Las claves cortas con un primer apellido frecuente («Antonio Martínez»)
    # nombran a demasiada gente: frecuente = 5 o más diputados históricos.
    todos <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT valor FROM ente_identificador ",
            "WHERE sistema = 'congreso_diputado'"
        )
    )$valor
    frec <- table(sub("[ ,].*", "", todos))
    corto <- dos & !vapply(ap, `[`, "", 1) %in% names(frec)[frec >= 5]
    # Solo los apellidos («Fernando Alonso») se leen como nombre y apellido de
    # otra persona si el primero es también nombre de pila (3 o más diputados
    # históricos se llaman así): entonces no se usan como clave
    pila <- table(sub(
        "\\s.*", "", trimws(sub("^[^,]*,\\s*", "", todos[grepl(",", todos)]))
    ))
    solo_ape <- dos & !vapply(ap, `[`, "", 1) %in% names(pila)[pila >= 3]
    # Con partícula, solo los apellidos tampoco: «de Fernando Alonso» está en
    # «la carrera de Fernando Alonso»
    solo_ape <- solo_ape & !con_pt
    cl <- rbind(
        data.frame(
            clave = junta(nom, pt, ape), ente_id = d$ente_id, via = "auto"
        ),
        data.frame(
            clave = junta(nom[corto], pt[corto], vapply(ap[corto], `[`, "", 1)),
            ente_id = d$ente_id[corto], via = "auto"
        ),
        data.frame(
            clave = ape[solo_ape], ente_id = d$ente_id[solo_ape],
            via = "apellidos"
        )
    )
    cl <- unique(cl[nzchar(nom[match(cl$ente_id, d$ente_id)]), ])
    amb <- unique(cl$clave[
        duplicated(cl$clave) &
            !duplicated(cl[, c("clave", "ente_id")])
    ])
    cl <- cl[!cl$clave %in% amb, ]
    # nombre de pila de cada diputado: .menciones() lo usa con las claves de
    # solo apellidos
    cl$pila <- nom[match(cl$ente_id, d$ente_id)]
    # Solo los apellidos tampoco valen si otra persona de la base (no solo
    # diputados) lleva esos dos apellidos con otro nombre de pila: «Rodríguez
    # López» es Mª Dolores (diputada) y Julio. Si comparten un nombre
    # («Carmen» en «María del Carmen Calvo Poyato») es la misma persona en otra
    # ficha.
    pn <- DBI::dbGetQuery(
        con,
        "SELECT id, nombre FROM ente WHERE tipo = 'persona' AND es_ejemplo = 0"
    )
    comunes <- c(
        "de", "del", "la", "las", "los", "y", "i", "maría", "mª", "m.", "josé",
        "jose"
    )
    palabras <- function(x) setdiff(
        tolower(strsplit(trimws(x), "\\s+")[[1]]), comunes
    )
    ia <- which(cl$via == "apellidos")
    otra <- vapply(ia, function(i) {
        k <- grepl(cl$clave[i], pn$nombre, fixed = TRUE) & pn$id != cl$ente_id[
            i
        ]
        if (!any(k)) return(FALSE)
        ya <- pn$nombre[k][grepl(
            paste0("(?<![\\p{L}-])\\Q", cl$clave[i], "\\E(?![\\p{L}-])"),
            pn$nombre[k], perl = TRUE
        )]
        mio <- palabras(cl$pila[i])
        any(vapply(
            ya,
            function(n) !length(intersect(
                palabras(sub(cl$clave[i], "", n, fixed = TRUE)), mio
            )),
            NA
        ))
    }, NA)
    if (any(otra)) cl <- cl[-ia[otra], ]
    # activos de VERDAD (personas sin cargo con gran altavoz): su nombre
    # completo
    if (file.exists("modelo/verdad/activos.csv")) {
        ac <- utils::read.csv(
            "modelo/verdad/activos.csv", encoding = "UTF-8"
        )$nombre
        ia <- DBI::dbGetQuery(
            con,
            sprintf(
                paste0(
                    "SELECT id, nombre FROM ente WHERE ",
                    "tipo = 'persona' AND nombre IN ", "(%s)"
                ),
                .lista_sql(ac)
            )
        )
        if (nrow(ia)) cl <- rbind(
            cl[!cl$clave %in% ia$nombre, ],
            data.frame(
                clave = ia$nombre, ente_id = ia$id, via = "activo",
                pila = NA_character_
            )
        )
    }
    # fichas dadas por regla:personas-prensa-v1 (R/personas_prensa.R): su
    # nombre completo, que es la etiqueta de Wikidata con que la prensa las
    # nombra
    pp <- DBI::dbGetQuery(con, "SELECT id, nombre FROM ente
        WHERE tipo = 'persona' AND creado_por LIKE 'regla:personas-prensa%'")
    if (nrow(pp)) cl <- rbind(
        cl[!cl$clave %in% pp$nombre, ],
        data.frame(clave = pp$nombre, ente_id = pp$id, via = "prensa",
            pila = NA_character_)
    )

    if (file.exists(alias)) {
        a <- utils::read.csv(
            alias, colClasses = "character", encoding = "UTF-8"
        )
        ids <- DBI::dbGetQuery(con, sprintf(
            "SELECT id, nombre FROM ente WHERE nombre IN (%s)",
            .lista_sql(a$ente)
        ))
        if (anyDuplicated(ids$nombre)) stop(
            "Alias con nombre de ente ambiguo: ",
            paste(unique(ids$nombre[duplicated(ids$nombre)]), collapse = ", ")
        )
        sin <- setdiff(a$ente, ids$nombre)
        if (length(sin)) warning(
            "Alias sin ente: ", paste(sin, collapse = ", ")
        )
        a <- a[a$ente %in% ids$nombre, ]
        cl <- rbind(
            cl[!cl$clave %in% a$alias, ],
            data.frame(
                clave = a$alias, ente_id = ids$id[match(a$ente, ids$nombre)],
                via = "alias", pila = NA_character_
            )
        )
    }
    cl
}

# Reglas de tipo de pieza: primera que casa en el título. Una regla con
# `canales` (ids separados por |) solo se aplica a las piezas de esos canales.
.tipo_pieza <- function(titulos, reglas, canal = NA_character_) {
    tipo <- regla <- rep(NA_character_, length(titulos))
    if (is.null(reglas$canales)) reglas$canales <- ""
    for (k in seq_len(nrow(reglas))) {
        cn <- reglas$canales[k]
        if (
            !is.na(cn) &&
                nzchar(cn) &&
                !canal %in% strsplit(cn, "|", fixed = TRUE)[[1]]
        ) next
        hit <- is.na(tipo) & grepl(
            paste0("(?i)", reglas$patron[k]), titulos, perl = TRUE
        )
        tipo[hit] <- reglas$tipo[k]
        regla[hit] <- reglas$id[k]
    }
    list(tipo = tipo, regla = regla)
}

# Elementos de un feed Atom (YouTube) o RSS 2.0 (podcast).
# → data.frame url, url_media, titulo, descripcion, publicado_en, duracion_s
.feed_items <- function(url_feed) {
    # RTVE: su robots.txt prohíbe /api/ y *.json, pero permite *.rss: el mismo
    # programa en RSS (los últimos episodios, con el MP3 de ztnr.rtve.es)
    if (grepl("rtve\\.es/api/programas/", url_feed)) url_feed <- sub(
        "\\.json$", ".rss", url_feed
    )
    if (grepl("api\\.atresplayer\\.com/", url_feed)) return(
        .atresplayer_items(url_feed)
    )
    if (grepl("api\\.3cat\\.cat/audios", url_feed)) return(
        .api3cat_items(url_feed)
    )
    x <- httr2::request(url_feed) |>
        httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_timeout(60) |>
        httr2::req_retry(max_tries = 3) |>
        httr2::req_perform() |>
        httr2::resp_body_string() |>
        xml2::read_xml()
    xml2::xml_ns_strip(x)
    txt <- function(n, xp) {
        v <- xml2::xml_text(xml2::xml_find_first(n, xp))
        ifelse(is.na(v), NA_character_, trimws(v))
    }
    entradas <- xml2::xml_find_all(x, "//entry")
    if (length(entradas)) {
        return(data.frame(
            url = xml2::xml_attr(
                xml2::xml_find_first(entradas, "./link[@rel='alternate']"),
                "href"
            ),
            url_media = NA_character_, titulo = txt(entradas, "./title"),
            descripcion = txt(
                entradas,
                ".//*[local-name()='group']/*[local-name()='description']"
            ),
            publicado_en = .iso_utc(txt(entradas, "./published")),
            duracion_s = NA_integer_
        ))
    }
    items <- xml2::xml_find_all(x, "//item")
    if (!length(items)) return(NULL)
    dur <- txt(items, "./*[local-name()='duration']")
    media <- xml2::xml_attr(xml2::xml_find_first(items, "./enclosure"), "url")
    # Sin <link> por episodio (p.ej. la SER), la URL estable es el guid si es
    # un enlace y, si no, el propio fichero de audio.
    guid <- txt(items, "./guid")
    data.frame(
        url = ifelse(!is.na(txt(items, "./link")), txt(items, "./link"),
            ifelse(grepl("^https?://", guid), guid, media)
        ),
        url_media = media, titulo = txt(items, "./title"),
        descripcion = gsub("<[^>]+>", " ", txt(items, "./description")),
        publicado_en = .iso_utc(txt(items, "./pubDate")),
        duracion_s = .segundos(dur)
    )
}

# API pública de Atresplayer (plataforma de Atresmedia, enlazada desde
# lasexta.com y antena3.com): capítulos completos de un formato
# (https://api.atresplayer.com/client/v1/row/search?entityType=ATPEpisode&formatId=<id>).
# El listado solo trae un resumen de una frase; la ficha de cada capítulo
# (page/episode/<id>) trae la fecha, la duración y la descripción larga, que
# en los programas de tertulia enumera los bloques del día con el nombre de
# quien habla («Carlos Cué: "…" | Juanma Romero analiza…»). Por eso se pide
# la ficha de cada capítulo del listado: el feed diario pide pocos (size=10).
# Mismas columnas que .feed_items(); como atributo, el total de páginas.
.atresplayer_items <- function(
    url_feed, pagina = NULL, tam = NULL, pausa = 0.5
) {
    pide <- function(u) httr2::request(u) |>
        httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_timeout(60) |>
        httr2::req_retry(max_tries = 3) |>
        httr2::req_perform() |>
        httr2::resp_body_json()
    q <- httr2::request(url_feed)
    if (!is.null(pagina)) q <- httr2::req_url_query(q, page = pagina)
    if (!is.null(tam)) q <- httr2::req_url_query(q, size = tam)
    j <- pide(q$url)
    it <- j$itemRows
    if (!length(it)) return(NULL)
    fila <- function(x) {
        f <- tryCatch(
            {
                Sys.sleep(pausa)
                pide(x$link$href)
            },
            error = function(e) NULL
        )
        ms <- suppressWarnings(as.numeric(f$publicationDate %||% NA))
        data.frame(
            url = paste0("https://www.atresplayer.com", x$link$url),
            url_media = NA_character_, titulo = x$title %||% NA_character_,
            # la ficha larga si la hay; si no, el resumen del listado
            descripcion = gsub(
                "<[^>]+>", " ",
                f$description %||% x$description %||% NA_character_
            ),
            publicado_en = if (is.na(ms)) NA_character_ else
                format(
                    as.POSIXct(ms / 1000, origin = "1970-01-01", tz = "UTC"),
                    "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"
                ),
            duracion_s = as.integer(
                round(suppressWarnings(as.numeric(f$duration %||% NA)))
            )
        )
    }
    d <- do.call(rbind, lapply(it, fila))
    attr(d, "paginas") <- j$pageInfo$totalPages %||% 1L
    d
}

# API pública de 3Cat (api.3cat.cat/audios, la que usa la propia web de
# Catalunya Ràdio; su robots.txt lo permite todo). El pódcast de
# dinamics.3cat.cat no se puede leer: su robots.txt dice «User-agent: *
# Disallow: /». Un elemento por audio del programa: las horas
# completas (CRTAPROG) y los cortes (CRTATALL, CRTASEC), cuya entradeta nombra
# a la mesa («Anàlisi amb Sara González, Toni Bolaño, Pau Llonch i Aitor
# Arriaga»). La URL de la pieza es el MP3 de audios.3catvideos.cat (sin
# robots.txt), la misma que daba el pódcast. Cada respuesta se archiva en
# `dir` con su sha256 (manifiesto.tsv). Mismas columnas que .feed_items().
.api3cat_items <- function(
    url_feed, pagina = NULL, tam = NULL, dir = "fuentes/MEDIOS/3cat"
) {
    q <- httr2::request(url_feed)
    if (!is.null(pagina)) q <- httr2::req_url_query(q, pagina = pagina)
    if (!is.null(tam)) q <- httr2::req_url_query(q, items_pagina = tam)
    r <- q |>
        httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_timeout(60) |>
        httr2::req_retry(max_tries = 3) |>
        httr2::req_perform()
    crudo <- httr2::resp_body_raw(r)
    prog <- sub(".*programaradio_id=([0-9]+).*", "\\1", url_feed)
    if (!is.null(dir)) {
        d <- file.path(dir, paste0("programa_", prog))
        dir.create(d, recursive = TRUE, showWarnings = FALSE)
        f <- file.path(
            d,
            sprintf(
                "%s_p%s.json", format(Sys.time(), "%Y%m%dT%H%M%S"),
                pagina %||% 1
            )
        )
        writeBin(crudo, f)
        cat(
            paste(
                basename(f), digest::digest(file = f, algo = "sha256"), r$url,
                sep = "\t"
            ),
            "\n", file = file.path(d, "manifiesto.tsv"), append = TRUE, sep = ""
        )
    }
    j <- jsonlite::fromJSON(rawToChar(crudo), simplifyVector = FALSE)$resposta
    it <- j$items$item
    if (!length(it)) return(NULL)
    d <- do.call(rbind, lapply(it, function(x) {
        mp3 <- if (length(x$audios)) x$audios[[
            1
        ]
        ]$text %||% NA_character_ else NA_character_
        f <- as.POSIXct(
            x$data_publicacio %||% NA_character_, format = "%d/%m/%Y %H:%M:%S",
            tz = "Europe/Madrid"
        )
        data.frame(
            url = if (is.na(mp3)) NA_character_ else paste0(
                "https://audios.3catvideos.cat/multimedia/", mp3
            ),
            url_media = if (is.na(mp3)) NA_character_ else paste0(
                "https://audios.3catvideos.cat/multimedia/", mp3
            ),
            titulo = x$titol %||% x$permatitle %||% NA_character_,
            descripcion = trimws(
                gsub("<[^>]+>", " ", x$entradeta %||% NA_character_)
            ),
            publicado_en = if (is.na(f)) NA_character_ else format(
                f, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"
            ),
            duracion_s = .segundos(x$durada %||% NA_character_),
            tipus_audio = x$tipus_audio %||% NA_character_
        ) # CRTAPROG = hora completa; CRTATALL/CRTASEC = cortes
    }))
    attr(d, "paginas") <- j$paginacio$total_pagines %||% 1L
    d
}

# Todo el archivo de capítulos de un formato de Atresplayer, página a página.
.atresplayer_listado <- function(url_feed, tam = 100) {
    p0 <- tryCatch(
        .atresplayer_items(url_feed, 0, tam), error = function(e) NULL
    )
    if (is.null(p0)) return(NULL)
    resto <- lapply(seq_len(max(0, attr(p0, "paginas") - 1)), function(k)
        tryCatch(.atresplayer_items(url_feed, k, tam), error = function(e)
            NULL))
    v <- do.call(rbind, c(list(p0), resto))
    v[!duplicated(v$url), ]
}

#' Archivo de clips de las webs de laSexta y Antena 3 (sitemaps de vídeo)
#'
#' Atresplayer solo guarda un mes de cada programa diario y el RSS de la web,
#' unos 20 clips. Los sitemaps de vídeo mensuales de lasexta.com y
#' antena3.com (desde 2006) listan cada clip con su título («Carlos Cué
#' señala…»), descripción y fecha: dicen quién se sentó en la mesa cada día.
#' Cada clip va al canal web cuya URL es el principio de la del clip. Los
#' sitemaps se archivan en `dir` con su sha256 (en el historial del canal);
#' los de meses cerrados no se vuelven a descargar.
#' @param desde,hasta Meses «AAAA-MM».
#' @export
medios_sitemaps_video <- function(
    con, desde = format(Sys.Date() - 365, "%Y-%m"),
    hasta = format(Sys.Date(), "%Y-%m"), dir = "fuentes/MEDIOS/sitemaps",
    claves = medios_claves(con), pausa = 3, sitios_solo = NULL,
    reglas = utils::read.csv("modelo/medios/tipo_pieza.csv",
        colClasses = "character", encoding = "UTF-8"
    )
) {
    cs <- DBI::dbGetQuery(con, "SELECT id, url
        FROM canal
        WHERE estado = 'activo' AND plataforma = 'web' AND (url LIKE
            'https://www.lasexta.com/programas/%' OR url LIKE
            'https://www.antena3.com/programas/%' OR url LIKE
            'https://www.telemadrid.es/programas/%')")
    # Telemadrid: sitemaps de contenidos mensuales con la ficha de
    # vídeo de cada clip (robots.txt los publica; solo prohíbe /api/); su mes
    # lleva dos cifras.
    sitios <- c(
        lasexta = "https://www.lasexta.com/sitemaps/video_%d_%d.xml",
        antena3 = "https://www.antena3.com/sitemaps/video_%d_%d.xml",
        telemadrid = paste0("https://www.telemadrid.es/telemadrid_sitemap_cont",
                             "ents_%d_%02d.xml")
    )
    # solo los sitios con algún canal activo
    sitios <- sitios[vapply(
        names(sitios),
        function(s) any(grepl(paste0("www\\.", s, "\\."), cs$url)), NA
    )]
    # archivo antiguo de un sitio
    if (!is.null(sitios_solo)) sitios <- sitios[names(sitios) %in% sitios_solo]
    meses <- seq(
        as.Date(paste0(desde, "-01")), as.Date(paste0(hasta, "-01")),
        by = "month"
    )
    mes_actual <- format(Sys.Date(), "%Y-%m")
    cdata <- function(x) trimws(gsub("^<!\\[CDATA\\[|\\]\\]>$", "", trimws(x)))
    res <- list()
    for (s in names(sitios)) for (m in as.character(meses)) {
        a <- as.integer(substr(m, 1, 4))
        mm <- as.integer(substr(m, 6, 7))
        ruta <- file.path(dir, s, sprintf("video_%d_%02d.xml", a, mm))
        if (!file.exists(ruta) || substr(m, 1, 7) == mes_actual) {
            dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
            Sys.sleep(pausa)
            r <- tryCatch(
                httr2::request(sprintf(sitios[[s]], a, mm)) |>
                    httr2::req_user_agent(.UA_PROYECTO) |>
                    httr2::req_timeout(120) |> httr2::req_retry(
                        max_tries = 3
                    ) |> httr2::req_perform(),
                error = function(e) NULL
            )
            if (is.null(r)) {
                message("Sin sitemap: ", s, " ", m)
                next
            }
            writeBin(httr2::resp_body_raw(r), ruta)
        }
        x <- xml2::read_xml(ruta)
        u <- xml2::xml_find_all(x, "//*[local-name()='url']")
        if (!length(u)) next
        txt <- function(campo) vapply(u, function(n)
            xml2::xml_text(xml2::xml_find_first(
                n, sprintf(".//*[local-name()='%s']", campo)
            )), "")
        it <- data.frame(
            url = txt("loc"), url_media = NA_character_, titulo = cdata(
                txt("title")
            ),
            descripcion = cdata(txt("description")), publicado_en = .iso_utc(
                txt("publication_date")
            ),
            duracion_s = as.integer(
                round(suppressWarnings(as.numeric(txt("duration"))))
            )
        )
        # entradas sin ficha de vídeo (Telemadrid)
        it <- it[!is.na(it$titulo) & nzchar(it$titulo), ]
        sha <- digest::digest(file = ruta, algo = "sha256")
        for (k in seq_len(nrow(cs))) {
            p <- it[startsWith(it$url, cs$url[k]), ]
            if (!nrow(p)) next
            g <- .guardar_piezas(
                con, cs$id[k], p, claves, reglas, accion = "sitemap"
            )
            if (g$nuevas) .historial(
                con, "canal", cs$id[k], "sitemap_archivado",
                list(
                    sitemap = basename(ruta), sitio = s, sha256 = sha,
                    nuevas = g$nuevas
                )
            )
            res[[length(res) + 1]] <- data.frame(
                canal = cs$id[k], mes = substr(m, 1, 7), clips = nrow(p),
                nuevas = g$nuevas
            )
        }
    }
    r <- do.call(rbind, res)
    if (!is.null(r)) message(sprintf(
        "SITEMAPS: %d clips nuevos en %d canales", sum(r$nuevas),
        length(unique(r$canal))
    ))
    invisible(r)
}

# Fechas de feed (ISO 8601 con zona o RFC 822) → ISO 8601 UTC.
.iso_utc <- function(s) {
    t <- as.POSIXct(
        sub("([+-]\\d\\d):(\\d\\d)$", "\\1\\2", s),
        format = "%Y-%m-%dT%H:%M:%S%z", tz = "UTC"
    )
    falta <- is.na(t) & !is.na(s)
    if (any(falta)) {
        old <- Sys.getlocale("LC_TIME")
        on.exit(Sys.setlocale("LC_TIME", old))
        Sys.setlocale("LC_TIME", "C")
        # RFC 822 admite «GMT»/«UT» en lugar de la diferencia horaria
        t[falta] <- as.POSIXct(
            sub("\\s(GMT|UTC?|Z)$", " +0000", s[falta]),
            format = "%a, %d %b %Y %H:%M:%S %z", tz = "UTC"
        )
    }
    # ISO con fracción de segundo o «Z» (sitemaps de Telemadrid:
    # 2026-10-23T21:29:00.000000Z)
    falta <- is.na(t) & !is.na(s)
    if (any(falta)) {
        s2 <- sub(
            "Z$", "+0000",
            sub("\\.\\d+(?=Z$|[+-]\\d\\d:?\\d\\d$)", "", s[falta], perl = TRUE)
        )
        t[falta] <- as.POSIXct(
            sub("([+-]\\d\\d):(\\d\\d)$", "\\1\\2", s2),
            format = "%Y-%m-%dT%H:%M:%S%z", tz = "UTC"
        )
    }
    ifelse(is.na(t), NA_character_, format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
}

# «hh:mm:ss», «mm:ss» o segundos → segundos.
.segundos <- function(s) {
    vapply(strsplit(ifelse(is.na(s), "", s), ":"), function(p) {
        n <- suppressWarnings(as.numeric(p))
        if (!length(n) || anyNA(n)) NA_integer_ else as.integer(
            sum(n * 60^(rev(seq_along(n)) - 1))
        )
    }, integer(1))
}

# Palabras que pueden ir delante de unos apellidos sin ser otro nombre de pila
.ante_apellidos <- c(
    "a", "al", "ante", "con", "contra", "de", "del", "e", "el", "en", "entre",
    "la", "las", "los", "o", "para", "por", "según", "sin", "sobre", "tras",
    "y", "don", "doña", "sr", "sra", "señor", "señora", "ministro", "ministra",
    "presidente", "presidenta", "vicepresidente", "vicepresidenta", "diputado",
    "diputada", "senador", "senadora", "alcalde", "alcaldesa", "portavoz",
    "secretario", "secretaria", "consejero", "consejera", "conseller",
    "consellera", "líder", "juez", "jueza", "fiscal", "exministro",
    "exministra", "expresidente", "expresidenta", "entrevista", "comparece",
    "dice", "ahora", "finalmente"
)

# ¿Alguna aparición de los apellidos `clave` no va precedida de otro nombre?
# Cuenta si delante no hay palabra en mayúscula, si es una de .ante_apellidos
# o si es parte del nombre de pila propio (`pila`, también «María»/«José»
# de un nombre compuesto o un hipocorístico con sus 4 primeras letras:
# «Juanma» de Juan Manuel). «Heliodoro Rodríguez López» o «Lara García
# Rodríguez» no son la diputada; «Sánchez Pérez-Castejón» no es «Sánchez
# Pérez» (el guion une el apellido).
.apellidos_propios <- function(texto, clave, pila) {
    mio <- tolower(strsplit(ifelse(is.na(pila), "", pila), "\\s+")[[1]])
    mio <- mio[nchar(mio) >= 3]
    vale <- c(
        .ante_apellidos, mio, "maría", "maria", "mª", "m", "josé", "jose", "i"
    )
    vapply(texto, function(tx) {
        pos <- gregexpr(
            paste0("(?<![\\p{L}-])\\Q", clave, "\\E(?![\\p{L}-])"),
            tx, perl = TRUE
        )[[1]]
        if (pos[1] < 0) return(FALSE)
        any(vapply(pos, function(p) {
            antes <- substr(tx, 1, p - 1)
            w <- regmatches(antes, regexpr("\\S+\\s+$", antes))
            # entidades HTML de algunos feeds: «Mar&iacute;a» → «Maria»
            w <- if (length(w)) trimws(gsub(
                "^[^\\p{L}]+",
                "",
                gsub("&(\\p{L})[a-z]+;", "\\1", w, perl = TRUE),
                perl = TRUE
            )) else ""
            # con puntuación detrás («Andalucía, Moreno Bonilla»; «Bruselas.»)
            # no es
            # parte del nombre; una inicial («F.») sí
            fin <- grepl("[^\\p{L}.]$", w, perl = TRUE) || grepl(
                "\\p{L}{2,}\\.$",
                w, perl = TRUE
            )
            w <- sub("\\.$", "", w)
            !nzchar(w) || fin || !grepl("^\\p{Lu}", w, perl = TRUE) || tolower(
                w
            ) %in% vale ||
                (
                    nchar(w) >= 4 &&
                        substr(tolower(w), 1, 4) %in% substr(mio, 1, 4)
                )
        }, NA))
    }, NA, USE.NAMES = FALSE)
}

# Entes mencionados: coincidencia exacta de la clave como palabra completa.
# Las claves de solo apellidos (via «apellidos») pasan además por
# .apellidos_propios().
.menciones <- function(piezas, claves) {
    out <- list()
    for (campo in c("titulo", "descripcion")) {
        texto <- ifelse(is.na(piezas[[campo]]), "", piezas[[campo]])
        for (k in seq_len(nrow(claves))) {
            # búsqueda literal (rápida) y, solo en los aciertos, palabra
            # completa
            pre <- grepl(claves$clave[k], texto, fixed = TRUE)
            if (!any(pre)) next
            hit <- pre
            hit[pre] <- grepl(
                paste0("(?<!\\p{L})\\Q", claves$clave[k], "\\E(?!\\p{L})"),
                texto[pre], perl = TRUE
            )
            if (identical(claves$via[k], "apellidos") && any(hit))
                hit[hit] <- .apellidos_propios(
                    texto[hit], claves$clave[k], claves$pila[k]
                )
            if (any(hit)) out[[length(out) + 1]] <- data.frame(
                pieza_id = piezas$id[hit], ente_id = claves$ente_id[
                    k
                ], campo = campo, clave = claves$clave[k]
            )
        }
    }
    m <- do.call(rbind, out)
    if (is.null(m)) return(NULL)
    m <- m[order(m$campo != "titulo"), ] # si sale en ambos, cuenta el título
    m[!duplicated(m[, c("pieza_id", "ente_id")]), ]
}

# Guarda como piezas los elementos `it` (columnas de .feed_items()) que no
# estén ya en la base, con tipo y menciones. Devuelve recuentos.
.guardar_piezas <- function(
    con, canal_id, it, claves, reglas, accion = "descubrimiento"
) {
    it <- it[!is.na(it$url) & !duplicated(it$url), ]
    ya <- DBI::dbGetQuery(
        con,
        sprintf("SELECT url FROM pieza WHERE url IN (%s)", .lista_sql(it$url))
    )$url
    it <- it[!it$url %in% ya, ]
    if (!nrow(it)) return(list(nuevas = 0L, entrevistas = 0L, con_mencion = 0L))
    tp <- .tipo_pieza(it$titulo, reglas, canal_id)
    it$id <- vapply(seq_len(nrow(it)), function(k) nuevo_id("pie"), "")
    m <- .menciones(it, claves)
    .transaccion(con, {
        DBI::dbAppendTable(con, "pieza", data.frame(
            id = it$id, canal_id = canal_id, url = it$url,
            url_media = it$url_media, titulo = it$titulo,
            descripcion = it$descripcion, publicado_en = it$publicado_en,
            duracion_s = it$duracion_s, tipo_pieza = tp$tipo,
            regla_tipo = tp$regla,
            estado = "pendiente", descubierto_en = .ahora()
        ))
        if (!is.null(m)) DBI::dbAppendTable(con, "pieza_ente", m)
        .historial(
            con, "canal", canal_id, accion,
            list(nuevas = nrow(it), con_mencion = length(unique(m$pieza_id)))
        )
    })
    list(
        nuevas = nrow(it), entrevistas = sum(tp$tipo %in% "entrevista"),
        con_mencion = length(unique(m$pieza_id))
    )
}

#' Descubrir piezas nuevas en los feeds de los canales
#'
#' Lee los canales activos y pendientes (los pendientes solo para descubrir:
#' de ellos no se captura nada hasta comprobarlos). Las URL ya vistas se
#' saltan, así que es seguro ejecutarlo a diario.
#'
#' @param canales ids de canal; `NULL` = todos los no dados de baja.
#' @return data.frame por canal: nuevas, entrevistas, con_mencion, error.
#' @export
medios_descubrir <- function(con, canales = NULL, claves = medios_claves(con),
                             reglas = utils::read.csv(paste0("modelo/medios/ti",
                                     "po_pieza.csv"),
                                 colClasses = "character", encoding = "UTF-8"
                             ),
                             pausa = 1) {
    cs <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT id, url_feed FROM canal WHERE ",
            "estado <> 'baja' AND url_feed IS NOT ", "NULL"
        )
    )
    if (!is.null(canales)) cs <- cs[cs$id %in% canales, ]
    res <- list()
    for (i in seq_len(nrow(cs))) {
        it <- tryCatch(
            .feed_items(cs$url_feed[i]), error = function(e) conditionMessage(e)
        )
        if (is.null(it)) it <- "feed sin elementos"
        if (is.character(it)) {
            res[[i]] <- data.frame(
                canal = cs$id[i], nuevas = 0L, entrevistas = 0L,
                con_mencion = 0L, error = it
            )
            next
        }
        g <- .guardar_piezas(con, cs$id[i], it, claves, reglas)
        res[[i]] <- data.frame(
            canal = cs$id[i], nuevas = g$nuevas, entrevistas = g$entrevistas,
            con_mencion = g$con_mencion, error = NA_character_
        )
        Sys.sleep(pausa)
    }
    res <- do.call(rbind, res)
    message(sprintf(
        paste0(
            "Medios: %d piezas nuevas en %d canales ",
            "(%d entrevistas, %d con algún ente) ", "· %d canales con error"
        ),
        sum(res$nuevas), nrow(res), sum(res$entrevistas), sum(
            res$con_mencion
        ), sum(!is.na(res$error))
    ))
    invisible(res)
}

# Duración ISO 8601 de la API (PT1H2M3S) en segundos
.iso_dur <- function(x) {
    vapply(x, function(d) {
        if (is.na(d)) return(NA_integer_)
        n <- function(u) {
            m <- regmatches(d, regexpr(paste0("[0-9]+", u), d))
            if (length(m)) as.integer(sub(u, "", m)) else 0L
        }
        n("H") * 3600L + n("M") * 60L + n("S")
    }, integer(1), USE.NAMES = FALSE)
}

#' Descubrir piezas de los medios por la API de YouTube
#'
#' El RSS de YouTube solo trae los 15 últimos vídeos y no da la duración: un
#' medio grande publica más que eso en un día. Aquí se recorre la lista de
#' subidas de cada canal (1 unidad por 50 vídeos) hasta `desde`, y se piden
#' la duración y la fecha exacta (1 unidad por 50). Sin yt-dlp ni cookies.
#'
#' @param canales ids de canal; `NULL` = los canales de YouTube activos de
#' medios (`ente_tipo` medio).
#' @param desde Fecha (AAAA-MM-DD) hasta la que se retrocede; por defecto, 3
#' días.
#' @param presupuesto Unidades de cuota que puede gastar esta llamada (nunca
#'   más de 9.500 en el día: la cuota de Google es de 10.000).
#' @param historico Recorrido hacia atrás, por tramos: retoma cada canal en la
#'   página donde lo dejó (`<dir>/<canal>.pagina`) y sigue hasta `desde`. En
#'   este modo la duración solo se pide de lo que es programa o entrevista.
#' @export
medios_descubrir_api <- function(
    con, canales = NULL, desde = format(Sys.Date() - 3), presupuesto = 1500,
    historico = FALSE, dir = "fuentes/MEDIOS/listados_api",
    claves = medios_claves(con),
    reglas = utils::read.csv("modelo/medios/tipo_pieza.csv",
        colClasses = "character", encoding = "UTF-8"
    )
) {
    cs <- DBI::dbGetQuery(con, "SELECT c.id, c.url
        FROM canal c
        WHERE c.plataforma = 'youtube' AND c.estado = 'activo' AND c.propio =
            0")
    if (!is.null(canales)) cs <- cs[cs$id %in% canales, ]
    tope <- min(youtube_cuota_hoy(con) + presupuesto, 9500)
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    res <- list()
    # una página de 50: guarda lo nuevo, completa duración y fecha de lo ya
    # visto
    pagina <- function(canal, j) {
        it <- data.frame(
            vid = vapply(j$items, function(v) v$contentDetails$videoId, ""),
            titulo = vapply(
                j$items, function(v) v$snippet$title %||% NA_character_, ""
            ),
            descripcion = vapply(
                j$items, function(v) v$snippet$description %||% NA_character_,
                ""
            ),
            publicado_en = vapply(
                j$items,
                function(v) v$contentDetails$videoPublishedAt %||%
                    v$snippet$publishedAt %||% NA_character_,
                ""
            )
        )
        it <- it[substr(it$publicado_en, 1, 10) >= desde, ]
        if (!nrow(it)) return(c(0L, 0L, 0L))
        it$url <- paste0("https://www.youtube.com/watch?v=", it$vid)
        ya <- DBI::dbGetQuery(
            con,
            sprintf(
                paste0(
                    "SELECT url, duracion_s, publicado_en ",
                    "FROM pieza WHERE url IN (%s)"
                ),
                .lista_sql(it$url)
            )
        )
        falta <- !it$url %in% ya$url | it$url %in% ya$url[is.na(ya$duracion_s)]
        if (historico) falta <- falta & !is.na(
            .tipo_pieza(it$titulo, reglas, canal)$tipo
        )
        dur <- if (any(falta)) {
            j2 <- .yt_get(
                con, "videos",
                list(
                    part = "contentDetails",
                    id = paste(it$vid[falta], collapse = ","), maxResults = 50
                ),
                1, dir, tope
            )
            data.frame(
                vid = vapply(j2$items, `[[`, "", "id"),
                d = .iso_dur(vapply(
                    j2$items,
                    function(v) v$contentDetails$duration %||% NA_character_, ""
                ))
            )
        }
        it$duracion_s <- dur$d[match(it$vid, dur$vid)]
        it$url_media <- NA_character_
        nuevos <- it[!it$url %in% ya$url, ]
        g <- .guardar_piezas(
            con, canal,
            nuevos[
                ,
                c(
                    "url", "url_media", "titulo", "descripcion", "publicado_en",
                    "duracion_s"
                )
            ],
            claves, reglas,
            accion = if (historico) "historico_api" else "descubrimiento_api"
        )
        # lo ya visto (RSS o listado sin fecha) recibe duración y fecha exacta
        k <- match(ya$url, it$url)
        for (m in which(is.na(ya$duracion_s) | is.na(ya$publicado_en)))
            DBI::dbExecute(
                con,
                paste0(
                    "UPDATE pieza SET duracion_s = ",
                    "COALESCE(duracion_s, ?), publicado_en ",
                    "= COALESCE(publicado_en, ?) WHERE ", "url = ?"
                ),
                params = list(
                    it$duracion_s[k[m]], it$publicado_en[k[m]], ya$url[m]
                )
            )
        c(nrow(it), g$nuevas, g$entrevistas)
    }
    for (i in seq_len(nrow(cs))) {
        uc <- sub(".*/channel/(UC[A-Za-z0-9_-]{22}).*", "\\1", cs$url[i])
        if (!grepl("^UC", uc)) next
        marca <- file.path(dir, paste0(cs$id[i], ".pagina"))
        tok <- if (historico && file.exists(marca)) readLines(
            marca, warn = FALSE
        )[1] else NULL
        if (identical(tok, "FIN")) next
        n <- c(0L, 0L, 0L)
        r <- tryCatch(repeat {
            j <- .yt_get(con, "playlistItems", c(list(
                part = "contentDetails,snippet", playlistId = paste0(
                    "UU", substring(uc, 3)
                ),
                maxResults = 50
            ), if (!is.null(tok)) list(pageToken = tok)), 1, dir, tope,
            tolerar = "playlistNotFound"
            )
            if (!length(j$items)) {
                tok <- NULL
                break
            }
            n <- n + pagina(cs$id[i], j)
            f <- vapply(
                j$items,
                function(v) v$contentDetails$videoPublishedAt %||%
                    v$snippet$publishedAt %||% NA_character_,
                ""
            )
            tok <- j$nextPageToken
            if (historico) writeLines(tok %||% "FIN", marca)
            if (is.null(tok) || min(substr(f, 1, 10), na.rm = TRUE) < desde) {
                if (historico) writeLines("FIN", marca)
                break
            }
        }, error = function(e) conditionMessage(e))
        res[[length(res) + 1]] <- data.frame(
            canal = cs$id[i], listados = n[1], nuevas = n[2], entrevistas = n[3]
        )
        message(sprintf(
            "  %s: %d desde %s, %d nuevas (%d entrevistas)%s", cs$id[i], n[
                1
            ], desde, n[2], n[3],
            if (is.character(r)) paste0(" · ", r) else ""
        ))
        if (
            is.character(r) &&
                any(startsWith(r, c("CUOTA_PROPIA", "CUOTA_YT")))
        ) break
    }
    res <- do.call(rbind, res)
    message(sprintf(
        "Medios (API%s): %d piezas nuevas · cuota hoy %d", if (
            historico
        ) ", hacia atrás" else "",
        sum(res$nuevas %||% 0L), youtube_cuota_hoy(con)
    ))
    invisible(res)
}

#' Recalcular el tipo de las piezas pendientes con las reglas actuales
#'
#' El tipo se asigna al descubrir la pieza; al cambiar `tipo_pieza.csv` se
#' recalcula aquí para las pendientes desde `desde` (las capturadas no cambian).
#' @export
medios_tipos_recalcular <- function(con, desde = "2023-08-17",
                                    reglas = utils::read.csv(
                                        "modelo/medios/tipo_pieza.csv",
                                        colClasses = "character",
                                        encoding = "UTF-8"
                                    )) {
    p <- DBI::dbGetQuery(con, "SELECT id, canal_id, titulo, tipo_pieza,
            regla_tipo
        FROM pieza
        WHERE estado = 'pendiente' AND publicado_en >= ?", params = list(desde))
    nuevo <- list()
    for (cn in unique(p$canal_id)) {
        k <- p$canal_id == cn
        tp <- .tipo_pieza(p$titulo[k], reglas, cn)
        nuevo[[cn]] <- data.frame(
            id = p$id[k], tipo = tp$tipo, regla = tp$regla,
            antes = p$regla_tipo[k]
        )
    }
    n <- do.call(rbind, nuevo)
    n <- n[
        !identical(n$regla, n$antes) &
            (is.na(n$regla) != is.na(n$antes) | n$regla != n$antes) %in% TRUE,
    ]
    .transaccion(con, {
        for (k in seq_len(nrow(n)))
            DBI::dbExecute(
                con,
                "UPDATE pieza SET tipo_pieza = ?, regla_tipo = ? WHERE id = ?",
                params = list(n$tipo[k], n$regla[k], n$id[k])
            )
        .historial(
            con, "pieza", "*", "tipos_recalculados",
            list(desde = desde, cambiadas = nrow(n))
        )
    })
    message(sprintf("Tipos recalculados: %d piezas cambian", nrow(n)))
    invisible(nrow(n))
}

#' Recalcular las menciones de todas las piezas
#'
#' Las menciones son derivadas (reglas sobre título y descripción): tras
#' cambiar las claves o los alias se borran y se vuelven a calcular.
#' @export
medios_menciones_recalcular <- function(
    con, claves = medios_claves(con), lote = 20000
) {
    ids <- DBI::dbGetQuery(con, "SELECT id FROM pieza ORDER BY id")$id
    DBI::dbExecute(con, "DELETE FROM pieza_ente")
    n <- 0L
    for (k in seq(1, length(ids), by = lote)) {
        p <- DBI::dbGetQuery(con, sprintf(
            "SELECT id, titulo, descripcion FROM pieza WHERE id IN (%s)",
            .lista_sql(ids[k:min(k + lote - 1, length(ids))])
        ))
        m <- .menciones(p, claves)
        if (!is.null(m)) {
            DBI::dbAppendTable(con, "pieza_ente", m)
            n <- n + nrow(m)
        }
        message(sprintf(
            "  menciones: %d / %d piezas", min(k + lote - 1, length(ids)),
            length(ids)
        ))
    }
    .historial(
        con, "pieza_ente", "*", "recalculo",
        list(piezas = length(ids), menciones = n, claves = nrow(claves))
    )
    invisible(n)
}

#' Decidir qué hacer con una pieza descubierta
#'
#' `capturar` la pone en la cola de captura (solo si su canal está activo);
#' `descartada` exige un motivo, que queda en el historial.
#' @export
pieza_marcar <- function(
    con, id, estado = c("capturar", "descartada"), motivo = NULL,
    verificador = usuario_actual()
) {
    estado <- match.arg(estado)
    p <- DBI::dbGetQuery(con, "SELECT p.estado, c.estado AS canal_estado
        FROM pieza p
        JOIN canal c ON c.id = p.canal_id
        WHERE p.id = ?", params = list(id))
    if (nrow(p) != 1 || p$estado != "pendiente") stop(
        "No hay pieza pendiente con id ", id
    )
    if (estado == "capturar" && p$canal_estado != "activo")
        stop(
            "El canal de la pieza no está comprobado (estado ", p$canal_estado,
            "): no se captura."
        )
    if (estado == "descartada" && !nzchar(motivo %||% "")) stop(
        "Descartar exige un motivo."
    )
    .transaccion(con, {
        DBI::dbExecute(
            con,
            paste0(
                "UPDATE pieza SET estado = ?, revisado_por ",
                "= ?, revisado_en = ? WHERE id = ?"
            ),
            params = list(estado, verificador, .ahora(), id)
        )
        .historial(con, "pieza", id, estado, list(motivo = motivo))
    })
    invisible(id)
}

# --- Histórico ----------------------------------------------------------------

#' Recuperar el histórico completo de los canales
#'
#' Los feeds solo traen lo último (YouTube: 15 vídeos). Esto recorre el
#' archivo entero y guarda como piezas lo que falte:
#'   - YouTube: listado con yt-dlp, sin descargar nada. El listado rápido no
#'     trae la fecha de cada vídeo: queda vacía hasta que la pieza se capture.
#'   - RTVE: ya no. Su robots.txt prohíbe la API (/api/, *.json); el archivo
#'     descargado antes se conserva y lo nuevo llega por RSS.
#'   - Atresplayer: todos los capítulos del formato, con su ficha.
#'
#' @param canales ids de canal; `NULL` = todos los activos de YouTube y
#' Atresplayer.
#' @param pestanas Pestañas de YouTube a listar (`videos`, `streams`: los
#'   directos suelen ser ruedas de prensa y mítines).
#' @param dir Carpeta donde se archiva el listado bruto de YouTube.
#' @export
medios_historico <- function(
    con, canales = NULL, pestanas = c("videos", "streams"),
    dir = "fuentes/MEDIOS/listados", claves = medios_claves(con),
    reglas = utils::read.csv("modelo/medios/tipo_pieza.csv",
        colClasses = "character", encoding = "UTF-8"
    )
) {
    cs <- DBI::dbGetQuery(con, "SELECT id, url, url_feed, plataforma
        FROM canal
        WHERE estado = 'activo' AND (plataforma = 'youtube' OR url_feed LIKE
            '%api.atresplayer.com/%')")
    if (!is.null(canales)) cs <- cs[cs$id %in% canales, ]
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    res <- list()
    for (i in seq_len(nrow(cs))) {
        # tras un bloqueo (yt_pausa()) no se le pide nada a YouTube
        if (cs$plataforma[i] == "youtube" && yt_pausa()) {
            message("  ", cs$id[i], ": YouTube en pausa, se omite")
            next
        }
        it <- if (cs$plataforma[i] == "youtube") .yt_listado(
            cs$id[i], cs$url[i], pestanas, dir
        )
        else .atresplayer_listado(cs$url_feed[i])
        if (is.null(it)) {
            res[[i]] <- data.frame(canal = cs$id[i], listados = 0L, nuevas = 0L)
            next
        }
        g <- .guardar_piezas(
            con, cs$id[i], it, claves, reglas, accion = "historico"
        )
        res[[i]] <- data.frame(
            canal = cs$id[i], listados = nrow(it), nuevas = g$nuevas
        )
        message(sprintf(
            "  %s: %d listados, %d nuevos", cs$id[i], nrow(it), g$nuevas
        ))
    }
    invisible(do.call(rbind, res))
}

# Todos los vídeos de un canal de YouTube (yt-dlp --flat-playlist).
.yt_listado <- function(id, url, pestanas, dir) {
    filas <- list()
    for (p in pestanas) {
        f <- file.path(dir, sprintf("%s_%s_%s.jsonl", id, p, Sys.Date()))
        err <- tempfile(fileext = ".txt")
        system2(.venv_bin("yt-dlp"), c(
            "--flat-playlist", "--dump-json", "--no-warnings",
            "--ignore-errors", "--sleep-requests", "4",
            shQuote(paste0(url, "/", p))
        ), stdout = f, stderr = err)
        e <- readLines(err, warn = FALSE)
        unlink(err)
        Sys.sleep(5)
        if (any(grepl("confirm you.re not a bot|HTTP Error 429", e))) {
            yt_pausa(bloquear = TRUE)
            .yt_actividad("historico", id, url, "bloqueo")
            message("BLOQUEO_YT: ", url, " · YouTube queda en pausa")
            return(NULL)
        }
        l <- readLines(f, warn = FALSE, encoding = "UTF-8")
        if (!length(l)) {
            unlink(f)
            next
        }
        j <- lapply(l, jsonlite::fromJSON)
        filas[[p]] <- data.frame(
            url = paste0(
                "https://www.youtube.com/watch?v=",
                vapply(j, `[[`, "", "id")
            ),
            url_media = NA_character_,
            titulo = vapply(j, function(x) x$title %||% NA_character_, ""),
            descripcion = vapply(
                j, function(x) x$description %||% NA_character_, ""
            ),
            publicado_en = NA_character_,
            duracion_s = vapply(
                j, function(x) as.integer(x$duration %||% NA), integer(1)
            )
        )
    }
    do.call(rbind, filas)
}
