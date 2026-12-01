# =============================================================================
# canales_rastreo.R  —  Rastreo sistemático de canales y cuentas oficiales
#
# Para tener el catálogo de canales completo y al día sin buscarlos a mano:
#
# 1. Entes: organizaciones españolas de Wikidata por clase (partidos,
#    televisiones, radios, prensa, programas, agencias…), según
#    modelo/medios/clases_wikidata.csv, más las personas con QID verificado.
#    De cada una: web oficial (P856), canal de YouTube (P2397), X (P2002) y
#    Bluesky (P12361).
# 2. Web oficial: se descarga la portada y se extraen sus enlaces a YouTube,
#    X y Bluesky. Un canal que enlaza la web oficial del titular cuenta como
#    comprobado (comprobado_via = esa web).
# 3. YouTube: cada enlace se resuelve al id de canal (UC…) y se lee su feed
#    para saber el título y la fecha del último vídeo (canal vivo o no).
#
# El resultado completo se escribe en modelo/medios/rastreo/ (CSV generado,
# con toda la evidencia). canales_incorporar() añade a canales.csv solo las
# filas nuevas: «activo» si está comprobado y vivo, «pendiente» si no. Nunca
# toca las filas existentes: canales.csv sigue siendo la decisión humana.
#
# API pública:
#   canales_rastrear()     →  entes + webs + resolución → data.frame (y CSV)
#   canales_incorporar()   →  filas nuevas a canales.csv
# =============================================================================

.RED_PATRON <- c(
    youtube = paste0("youtube\\.com/(channel/UC[A-Za-z0-9_-]{22}|",
                      "@[A-Za-z0-9_.-]+|c/[A-Za-z0-9_.-]+|",
                      "user/[A-Za-z0-9_.-]+)"),
    x       = paste0("(twitter|x)\\.com/(?!intent|share|home|search|hashtag|",
                      "i/)[A-Za-z0-9_]{1,15}(?![A-Za-z0-9_])"),
    bluesky = "bsky\\.app/profile/[A-Za-z0-9_.:-]+"
)

# Organizaciones de Wikidata de una clase (P31) con P17 España, con sus
# enlaces. Del extracto del volcado (entidades.jsonl.gz; wikidata_extracto.R):
# el SPARQL está prohibido a programas por el robots.txt de Wikidata.
.wd_organizaciones <- function(qclase) {
    if (is.null(.wd_cache$org)) {
        l <- .wd_jq("entidades.jsonl.gz", paste(
            paste0(". as $e | (.etiquetas.es // .etiquetas.mul // ",
                    ".etiquetas.en // .id) as $n"),
            '| ([(.declaraciones.P31 // [])[].v] | join(",")) as $c',
            '| ([(.declaraciones.P17 // [])[].v] | join(",")) as $p',
            '| (if .declaraciones.P576 then "1" else "0" end) as $f',
            paste0('| [["P2397","youtube"],["P2002","x"],["P12361","bluesky"],',
                    '["P856","web"]][] as [$prop,$red]'),
            "| ($e.declaraciones[$prop] // [])[] | select(.v != null)",
            "| [$e.id, $n, $red, (.v | tostring), $f, $c, $p] | @tsv"
        ))
        .wd_cache$org <- utils::read.delim(
            text = l, header = FALSE, sep = "\t", quote = "",
            colClasses = "character",
            col.names = c(
                "qid", "nombre", "prop", "val", "fin", "clases", "paises"
            ),
            na.strings = character(0)
        )
    }
    o <- .wd_cache$org
    o <- o[vapply(strsplit(o$clases, ","), function(x) qclase %in% x, NA) &
        vapply(strsplit(o$paises, ","), function(x) "Q29" %in% x, NA), ]
    if (!nrow(o)) return(NULL)
    data.frame(
        qid = o$qid, nombre = o$nombre, prop = o$prop, val = o$val,
        disuelto = o$fin == "1"
    )
}

# Enlaces a redes en el HTML de una web: data.frame red, valor (normalizado).
.enlaces_web <- function(url) {
    html <- tryCatch(
        httr2::request(url) |>
            httr2::req_user_agent(.UA_PROYECTO) |>
            httr2::req_timeout(30) |> httr2::req_error(
                is_error = function(r) FALSE
            ) |>
            httr2::req_perform() |> httr2::resp_body_string(),
        error = function(e) NA_character_
    )
    if (is.na(html)) return(NULL)
    out <- lapply(names(.RED_PATRON), function(r) {
        m <- unique(regmatches(
            html,
            gregexpr(.RED_PATRON[[r]], html, perl = TRUE, ignore.case = TRUE)
        )[[1]])
        if (!length(m)) return(NULL)
        data.frame(red = r, valor = .normaliza_red(r, m))
    })
    unique(do.call(rbind, out))
}

.normaliza_red <- function(red, m) {
    switch(red,
        youtube = sub("^youtube\\.com/", "", m, ignore.case = TRUE),
        x = tolower(sub("^(twitter|x)\\.com/", "", m, ignore.case = TRUE)),
        bluesky = tolower(sub("^bsky\\.app/profile/", "", m))
    )
}

# Una petición a YouTube: nada si está en pausa (yt_pausa()); ante un 429 o
# «not a bot» anota el bloqueo y no insiste. Pausa de `pausa` s después.
.yt_pedir <- function(url, pausa = 1) {
    if (yt_pausa()) return(NULL)
    r <- tryCatch(
        httr2::request(url) |>
            httr2::req_user_agent(.UA_PROYECTO) |>
            httr2::req_timeout(30) |>
            httr2::req_error(is_error = function(r) FALSE) |>
            httr2::req_perform(),
        error = function(e) NULL
    )
    Sys.sleep(pausa)
    if (is.null(r)) return(NULL)
    txt <- tryCatch(httr2::resp_body_string(r), error = function(e) "")
    if (httr2::resp_status(r) == 429L ||
        grepl("confirm you.re not a bot", txt)) {
        yt_pausa(bloquear = TRUE)
        .yt_actividad("rastreo", NA, url, "bloqueo")
        return(NULL)
    }
    if (httr2::resp_status(r) >= 400L) return(NULL)
    txt
}

# Enlace de YouTube (channel/UC…, @handle, c/…, user/…) → id de canal.
.yt_canal_id <- function(ref, pausa = 1) {
    if (grepl("^UC[A-Za-z0-9_-]{22}$", ref)) return(ref)
    if (grepl("^channel/", ref)) return(sub("^channel/", "", ref))
    html <- .yt_pedir(paste0("https://www.youtube.com/", ref), pausa) %||% ""
    m <- regmatches(html, regexpr('"externalId":"UC[A-Za-z0-9_-]{22}"', html))
    if (length(m)) substr(m, 15, 38) else NA_character_
}

# Título y fecha del último vídeo de un canal (por su feed).
.yt_estado <- function(id, pausa = 1) {
    x <- .yt_pedir(
        paste0("https://www.youtube.com/feeds/videos.xml?channel_id=", id),
        pausa
    )
    x <- if (is.null(x)) NULL else tryCatch(
        xml2::read_xml(x),
        error = function(e) NULL
    )
    if (is.null(x)) return(list(titulo = NA_character_, ultimo = NA_character_))
    xml2::xml_ns_strip(x)
    f <- .iso_utc(xml2::xml_text(xml2::xml_find_all(x, "//entry/published")))
    list(
        titulo = xml2::xml_text(xml2::xml_find_first(x, "/feed/title")),
        ultimo = if (length(f)) max(f, na.rm = TRUE) else NA_character_
    )
}

#' Rastrear canales y cuentas oficiales
#'
#' @param clases CSV con `clase`, `qid`, `nota`: clases de Wikidata a rastrear.
#' @param personas Incluir personas con QID verificado (`ente.wikidata_qid`).
#' @param dir Carpeta donde se guarda el CSV del rastreo (con fecha).
#' @param pausa Segundos entre peticiones a webs ajenas.
#' @return data.frame: una fila por (ente, red, cuenta) con `en_wikidata`,
#'   `en_web`, `web`, `comprobado`, y para YouTube `canal_id`, `titulo`,
#'   `ultimo`.
#' @export
canales_rastrear <- function(
    con, clases = "modelo/medios/clases_wikidata.csv", personas = TRUE,
    dir = "modelo/medios/rastreo", pausa = 0.5
) {
    cl <- utils::read.csv(clases, colClasses = "character", encoding = "UTF-8")
    org <- do.call(rbind, lapply(seq_len(nrow(cl)), function(k) {
        d <- tryCatch(.wd_organizaciones(cl$qid[k]), error = function(e) {
            message(cl$qid[k], ": ", conditionMessage(e))
            NULL
        })
        if (!is.null(d)) d$clase <- cl$clase[k]
        d
    }))
    org <- org[!org$disuelto, ]
    if (personas) {
        p <- DBI::dbGetQuery(con, "SELECT e.wikidata_qid AS qid, e.nombre,
                w.tipo AS prop, w.url AS val
            FROM wd_enlace w
            JOIN ente e ON e.wikidata_qid = w.qid
            WHERE w.tipo IN ('web', 'x', 'bluesky', 'youtube')")
        if (nrow(p)) {
            p$val <- ifelse(p$prop == "x", sub(".*/", "", p$val),
                ifelse(p$prop == "youtube", sub(".*/channel/", "", p$val),
                    ifelse(
                        p$prop == "bluesky", sub(".*/profile/", "", p$val),
                        p$val
                    )
                )
            )
            org <- rbind(
                org, data.frame(p, disuelto = FALSE, clase = "persona")
            )
        }
    }
    org$val <- ifelse(org$prop == "x", tolower(org$val), org$val)
    entes <- unique(org[, c("qid", "nombre", "clase")])
    entes <- entes[!duplicated(entes$qid), ]
    message(sprintf("Rastreo: %d entes de Wikidata", nrow(entes)))

    # Enlaces declarados en Wikidata
    wd <- org[org$prop != "web", c("qid", "prop", "val")]
    names(wd) <- c("qid", "red", "valor")
    wd$en_wikidata <- TRUE
    # Enlaces que publica la web oficial
    webs <- org[org$prop == "web", c("qid", "val")]
    webs <- webs[!duplicated(webs$qid), ]
    ew <- list()
    for (i in seq_len(nrow(webs))) {
        e <- .enlaces_web(webs$val[i])
        if (!is.null(e) && nrow(e)) ew[[length(ew) + 1]] <- data.frame(
            qid = webs$qid[i], e, en_web = TRUE
        )
        if (i %% 50 == 0) message(
            sprintf("  webs leídas: %d / %d", i, nrow(webs))
        )
        Sys.sleep(pausa)
    }
    ew <- do.call(rbind, ew)

    # YouTube: todo a id de canal antes de cruzar
    yt <- unique(
        c(wd$valor[wd$red == "youtube"], ew$valor[ew$red == "youtube"])
    )
    if (yt_pausa()) message("YouTube en pausa: no se resuelven sus canales")
    ids <- setNames(vapply(yt, .yt_canal_id, "", pausa = max(1, pausa)), yt)
    wd$valor[wd$red == "youtube"] <- ids[wd$valor[wd$red == "youtube"]]
    ew$valor[ew$red == "youtube"] <- ids[ew$valor[ew$red == "youtube"]]

    r <- merge(unique(wd[!is.na(wd$valor), ]), unique(ew[!is.na(ew$valor), ]),
        by = c("qid", "red", "valor"), all = TRUE
    )
    r$en_wikidata[is.na(r$en_wikidata)] <- FALSE
    r$en_web[is.na(r$en_web)] <- FALSE
    # Una web enlaza a veces a canales ajenos (un medio a otro, un partido a
    # su federación): solo cuenta como comprobado si además está en Wikidata
    # o si la web enlaza una única cuenta de esa red.
    unica <- ave(r$valor, r$qid, r$red, FUN = length) == 1
    r$comprobado <- r$en_web & (r$en_wikidata | unica)
    r <- merge(r, entes, by = "qid")
    r$web <- webs$val[match(r$qid, webs$qid)]

    ytc <- unique(r$valor[r$red == "youtube"])
    est <- lapply(ytc, .yt_estado, pausa = max(1, pausa))
    r$titulo <- r$ultimo <- NA_character_
    k <- match(r$valor, ytc)
    r$titulo[!is.na(k)] <- vapply(est[k[!is.na(k)]], `[[`, "", "titulo")
    r$ultimo[!is.na(k)] <- vapply(
        est[k[!is.na(k)]], function(e) e$ultimo %||% NA_character_, ""
    )

    r <- r[order(r$clase, r$nombre, r$red), c(
        "qid", "nombre", "clase", "red", "valor", "en_wikidata",
        "en_web", "comprobado", "web", "titulo", "ultimo"
    )]
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    f <- file.path(dir, sprintf("rastreo_%s.csv", Sys.Date()))
    utils::write.csv(r, f, row.names = FALSE, na = "", fileEncoding = "UTF-8")
    message(sprintf(
        paste0(
            "Rastreo: %d cuentas (%d YouTube, %d ",
            "X, %d Bluesky), %d comprobadas por ", "la web oficial → %s"
        ),
        nrow(r), sum(r$red == "youtube"), sum(r$red == "x"), sum(
            r$red ==
                "bluesky"
        ),
        sum(r$comprobado), f
    ))
    invisible(r)
}

#' Añadir a canales.csv los canales nuevos de un rastreo
#'
#' Solo filas nuevas (por URL); las existentes no se tocan. Estado «activo»
#' si el canal está comprobado por la web oficial, ha publicado desde
#' `vivo_desde` y no lo enlazan varios entes; «pendiente» en otro caso. Se
#' saltan los canales de `excluidos.csv` (entretenimiento, deporte…) y los
#' de YouTube sin feed. Las cuentas de X y Bluesky entran
#' sin feed: las leerá su conector cuando exista.
#'
#' @param r Resultado de [canales_rastrear()] (o el CSV leído).
#' @param redes Redes a incorporar.
#' @param clases Clases a incorporar (`NULL` = todas).
#' @return Filas añadidas (invisible).
#' @export
canales_incorporar <- function(
    con, r, ruta = "modelo/medios/canales.csv",
    redes = c("youtube", "x", "bluesky"),
    clases = NULL, vivo_desde = Sys.Date() - 365,
    excluidos = "modelo/medios/excluidos.csv"
) {
    act <- canales_leer(ruta)
    r <- r[r$red %in% redes & !is.na(r$valor) & nzchar(r$valor), ]
    if (file.exists(excluidos))
        r <- r[
            !r$valor %in%
                utils::read.csv(
                    excluidos, colClasses = "character", encoding = "UTF-8"
                )$valor,
        ]
    # YouTube sin feed (canal inexistente o id mal escrito en la web): fuera
    r <- r[r$red != "youtube" | (!is.na(r$titulo) & nzchar(r$titulo)), ]
    # Una cuenta que enlazan varios entes es de un tercero (grupo, matriz):
    # no se da por comprobada para ninguno
    r$compartida <- ave(
        r$qid, r$red, tolower(r$valor), FUN = function(x) length(unique(x))
    ) > 1
    if (!is.null(clases)) r <- r[r$clase %in% clases, ]
    r$url <- ifelse(
        r$red == "youtube", paste0("https://www.youtube.com/channel/", r$valor),
        ifelse(
            r$red == "x", paste0("https://x.com/", r$valor),
            paste0("https://bsky.app/profile/", r$valor)
        )
    )
    r <- r[
        !tolower(r$url) %in% tolower(act$url) &
            !duplicated(tolower(r$url)),
    ]
    if (!nrow(r)) {
        message("Sin canales nuevos.")
        return(invisible(r[0, ]))
    }

    # El ente se identifica por QID: si ya existe con ese QID se usa su nombre;
    # si no, el nombre de Wikidata (canales_sincronizar() lo creará).
    ya <- DBI::dbGetQuery(con, sprintf(
        paste0(
            "SELECT wikidata_qid AS qid, nombre ",
            "FROM ente WHERE wikidata_qid IN (%s)"
        ),
        .lista_sql(unique(r$qid))
    ))
    nombre_ente <- ifelse(
        r$qid %in% ya$qid, ya$nombre[match(r$qid, ya$qid)], r$nombre
    )
    tipo <- c(partido = "partido", persona = "persona")[r$clase]
    vivo <- r$red != "youtube" | (
        !is.na(r$ultimo) &
            nzchar(r$ultimo) &
            substr(r$ultimo, 1, 10) >= as.character(vivo_desde)
    )
    ok <- as.logical(r$comprobado) & vivo & !r$compartida
    base <- tolower(
        gsub("[^A-Za-z0-9]+", "_", iconv(r$valor, to = "ASCII//TRANSLIT"))
    )
    nuevas <- data.frame(
        id = paste0(
            c(youtube = "yt_", x = "x_", bluesky = "bs_")[r$red],
            substr(base, 1, 40)
        ),
        plataforma = r$red,
        nombre = ifelse(!is.na(r$titulo) & nzchar(
            r$titulo
        ), r$titulo, r$nombre),
        url = r$url,
        feed = ifelse(
            r$red == "youtube",
            paste0(
                "https://www.youtube.com/feeds/videos.xml?channel_id=", r$valor
            ),
            ""
        ),
        ente = nombre_ente, ente_tipo = ifelse(is.na(tipo), "medio", tipo),
        # Medio propio: lo publicado es del ente (partido, persona). En un
        # medio de comunicación habla gente entrevistada: no es propio.
        propio = ifelse(r$clase %in% c("partido", "persona"), "1", "0"),
        comprobado_via = ifelse(ok, r$web, ""),
        estado = ifelse(ok, "activo", "pendiente"),
        notas = sprintf(
            "Rastreo %s · %s (%s) · %s%s", Sys.Date(), r$qid, r$clase,
            ifelse(as.logical(r$en_wikidata), "en Wikidata", "no en Wikidata"),
            ifelse(as.logical(r$en_web), "; enlazado desde la web oficial", "")
        )
    )
    nuevas$id <- make.unique(
        gsub("_+", "_", sub("_$", "", nuevas$id)), sep = "_"
    )
    nuevas$id <- ifelse(
        nuevas$id %in% act$id, paste0(nuevas$id, "_r"), nuevas$id
    )
    # Se valida antes de escribir: canales.csv nunca queda a medias
    prueba <- tempfile(fileext = ".csv")
    file.copy(ruta, prueba)
    utils::write.table(nuevas, prueba,
        sep = ",", append = TRUE, col.names = FALSE, row.names = FALSE,
        qmethod = "double", fileEncoding = "UTF-8"
    )
    canales_leer(prueba)
    utils::write.table(nuevas, ruta,
        sep = ",", append = TRUE, col.names = FALSE, row.names = FALSE,
        qmethod = "double", fileEncoding = "UTF-8"
    )
    message(sprintf(
        "Canales añadidos: %d (%d activos, %d pendientes)", nrow(nuevas),
        sum(nuevas$estado == "activo"), sum(nuevas$estado == "pendiente")
    ))
    invisible(nuevas)
}
