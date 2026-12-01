# =============================================================================
# conector_wikidata_ficha.R  —  Foto, enlaces y trayectoria desde Wikidata
#
# Origen: wikidata (referencia) y wikimedia_commons (respaldo de imágenes).
#
# Completa la ficha con lo que Wikidata documenta de forma estructurada:
#   - foto (P18): archivo de Wikimedia Commons, con autoría y licencia
#     leídas de la API de Commons; copia local de la miniatura (respaldo,
#     descarga lenta y reanudable: Wikimedia limita la frecuencia). La API
#     de Commons está prohibida a programas por su robots.txt: autor y
#     licencia se leen de la página /wiki/File: (permitida), ver
#     wikidata_imagenes_pagina()
#   Los datos salen del extracto del volcado de Wikidata (wikidata_extracto.R).
#   - enlaces: web oficial (P856) y perfiles públicos (LinkedIn P6634,
#     X P2002, Facebook P2013, Instagram P2003, Bluesky P12361,
#     Mastodon P4033, YouTube P2397). Solo se enlazan: no se lee su contenido.
#   - fechas de nacimiento (P569) y defunción (P570)
#   - trayectoria: empleadores (P108, con fechas P580/P582), ocupación (P106)
#     y estudios (P69), con el número de referencias de cada afirmación
#
# Se descarga para todos los QID propuestos (candidatos incluidos) y se
# guarda por QID; la publicación depende de ente.wikidata_qid, que solo
# existe tras verificación humana (ver vistas en 009_wikidata_ficha.sql).
#
# API pública:
#   wikidata_ficha_descargar(), wikidata_ficha_cargar(),
#   wikidata_imagenes_respaldar(),
#   wikidata_imagenes_pagina()
# =============================================================================

.WD_ENLACES <- c(
    P856   = "web",       P6634 = "linkedin", P2002 = "x", P2013 = "facebook",
    P2003  = "instagram", P12361 = "bluesky", P4033 = "mastodon",
    P2397 = "youtube"
)
.WD_TRAYECTORIA <- c(P108 = "empleador", P106 = "ocupación", P69 = "estudios")
.WD_POLITICO <- "Q82955" # ocupación «político»: cuenta como política

#' Datos de ficha de una lista de QID, desde el extracto de Wikidata
#'
#' Lee `fuentes/WIKIDATA/extracto/ficha.tsv.gz`
#' (procesos/10_recoger/wikidata_extraer_entidades.py):
#' el SPARQL está prohibido a programas por el robots.txt de Wikidata. Devuelve
#' las filas con la forma que tenían las respuestas SPARQL (valores de elemento
#' como URI, fechas sin «+»).
#' @param qids QIDs (`"Q123"`).
#' @param dir Carpeta del extracto.
#' @return data.frame `qid`, `prop`, `st`, `val`, `etiqueta`, `desde`,
#'   `hasta`, `referencias`.
#' @export
wikidata_ficha_descargar <- function(qids, dir = .WD_EXTRACTO) {
    f <- .wd_tsv("ficha.tsv.gz", unique(qids), dir)
    es_item <- grepl("^Q[0-9]+$", f$valor)
    eti <- .wd_etiquetas(unique(f$valor[es_item]))
    fecha <- function(x) sub("^([0-9]{4}-[0-9]{2})-00", "\\1-01",
        sub("^([0-9]{4})-00-00", "\\1-01-01", sub("^\\+", "", x)))
    data.frame(
        qid = f$qid, prop = f$prop, st = .par_st(f$st),
        val = ifelse(es_item,
            paste0("http://www.wikidata.org/entity/", f$valor), fecha(f$valor)),
        # sin etiqueta, el QID (como hacía el servicio de etiquetas de SPARQL)
        etiqueta = ifelse(es_item,
            ifelse(is.na(eti[f$valor]), f$valor, unname(eti[f$valor])),
            NA_character_),
        desde = fecha(f$desde), hasta = fecha(f$hasta),
        referencias = as.integer(f$referencias)
    )
}

#' Cargar en la base los datos de ficha de Wikidata
#'
#' Sustituye lo guardado para los QID de `filas`. La copia local de las fotos
#' la hace aparte [wikidata_imagenes_respaldar()], despacio.
#' @param filas Salida de [wikidata_ficha_descargar()].
#' @param reglas Salida de [trayectoria_reglas()], para el ámbito de
#'   empleadores y ocupaciones.
#' @export
wikidata_ficha_cargar <- function(con, filas, reglas) {
    previo <- .como_conector("wikidata")
    on.exit(.restaurar_usuario(previo), add = TRUE)
    qids <- unique(filas$qid)
    ahora <- .ahora()

    # --- Imágenes ---
    # La API de Commons (autor y licencia) está prohibida a programas por su
    # robots.txt (Disallow: /w/, comprobado): sin autor ni
    # licencia una foto no se publica, así que se conservan las ya guardadas y
    # no se añaden nuevas.
    img <- data.frame()
    # --- Enlaces ---
    enl <- unique(filas[filas$prop %in% names(.WD_ENLACES),
        c("qid", "prop", "val")])
    enl$tipo <- unname(.WD_ENLACES[enl$prop])
    enl$url <- with(enl, ifelse(prop == "P856", val,
        ifelse(prop == "P6634", paste0("https://www.linkedin.com/in/", val),
            ifelse(prop == "P2002", paste0("https://x.com/", val),
                ifelse(prop == "P2013",
                    paste0("https://www.facebook.com/", val),
                    ifelse(prop == "P2003",
                        paste0("https://www.instagram.com/", val),
                        ifelse(prop == "P12361",
                            paste0("https://bsky.app/profile/", val),
                            ifelse(prop == "P2397",
                                paste0("https://www.youtube.com/channel/", val),
                                ifelse(prop == "P4033",
                                    sub("^@?([^@]+)@(.+)$", "https://\\2/@\\1",
                                        val), NA)
                            )
                        )
                    )
                )
            )
        )
    ))

    # --- Datos sueltos ---
    dat <- unique(filas[filas$prop %in% c("P569", "P570"),
        c("qid", "prop", "val")])
    dat$val <- substr(dat$val, 1, 10)

    # --- Trayectoria: una fila por afirmación, con nº de referencias ---
    tr <- filas[filas$prop %in% names(.WD_TRAYECTORIA) &
        grepl("^http://www.wikidata.org/entity/Q", filas$val), ]
    if (nrow(tr)) {
        tr <- tr[!duplicated(tr$st), ]
        tr$item_qid <- sub(".*/", "", tr$val)
        tr$desde <- substr(tr$desde, 1, 4)
        tr$hasta <- substr(tr$hasta, 1, 4)
        tr <- tr[!duplicated(tr[, c("qid", "prop", "item_qid", "desde")]), ]
        cl <- trayectoria_clasificar(tr$etiqueta, reglas)
        tr$ambito <- ifelse(tr$prop == "P69", "formacion",
            ifelse(tr$item_qid == .WD_POLITICO, "publico",
                ifelse(cl$ambito %in%
                    c("publico", "partido", "independiente", "sindical"),
                    cl$ambito, "profesional"
                )
            )
        )
        tr$regla_orden <- ifelse(tr$prop == "P69" | tr$item_qid == .WD_POLITICO,
            NA, cl$regla_orden)
    }

    lista <- .lista_sql(qids)
    .transaccion(con, {
        for (t in c("wd_enlace", "wd_dato", "wd_trayectoria"))
            DBI::dbExecute(con,
                sprintf("DELETE FROM %s WHERE qid IN (%s)", t, lista))
        if (nrow(img)) DBI::dbAppendTable(con, "wd_imagen", data.frame(
            qid = img$qid, archivo = img$archivo, url_pagina = img$url_pagina,
            url_miniatura = img$url_miniatura, autor = img$autor,
            licencia = img$licencia,
            licencia_url = img$licencia_url, ruta_local = NA_character_,
            sha256 = NA_character_, capturado_en = ahora
        ))
        if (nrow(enl)) DBI::dbAppendTable(
            con, "wd_enlace",
            data.frame(qid = enl$qid, propiedad = enl$prop, tipo = enl$tipo,
                url = enl$url)
        )
        if (nrow(dat)) DBI::dbAppendTable(
            con, "wd_dato",
            data.frame(qid = dat$qid, propiedad = dat$prop, valor = dat$val)
        )
        if (nrow(tr)) DBI::dbAppendTable(con, "wd_trayectoria", data.frame(
            qid = tr$qid, propiedad = tr$prop, item_qid = tr$item_qid,
            etiqueta = tr$etiqueta,
            desde = tr$desde, hasta = tr$hasta, ambito = tr$ambito,
            regla_orden = tr$regla_orden, referencias = tr$referencias
        ))
        # correcciones locales (modelo/verdad/enlaces_corregidos.csv), siempre
        # después de cargar
        wd_enlaces_corregir(con)
        .historial(
            con, "wd_ficha", "*", "reemplazo",
            list(
                qids = length(qids), imagenes = nrow(img), enlaces = nrow(enl),
                trayectoria = nrow(tr)
            )
        )
    })
    message(sprintf(
        paste0("Wikidata: %d QID · %d imágenes · %d enlaces · %d fechas de ",
            "nacimiento · %d trayectoria"),
        length(qids), nrow(img), nrow(enl), nrow(dat), nrow(tr)
    ))
    # cargos (P39, regla:wd-p39-v1): la recarga borra la trayectoria de cada
    # QID, así que se vuelven a cargar aquí
    org <- file.path("fuentes", "WIKIDATA", "extracto", "p39_organismos.tsv")
    if (file.exists(org)) wd_p39_cargar(con, org, aplicar = TRUE)
    invisible(length(qids))
}

#' Copia local (respaldo) de las miniaturas de las fotos
#'
#' Reanudable: solo descarga las que no tienen copia válida. Una petición
#' cada `pausa` segundos; ante 429 espera lo que indique Retry-After. Solo
#' guarda respuestas que son imagen (las páginas de error no se guardan).
#' @param dir Carpeta de archivo (p.ej. `fuentes/WIKIDATA`).
#' @param max Máximo de descargas en esta llamada.
#' @export
wikidata_imagenes_respaldar <- function(con, dir, pausa = 2, max = Inf) {
    dir_img <- file.path(dir, "imagenes")
    dir.create(dir_img, showWarnings = FALSE, recursive = TRUE)
    pend <- DBI::dbGetQuery(con, "SELECT qid, url_miniatura
        FROM wd_imagen
        WHERE sha256 IS NULL AND url_miniatura IS NOT NULL")
    pend <- utils::head(pend, max)
    ok <- 0L
    for (i in seq_len(nrow(pend))) {
        ext <- tolower(tools::file_ext(sub("\\?.*", "", pend$url_miniatura[i])))
        ruta <- file.path(dir_img, paste0(pend$qid[i], ".", ext))
        resp <- tryCatch(
            httr2::request(pend$url_miniatura[i]) |>
                httr2::req_user_agent(.UA_PROYECTO) |>
                httr2::req_retry(
                    max_tries = 5,
                    is_transient = function(r) httr2::resp_status(r) %in%
                    c(429, 503), backoff = function(k) 30 * k
                ) |>
                httr2::req_perform(),
            error = function(e) {
                message("  ", pend$qid[i], ": ", conditionMessage(e))
                NULL
            }
        )
        if (!is.null(resp) &&
            grepl("^image/", httr2::resp_content_type(resp))) {
            writeBin(httr2::resp_body_raw(resp), ruta)
            DBI::dbExecute(con,
                "UPDATE wd_imagen SET ruta_local = ?, sha256 = ? WHERE qid = ?",
                params = list(ruta,
                    digest::digest(file = ruta, algo = "sha256"), pend$qid[i])
            )
            ok <- ok + 1L
        }
        if (i %% 50 == 0) message(format(Sys.time()),
            sprintf(" · %d/%d", i, nrow(pend)))
        Sys.sleep(pausa)
    }
    message("Respaldo de imágenes: ", ok, " de ", nrow(pend))
    invisible(ok)
}

# --- Autor y licencia desde la página del archivo en Commons ---
# El robots.txt de Commons prohíbe /w/ (API) y /wiki/Special:, pero permite
# /wiki/File:. La página del archivo trae la plantilla de información
# (#fileinfotpl_aut) y la de licencia (.licensetpl_short / _link).

# Licencias libres admitidas (las mismas familias que ya hay en wd_imagen).
# Se descartan NC/ND y lo que no se reconozca.
.licencia_libre <- function(x) {
    !is.na(x) &
        !grepl("\\b(NC|ND)\\b|non-?commercial|no derivatives|fair use", x,
            ignore.case = TRUE) &
        grepl(paste0(
            "^(CC BY|CC-BY|CC0|Public domain|PD|PDM|Attribution|European ",
            "Parliament|GFDL|", "Copyrighted free use|No restrictions)"
        ), x, ignore.case = TRUE)
}

.commons_pagina_leer <- function(html) {
    h <- xml2::read_html(html)
    txt <- function(x) if (length(x)) trimws(gsub("\\s+", " ",
        xml2::xml_text(x[[1]]))) else NA_character_
    td <- xml2::xml_find_all(h,
        "//td[@id='fileinfotpl_aut']/following-sibling::td[1]")
    aut <- NA_character_
    if (length(td)) {
        td <- td[[1]]
        # plantilla Creator/Institution: solo el nombre; varias lenguas: la
        # española
        cre <- xml2::xml_find_all(td,
            ".//*[@id='creator' or contains(concat(' ',@class,' '),' fn ')]")
        es <- xml2::xml_find_all(td, ".//div[@lang='es']")
        if (length(cre)) aut <- txt(cre)
        else if (length(es)) {
            xml2::xml_remove(xml2::xml_find_all(es[[1]],
                ".//span[contains(@class,'language')]"))
            aut <- txt(es)
        } else {
            xml2::xml_remove(xml2::xml_find_all(td, ".//table|.//style"))
            aut <- txt(list(td))
            # «[Nombre https://…]»: enlace externo sin formato; se queda el
            # nombre si lo hay
            sin_url <- trimws(gsub("\\s+", " ",
                gsub("\\[|\\]|https?://\\S+", " ", aut)))
            if (nzchar(sin_url) && !identical(sin_url, "(youtube)") &&
                !identical(sin_url, "(flickr)")) aut <- sin_url
        }
    }
    if (!is.na(aut) && aut %in% c("false", "true")) aut <- NA_character_
    if (is.na(aut) ||
        !nzchar(aut)) aut <- txt(xml2::xml_find_all(h,
            paste0("//*[contains(@class,'licensetpl_attr') and not(contains(",
                "@class,'licensetpl_attr_req'))]")))
    aut <- sub("^(Author|Autor)\\s*:?\\s*", "", aut)
    lic <- xml2::xml_find_all(h,
        "//*[contains(concat(' ',@class,' '),' licensetpl ')]")
    lic_corta <- NA_character_
    lic_url <- NA_character_
    if (length(lic)) {
        l1 <- lic[[1]]
        lic_corta <- txt(xml2::xml_find_all(l1,
            ".//*[contains(@class,'licensetpl_short')]"))
        lic_url <- txt(xml2::xml_find_all(l1,
            paste0(".//*[contains(@class,'licensetpl_link') and not(contains(",
                "@class,'licensetpl_link_req'))]")))
    } else {
        lic_corta <- txt(xml2::xml_find_all(h,
            "//*[contains(@class,'licensetpl_short')]"))
    }
    img <- xml2::xml_find_all(h, "//div[@id='file']//img")
    mini <- if (length(img)) xml2::xml_attr(img[[1]], "src") else NA_character_
    if (!is.na(mini) && startsWith(mini, "//")) mini <- paste0("https:", mini)
    if (!is.na(lic_url) &&
        startsWith(lic_url, "//")) lic_url <- paste0("https:", lic_url)
    list(
        autor = if (is.na(aut) || !nzchar(aut)) NA_character_ else substr(aut,
            1, 300),
        licencia = lic_corta,
        licencia_url = if (is.na(lic_url) ||
            !nzchar(lic_url)) NA_character_ else lic_url,
        url_miniatura = mini
    )
}

#' Foto de Commons con autor y licencia leídos de la página del archivo
#'
#' Para los QID dados (por defecto, los verificados con P18 en el extracto y
#' sin fila en `wd_imagen`), pide la página
#' `https://commons.wikimedia.org/wiki/File:<archivo>` (permitida por el
#' robots.txt; la API no), una cada `pausa` segundos, y guarda en `wd_imagen`
#' solo las de licencia libre y con autor. La página HTML se archiva en
#' `dir/commons_paginas/<qid>.html`.
#' @param qids QID a consultar (`NULL`: los pendientes verificados).
#' @param dir Carpeta de archivo (p.ej. `fuentes/WIKIDATA`).
#' @return Invisible: data.frame con el resultado por QID.
#' @export
wikidata_imagenes_pagina <- function(con, qids = NULL, dir = "fuentes/WIKIDATA",
    pausa = 3) {
    previo <- .como_conector("wikidata")
    on.exit(.restaurar_usuario(previo), add = TRUE)
    if (is.null(qids))
        qids <- DBI::dbGetQuery(con, "SELECT DISTINCT wikidata_qid
            FROM ente
            WHERE wikidata_qid IS NOT NULL AND wikidata_qid NOT IN (SELECT qid
                FROM wd_imagen)")[[1]]
    f <- .wd_tsv("ficha.tsv.gz", qids)
    f <- f[f$prop == "P18" & f$rango != "deprecated", ]
    f <- f[order(f$qid, f$rango != "preferred"), ]
    f <- f[!duplicated(f$qid), ]
    dir_html <- file.path(dir, "commons_paginas")
    dir.create(dir_html, showWarnings = FALSE, recursive = TRUE)
    res <- data.frame(qid = f$qid, archivo = f$valor, estado = NA_character_,
        licencia = NA_character_)
    for (i in seq_len(nrow(f))) {
        archivo <- f$valor[i]
        url <- paste0(
            "https://commons.wikimedia.org/wiki/File:",
            utils::URLencode(gsub(" ", "_", archivo), reserved = TRUE)
        )
        resp <- tryCatch(
            httr2::request(url) |> httr2::req_user_agent(.UA_PROYECTO) |>
                httr2::req_retry(
                    max_tries = 3,
                    is_transient = function(r) httr2::resp_status(r) %in%
                    c(429, 503), backoff = function(k) 60 * k
                ) |>
                httr2::req_error(is_error = function(r) FALSE) |>
            httr2::req_perform(), error = function(e) NULL
        )
        Sys.sleep(pausa)
        if (is.null(resp) || httr2::resp_status(resp) != 200) {
            res$estado[i] <- paste("http",
                if (is.null(resp)) "error" else httr2::resp_status(resp))
            next
        }
        html <- httr2::resp_body_string(resp)
        writeLines(html, file.path(dir_html, paste0(f$qid[i], ".html")),
            useBytes = TRUE)
        d <- .commons_pagina_leer(html)
        res$licencia[i] <- d$licencia
        if (!.licencia_libre(d$licencia)) {
            res$estado[i] <- "licencia no libre o sin licencia"
            next
        }
        if (is.na(d$autor)) {
            res$estado[i] <- "sin autor"
            next
        }
        if (is.na(d$url_miniatura)) {
            res$estado[i] <- "sin miniatura"
            next
        }
        .transaccion_escritura(con, {
            DBI::dbExecute(con, "INSERT OR REPLACE INTO wd_imagen (qid,
                    archivo, url_pagina, url_miniatura, autor, licencia,
                    licencia_url, ruta_local, sha256, capturado_en)
                VALUES (?, ?, ?, ?, ?, ?, ?, NULL, NULL, ?)",
                params = list(f$qid[i], archivo, url, d$url_miniatura, d$autor,
                    d$licencia, d$licencia_url, .ahora())
            )
        })
        res$estado[i] <- "guardada"
        if (i %% 20 == 0) message(format(Sys.time()),
            sprintf(" · %d/%d", i, nrow(f)))
    }
    .transaccion_escritura(con, .historial(
        con, "wd_imagen", "*", "commons_pagina",
        list(consultadas = nrow(res),
            guardadas = sum(res$estado == "guardada", na.rm = TRUE))
    ))
    message("Commons (página del archivo): ",
        sum(res$estado == "guardada", na.rm = TRUE), " de ", nrow(res),
        " guardadas")
    invisible(res)
}
