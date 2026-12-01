# =============================================================================
# obra.R  —  Obra publicada: catálogo de la Biblioteca Nacional de España
#
# Fuente: catálogo de la BNE por SRU (servicio estándar de bibliotecas,
# público y sin clave; datos.bne.es y bne.es bloquean el acceso automático).
# Se busca a cada persona por su nombre en forma de catálogo, «Apellidos,
# Nombre», tal y como lo publica el Congreso (ente_identificador
# congreso_diputado), y se guarda solo lo que el registro MARC dice literal:
# título, editorial, año, ISBN y el papel de la persona (autor, prologuista…).
#
# Contra homónimos:
#   - la persona tiene que figurar como autora o colaboradora (campos 100 y
#     700), no basta con que el libro trate de ella (campo 600, materia);
#   - si el mismo nombre aparece con fechas de vida distintas en el catálogo
#     («1951-» y «1978-»), todo queda como `ambiguo` y no se publica;
#   - lo publicado avisa de que es una coincidencia de nombre en el catálogo.
#
# Si con el nombre completo no hay nada, se prueba con un solo apellido
# («Sánchez, Pedro»), que trae muchos homónimos: solo se acepta un registro si
# su año de nacimiento coincide con el de Wikidata (dos fuentes que concuerdan).
# Sin año en el registro o en Wikidata, no se acepta.
#
# API pública:
#   obra_bne()  →  busca y guarda la obra de cada persona en la BNE
# =============================================================================

.BNE_SRU <- "https://bne.alma.exlibrisgroup.com/view/sru/34BNE_INST"
.BNE_REGISTRO <- paste0("https://catalogo.bne.es/discovery/fulldisplay?docid=a",
                         "lma%s&vid=34BNE_INST:BNE")

# Tipo de registro según la cabecera MARC (posiciones 6 y 7)
.marc_tipo <- function(leader) {
    t <- substr(leader, 7, 7)
    n <- substr(leader, 8, 8)
    ifelse(t %in% c("a", "t") & n == "m", "libro",
        ifelse(t == "a" & n == "s", "publicación periódica",
            ifelse(t == "a" & n %in% c("a", "b"), "artículo o capítulo",
                ifelse(
                    t == "i", "audio",
                    ifelse(t == "j", "música", ifelse(t == "g", "vídeo",
                        ifelse(t == "e", "mapa", "otro")
                    ))
                )
            )
        )
    )
}

# Nombre comparable: sin tildes, mayúsculas ni puntuación final
.nombre_cmp <- function(x) {
    x <- iconv(tolower(x), "UTF-8", "ASCII//TRANSLIT")
    trimws(gsub("\\s+", " ", gsub("[^a-z, ]", " ", x)))
}

.limpiar_marc <- function(x) trimws(sub("\\s*[:;,/.]+\\s*$", "", x))

# Registros de una página SRU → data.frame con la persona en 100/700
.bne_filas <- function(doc, encabezamiento) {
    ns <- c(
        s = "http://www.loc.gov/zing/srw/", m = "http://www.loc.gov/MARC21/slim"
    )
    recs <- xml2::xml_find_all(doc, ".//m:record", ns)
    objetivo <- .nombre_cmp(encabezamiento)
    filas <- lapply(recs, function(r) {
        sub <- function(tag, code) xml2::xml_text(xml2::xml_find_all(
            r,
            sprintf("m:datafield[@tag='%s']/m:subfield[@code='%s']", tag, code),
            ns
        ))
        autores <- xml2::xml_find_all(
            r, "m:datafield[@tag='100' or @tag='700']", ns
        )
        hit <- NULL
        for (a in autores) {
            nom <- xml2::xml_text(
                xml2::xml_find_first(a, "m:subfield[@code='a']", ns)
            )
            if (!is.na(nom) && .nombre_cmp(.limpiar_marc(nom)) == objetivo) {
                rol <- xml2::xml_text(
                    xml2::xml_find_all(a, "m:subfield[@code='e']", ns)
                )
                hit <- list(
                    nombre = .limpiar_marc(nom),
                    fechas = .limpiar_marc(xml2::xml_text(
                        xml2::xml_find_first(a, "m:subfield[@code='d']", ns)
                    )),
                    rol = if (length(rol)) paste(
                        unique(.limpiar_marc(rol)), collapse = ", "
                    )
                    else if (xml2::xml_attr(
                        a, "tag"
                    ) == "100") "autor" else "colaborador"
                )
                break
            }
        }
        if (is.null(hit)) return(NULL)
        tit <- paste(
            c(.limpiar_marc(sub("245", "a")), .limpiar_marc(sub("245", "b"))),
            collapse = ": "
        )
        fecha <- c(sub("264", "c"), sub("260", "c"))[1]
        data.frame(
            registro = xml2::xml_text(
                xml2::xml_find_first(r, "m:controlfield[@tag='001']", ns)
            ),
            tipo = .marc_tipo(
                xml2::xml_text(xml2::xml_find_first(r, "m:leader", ns))
            ),
            titulo = if (nzchar(tit)) tit else NA_character_,
            anio = if (!is.na(fecha)) regmatches(
                fecha,
                regexpr("[0-9]{4}", fecha)
            )[1] %||% NA_character_ else NA_character_,
            editorial = .limpiar_marc(c(sub("264", "b"), sub("260", "b"))[1]),
            lugar = .limpiar_marc(c(sub("264", "a"), sub("260", "a"))[1]),
            isbn = gsub("[^0-9Xx-]", "", sub("020", "a")[1]) %||% NA_character_,
            rol = hit$rol, nombre_registro = hit$nombre,
            fechas_registro = if (is.na(hit$fechas) || !nzchar(
                hit$fechas
            )) NA_character_ else hit$fechas
        )
    })
    do.call(rbind, filas)
}

# Todas las páginas SRU de un nombre → filas con la persona en 100/700
.bne_buscar <- function(
    nombre, ente_id, dir, pausa, max_registros, sufijo = ""
) {
    filas <- NULL
    inicio <- 1
    total <- 0L
    repeat {
        r <- tryCatch(
            httr2::request(.BNE_SRU) |>
                httr2::req_url_query(
                    version = "1.2", operation = "searchRetrieve",
                    recordSchema = "marcxml",
                    maximumRecords = 50, startRecord = inicio, query = sprintf(
                        'alma.creator="%s"', nombre
                    )
                ) |>
                httr2::req_user_agent(.UA_PROYECTO) |>
                httr2::req_retry(max_tries = 3) |> httr2::req_timeout(
                    60
                ) |> httr2::req_perform(),
            error = function(e) NULL
        )
        if (is.null(r)) break
        txt <- httr2::resp_body_string(r)
        doc <- xml2::read_xml(txt)
        total <- suppressWarnings(as.integer(xml2::xml_text(
            xml2::xml_find_first(
            doc, ".//s:numberOfRecords", c(s = "http://www.loc.gov/zing/srw/")
        ))))
        if (is.na(total) || total == 0) {
            total <- 0L
            break
        }
        ruta <- file.path(
            dir, sprintf("%s%s_%03d.xml", ente_id, sufijo, inicio %/% 50 + 1)
        )
        writeLines(txt, ruta, useBytes = TRUE)
        f <- .bne_filas(doc, nombre)
        if (!is.null(f)) {
            f$ruta_xml <- normalizePath(ruta)
            f$sha256_xml <- digest::digest(file = ruta, algo = "sha256")
            filas <- rbind(filas, f)
        }
        inicio <- inicio + 50
        if (inicio > min(total, max_registros)) break
        Sys.sleep(pausa)
    }
    if (!is.null(filas)) filas <- filas[
        !duplicated(filas$registro) &
            !is.na(filas$titulo),
    ]
    list(filas = filas, total = total)
}

# «Martínez Ferro, María Valentina» → «Martínez, María Valentina»; respeta
# partículas iniciales («de Luis Rodríguez, Teófilo» → «de Luis, Teófilo»)
.bne_un_apellido <- function(x) {
    p <- strsplit(x, ",\\s*")[[1]]
    if (length(p) < 2) return(NA_character_)
    w <- strsplit(trimws(p[1]), "\\s+")[[1]]
    k <- 1
    while (
        k < length(w) &&
            tolower(w[k]) %in% c("de", "del", "la", "las", "los", "y", "i")
    ) k <- k + 1
    if (k >= length(w)) return(NA_character_) # ya tiene un solo apellido
    paste0(paste(w[seq_len(k)], collapse = " "), ", ", trimws(p[2]))
}

.anio_fechas <- function(x) suppressWarnings(
    as.integer(sub("^\\D*(\\d{4}).*$", "\\1", x))
)

#' Obra de cada persona en el catálogo de la Biblioteca Nacional de España
#'
#' Busca por el nombre en forma de catálogo que publica el Congreso y guarda
#' los registros en los que la persona figura como autora o colaboradora. El
#' XML de cada consulta se archiva con su sha256. Reanudable: las personas ya
#' consultadas (historial `obra_bne`) no se repiten salvo `rehacer = TRUE`.
#'
#' @param personas ids de ente; `NULL` = todas las que tienen nombre del
#' Congreso.
#' @param pausa Segundos entre consultas (servicio público: sin prisa).
#' @return data.frame por persona: registros, guardados, ambiguo (invisible).
#' @export
obra_bne <- function(con, dir = "fuentes/OBRA/bne", personas = NULL, pausa = 1,
                     max_registros = 4000, rehacer = FALSE) {
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    p <- DBI::dbGetQuery(con, "SELECT ente_id, MIN(valor) encabezamiento
        FROM ente_identificador
        WHERE sistema = 'congreso_diputado' AND valor LIKE '%,%'
        GROUP BY ente_id")
    if (!is.null(personas)) p <- p[p$ente_id %in% personas, ]
    if (!rehacer) {
        hechas <- DBI::dbGetQuery(
            con,
            paste0(
                "SELECT DISTINCT registro_id FROM ",
                "historial WHERE accion = 'obra_bne'"
            )
        )$registro_id
        p <- p[!p$ente_id %in% hechas, ]
    }
    # Año de nacimiento según Wikidata: QID verificado o, si no, la única
    # propuesta de la persona (para distinguir homónimos, nunca para publicar)
    nac <- DBI::dbGetQuery(con, "
        SELECT x.ente_id, substr(MIN(d.valor), 1, 4) anio
        FROM ( SELECT id ente_id, wikidata_qid qid FROM ente WHERE wikidata_qid
            IS NOT NULL UNION ALL SELECT ente_id, MIN(valor) FROM
            identificador_propuesta WHERE sistema = 'wikidata' AND estado =
            'candidata' GROUP BY ente_id HAVING COUNT(*) = 1) x
        JOIN wd_dato d ON d.qid = x.qid AND d.propiedad = 'P569'
        GROUP BY x.ente_id")
    nac <- setNames(as.integer(nac$anio), nac$ente_id)
    res <- vector("list", nrow(p))
    for (i in seq_len(nrow(p))) {
        id <- p$ente_id[i]
        anio <- unname(nac[id])
        b <- .bne_buscar(p$encabezamiento[i], id, dir, pausa, max_registros)
        filas <- b$filas
        total <- b$total
        amb <- FALSE
        if (!is.null(filas) && nrow(filas)) {
            fy <- stats::na.omit(.anio_fechas(filas$fechas_registro))
            # homónimos: fechas distintas para el mismo nombre, o contrarias a
            # Wikidata
            amb <- length(unique(fy)) > 1 || (
                length(anio) &&
                    !is.na(anio) &&
                    length(fy) &&
                    any(fy != anio)
            )
            filas$coincidencia <- if (amb) "ambiguo" else "encabezamiento"
        } else if (
            length(anio) &&
                !is.na(anio) &&
                !is.na(v <- .bne_un_apellido(p$encabezamiento[i]))
        ) {
            Sys.sleep(pausa)
            b2 <- .bne_buscar(
                v, id, dir, pausa, max_registros, sufijo = "_un_apellido"
            )
            total <- b2$total
            filas <- b2$filas
            if (!is.null(filas)) {
                filas <- filas[
                    !is.na(.anio_fechas(filas$fechas_registro)) &
                        .anio_fechas(filas$fechas_registro) == anio,
                ]
                if (nrow(
                    filas
                )) filas$coincidencia <- "apellido_nacimiento" else
                    filas <- NULL
            }
        }
        n <- 0L
        if (!is.null(filas) && nrow(filas)) {
            ya <- DBI::dbGetQuery(
                con,
                paste0("SELECT registro FROM obra WHERE ente_id = ? AND ",
                        "fuente = 'bne'"),
                params = list(id)
            )$registro
            filas <- filas[!filas$registro %in% ya, ]
            if (nrow(filas)) {
                filas$id <- vapply(
                    seq_len(nrow(filas)), function(k) nuevo_id("obr"), ""
                )
                filas$ente_id <- id
                filas$fuente <- "bne"
                filas$estado <- "candidata"
                filas$url <- sprintf(.BNE_REGISTRO, filas$registro)
                filas$descubierto_en <- .ahora()
                DBI::dbAppendTable(con, "obra", filas)
                n <- nrow(filas)
            }
        }
        .historial(
            con, "ente", id, "obra_bne",
            list(registros = total, guardados = n, ambiguo = amb)
        )
        res[[i]] <- data.frame(
            ente_id = id, registros = total, guardados = n, ambiguo = amb
        )
        if (i %% 100 == 0) message(
            sprintf("BNE: %d de %d personas", i, nrow(p))
        )
        Sys.sleep(pausa)
    }
    res <- do.call(rbind, res)
    if (!is.null(res)) message(sprintf(
        "BNE: %d personas consultadas · %d con obra · %d obras · %d ambiguas",
        nrow(res), sum(res$guardados > 0), sum(res$guardados), sum(res$ambiguo)
    ))
    invisible(res)
}
