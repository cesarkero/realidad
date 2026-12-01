# =============================================================================
# opinion.R  —  OPINIÓN: quién opina, dónde y de quién
#
# Primera fuente: las piezas de las secciones de opinión de los medios. Cada
# hora obra_columnas() descarga los feeds (modelo/obra/columnas_feeds.csv) y
# los archiva con su sha256. opinion_columnas() lee los archivos aún no leídos
# y guarda en `columna` todas las piezas, firme quien firme, y en
# `columna_ente` las personas de la base que nombran el título o la
# entradilla (mismas claves de nombre que HOY: medios_claves()).
#
# Solo título, entradilla, firma, fecha y enlace: el texto se lee en el
# original. Nada se resume ni se califica: que una pieza nombre a alguien no
# dice si lo critica o lo defiende.
#
# API pública:
#   opinion_columnas()   →  feeds archivados → columna, columna_ente
#   opinion_exportar()   →  web/datos/opinion.json
# =============================================================================

# Piezas de un feed RSS o Atom: titulo, url, autor, entradilla, fecha
.feed_opinion <- function(ruta) {
    x <- tryCatch(xml2::read_xml(ruta), error = function(e) NULL)
    if (is.null(x)) return(NULL)
    xml2::xml_ns_strip(x)
    it <- xml2::xml_find_all(x, "//item | //entry")
    if (!length(it)) return(NULL)
    txt <- function(xp) vapply(it, function(n) {
        v <- xml2::xml_find_first(n, xp)
        if (inherits(v, "xml_missing")) NA_character_ else trimws(
            xml2::xml_text(v)
        )
    }, "")
    href <- vapply(it, function(n) {
        v <- xml2::xml_attr(
            xml2::xml_find_first(n, "./*[local-name()='link']"), "href"
        )
        if (is.na(v)) NA_character_ else v
    }, "")
    # por nombre local: con prefijo (dc:creator) xml_ns_strip() no basta
    ln <- function(...) paste0(
        "./", paste(sprintf("*[local-name()='%s']", c(...)), collapse = "/")
    )
    a <- data.frame(
        titulo = txt(ln("title")), url = ifelse(
            is.na(href), txt(ln("link")), href
        ),
        autor = txt(ln("creator")), autor2 = txt(ln(
            "author", "name"
        )), autor3 = txt(ln("author")),
        entradilla = txt(ln("description")), resumen = txt(ln("summary")),
        fecha = .iso_utc(ifelse(
            is.na(txt(ln("pubDate"))), txt(ln("updated")), txt(ln("pubDate"))
        ))
    )
    a$autor <- ifelse(
        is.na(a$autor), ifelse(is.na(a$autor2), a$autor3, a$autor2), a$autor
    )
    a$entradilla <- ifelse(is.na(a$entradilla), a$resumen, a$entradilla)
    # sin HTML; corta a 400 caracteres (la entradilla, no el cuerpo)
    a$entradilla <- substr(.texto_plano(a$entradilla), 1, 400)
    a$autor <- trimws(sub("\\s*\\(.*$", "", a$autor))
    a[
        !is.na(a$url) & !is.na(a$titulo),
        c("titulo", "url", "autor", "entradilla", "fecha")
    ]
}

#' Guardar las piezas de opinión de los feeds archivados
#'
#' Lee los XML de `dir` cuyo sha256 aún no consta en `columna` y guarda las
#' piezas nuevas (por URL), con su firma y las personas que nombran.
#' @export
opinion_columnas <- function(
    con, feeds = "modelo/obra/columnas_feeds.csv", dir = "fuentes/OBRA/prensa",
    claves = medios_claves(con)
) {
    fe <- utils::read.csv(feeds, colClasses = "character", encoding = "UTF-8")
    ya_sha <- DBI::dbGetQuery(
        con, "SELECT DISTINCT sha256_xml FROM columna"
    )$sha256_xml
    fi <- .firmas_personas(con)
    nuevas <- 0L
    menciones <- 0L
    for (ruta in sort(list.files(dir, "\\.xml$", full.names = TRUE))) {
        sha <- digest::digest(file = ruta, algo = "sha256")
        if (sha %in% ya_sha) next
        feed <- sub("_[0-9]{14}\\.xml$", "", basename(ruta))
        a <- .feed_opinion(ruta)
        if (is.null(a) || !nrow(a)) next
        ya <- DBI::dbGetQuery(con, sprintf(
            "SELECT url FROM columna WHERE url IN (%s)",
            paste0("'", gsub("'", "''", a$url), "'", collapse = ", ")
        ))$url
        a <- a[!a$url %in% ya & !duplicated(a$url), ]
        if (!nrow(a)) next
        a$id <- vapply(seq_len(nrow(a)), function(j) nuevo_id("col"), "")
        a$ente_id <- fi$ente_id[match(
            .sin_tildes(ifelse(is.na(a$autor), "", a$autor)), fi$firma
        )]
        # solo con algo más que el nombre (regla:firma-ente-v1)
        a$ente_id[is.na(.firma_ente_valida(
            con, a$autor, a$ente_id, fe$medio[match(feed, fe$id)] %||% feed,
            a$fecha
        ))] <- NA
        m <- .menciones(
            data.frame(
                id = a$id, titulo = a$titulo, descripcion = a$entradilla
            ),
            claves
        )
        .transaccion(con, {
            DBI::dbAppendTable(con, "columna", data.frame(
                id = a$id, url = a$url, medio = fe$medio[match(
                    feed, fe$id
                )] %||% feed, feed_id = feed, autor = a$autor,
                ente_id = a$ente_id, titulo = a$titulo,
                entradilla = a$entradilla, fecha = a$fecha,
                ruta_xml = normalizePath(
                    ruta
                ), sha256_xml = sha, descubierto_en = .ahora()
            ))
            if (!is.null(m)) DBI::dbAppendTable(con, "columna_ente", data.frame(
                columna_id = m$pieza_id, ente_id = m$ente_id, campo = ifelse(
                    m$campo == "titulo", "titulo", "entradilla"
                )
            ))
        })
        nuevas <- nuevas + nrow(a)
        menciones <- menciones + if (is.null(m)) 0L else nrow(m)
    }
    message(sprintf(
        "Opinión: %d piezas nuevas · %d menciones de personas", nuevas,
        menciones
    ))
    invisible(nuevas)
}

# Firma → persona de la base, endurecido (regla:firma-ente-v1).
# Una firma que coincide con el nombre de una persona de la base solo se une
# a ella si hay algo más que el nombre:
#   - modelo/tertulias/identidad.csv la da por buena («si»; un «no» la quita);
#   - el nombre es poco frecuente: menos de 1 persona en España (INE);
#   - es el nombre completo con los dos apellidos, como lo publica el Congreso
#     o el Senado;
#   - Wikidata le da empleo o pertenencia (P108/P463) en ese mismo medio.
# Y nunca si la persona murió antes de la columna. Si no, la pieza queda
# como firma, sin ente. Devuelve el motivo de la unión (NA = sin ente).
.firma_ente_valida <- function(con, autor, ente_id, medio, dia) {
    n <- length(autor)
    motivo <- rep(NA_character_, n)
    k <- which(!is.na(ente_id) & !is.na(autor) & nzchar(trimws(autor)))
    if (!length(k)) return(motivo)
    raiz <- .raiz()
    an <- .vin_norm(autor)
    rv <- utils::read.csv(
        file.path(raiz, "modelo", "tertulias", "identidad.csv"),
        colClasses = "character", encoding = "UTF-8"
    )
    clave <- paste(an, ente_id)
    si <- clave %in% paste(.vin_norm(rv$nombre), rv$ente_id)[
        rv$decision ==
            "si"
    ]
    no <- clave %in% paste(.vin_norm(rv$nombre), rv$ente_id)[
        rv$decision ==
            "no"
    ]
    muerto <- .rechazo_cruce(
        con, autor, ente_id, substr(dia, 1, 10), rep("firma", n), medio
    )
    ine <- .vin_ine(file.path(raiz, "fuentes", "VINCULOS"))
    hom <- rep(Inf, n)
    hom[k] <- vapply(
        autor[k],
        function(a) tryCatch(.vin_homonimos(a, ine), error = function(e) Inf), 0
    )
    # nombre completo con dos apellidos (sin contar partículas)
    ids <- unique(ente_id[k])
    d <- DBI::dbGetQuery(con, sprintf("SELECT DISTINCT ente_id, valor
        FROM ente_identificador
        WHERE sistema IN ('congreso_diputado', 'senado_senador') AND ente_id IN
            (%s)", .lista_sql(ids)))
    p <- strsplit(d$valor, ",\\s*")
    ok <- lengths(p) == 2
    d <- d[ok, ]
    p <- p[ok]
    ape <- trimws(vapply(p, `[`, "", 1))
    nom <- trimws(vapply(p, `[`, "", 2))
    n_ape <- vapply(
        .vin_tokens(ape), function(w) sum(nzchar(w) & !w %in% .VIN_PARTICULAS),
        0L
    )
    segundo <- vapply(strsplit(nom, "\\s+"), function(w) w[length(w)], "")
    d2 <- d[n_ape >= 2, ]
    comp <- unique(rbind(
        data.frame(e = d2$ente_id, f = .vin_norm(paste(nom, ape)[n_ape >= 2])),
        data.frame(
            e = d2$ente_id, f = .vin_norm(paste(segundo, ape)[n_ape >= 2])
        )
    ))
    completo <- clave %in% paste(comp$f, comp$e)
    # Wikidata: empleo o pertenencia en el mismo medio
    wd <- rep(FALSE, n)
    pend <- k[!(si[k] | hom[k] < 1 | completo[k])]
    if (length(pend)) {
        q <- DBI::dbGetQuery(con, sprintf("SELECT id ente_id, wikidata_qid qid
            FROM ente
            WHERE id IN (%1$s) AND wikidata_qid IS NOT NULL
            UNION SELECT ente_id, valor
            FROM ente_identificador
            WHERE sistema = 'wikidata' AND ente_id IN (%1$s)",
            .lista_sql(unique(ente_id[pend]))))
        if (nrow(q)) {
            decl <- tryCatch(.wd_personas_decl(), error = function(e) NULL)
            em <- if (!is.null(decl)) decl[
                decl$qid %in% q$qid & decl$prop %in% c("P108", "P463"),
                c("qid", "valor")
            ] else data.frame(qid = character(0), valor = character(0))
            if (nrow(em)) {
                et <- .wd_etiquetas(unique(em$valor))
                em$medio <- unname(et[em$valor])
            } else em$medio <- character(0)
            pm <- .pm_wikidata()
            if (!is.null(pm)) {
                x <- .pm_partes(pm$qid, pm$medios)
                x <- x[x$qid %in% q$qid, ]
                em <- rbind(
                    em[, c("qid", "medio")],
                    data.frame(qid = x$qid, medio = x$etiqueta)
                )
            }
            em <- em[!is.na(em$medio), c("qid", "medio")]
            if (nrow(em)) {
                em$canon <- .vin_norm(.pm_medio(em$medio))
                mc <- .vin_norm(.pm_medio(medio))
                for (i in pend) wd[i] <- mc[i] %in% em$canon[
                    em$qid %in%
                        q$qid[q$ente_id == ente_id[i]]
                ]
            }
        }
    }
    motivo[k] <- ifelse(no[k] | muerto[k], NA,
        ifelse(si[k], "identidad.csv",
            ifelse(
                hom[k] < 1,
                sprintf(
                    "nombre poco frecuente: unas %.2f personas en España (INE)",
                    hom[k]
                ),
                ifelse(completo[k], "nombre completo con los dos apellidos",
                    ifelse(
                        wd[k],
                        "Wikidata: empleo o pertenencia en el mismo medio", NA
                    )
                )
            )
        )
    )
    motivo
}

# Firma institucional (editorial, el propio medio, sin firma): no es una persona
.firma_institucional <- function(autor, medio) {
    a <- trimws(ifelse(is.na(autor), "", autor))
    !nzchar(a) | grepl(
        "^(editorial|redacción|opinión|tribuna|el país|la vanguardia)$", a,
        ignore.case = TRUE
    ) |
        .sin_tildes(a) == .sin_tildes(medio) | (
        a == toupper(a) &
            grepl("[A-Z]", a)
    )
}

#' Exportar OPINIÓN
#'
#' Escribe <dir>/opinion.json con las piezas de opinión de los últimos `dias`
#' días: medio, firma, título, fecha, enlace y personas que nombran; las
#' personas de la base (firmantes o nombradas) con su partido y familia.
#' @export
opinion_exportar <- function(
    con, dir = "web/datos", familias = "modelo/metapolitica/familias.csv",
    dias = 90
) {
    # sin hablantes excluidos (regla:hablantes-excluidos-v1,
    # R/publicar_filtros.R): al salir, solo reescribe los JSON que
    # los citen
    t_excl <- Sys.time() - 1
    on.exit(.excluir_en_salida(con, dir, t_excl, recursivo = FALSE), add = TRUE)
    desde <- format(Sys.Date() - dias)
    co <- DBI::dbGetQuery(con, "SELECT id, medio, autor, ente_id, titulo,
            entradilla, fecha, url
        FROM columna
        WHERE COALESCE(substr(fecha, 1, 10), substr(descubierto_en, 1, 10)) >=
            ?
        ORDER BY fecha DESC",
        params = list(desde)
    )
    ce <- DBI::dbGetQuery(con, sprintf(
        paste0(
            "SELECT columna_id, ente_id, campo FROM ",
            "columna_ente WHERE columna_id IN (%s)"
        ),
        .lista_sql(co$id)
    ))
    co$institucional <- .firma_institucional(co$autor, co$medio)
    fi <- .firmas_personas(con)
    co$coincidencia <- fi$tipo[
        match(.sin_tildes(ifelse(is.na(co$autor), "", co$autor)), fi$firma)
    ]
    # una firma solo se une a la ficha con algo más que el nombre
    # (regla:firma-ente-v1): sin eso se publica como firma
    co$ente_id[is.na(
        .firma_ente_valida(con, co$autor, co$ente_id, co$medio, co$fecha)
    )] <- NA
    co$coincidencia[is.na(co$ente_id)] <- NA
    co$menciones <- lapply(
        co$id, function(i) unique(ce$ente_id[ce$columna_id == i])
    )
    ids <- unique(c(stats::na.omit(co$ente_id), ce$ente_id))
    pe <- DBI::dbGetQuery(
        con,
        sprintf("SELECT id, nombre FROM ente WHERE id IN (%s)", .lista_sql(ids))
    )
    el <- DBI::dbGetQuery(con, "SELECT v.ente_a, e.nombre AS partido
        FROM ente_vinculo v
        JOIN ente e ON e.id = v.ente_b
        WHERE v.tipo = 'electo_por'
        ORDER BY v.desde DESC")
    el <- el[!duplicated(el$ente_a), ]
    fam <- utils::read.csv(
        familias, colClasses = "character", encoding = "UTF-8"
    )
    pe$partido <- el$partido[match(pe$id, el$ente_a)]
    pe$familia <- ifelse(
        is.na(pe$partido), NA_character_, .familia_de(pe$partido, fam)
    )
    # mini foto como en HOY (Wikimedia Commons, con autor y licencia para el
    # crédito)
    im <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT ente_id, url_miniatura, url_pagina, ",
            "autor, licencia FROM v_publico_imagen"
        )
    )
    im <- im[!duplicated(im$ente_id), ]
    # copia propia, sin cookies (R/fotos_commons.R)
    im$url_miniatura <- .foto_local(
        im$url_miniatura, im$autor, im$licencia, im$url_pagina
    )
    k <- match(pe$id, im$ente_id)
    pe$foto <- im$url_miniatura[k]
    pe$foto_pagina <- im$url_pagina[k]
    pe$foto_credito <- ifelse(
        is.na(k), NA_character_,
        paste0(
            "foto: ",
            ifelse(is.na(im$autor[k]), "Wikimedia Commons", im$autor[k]), " · ",
            im$licencia[k]
        )
    )
    # sin foto de Commons: la oficial (Congreso o La Moncloa, reutilización
    # «permitida») ya publicada por exportar_web() en <dir>/fotos/<ente_id>.jpg;
    # el crédito cita la fuente y la fecha de actualización, como piden sus
    # condiciones
    if (DBI::dbExistsTable(con, "persona_foto")) {
        fo <- DBI::dbGetQuery(
            con,
            paste0(
                "SELECT ente_id, sistema, autor, url_pagina, ",
                "actualizado_fuente, capturado_en ",
                "FROM v_publico_foto_oficial"
            )
        )
        fo <- fo[!duplicated(fo$ente_id), ]
        j <- match(pe$id, fo$ente_id)
        arch <- file.path(dir, "fotos", paste0(pe$id, ".jpg"))
        usa <- is.na(pe$foto) & !is.na(j) & file.exists(arch)
        fuente <- c(
            congreso = "Congreso de los Diputados", senado = "Senado",
            moncloa = "La Moncloa"
        )[fo$sistema[j]]
        cuando <- substr(
            ifelse(
                is.na(fo$actualizado_fuente[j]), fo$capturado_en[j],
                fo$actualizado_fuente[j]
            ),
            1, 10
        )
        pe$foto[usa] <- paste0("datos/fotos/", pe$id[usa], ".jpg")
        pe$foto_pagina[usa] <- fo$url_pagina[j][usa]
        pe$foto_credito[usa] <- paste0(
            "foto oficial: ", ifelse(is.na(fo$autor[j]), fuente, fo$autor[j]),
            " · actualizada ", cuando, " · reutilización permitida sin alterar"
        )[usa]
        message(sprintf(
            "Opinión: %d personas con foto oficial (sin foto de Commons)",
            sum(usa)
        ))
    }
    # mini foto de las firmas que no están en la base (periodistas):
    # coincidencia
    # por nombre en el extracto de Wikidata
    # (firmas_wikidata(), R/firmas_wikidata.R, asistente:claude,
    # sin verificar). Sin la API de Commons (robots.txt), el crédito es el
    # enlace a
    # la página del archivo en Commons, donde constan autoría y licencia
    fw_ruta <- file.path(.raiz(), "data", "opinion", "firmas_wikidata.tsv")
    firmas <- if (file.exists(fw_ruta)) {
        fw <- utils::read.delim(
            fw_ruta, colClasses = "character", encoding = "UTF-8", quote = ""
        )
        fw <- fw[grepl("\\.(jpe?g|png)$", fw$archivo, ignore.case = TRUE), ]
        f <- gsub(" ", "_", fw$archivo)
        h <- vapply(f, digest::digest, "", algo = "md5", serialize = FALSE)
        enc <- utils::URLencode(f, reserved = TRUE)
        pag <- paste0("https://commons.wikimedia.org/wiki/File:", enc)
        # copia propia de la miniatura, sin cookies de terceros
        # (R/fotos_commons.R)
        foto <- .foto_local(
            sprintf(
                paste0("https://upload.wikimedia.org/wikipedia/commons/thumb/%",
                        "s/%s/%s/120px-%s"),
                substr(h, 1, 1), substr(h, 1, 2), enc, enc
            ),
            pagina = pag
        )
        lapply(stats::setNames(seq_len(nrow(fw)), fw$firma), function(i) list(
            qid = fw$qid[i], foto = foto[i], foto_pagina = pag[i],
            descripcion = fw$descripcion[i]
        ))
    } else list()
    # marcas del día de HOY (término que más irrumpe) e hitos, para la línea de
    # tiempo de arriba
    hoy_json <- file.path(dir, "hoy.json")
    hoy <- if (file.exists(hoy_json)) tryCatch(
        jsonlite::fromJSON(hoy_json, simplifyVector = FALSE),
        error = function(e) NULL
    )
    jsonlite::write_json(
        list(
            generado = .ahora(), dias = dias, firmas = firmas,
            marcas = hoy$marcas %||% list(), hitos = hoy$hitos %||% list(),
            medios = sort(unique(co$medio)),
            piezas = co[
                ,
                c(
                    "medio", "autor", "institucional", "ente_id",
                    "coincidencia", "titulo", "entradilla", "fecha", "url",
                    "menciones"
                )
            ],
            personas = pe
        ),
        file.path(dir, "opinion.json"),
        dataframe = "rows", na = "null", null = "null", auto_unbox = TRUE
    )
    message(sprintf(
        "Opinión: %d piezas de %d medios exportadas", nrow(co),
        length(unique(co$medio))
    ))
    invisible(nrow(co))
}
