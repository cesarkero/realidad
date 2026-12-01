# =============================================================================
# obra_abierta.R  —  Obra en fuentes abiertas: Wikidata y OpenAlex
#
# Completa la obra de la BNE (R/obra.R) y las columnas (R/obra_prensa.R) con
# dos fuentes abiertas, de licencia CC0 y con API pública:
#
# Wikidata (fuente 'wikidata', coincidencia 'qid')
#   Obras cuyo autor (P50) o creador (P170) es el QID de la persona. Solo se
#   usa el QID verificado (ente.wikidata_qid) o, si no lo hay, la única
#   propuesta de la persona (identificador_propuesta, sistema 'wikidata',
#   estado 'candidata'); un QID propuesto para dos personas no se usa.
#   `nombre_registro` dice cuál: «Q123 (QID verificado)» o «Q123 (QID
#   propuesto, sin verificar)». De paso se guarda su ORCID (P496) en wd_dato.
#
# OpenAlex (fuente 'openalex')
#   orcid            el autor de OpenAlex tiene el ORCID que Wikidata da a la
#                    persona (P496 del QID anterior);
#   nombre_completo  sin ORCID: el nombre del autor en OpenAlex es, letra a
#                    letra (sin tildes ni guiones), su nombre y sus dos
#                    apellidos, nadie más en la base se llama así, y ninguna
#                    afiliación conocida lo sitúa fuera de España. Es más débil
#                    (podría ser un homónimo) y la web debe avisarlo;
#   ambiguo          por nombre, pero con alguna publicación anterior a sus 16
#                    años según el año de nacimiento de Wikidata (otra persona
#                    con el mismo nombre), o con dos autores distintos en
#                    OpenAlex que se llaman igual (no se distingue si es la
#                    misma persona partida en dos o dos homónimos). No se
#                    publica.
#   Las personas con un solo apellido en el nombre de catálogo no se buscan
#   por nombre: hay demasiados homónimos.
#
# Cada respuesta (JSON) se archiva en fuentes/OBRA/<fuente>/ con su sha256
# (ruta_xml y sha256_xml de cada fila). Reanudable: una persona consultada
# queda en `historial` (obra_wikidata, obra_openalex) y no se repite hasta
# pasados `refrescar_dias`.
#
# OpenAlex sin clave comparte un presupuesto diario por IP (1.000 créditos:
# una búsqueda por nombre cuesta 10, un listado 1). Si hay OPENALEX_API_KEY en
# el entorno se usa. La función para sola al acercarse al tope y sigue al día
# siguiente.
#
# API pública:
#   obra_wikidata()  →  obras de Wikidata y ORCID de cada persona con QID
#   obra_openalex()  →  publicaciones académicas por ORCID o nombre completo
# =============================================================================

.OPENALEX <- "https://api.openalex.org"

# Tipos de OpenAlex en castellano; 'paratext' (portadas, índices) no se guarda
.OA_TIPOS <- c(article = "artículo", book = "libro",
    "book-chapter" = "capítulo de libro",
    dissertation = "tesis", preprint = "preprint", review = "reseña o revisión",
    dataset = "conjunto de datos", report = "informe", editorial = "editorial",
    letter = "carta", erratum = "fe de erratas",
    "reference-entry" = "entrada de referencia",
    "peer-review" = "revisión por pares", standard = "norma",
    grant = "proyecto",
    "supplementary-materials" = "material suplementario", other = "otro")

# --- Utilidades comunes -------------------------------------------------------

# QID de cada persona: el verificado o, si no, su única propuesta candidata.
# Un mismo QID propuesto para dos personas no vale para ninguna.
.qid_personas <- function(con) {
    q <- DBI::dbGetQuery(con, "
        SELECT id ente_id, wikidata_qid qid, 'verificado' via
        FROM ente
        WHERE tipo = 'persona' AND wikidata_qid IS NOT NULL
        UNION ALL SELECT p.ente_id, MIN(p.valor), 'propuesto'
        FROM identificador_propuesta p
        JOIN ente e ON e.id = p.ente_id AND e.tipo = 'persona' AND
            e.wikidata_qid IS NULL
        WHERE p.sistema = 'wikidata' AND p.estado = 'candidata'
        GROUP BY p.ente_id
        HAVING COUNT(*) = 1")
    q[!q$qid %in% q$qid[duplicated(q$qid)], ]
}

# Personas pendientes de una acción: nunca hechas o hechas hace más de N días
.obra_pendientes <- function(con, accion, ids, rehacer, refrescar_dias) {
    if (rehacer) return(ids)
    h <- DBI::dbGetQuery(con, "SELECT registro_id, MAX(momento) m
        FROM historial
        WHERE accion = ?
        GROUP BY registro_id", params = list(accion))
    viejas <- h$registro_id[as.Date(substr(h$m, 1, 10)) < Sys.Date() -
        refrescar_dias]
    ids[!ids %in% h$registro_id | ids %in% viejas]
}

# Transacción de escritura que pide el candado al empezar (BEGIN IMMEDIATE en
# SQLite): con otros procesos escribiendo a la vez, una transacción que lee y
# luego escribe falla al instante («database is locked») en vez de esperar
.transaccion_escritura <- function(con, code) {
    if (!inherits(con, "SQLiteConnection")) return(.transaccion(con, code))
    DBI::dbExecute(con, "BEGIN IMMEDIATE")
    ok <- FALSE
    on.exit(if (!ok) try(DBI::dbExecute(con, "ROLLBACK"), silent = TRUE),
        add = TRUE)
    .estado$en_transaccion <- TRUE
    on.exit(.estado$en_transaccion <- FALSE, add = TRUE)
    v <- force(code)
    DBI::dbExecute(con, "COMMIT")
    ok <- TRUE
    v
}

# Guarda filas nuevas de obra (sin repetir ente + fuente + registro)
.obra_guardar <- function(con, filas, fuente) {
    if (is.null(filas) || !nrow(filas)) return(0L)
    filas <- filas[!duplicated(paste(filas$ente_id, filas$registro)) &
        !is.na(filas$titulo) & nzchar(filas$titulo), ]
    ya <- DBI::dbGetQuery(con,
        sprintf(
            paste0("SELECT ente_id || '|' || registro k FROM obra WHERE ",
                "fuente = '%s' AND ente_id IN (%s)"),
            fuente, .lista_sql(unique(filas$ente_id))))$k
    filas <- filas[!paste(filas$ente_id, filas$registro, sep = "|") %in% ya, ]
    if (!nrow(filas)) return(0L)
    filas$id <- vapply(seq_len(nrow(filas)), function(k) nuevo_id("obr"), "")
    filas$fuente <- fuente
    filas$estado <- "candidata"
    filas$descubierto_en <- .ahora()
    DBI::dbAppendTable(con, "obra", filas)
    nrow(filas)
}

# Petición educada: respeta 429 y Retry-After, reintenta errores 5xx.
# Devuelve la respuesta o NULL (con aviso) si no hay manera.
.peticion_abierta <- function(req, intentos = 5, espera_max = 900) {
    req <- req |> httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_timeout(300) |>
        httr2::req_error(is_error = function(r) FALSE)
    for (k in seq_len(intentos)) {
        r <- tryCatch(httr2::req_perform(req), error = function(e) e)
        if (inherits(r, "error")) { Sys.sleep(30 * k)
            next }
        st <- httr2::resp_status(r)
        if (st < 400) return(r)
        if (st == 429 || st >= 500) {
            ra <- suppressWarnings(as.numeric(httr2::resp_header(r,
                "Retry-After")))
            if (!length(ra)) ra <- NA_real_
            message("HTTP ", st, ", reintento ", k,
                if (!is.na(ra)) sprintf(" tras %.0f s", ra) else "")
            if (st == 429 && !is.na(ra) && ra > espera_max) {
                message(
                    sprintf(
                        paste0("Servidor saturado: pide esperar %.0f s; se ",
                            "deja para otro día"), ra))
                attr(r, "parar") <- TRUE
                return(r)
            }
            Sys.sleep(if (!is.na(ra)) ra + 1 else 30 * k)
            next
        }
        message("HTTP ", st, " en ", req$url)
        return(NULL)
    }
    NULL
}

# Guarda el cuerpo de una respuesta y devuelve ruta, sha256 y JSON
.archivar_json <- function(r, ruta) {
    writeBin(httr2::resp_body_raw(r), ruta)
    list(ruta = normalizePath(ruta),
        sha = digest::digest(file = ruta, algo = "sha256"),
        json = jsonlite::fromJSON(ruta, simplifyVector = FALSE))
}

# --- Wikidata -----------------------------------------------------------------

# El servicio SPARQL de Wikidata está prohibido a programas por su robots.txt:
# todo lo de Wikidata sale del extracto del volcado (wikidata_extracto.R).

#' Obra de cada persona según Wikidata (autor P50 o creador P170)
#'
#' Lee del extracto del volcado de Wikidata (`obras.tsv.gz`, obras de autores
#' con nacionalidad española; procesos/10_recoger/wikidata_extraer_obras.py) las
#' obras cuyo
#' autor o creador es el QID de la persona (verificado o, si no, su única
#' propuesta), y guarda también su ORCID (P496, de `personas_decl.tsv.gz`) en
#' `wd_dato` para `obra_openalex()`. El SPARQL está prohibido a programas por
#' el robots.txt de Wikidata.
#'
#' @param personas ids de ente; `NULL` = todas las personas con QID utilizable.
#' @param refrescar_dias Volver a leer a quien se leyó hace más días.
#' @return data.frame por persona: qid, via, obras guardadas (invisible).
#' @export
obra_wikidata <- function(con, dir = .WD_EXTRACTO, personas = NULL,
        refrescar_dias = 90, rehacer = FALSE) {
    p <- .qid_personas(con)
    if (!is.null(personas)) p <- p[p$ente_id %in% personas, ]
    p <- p[p$ente_id %in%
        .obra_pendientes(con, "obra_wikidata", p$ente_id, rehacer,
            refrescar_dias), ]
    if (!nrow(p)) { message("Wikidata: nada pendiente")
        return(invisible(NULL)) }
    ruta <- .wd_ruta("obras.tsv.gz", dir)
    sha <- .wd_sha("obras.tsv.gz", dir)
    d <- .wd_personas_decl(dir)
    or <- d[d$prop == "P496" & d$qid %in% p$qid, c("qid", "valor")]
    names(or) <- c("autor", "orcid")
    ob <- as.data.frame(data.table::fread(cmd = sprintf("zcat %s",
        shQuote(ruta)), sep = "\t", quote = "",
        colClasses = "character", na.strings = "", encoding = "UTF-8"))
    ob <- ob[ob$autor %in% p$qid, ]
    filas <- NULL
    if (nrow(ob)) {
        eti <- .wd_etiquetas(unique(stats::na.omit(c(ob$tipo, ob$editorial))))
        tit <- ifelse(!is.na(ob$titulo_es), ob$titulo_es,
            ifelse(!is.na(ob$titulo_mul), ob$titulo_mul,
                ifelse(!is.na(ob$titulo), ob$titulo, ob$titulo_en)))
        # misma obra como autor y como creador: una sola fila, «autor»
        o_ <- order(ob$prop != "P50")
        ob <- ob[o_, ]
        tit <- tit[o_]
        m <- match(ob$autor, p$qid)
        filas <- data.frame(
            ente_id = p$ente_id[m], registro = ob$obra,
            tipo = unname(eti[ob$tipo]), titulo = tit,
            anio = substr(sub("^\\+", "", ob$fecha), 1, 4),
            fecha = NA_character_,
            editorial = unname(eti[ob$editorial]), lugar = NA_character_,
            isbn = ifelse(!is.na(ob$isbn13), ob$isbn13, ob$isbn10),
            rol = ifelse(ob$prop == "P50", "autor", "creador"),
            nombre_registro = sprintf("%s (QID %s)", ob$autor,
                ifelse(p$via[m] == "verificado", "verificado",
                    "propuesto, sin verificar")),
            fechas_registro = NA_character_, coincidencia = "qid",
            url = paste0("https://www.wikidata.org/wiki/", ob$obra),
            ruta_xml = ruta, sha256_xml = sha, stringsAsFactors = FALSE)
        filas$anio[!grepl("^[0-9]{4}$", filas$anio)] <- NA_character_
    }
    n <- .transaccion_escritura(con, {
        for (k in seq_len(nrow(or)))
            DBI::dbExecute(con,
                paste0("INSERT OR IGNORE INTO wd_dato (qid, propiedad, ",
                    "valor) VALUES (?, 'P496', ?)"),
                params = list(or$autor[k], or$orcid[k]))
        n <- .obra_guardar(con, filas, "wikidata")
        for (k in seq_len(nrow(p)))
            .historial(con, "ente", p$ente_id[k], "obra_wikidata",
                list(qid = p$qid[k], via = p$via[k],
                    obras = sum(filas$ente_id == p$ente_id[k], na.rm = TRUE),
                    orcid = paste(or$orcid[or$autor == p$qid[k]],
                        collapse = "|"), fuente = "volcado wikidata-20261026"))
        n
    })
    res <- data.frame(ente_id = p$ente_id, qid = p$qid, via = p$via,
        obras = vapply(p$ente_id,
            function(e) sum(filas$ente_id == e, na.rm = TRUE), 0L))
    message(sprintf("Wikidata: %d obras nuevas", n))
    if (
            !is.null(res)) message(
                sprintf(
                    paste0("Wikidata: %d personas consultadas · %d con obra · ",
                            "%d obras"),
                    nrow(res), sum(res$obras > 0), sum(res$obras)))
    invisible(res)
}

# --- OpenAlex -----------------------------------------------------------------

# Nombre completo de cada persona con dos apellidos (nombre de catálogo del
# Congreso, «Apellidos, Nombre»), sin tildes ni guiones; solo si es único en la
# base
.nombres_completos <- function(con) {
    d <- DBI::dbGetQuery(con,
        "SELECT DISTINCT i.ente_id, i.valor
            FROM ente_identificador i
            JOIN ente e ON e.id = i.ente_id AND e.tipo = 'persona'
            WHERE i.sistema IN ('congreso_diputado', 'congreso_orador') AND
                i.valor LIKE '%_,_%'")
    p <- strsplit(d$valor, ",\\s*")
    ok <- lengths(p) == 2
    d <- d[ok, ]
    p <- p[ok]
    ape <- trimws(vapply(p, `[`, "", 1))
    nom <- trimws(vapply(p, `[`, "", 2))
    particulas <- c("de", "del", "la", "las", "los", "y", "i")
    n_ape <- vapply(strsplit(.nombre_cmp(ape), "\\s+"),
        function(w) sum(!w %in% particulas), 0L)
    d <- data.frame(ente_id = d$ente_id, consulta = paste(nom, ape),
        clave = .nombre_cmp(paste(nom, ape)))[n_ape >= 2 & nzchar(nom), ]
    d <- d[!duplicated(d[, c("ente_id", "clave")]), ]
    # dos personas, mismo nombre: fuera
    d[!d$clave %in% d$clave[duplicated(d$clave)], ]
}

# GET a OpenAlex con el presupuesto vigilado. Devuelve list(ruta, sha, json)
# o NULL; .estado$oa_parar se activa cuando se acaba el presupuesto del día.
.oa_get <- function(ruta_api, query, ruta, reserva) {
    if (isTRUE(.estado$oa_parar)) return(NULL)
    if (
            nzchar(Sys.getenv("OPENALEX_API_KEY"))) query$api_key <- Sys.getenv(
                "OPENALEX_API_KEY")
    r <- .peticion_abierta(do.call(httr2::req_url_query,
        c(list(httr2::request(paste0(.OPENALEX, ruta_api))), query)),
        intentos = 3, espera_max = 120)
    if (is.null(r) || isTRUE(attr(r, "parar"))) { .estado$oa_parar <- TRUE
        return(NULL) }
    queda <- suppressWarnings(as.numeric(httr2::resp_header(r,
        "x-ratelimit-remaining")))
    if (length(queda) && !is.na(queda) && queda < reserva) {
        message("OpenAlex: quedan ", queda, " créditos hoy; se sigue otro día")
        .estado$oa_parar <- TRUE
    }
    .archivar_json(r, ruta)
}

# Autores de OpenAlex → data.frame (id, nombre normalizado, ORCID, países)
.oa_autores <- function(res) {
    if (!length(res)) return(NULL)
    do.call(rbind, lapply(res, function(a) {
        paises <- unique(c(vapply(a$last_known_institutions %||% list(),
            function(i) i$country_code %||% NA_character_, ""),
            vapply(a$affiliations %||% list(),
                function(x) x$institution$country_code %||% NA_character_, "")))
        data.frame(autor = sub(".*/", "", a$id), nombre = a$display_name %||%
            NA_character_, clave = .nombre_cmp(a$display_name %||% ""),
            orcid = sub(".*/", "", a$orcid %||% NA_character_),
            paises = paste(stats::na.omit(paises), collapse = "|"),
            stringsAsFactors = FALSE)
    }))
}

# Obras de un conjunto de autores (id OpenAlex → ente_id), todas las páginas
.oa_obras <- function(autores, dir, etiqueta, reserva) {
    filas <- list()
    completo <- TRUE
    for (g in split(seq_len(nrow(autores)),
        ceiling(seq_len(nrow(autores)) / 50))) {
        # paginación por número de página: el cursor exige clave
        ag <- autores[g, ]
        pag <- 1
        seguir <- TRUE
        while (seguir) {
            x <- .oa_get("/works",
                list(filter = paste0("author.id:",
                    paste(ag$autor, collapse = "|")),
                    `per-page` = 200, page = pag,
                    select = paste0("id,doi,display_name,publication_year,",
                                     "publication_date,type,primary_location,",
                                     "authorships")),
                file.path(dir,
                    sprintf("obras_%s_%s_%03d.json", etiqueta, g[1], pag)),
                reserva)
            if (is.null(x)) { completo <- FALSE
                break }
            for (w in x$json$results) {
                if (identical(w$type, "paratext") ||
                        is.null(w$display_name)) next
                for (au in w$authorships) {
                    k <- match(sub(".*/", "", au$author$id %||% ""), ag$autor)
                    if (is.na(k)) next
                    src <- w$primary_location$source
                    filas[[length(filas) + 1]] <- data.frame(
                        autor = ag$autor[k], ente_id = ag$ente_id[k],
                        registro = sub(".*/", "", w$id),
                        tipo = if (!is.null(w$type) && w$type %in%
                                names(.OA_TIPOS)) unname(
                                    .OA_TIPOS[w$type]) else w$type %||%
                        NA_character_, titulo = w$display_name,
                        anio = as.character(w$publication_year %||% NA),
                        fecha = w$publication_date %||% NA_character_,
                        editorial = src$display_name %||% NA_character_,
                        lugar = NA_character_, isbn = NA_character_,
                        rol = "autor",
                        nombre_registro = sprintf("%s (OpenAlex %s)",
                            au$raw_author_name %||% au$author$display_name %||%
                            "", ag$autor[k]),
                        fechas_registro = NA_character_,
                        url = if (!is.null(w$doi)) w$doi else w$id,
                        ruta_xml = x$ruta, sha256_xml = x$sha,
                        stringsAsFactors = FALSE)
                }
            }
            seguir <- pag * 200 < (x$json$meta$count %||% 0) && pag < 50
            pag <- pag + 1
        }
        if (!completo) break
    }
    list(filas = do.call(rbind, filas), completo = completo)
}

#' Publicaciones académicas de cada persona según OpenAlex
#'
#' Primero por ORCID (el que Wikidata da a su QID; ejecutar antes
#' `obra_wikidata()`), después por nombre completo con dos apellidos y sin
#' afiliaciones fuera de España (más débil: se marca `nombre_completo`). Si
#' alguna publicación es anterior a sus 16 años, el autor es un homónimo y todo
#' queda `ambiguo`. Cada respuesta se archiva con su sha256.
#'
#' @param personas ids de ente; `NULL` = todas.
#' @param lote_nombres Nombres por búsqueda (una búsqueda cuesta 10 créditos).
#' @param reserva Créditos diarios que se dejan sin gastar (presupuesto por IP).
#' @param refrescar_dias Volver a consultar a quien se consultó hace más días.
#' @return data.frame por persona: via, autores, obras guardadas (invisible).
#' @export
obra_openalex <- function(con, dir = "fuentes/OBRA/openalex", personas = NULL,
        lote_nombres = 20,
        pausa = 1, reserva = 150, refrescar_dias = 120, rehacer = FALSE) {
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    .estado$oa_parar <- FALSE
    marca <- format(Sys.time(), "%Y%m%d%H%M%S")
    todas <- DBI::dbGetQuery(con,
        "SELECT id FROM ente WHERE tipo = 'persona' AND es_ejemplo = 0")$id
    if (!is.null(personas)) todas <- intersect(todas, personas)
    pend <- .obra_pendientes(con, "obra_openalex", todas, rehacer,
        refrescar_dias)
    nac <- DBI::dbGetQuery(con,
        "SELECT q.ente_id, substr(MIN(d.valor), 1, 4) anio
            FROM ( SELECT id ente_id, wikidata_qid qid FROM ente WHERE
                wikidata_qid IS NOT NULL UNION ALL SELECT ente_id, MIN(valor)
                FROM identificador_propuesta WHERE sistema = 'wikidata' AND
                estado = 'candidata' GROUP BY ente_id HAVING COUNT(*) = 1) q
            JOIN wd_dato d ON d.qid = q.qid AND d.propiedad = 'P569'
            GROUP BY q.ente_id")
    nac <- stats::setNames(suppressWarnings(as.integer(nac$anio)), nac$ente_id)
    res <- list()
    cerrar <- function(personas_lote, via, autores, filas) {
        n <- .transaccion_escritura(con, {
            n <- .obra_guardar(con, filas, "openalex")
            for (e in personas_lote)
                .historial(con, "ente", e, "obra_openalex",
                    list(via = via,
                        autores = paste(autores$autor[autores$ente_id == e],
                            collapse = "|"),
                        obras = sum(filas$ente_id == e, na.rm = TRUE),
                        coincidencia = paste(
                            unique(filas$coincidencia[filas$ente_id == e]),
                            collapse = "|")))
            n
        })
        res[[length(res) + 1]] <<- data.frame(
            ente_id = personas_lote, via = via,
            autores = vapply(personas_lote,
                function(e) sum(autores$ente_id == e), 0L),
            obras = vapply(personas_lote,
                function(e) sum(filas$ente_id == e, na.rm = TRUE), 0L),
            coincidencia = vapply(personas_lote,
                function(e) paste(unique(filas$coincidencia[filas$ente_id ==
                    e]), collapse = "|"), ""))
        n
    }

    # 1. Por ORCID (de Wikidata)
    qp <- .qid_personas(con)
    orc <- DBI::dbGetQuery(con,
        "SELECT qid, valor orcid FROM wd_dato WHERE propiedad = 'P496'")
    orc <- merge(qp[qp$ente_id %in% pend, ], orc, by = "qid")
    con_orcid <- character(0)
    for (g in split(seq_len(nrow(orc)), ceiling(seq_len(nrow(orc)) / 50))) {
        og <- orc[g, ]
        x <- .oa_get("/authors",
            list(filter = paste0("orcid:", paste(og$orcid, collapse = "|")),
                `per-page` = 200,
                select = paste0("id,display_name,orcid,",
                                 "last_known_institutions,affiliations")),
            file.path(dir, sprintf("autores_orcid_%s_%03d.json", marca, g[1])),
            reserva)
        if (is.null(x)) break
        au <- .oa_autores(x$json$results)
        if (!is.null(au)) {
            au$ente_id <- og$ente_id[match(au$orcid, og$orcid)]
            au <- au[!is.na(au$ente_id), ]
        }
        filas <- NULL
        if (!is.null(au) && nrow(au)) {
            ob <- .oa_obras(au, dir, paste0("orcid_", marca), reserva)
            if (!ob$completo) break
            filas <- ob$filas
            if (!is.null(filas)) filas$coincidencia <- "orcid"
        }
        # quien tiene ORCID pero no está en OpenAlex pasa a la búsqueda por
        # nombre
        hechos <- unique(au$ente_id)
        if (length(hechos)) {
            cerrar(hechos, "orcid", au,
                if (!is.null(filas)) filas[, setdiff(names(filas), "autor")])
            con_orcid <- c(con_orcid, hechos)
        }
        Sys.sleep(pausa)
    }

    # 2. Por nombre completo
    nc <- .nombres_completos(con)
    nc <- nc[nc$ente_id %in% setdiff(pend, con_orcid), ]
    # quien no tiene nombre de dos apellidos no se busca: se anota igual
    sin_nombre <- setdiff(setdiff(pend, con_orcid), nc$ente_id)
    if (!isTRUE(.estado$oa_parar) && length(sin_nombre))
        cerrar(sin_nombre, "sin_nombre_buscable",
            data.frame(autor = character(0), ente_id = character(0)), NULL)
    personas_n <- unique(nc$ente_id)
    lotes <- split(personas_n, ceiling(seq_along(personas_n) / lote_nombres))
    for (L in seq_along(lotes)) {
        if (isTRUE(.estado$oa_parar)) break
        nl <- nc[nc$ente_id %in% lotes[[L]], ]
        consulta <- paste0('"', gsub('["|,]', " ", nl$consulta), '"',
            collapse = "|")
        au <- NULL
        pag <- 1
        ok <- TRUE
        repeat {
            x <- .oa_get("/authors",
                list(filter = paste0("display_name.search:", consulta),
                    `per-page` = 200, page = pag,
                    select = paste0("id,display_name,orcid,",
                                     "last_known_institutions,affiliations")),
                file.path(dir,
                    sprintf("autores_nombre_%s_%03d_%d.json", marca, L, pag)),
                reserva)
            if (is.null(x)) { ok <- FALSE
                break }
            au <- rbind(au, .oa_autores(x$json$results))
            if (pag * 200 >= (x$json$meta$count %||% 0) || pag >= 10) break
            pag <- pag + 1
            Sys.sleep(pausa)
        }
        if (!ok) break
        # nombre idéntico y ninguna afiliación conocida fuera de España
        if (!is.null(au)) {
            au$ente_id <- nl$ente_id[match(au$clave, nl$clave)]
            fuera <- nzchar(au$paises) & !grepl("(^|\\|)ES(\\||$)", au$paises)
            au <- au[!is.na(au$ente_id) & !fuera, ]
        }
        filas <- NULL
        if (!is.null(au) && nrow(au)) {
            ob <- .oa_obras(au, dir, sprintf("nombre_%s_%03d", marca, L),
                reserva)
            if (!ob$completo) break
            filas <- ob$filas
            if (!is.null(filas)) {
                filas$coincidencia <- "nombre_completo"
                # publicación anterior a sus 16 años: ese autor de OpenAlex es
                # otra persona
                anio_nac <- unname(nac[filas$ente_id])
                precoz <- !is.na(anio_nac) & !is.na(as.integer(filas$anio)) &
                    as.integer(filas$anio) < anio_nac + 16
                filas$coincidencia[filas$autor %in%
                    filas$autor[precoz]] <- "ambiguo"
                # el mismo nombre en dos autores distintos de OpenAlex: puede
                # ser
                # la misma persona partida en dos o dos homónimos; no se
                # distingue
                varios <- names(which(tapply(au$autor, au$ente_id,
                    function(a) length(unique(a))) > 1))
                filas$coincidencia[filas$ente_id %in% varios] <- "ambiguo"
            }
        } else au <- data.frame(autor = character(0), ente_id = character(0))
        cerrar(lotes[[L]], "nombre_completo", au,
            if (!is.null(filas)) filas[, setdiff(names(filas), "autor")])
        if (L %% 10 ==
                0) message(sprintf("OpenAlex: lote de nombres %d de %d", L,
                    length(lotes)))
        Sys.sleep(pausa)
    }
    res <- do.call(rbind, res)
    if (
            !is.null(res)) message(
                sprintf(
                    paste0("OpenAlex: %d personas consultadas · %d con obra ",
                        "(%d por ORCID) · %d obras nuevas o vistas"),
                    nrow(res), sum(res$obras > 0),
                    sum(res$obras > 0 & res$via == "orcid"),
                    sum(res$obras)))
    pendientes <- length(.obra_pendientes(con, "obra_openalex", todas, FALSE,
        refrescar_dias))
    if (pendientes) message("OpenAlex: quedan ", pendientes,
        " personas para otro día")
    invisible(res)
}
