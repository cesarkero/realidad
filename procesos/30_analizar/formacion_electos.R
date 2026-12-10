# formacion_electos.R — formación de los electos del 29-N desde páginas
# OFICIALES (regla:formacion-oficial-v1; asistente:claude, sin verificar).
# Solo vale: ficha de Congreso/Senado/parlamento autonómico, web oficial del
# partido, ayuntamiento, diputación, BOE o boletín. Ni prensa ni Wikipedia.
# Un posible homónimo se anota, no se carga.
# Modos (por defecto, ensayo: no toca la base):
#   --buscar    baja (robots, pausa >= 3 s, UA del proyecto) las URL oficiales
#               ya conocidas de los electos sin formación (persona_fuente) y
#               las de formacion_oficial.csv; archiva con sha256 y deja en
#               fuentes/FUENTES/formacion_electos/candidatos.csv las líneas
#               que parecen formación, para revisarlas a mano.
#   --cargar    lee modelo/trayectoria/formacion_oficial.csv (revisado), exige
#               que cada frase conste en la página archivada y la carga con
#               trayectoria_cargar_pagina(). Con --ensayo solo informa.
# Deshacer: ver notas/plan_verdad.md (borra por fuente.notas).
# Uso: Rscript procesos/30_analizar/formacion_electos.R --buscar|--cargar [--ensayo]
suppressMessages({devtools::load_all(quiet = TRUE); library(DBI)})
args <- commandArgs(TRUE)
DIR <- "fuentes/FUENTES/formacion_electos"
UA <- "realidad-proyecto/0.1 (investigacion)"
CSV <- "modelo/trayectoria/formacion_oficial.csv"
IDX <- file.path(DIR, "indice.csv")
dir.create(DIR, FALSE, TRUE)

norm <- function(x) {
    x <- stringi::stri_trans_general(tolower(x), "Latin-ASCII")
    trimws(gsub("[^a-z0-9]+", " ", x))
}
robots_ok <- local({
    cache <- list()
    function(url) {
        u <- httr::parse_url(url)
        h <- paste0(u$scheme, "://", u$hostname)
        if (is.null(cache[[h]])) {
            r <- tryCatch(httr::GET(paste0(h, "/robots.txt"),
                httr::user_agent(UA), httr::timeout(30)), error = function(e) NULL)
            Sys.sleep(3)
            l <- if (!is.null(r) && httr::status_code(r) == 200)
                strsplit(httr::content(r, "text", encoding = "UTF-8"), "\n")[[1]]
                else character()
            ag <- FALSE; dis <- character()
            for (z in trimws(sub("#.*", "", l))) {
                if (grepl("^user-agent:", z, TRUE))
                    ag <- grepl("\\*$", trimws(sub("^[^:]*:", "", z)))
                else if (ag && grepl("^disallow:", z, TRUE)) {
                    p <- trimws(sub("^[^:]*:", "", z))
                    if (nzchar(p)) dis <- c(dis, p)
                }
            }
            cache[[h]] <<- dis
        }
        path <- sub("^[a-z]+://[^/]+", "", url)
        !any(startsWith(path, cache[[h]]))
    }
})

# baja y archiva; devuelve fila del índice (cacheada por URL)
local_archivado <- function(url) {
    if (grepl("congreso.es/webpublica/opendata", url)) {
        f <- file.path("fuentes/CONGRESO/diputados", basename(url))
        return(if (file.exists(f)) f)
    }
    id <- sub(".*id1=(\\d+).*", "\\1", url)
    if (grepl("fichasenador", url) && id != url) {
        f <- sort(Sys.glob(file.path("fuentes/SENADO/senadores/*",
            paste0("ficha_", id, ".xml"))), decreasing = TRUE)
        return(if (length(f)) f[1])
    }
}
bajar <- function(url) {
    f <- local_archivado(url)
    if (!is.null(f)) return(data.frame(url = url, fecha = NA, http = 200,
        sha256 = digest::digest(file = f, algo = "sha256"), archivo = f,
        nota = "ya archivado"))
    ix <- if (file.exists(IDX)) read.csv(IDX, stringsAsFactors = FALSE)
        else data.frame()
    if (nrow(ix) && url %in% ix$url) return(ix[ix$url == url, ][1, ])
    fila <- data.frame(url = url, fecha = format(Sys.time(), "%FT%TZ", tz = "UTC"),
        http = NA, sha256 = NA, archivo = NA, nota = "")
    if (!robots_ok(url)) fila$nota <- "robots.txt lo impide: solo a mano"
    else {
        tmp <- tempfile()
        r <- tryCatch(httr::GET(url, httr::user_agent(UA), httr::timeout(60),
            httr::write_disk(tmp, TRUE)), error = function(e) NULL)
        Sys.sleep(3)
        if (is.null(r)) fila$nota <- "sin respuesta"
        else {
            fila$http <- httr::status_code(r)
            if (fila$http == 200) {
                ct <- httr::headers(r)[["content-type"]]
                ext <- if (grepl("pdf", ct %||% "")) "pdf" else "html"
                fila$sha256 <- digest::digest(file = tmp, algo = "sha256")
                fila$archivo <- file.path(DIR, paste0(substr(fila$sha256, 1, 16), ".", ext))
                file.copy(tmp, fila$archivo, TRUE)
            } else fila$nota <- paste("HTTP", fila$http, "(solo a mano)")
        }
    }
    write.table(rbind(ix, fila), IDX, sep = ",", row.names = FALSE,
        col.names = TRUE, qmethod = "double")
    fila
}
texto <- function(archivo) {
    if (grepl("\\.(json|xml)$", archivo))
        return(paste(readLines(archivo, warn = FALSE, encoding = "UTF-8"),
            collapse = "\n"))
    if (grepl("pdf$", archivo))
        return(paste(system2("pdftotext", c("-layout", archivo, "-"),
            stdout = TRUE), collapse = "\n"))
    h <- tryCatch(xml2::read_html(archivo), error = function(e) NULL)
    if (is.null(h)) return("")
    xml2::xml_remove(xml2::xml_find_all(h, "//script|//style|//nav|//footer"))
    paste(xml2::xml_text(xml2::xml_find_all(h,
        "//p|//li|//td|//h1|//h2|//h3|//div[not(div)]")), collapse = "\n")
}

if ("--ver" %in% args) {  # imprime el texto de una URL (la archiva)
    for (u in setdiff(args, "--ver")) {
        b <- bajar(u); cat("==", u, b$http, b$nota, "\n")
        if (!is.na(b$archivo)) cat(texto(b$archivo), "\n")
    }
}

if ("--buscar" %in% args) {
    m <- read.csv("fuentes/FUENTES/electos_completitud_2026-12-10.csv",
        stringsAsFactors = FALSE)
    s <- m[m$camara == "congreso" & !m$formacion, ]
    db <- dbConnect(RSQLite::SQLite(), "data/realidad.sqlite",
        flags = RSQLite::SQLITE_RO)
    refs <- paste0("'", c(s$id, s$cand), "'", collapse = ",")
    u <- dbGetQuery(db, sprintf("select persona_ref, url from persona_fuente
        where persona_ref in (%s) and tipo in ('institucion','perfil_oficial',
        'web','partido') and url not like '%%datos.madrid.es%%'
        and url not like '%%europarl%%' and url not like '%%grupos-politicos%%'
        and url not like '%%/presidencia/%%' and url not like '%%ppalava.com/equipo%%'
        and url not like '%%gvaoberta%%'", refs))
    dbDisconnect(db)
    u$ref <- u$persona_ref
    s$ref <- ifelse(is.na(s$id), s$cand, s$id)
    u <- merge(u, s[, c("ref", "nombre", "partido", "circ")], by = "ref")
    re <- paste0("(?i)licenciad|graduad|grado en|doctor|m[aá]ster|master|",
        "ingenier|diplomad|arquitect|abogad|economista|estudi[oó]|formaci[oó]n")
    out <- list()
    for (i in seq_len(nrow(u))) {
        b <- bajar(u$url[i])
        if (is.na(b$archivo)) { message(u$nombre[i], ": ", b$nota); next }
        tx <- strsplit(texto(b$archivo), "\n")[[1]]
        ap <- strsplit(norm(u$nombre[i]), " ")[[1]]
        pagina_nombra <- any(grepl(paste(tail(ap, 2), collapse = " "),
            norm(tx), fixed = TRUE))
        l <- trimws(tx[grepl(re, tx, perl = TRUE)])
        l <- unique(l[nchar(l) > 15 & nchar(l) < 400])
        out[[i]] <- data.frame(ref = u$ref[i], nombre = u$nombre[i],
            url = u$url[i], sha256 = b$sha256, pagina_nombra = pagina_nombra,
            linea = if (length(l)) l else NA)
    }
    o <- do.call(rbind, out)
    write.csv(o, file.path(DIR, "candidatos.csv"), row.names = FALSE)
    message("candidatos: ", nrow(o), " líneas en ", length(unique(o$ref)),
        " electos -> ", file.path(DIR, "candidatos.csv"))
}

if ("--cargar" %in% args) {
    ensayo <- "--ensayo" %in% args
    d <- read.csv(CSV, stringsAsFactors = FALSE)
    d <- d[d$estado == "cargar", ]
    con <- if (ensayo) dbConnect(RSQLite::SQLite(), "data/realidad.sqlite",
        flags = RSQLite::SQLITE_RO) else db_conectar()
    for (u in unique(d$url)) {
        x <- d[d$url == u, ]
        b <- bajar(u)
        if (is.na(b$archivo)) { message("SIN PÁGINA ", u, ": ", b$nota); next }
        tx <- norm(texto(b$archivo))
        ok <- vapply(x$frase, function(f) grepl(norm(f), tx, fixed = TRUE), TRUE)
        if (!all(ok)) message("NO CONSTA literal en ", u, ": ",
            paste(x$frase[!ok], collapse = " | "))
        x <- x[ok, ]
        if (!nrow(x)) next
        for (e in unique(x$ente_id)) {
            y <- x[x$ente_id == e, ]
            # ente fusionado: seguir la fusión (historial) hasta el vigente
            for (k in 1:5) {
                h <- dbGetQuery(con, "select datos from historial where
                    tabla = 'ente' and accion = 'fusion' and registro_id = ?",
                    params = list(e))$datos
                if (!length(h) || !is.na(e) && dbGetQuery(con, "select
                    count(*) n from ente where id = ?",
                    params = list(e))$n) break
                e <- jsonlite::fromJSON(h[1])$en
            }
            if (is.na(e) || !nzchar(e) || !dbGetQuery(con, "select count(*) n from ente where id = ?",
                params = list(e))$n) {
                message("ENTE INEXISTENTE (fusionado?) ", e, " ", y$nombre[1])
                next
            }
            # ya tiene formación de otra carga: no se duplica
            ya <- dbGetQuery(con, "select count(*) n from trayectoria where
                ente_id = ? and ambito = 'formacion'", params = list(e))$n
            if (ya && !any(grepl("formacion-oficial", dbGetQuery(con,
                "select f.titulo from trayectoria t join fuente f on
                f.id = t.fuente_id where t.ente_id = ? and t.ambito =
                'formacion'", params = list(e))$titulo))) {
                message("YA TIENE FORMACIÓN (no se duplica) ", y$nombre[1])
                next
            }
            message(if (ensayo) "[ensayo] " else "", y$nombre[1], ": ",
                nrow(y), " frases <- ", u)
            if (ensayo) next
            fu <- fuente_por_url(con, u)
            if (is.na(fu)) fu <- alta_fuente(con, "documento_oficial", u,
                descubierto_via = "asistente:claude", fecha_captura = .ahora(),
                titulo = paste0("regla:formacion-oficial-v1 · ", y$tipo[1],
                    ": ", y$nombre[1]), sha256 = b$sha256,
                ruta_archivo = normalizePath(b$archivo))
            for (fr in y$frase) {
                ex <- dbGetQuery(con, "select id from trayectoria where
                    ente_id = ? and texto_literal = ?", params = list(e, fr))
                if (nrow(ex)) {
                    dbExecute(con, "update trayectoria set ambito = 'formacion'
                        where id = ?", params = list(ex$id[1]))
                    next
                }
                o <- dbGetQuery(con, "select coalesce(max(orden), 3999) + 1 o
                    from trayectoria where ente_id = ? and orden >= 4000",
                    params = list(e))$o
                dbAppendTable(con, "trayectoria", data.frame(
                    id = nuevo_id("tra"), ente_id = e, fuente_id = fu,
                    orden = o, texto_literal = fr, anios = NA_character_,
                    ambito = "formacion", regla_orden = NA_integer_,
                    creado_en = .ahora()))
            }
            .historial(con, "trayectoria", e, "formacion_oficial",
                list(fuente_id = fu, frases = nrow(y),
                    autoria = "asistente:claude, sin verificar"))
        }
    }
    if (!ensayo) dbDisconnect(con)
}
