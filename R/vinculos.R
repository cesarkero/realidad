# =============================================================================
# vinculos.R  —  Vínculos documentados de los contertulios con partidos y
#                gobiernos
#
# Para cada contertulio habitual (tertulias_habituales()) se buscan hechos
# documentados en fuentes primarias, con su fuente, fecha y tipo:
#   - parlamentario / gobierno: escaño o cargo de gobierno que ya está en la
#     base (Congreso, Senado, La Moncloa);
#   - candidato: puesto en una lista electoral proclamada y publicada en el
#     BOE (Congreso y Senado desde 1986, Parlamento Europeo, algunas
#     autonómicas). Junta, cámara, candidatura y número de orden;
#   - alto_cargo: nombramiento o cese por el Gobierno en un puesto de
#     confianza política (BOE, sección II.A: ministro, secretario de Estado,
#     subsecretario, director general, gabinete, delegado del Gobierno,
#     presidente o director de un organismo público…);
#   - designado_cortes: designación por el Congreso o el Senado (consejos de
#     RTVE, órganos constitucionales…);
#   - otro_nombramiento: lo demás de la sección II.A (carrera militar,
#     judicial o funcionarial, patronatos). Se guarda pero no cuenta.
# Capa de *referencia*, separada y rotulada: Wikidata P102 (partido) y P39
# (cargo), solo si el nombre lleva a una única persona española en Wikidata.
#
# Coincidencia de nombres, conservadora y con reglas públicas:
#   1. el nombre publicado por el programa tiene que aparecer entero y seguido
#      en el nombre de la fuente, desde el primer nombre de pila (solo se
#      admite delante «María», «María del/de la/de los/de las»: «Carmen
#      Lumbierres» es «María del Carmen Lumbierres Subías»); detrás, como
#      mucho los apellidos que falten;
#   2. frecuencia (INE, nombres y apellidos de los residentes): se estima
#      cuántas personas en España se llaman así, nombre × primer apellido
#      (× segundo, si el programa lo da) / población. Si salen menos de 1, el
#      nombre basta. Si salen más, el hecho queda como *ambiguo* y no cuenta,
#      salvo que haya un segundo dato que discrimine: la referencia de
#      Wikidata de esa misma persona tiene el mismo partido o el mismo cargo;
#   3. un hecho ambiguo se enseña como tal, nunca como vínculo.
#
# Nada lo decide un modelo de lenguaje. Cada documento del BOE usado se
# archiva en fuentes/VINCULOS/ con su sha256 (alta_fuente()).
#
# API pública:
#   vinculos_contertulios(), vinculos_candidaturas_boe(), vinculos_resumen()
# =============================================================================

# User-Agent del proyecto (CLAUDE.md)
.VIN_POBLACION <- 48e6   # residentes en España, redondeado (INE, padrón 2023)
.VIN_PARTICULAS <- c("de", "del", "la", "las", "los", "i", "y")

# Nombres que no son de persona (cargos que la regla de tertulias.R deja pasar)
.VIN_NO_NOMBRE <- c("director", "directora", "catedratico", "catedratica",
                    "presidente", "presidenta",
                    "universidad", "historia", "periodista", "profesor",
                        "profesora", "redactor", "redactora")

# --- Descargas con caché en disco y respeto al servidor -----------------------

# GET con pausa previa, reintentos y Retry-After. Si `ruta` existe, no descarga.
.vin_get <- function(url, ruta = NULL, pausa = 1, query = NULL,
                     cabeceras = list()) {
    if (!is.null(ruta) && file.exists(ruta) &&
        file.size(ruta) > 0) return(invisible(ruta))
    Sys.sleep(pausa)
    req <- httr2::request(url) |>
        httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_timeout(300) |>
        httr2::req_retry(max_tries = 5,
                         is_transient = function(r)
                         httr2::resp_status(r) %in% c(429, 500, 502, 503),
                         after = function(r) {
                             s <- suppressWarnings(as.numeric(
                                 httr2::resp_header(r, "Retry-After")))
                             if (length(s) && !is.na(s)) s else NA
                         }, backoff = function(k) 20 * k)
    if (length(query)) req <- httr2::req_url_query(req, !!!query,
                                                   .multi = "explode")
    if (length(cabeceras)) req <- httr2::req_headers(req, !!!cabeceras)
    if (is.null(ruta)) return(httr2::resp_body_string(httr2::req_perform(req),
        encoding = "UTF-8"))
    dir.create(dirname(ruta), showWarnings = FALSE, recursive = TRUE)
    tmp <- paste0(ruta, ".part")
    httr2::req_perform(req, path = tmp)
    file.rename(tmp, ruta)
    invisible(ruta)
}

.vin_norm <- function(x) {
    x <- gsub("[’'`´]", "", x)
    x <- tolower(iconv(x, "UTF-8", "ASCII//TRANSLIT"))
    x <- gsub("[^a-z ]", " ", x)
    trimws(gsub("\\s+", " ", x))
}
.vin_tokens <- function(x) strsplit(.vin_norm(x), " ", fixed = TRUE)

# --- Frecuencias del INE ------------------------------------------------------

#' @noRd
.vin_ine <- function(dir) {
    cache <- file.path(dir, "INE", "frecuencias.rds")
    if (file.exists(cache)) return(readRDS(cache))
    base <- "https://www.ine.es/daco/daco42/nombyapel/"
    fa <- file.path(dir, "INE", "apellidos_frecuencia.xls")
    fn <- file.path(dir, "INE", "nombres_por_edad_media.xlsx")
    .vin_get(paste0(base, "apellidos_frecuencia.xls"), fa)
    .vin_get(paste0(base, "nombres_por_edad_media.xlsx"), fn)
    num <- function(v) suppressWarnings(as.numeric(gsub("[^0-9]", "", v)))
    ap <- do.call(rbind, lapply(readxl::excel_sheets(fa), function(h) {
        x <- suppressMessages(readxl::read_excel(fa, sheet = h,
                                                 col_names = FALSE,
                                                 col_types = "text", skip = 5))
        data.frame(ap = .vin_norm(x[[2]]), p1 = num(x[[3]]), p2 = num(x[[4]]))
    }))
    ap <- ap[!is.na(ap$ap) & nzchar(ap$ap), ]
    no <- do.call(rbind, lapply(readxl::excel_sheets(fn), function(h) {
        x <- suppressMessages(readxl::read_excel(fn, sheet = h,
                                                 col_names = FALSE,
                                                 col_types = "text", skip = 7))
        data.frame(n = .vin_norm(x[[2]]), f = num(x[[3]]))
    }))
    no <- no[!is.na(no$n) & nzchar(no$n) & !is.na(no$f), ]
    no <- tapply(no$f, no$n, sum)   # nombres de hombre y de mujer juntos
    r <- list(nombre = no,
              ap1 = stats::setNames(ap$p1, ap$ap),
                  ap2 = stats::setNames(ap$p2, ap$ap),
              sha256 = c(apellidos = digest::digest(file = fa, algo = "sha256"),
                         nombres = digest::digest(file = fn, algo = "sha256")))
    saveRDS(r, cache)
    r
}

# Personas que se estima que se llaman así en España. El INE solo publica
# frecuencias de 20 o más: lo que no está cuenta como 20 (cota alta).
.vin_homonimos <- function(nombre, ine) {
    t <- .vin_tokens(nombre)[[1]]
    t <- t[nzchar(t)]
    f <- function(v, k) { x <- unname(v[k])
                          if (length(x) && !is.na(x)) x else 20 }
    # nombre de pila: el prefijo más largo que el INE tiene como nombre (hasta 3
    # palabras)
    g <- 1
    for (k in min(3, length(t) - 1):1) if (paste(t[1:k], collapse = " ") %in%
                                           names(ine$nombre)) { g <- k; break }
    fn <- f(ine$nombre, paste(t[1:g], collapse = " "))
    resto <- t[-(1:g)]
    # apellidos: el tramo más largo que el INE tiene como apellido; las
    # partículas van con la palabra siguiente
    ap <- character(0)
    while (length(resto)) {
        hit <- 0
        for (k in min(4, length(resto)):1) if (paste(resto[1:k],
            collapse = " ") %in% names(ine$ap1)) { hit <- k; break }
        if (!hit) { hit <- 1
                    while (hit < length(resto) &&
                           resto[hit] %in% .VIN_PARTICULAS) hit <- hit + 1 }
        ap <- c(ap, paste(resto[1:hit], collapse = " "))
        resto <- resto[-(1:hit)]
    }
    if (!length(ap)) return(Inf)
    e <- fn * f(ine$ap1, ap[1]) / .VIN_POBLACION
    if (length(ap) >= 2) e <- e * f(ine$ap2, ap[2]) / .VIN_POBLACION
    e
}

# ¿Es solo un nombre de pila? Antes bastaba con que el INE
# tuviera el nombre entero como nombre de pila, y eso quitaba a personas reales
# («Miguel Sebastián», «Sergio Pascual», «Pablo Simón»: el INE cuenta 142, 41 y
# 29 personas que se llaman así de nombre) y dejaba pasar «Mari Carmen» («mari»
# no está en la lista del INE). Ahora:
#   - nombre entero en la lista del INE y la última palabra es más frecuente
#     como nombre compuesto que como primer apellido («José María», «Juan
#     Carlos»; no «Miguel Sebastián»: Sebastián es apellido de ~20.000);
#   - o todas las palabras son nombres de pila («mari» incluido) y la última es
#     un nombre frecuente (1.000 o más) y un apellido raro (menos de 1.000):
#     «Mari Carmen», «Eva María».
.vin_solo_apellidos <- function(nombre, ine) {
    vapply(.vin_tokens(nombre), function(w) {
        w <- w[nzchar(w)]
        length(w) > 0 && w[1] %in% names(ine$ap1) &&
            !w[1] %in% names(ine$nombre)
    }, NA)
}
.vin_solo_pila <- function(nombre, ine) {
    g <- function(v, k) { x <- unname(v[k])
                          if (length(x) && !is.na(x)) x else 0 }
    vapply(.vin_tokens(nombre), function(w) {
        w <- w[nzchar(w)]
        if (length(w) < 2) return(TRUE)
        u <- utils::tail(w, 1); entero <- paste(w, collapse = " ")
        if (entero %in% names(ine$nombre) &&
            g(ine$ap1, u) < g(ine$nombre, entero)) return(TRUE)
        all(w %in% c(names(ine$nombre), "mari", .VIN_PARTICULAS)) &&
            g(ine$nombre, u) >= 1000 && g(ine$ap1, u) < 1000
    }, NA)
}

# --- Regla de coincidencia de nombres -----------------------------------------

# ¿El nombre del programa (`corto`) es el de la fuente (`largo`)? Devuelve
# TRUE/FALSE por cada `largo`. Regla 1 de la cabecera.
.vin_coincide <- function(corto, largo) {
    a <- .vin_tokens(corto)[[1]]
    vapply(.vin_tokens(largo), function(b) {
        n <- length(a)
        if (length(b) < n) return(FALSE)
        for (i in seq_len(length(b) - n + 1)) {
            if (!identical(b[i:(i + n - 1)], a)) next
            antes <- if (i > 1) paste(b[1:(i - 1)], collapse = " ") else ""
            if (!antes %in% c("", "maria", "maria del", "maria de la",
                              "maria de los", "maria de las", "m")) next
            despues <- b[-(1:(i + n - 1))]
            # como mucho dos apellidos más (con sus partículas)
            if (sum(!despues %in% .VIN_PARTICULAS) <= 2) return(TRUE)
        }
        FALSE
    }, NA)
}

# --- BOE: buscador y documentos -----------------------------------------------

# Búsqueda en el diario BOE (buscador público). `secciones`: "1"…"5", "T".
# `desde`/`hasta`: fechas de publicación (AAAA-MM-DD), opcionales.
# Devuelve data.frame id, titulo, fecha, departamento, seccion. Caché por
# consulta.
.vin_boe_buscar <- function(doc = "", titulo = "", secciones = "2", dir,
                            max_paginas = 3, desde = "", hasta = "") {
    clave <- digest::digest(paste(c(doc, titulo,
                                    paste(secciones, collapse = ","),
                                    if (nzchar(desde) || nzchar(hasta)) c(desde,
                                    hasta)), collapse = "|"), algo = "md5")
    cache <- file.path(dir, "BOE", "busquedas", paste0(clave, ".rds"))
    if (file.exists(cache)) return(readRDS(cache))
    q <- c(list(`campo[0]` = "ORIS"),
           stats::setNames(as.list(secciones),
                           sprintf("dato[0][%s]", secciones)),
           list(`operador[0]` = "and",
                `campo[1]` = "TITULOS", `dato[1]` = titulo,
                    `operador[1]` = "and",
                `campo[2]` = "DEM", `dato[2]` = "", `operador[2]` = "and",
                `campo[3]` = "DOC", `dato[3]` = doc, `operador[3]` = "and",
                `campo[4]` = "NBOS", `dato[4]` = "", `operador[4]` = "and",
                `campo[5]` = "NOF", `dato[5]` = "", `operador[5]` = "and",
                `operador[6]` = "and", `campo[6]` = "FPU", `dato[6][0]` = desde,
                    `dato[6][1]` = hasta,
                page_hits = "100", `sort_field[0]` = "FPU",
                    `sort_order[0]` = "desc",
                `sort_field[1]` = "ORI", `sort_order[1]` = "asc",
                `sort_field[2]` = "REF", `sort_order[2]` = "asc",
                    accion = "Buscar"))
    leer <- function(html) {
        h <- xml2::read_html(html)
        li <- xml2::xml_find_all(h, "//li[@class='resultado-busqueda']")
        tx <- function(n, xp) { v <- xml2::xml_find_first(n, xp)
                                ifelse(is.na(v), NA_character_,
                                       trimws(xml2::xml_text(v))) }
        d <- data.frame(
            id = sub("^.*id=", "",
                     vapply(li,
                            function(n) xml2::xml_attr(xml2::xml_find_first(n,
                            ".//a[contains(@class,'link-defecto')]"), "href"),
                            "")),
            titulo = vapply(li, tx, "", xp = "./p[not(@class)]"),
            pub = vapply(li, tx, "", xp = "./p[@class='linea-pub']"),
            departamento = vapply(li, tx, "", xp = "./p[@class='linea-dem']"))
        tot <- suppressWarnings(as.integer(sub(".*de ([0-9]+).*", "\\1",
                   grep("Resultados [0-9]+ a [0-9]+ de",
                        xml2::xml_text(xml2::xml_find_all(h,
                        "//*[contains(text(),'Resultados ')]")),
                        value = TRUE)[1])))
        mas <- xml2::xml_attr(
            xml2::xml_find_first(h, paste0("//a[contains(", "@href,",
                                           "'accion=Mas')]")), "href")
        # sin resultados, o una sola página sin recuento
        if (is.na(tot)) tot <- nrow(d)
        list(d = d, total = tot, mas = mas)
    }
    r <- leer(.vin_get("https://www.boe.es/buscar/boe.php", query = q))
    todo <- list(r$d); pag <- 1
    while (!is.na(r$mas) && pag < max_paginas &&
           sum(vapply(todo, nrow, 0L)) < r$total) {
        u <- paste0("https://www.boe.es/buscar/",
                    sub("^\\./", "", gsub("&amp;", "&", r$mas)))
        r <- leer(.vin_get(u)); todo[[length(todo) + 1]] <- r$d; pag <- pag + 1
    }
    d <- unique(do.call(rbind, todo))
    if (nrow(d)) {
        d$fecha <- as.character(as.Date(sub("^.* de ([0-9/]+).*$", "\\1",
                                            d$pub), "%d/%m/%Y"))
        d$seccion <- trimws(sub("^[^-]*-\\s*", "", d$pub))
        d$pub <- NULL
    }
    attr(d, "total") <- r$total
    dir.create(dirname(cache), showWarnings = FALSE, recursive = TRUE)
    saveRDS(d, cache)
    d
}

# XML de un documento del BOE ya archivado en disco. Devuelve la ruta.
# El robots.txt del BOE prohíbe «/diario_boe/xml.php?»: no se descarga ninguno
# nuevo; los ya archivados se siguen usando.
.vin_boe_xml <- function(id, dir) {
    ruta <- file.path(dir, "BOE", "xml", substr(id, 7, 10), paste0(id, ".xml"))
    if (!file.exists(ruta))
        stop("BOE ", id,
             paste0(": no está archivado y el robots.txt del BOE prohíbe ",
                    "descargar /diario_boe/xml.php; "),
             "habría que pedirlo a mano o pasar a una ruta permitida")
    ruta
}

.vin_boe_doc <- function(ruta) {
    x <- xml2::read_xml(ruta)
    m <- function(xp) { v <- xml2::xml_find_first(x, xp)
                        if (is.na(v)) NA_character_ else xml2::xml_text(v) }
    p <- xml2::xml_find_all(x, "//texto//p")
    list(id = m("//metadatos/identificador"), titulo = m("//metadatos/titulo"),
         rango = m("//metadatos/rango"),
             departamento = m("//metadatos/departamento"),
         seccion = m("//metadatos/seccion"),
             subseccion = m("//metadatos/subseccion"),
         fecha = as.character(as.Date(m("//metadatos/fecha_publicacion"),
                                      "%Y%m%d")),
         parrafos = xml2::xml_text(p), clases = xml2::xml_attr(p, "class"),
         # filas de las tablas (concursos, escalafones), con las celdas
         # separadas por « | »
         filas = vapply(xml2::xml_find_all(x, "//texto//tr"), function(tr)
             paste(trimws(xml2::xml_text(xml2::xml_find_all(tr, "./td|./th"))),
                   collapse = " | "), ""))
}

# Fuente (documento_oficial) de un documento del BOE ya archivado. Idempotente.
.vin_boe_fuente <- function(con, doc, ruta) {
    url <- sprintf("https://www.boe.es/diario_boe/txt.php?id=%s", doc$id)
    f <- fuente_por_url(con, url)
    if (!is.na(f)) return(f)
    previo <- .como_conector("boe")
    on.exit(.restaurar_usuario(previo), add = TRUE)
    alta_fuente(con, "documento_oficial", url, descubierto_via = "conector:boe",
                titulo = doc$titulo, fecha_publicacion = doc$fecha,
                    fecha_captura = .ahora(),
                sha256 = digest::digest(file = ruta, algo = "sha256"),
                    ruta_archivo = ruta,
        origen_id = "boe",
            licencia = "BOE (reutilización libre con cita de la fuente)",
                notas = paste0(doc$id,
                               if (!is.na(doc$departamento)) paste0(" · ",
                               doc$departamento)))
}

# --- Wikidata (capa de referencia)
# ---------------------------------------------

# Personas de Wikidata cuya etiqueta o alias en español es exactamente cada
# nombre, con nacionalidad española (P27 = Q29), y sus P102 (partido) y P39
# (cargo) con fechas, ocupaciones (P106), nacimiento (P569) y muerte (P570).
# Desde el extracto del volcado (wikidata_extracto.R): el SPARQL está prohibido
# a programas por el robots.txt de Wikidata.
.vin_wikidata <- function(nombres, dir = NULL) {
    nombres <- unique(nombres)
    pn <- .wd_personas_nombres()
    pn <- pn[pn$espana == "1", c("qid", "etiqueta_es", "descripcion", "alias")]
    # nombre buscado ↔ QID, por la etiqueta o por cualquier alias en español
    al <- strsplit(ifelse(is.na(pn$alias), "", pn$alias), "|", fixed = TRUE)
    clave <- data.frame(nombre = c(pn$etiqueta_es, unlist(al)),
                        qid = c(pn$qid, rep(pn$qid, lengths(al))))
    clave <- unique(clave[clave$nombre %in% nombres, ])
    if (!nrow(clave)) return(NULL)
    pn <- merge(clave, pn[, c("qid", "descripcion")], by = "qid")
    names(pn)[names(pn) == "nombre"] <- "etiqueta_es"
    d <- .wd_personas_decl()
    d <- d[d$qid %in% pn$qid &
           d$prop %in% c("P102", "P39", "P106", "P569", "P570"), ]
    d$desde <- ifelse(d$prop %in% c("P569", "P570"), d$valor, d$inicio)
    d$valor[d$prop %in% c("P569", "P570")] <- NA
    sin <- setdiff(pn$qid, d$qid)
    d <- merge(d, pn[, c("qid", "etiqueta_es")], by = "qid")
    s0 <- pn[pn$qid %in% sin, c("qid", "etiqueta_es")]
    d <- rbind(d[, c("qid", "etiqueta_es", "prop", "valor", "desde", "fin")],
               data.frame(qid = s0$qid, etiqueta_es = s0$etiqueta_es,
                          prop = rep(NA_character_, nrow(s0)),
                          valor = rep(NA_character_, nrow(s0)),
                              desde = rep(NA_character_, nrow(s0)),
                          fin = rep(NA_character_, nrow(s0))))
    eti <- .wd_etiquetas(unique(stats::na.omit(d$valor)))
    k <- match(d$qid, pn$qid)
    data.frame(nombre = d$etiqueta_es, qid = d$qid,
               descripcion = pn$descripcion[k],
               prop = d$prop, valor = d$valor, etiqueta = unname(eti[d$valor]),
               desde = substr(d$desde, 1, 10), hasta = substr(d$fin, 1, 10))
}

# --- Listas electorales proclamadas (BOE)
# ---------------------------------------

# Una fila por candidato de un documento «Candidaturas proclamadas…». Los
# formatos cambian con los años (1996: «1. / Nombre.»; 2023, Senado:
# «Suplente 1: Nombre.»; europeas: candidatura sin número).
# Clases de párrafo que marcan la cabecera de una candidatura
# (regla:listas-parser-v2): las de 2011-2023 y, en el BOE de 2008,
# RBC_REDONDO_CENTRADA y RVC_VERSAL_CENTRADA (antes los PSOE, PP, IU… de 2008 se
# leían como un miembro más de la candidatura anterior)
.VIN_CLASES_CAB <- c("centro_redonda", "capitulo_num", "RBC_REDONDO_CENTRADA",
                     "RVC_VERSAL_CENTRADA")
.vin_parsear_candidaturas <- function(doc) {
    p <- trimws(gsub("[\\s\\p{Z}]+", " ", doc$parrafos, perl = TRUE))
    cl <- ifelse(is.na(doc$clases), "", doc$clases)
    # párrafos con varios candidatos seguidos («2. Don X. 3. Doña Y.»)
    p <- gsub("\\.\\s*/\\s*(?=Suplente)", ". ", p, perl = TRUE)
    # 1996: «7. PARTIDO … (PSOE) 1. / Nombre.» (cabecera y primer candidato en
    # el mismo párrafo)
    p <- gsub("\\)\\s+(?=1\\.\\s*/\\s*[[:upper:]])", "). ", p, perl = TRUE)
    trozos <- strsplit(p,
                       paste0("(?<=[.:])\\s+(?=[0-9]{1,3}\\.\\s*/?\\s*[[:",
                              "upper:]]|Suplente\\s*[0-9]*\\s*:)"), perl = TRUE)
    cl <- rep(cl, lengths(trozos)); p <- trimws(unlist(trozos))
    mayus <- function(x) { l <- gsub("[^[:alpha:]]", "",
                                     gsub("\\([^)]*\\)", "", x))
                                     nchar(l) > 3 && l == toupper(l) }
    camara0 <- if (grepl("Parlamento Europeo", doc$titulo)) "PARLAMENTO EUROPEO"
               else if (grepl("Congreso", doc$titulo)) NA_character_
               else toupper(sub(paste0("^.*?(Parlamento|Asamblea|Cortes|Junta ",
                                       "General|Diputación General)"), "\\1",
                                           sub(",.*$", "", doc$titulo)))
    junta <- if (grepl("Parlamento Europeo",
                       doc$titulo)) "JUNTA ELECTORAL CENTRAL" else NA_character_
    camara <- camara0; cand <- NA_character_; suplente <- FALSE
    tras_cab <- FALSE; tit_ult <- FALSE
    filas <- vector("list", length(p)); k <- 0
    alta <- function(orden, nombre, sup) {
        nota <- regmatches(nombre, regexpr("\\(([^)]*)\\)", nombre))
        nombre <- trimws(sub("^(Don|Doña|D\\.ª|D\\.|Dña\\.|Sra\\.|Sr\\.)\\s+",
                             "", trimws(gsub("\\s*\\([^)]*\\)", "", nombre))))
        nombre <- sub("\\.$", "", nombre)
        if (!grepl("^[[:upper:]]", nombre) ||
            length(strsplit(nombre, " ")[[1]]) < 2) return(invisible())
        k <<- k + 1
        filas[[k]] <<- list(junta = junta, camara = camara, candidatura = cand,
                            orden = orden, suplente = sup, nombre = nombre,
                                nota = if (length(nota))
                                nota else NA_character_)
    }
    for (i in seq_along(p)) {
        x <- p[i]
        if (!nzchar(x)) next
        # ¿el párrafo anterior era línea de título de la misma candidatura?
        tit_prev <- tit_ult; tit_ult <- FALSE
        if (grepl("^junta electoral", x, ignore.case = TRUE) &&
            nchar(x) < 90) { junta <- toupper(x); cand <- NA; camara <- camara0
                             next }
        if (grepl("^(CONGRESO|SENADO)", x) && mayus(x) &&
            nchar(x) < 40) { camara <- sub("\\.$", "", x); cand <- NA; next }
        if (grepl("^(CANDIDATURA N|Candidatura n|Siglas)", x)) next
        if (grepl("^Titulares:?$", x, ignore.case = TRUE)) { suplente <- FALSE
            next }
        if (grepl("^Suplentes?[:.]?$", x,
                  ignore.case = TRUE)) { suplente <- TRUE; next }
        m <- regmatches(x,
                        regexec("^Suplente\\s*([0-9]*)\\s*:\\s*(.+)$", x))[[1]]
        if (length(m) &&
            !is.na(cand)) { alta(suppressWarnings(as.integer(m[2])), m[3],
                                 TRUE); tras_cab <- FALSE; next }
        m <- regmatches(x, regexec("^([0-9]+)\\.\\s*/?\\s*(.+?)$", x))[[1]]
        if (length(m)) {
            # cabecera de candidatura: mayúsculas o, si el párrafo es de
            # cabecera (centro_redonda), cualquiera: antes se perdían las siglas
            # cortas («7. VOX (VOX)») y los nombres en minúsculas («TERUEL
            # EXISTE-Coalición EXISTE») y sus miembros pasaban a la candidatura
            # anterior
            if (mayus(m[3]) ||
                cl[i] %in% .VIN_CLASES_CAB) { cand <- sub("\\.$", "",
                sub("\\s+[0-9]{1,3}\\.$", "", m[3])); suplente <- FALSE
                                              tras_cab <- TRUE; next }
            if (!is.na(cand)) alta(as.integer(m[2]), m[3], suplente)
            tras_cab <- FALSE; next
        }
        # encabezado de región dentro de una candidatura europea («Comunidad
        # Autónoma del País Vasco», BOE-A-2009-7933): no es parte del nombre de
        # la candidatura que sigue
        if (cl[i] %in% .VIN_CLASES_CAB &&
            grepl("^(Comunidad|Ciudad|Illes|Islas)\\b", x) &&
            !mayus(x)) { cand <- NA; tras_cab <- FALSE; next }
        # encabezado de candidatura con clase «titulo» tras «CANDIDATURA NÚMERO
        # n» (UPyD, 2009): sustituye, no se pega
        if (cl[i] == "titulo" && mayus(x) && nchar(x) < 200 &&
            !grepl("^(CONGRESO|SENADO)", x)) { cand <- if (tit_prev) paste(cand,
            sub("\\.$", "", x)) else sub("\\.$", "", x); suplente <- FALSE
                                              tras_cab <- FALSE
                                              tit_ult <- TRUE; next }
        if (cl[i] %in% .VIN_CLASES_CAB) { cand <- sub("\\.$", "", x)
                                          suplente <- FALSE; tras_cab <- TRUE
                                          next }
        if (tras_cab && mayus(x)) { cand <- paste(cand, sub("\\.$", "", x))
                                    next }
    }
    if (!k) return(NULL)
    d <- do.call(rbind, lapply(filas[seq_len(k)], as.data.frame))
    cbind(id = doc$id, fecha = doc$fecha, titulo = doc$titulo, d)
}

#' Candidatos de las listas electorales publicadas en el BOE
#'
#' Busca en el BOE los documentos «Candidaturas proclamadas…» (Congreso y
#' Senado, Parlamento Europeo y las autonómicas que publica el BOE), los
#' archiva y los convierte en una tabla. Resultado en caché
#' (`dir/BOE/candidaturas.rds`).
#'
#' @return data.frame id (BOE), fecha, titulo, junta, camara, candidatura,
#'   orden, suplente, nombre, nota.
#' @export
vinculos_candidaturas_boe <- function(dir = "fuentes/VINCULOS",
                                      rehacer = FALSE) {
    cache <- file.path(dir, "BOE", "candidaturas.rds")
    if (!rehacer && file.exists(cache)) return(readRDS(cache))
    s <- c("1", "2", "3", "4", "5")
    r <- unique(rbind(.vin_boe_buscar(titulo = "candidaturas proclamadas",
                                      secciones = s, dir = dir,
                                      max_paginas = 5),
                      .vin_boe_buscar(titulo = "proclamación candidaturas",
                                      secciones = s, dir = dir,
                                      max_paginas = 5)))
    # los documentos de proclamación, sin correcciones, retiradas ni resultados
    r <-
        r[grepl(paste0("^(Candidaturas (al Senado )?proclamadas|Acuerdo .* de ",
                       "proclamación de candidaturas|Resolución .* de ",
                       "proclamación de candidaturas)"),
                 r$titulo, ignore.case = TRUE) &
           grepl(paste0("Congreso|Senado|Parlamento|Asamblea|Cortes|Junta ",
                        "General|Diputación General"), r$titulo) &
           !grepl("Correcci|corrig|Rectifica|Retirad|resultados|Poder Judicial",
                  r$titulo, ignore.case = TRUE), ]
    message(sprintf("CANDIDATURAS: %d documentos del BOE", nrow(r)))
    d <- do.call(rbind, lapply(r$id, function(id) {
        doc <- .vin_boe_doc(.vin_boe_xml(id, dir))
        x <- .vin_parsear_candidaturas(doc)
        message(sprintf("  %s %s: %d candidatos", id, doc$fecha,
                        if (is.null(x)) 0L else nrow(x)))
        x
    }))
    saveRDS(d, cache)
    d
}

# --- Clasificación de nombramientos (reglas fijas)
# ------------------------------

# Cargo de confianza política o de representación
.VIN_RE_POLITICO <-
    paste0("(?i)ministr|secretari[oa] de estado|subsecretari|secretari[oa] ",
           "general|director[a]? general|",
    "gabinete|delegad[oa] del gobierno|subdelegad[oa] del ",
    "gobierno|comisionad[oa]|portavoz|asesor|",
    "diputad|senador|eurodiputad|parlament|procurador en ",
    "cortes|alcalde|concejal|consejer[oa] (de|del gobierno)|",
    "presidente del gobierno|vicepresident|comisari[oa] europe|centro de ",
    "investigaciones sociol|",
    "presidente d|presidenta d|director[a]? del |directora? de la |embajador")
# Para la referencia (Wikidata P39) no vale «presidente de…» o «director de…»
# a secas: también lo son los de asociaciones y periódicos
.VIN_RE_POLITICO_REF <-
    paste0("(?i)ministr|secretari[oa] de estado|subsecretari|director[a]? ",
           "general|gabinete|",
    "delegad[oa] del gobierno|diputad|senador|eurodiputad|parlament|",
    "procurador en cortes|alcalde|concejal|",
    "consejer[oa] (de|del gobierno)|presidente del gobierno|vicepresident[ea] ",
    "del gobierno|comisari[oa] europe|",
    "centro de investigaciones sociol|presidente del ",
    "(congreso|senado)|presidente de la comisi[oó]n europea|embajador")
# Carrera (militar, judicial, funcionarial), academia y honores: no es vínculo
# político
.VIN_RE_CARRERA <-
    paste0("(?i)\\bgeneral de (brigada|división|ejército)|teniente ",
           "general|almirante|coronel|",
    "subdirector|estado mayor|guardia civil|magistrad|fiscal|\\bjuez|notari|",
    "registrador|catedr[aá]tic|profesor|",
    "funcionari|\\bcuerpo\\b|\\bescala\\b|patronato|real ",
    "academia|acad[eé]mic|medalla|gran cruz|encomienda|",
    "premio|jurado|consejo social|comisi[oó]n nacional evaluadora|vocales ",
    "representantes|tribunal|",
    "comisiones? (juzgadora|que ha)")
# Títulos del BOE que no son nombramientos individuales (oposiciones,
# concursos…)
.VIN_RE_MASIVO <-
    paste0("(?i)funcionari|\\bcuerpos?\\b|\\bescalas?\\b|proceso ",
           "selectivo|procesos selectivos|concurso|",
    "oposici|pruebas selectivas|libre designaci|comisiones? (juzgadora|que ",
    "ha)|tribunal|admitidos|plazas|",
    "personal laboral|aspirantes|catedr|profesor|integraci|convocatoria")

.vin_clasificar <- function(doc, cargo) {
    t <- paste(doc$titulo, cargo)
    if (grepl(paste0("(?i)^(Resolución|Acuerdo).*(de la Presidencia|de la ",
                     "Mesa|del Pleno).*(del Congreso de los Diputados|del ",
                     "Senado)|Cortes Generales"),
              doc$titulo, perl = TRUE) ||
                  identical(doc$departamento, "Cortes Generales"))
        return("designado_cortes")
    if (grepl(.VIN_RE_CARRERA, t, perl = TRUE)) return("otro_nombramiento")
    if (identical(doc$rango, "Real Decreto") ||
        grepl(.VIN_RE_POLITICO, cargo, perl = TRUE)) return("alto_cargo")
    "otro_nombramiento"
}

# Nombres tras «don»/«doña» en un texto
.vin_nombres_don <- function(texto) {
    re <-
        paste0("(?:\\b[Dd]on|\\b[Dd]oña)\\s+((?:[[:upper:]][\\p{L}'’.-]+|de|",
               "del|la|las|los|y|i)(?:\\s+(?:[[:upper:]][\\p{L}'’-]+|de|del|",
               "la|las|los|y|i)){1,7})")
    m <- regmatches(texto, gregexpr(re, texto, perl = TRUE))[[1]]
    n <- trimws(sub("^(?:[Dd]on|[Dd]oña)\\s+", "", m, perl = TRUE))
    # partículas sueltas al final
    n <- sub("(\\s+(de|del|la|las|los|y|i))+$", "", n)
    unique(n)
}

# Cargo de un nombramiento o cese, a partir del título o del párrafo
.vin_cargo <- function(texto, nombre_fuente) {
    q <- gsub("([.()\\[\\]{}+*?^$|\\\\])", "\\\\\\1", nombre_fuente,
              perl = TRUE)
    pats <-
        c(sprintf(paste0("(?i)cese de (?:don|doña) %s,?\\s+como ",
                         "([^,;]+?)(?:,| y |\\.?$)"), q),
              sprintf("(?i)nombra(?:r)? (.+?) a (?:don|doña) %s", q),
              sprintf("(?i)(?:don|doña) %s,?\\s+como ([^,;]+?)(?:,| y |\\.?$)",
                      q),
              sprintf(paste0("(?i)(?:don|doña) %s,?\\s+(?:para el cargo de|en ",
                             "el cargo de) ([^,;]+?)(?:,|\\.)"), q))
    for (p in pats) {
        m <- regmatches(texto, regexec(p, texto, perl = TRUE))[[1]]
        if (length(m) > 1 && nzchar(m[2]) &&
            nchar(m[2]) < 250) return(trimws(m[2]))
    }
    NA_character_
}

# --- Vínculos de los contertulios
# ----------------------------------------------

#' Vínculos documentados de los contertulios con partidos y gobiernos
#'
#' Para cada contertulio habitual (`tertulias_habituales()`), busca hechos
#' documentados: escaño o cargo ya en la base (Congreso, Senado), puestos en
#' listas electorales publicadas en el BOE, nombramientos y ceses de la
#' sección II.A del BOE y, como referencia aparte, Wikidata (P102, P39). La
#' regla de nombres y la de frecuencia (INE) están en la cabecera del fichero.
#' Guarda el resultado en `contertulio_vinculo` (idempotente; historial de
#' cada alta) y lo devuelve.
#'
#' @param max_homonimos Personas que se estima que se llaman así en España
#'   (INE) por debajo de las cuales el nombre basta.
#' @param max_docs Documentos del BOE que se abren por nombre cuando el
#'   nombre no está en el título.
#' @return data.frame con una fila por vínculo: nombre, tipo, organizacion,
#'   cargo, fecha, hasta, nombre_en_fuente, literal, capa, estado, motivo,
#'   homonimos_ine, ente_id, fuente_id, url.
#' @export
vinculos_contertulios <- function(con, dir = "fuentes/VINCULOS",
                                  max_homonimos = 1, max_docs = 15,
                                  guardar = TRUE, habituales = NULL) {
    a <- habituales %||% tertulias_habituales(con)
    pers <- do.call(rbind, lapply(split(a, a$nombre), function(x) data.frame(
        nombre = x$nombre[1],
            ente_id = x$ente_id[!is.na(x$ente_id)][1] %||% NA_character_,
        coincidencia = x$coincidencia[!is.na(x$coincidencia)][1] %||%
            NA_character_, desde = min(x$desde))))
    tok <- .vin_tokens(pers$nombre)
    pers <- pers[!vapply(tok, function(t) any(t %in% .VIN_NO_NOMBRE) ||
                         length(t) < 2, NA), ]
    ine <- .vin_ine(dir)
    # solo nombre de pila («José María», «Juan Carlos»): no identifica a nadie
    solo_pila <- pers$nombre[.vin_solo_pila(pers$nombre, ine)]
    pers <- pers[!pers$nombre %in% solo_pila, ]
    # solo apellidos («Pérez Medina», de Alfonso Pérez Medina) y sin ente: no
    # identifican a nadie, y casaban con «María Pérez Medina» de otra lista
    pers <- pers[!(is.na(pers$ente_id) & .vin_solo_apellidos(pers$nombre, ine)),
                 ]
    pers$homonimos <- vapply(pers$nombre, .vin_homonimos, 0, ine = ine)
    message(sprintf(paste0("VÍNCULOS: %d nombres; %d con menos de %s ",
                           "homónimos estimados (INE)"),
                    nrow(pers), sum(pers$homonimos < max_homonimos),
                        max_homonimos))
    filas <- list()
    nueva <- function(...) filas[[length(filas) + 1]] <<- data.frame(...,
        stringsAsFactors = FALSE)

    # 1. Referencia: Wikidata. Identidad solo si el nombre lleva a una única
    # persona española viva en la primera aparición, y además el nombre es
    # poco frecuente o su ocupación es la de quien opina en un medio.
    OCUP <- c(Q1930187 = "periodista", Q1086863 = "columnista",
              Q1238570 = "politólogo",
              Q13590141 = "presentador", Q947873 = "presentador de televisión",
                  Q2722764 = "locutor de radio",
              Q2306091 = "sociólogo", Q188094 = "economista",
                  Q201788 = "historiador",
              Q1622272 = "profesor universitario", Q4964182 = "filósofo",
                  Q15958642 = "analista político")
    w <- .vin_wikidata(pers$nombre, dir)
    ident <- list()
    if (!is.null(w) && nrow(w)) for (n in unique(w$nombre)) {
        x <- w[w$nombre == n, ]
        p <- pers[pers$nombre == n, ]
        muerte <- x$desde[x$prop %in% "P570"]
        vivos <- setdiff(unique(x$qid),
                         x$qid[x$prop %in% "P570" & !is.na(x$desde) &
                               x$desde < p$desde])
        if (length(vivos) != 1) next
        x <- x[x$qid == vivos, ]
        ocup <- OCUP[intersect(names(OCUP), x$valor[x$prop %in% "P106"])]
        if (!(p$homonimos < max_homonimos || length(ocup))) next
        ident[[n]] <- list(qid = vivos, ocup = unname(ocup),
                           nac = x$desde[x$prop %in% "P569"][1],
                           P102 = unique(x$etiqueta[x$prop %in% "P102"]),
                               P39 = unique(x$etiqueta[x$prop %in% "P39"]))
        url <- paste0("https://www.wikidata.org/wiki/", vivos)
        mot <- paste0("Wikidata ", vivos,
                      ": única persona española con este nombre",
            if (length(ocup)) paste0(" (", paste(ocup, collapse = ", "),
                                     ")") else " (nombre poco frecuente)")
        for (k in which(x$prop %in% c("P102", "P39"))) {
            if (x$prop[k] == "P39" &&
                !grepl(.VIN_RE_POLITICO_REF, x$etiqueta[k], perl = TRUE)) next
            nueva(nombre = n,
                  tipo = if (x$prop[k] == "P102") "partido" else "cargo",
                  organizacion = if (x$prop[k] == "P102")
                      x$etiqueta[k] else NA_character_,
                  cargo = if (x$prop[k] == "P39")
                      x$etiqueta[k] else "miembro (P102)",
                  fecha = x$desde[k], hasta = x$hasta[k], nombre_en_fuente = n,
                      literal = NA_character_,
                  capa = "referencia", estado = "documentado", motivo = mot,
                      homonimos_ine = p$homonimos,
                  ente_id = p$ente_id, fuente_id = NA_character_, url = url)
        }
    }
    # lo que dice el propio programa de cada contertulio (descripción del clip)
    dm <- .vin_descrito_medio(con, pers)
    # lo que dice la propia persona en antena (título del clip): capa aparte
    au <- .vin_autodeclarado(con, pers)
    # ¿El propio programa da el mismo partido que la candidatura? (segundo dato)
    mismo_programa <- function(n, organizacion) {
        if (is.null(dm)) return(FALSE)
        orgs <- unique(dm$organizacion[dm$nombre == n])
        if (!length(orgs)) return(FALSE)
        siglas <- .vin_norm(unlist(regmatches(organizacion,
                                              gregexpr("(?<=\\()[^)]+(?=\\))",
                                              organizacion, perl = TRUE))))
        pal_c <- .vin_tokens(gsub("\\([^)]*\\)", " ", organizacion))[[1]]
        any(vapply(orgs, function(o) {
            on <- .vin_norm(o)
            ow <- setdiff(.vin_tokens(o)[[1]],
                          c(.VIN_PARTICULAS, "partido", "partit"))
            on %in% siglas || (length(ow) && all(ow %in% pal_c))
        }, NA))
    }
    # ¿La referencia de esa persona dice lo mismo? (segundo dato)
    mismo <- function(n, tipo, organizacion, cargo) {
        id <- ident[[n]]
        if (is.null(id)) return(FALSE)
        pal <- function(s) setdiff(.vin_tokens(s)[[1]],
                                   c(.VIN_PARTICULAS, "el", "en", "y", "para",
                                     "partido", "espana", "de"))
        if (tipo == "candidato") {
            # todas las palabras del partido en la candidatura, y como mucho
            # una más fuera de las siglas («Unidos Podemos» es Podemos;
            # «Ciudadanos Libres Unidos» no es Ciudadanos)
            o <- setdiff(pal(gsub("\\([^)]*\\)", " ", organizacion)),
                         c("partit", "partido"))
            return(any(vapply(id$P102,
                              function(p) { q <- setdiff(pal(p),
                              c("partit", "partido"))
                       length(q) && all(q %in% o) &&
                           length(setdiff(o, q)) <= 1 }, NA)))
        }
        any(vapply(id$P39, function(p) { q <- pal(p)
                                         length(q) >= 2 &&
                                         all(q %in% pal(cargo)) }, NA))
    }
    # ¿El propio programa o la propia persona dicen el mismo sindicato? (segundo
    # dato de sindicato_cargo; «la sindicalista» sin nombre no basta)
    mismo_sindicato <- function(n, organizacion) {
        orgs <- c(if (!is.null(dm)) dm$organizacion[dm$nombre == n],
                  if (!is.null(au)) au$organizacion[au$nombre == n])
        length(orgs) && any(.vin_norm(orgs) == .vin_norm(organizacion))
    }
    decide <- function(n, nombre_fuente, tipo, organizacion, cargo, fecha,
                       variante = n) {
        p <- pers[pers$nombre == n, ]
        nac <- ident[[n]]$nac
        if (length(nac) && !is.na(nac) && !is.na(fecha) &&
            as.Date(fecha) < as.Date(nac) + 18 * 365.25)
            # imposible: la persona de la referencia era menor de edad
            return(NULL)
        # con un hipocorístico, la frecuencia es la del nombre completo
        # («Francisco Vázquez»)
        hom <- if (identical(variante,
                             n)) p$homonimos else .vin_homonimos(variante, ine)
        pre <- if (identical(variante, n))
                             "" else sprintf(paste0("«%s» es «%s» (",
                                                    "modelo/tertulias/hipocori",
                                                    "sticos.csv); "), n,
                                                        variante)
        # regla:vinculos-homonimo-v2: si la persona de la base
        # tiene nombre completo con dos apellidos y el de la fuente trae otros
        # dos apellidos finales («Santiago Abascal Escuza» frente a «Santiago
        # Abascal Conde»), es otra persona
        if (length(nb <- nombres_db[[n]]) &&
            tipo %in% c("candidato", "parlamentario")) {
            ult2 <- function(z) { w <- setdiff(strsplit(.vin_norm(z), " ")[[1]],
                                               c("de", "del", "la", "las",
                                                 "los", "el", "i", "y", "e",
                                                 "d"))
                                                 if (length(w) >= 3)
                                                 paste(utils::tail(w, 2),
                                                 collapse =
                                                 " ") else NA_character_ }
            uf <- ult2(nombre_fuente)
            un <- stats::na.omit(vapply(nb, ult2, ""))
            if (!is.na(uf) && length(un) && !uf %in% un)
                return(list(estado = "ambiguo",
                            motivo =
                            sprintf(paste0("%ssegundo apellido distinto: la ",
                                           "fuente dice «%s» y la persona de ",
                                           "la base «%s»"), pre, nombre_fuente,
                                               nb[1])))
        }
        if (hom < max_homonimos)
            return(list(estado = "documentado",
                        motivo =
                        sprintf(paste0("%snombre poco frecuente: unas %.1f ",
                                       "personas en España (INE)"), pre, hom)))
        if (tipo == "sindicato_cargo" && mismo_sindicato(n, organizacion))
            return(list(estado = "documentado",
                        motivo =
                        sprintf(paste0("%ssegundo dato: el programa o la ",
                                       "propia persona dan el mismo sindicato ",
                                       "(%s)"), pre, organizacion)))
        if (length(nb <- nombres_db[[n]]) &&
            .vin_norm(nombre_fuente) %in% .vin_norm(nb))
            return(list(estado = "documentado",
                        motivo =
                        sprintf(paste0("segundo dato: nombre completo igual ",
                                       "al de la persona de la base (%s)"),
                                           nb[1])))
        if (mismo(n, tipo, organizacion, cargo))
            return(list(estado = "documentado",
                        motivo =
                        sprintf(paste0("segundo dato: Wikidata %s (misma ",
                                       "persona) dice el mismo %s"),
                            ident[[n]]$qid,
                                if (tipo == "candidato")
                                "partido" else "cargo")))
        if (tipo == "candidato" && mismo_programa(n, organizacion))
            return(list(estado = "documentado",
                        motivo =
                        sprintf(paste0("segundo dato: el propio programa la ",
                                       "presenta con el mismo partido (%s)"),
                            paste(unique(dm$organizacion[dm$nombre == n]),
                                  collapse = ", "))))
        list(estado = "ambiguo",
             motivo =
             sprintf(paste0("%snombre frecuente: unas %.0f personas en España ",
                            "(INE), sin segundo dato"), pre, hom))
    }

    # 2. Escaños ya en la base (Congreso, Senado), por el cruce de tertulias.R
    # o, si el nombre de la tertulia no es el oficial («Cuca Gamarra»), porque
    # Wikidata la identifica sin dudas y ese QID está verificado en la base
    if (length(ident)) {
        qb <- DBI::dbGetQuery(con,
                              paste0("SELECT id, wikidata_qid FROM ente WHERE ",
                                     "tipo = 'persona' AND wikidata_qid IS ",
                                     "NOT NULL"))
        for (n in names(ident)) {
            k <- which(pers$nombre == n & is.na(pers$ente_id))
            e <- qb$id[qb$wikidata_qid == ident[[n]]$qid]
            if (length(k) && length(e) == 1) { pers$ente_id[k] <- e
                                               pers$coincidencia[k] <-
                                               paste0("Wikidata ",
                                               ident[[n]]$qid) }
        }
    }
    con_ente <- pers[!is.na(pers$ente_id), ]
    # nombre completo de la persona de la base (con los dos apellidos), para el
    # segundo dato: la fuente tiene que dar exactamente ese nombre
    nombres_db <- list()
    if (nrow(con_ente)) {
        nb <- DBI::dbGetQuery(con, sprintf("SELECT id AS ente_id, nombre
            FROM ente
            WHERE id IN (%s)
            UNION SELECT ente_id, alias
            FROM ente_alias
            WHERE ente_id IN (%1$s)",
                                           paste(sprintf("'%s'",
                                               unique(con_ente$ente_id)),
                                                 collapse = ",")))
        for (j in seq_len(nrow(con_ente)))
            nombres_db[[con_ente$nombre[j]]] <- nb$nombre[nb$ente_id ==
            con_ente$ente_id[j]]
    }
    if (nrow(con_ente)) {
        v <- DBI::dbGetQuery(con, sprintf("
            SELECT v.ente_a, v.tipo, v.desde, v.hasta, v.detalle, f.id AS
                fuente_id, f.url_original AS url, (SELECT e.nombre FROM
                ente_vinculo p JOIN ente e ON e.id = p.ente_b WHERE p.ente_a =
                v.ente_a AND p.tipo = 'electo_por' AND p.desde = v.desde LIMIT
                1) AS partido
            FROM ente_vinculo v
            LEFT JOIN fuente f ON f.id = v.fuente_id
            WHERE v.tipo IN ('diputado', 'senador', 'miembro_gobierno') AND
                v.ente_a IN (%s)",
            paste(sprintf("'%s'", unique(con_ente$ente_id)), collapse = ",")))
        en <- DBI::dbGetQuery(con,
                              paste0("SELECT id, nombre FROM ente WHERE tipo ",
                                     "= 'persona'"))
        for (k in seq_len(nrow(v)))
            for (j in which(con_ente$ente_id == v$ente_a[k])) {
            nueva(nombre = con_ente$nombre[j],
                  tipo = if (v$tipo[k] == "miembro_gobierno")
                  "gobierno" else "parlamentario",
                  organizacion = v$partido[k] %||% NA_character_,
                  cargo = paste0(c(diputado = "Diputado", senador = "Senador",
                                   miembro_gobierno = "Gobierno")[[v$tipo[k]]],
                                 if (!is.na(v$detalle[k])) paste0(" · ",
                                     v$detalle[k]) else ""),
                  fecha = v$desde[k], hasta = v$hasta[k],
                      nombre_en_fuente = en$nombre[match(v$ente_a[k], en$id)],
                  literal = NA_character_, capa = "primaria",
                      estado = "documentado",
                  motivo = paste0("cruce de tertulias.R (",
                                  con_ente$coincidencia[j], ")"),
                  homonimos_ine = con_ente$homonimos[j], ente_id = v$ente_a[k],
                      fuente_id = v$fuente_id[k],
                  url = v$url[k] %||% NA_character_)
        }
    }

    # variantes por hipocorístico de cada nombre
    # (modelo/tertulias/hipocoristicos.csv)
    varis <- stats::setNames(.variantes_nombre(pers$nombre), pers$nombre)

    # 3. Listas electorales proclamadas (BOE)
    cand <- vinculos_candidaturas_boe(dir)
    cand$norm <- .vin_norm(cand$nombre)
    for (i in seq_len(nrow(pers))) {
        n <- pers$nombre[i]
        for (vn in varis[[n]]) {
        k <- which(grepl(paste0("\\b", .vin_norm(vn), "\\b"), cand$norm))
        k <- k[.vin_coincide(vn, cand$nombre[k])]
        for (j in k) {
            cargo <- sprintf("%s · n.º %s%s · %s",
                             tools::toTitleCase(tolower(cand$camara[j] %||%
                             "")),
                             cand$orden[j],
                                 if (isTRUE(cand$suplente[j]))
                                 " (suplente)" else "",
                             sub("^JUNTA ELECTORAL (PROVINCIAL )?DE ", "",
                                 cand$junta[j]))
            dz <- decide(n, cand$nombre[j], "candidato", cand$candidatura[j],
                         cargo, cand$fecha[j], vn)
            if (is.null(dz)) next
            nueva(nombre = n, tipo = "candidato",
                  organizacion = cand$candidatura[j], cargo = cargo,
                  fecha = cand$fecha[j], hasta = NA_character_,
                      nombre_en_fuente = cand$nombre[j],
                  literal = paste0(cand$orden[j], ". ", cand$nombre[j],
                                   if (!is.na(cand$nota[j])) paste0(" ",
                                   cand$nota[j]) else ""),
                  capa = "primaria", estado = dz$estado, motivo = dz$motivo,
                      homonimos_ine = pers$homonimos[i],
                  # se cambia por la fuente al guardar
                  ente_id = pers$ente_id[i], fuente_id = cand$id[j],
                  url = sprintf("https://www.boe.es/diario_boe/txt.php?id=%s",
                                cand$id[j]))
        }
        }
    }

    # 4. Nombramientos y ceses (BOE, sección II.A)
    for (i in seq_len(nrow(pers))) {
        n <- pers$nombre[i]
        for (vn in varis[[n]]) {
        r <- tryCatch(.vin_boe_buscar(doc = sprintf('"%s"', vn),
                                      secciones = "2", dir = dir,
                                      max_paginas = 2),
                      error = function(e) { message("  BOE ", vn, ": ",
                                                    conditionMessage(e))
                                                    NULL })
        if (is.null(r) || !nrow(r)) next
        en_titulo <- vapply(r$titulo,
                            function(t) any(.vin_coincide(vn,
                            .vin_nombres_don(t))), NA)
        abrir <- r$id[en_titulo]
        resto <- r[!en_titulo &
                   grepl("(?i)nombra|cese|designa|elecci", r$titulo,
                         perl = TRUE) &
                   !grepl(.VIN_RE_MASIVO, r$titulo, perl = TRUE), ]
        abrir <- c(abrir, utils::head(resto$id, max_docs))
        for (id in unique(abrir)) {
            ruta <- tryCatch(.vin_boe_xml(id, dir), error = function(e) NULL)
            if (is.null(ruta)) next
            doc <- .vin_boe_doc(ruta)
            if (!identical(doc$subseccion, "A")) next
            # párrafos (y título) donde sale la persona
            txt <- c(doc$titulo, doc$parrafos)
            for (t in txt) {
                nf <- .vin_nombres_don(t)
                nf <- nf[.vin_coincide(vn, nf)]
                if (!length(nf)) next
                nf <- nf[1]
                cargo <- .vin_cargo(t, nf)
                # sale, pero no como persona nombrada o cesada
                if (is.na(cargo)) next
                tipo <- .vin_clasificar(doc, cargo)
                accion <- if (grepl("(?i)\\bcese|dispone el cese", t,
                                    perl = TRUE)) "cese" else "nombramiento"
                dz <- decide(n, nf, tipo, doc$departamento, cargo, doc$fecha,
                             vn)
                if (is.null(dz)) next
                nueva(nombre = n, tipo = tipo, organizacion = doc$departamento,
                      cargo = paste0(accion, ": ", cargo), fecha = doc$fecha,
                          hasta = NA_character_,
                      nombre_en_fuente = nf, literal = substr(t, 1, 600),
                          capa = "primaria",
                      estado = dz$estado, motivo = dz$motivo,
                          homonimos_ine = pers$homonimos[i],
                      ente_id = pers$ente_id[i], fuente_id = doc$id,
                    url = sprintf("https://www.boe.es/diario_boe/txt.php?id=%s",
                                  doc$id))
                break   # un vínculo por documento y persona
            }
        }
        }
    }

    # 4b. Nombramientos y ceses por el título del BOE II.A, de los sumarios
    # diarios ya archivados (R/boe_2a_titulos.R →
    # fuentes/PERFIL_MEDIATICO/ boe_2a.tsv; censo de Activos). Sin
    # búsquedas: encuentra lo que la búsqueda no abre (el XML no se puede
    # descargar, robots.txt). Un documento ya hallado por la búsqueda para esa
    # persona no se repite.
    b2 <- file.path(.raiz(), "fuentes", "PERFIL_MEDIATICO", "boe_2a.tsv")
    if (file.exists(b2)) {
        t2 <- utils::read.delim(b2, colClasses = "character",
                                encoding = "UTF-8", quote = "")
        nd <- lapply(t2$titulo, .vin_nombres_don)
        tn <- data.frame(k = rep(seq_along(nd), lengths(nd)), nf = unlist(nd))
        tt <- .vin_tokens(tn$nf)
        ix2 <- split(rep(seq_along(tt), lengths(tt)), unlist(tt))
        ya_url <- if (length(filas)) unique(unlist(lapply(filas,
            function(f) paste(f$nombre, f$url)))) else character(0)
        for (i in seq_len(nrow(pers))) {
            n <- pers$nombre[i]
            for (vn in varis[[n]]) {
                t <- .vin_tokens(vn)[[1]]
                k <- Reduce(intersect,
                            lapply(t, function(z) ix2[[z]] %||% integer(0)))
                if (!length(k)) next
                k <- k[.vin_coincide(vn, tn$nf[k])]
                for (j in k) {
                    x <- t2[tn$k[j], ]
                    url <-
                        sprintf("https://www.boe.es/diario_boe/txt.php?id=%s",
                                x$identificador)
                    if (paste(n, url) %in% ya_url) next
                    cargo <- .vin_cargo(x$titulo, tn$nf[j])
                    if (is.na(cargo)) next
                    tipo <- .vin_clasificar(list(titulo = x$titulo,
                                                 departamento = x$departamento,
                        rango = if (grepl("^Real Decreto", x$titulo))
                                          "Real Decreto" else NA_character_),
                                          cargo)
                    if (tipo %in% c("alto_cargo", "designado_cortes") &&
                        grepl("(?i)audiencia|juzgado|fiscal|tribunal", cargo,
                              perl = TRUE))
                        tipo <- "otro_nombramiento"   # carrera judicial
                    accion <- if (grepl("(?i)\\bcese|dispone el cese", x$titulo,
                                        perl = TRUE)) "cese" else "nombramiento"
                    dz <- decide(n, tn$nf[j], tipo, x$departamento, cargo,
                                 x$fecha, vn)
                    # ruido: ni cuenta ni se enseña
                    if (is.null(dz) ||
                        (tipo == "otro_nombramiento" &&
                         dz$estado == "ambiguo")) next
                    nueva(nombre = n, tipo = tipo,
                          organizacion = x$departamento,
                          cargo = paste0(accion, ": ", cargo),
                          fecha = x$fecha, hasta = NA_character_,
                              nombre_en_fuente = tn$nf[j],
                              literal = substr(x$titulo, 1, 600),
                          capa = "primaria", estado = dz$estado,
                              motivo = paste0(paste0("título del BOE (sumario ",
                                                     "archivado); "),
                                                         dz$motivo),
                          homonimos_ine = pers$homonimos[i],
                              ente_id = pers$ente_id[i],
                              fuente_id = paste0("TXT:", x$identificador),
                              url = url)
                    ya_url <- c(ya_url, paste(n, url))
                }
            }
        }
    }

    # 5. Representante designado por un partido: Comisión de Radio y Televisión
    # de la Junta Electoral Central (BOE III, «Don X (Partido Y)»)
    jec <- tryCatch(.vin_jec_rtv(dir),
                    error = function(e) { message("  JEC: ",
                                                  conditionMessage(e)); NULL })
    if (!is.null(jec) && nrow(jec)) for (i in seq_len(nrow(pers))) {
        n <- pers$nombre[i]
        for (vn in varis[[n]]) for (j in which(.vin_coincide(vn, jec$nombre))) {
            cargo <-
                sprintf(paste0("vocal de la Comisión de Radio y Televisión de ",
                               "la Junta Electoral Central, designado por %s"),
                                   jec$partido[j])
            dz <- decide(n, jec$nombre[j], "representante_partido",
                         jec$partido[j], cargo, jec$fecha[j], vn)
            if (is.null(dz)) next
            nueva(nombre = n, tipo = "representante_partido",
                  organizacion = jec$partido[j], cargo = cargo,
                  fecha = jec$fecha[j], hasta = NA_character_,
                      nombre_en_fuente = jec$nombre[j],
                  literal = jec$literal[j], capa = "primaria",
                      estado = dz$estado, motivo = dz$motivo,
                  homonimos_ine = pers$homonimos[i], ente_id = pers$ente_id[i],
                      fuente_id = paste0("TXT:", jec$id[j]),
                  url = sprintf("https://www.boe.es/diario_boe/txt.php?id=%s",
                                jec$id[j]))
        }
    }

    # 6. Cargo sindical: representación de un sindicato en convenios colectivos
    # y comisiones negociadoras (BOE III, «Por UGT: doña X»). Se busca a quien
    # tiene un nombre poco frecuente (INE) o un segundo dato posible (el
    # programa o la propia persona dan un sindicato).
    con_sind <- unique(c(if (!is.null(dm)) dm$nombre[grepl(paste0("^(",
        .VIN_SINDICATOS, ")$|sindicato"), dm$organizacion, perl = TRUE)],
                         if (!is.null(au)) au$nombre[grepl(paste0("^(",
                             .VIN_SINDICATOS, ")$"), au$organizacion,
                             perl = TRUE)]))
    for (i in which(pers$homonimos < max_homonimos |
                    pers$nombre %in% con_sind)) {
        n <- pers$nombre[i]
        for (vn in varis[[n]]) {
            s <- tryCatch(.vin_sindicato_boe(vn, dir),
                          error = function(e) { message("  BOE III ", vn, ": ",
                          conditionMessage(e)); NULL })
            if (is.null(s)) next
            for (j in seq_len(nrow(s))) {
                cargo <- sprintf("%s de %s · %s",
                                 if (is.na(s$cargo_sindical[j]))
                                 "representación" else s$cargo_sindical[j],
                                 s$sindicato[j], s$titulo[j])
                dz <- decide(n, s$nombre_en_fuente[j], "sindicato_cargo",
                             s$sindicato[j], cargo, s$fecha[j], vn)
                if (is.null(dz)) next
                # un delegado en el convenio de una empresa, con solo el nombre
                # poco frecuente, no basta: hace falta un cargo en el sindicato
                # (secretaría general, secretaría de…, presidencia) o un segundo
                # dato
                if (dz$estado == "documentado" &&
                    grepl("nombre poco frecuente", dz$motivo) &&
                    is.na(s$cargo_sindical[j]))
                    dz <- list(estado = "ambiguo",
                               motivo = paste0(dz$motivo,
                                               paste0("; pero solo como ",
                                                      "representante en un ",
                                                      "convenio, sin cargo en ",
                                                      "el sindicato ni ",
                                                      "segundo dato")))
                nueva(nombre = n, tipo = "sindicato_cargo",
                      organizacion = s$sindicato[j],
                      cargo = substr(cargo, 1, 300),
                      fecha = s$fecha[j], hasta = NA_character_,
                          nombre_en_fuente = s$nombre_en_fuente[j],
                      literal = s$literal[j], capa = "primaria",
                          estado = dz$estado, motivo = dz$motivo,
                      homonimos_ine = pers$homonimos[i],
                          ente_id = pers$ente_id[i],
                          fuente_id = paste0("TXT:", s$id[j]),
                    url = sprintf("https://www.boe.es/diario_boe/txt.php?id=%s",
                                  s$id[j]))
            }
        }
    }
    # cargo_confianza (personal eventual) y candidato_local (concejales): sin
    # fuente automatizable. La AGE no publica el personal eventual con nombre
    # (Portal de Transparencia: RPT sin nombres); los ficheros de candidatos
    # municipales de infoelectoral.interior.gob.es están tras un reto de
    # Cloudflare y los electos de la JEC solo van en el PDF del BOE, con una
    # homonimia enorme. Solo a mano (notas/plan_metapolitica.md).

    if (!is.null(dm)) filas[[length(filas) + 1]] <- dm
    if (!is.null(au)) filas[[length(filas) + 1]] <- au
    if (!length(filas)) return(NULL)
    d <- unique(do.call(rbind, filas))
    d$cargo[is.na(d$cargo)] <- ""
    d$nombre_en_fuente[is.na(d$nombre_en_fuente)] <- ""
    d <- d[!is.na(d$url), ]
    d <- d[!duplicated(d[, c("nombre", "tipo", "url", "nombre_en_fuente",
                             "cargo")]), ]
    # documentos del BOE: fuente archivada con sha256 (XML ya archivado, o la
    # página txt.php archivada en fuentes/VINCULOS/BOE/txt)
    boe <- grepl("^BOE-", d$fuente_id); txt <- grepl("^TXT:BOE-", d$fuente_id)
    if (guardar && any(boe)) {
        ids <- unique(d$fuente_id[boe])
        fu <- vapply(ids, function(id) {
            rx <- file.path(dir, "BOE", "xml", substr(id, 7, 10),
                            paste0(id, ".xml"))
            if (file.exists(rx)) return(.vin_boe_fuente(con, .vin_boe_doc(rx),
                rx))
            # sin XML (2000 y 2004, de listas_cargar_historicas(): página
            # txt.php o PDF): la fuente que dio de alta esa función
            h <- .LISTAS_HIST[.LISTAS_HIST$id == id, ]
            u <- c(sprintf("https://www.boe.es/diario_boe/txt.php?id=%s", id),
                   if (nrow(h) &&
                       !is.na(h$pdf)) paste0("https://www.boe.es/boe/dias/",
                                             h$pdf))
            f <- vapply(u, function(z) fuente_por_url(con, z), "")
            f <- f[!is.na(f)]
            if (length(f)) f[[1]] else NA_character_
        }, "")
        d$fuente_id[boe] <- fu[d$fuente_id[boe]]
    } else d$fuente_id[boe] <- NA_character_
    if (guardar && any(txt)) {
        ids <- unique(sub("^TXT:", "", d$fuente_id[txt]))
        fu <- vapply(ids, function(id) { r <- .vin_boe_txt(id, dir)
                                         .vin_boe_fuente(con,
                                         .vin_boe_txt_doc(r), r) }, "")
        d$fuente_id[txt] <- fu[sub("^TXT:", "", d$fuente_id[txt])]
    } else d$fuente_id[txt] <- NA_character_
    # lo de los nombres de pila, fuera
    if (guardar) .vin_guardar(con, d, c(pers$nombre, solo_pila))
    rownames(d) <- NULL
    d[order(d$nombre, d$capa, d$tipo, d$fecha), ]
}

# Vínculo descrito por el propio medio: el título del clip pone la sigla tras
# el nombre («Sánchez del Real (Vox)») o la descripción lo presenta con un
# cargo o una militancia («La exdiputada de Podemos critica…», «El que fuera
# jefe de gabinete del presidente del Gobierno…»). Solo la frase que abre la
# descripción, y solo si esa misma frase nombra a la persona con su nombre
# completo («La portavoz de Más Madrid…, Rita Maestre, critica…»): la
# descripción suele presentar primero a otra persona de quien trata la
# noticia («La portavoz del PP, Ester Muñoz, ha restado…» bajo un título de
# Antonio Maestre). Si el título da solo un apellido, no se atribuye nada.
.VIN_PARTIDOS <-
    paste0("PP|Partido Popular|PSOE|Partido Socialista|PSC|Vox|VOX|Podemos|",
           "Sumar|Ciudadanos|Cs|ERC|Junts|PNV|",
                        "EH Bildu|Bildu|IU|Izquierda Unida|Más Madrid|Más ",
                        "País|Compromís|BNG|UPyD|Nuevas Generaciones|",
                        "Juventudes Socialistas|Coalición ",
                        "Canaria|CUP|UPN|Teruel Existe|UCD|CiU|Convergència|",
                        "Frente Amplio")
.VIN_ROLES <-
    paste0("(?:ex)?(?:diputad[oa]|senador[a]?|ministr[oa]|secretari[oa] ",
           "general|portavoz|president[ea]|vicepresident[ea]|",
                     "dirigente|militante|miembro|concejal[a]?|alcalde(?:sa)?|",
                     "eurodiputad[oa]|candidat[oa]|líder|jef[ea] de gabinete|",
                     "asesor[a]?|fundador[a]?|cofundador[a]?|afiliad[oa]|",
                     "consejer[oa]|delegad[oa] del Gobierno)")
# Sindicatos, patronal y empresas públicas que el propio programa puede dar en
# aposición («El secretario general de CCOO, …»). Vínculo «según el propio
# programa». En las empresas públicas
# solo cuentan los cargos de designación, nunca el empleo de periodista.
.VIN_SINDICATOS <-
    paste0("CCOO|Comisiones Obreras|UGT|Unión General de ",
           "Trabajadores|CSIF|CGT|USO|ELA|LAB|CIG|",
                          "SATSE|ANPE|Jucil|AUGC|JUPOL|SUP")
.VIN_PATRONAL <-
    paste0("CEOE|Cepyme|CEPYME|ATA|Foment del Treball|Círculo de ",
           "Empresarios|ASAJA|COAG")
.VIN_EMPRESAS_PUBLICAS <-
    paste0("RTVE|Radiotelevisión Española|Renfe|Adif|Correos|Paradores|SEPI|",
           "Aena|Enaire|Navantia|",
                                 "Hunosa|Tragsa|ICO|Puertos del ",
                                 "Estado|Loterías y Apuestas del ",
                                 "Estado|Agencia EFE|EFE|",
                                 "Telemadrid|Canal Sur|À Punt|EITB|CCMA|",
                                 "Corporació Catalana de Mitjans Audiovisuals")
.VIN_ROLES_DESIGNACION <-
    paste0("(?:ex)?(?:president[ea]|vicepresident[ea]|consejer[oa]|director[a]",
           "? general|",
                                 "administrador[a]? únic[oa]|secretari[oa] ",
                                 "general|consejer[oa] delegad[oa])")
# ¿El nombre va en aposición al cargo («El diputado del PP, Fulano»)? Entre
# el cargo y el nombre solo cabe texto corto sin puntuación (salvo una coma):
# «El diputado del PP ha dicho X, tras lo que Fulana…» habla de otra persona.
.vin_aposicion <- function(frase, cab, pos_n) {
    if (pos_n <= 0 || pos_n < nchar(cab)) return(FALSE)
    hueco <- substr(frase, nchar(cab) + 1, pos_n - 1)
    grepl("^[^,.;:\"«»]{0,70}[,\\s]*$", hueco, perl = TRUE)
}
.vin_descrito_medio <- function(con, pers) {
    p <- .clips_nombres(con)
    if (is.null(p)) return(NULL)
    p <- p[p$nombre %in% pers$nombre, ]
    if (!nrow(p)) return(NULL)
    re_d <- paste0("^(?:El|La)\\s+((?:que fuera\\s+)?", .VIN_ROLES,
                   "\\b[^.;:]{0,80}?\\b(?:de|del|en el|en)\\s+(?:la\\s+)?(",
                   .VIN_PARTIDOS,
                       paste0("|Gobierno(?:\\s+(?:de|del)\\s+(?:la\\s+|",
                              "las\\s+)?\\p{Lu}[\\p{L}-]+(?:\\s+(?:y\\s+)",
                              "?\\p{Lu}[\\p{L}-]+)?)?)\\b)"))
    re_o <- paste0("^(?:El|La)\\s+((?:que fuera\\s+)?(?:", .VIN_ROLES, "|",
                   .VIN_ROLES_DESIGNACION, "|responsable|",
        "dirigente sindical)\\b[^.;:]{0,60}?\\b(?:de|del|en)\\s+(?:la\\s+)?(",
                   .VIN_SINDICATOS, "|", .VIN_PATRONAL, "|",
                       .VIN_EMPRESAS_PUBLICAS, ")\\b)")
    filas <- list()
    for (i in seq_len(nrow(p))) {
        x <- p[i, ]
        if (!grepl("\\s", x$cab)) next
        primera <- sub("([.;:]).*$", "\\1", x$descripcion %||% "")
        m <- regmatches(primera, regexec(re_d, primera, perl = TRUE))[[1]]
        cargo <- org <- NA_character_
        # el cargo y el partido, antes del nombre (en aposición): si el nombre
        # sale antes, el partido es de otra parte de la frase
        pos_n <- regexpr(.sin_tildes(x$nombre), .sin_tildes(primera),
                         fixed = TRUE)
        if (length(m) == 3 && .vin_aposicion(primera, m[1], pos_n)) {
            cargo <- m[2]; org <- m[3]
        }
        else if (length(mo <- regmatches(primera,
                                         regexec(re_o, primera,
                                                 perl = TRUE))[[1]]) == 3 &&
                 .vin_aposicion(primera, mo[1], pos_n) &&
                 (!grepl(paste0("^(?:", .VIN_EMPRESAS_PUBLICAS, ")$"), mo[3],
                         perl = TRUE) ||
                  grepl(paste0("^(?:que fuera\\s+)?", .VIN_ROLES_DESIGNACION,
                               "\\b"), mo[2], perl = TRUE))) {
            cargo <- mo[2]; org <- mo[3]
        }
        else if (grepl(paste0("\\b(?:el|la)\\s+sindicalista\\s+",
                              .sin_tildes(x$nombre)),
                       .sin_tildes(paste(x$titulo, "·", primera)), perl = TRUE,
                           ignore.case = TRUE)) {
            cargo <- "sindicalista"; org <- "sindicato (sin nombrar)"
        }
        else if (!is.na(x$sigla) &&
                 grepl(paste0("^(", .VIN_PARTIDOS, ")$"), x$sigla,
                       perl = TRUE)) {
            cargo <- sprintf("«(%s)» tras el nombre en el título", x$sigla)
            org <- x$sigla
        }
        if (is.na(org)) next
        k <- match(x$nombre, pers$nombre)
        filas[[length(filas) + 1]] <- data.frame(nombre = x$nombre,
                                                 tipo = "descrito_medio",
                                                 organizacion = org,
            cargo = cargo, fecha = x$dia, hasta = NA_character_,
                nombre_en_fuente = x$cab,
            literal = substr(paste(x$titulo, "·", primera), 1, 600),
                capa = "primaria", estado = "documentado",
            motivo = sprintf(paste0("lo dice el propio programa (%s) en su ",
                                    "web: no es un registro oficial"),
                                        x$programa),
            homonimos_ine = pers$homonimos[k], ente_id = pers$ente_id[k],
                fuente_id = NA_character_, url = x$url)
    }
    if (!length(filas)) return(NULL)
    d <- do.call(rbind, filas)
    d[!duplicated(paste(d$nombre, d$organizacion, d$cargo)), ]
}

# Alta idempotente en contertulio_vinculo, con historial de cada fila nueva
.vin_guardar <- function(con, d, nombres = unique(d$nombre)) {
    if (!DBI::dbExistsTable(con, "contertulio_vinculo"))
                            stop(paste0("Falta la migración 022_vinculos.sql: ",
                                        "db_migrar(con)"))
    previo <- .como_conector("vinculos")
    on.exit(.restaurar_usuario(previo), add = TRUE)
    ahora <- .ahora(); n_alta <- 0L
    .transaccion(con, {
        for (k in seq_len(nrow(d))) {
            x <- d[k, ]
            ya <- DBI::dbGetQuery(con, "SELECT id, estado, motivo, organizacion
                FROM contertulio_vinculo
                WHERE nombre = ? AND tipo = ? AND url = ? AND nombre_en_fuente
                    = ? AND cargo = ?",
                                  params = list(x$nombre, x$tipo, x$url,
                                                x$nombre_en_fuente, x$cargo))
            if (nrow(ya)) {
                # regla:vinculos-guardar-v2: la clave única de la
                # tabla no lleva `organizacion`; si el partido de la fila cambia
                # (candidatura corregida por el parser), se actualiza también la
                # organización
                org_cambia <- !identical(ya$organizacion,
                                         if (is.na(x$organizacion))
                                         NA_character_ else x$organizacion)
                if (ya$estado != x$estado || !identical(ya$motivo, x$motivo) ||
                    org_cambia) {
                    DBI::dbExecute(con,
                                   paste0("UPDATE contertulio_vinculo SET ",
                                          "estado = ?, motivo = ?, ",
                                          "organizacion = ?, actualizado_en = ",
                                          "? WHERE id = ?"),
                        params = list(x$estado, x$motivo,
                                      if (is.na(x$organizacion))
                                      NA_character_ else x$organizacion, ahora,
                                      ya$id))
                    .historial(con, "contertulio_vinculo", ya$id, "cambio",
                               list(estado = x$estado, motivo = x$motivo,
                                    organizacion = x$organizacion))
                }
                next
            }
            fila <- c(list(id = nuevo_id("cvi")),
                      as.list(x[c("nombre", "tipo", "organizacion", "cargo",
                                  "fecha", "hasta",
                        "nombre_en_fuente", "literal", "capa", "estado",
                            "motivo", "homonimos_ine", "ente_id", "fuente_id",
                            "url")]),
                      list(creado_por = usuario_actual(), creado_en = ahora,
                           actualizado_en = ahora))
            fila <- lapply(fila,
                           function(v) if (length(v) && is.na(v)) NULL else v)
            .insertar(con, "contertulio_vinculo", fila)
            n_alta <- n_alta + 1L
        }
    })
    # lo que ya no sale con las reglas vigentes, fuera (con historial)
    clave <- function(x) paste(x$nombre, x$tipo, x$url, x$nombre_en_fuente,
                               x$cargo, sep = "\r")
    ya <- DBI::dbGetQuery(con,
                          sprintf(paste0("SELECT id, nombre, tipo, url, ",
                                         "nombre_en_fuente, cargo, ",
                                         "organizacion FROM contertulio_vincul",
                                         "o WHERE nombre IN (%s)"),
                                       paste(rep("?", length(nombres)),
                                             collapse = ",")),
                                             params = as.list(nombres))
    viejo <- ya[!clave(ya) %in% clave(d), ]
    .transaccion(con, for (id in viejo$id) {
        DBI::dbExecute(con, "DELETE FROM contertulio_vinculo WHERE id = ?",
                       params = list(id))
        .historial(con, "contertulio_vinculo", id, "baja",
                   list(motivo = "ya no sale con las reglas vigentes"))
    })
    message(sprintf("VÍNCULOS: %d filas, %d nuevas, %d retiradas", nrow(d),
                    n_alta, nrow(viejo)))
    invisible(n_alta)
}

#' Vínculos guardados de los contertulios, para la exportación
#'
#' @return data.frame nombre, tipo, organizacion, cargo, fecha, hasta,
#'   nombre_en_fuente, capa, estado, motivo, url (todas las filas de
#'   `contertulio_vinculo`), o NULL si la tabla no existe o está vacía.
#' @export
vinculos_resumen <- function(con) {
    if (!DBI::dbExistsTable(con, "contertulio_vinculo")) return(NULL)
    v <- DBI::dbGetQuery(con, "SELECT nombre, tipo, organizacion, cargo, fecha,
            hasta, nombre_en_fuente, capa, estado, motivo, url, ente_id
        FROM contertulio_vinculo
        ORDER BY nombre, fecha")
    if (!nrow(v)) return(NULL)
    v
}

# --- Tipos nuevos (migración 050)
# ---------

# Página txt.php de un documento del BOE (permitida por su robots.txt; el XML
# no), archivada en <dir>/BOE/txt/<año>/<id>.html. Si no está, se descarga con
# pausa. Devuelve la ruta.
.vin_boe_txt <- function(id, dir) {
    ruta <- file.path(dir, "BOE", "txt", substr(id, 7, 10), paste0(id, ".html"))
    .vin_get(sprintf("https://www.boe.es/diario_boe/txt.php?id=%s", id), ruta,
             pausa = 2)
    ruta
}
.vin_boe_txt_doc <- function(ruta) {
    h <- xml2::read_html(ruta)
    tx <- function(xp) { v <- xml2::xml_find_first(h, xp)
                         if (is.na(v))
                         NA_character_ else trimws(xml2::xml_text(v)) }
    pdf <- xml2::xml_attr(xml2::xml_find_first(h, "//li[@class='puntoPDF']/a"),
                          "href")
    list(id = sub("\\.html$", "", basename(ruta)),
         titulo = tx("//h3[@class='documento-tit']"),
         departamento = tx(paste0("//dt[contains(., 'Departamento')]",
                                  "/following-sibling::dd[1]")),
         seccion = tx("//dt[contains(., 'Sección')]/following-sibling::dd[1]"),
         fecha = if (is.na(pdf)) NA_character_ else gsub("/", "-",
             sub("^.*/dias/([0-9]{4}/[0-9]{2}/[0-9]{2})/.*$", "\\1", pdf)),
         texto = gsub("\\s+", " ", tx("//div[@id='textoxslt']")))
}

# Vocales de la Comisión de Radio y Televisión de la Junta Electoral Central:
# un representante designado por cada partido con grupo en el Congreso (art.
# 65.3 LOREG). «Don Rodolfo Irago Fernández (Partido Socialista Obrero
# Español)». Una fila por designación: id, fecha, titulo, nombre, partido,
# literal.
.vin_jec_rtv <- function(dir) {
    r <- .vin_boe_buscar(titulo = "\"Comisión de Radio y Televisión\"",
                         secciones = c("1", "2", "3", "4", "5"), dir = dir,
                         max_paginas = 2)
    ids <- r$id[grepl("(?i)designa", r$titulo, perl = TRUE)]
    do.call(rbind, lapply(ids, function(id) {
        doc <- .vin_boe_txt_doc(.vin_boe_txt(id, dir))
        if (is.na(doc$texto)) return(NULL)
        m <- regmatches(doc$texto,
                        gregexpr(paste0("(?:Don|Doña|D\\.ª|D\\.)\\s+([^()]{5,",
                                        "80}?)\\s*\\(([^)]{2,120})\\)"),
                                            doc$texto, perl = TRUE))[[1]]
        if (!length(m)) return(NULL)
        data.frame(id = id, fecha = doc$fecha, titulo = doc$titulo,
                   nombre = trimws(sub("^(?:Don|Doña|D\\.ª|D\\.)\\s+", "",
                                       sub("\\s*\\(.*$", "", m), perl = TRUE)),
                   partido = sub("^.*\\(([^)]*)\\).*$", "\\1", m), literal = m)
    }))
}

# Expresión regular de un nombre que admite tildes y mayúsculas («Afra Blanco»
# casa con «AFRA BLANCO» o «Áfra Blanco»), con hasta dos apellidos detrás
.vin_re_nombre <- function(n) {
    cl <- c(a = "[aáàä]", e = "[eéèë]", i = "[iíìï]", o = "[oóòö]",
            u = "[uúùü]", n = "[nñ]")
    w <- vapply(.vin_tokens(n)[[1]],
                function(t) paste(vapply(strsplit(t, "")[[1]], function(ch)
        if (ch %in% names(cl)) cl[[ch]] else ch, ""), collapse = ""), "")
    paste0("(?i)\\b(", paste(w, collapse = "\\s+"),
           paste0("(?-i)(?:\\s+(?:de\\s+|del\\s+|de\\s+la\\s+)",
                  "?\\p{Lu}[\\p{L}'’-]+){0,2})"))
}

# Representación sindical en el BOE III (convenios colectivos, comisiones
# negociadoras, acuerdos): la persona sale tras «Por UGT:», «en representación
# de CCOO» o con la sigla entre paréntesis detrás del nombre, y entre la
# cabecera del sindicato y el nombre no hay otra de la parte empresarial o de
# la Administración. Una búsqueda por nombre; se abren como mucho `max_docs`
# documentos de convenios o acuerdos. Devuelve id, fecha, titulo, sindicato,
# nombre_en_fuente, literal (o NULL).
.vin_sindicato_boe <- function(nombre, dir, max_docs = 6) {
    r <- .vin_boe_buscar(doc = sprintf('"%s"', nombre), secciones = "3",
                         dir = dir, max_paginas = 1)
    if (is.null(r) || !nrow(r)) return(NULL)
    r <-
        r[grepl(paste0("(?i)convenio|acuerdo|comisi[oó]n negociadora|plan de ",
                       "igualdad|mesa general|mesa de negociaci"), r$titulo,
                           perl = TRUE), ]
    if (!nrow(r)) return(NULL)
    sind <- paste0("(", .VIN_SINDICATOS, ")")
    re_cab <-
        paste0(paste0("(?i:por|en representaci[oó]n de|representantes? de|por ",
                      "parte de)\\s+(?:(?i:la|el)\\s+)?"),
                     paste0("(?:(?i:central sindical|sindicato|federaci[oó]n|",
                            "confederaci[oó]n)\\s+)?(?:[^:;.]{0,40}?\\s)?\\b"),
                                sind, "\\b")
    re_otra <-
        paste0("(?i)\\bpor\\s+(?:la\\s+|el\\s+|parte\\s+de\\s+la\\s+|",
               "parte\\s+del\\s+)?(?:empresa|parte ",
               "empresarial|representaci[oó]n empresarial|administraci[oó]n|",
               "ministerio|direcci[oó]n|patronal|asociaci[oó]n|organizaci[oó]",
               "n|confederaci[oó]n española|universidad|consejer[ií]a|",
               "ayuntamiento|junta|gobierno)")
    re_n <- .vin_re_nombre(nombre)
    filas <- list()
    for (id in utils::head(r$id, max_docs)) {
        doc <- .vin_boe_txt_doc(.vin_boe_txt(id, dir))
        t <- doc$texto
        if (is.na(t)) next
        m <- gregexpr(re_n, t, perl = TRUE)[[1]]
        if (m[1] < 0) next
        for (k in seq_along(m)) {
            p <- m[k]; nf <- substr(t, p, p + attr(m, "match.length")[k] - 1)
            if (!.vin_coincide(nombre, nf)) next
            antes <- substr(t, max(1, p - 300), p - 1)
            despues <- substr(t, p, p + attr(m, "match.length")[k] + 20)
            org <- NA_character_
            pa <- regmatches(despues,
                             regexec(paste0("^[^()]{0,80}?\\(\\s*", sind,
                                            "\\s*\\)"), despues,
                                     perl = TRUE))[[1]]
            if (length(pa)) org <- pa[2]
            else {
                cab <- gregexpr(re_cab, antes, perl = TRUE)[[1]]
                if (cab[1] > 0) {
                    u <- length(cab)
                    tras <- substr(antes, cab[u] + attr(cab, "match.length")[u],
                                   nchar(antes))
                    if (!grepl(re_otra, tras, perl = TRUE))
                        org <- sub(paste0("^.*\\b", sind, "\\b.*$"), "\\1",
                                   substr(antes, cab[u], cab[u] +
                                          attr(cab, "match.length")[u] - 1),
                                   perl = TRUE)
                }
            }
            if (is.na(org)) next
            # cargo en el sindicato entre la cabecera y el nombre («Por UGT, el
            # Secretario General, …»)
            cs <- regmatches(antes,
                             regexpr(paste0("(?i)(secretari[oa] ",
                                            "general|vicesecretari[oa] ",
                                            "general|secretari[oa] de ",
                                            "[^,.;]{3,60}|president[ea]|",
                                            "portavoz)[^,.;]{0,40},?\\s*$"),
                                                antes, perl = TRUE))
            fecha <- if (!is.na(doc$fecha)) doc$fecha else r$fecha[match(id,
                r$id)]
            filas[[length(filas) + 1]] <- data.frame(id = id, fecha = fecha,
                titulo = substr(doc$titulo, 1, 200), sindicato = org,
                    cargo_sindical = if (length(cs)) trimws(sub(",\\s*$", "",
                        cs)) else NA_character_,
                            nombre_en_fuente = trimws(nf),
                                literal = substr(paste0(antes, despues), 1,
                                                 600))
            break   # una fila por documento
        }
    }
    if (!length(filas)) return(NULL)
    do.call(rbind, filas)
}

# Lo que dice la propia persona en antena (capa «autodeclarado»): el título
# del clip empieza por su nombre completo y la cita dice su afiliación o
# militancia («Afra Blanco estalla…: "No tengo ningún carnet de Pedro Sánchez,
# el único que tengo es el de UGT"»). Se descarta la frase negada («no tengo
# carnet del PSOE»). No es un registro oficial ni cuenta como vínculo
# documentado. Las transcripciones no sirven: no dicen quién habla («voz N»).
.vin_autodeclarado <- function(con, pers) {
    p <- .clips_nombres(con)
    if (is.null(p)) return(NULL)
    p <- p[p$nombre %in% pers$nombre & grepl("\\s", p$cab), ]
    org <- paste0("(", .VIN_PARTIDOS, "|", .VIN_SINDICATOS, ")")
    pats <-
        c(paste0(paste0("(?i:carnet|afiliaci[oó]n)[^\"”»]{0,60}?\\b(?i:el|la)",
                        "\\s+(?i:de|del)\\s+"), org, "\\b"),
              paste0("(?i:carnet)\\s+(?i:de|del)\\s+", org, "\\b"),
              paste0(paste0("(?i:soy|estoy|fui|he sido|era)\\s+(?i:afiliad[oa]",
                            "|militante|miembro)\\s+(?i:a|de|del|en)\\s+(?:(",
                            "?i:la|el)\\s+)?"), org, "\\b"),
              paste0(paste0("(?i:milito|he militado|milité)\\s+en\\s+(?:(?i:",
                            "el|la)\\s+)?"), org, "\\b"))
    filas <- list()
    for (i in seq_len(nrow(p))) {
        x <- p[i, ]
        cita <- regmatches(x$titulo,
                           gregexpr("[\"“«][^\"”»]{5,300}[\"”»]", x$titulo,
                                    perl = TRUE))[[1]]
        for (q in cita) for (re in pats) {
            m <- regmatches(q, regexec(re, q, perl = TRUE))[[1]]
            if (!length(m)) next
            # negación en la misma cláusula que la organización
            hasta_org <- substr(q, 1, regexpr(m[1], q, fixed = TRUE) +
                                nchar(m[1]) - 1)
            clausula <- utils::tail(strsplit(hasta_org, "[,;]")[[1]], 1)
            if (grepl("(?i)\\b(no|ningún|ninguna|nunca|jamás|ni)\\b",
                      sub(paste0(m[2], ".*$"), "", clausula), perl = TRUE)) next
            k <- match(x$nombre, pers$nombre)
            filas[[length(filas) + 1]] <- data.frame(nombre = x$nombre,
                tipo = "autodeclarado", organizacion = m[2],
                cargo = sprintf(paste0("afiliación o militancia que dice la ",
                                       "propia persona en antena: «%s»"),
                                           trimws(gsub("[\"“”«»]", "", q))),
                fecha = x$dia, hasta = NA_character_, nombre_en_fuente = x$cab,
                    literal = substr(paste(x$titulo, "·",
                                           x$descripcion %||% ""), 1, 600),
                capa = "autodeclarado", estado = "documentado",
                motivo = sprintf(paste0("lo dice la propia persona en antena, ",
                                        "según el título del clip de %s: no ",
                                        "es un registro oficial"), x$programa),
                homonimos_ine = pers$homonimos[k], ente_id = pers$ente_id[k],
                    fuente_id = NA_character_, url = x$url)
            break
        }
    }
    if (!length(filas)) return(NULL)
    d <- do.call(rbind, filas)
    d[!duplicated(paste(d$nombre, d$organizacion)), ]
}
