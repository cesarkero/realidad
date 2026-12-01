# =============================================================================
# titulos.R  —  Títulos académicos declarados frente a registros oficiales
#
# Ver notas/plan_titulos.md. Dos registros públicos del Ministerio de Ciencia,
# Innovación y Universidades:
#
# TESEO (base de datos de tesis doctorales, aplicaciones.ciencia.gob.es/teseo)
#   No hay descarga masiva ni conjunto en datos.gob.es: se usa la API pública
#   que sirve al buscador de la propia web (sin registro):
#     POST teseo-rest/api/tesis/filter   búsqueda por autor (JSON)
#     GET  teseo-rest/api/tesis/getPublic/<id>   ficha pública de la tesis
#   Quién se busca (reglas fijas sobre la biografía oficial, tabla trayectoria;
#   se miran todas las entradas salvo las personales):
#     doctorado_declarado  «doctor/doctora/doctorado/Ph.D./tesis doctoral»,
#                          quitando antes «honoris causa», «colegio de
#                          doctores», «contratado doctor», «ayudante doctor»
#                          y los cursos de doctorado;
#     plaza_universitaria  plaza que exige el doctorado (la regla de peldaño 5
#                          de modelo/trayectoria/formacion.csv);
#     cursos_doctorado     solo cursos, programa o estudios de doctorado.
#   Cómo se busca: por los apellidos del nombre del Congreso («Apellidos,
#   Nombre»), sin conectores («y», «i»). TESEO busca por subcadena y sin
#   tildes, y recoge el autor en los dos órdenes (las fichas antiguas ponen
#   primero los apellidos), así que una consulta cubre ambos. Si los apellidos
#   dan más de 2.000 tesis, se busca por «Nombre Apellidos» y «Apellidos
#   Nombre». Si no dan ninguna, por nombre y primer apellido.
#   Cuándo es suya (letra a letra, sin tildes, guiones ni partículas):
#     nombre_completo  el autor es exactamente nombre + apellidos (en
#                      cualquiera de los dos órdenes);
#     parcial          mismos apellidos y un nombre compatible (inicial, o un
#                      nombre compuesto del que falta una parte), o mismo
#                      nombre y solo el primer apellido. Más débil.
#   Una tesis leída antes de los 22 años de la persona (año de nacimiento de
#   la ficha oficial o, si no, de Wikidata) es de un homónimo y no se guarda.
#   «No encontrada» no es «falso»: TESEO recoge las tesis leídas en España
#   desde 1976 (con lagunas), no las extranjeras, y el nombre puede figurar de
#   otra forma.
#
# RUCT (Registro de Universidades, Centros y Títulos, educacion.gob.es/ruct)
#   Formulario público de consulta de estudios (HTML, Struts). Para cada
#   máster o grado declarado con una universidad española reconocible se
#   buscan los títulos oficiales de esa universidad cuya denominación contiene
#   la palabra más distintiva de la declarada (histórico incluido) y se
#   comparan las palabras. De la ficha del título coincidente: fechas de
#   verificación, autorización y BOE, extinción, créditos y centros.
#   Las licenciaturas y diplomaturas anteriores a Bolonia figuran en el RUCT
#   como catálogo («Varias Universidades»), sin fecha por universidad: no se
#   comparan. Un máster que no está en el RUCT suele ser un título propio.
#
# Todo se archiva en fuentes/TITULOS/ con su sha256; cada tesis o título
# coincidente es una fuente (alta_fuente). Reanudable: una persona (TESEO) o
# un título declarado (RUCT) ya consultado no se repite salvo `rehacer`.
#
# API pública:
#   titulos_teseo()     →  tesis doctorales de quienes declaran un doctorado
#   titulos_ruct()      →  másteres y grados oficiales declarados
#   titulos_persona()   →  lo publicable de una persona (para la ficha)
#   titulos_resumen()   →  cobertura y resultados
# =============================================================================

.TESEO_API <- "https://aplicaciones.ciencia.gob.es/teseo-rest/api"
.TESEO_FICHA <- "https://aplicaciones.ciencia.gob.es/teseo/#/tesis/%s"
.RUCT <- "https://www.educacion.gob.es/ruct"
.TESEO_MAX <- 2000L # tesis por consulta de apellidos antes de afinar
.TESEO_DESDE <- 1976L # cobertura de TESEO

# Partículas y conectores que no cuentan al comparar nombres
.TIT_PARTICULAS <- c(
    "de", "del", "la", "las", "los", "el", "y", "i", "e", "da", "das", "do",
    "dos", "d", "l"
)

# Universidades extranjeras o países citados junto a un doctorado: TESEO no
# recoge esas tesis (solo explica una ausencia, no decide nada)
.TIT_EXTRANJERA <- paste0(
    "(?i)\\b(par[ií]s|sorbon|bolonia|bologna|roma|florencia|lovaina|louvain|",
    "bruselas|",
    "ginebra|lausana|friburgo|m[uú]nich|heidelberg|berl[ií]n|bonn|colonia|",
    "viena|lisboa|coimbra|oporto|",
    "londres|london|oxford|cambridge|edimburgo|manchester|harvard|yale|",
    "stanford|columbia|berkeley|",
    "princeton|cornell|chicago|georgetown|boston|nueva york|new ",
    "york|new school|toulouse|tolosa|burdeos|",
    "montpellier|estrasburgo|grenoble|lyon|nanterre|amsterdam|leiden|utrecht|",
    "m[eé]xico|buenos ",
    "aires|", "estados unidos|ee\\.? ?uu|u\\.?s\\.?a|reino ",
    "unido|francia|italia|alemania|b[eé]lgica|suiza|portugal|",
    "holanda|pa[ií]ses bajos|canad[aá]|argentina|chile|venezuela|colombia|",
    "cuba|mosc[uú]|rusia|europeo de florencia)\\b"
)

# Siglas de universidades españolas → palabras de su nombre oficial. Fuera
# las ambiguas (UPV: País Vasco o Politècnica de València; UA, UM, US, UV)
.TIT_SIGLAS <- c(
    ucm = "complutense", uam = "autonoma madrid",
    uned = "nacional educacion distancia",
    upm = "politecnica madrid", uc3m = "carlos iii", urjc = "rey juan carlos",
    ub = "barcelona", uab = "autonoma barcelona", upf = "pompeu fabra",
    upc = "politecnica catalunya",
    ehu = "pais vasco", usc = "santiago compostela",
    ugr = "granada", uma = "malaga", uca = "cadiz", uco = "cordoba",
    ujaen = "jaen", uhu = "huelva", ual = "almeria", ull = "laguna",
    ulpgc = "palmas gran canaria", uib = "illes balears",
    uclm = "castilla mancha",
    uah = "alcala", usal = "salamanca", uva = "valladolid", ule = "leon",
    uniovi = "oviedo", unican = "cantabria", unizar = "zaragoza",
    uz = "zaragoza",
    unav = "navarra", upna = "publica navarra", umh = "miguel hernandez",
    uji = "jaume", upct = "politecnica cartagena",
    udc = "coruna", uvigo = "vigo", unex = "extremadura", uex = "extremadura",
    udl = "lleida", udg = "girona", urv = "rovira virgili",
    uimp = "menendez pelayo", ceu = "ceu", uned_ = "uned"
)

# --- Utilidades ---------------------------------------------------------------

# Petición educada: reintenta errores de red (el RUCT corta conexiones de vez
# en cuando), 429 y 5xx. Devuelve la respuesta o NULL.
.tit_peticion <- function(req, intentos = 6) {
    req <- req |>
        httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_timeout(120) |>
        httr2::req_error(is_error = function(r) FALSE)
    for (k in seq_len(intentos)) {
        r <- tryCatch(httr2::req_perform(req), error = function(e) e)
        if (inherits(r, "error") || (httr2::resp_status(r) < 400 &&
            !length(httr2::resp_body_raw(r)))) {
            Sys.sleep(min(5 * k, 60))
            next
        }
        st <- httr2::resp_status(r)
        if (st < 400) return(r)
        if (st == 429 || st >= 500) {
            ra <- suppressWarnings(
                as.numeric(httr2::resp_header(r, "Retry-After"))
            )
            Sys.sleep(if (!is.na(ra)) min(ra + 1, 900) else 20 * k)
            next
        }
        message("HTTP ", st, " en ", req$url)
        return(NULL)
    }
    NULL
}

# Guarda el cuerpo crudo y devuelve ruta relativa y sha256
.tit_archivar <- function(raw, ruta) {
    dir.create(dirname(ruta), showWarnings = FALSE, recursive = TRUE)
    writeBin(raw, ruta)
    list(ruta = ruta, sha = digest::digest(file = ruta, algo = "sha256"))
}

# Texto comparable: minúsculas, sin tildes ni signos
.tit_plano <- function(x) {
    x <- tolower(ifelse(is.na(x), "", x))
    x <- gsub("\\bm\\.?\\s*[ªa]\\.?(?=\\s|$)", "maria ", x, perl = TRUE)
    x <- gsub("ª|º", "", x)
    x <- iconv(x, "UTF-8", "ASCII//TRANSLIT", sub = "")
    trimws(gsub("\\s+", " ", gsub("[^a-z0-9 ]", " ", x)))
}

# Palabras de un nombre sin partículas
.tit_tokens <- function(x) {
    t <- strsplit(.tit_plano(x), " ", fixed = TRUE)[[1]]
    t[nzchar(t) & !t %in% .TIT_PARTICULAS]
}

# ¿Son compatibles dos listas de nombres de pila? Una puede ser el principio
# de la otra («José» / «José Luis») y una inicial vale por su nombre.
.tit_nombres_compatibles <- function(a, b) {
    if (!length(a) || !length(b)) return(FALSE)
    n <- min(length(a), length(b))
    all(vapply(seq_len(n), function(k) {
        x <- a[k]
        y <- b[k]
        x == y || (
            nchar(
                x
            ) == 1 && startsWith(y, x)) || (nchar(y) == 1 && startsWith(x, y))
    }, logical(1)))
}

# Coincidencia entre la persona (nombre y apellidos) y el autor de una tesis
.tit_coincidencia <- function(n, a, autor) {
    r <- .tit_tokens(autor)
    if (!length(r) || !length(n) || !length(a)) return(NA_character_)
    if (identical(r, c(n, a)) || identical(r, c(a, n)))
        return("nombre_completo")
    la <- length(a)
    lr <- length(r)
    if (lr > la) {
        if (identical(r[seq_len(la)], a) &&
            .tit_nombres_compatibles(n, r[-seq_len(la)])) return("parcial")
        if (identical(r[(lr - la + 1):lr], a) &&
            .tit_nombres_compatibles(n, r[seq_len(lr - la)])) return("parcial")
    }
    if (la >= 2 && (identical(r, c(n, a[1])) || identical(r, c(a[1], n))))
        return("parcial")
    NA_character_
}

# Fecha dd/mm/aaaa → aaaa-mm-dd
.tit_fecha <- function(x) {
    x <- trimws(x %||% NA_character_)
    if (is.na(x) || !grepl("^\\d{1,2}/\\d{1,2}/\\d{4}$", x))
        return(NA_character_)
    p <- as.integer(strsplit(x, "/", fixed = TRUE)[[1]])
    sprintf("%04d-%02d-%02d", p[3], p[2], p[1])
}

# Fuente de un documento oficial: la crea o devuelve la que ya hay
.tit_fuente <- function(con, url, titulo, fecha, arch, via, notas) {
    ya <- DBI::dbGetQuery(
        con, "SELECT id FROM fuente WHERE url_original = ?", params = list(url)
    )$id
    if (length(ya)) return(ya[1])
    alta_fuente(con,
        tipo = "documento_oficial", url_original = url, descubierto_via = via,
        titulo = titulo, fecha_publicacion = if (is.na(fecha)) NULL else fecha,
        fecha_captura = .ahora(), sha256 = arch$sha, ruta_archivo = arch$ruta,
        notas = notas
    )
}

# Año de nacimiento: ficha oficial y, si no hay, Wikidata (nacimiento_anio())
.tit_nacimiento <- function(con) {
    n <- nacimiento_anio(con)
    stats::setNames(n$anio, n$ente_id)
}

# --- Quién declara un doctorado ----------------------------------------------

.RE_DOCTOR <- "(?i)\\bdoctor(a|es|ad[oa])?\\b|\\bph\\.? ?d\\b|tesis doctoral"
.RE_NO_DOCTOR <- paste0(
    "(?i)doctor(a|es)?\\s*[\"«“]?\\s*honoris\\s+causa[\"»”]?|honoris\\s+causa|",
    "colegio( oficial)?( de)? doctores|contratad[oa]\\s+doctor[a]?|",
    "ayudante\\s+doctor[a]?"
)
.RE_CURSOS <- paste0(
    "(?i)(cursos?|programa|estudios|periodo|per[ií]odo|a[ñn]o|asignaturas)\\s+",
    "(monogr[aá]ficos\\s+)?(de(l)?\\s+)?doctorado|doctorand[oa]|",
    "cursando\\s+(el\\s+)?doctorado|",
    "(realizando|preparando|elaborando|redactando)\\s+(la\\s+|su\\s+)?tesis|",
    "tesis\\s+doctoral\\s+en\\s+(curso|elaboraci|preparaci|realizaci)|",
    "doctorado\\s+en\\s+curso"
)

#' Personas que declaran un doctorado en su biografía oficial
#'
#' Reglas fijas (ver cabecera de R/titulos.R). Mira todas las entradas de la
#' trayectoria salvo las personales.
#' @param reglas Reglas de `modelo/trayectoria/formacion.csv` (peldaño 5).
#' @return data.frame ente_id, motivo, textos (lista), anios (años citados).
#' @export
titulos_doctorados <- function(con, reglas = trayectoria_reglas_formacion(
                                   file.path(
                                       getOption("realidad.raiz", "."),
                                       "modelo/trayectoria/formacion.csv"
                                   )
                               )) {
    t <- DBI::dbGetQuery(
        con,
        paste0("SELECT ente_id, texto_literal, anios FROM trayectoria WHERE ",
                "ambito <> 'personal'")
    )
    plaza_re <- reglas$patron[reglas$peldano == 5 & grepl(
        "^Plaza", reglas$nota
    )]
    plaza <- Reduce(
        `|`,
        lapply(
            plaza_re,
            function(p) grepl(
                p, t$texto_literal, perl = TRUE, ignore.case = TRUE
            )
        ),
        rep(FALSE, nrow(t))
    )
    cursos <- grepl(.RE_CURSOS, t$texto_literal, perl = TRUE)
    limpio <- gsub(
        .RE_CURSOS, " ", gsub(.RE_NO_DOCTOR, " ", t$texto_literal, perl = TRUE),
        perl = TRUE
    )
    declarado <- grepl(.RE_DOCTOR, limpio, perl = TRUE) |
        Reduce(`|`, lapply(
            reglas$patron[reglas$peldano == 5 & !grepl("^Plaza", reglas$nota)],
            function(p) grepl(p, limpio, perl = TRUE, ignore.case = TRUE)
        ), rep(FALSE, nrow(t)))
    t$motivo <- ifelse(
        declarado, "doctorado_declarado", ifelse(plaza, "plaza_universitaria",
            ifelse(
                cursos & grepl(.RE_DOCTOR, t$texto_literal, perl = TRUE),
                "cursos_doctorado", NA
            )
        )
    )
    t <- t[!is.na(t$motivo), ]
    if (!nrow(t))
        return(data.frame(ente_id = character(0), motivo = character(0)))
    rango <- c(
        doctorado_declarado = 1, plaza_universitaria = 2, cursos_doctorado = 3
    )
    g <- split(t, t$ente_id)
    do.call(rbind, lapply(g, function(x) {
        m <- names(rango)[min(rango[x$motivo])]
        x <- x[x$motivo == m, ]
        data.frame(
            ente_id = x$ente_id[1], motivo = m,
            textos = I(list(unique(x$texto_literal))),
            anios = paste(stats::na.omit(x$anios), collapse = ";")
        )
    }))
}

# --- TESEO --------------------------------------------------------------------

# Una consulta por autor, todas las páginas (hasta `tope`). Cachea en disco.
.teseo_buscar <- function(texto, ruta, tope, pausa, refrescar) {
    pag <- 0L
    contenido <- list()
    total <- 0L
    rutas <- character(0)
    shas <- character(0)
    repeat {
        f <- sub("\\.json$", sprintf("_p%d.json", pag), ruta)
        if (!file.exists(f) || refrescar) {
            r <- .tit_peticion(
                httr2::request(paste0(.TESEO_API, "/tesis/filter")) |>
                    httr2::req_url_query(
                        orderBy = "autor_search", page = pag, size = 500,
                        sort = "desc"
                    ) |>
                    httr2::req_headers(Accept = "application/json") |>
                    httr2::req_body_json(
                        list(
                            autor = texto, mencion = list(),
                            universidad = list()
                        )
                    )
            )
            if (is.null(r))
                stop("TESEO no responde a la búsqueda «", texto, "»")
            .tit_archivar(httr2::resp_body_raw(r), f)
            Sys.sleep(pausa)
        }
        j <- jsonlite::fromJSON(f, simplifyVector = FALSE)
        rutas <- c(rutas, f)
        shas <- c(shas, digest::digest(file = f, algo = "sha256"))
        total <- as.integer(j$totalElements %||% 0L)
        contenido <- c(contenido, j$content)
        if (total > tope || isTRUE(j$last) || !length(j$content)) break
        pag <- pag + 1L
    }
    list(
        total = total, contenido = contenido, rutas = rutas, shas = shas,
        texto = texto
    )
}

# Ficha pública de una tesis por su código TESEO (JSON), cacheada. Una ficha
# vacía (código desconocido) no se guarda.
.teseo_ficha <- function(id, dir, pausa, refrescar) {
    f <- file.path(dir, "tesis", paste0(id, ".json"))
    if (!file.exists(f) || refrescar) {
        r <- .tit_peticion(
            httr2::request(sprintf("%s/tesis/getPublic/%s", .TESEO_API, id)) |>
                httr2::req_headers(Accept = "application/json")
        )
        if (is.null(r)) return(NULL)
        if (
            is.null(
                jsonlite::fromJSON(rawToChar(httr2::resp_body_raw(r)))$codigo
        )) return(NULL)
        .tit_archivar(httr2::resp_body_raw(r), f)
        Sys.sleep(pausa)
    }
    list(
        ruta = f, sha = digest::digest(file = f, algo = "sha256"),
        json = jsonlite::fromJSON(f, simplifyVector = FALSE)
    )
}

# Nombres de una rama de personasCargo (cualquier profundidad)
.teseo_nombres <- function(x) {
    if (is.null(x)) return(character(0))
    if (!is.null(x$nombreCompleto)) return(x$nombreCompleto)
    if (is.list(x)) return(unlist(lapply(x, .teseo_nombres), use.names = FALSE))
    character(0)
}

# ¿La universidad de la tesis es la que cita la biografía? 1 / 0 / NA
.tit_universidad_coincide <- function(universidad, textos) {
    txt <- .tit_plano(paste(textos, collapse = " "))
    cita <- grepl(
        "universi|\\bu[a-z]{1,4}\\b|escuela tecnica|e t s|politecnica", txt
    )
    if (!cita || is.na(universidad) || !nzchar(universidad)) return(NA_integer_)
    # «(Estudi General)», «/Euskal Herriko…»
    universidad <- sub("\\s*(\\(.*\\)|/.*)$", "", universidad)
    clave <- setdiff(
        .tit_tokens(universidad),
        c("universidad", "universitat", "universidade", "unibertsitatea")
    )
    pal <- strsplit(txt, " ", fixed = TRUE)[[1]]
    # todas las palabras de su nombre, o las dos primeras si tiene tres o más
    # («Miguel Hernández» por «Miguel Hernández de Elche»)
    if (length(clave) && (all(clave %in% pal) || (length(clave) >= 3 &&
        all(clave[1:2] %in% pal)))) return(1L)
    sig <- names(.TIT_SIGLAS)[vapply(
        .TIT_SIGLAS, function(s) all(strsplit(s, " ")[[1]] %in% clave),
        logical(1)
    )]
    if (length(intersect(sub("_$", "", sig), pal))) return(1L)
    # «Universidad de Madrid» / «Universidad Central»: la Complutense antes de
    # 1970
    if ("complutense" %in% clave &&
        grepl("universidad (central|de madrid)", txt)) return(1L)
    0L
}

#' Tesis doctorales en TESEO de quienes declaran un doctorado
#'
#' Para cada persona que declara un doctorado (o una plaza que lo exige, o
#' cursos de doctorado; ver [titulos_doctorados()]) busca en TESEO por su
#' nombre del Congreso y guarda las tesis cuyo autor coincide (reglas en la
#' cabecera de R/titulos.R), con la ficha pública archivada y registrada como
#' fuente. Deja una fila por persona en `titulo_teseo_consulta`, también si no
#' hay nada: «no encontrada» no es «falso».
#'
#' @param personas ids de ente; `NULL` = todas las que declaran un doctorado.
#' @param dir Carpeta de las respuestas archivadas.
#' @param pausa Segundos entre peticiones.
#' @param rehacer Volver a evaluar personas ya consultadas (reutiliza lo
#'   descargado salvo `refrescar = TRUE`).
#' @param max_personas Parar tras N personas (para ir por tandas).
#' @return data.frame por persona (invisible).
#' @export
titulos_teseo <-
    function(con, personas = NULL, dir = "fuentes/TITULOS/teseo", pausa = 1.5,
             rehacer = FALSE, refrescar = FALSE,
             max_personas = Inf) {
        dir.create(
            file.path(dir, "busqueda"), showWarnings = FALSE, recursive = TRUE
        )
        doc <- titulos_doctorados(con)
        if (!is.null(personas)) doc <- doc[doc$ente_id %in% personas, ]
        if (!rehacer) {
            ya <- DBI::dbGetQuery(
                con, "SELECT ente_id FROM titulo_teseo_consulta"
            )$ente_id
            doc <- doc[!doc$ente_id %in% ya, ]
        }
        if (is.finite(max_personas)) doc <- utils::head(doc, max_personas)
        if (!nrow(doc)) {
            message("TESEO: nada pendiente")
            return(invisible(NULL))
        }

        nombres <- DBI::dbGetQuery(
            con, "SELECT ente_id, valor
                FROM ente_identificador
                WHERE sistema = 'congreso_diputado' AND valor LIKE '%,%'"
        )
        canon <- DBI::dbGetQuery(
            con, "SELECT id ente_id, nombre FROM ente WHERE tipo = 'persona'"
        )
        nac <- .tit_nacimiento(con)
        # personas de la base con el mismo nombre normalizado (homónimos
        # internos)
        un <- nombres[!duplicated(nombres$ente_id), ]
        clave_n <- vapply(
            un$valor,
            function(v) paste(
                sort(.tit_tokens(sub(",", " ", v))), collapse = " "
            ),
            ""
        )
        homonimos <- un$ente_id[clave_n %in% clave_n[duplicated(clave_n)]]

        res <- vector("list", nrow(doc))
        for (i in seq_len(nrow(doc))) {
            id <- doc$ente_id[i]
            textos <- doc$textos[[i]]
            v <- nombres$valor[nombres$ente_id == id]
            if (length(v)) {
                v <- v[1]
                a <- .tit_tokens(sub(",.*$", "", v))
                n <- .tit_tokens(sub("^[^,]*,", "", v))
            } else {
                v <- canon$nombre[canon$ente_id == id][1]
                tk <- .tit_tokens(v)
                if (length(tk) < 2) next
                a <- utils::tail(tk, min(2, length(tk) - 1))
                n <- utils::head(tk, length(tk) - length(a))
            }
            if (!length(a) || !length(n)) next
            base <- file.path(dir, "busqueda", id)
            # 1) apellidos; 2) si hay demasiadas, nombre completo en los dos
            #   órdenes;
            # 3) si no hay ninguna, nombre y primer apellido
            bs <- list(
                .teseo_buscar(
                    paste(a, collapse = " "), paste0(base, "_ap.json"),
                    .TESEO_MAX, pausa, refrescar
                )
            )
            if (bs[[1]]$total > .TESEO_MAX) {
                bs <- list(
                    .teseo_buscar(
                        paste(c(n, a), collapse = " "),
                        paste0(base, "_na.json"), .TESEO_MAX, pausa, refrescar
                    ),
                    .teseo_buscar(
                        paste(c(a, n), collapse = " "),
                        paste0(base, "_an.json"), .TESEO_MAX, pausa, refrescar
                    )
                )
            } else if (bs[[1]]$total == 0 && length(a) >= 2) {
                bs <- c(bs, list(.teseo_buscar(
                    paste(c(n, a[1]), collapse = " "), paste0(base, "_n1.json"),
                    .TESEO_MAX, pausa, refrescar
                )))
            }
            regs <- do.call(c, lapply(bs, `[[`, "contenido"))
            regs <- regs[!duplicated(
                vapply(regs, function(r) as.character(r$id %||% NA), "")
            )]
            coin <- vapply(
                regs, function(r) .tit_coincidencia(n, a, r$autor %||% ""), ""
            )
            sel <- regs[!is.na(coin)]
            coin <- coin[!is.na(coin)]
            if (any(coin == "nombre_completo")) {
                sel <- sel[coin == "nombre_completo"]
                coin <- coin[coin == "nombre_completo"]
            }
            sel <- utils::head(sel, 10)
            coin <- utils::head(coin, 10)

            anio_nac <- unname(nac[id])
            descartadas <- 0L
            filas <- list()
            for (k in seq_along(sel)) {
                cod <- sel[[k]]$codigo %||% NA_character_
                if (is.na(cod)) next
                fi <- .teseo_ficha(cod, dir, pausa, refrescar)
                if (is.null(fi)) next
                j <- fi$json
                fecha <- .tit_fecha(j$fecLectura)
                anio <- suppressWarnings(as.integer(substr(fecha, 1, 4)))
                if (is.na(anio))
                    anio <- suppressWarnings(as.integer(sel[[k]]$anio))
                edad <- if (length(anio_nac) && !is.na(anio_nac) &&
                    !is.na(anio)) anio - anio_nac else NA_integer_
                if (!is.na(edad) && edad < 22) {
                    descartadas <- descartadas + 1L
                    next
                }
                pc <- j$personasCargo
                trib <- c(
                    if (length(p <- .teseo_nombres(pc$presidente)))
                        paste0("Presidente: ", paste(p, collapse = ", ")),
                    if (length(p <- .teseo_nombres(pc$secretario)))
                        paste0("Secretario: ", paste(p, collapse = ", ")),
                    if (length(p <- .teseo_nombres(pc$vocales)))
                        paste0("Vocales: ", paste(p, collapse = ", "))
                )
                univ <- j$universidadMatriculacion$nombreUniv %||%
                    sel[[k]]$universidad %||% NA_character_
                titulo <- j$nomTitulo %||% sel[[k]]$nomTitulo %||% NA_character_
                if (is.na(titulo)) next
                url_api <- sprintf("%s/tesis/getPublic/%s", .TESEO_API, cod)
                fu <- .tit_fuente(
                    con, url_api, paste0("TESEO: ", titulo), fecha, fi,
                    "teseo:busqueda_autor",
                    paste0("Ficha pública de la tesis doctoral en TESEO ",
                            "(Ministerio de Ciencia, Innovación y ",
                            "Universidades)")
                )
                filas[[length(filas) + 1]] <- data.frame(
                    ente_id = id,
                    teseo_id = as.integer(
                        sel[[k]]$id
                    ), codigo = j$codigo %||% sel[[k]]$codigo %||%
                        NA_character_,
                    coincidencia = coin[k],
                    autor_registro = c(
                        .teseo_nombres(pc$autor), sel[[k]]$autor, ""
                    )[1],
                    titulo = titulo, universidad = univ,
                    centro = j$centro$nombreCentro %||% NA_character_,
                    departamento = j$nombreDepartamento %||% NA_character_,
                    programa = j$programaDoctorado$descEstudio %||%
                        NA_character_,
                    fecha_lectura = fecha, anio = anio,
                    directores = paste(
                        c(
                            .teseo_nombres(pc$directores),
                            .teseo_nombres(pc$codirectores)
                        ),
                        collapse = "; "
                    ),
                    tribunal = paste(trib, collapse = "; "),
                    calificacion = j$calificacion$nomRama %||% NA_character_,
                    campo = j$campoEstudio$descripcion %||%
                        sel[[k]]$campoEstudioAsString %||% NA_character_,
                    universidad_coincide = .tit_universidad_coincide(
                        univ, textos
                    ),
                    edad_lectura = edad,
                    url = sprintf(.TESEO_FICHA, j$codigo %||% sel[[k]]$codigo),
                    fuente_id = fu, ruta_json = fi$ruta, sha256_json = fi$sha
                )
            }
            filas <- do.call(rbind, filas)
            nc <- if (is.null(filas)) 0L else sum(
                filas$coincidencia == "nombre_completo"
            )
            resultado <-
                if (nc == 1)
                    "encontrada" else if (nc >=
                    2) "varias" else if (!is.null(filas) &&
                    nrow(filas)) "solo_parcial" else "no_encontrada"

            nota <- character(0)
            if (length(a) < 2)
                nota <- c(
                    nota,
                    paste0("un solo apellido en el nombre del Congreso: más ",
                            "homónimos posibles")
                )
            if (id %in% homonimos)
                nota <- c(nota, "otra persona de la base se llama igual")
            if (
                grepl(
                    .TIT_EXTRANJERA, paste(textos, collapse = " "), perl = TRUE
                ))
                nota <- c(
                    nota,
                    paste0("la biografía cita una universidad o un país ",
                            "extranjero: TESEO solo recoge tesis leídas en ",
                            "España")
                )
            yy <- suppressWarnings(as.integer(unlist(regmatches(
                paste(textos, collapse = " "),
                gregexpr("\\b(19|20)\\d{2}\\b", paste(textos, collapse = " "))
            ))))
            if (length(yy) && max(yy) < .TESEO_DESDE)
                nota <- c(
                    nota,
                    sprintf(
                        paste0(
                            "la biografía da el año %d: anterior a la ",
                            "cobertura de TESEO (%d)"
                        ),
                        max(yy), .TESEO_DESDE
                    )
                )
            else if (!length(yy) && length(anio_nac) && !is.na(anio_nac) &&
                anio_nac < 1946)
                nota <- c(
                    nota,
                    sprintf(
                        paste0(
                            "nació en %d: un doctorado anterior a %d ",
                            "puede no estar en TESEO"
                        ),
                        anio_nac, .TESEO_DESDE
                    )
                )
            if (descartadas)
                nota <- c(
                    nota,
                    sprintf(
                        paste0(
                            "%d tesis con el mismo nombre leídas antes de ",
                            "sus 22 años (homónimo): no se guardan"
                        ),
                        descartadas
                    )
                )
            if (doc$motivo[i] == "cursos_doctorado")
                nota <- c(
                    nota,
                    paste0("la biografía cita cursos de doctorado, no el ",
                            "título de doctor")
                )
            if (doc$motivo[i] == "plaza_universitaria")
                nota <- c(
                    nota,
                    paste0("la biografía cita una plaza que exige el ",
                            "doctorado, no el título")
                )

            rutas <- unlist(lapply(bs, `[[`, "rutas"))
            shas <- unlist(lapply(bs, `[[`, "shas"))
            .transaccion(con, {
                DBI::dbExecute(
                    con,
                    paste0(
                        "DELETE FROM titulo_tesis WHERE ente_id = ? AND ",
                        "estado = 'candidata'"
                    ),
                    params = list(id)
                )
                if (!is.null(filas) && nrow(filas)) {
                    ya <- DBI::dbGetQuery(
                        con,
                        "SELECT teseo_id FROM titulo_tesis WHERE ente_id = ?",
                        params = list(id)
                    )$teseo_id
                    filas <- filas[!filas$teseo_id %in% ya, ]
                    if (nrow(filas)) {
                        filas$id <- vapply(
                            seq_len(nrow(filas)), function(k) nuevo_id("tes"),
                            ""
                        )
                        filas$estado <- "candidata"
                        filas$descubierto_en <- .ahora()
                        DBI::dbAppendTable(con, "titulo_tesis", filas)
                    }
                }
                DBI::dbExecute(
                    con, "INSERT OR REPLACE INTO titulo_teseo_consulta
                            (ente_id, motivo, textos, nombre_consulta,
                            consultas, resultados, resultado, nota, ruta_json,
                            sha256_json, consultado_en)
                        VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
                    params = list(
                        id, doc$motivo[i],
                        as.character(jsonlite::toJSON(textos)), v,
                        as.character(
                            jsonlite::toJSON(vapply(bs, `[[`, "", "texto"))
                        ),
                        sum(vapply(bs, `[[`, 0L, "total")), resultado,
                        if (length(nota))
                            paste(nota, collapse = "; ") else NA_character_,
                        paste(rutas, collapse = ";"),
                        paste(shas, collapse = ";"), .ahora()
                    )
                )
                .historial(
                    con, "titulo_teseo_consulta", id, "titulos_teseo",
                    list(
                        resultado = resultado,
                        tesis = if (is.null(filas)) 0L else nrow(filas)
                    )
                )
            })
            res[[i]] <- data.frame(
                ente_id = id, motivo = doc$motivo[i], resultado = resultado
            )
            if (i %% 25 == 0)
                message(sprintf("TESEO: %d de %d personas", i, nrow(doc)))
        }
        res <- do.call(rbind, res)
        if (!is.null(res)) message(
            "TESEO: ", nrow(res), " personas · ",
            paste(
                names(table(res$resultado)), table(res$resultado),
                sep = " ", collapse = " · "
            )
        )
        invisible(res)
    }

# --- RUCT ---------------------------------------------------------------------

# Palabras que no distinguen una denominación
.RUCT_VACIAS <- c(
    .TIT_PARTICULAS, "en", "para", "a", "por", "con", "sobre", "su", "sus",
    "al", "o", "u", "master", "masters", "maestria", "universitario",
    "universitaria", "oficial", "grado", "graduado", "graduada",
    "interuniversitario", "europeo", "profesional", "propio",
    "titulo", "estudios", "mba", "of", "in", "and", "the", "arts", "science"
)

# Corta la biografía en tramos que empiezan por un título
.RE_RUCT_CORTE <- paste0(
    "(?i);|\\.\\s+(?=[A-ZÁÉÍÓÚ])|(?=\\b(licenciad[oa]|licenciatura|",
    "diplomad[oa]|diplomatura|",
    "doctor[a]?|doctorado|m[áa]ster|master|grado ",
    "en|graduad[oa]|postgrado|posgrado|",
    "curso|cursos|programa|ingenier[oa]|experto|especialista)\\b)"
)
.RE_RUCT_TITULO <- "(?i)^\\s*(m[áa]ster|master|grado en|graduad[oa] en)\\b"

# Universidades del formulario del RUCT (código → nombre), archivado
.ruct_universidades <- function(dir, pausa, refrescar) {
    f <- file.path(dir, "consultaestudios.html")
    if (!file.exists(f) || refrescar) {
        r <- .tit_peticion(
            httr2::request(paste0(.RUCT, "/consultaestudios?actual=estudios"))
        )
        if (is.null(r)) stop("El RUCT no responde")
        .tit_archivar(httr2::resp_body_raw(r), f)
        Sys.sleep(pausa)
    }
    h <- xml2::read_html(f, encoding = "ISO-8859-15")
    op <- xml2::xml_find_all(
        h, "//select[@id='codigoUniversidad']/option[@value!='']"
    )
    u <- data.frame(
        codigo = xml2::xml_attr(op, "value"),
        nombre = trimws(xml2::xml_text(op))
    )
    u <- u[grepl("^Universi|Mondrag|IE Univ|ESIC|CUNEF", u$nombre), ]
    u$clave <- vapply(
        u$nombre, function(x)
            paste(
                setdiff(
                    .tit_tokens(x),
                    c(
                        "universidad", "universitat", "universidade",
                        "unibertsitatea"
                    )
                ),
                collapse = " "
            ),
        ""
    )
    u
}

# Código RUCT de la universidad que cita un tramo (la más específica)
.ruct_universidad_en <- function(texto, u) {
    pal <- strsplit(.tit_plano(texto), " ", fixed = TRUE)[[1]]
    sig <- unname(.TIT_SIGLAS[intersect(names(.TIT_SIGLAS), pal)])
    pal2 <- c(pal, unlist(strsplit(sig, " ")))
    ok <- vapply(
        strsplit(u$clave, " "),
        function(cl) length(cl) > 0 && all(cl %in% pal2), logical(1)
    )
    # «Universidad Central» / «de Madrid» antiguas: la Complutense
    if (!any(ok) &&
        grepl(
            "universidad (central|de madrid)\\b", .tit_plano(texto)
        )) ok <- u$clave == "complutense madrid"
    if (!any(ok)) return(NULL)
    cand <- u[ok, ]
    cand <- cand[order(-nchar(cand$clave)), ][1, ]
    # exige que la cite como universidad (no basta el nombre de una ciudad)
    if (!grepl(paste0("universi|\\bu[a-z]{1,4}\\b|\\bceu\\b|mondragon|esic|",
                       "cunef"), .tit_plano(texto))) return(NULL)
    cand
}

# Tramos de máster o grado de cada entrada de formación
.ruct_tramos <- function(con) {
    t <- DBI::dbGetQuery(
        con,
        paste0("SELECT ente_id, texto_literal FROM trayectoria WHERE ambito = ",
                "'formacion'")
    )
    out <- list()
    for (i in seq_len(nrow(t))) {
        tr <- trimws(
            strsplit(t$texto_literal[i], .RE_RUCT_CORTE, perl = TRUE)[[1]]
        )
        # el corte deja la palabra clave al principio del tramo siguiente: se
        # reconstruye
        pos <- gregexpr(.RE_RUCT_CORTE, t$texto_literal[i], perl = TRUE)[[1]]
        if (pos[1] > 0) {
            ini <- c(1, pos + pmax(attr(pos, "match.length"), 0))
            fin <- c(pos - 1, nchar(t$texto_literal[i]))
            tr <- trimws(substring(t$texto_literal[i], ini, fin))
        }
        tr <- tr[grepl(.RE_RUCT_TITULO, tr, perl = TRUE)]
        for (s in tr) out[[length(out) + 1]] <- data.frame(
            ente_id = t$ente_id[i], texto_literal = t$texto_literal[i],
            segmento = s
        )
    }
    out <- do.call(rbind, out)
    out[!duplicated(paste(out$ente_id, out$segmento)), ]
}

# Denominación declarada: sin la palabra de nivel ni la institución
.ruct_denominacion <- function(s) {
    d <- sub(
        paste0("(?i)^\\s*(m[áa]ster|master|grado|",
                "graduad[oa])(\\s+(universitario|oficial|interuniversitario|",
                "europeo|profesional|propio))*\\s*((en|de|sobre)\\b)?\\s*"),
        "", s, perl = TRUE
    )
    d <- sub(
        paste0("(?i)\\s*(\\(|,\\s*(?=(universi|escuela|instituto|u[A-Z]{1,",
                "4}\\b|\\d))|\\s-\\s|\\s(por|en|de|del)\\s+(la\\s+|",
                "el\\s+)?(universi|escuela|instituto|facultad|fundaci|",
                "u[A-Z]{1,4}\\b|ceu\\b)|\\buniversi|\\b(19|20)\\d{2}\\b|",
                "\\b(UNED|UCM|UAM|UPM|UB|UAB|UPF|UC3M|URJC|UGR|USC|UV|",
                "UPV)\\b).*$"),
        "", d, perl = TRUE
    )
    trimws(gsub("[\"«»“”]", "", d))
}

.ruct_palabras <- function(x) {
    t <- strsplit(.tit_plano(x), " ", fixed = TRUE)[[1]]
    t[nzchar(t) & !t %in% .RUCT_VACIAS & !grepl("^\\d+$", t)]
}

# Petición al formulario de estudios (POST) o a una página de resultados (GET)
.ruct_get <- function(url, f, pausa, refrescar, form = NULL) {
    if (!file.exists(f) || refrescar) {
        req <- httr2::request(url)
        if (!is.null(form))
            req <- do.call(httr2::req_body_form, c(list(req), form))
        r <- .tit_peticion(req)
        if (is.null(r)) return(NULL)
        .tit_archivar(httr2::resp_body_raw(r), f)
        Sys.sleep(pausa)
    }
    f
}

# Filas de una página de resultados del RUCT
.ruct_filas <- function(f) {
    h <- xml2::read_html(f, encoding = "ISO-8859-15")
    tr <- xml2::xml_find_all(h, "//table[@id='estudio']//tr[td]")
    if (!length(tr)) return(list(filas = NULL, siguiente = NA_character_))
    celdas <- lapply(
        tr,
        function(x) trimws(
            gsub("\\s+", " ", xml2::xml_text(xml2::xml_find_all(x, "./td")))
        )
    )
    enl <- vapply(
        tr,
        function(x) xml2::xml_attr(
            xml2::xml_find_first(x, ".//a[contains(@href,'estudio.action')]"),
            "href"
        ),
        ""
    )
    filas <- data.frame(
        codigo = vapply(celdas, `[`, "", 1),
        denominacion = vapply(celdas, `[`, "", 2),
        universidad = vapply(celdas, `[`, "", 3),
        nivel = vapply(celdas, `[`, "", 4),
        estado = vapply(celdas, `[`, "", 5), enlace = enl
    )
    filas[] <- lapply(filas, function(x) trimws(gsub(" ", " ", x)))
    sig <- xml2::xml_attr(
        xml2::xml_find_first(h, "//a[contains(text(),'Siguiente')]"), "href"
    )
    list(filas = filas, siguiente = sig)
}

# Ficha de un título del RUCT: fechas, créditos y centros
.ruct_ficha <- function(f) {
    h <- xml2::read_html(f, encoding = "ISO-8859-15")
    txt <- gsub("[ \t ]+", " ", xml2::xml_text(h))
    dato <- function(et) {
        m <- regmatches(
            txt,
            regexpr(
                paste0(et, "\\s*:?\\s*(BOE)?\\s*\\d{2}/\\d{2}/\\d{4}"), txt,
                perl = TRUE
            )
        )
        if (!length(m)) return(NA_character_)
        .tit_fecha(regmatches(m, regexpr("\\d{2}/\\d{2}/\\d{4}", m)))
    }
    cr <- regmatches(
        txt, regexpr("Cr[ée]ditos Totales:\\s*[0-9.,]+", txt, perl = TRUE)
    )
    centros <- xml2::xml_find_all(h, "//div[@id='tthree']//table//tr[td]")
    cen <- vapply(centros, function(x) {
        td <- trimws(
            gsub(
                "[\\s ]+", " ", xml2::xml_text(xml2::xml_find_all(x, "./td")),
                perl = TRUE
            )
        )
        if (length(td) >= 3) td[3] else paste(td, collapse = " ")
    }, "")
    # fecha de una tabla: la primera tras la cabecera, sin salir de la sección
    tabla <- function(cab, hasta) {
        m <- regmatches(
            txt,
            regexpr(
                paste0(
                    "(?s)", cab, "(?:(?!", hasta,
                    ").){0,600}?\\d{2}/\\d{2}/\\d{4}"
                ),
                txt, perl = TRUE
            )
        )
        if (!length(m))
            NA_character_ else .tit_fecha(
            regmatches(m, regexpr("\\d{2}/\\d{2}/\\d{4}$", m))
        )
    }
    list(
        fecha_verificacion = dato("Fecha de verificaci[óo]n"),
        fecha_autorizacion = dato(
            "Fecha de autorizaci[óo]n del Consejo de Ministros"
        ),
        fecha_boe = dato("Acuerdo de Consejo de Ministros en el BOE"),
        fecha_extincion = tabla(
            "F\\.Extinci[óo]n CCAA", "Resultados|Centros en los que"
        ),
        fecha_ccaa = tabla(
            "Fecha de Autorizaci[óo]n CCAA", "Fecha inicio extinci"
        ),
        creditos = if (length(cr)) sub(".*:\\s*", "", cr) else NA_character_,
        centros = paste(unique(cen[nzchar(cen)]), collapse = "; ")
    )
}

#' Másteres y grados declarados frente al catálogo oficial del RUCT
#'
#' Para cada máster o grado de la formación declarada que cita una
#' universidad española reconocible, busca en el RUCT los títulos oficiales de
#' esa universidad (histórico incluido) que contienen la palabra más
#' distintiva de la denominación y compara las palabras (reglas en la
#' cabecera de R/titulos.R). Guarda una fila por tramo declarado en
#' `titulo_ruct`, con la ficha del título coincidente archivada y registrada
#' como fuente.
#'
#' @param personas ids de ente; `NULL` = todas.
#' @param pausa Segundos entre peticiones (el servidor corta si se le apura).
#' @param rehacer Volver a evaluar tramos ya consultados (reutiliza lo
#'   descargado salvo `refrescar = TRUE`).
#' @return data.frame por tramo (invisible).
#' @export
titulos_ruct <-
    function(con, personas = NULL, dir = "fuentes/TITULOS/ruct", pausa = 3,
             rehacer = FALSE, refrescar = FALSE, max_tramos = Inf) {
        dir.create(
            file.path(dir, "busqueda"), showWarnings = FALSE, recursive = TRUE
        )
        dir.create(
            file.path(dir, "estudio"), showWarnings = FALSE, recursive = TRUE
        )
        tr <- .ruct_tramos(con)
        if (!is.null(personas)) tr <- tr[tr$ente_id %in% personas, ]
        if (!rehacer) {
            ya <- DBI::dbGetQuery(
                con, "SELECT ente_id || '|' || segmento k FROM titulo_ruct"
            )$k
            tr <- tr[!paste(tr$ente_id, tr$segmento, sep = "|") %in% ya, ]
        }
        if (is.finite(max_tramos)) tr <- utils::head(tr, max_tramos)
        if (is.null(tr) || !nrow(tr)) {
            message("RUCT: nada pendiente")
            return(invisible(NULL))
        }
        u <- .ruct_universidades(dir, pausa, refrescar)

        res <- vector("list", nrow(tr))
        for (i in seq_len(nrow(tr))) {
            s <- tr$segmento[i]
            nivel <-
                if (grepl("(?i)^\\s*(m[áa]ster|master)", s, perl = TRUE))
                    "master" else "grado"
            den <- .ruct_denominacion(s)
            pal <- .ruct_palabras(den)
            yy <- suppressWarnings(
                as.integer(
                    unlist(regmatches(s, gregexpr("\\b(19|20)\\d{2}\\b", s)))
                )
            )
            anio <- if (length(yy)) max(yy) else NA_integer_
            un <- .ruct_universidad_en(s, u)
            fila <- list(
                ente_id = tr$ente_id[i], texto_literal = tr$texto_literal[i],
                segmento = s, nivel = nivel, denominacion = den,
                universidad_declarada = if (
                    is.null(un)) NA_character_ else un$nombre,
                codigo_universidad = if (
                    is.null(un)) NA_character_ else un$codigo,
                anio_declarado = anio,
                resultado = "universidad_no_identificada",
                consultado_en = .ahora()
            )
            if (!is.null(un) && length(pal)) {
                # palabra de búsqueda: la más larga (la más distintiva) de la
                # denominación
                clave <- pal[order(-nchar(pal))][1]
                form <- list(
                    consulta = "1", codigoEstudio = "",
                    codigoUniversidad = un$codigo, descripcionEstudio = clave,
                    codigoTipo = if (nivel == "master") "M" else "G",
                    codigoSubTipo = "", codigoRama = "", ambito = "",
                    codigoEstado = "", situacion = "", buscarHistorico = "S",
                    "action:listaestudios" = "Consultar"
                )
                base <- file.path(
                    dir, "busqueda",
                    sprintf("%s_%s_%s", un$codigo, form$codigoTipo, clave)
                )
                f <- .ruct_get(
                    paste0(.RUCT, "/consultaestudios.action?actual=estudios"),
                    paste0(base, "_p1.html"), pausa, refrescar, form
                )
                filas <- NULL
                rutas <- character(0)
                pag <- 1
                while (!is.null(f)) {
                    rutas <- c(rutas, f)
                    p <- .ruct_filas(f)
                    filas <- rbind(filas, p$filas)
                    if (is.na(p$siguiente) || pag >= 6) break
                    pag <- pag + 1
                    f <- .ruct_get(
                        paste0(
                            .RUCT, "/",
                            sub(";jsessionid=[^?]*", "", p$siguiente)
                        ),
                        sprintf("%s_p%d.html", base, pag), pausa, refrescar
                    )
                }
                fila$ruta_html <- paste(rutas, collapse = ";")
                fila$sha256_html <- paste(
                    vapply(
                        rutas,
                        function(r) digest::digest(file = r, algo = "sha256"),
                        ""
                    ),
                    collapse = ";"
                )
                fila$resultado <- "no_encontrada"
                if (!is.null(filas) && nrow(filas)) {
                    filas <- filas[!duplicated(filas$codigo), ]
                    nucleo <- sub(
                        paste0("(?i)\\s+por\\s+(la\\s+)?(universi|escuela|",
                                "el\\s+|i\\.?e\\.?|mondrag|esic|cunef).*$"),
                        "", filas$denominacion, perl = TRUE
                    )
                    sc <- vapply(nucleo, function(x) {
                        tt <- .ruct_palabras(x)
                        sum(pal %in% tt) / length(pal)
                    }, 0)
                    extra <- vapply(
                        nucleo,
                        function(x) length(setdiff(.ruct_palabras(x), pal)), 0
                    )
                    k <- order(-sc, extra)[1]
                    if (sc[k] >= 0.6) {
                        fila$resultado <-
                            if (sc[k] == 1) "coincide" else "parecida"
                        fila$parecido <- round(sc[k], 2)
                        fila$ruct_codigo <- filas$codigo[k]
                        fila$ruct_denominacion <- filas$denominacion[k]
                        fila$ruct_nivel <- filas$nivel[k]
                        fila$ruct_estado <- filas$estado[k]
                        enl <- sub(";jsessionid=[^?]*", "", filas$enlace[k])
                        url <- if (startsWith(enl, "/")) paste0(
                            "https://www.educacion.gob.es", enl
                        ) else paste0(.RUCT, "/", enl)
                        fe <- .ruct_get(
                            url,
                            file.path(
                                dir, "estudio", paste0(filas$codigo[k], ".html")
                            ),
                            pausa, refrescar
                        )
                        if (!is.null(fe)) {
                            fi <- .ruct_ficha(fe)
                            arch <- list(
                                ruta = fe,
                                sha = digest::digest(file = fe, algo = "sha256")
                            )
                            fila$fecha_verificacion <- fi$fecha_verificacion
                            fila$fecha_autorizacion <-
                                fi$fecha_autorizacion %|NA|%
                                fi$fecha_ccaa
                            fila$fecha_boe <- fi$fecha_boe
                            fila$fecha_extincion <- fi$fecha_extincion
                            fila$creditos <- fi$creditos
                            fila$centros <- fi$centros
                            fila$url <- url
                            fechas <- stats::na.omit(
                                c(
                                    fi$fecha_verificacion,
                                    fi$fecha_autorizacion, fi$fecha_ccaa,
                                    fi$fecha_boe
                                )
                            )
                            if (!is.na(anio) && length(fechas))
                                fila$anterior_al_registro <- as.integer(
                                    anio < as.integer(substr(min(fechas), 1, 4))
                                )
                            fila$fuente_id <- .tit_fuente(
                                con, url,
                                paste0("RUCT: ", filas$denominacion[k]),
                                NA_character_, arch, "ruct:consulta_estudios",
                                paste0("Ficha del título oficial en el ",
                                        "Registro de Universidades, Centros y ",
                                        "Títulos (RUCT)")
                            )
                        }
                    }
                }
            }
            fila$id <- nuevo_id("ruc")
            fila <- fila[!vapply(
                fila, function(x) is.null(x) || (length(x) == 1 && is.na(x)),
                logical(1)
            )]
            .transaccion(con, {
                DBI::dbExecute(
                    con,
                    paste0(
                        "DELETE FROM titulo_ruct WHERE ente_id = ? AND ",
                        "segmento = ?"
                    ),
                    params = list(fila$ente_id, s)
                )
                DBI::dbAppendTable(
                    con, "titulo_ruct",
                    as.data.frame(fila, stringsAsFactors = FALSE)
                )
                .historial(
                    con, "titulo_ruct", fila$id, "titulos_ruct",
                    list(resultado = fila$resultado)
                )
            })
            res[[i]] <- data.frame(
                ente_id = fila$ente_id, resultado = fila$resultado
            )
            if (i %% 25 == 0)
                message(sprintf("RUCT: %d de %d tramos", i, nrow(tr)))
        }
        res <- do.call(rbind, res)
        message(
            "RUCT: ", nrow(res), " tramos · ",
            paste(
                names(table(res$resultado)), table(res$resultado),
                sep = " ", collapse = " · "
            )
        )
        invisible(res)
    }

`%|NA|%` <- function(a, b) if (is.null(a) || is.na(a)) b else a

# --- Lectura para la ficha
# ------------------------------------------------------

#' Títulos de una persona contrastados con TESEO y el RUCT
#'
#' Lo publicable para la ficha: la consulta a TESEO (aunque no haya tesis),
#' las tesis atribuidas (no las descartadas) y los másteres o grados
#' comparados con el RUCT. Hechos, no conclusiones.
#' @return Lista `teseo` (o NULL), `tesis` (data.frame) y `ruct` (data.frame).
#' @export
titulos_persona <- function(con, ente_id) {
    q <- DBI::dbGetQuery(
        con, "SELECT motivo, textos, nombre_consulta, resultado, nota,
                consultado_en
            FROM titulo_teseo_consulta
            WHERE ente_id = ?",
        params = list(ente_id)
    )
    tes <- DBI::dbGetQuery(
        con, "SELECT t.codigo, t.coincidencia, t.autor_registro, t.titulo,
                t.universidad, t.centro, t.departamento, t.programa,
                t.fecha_lectura, t.anio, t.directores, t.tribunal,
                t.calificacion, t.campo, t.universidad_coincide,
                t.edad_lectura, t.estado, t.url, f.sha256
            FROM titulo_tesis t
            JOIN fuente f ON f.id = t.fuente_id
            WHERE t.ente_id = ? AND t.estado <> 'descartada'
            ORDER BY t.anio",
        params = list(ente_id)
    )
    ru <- DBI::dbGetQuery(
        con, "SELECT segmento, nivel, denominacion, universidad_declarada,
                anio_declarado, resultado, parecido, ruct_codigo,
                ruct_denominacion, ruct_nivel, ruct_estado, fecha_verificacion,
                fecha_autorizacion, fecha_boe, fecha_extincion, creditos,
                centros, anterior_al_registro, url, consultado_en
            FROM titulo_ruct
            WHERE ente_id = ?
            ORDER BY segmento",
        params = list(ente_id)
    )
    list(
        teseo = if (nrow(q)) c(
            as.list(q[1, setdiff(names(q), "textos")]),
            list(textos = jsonlite::fromJSON(q$textos[1]))
        ) else NULL,
        tesis = tes, ruct = ru
    )
}

#' Cobertura y resultados de la verificación de títulos
#' @export
titulos_resumen <- function(con) {
    list(
        teseo = DBI::dbGetQuery(
            con, "SELECT motivo, resultado, COUNT(*) personas
                FROM titulo_teseo_consulta
                GROUP BY motivo, resultado
                ORDER BY motivo, resultado"
        ),
        tesis = DBI::dbGetQuery(
            con, "SELECT coincidencia, COUNT(*) tesis, COUNT(DISTINCT ente_id)
                    personas, SUM(universidad_coincide = 1) misma_universidad,
                    SUM(universidad_coincide = 0) otra_universidad
                FROM titulo_tesis
                GROUP BY coincidencia"
        ),
        ruct = DBI::dbGetQuery(
            con, "SELECT nivel, resultado, COUNT(*) tramos, COUNT(DISTINCT
                    ente_id) personas, SUM(anterior_al_registro = 1)
                    anterior_al_registro
                FROM titulo_ruct
                GROUP BY nivel, resultado
                ORDER BY nivel, resultado"
        )
    )
}
