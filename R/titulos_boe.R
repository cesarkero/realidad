# =============================================================================
# titulos_boe.R  —  Pruebas de títulos universitarios en el BOE
#
# Ningún registro público dice si una persona terminó una carrera (el Registro
# Nacional de Titulados no es público). El BOE sí publica dos hechos con el
# nombre de la persona (ver notas/plan_titulos.md):
#   extravío     «Se anuncia el extravío de título de Licenciada en Psicología
#                de X» (sección V): prueba directa del título
#   funcionario  nombramiento como funcionario de carrera, o figurar en la
#                relación circunstanciada (escalafón) de un cuerpo cuyo acceso
#                exige un título (sección II; cuerpos y título exigido en
#                modelo/titulos/cuerpos.csv)
# Identidad: el nombre completo de la persona, seguido, en el texto del
# documento; menos de un homónimo estimado en España (INE); y al menos 21 años
# en la fecha del documento si consta el nacimiento. Si no, al limbo con motivo.
# No encontrar nada no es una sospecha: casi nadie sale en el BOE por esto.
#
# API pública:
#   titulos_boe()  →  titulo_boe_consulta y titulo_boe
# =============================================================================

.VERSION_TITULOS_BOE <- "titulos-boe-v3"

# Firma de una disposición («Madrid, 30 de junio de 2013.–El Ministro de
# Justicia, X»): quien firma no es el interesado
.TB_FIRMA <-
    paste0(
        "(?i)(\\d{4}\\.?\\s*[–—-]\\s*(el|la)\\s|^\\s*(el|la)\\s+(ministr|",
        "secretari|subsecretari|president|director|rector|consejer|delegad|",
        "jef)[^,]{0,140},\\s)"
    )
# Tratamientos que pueden ir delante del nombre sin ser parte de él
.TB_TRATAMIENTO <- "^(D|Da|Don|Dona|Sr|Sra|Senor|Senora|De|Del|Y|A|El|La)\\.?$"

# El nombre completo, seguido, en un párrafo que no es una firma, y sin otro
# nombre propio pegado delante («Jesús Eduardo Fernández García» no es
# «Eduardo Fernández García»). Vale también con los apellidos delante, como
# en las listas: «Rajoy Brey, Mariano».
.tb_nombre_en <- function(nombre, texto) {
    if (grepl(.TB_FIRMA, texto, perl = TRUE)) return(FALSE)
    t <- iconv(texto, "UTF-8", "ASCII//TRANSLIT")
    tk <- .vin_tokens(nombre)[[1]]
    n <- paste(tk, collapse = "[\\s-]+")
    m <- gregexpr(
        paste0("(?i)(?<![A-Za-z])", n, "(?![A-Za-z])"), t, perl = TRUE
    )[[1]]
    if (m[1] != -1 && any(vapply(m, function(p) {
        prev <- regmatches(
            substr(t, 1, p - 1), regexpr("[A-Za-z.]+ +$", substr(t, 1, p - 1))
        )
        !length(prev) || !grepl("^[A-Z]", prev) ||
            grepl(.TB_TRATAMIENTO, trimws(prev))
    }, NA))) return(TRUE)
    # apellidos, coma y nombre de pila (sin saber dónde acaba el nombre de pila:
    # se prueban todos los cortes)
    k <- seq_len(length(tk) - 1)
    inv <- vapply(k, function(i) paste0(
        paste(tk[(i + 1):length(tk)], collapse = "[\\s-]+"),
        "\\s*,\\s*(d\\.|don|dona|dna\\.?)?\\s*",
        paste(tk[1:i], collapse = "[\\s-]+")
    ), "")
    any(
        grepl(
            paste0(
                "(?i)(?<![A-Za-z])(", paste(inv, collapse = "|"),
                ")(?![A-Za-z])"
            ),
            t, perl = TRUE
        )
    )
}

# Título del anuncio de extravío: lo que va entre «título de» y el nombre,
# sin la fecha de expedición ni «a favor de (doña)»
.tb_titulo_extravio <- function(parrafos, nombre) {
    p <- parrafos[vapply(parrafos, .tb_nombre_en, NA, nombre = nombre)][1]
    if (is.na(p)) return(NA_character_)
    antes <- sub(
        paste0("(?i)\\s*", .vin_tokens(nombre)[[1]][1], ".*$"), "",
        iconv(p, "UTF-8", "ASCII//TRANSLIT"), perl = TRUE
    )
    # se corta sobre el texto original con la misma longitud (TRANSLIT conserva
    # la longitud en castellano)
    antes <- substr(p, 1, nchar(antes))
    m <- regmatches(
        antes,
        regexec(
            paste0(
                "(?i)t[íi]tulo\\s+(?:universitario\\s+|",
                "oficial\\s+)*(?:de\\s+)?(.+)$"
            ),
            antes, perl = TRUE
        )
    )[[1]]
    if (length(m) != 2) return(NA_character_)
    x <- sub(
        paste0(
            "(?i)(,\\s*expedid.*|\\s+a favor\\b.*|\\s+de\\s*(don|doña|d\\.|",
            "dª)?\\s*)$"
        ),
        "", m[2], perl = TRUE
    )
    trimws(sub(",\\s*$", "", x))
}

# Documento del BOE: el XML archivado si existe; si no, la página txt.php, que
# el robots.txt del BOE sí permite (el XML nuevo no: «Disallow:
# /diario_boe/xml.php?»). Se archiva en
# <dir>/BOE/txt/<año>/<id>.html con pausa de 2 s.
.tb_abrir <- function(id, dir) {
    xml <- file.path(dir, "BOE", "xml", substr(id, 7, 10), paste0(id, ".xml"))
    if (file.exists(xml)) return(list(ruta = xml, doc = .vin_boe_doc(xml)))
    ruta <- .vin_boe_txt(id, dir)
    h <- xml2::read_html(ruta)
    d <- .vin_boe_txt_doc(ruta)
    p <- xml2::xml_find_all(h, "//div[@id='textoxslt']//p")
    d$parrafos <- trimws(xml2::xml_text(p))
    d$clases <- xml2::xml_attr(p, "class")
    d$filas <- vapply(
        xml2::xml_find_all(h, "//div[@id='textoxslt']//tr"), function(tr)
            paste(
                trimws(xml2::xml_text(xml2::xml_find_all(tr, "./td|./th"))),
                collapse = " | "
            ),
        ""
    )
    list(ruta = ruta, doc = d)
}

#' Buscar en el BOE pruebas de los títulos universitarios declarados
#'
#' Para cada persona cuya biografía declara un título universitario (palabra
#' de título: licenciado, graduado, ingeniero…; ver `.CON_TITULO`), busca su
#' nombre completo en el texto del BOE: anuncios de extravío de título
#' (sección V) y nombramientos de funcionarios de carrera (sección II). Cada
#' documento se archiva con su sha256 como fuente. Reanudable: lo consultado
#' no se repite salvo `rehacer = TRUE`.
#' @param max Personas por pasada.
#' @param solo Solo estas personas (ente_id), opcional.
#' @export
titulos_boe <- function(
  con, dir = "fuentes/TITULOS/BOE", cuerpos = "modelo/titulos/cuerpos.csv",
  max = Inf, rehacer = FALSE, solo = NULL
) {
    tra <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT t.ente_id, t.texto_literal FROM trayectoria t WHERE ",
            "t.ambito <> 'personal'"
        )
    )
    con_t <- grepl(
        .CON_TITULO, tra$texto_literal, perl = TRUE, ignore.case = TRUE
    ) &
        grepl(
            paste0(
                "(?i)\\b(licenciad|graduad|diplomad|ingenier|arquitect|",
                "t[íi]tulo|grado en|licenciatura)"
            ),
            tra$texto_literal, perl = TRUE
        )
    # «doctor/doctora en X» también cuenta (supone licenciatura),
    # como en la barra de progreso (.CON_TITULO)
    con_t <- con_t |
        grepl(
            "(?i)\\bdoctor(a)?\\s+en\\b|\\bgrado de doctor", tra$texto_literal,
            perl = TRUE
        )
    ids <- unique(tra$ente_id[con_t])
    per <- DBI::dbGetQuery(
        con,
        sprintf("SELECT id, nombre FROM ente WHERE id IN (%s)", .lista_sql(ids))
    )
    if (!is.null(solo)) per <- per[per$id %in% solo, ]
    if (!rehacer)
        per <- per[
            !per$id %in%
                DBI::dbGetQuery(
                    con, "SELECT ente_id FROM titulo_boe_consulta"
                )$ente_id,
        ]
    per <- utils::head(per, max)
    if (!nrow(per)) {
        message("TÍTULOS BOE: nadie pendiente")
        return(invisible(0L))
    }
    cu <- utils::read.csv(cuerpos, colClasses = "character", encoding = "UTF-8")
    ine <- .vin_ine("fuentes/VINCULOS")
    nac <- .tit_nacimiento(con)
    message(sprintf("TÍTULOS BOE: %d personas", nrow(per)))
    n_doc <- 0L
    for (i in seq_len(nrow(per))) {
        nom <- per$nombre[i]
        id <- per$id[i]
        hom <- .vin_homonimos(nom, ine)
        con_tipo <- function(d, t)
            if (NROW(d))
                data.frame(tipo = t, d[, c("id", "titulo", "fecha")]) else NULL
        r <- tryCatch(
            rbind(
                con_tipo(
                    .vin_boe_buscar(
                        doc = nom, titulo = "extravío", secciones = "5",
                        dir = dir, max_paginas = 1
                    ),
                    "extravio"
                ),
                con_tipo(
                    .vin_boe_buscar(
                        doc = nom, titulo = "funcionarios de carrera",
                        secciones = "2", dir = dir, max_paginas = 2
                    ),
                    "funcionario"
                ),
                # escalafones: «relación circunstanciada de funcionarios del
                # Cuerpo de X»
                con_tipo(
                    .vin_boe_buscar(
                        doc = nom, titulo = "relación circunstanciada",
                        secciones = "2", dir = dir, max_paginas = 1
                    ),
                    "funcionario"
                ),
                con_tipo(
                    .vin_boe_buscar(
                        doc = nom, titulo = "escalafón", secciones = "2",
                        dir = dir, max_paginas = 1
                    ),
                    "funcionario"
                ),
                # ejercicio en un cuerpo: destinos y concursos, servicios
                # especiales, excedencias; y resoluciones en las que actúa
                # registradores y notarios: los firma la Dirección General de
                # los Registros y del Notariado (hoy, de Seguridad Jurídica y Fe
                # Pública)
                con_tipo(
                    .vin_boe_buscar(
                        doc = nom, titulo = "Registros y del Notariado",
                        secciones = "2", dir = dir, max_paginas = 1
                    ),
                    "ejercicio"
                ),
                con_tipo(
                    .vin_boe_buscar(
                        doc = nom, titulo = "Seguridad Jurídica y Fe Pública",
                        secciones = "2", dir = dir, max_paginas = 1
                    ),
                    "ejercicio"
                ),
                con_tipo(
                    .vin_boe_buscar(
                        doc = nom, titulo = "servicios especiales",
                        secciones = "2", dir = dir, max_paginas = 1
                    ),
                    "ejercicio"
                ),
                con_tipo(
                    .vin_boe_buscar(
                        doc = nom, titulo = "excedencia", secciones = "2",
                        dir = dir, max_paginas = 1
                    ),
                    "ejercicio"
                ),
                con_tipo(
                    .vin_boe_buscar(
                        doc = nom, titulo = "registrador", secciones = "3",
                        dir = dir, max_paginas = 1
                    ),
                    "ejercicio"
                ),
                data.frame(
                    tipo = character(0), id = character(0),
                    titulo = character(0), fecha = character(0)
                )
            ),
            error = function(e) {
                message("BOE: ", conditionMessage(e))
                NULL
            }
        )
        if (is.null(r)) next
        r <- r[!duplicated(r$id), ]
        filas <- list()
        for (k in seq_len(nrow(r))) {
            x <- r[k, ]
            cuerpo <- exige <- tacad <- NA_character_
            ab <- tryCatch(.tb_abrir(x$id, dir), error = function(e) {
                message("BOE ", x$id, ": ", conditionMessage(e))
                NULL
            })
            if (is.null(ab)) next
            ruta <- ab$ruta
            doc <- ab$doc
            # en los BOE antiguos el texto es un PDF escaneado: el nombre solo
            # está en el título;
            # en los concursos, en una fila de tabla
            todo <- c(doc$titulo, doc$parrafos, doc$filas)
            ps <- todo[vapply(todo, .tb_nombre_en, NA, nombre = nom)]
            if (!length(ps)) next
            # mejor el párrafo que la nombra junto a su cuerpo («el registrador
            # … don X»)
            pc <- ps[
                vapply(
                    ps, function(q)
                        any(
                            vapply(
                                cu$patron, grepl, NA, x = q, perl = TRUE,
                                ignore.case = TRUE
                            )
                        ),
                    NA
                )
            ]
            p <- if (length(pc)) pc[1] else ps[1]
            if (x$tipo != "extravio") {
                # el cuerpo, por el título del documento o por el párrafo que la
                # nombra
                j <- which(
                    vapply(
                        cu$patron, function(pt)
                            grepl(
                                pt, paste(x$titulo, p), perl = TRUE,
                                ignore.case = TRUE
                            ),
                        NA
                    )
                )[1]
                # cuerpo sin título exigido conocido: no prueba nada
                if (is.na(j)) next
                cuerpo <- regmatches(
                    x$titulo,
                    regexpr(
                        "(?i)(cuerpo|escala|carrera)\\s[^,.;]{3,120}",
                        x$titulo, perl = TRUE
                    )
                )
                cuerpo <- if (length(cuerpo)) cuerpo else cu$nota[j]
                exige <- cu$exige[j]
            }
            if (x$tipo == "extravio")
                tacad <- .tb_titulo_extravio(doc$parrafos, nom)
            edad <- if (!is.na(nac[id]))
                as.integer(substr(doc$fecha, 1, 4)) - nac[id] else NA
            estado <- "documentado"
            motivo <- NA_character_
            if (!is.na(edad) && edad < 21) {
                estado <- "ambiguo"
                motivo <- sprintf("tendría %d años: posible homónimo", edad)
            } else if (hom >= 1) {
                estado <- "ambiguo"
                motivo <- sprintf(
                    "nombre frecuente: unas %.0f personas en España (INE)", hom
                )
            }
            filas[[length(filas) + 1]] <- data.frame(
                id = nuevo_id("tbo"), ente_id = id, tipo = x$tipo,
                boe_id = x$id, fecha = doc$fecha, titulo_doc = doc$titulo,
                titulo_academico = tacad, cuerpo = cuerpo, exige = exige,
                literal = substr(p, 1, 800), estado = estado, motivo = motivo,
                fuente_id = .vin_boe_fuente(con, doc, ruta),
                url = sprintf(
                    "https://www.boe.es/diario_boe/txt.php?id=%s", x$id
                ),
                version_reglas = .VERSION_TITULOS_BOE, creado_en = .ahora()
            )
        }
        .transaccion(con, {
            DBI::dbExecute(
                con, "DELETE FROM titulo_boe WHERE ente_id = ?",
                params = list(id)
            )
            if (length(filas))
                DBI::dbAppendTable(con, "titulo_boe", do.call(rbind, filas))
            DBI::dbExecute(
                con,
                paste0(
                    "INSERT OR REPLACE INTO titulo_boe_consulta VALUES (?, ?, ",
                    "?, ?, ?)"
                ),
                params = list(
                    id, nom, if (is.finite(hom)) hom else NA_real_,
                    length(filas), .ahora()
                )
            )
        })
        n_doc <- n_doc + length(filas)
        if (i %% 100 == 0)
            message(
                sprintf(
                    "  %d de %d personas · %d documentos", i, nrow(per), n_doc
                )
            )
    }
    res <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT tipo, estado, COUNT(DISTINCT ente_id) AS personas, ",
            "COUNT(*) AS documentos FROM titulo_boe GROUP BY 1, 2"
        )
    )
    message(
        "TÍTULOS BOE: ",
        paste(res$tipo, res$estado, res$personas, sep = " ", collapse = " · ")
    )
    invisible(res)
}
