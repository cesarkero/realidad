# =============================================================================
# cooperacion_vigilar.R — conectores «vivos» de la pestaña Cooperación
#
# Qué lee (todo archivado con sha256, nada de scraping de X ni de YouTube):
#   coop_boe_escanear()      sumarios diarios del BOE (API de datos abiertos) →
#                            Reales Decretos de concesión directa (art. 22.2.c y
#                            28 de la Ley 38/2003) de cooperación y ayuda
# exterior
#   coop_boe_parsear()       beneficiario, importe, país, finalidad, partida,
# norma
#                            y enlace de cada concesión →
# concesiones_directas.csv
#   coop_moncloa_referencias()  referencias del Consejo de Ministros (La
# Moncloa):
#                            acuerdos y reales decretos de cooperación →
#                            consejo_ministros.csv
#   coop_iati_refrescar()    fichero IATI de la AECID (solo si cambia el sha256)
#   coop_bdns_importar()     BDNS: su robots.txt prohíbe /api/ y las consultas
# de
#                            concesiones; solo importa un CSV descargado a mano
#   coop_ejecucion_buscar()  rastros públicos de que un proyecto se ejecuta →
#                            ejecucion.csv (proyecto → evidencia)
#   cooperacion_vigilar()    pasada incremental e idempotente de todo lo
# anterior
#
# Reglas: User-Agent «realidad-proyecto/0.1 (investigacion)», pausa entre
# peticiones, robots.txt comprobado antes de cada descarga que no sea una API
# documentada. Autoría: regla:coop-concesion-v1 (lo que sale del texto oficial
# por
# reglas fijas) y regla:coop-ejecucion-v1 (señal técnica, no juicio); lo que
# propone el asistente va como asistente:claude, sin verificar.
# =============================================================================

.CV_DIR <- "fuentes/COOPERACION"

# --- Utilidades ---------------------------------------------------------------
.cv_sha <- function(f) digest::digest(f, algo = "sha256", file = TRUE)

# robots.txt: lector común .robots_url_ok() (R/fuentes_red.R). Devuelve TRUE
# si se puede.
# Anfitriones que NO se tocan (su robots.txt prohíbe la consulta de concesiones
# y la API; solo a mano):
# BDNS (infosubvenciones.es: /api/ y /GE/*/concesiones/consulta) y Hacienda
# (pap.hacienda.gob.es: Disallow /).
.CV_BLOQUEADOS <- c(
    "infosubvenciones.es", "pap.hacienda.gob.es", "sepg.pap.hacienda.gob.es"
)
.cv_robots_ok <- function(url) {
    if (
        any(
            vapply(
                .CV_BLOQUEADOS, function(h) grepl(h, url, fixed = TRUE), TRUE
            )
    )) return(FALSE)
    isTRUE(.robots_url_ok(url))
}

.cv_get <- function(url, ruta = NULL, accept = NULL, pausa = 1, robots = TRUE) {
    url <- utils::URLencode(url)
    if (robots && !.cv_robots_ok(url)) {
        message("robots.txt lo prohíbe: ", url)
        return(NULL)
    }
    Sys.sleep(pausa)
    rq <- httr2::request(url) |>
        httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_timeout(60) |>
        httr2::req_retry(
            max_tries = 3,
            is_transient = function(r) httr2::resp_status(
                r
            ) %in% c(429, 500, 502, 503)
        ) |>
        httr2::req_error(is_error = function(r) FALSE)
    if (!is.null(accept)) rq <- httr2::req_headers(rq, Accept = accept)
    r <- httr2::req_perform(rq)
    if (httr2::resp_status(r) != 200) return(NULL)
    if (is.null(ruta)) return(httr2::resp_body_string(r))
    writeBin(httr2::resp_body_raw(r), ruta)
    ruta
}

# Registro de lo archivado (CSV) y alta idempotente en `fuente` si se da la
# conexión.
.cv_registro <- function() file.path(.CV_DIR, "registro_fuentes.csv")
.cv_anotar <-
    function(url, ruta, tipo = "documento_oficial", titulo = NA, fecha = NA) {
        f <- .cv_registro()
        prev <- if (file.exists(f)) utils::read.csv(
            f, stringsAsFactors = FALSE, encoding = "UTF-8"
        ) else NULL
        if (!is.null(prev) && url %in% prev$url) return(invisible(FALSE))
        fila <- data.frame(
            url = url, ruta = ruta, sha256 = .cv_sha(ruta),
            captura = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
            tipo = tipo, titulo = titulo, fecha = fecha,
            stringsAsFactors = FALSE
        )
        utils::write.table(
            fila, f, sep = ",", row.names = FALSE, col.names = is.null(prev),
            append = !is.null(prev), qmethod = "double", fileEncoding = "UTF-8"
        )
        invisible(TRUE)
    }

#' Da de alta en la tabla `fuente` lo anotado en el registro (pocas filas;
#' idempotente).
coop_fuentes_registrar <- function(con) {
    f <- .cv_registro()
    if (!file.exists(f)) return(invisible(0L))
    z <- utils::read.csv(f, stringsAsFactors = FALSE, encoding = "UTF-8")
    n <- 0L
    for (i in seq_len(nrow(z))) {
        if (!is.na(fuente_por_url(con, z$url[i]))) next
        alta_fuente(con, z$tipo[i], z$url[i],
            descubierto_via = "cooperacion_vigilar", titulo = z$titulo[i],
            fecha_publicacion = if (is.na(z$fecha[i]) ||
                !nzchar(z$fecha[i])) NULL else z$fecha[i],
            fecha_captura = z$captura[i], sha256 = z$sha256[i],
            ruta_archivo = normalizePath(z$ruta[i]),
            notas = "Cooperación: conector regla:coop-concesion-v1"
        )
        n <- n + 1L
    }
    invisible(n)
}

# --- 1. BOE: sumarios y Reales Decretos de concesión directa
# -------------------
.CV_BOE_TIT <- "concesi[oó]n directa"
.CV_BOE_COOP <-
    paste0("cooperaci[oó]n internacional|cooperaci[oó]n para el desarrollo|",
            "desarrollo sostenible|ayuda humanitaria|acci[oó]n humanitaria|",
            "AECID|Agencia Espa[ñn]ola de Cooperaci|Cooperaci[oó]n ",
            "Espa[ñn]ola|Asuntos Exteriores|organismos? internacional|",
            "Organizaci[oó]n de (las )?Naciones|refugiad|ayuda oficial al ",
            "desarrollo|en el exterior|Fondo de Cooperaci")

.cv_walk <- function(o, dep = NA_character_, out = new.env()) {
    if (is.list(o)) {
        if (!is.null(names(o)) && !is.null(o$identificador) &&
            !is.null(o$titulo)) {
            out$x[[length(out$x) + 1]] <- data.frame(
                id = o$identificador, titulo = o$titulo, departamento = dep,
                stringsAsFactors = FALSE
            )
        } else {
            for (k in seq_along(o)) {
                d <- if (!is.null(names(o)) &&
                    names(o)[k] == "departamento") dep else dep
                el <- o[[k]]
                if (is.list(el) && !is.null(names(el)) && !is.null(el$nombre) &&
                    is.character(
                        el$nombre
                    ) && !is.null(el$epigrafe)) d <- el$nombre
                .cv_walk(el, d, out)
            }
        }
    }
    invisible(out)
}

#' Escanea los sumarios del BOE entre dos fechas y archiva los Reales Decretos
#' de concesión directa
#' de cooperación. Idempotente: `boe_rd/escaneo.csv` recuerda los días ya
#' vistos.
coop_boe_escanear <-
    function(desde = "2023-01-01",
             hasta = Sys.Date(), dir = file.path(.CV_DIR, "boe_rd"),
             pausa = 1, max_dias = Inf, repasar_ultimos = 3) {
        dir.create(dir, recursive = TRUE, showWarnings = FALSE)
        fi <- file.path(dir, "escaneo.csv")
        vistos <- if (file.exists(fi)) utils::read.csv(
            fi, stringsAsFactors = FALSE
        ) else data.frame(
            fecha = character(), estado = character(), sha256 = character(),
            n_candidatos = integer()
        )
        dias <- format(seq(as.Date(desde), as.Date(hasta), by = "day"))
        ya <- vistos$fecha[vistos$estado %in% c(
            "ok", "sin_boe"
        ) & !(vistos$fecha > format(as.Date(hasta) - repasar_ultimos))]
        dias <- setdiff(dias, ya)
        if (is.finite(max_dias)) dias <- head(dias, max_dias)
        cand_n <- 0L
        for (d in dias) {
            f <- file.path(tempdir(), paste0("sum", d, ".json"))
            r <- .cv_get(
                paste0(
                    "https://www.boe.es/datosabiertos/api/boe/sumario/",
                    gsub("-", "", d)
                ),
                ruta = f, accept = "application/json", pausa = pausa,
                robots = FALSE
            )
            if (is.null(r)) {
                estado <- "sin_boe"
                sha <- NA_character_
                nc <- 0L
            } else {
                j <- jsonlite::fromJSON(f, simplifyVector = FALSE)
                sha <- .cv_sha(f)
                estado <- "ok"
                unlink(f)
                it <- .cv_walk(j$data$sumario)$x
                it <- if (is.null(it)) NULL else do.call(rbind, it)
                nc <- 0L
                if (!is.null(it)) {
                    ok <- grepl(.CV_BOE_TIT, it$titulo, ignore.case = TRUE) & (
                        grepl(
                            .CV_BOE_COOP, it$titulo, ignore.case = TRUE
                        ) | grepl("Exteriores",
                            it$departamento, ignore.case = TRUE
                        ))
                    for (id in it$id[ok]) {
                        fh <- file.path(dir, paste0(id, ".html"))
                        if (!file.exists(fh)) {
                            res <- .cv_get(
                                paste0(
                                    "https://www.boe.es/diario_boe/txt.php?id=",
                                    id
                                ),
                                ruta = fh, pausa = pausa
                            )
                            if (is.null(res)) next
                        }
                        t <- it$titulo[it$id == id]
                        .cv_anotar(
                            paste0(
                                "https://www.boe.es/diario_boe/txt.php?id=", id
                            ),
                            fh, "documento_oficial", t, d
                        )
                        nc <- nc + 1L
                    }
                }
            }
            vistos <- vistos[vistos$fecha != d, ]
            vistos <- rbind(
                vistos,
                data.frame(
                    fecha = d, estado = estado, sha256 = sha, n_candidatos = nc
                )
            )
            cand_n <- cand_n + nc
            if (nrow(vistos) %% 50 == 0)
                utils::write.csv(
                    vistos[order(vistos$fecha), ], fi, row.names = FALSE
                )
        }
        utils::write.csv(vistos[order(vistos$fecha), ], fi, row.names = FALSE)
        message("BOE: ", length(dias), " días mirados, ", cand_n, " candidatos")
        invisible(cand_n)
    }

.cv_num <- function(x) suppressWarnings(
    as.numeric(gsub(",", ".", gsub("\\.", "", x)))
)

# Texto de un documento BOE archivado (txt.php): metadatos y párrafos
.cv_boe_leer <- function(f) {
    x <- xml2::read_html(f, encoding = "UTF-8")
    tit <- xml2::xml_text(
        xml2::xml_find_first(
            x, "//h3[@class='documento-tit']|//meta[@name='DC.title']/@content"
        )
    )
    if (is.na(tit) || !nzchar(tit))
        tit <- xml2::xml_attr(
            xml2::xml_find_first(x, "//meta[@name='DC.title']"), "content"
        )
    ps <- trimws(
        gsub(
            "\\s+", " ",
            gsub(
                "[\u00a0\u2002\u2003\u2009]", " ",
                xml2::xml_text(
                    xml2::xml_find_all(x, "//div[@id='textoxslt']//p")
                )
            )
        )
    )
    ps <- ps[nzchar(ps)]
    meta <- trimws(
        gsub(
            "\\s+", " ",
            xml2::xml_text(
                xml2::xml_find_first(
                    x,
                    paste0("//div[contains(@class,'metadatos')] | ",
                            "//div[@id='metadatos']")
                )
            )
        )
    )
    list(titulo = tit, p = ps, meta = meta)
}

.cv_cache <- new.env()
.cv_paises <- function(txt) {
    if (is.null(.cv_cache$pool)) {
        gj <- jsonlite::read_json(
            file.path(.CV_DIR, "mapa/ne_110m_admin_0_countries.geojson")
        )$features
        nm <- unique(
            vapply(
                gj,
                function(z) as.character(
                    z$properties$NAME_ES %||% NA_character_
                ),
                ""
            )
        )
        nm <- setdiff(
            nm[!is.na(nm)],
            c("España", "Francia", "Italia", "Alemania", "Portugal")
        )
        .cv_cache$pool <- data.frame(
            nombre = nm,
            patron = paste0(
                "\\b",
                tolower(
                    gsub("[^a-z0-9]+", " ", iconv(nm, to = "ASCII//TRANSLIT"))
                ),
                "\\b"
            ),
            stringsAsFactors = FALSE
        )
    }
    n <- tolower(gsub("[^a-z0-9]+", " ", iconv(txt, to = "ASCII//TRANSLIT")))
    .cv_cache$pool$nombre[vapply(
        .cv_cache$pool$patron, function(p) grepl(p, n, perl = TRUE), TRUE
    )]
}

# «Real Decreto 964/2024, de 24 de septiembre, …» → 2024-09-24 (el año sale del
# número de la norma)
.cv_fecha_norma <- function(tit) {
    m <- regmatches(
        tit, regexec("^[^,]*?/(\\d{4}),\\s+de (\\d{1,2}) de ([a-zé]+)", tit)
    )[[1]]
    if (length(m) != 4) return(.cv_fecha_es(tit))
    mes <- match(
        m[4],
        c(
            "enero", "febrero", "marzo", "abril", "mayo", "junio", "julio",
            "agosto", "septiembre", "octubre", "noviembre", "diciembre"
        )
    )
    if (is.na(mes))
        NA_character_ else sprintf("%s-%02d-%02d", m[2], mes, as.integer(m[3]))
}

# Fecha «de 11 de noviembre de 2026» → ISO
.cv_fecha_es <- function(s) {
    m <- regmatches(
        s, regexec("de (\\d{1,2}) de ([a-zé]+) de (\\d{4})", s)
    )[[1]]
    if (length(m) != 4) return(NA_character_)
    mes <- match(
        m[3],
        c(
            "enero", "febrero", "marzo", "abril", "mayo", "junio", "julio",
            "agosto", "septiembre", "octubre", "noviembre", "diciembre"
        )
    )
    if (is.na(mes)) return(NA_character_)
    sprintf("%s-%02d-%02d", m[4], mes, as.integer(m[2]))
}

#' Extrae las concesiones de los Reales Decretos archivados. Todo se recalcula
#' desde `boe_rd/*.html`.
coop_boe_parsear <-
    function(dir = file.path(.CV_DIR, "boe_rd"),
        salida = "modelo/cooperacion/concesiones_directas.csv") {
        fs <- list.files(dir, "^BOE-A-.*\\.html$", full.names = TRUE)
        filas <- list()
        for (f in fs) {
            id <- sub("\\.html$", "", basename(f))
            d <- .cv_boe_leer(f)
            ps <- d$p
            tit <- d$titulo
            if (is.na(tit) || !nzchar(tit)) next
            # resoluciones y correcciones: fuera
            if (!grepl("^Real Decreto", tit)) next
            if (grepl("se modifica|modificaci[oó]n del Real Decreto", tit,
                ignore.case = TRUE)) next
            base <- list(
                doc = id,
                norma = sub("^(Real Decreto [0-9]+/[0-9]{4}).*$", "\\1", tit),
                fecha = .cv_fecha_norma(tit), titulo = tit,
                enlace = paste0(
                    "https://www.boe.es/diario_boe/txt.php?id=", id
                ),
                sha256 = .cv_sha(f),
                base_juridica = if (any(grepl("22\\.2\\.c\\)", ps)))
                    "art. 22.2.c) y 28 Ley 38/2003 (concesión directa)" else
                    if (any(grepl("art[ií]culo 22\\.2", ps)))
                    "art. 22.2 Ley 38/2003 (concesión directa)" else
                    "concesión directa (norma por revisar)"
            )
            # a) Beneficiaria: importe euros con cargo a la aplicación…
            m <- regmatches(
                ps,
                regexec(
                    paste0(
                        "^[a-zñ]\\)\\s+(.+?)[:.]?\\s+([0-9]{1,",
                        "3}(?:\\.[0-9]{3})*(?:,[0-9]{1,2})?)\\s+euros(?:,|",
                        "\\s+distribuidos[^,]*,)?(?:\\s+[0-9.,]+ ",
                        "euros)?(?:\\s+con cargo a la aplicaci[oó]n ",
                        "presupuestaria\\s+([0-9A-Za-z.]+))?"
                    ),
                    ps, perl = TRUE
                )
            )
            m <- Filter(function(z) length(z) >= 3, m)
            pbeneficiarios <- m
            if (length(m)) {
                # finalidad: párrafo «a) <entidad> (SIGLAS): la finalidad…» del
                # artículo de actividades financiables
                for (z in m) {
                    nom <- trimws(z[2])
                    if (nchar(nom) < 4) next
                    # finalidad: el párrafo «x) <entidad> (SIGLAS): la
                    # finalidad…» cuyo nombre más se parece (palabras en común)
                    pf <- ps[grepl("^[a-z]\\)", ps) & grepl("finalidad", ps)]
                    toks <- function(x) setdiff(
                        strsplit(
                            tolower(
                                gsub(
                                    "[^a-z0-9]+", " ",
                                    iconv(x, to = "ASCII//TRANSLIT")
                                )
                            ),
                            " "
                        )[[1]],
                        c(
                            "", "de", "la", "el", "los", "las", "y", "para",
                            "del"
                        )
                    )
                    fin <- NA_character_
                    if (length(pf)) {
                        cab <- sub("^[a-z]\\)\\s+", "", sub(":.*$", "", pf))
                        tn <- toks(nom)
                        sc <- vapply(cab, function(cc) {
                            tc <- toks(sub("\\(.*$", "", cc))
                            length(
                                intersect(tn, tc)
                            ) / max(1, length(union(tn, tc)))
                        }, 0)
                        if (max(sc) >= 0.6)
                            fin <- sub("^[^:]+:\\s*", "", pf[which.max(sc)])
                    }
                    pa <- .cv_paises(paste(nom, fin))
                    filas[[length(filas) + 1]] <- c(base, list(
                        beneficiario = nom, importe_eur = .cv_num(z[3]),
                        partida = if (length(z) >= 4 && nzchar(z[4])) sub(
                            "\\.$", "", z[4]
                        ) else NA_character_,
                        pais = if (length(pa)) paste(
                            pa, collapse = "; "
                        ) else NA_character_,
                        objeto = fin, metodo = "lista_articulo"
                    ))
                }
            } else {
                # una sola concesión: «por importe de X euros» / «cuantía de X
                # euros»
                im <- regmatches(
                    ps,
                    regexec(
                        paste0("(?:importe|cuant[ií]a|asciend\\w+|asign\\w+|",
                                "concede\\w*)[^0-9]{0,80}?([0-9]{1,",
                                "3}(?:\\.[0-9]{3})+(?:,[0-9]{1,2})?)\\s+euros"),
                        ps, perl = TRUE
                    )
                )
                im <- Filter(function(z) length(z) == 2, im)
                imp <- if (length(im)) .cv_num(im[[1]][2]) else NA_real_
                ben <- sub(
                    paste0(
                        "^.*?(?:subvenci[oó]nes? (?:directas? ",
                        ")?(?:a|destinadas? a|para)|concesi[oó]n directa ",
                        "de (?:una )?(?:subvenci[oó]n|ayuda)(?: ",
                        "(?:a|destinada a))?)\\s+(?:la |el |las |los )?"
                    ),
                    "", tit, perl = TRUE
                )
                pa <- .cv_paises(
                    paste(tit, paste(head(ps, 12), collapse = " "))
                )
                filas[[length(filas) + 1]] <- c(base, list(
                    beneficiario = ben, importe_eur = imp,
                    partida = NA_character_,
                    pais = if (length(pa)) paste(
                        pa, collapse = "; "
                    ) else NA_character_,
                    objeto = NA_character_, metodo = "titulo_e_importe"
                ))
            }
        }
        if (!length(filas)) return(invisible(NULL))
        z <- do.call(
            rbind,
            lapply(
                filas, function(l) as.data.frame(l, stringsAsFactors = FALSE)
            )
        )
        z$cooperacion <- grepl(
            paste0(
                "cooperaci[oó]n internacional|cooperaci[oó]n para el ",
                "desarrollo|cooperaci[oó]n al desarrollo|materia de ",
                "cooperaci[oó]n|ayuda humanitaria|acci[oó]n ",
                "humanitaria|Agencia Espa[ñn]ola de ",
                "Cooperaci|Cooperaci[oó]n Espa[ñn]ola|Secretar[ií]a de ",
                "Estado de Cooperaci|Fondo de Cooperaci|refugiad"
            ),
            z$titulo, ignore.case = TRUE
        )
        z$aportado_por <- "regla:coop-concesion-v1"
        z <- z[order(z$fecha, z$doc), ]
        dir.create(dirname(salida), showWarnings = FALSE, recursive = TRUE)
        utils::write.csv(
            z, salida, row.names = FALSE, fileEncoding = "UTF-8", na = ""
        )
        message(
            "Concesiones directas: ", nrow(z), " filas de ",
            length(unique(z$doc)), " reales decretos"
        )
        invisible(z)
    }

# --- 2. Consejo de Ministros: referencias -------------------------------------
.CV_MON_REF <- "/consejodeministros/referencias/Paginas/index.aspx"

# Clasifica un punto de la referencia. La palabra «a dedo» no aparece aquí: es
# valoración de terceros.
.cv_clasif_cm <- function(t) {
    if (grepl("^REAL DECRETO.*concesi[oó]n directa", t, ignore.case = TRUE))
        return("real decreto de concesión directa")
    if (grepl("Fondo de Cooperaci[oó]n para Agua y Saneamiento|FCAS", t))
        return("aportación FCAS")
    if (grepl("contribuci[oó]n voluntaria|contribuciones voluntarias", t,
        ignore.case = TRUE))
        return("contribución voluntaria a organismo internacional")
    if (grepl("toma raz[oó]n de la declaraci[oó]n de emergencia", t,
        ignore.case = TRUE))
        return("toma de razón de emergencia (contratación)")
    if (grepl("aportaci[oó]n", t, ignore.case = TRUE)) return("aportación")
    if (grepl("ayuda humanitaria|acci[oó]n humanitaria", t, ignore.case = TRUE))
        return("ayuda humanitaria")
    "otro"
}

#' Lee las referencias del Consejo de Ministros (La Moncloa), las archiva y
#' extrae los puntos del
#' ámbito de cooperación y ayuda exterior. Idempotente.
coop_moncloa_referencias <-
    function(desde = "2023-01",
             hasta = format(Sys.Date(), "%Y-%m"),
             dir = file.path(.CV_DIR, "moncloa_referencias"),
             salida = "modelo/cooperacion/consejo_ministros.csv",
             pausa = 2) {
        dir.create(dir, recursive = TRUE, showWarnings = FALSE)
        if (!.cv_robots_ok(paste0(.MON, .CV_MON_REF))) {
            message("robots.txt de La Moncloa lo prohíbe")
            return(invisible(NULL))
        }
        ms <- seq(
            as.Date(paste0(desde, "-01")), as.Date(paste0(hasta, "-01")),
            by = "month"
        )
        lst <- list()
        for (m in format(ms)) {
            a <- as.integer(substr(m, 1, 4))
            me <- as.integer(substr(m, 6, 7))
            l <- tryCatch(
                .mon_listado(.CV_MON_REF, a, me), error = function(e) NULL
            )
            if (!is.null(l) && nrow(l)) lst[[length(lst) + 1]] <- l
            Sys.sleep(pausa)
        }
        lst <- if (length(lst)) do.call(rbind, lst) else return(invisible(NULL))
        filas <- list()
        for (i in seq_len(nrow(lst))) {
            fh <- file.path(
                dir, paste0(gsub("-", "", lst$fecha[i]), "-referencia.html")
            )
            if (!file.exists(fh)) {
                r <- tryCatch(
                    .cv_get(lst$url[i], ruta = fh, pausa = pausa),
                    error = function(e) {
                        message(
                            "sin descargar ", lst$url[i], ": ",
                            conditionMessage(e)
                        )
                        NULL
                    }
                )
                if (is.null(r)) next
            }
            .cv_anotar(
                lst$url[i], fh, "documento_oficial",
                paste("Referencia del Consejo de Ministros", lst$fecha[i]),
                lst$fecha[i]
            )
            x <- xml2::read_html(fh, encoding = "UTF-8")
            ps <- trimws(
                gsub(
                    "\\s+", " ",
                    gsub(
                        "[\u00a0\u2002\u2003\u2009]", " ",
                        xml2::xml_text(
                            xml2::xml_find_all(
                                x,
                                paste0("//section[@id='contentArticleBody']//l",
                                        "i|//section[@id='contentArticleBody']",
                                        "//p")
                            )
                        )
                    )
                )
            )
            ps <- ps[nzchar(ps)]
            # los puntos del orden del día que son un REAL DECRETO o un ACUERDO
            pt <- ps[grepl("^(REAL DECRETO|ACUERDO)\\b", ps)]
            pt <- pt[grepl(
                paste0(
                    "cooperaci[oó]n internacional|desarrollo ",
                    "sostenible|Fondo de Cooperaci|contribuci[oó]n ",
                    "voluntaria.*(Naciones ",
                    "Unidas|PNUD|GAVI|Organizaci[oó]n ",
                    "(Internacional|Mundial|Panamericana|para la ",
                    "Alimentaci)|Fondo|Banco|Cruz ",
                    "Roja|ACNUR|UNICEF|desarrollo|humanitari|refugiad)|",
                    "aportaci[oó]n ",
                    ".*(Gobierno|Organizaci[oó]n|Fondo|Naciones|Banco|",
                    "Programa)|ayuda ",
                    "humanitaria|acci[oó]n humanitaria|emergencia de las ",
                    "obras ",
                    ".*(Marruecos|extranjero|Larache|Embajada|Colegio)|",
                    "cooperaci[oó]n ",
                    "al desarrollo"
                ),
                pt, ignore.case = TRUE
            )]
            for (t in unique(pt)) {
                im <- regmatches(
                    t,
                    gregexpr(
                        "[0-9]{1,3}(?:\\.[0-9]{3})+(?:,[0-9]{1,2})?\\s+euros",
                        t, perl = TRUE
                    )
                )[[1]]
                filas[[length(filas) + 1]] <- data.frame(
                    fecha = lst$fecha[i], clase = .cv_clasif_cm(t), punto = t,
                    importe_eur = if (length(im)) .cv_num(
                        sub("\\s+euros", "", im[1])
                    ) else NA_real_,
                    enlace = lst$url[i], sha256 = .cv_sha(fh),
                    aportado_por = "regla:coop-concesion-v1",
                    stringsAsFactors = FALSE
                )
            }
        }
        if (!length(filas)) return(invisible(NULL))
        z <- do.call(rbind, filas)
        # pasada incremental: se conservan las reuniones no revisadas ahora
        prev <- .coop_leer(salida)
        if (!is.null(prev))
            z <- rbind(prev[!prev$fecha %in% lst$fecha, names(z)], z)
        z <- z[order(z$fecha, z$punto), ]
        utils::write.csv(
            z, salida, row.names = FALSE, fileEncoding = "UTF-8", na = ""
        )
        message(
            "Consejo de Ministros: ", length(unique(z$fecha)),
            " reuniones con puntos de cooperación, ", nrow(z), " puntos"
        )
        invisible(z)
    }

# --- 3. IATI (AECID)
# ------------------------------------------------------------
coop_iati_refrescar <- function(dir = file.path(.CV_DIR, "iati")) {
    url <- "https://www.aecid.es/documents/d/guest/aecid-activity"
    tmp <- tempfile(fileext = ".xml")
    r <- .cv_get(url, ruta = tmp, pausa = 1)
    if (is.null(r)) return(invisible(NA))
    sha <- .cv_sha(tmp)
    ex <- list.files(dir, "\\.xml$", full.names = TRUE)
    if (length(ex) && any(vapply(ex, .cv_sha, "") == sha)) {
        message("IATI sin cambios")
        return(invisible(FALSE))
    }
    dest <- file.path(
        dir, paste0("aecid-activity_", format(Sys.Date(), "%Y%m%d"), ".xml")
    )
    file.copy(tmp, dest)
    .cv_anotar(
        url, dest, "documento_oficial", "IATI AECID (actividades)",
        format(Sys.Date())
    )
    message("IATI nuevo: ", dest)
    invisible(TRUE)
}

# --- 4. BDNS: solo a mano (robots.txt)
# ------------------------------------------
#' La BDNS (infosubvenciones.es/bdnstrans) prohíbe en su robots.txt /api/ y
#' /GE/*/concesiones/consulta.
#' No se automatiza. Si una persona descarga a mano el CSV de concesiones, se
#' deja en
#' fuentes/COOPERACION/bdns/ y esta función lo lee y lo normaliza a
#' modelo/cooperacion/bdns_concesiones.csv.
coop_bdns_importar <-
    function(dir = file.path(.CV_DIR, "bdns"),
        salida = "modelo/cooperacion/bdns_concesiones.csv") {
        fs <- list.files(dir, "\\.csv$", full.names = TRUE)
        if (!length(fs)) {
            message("BDNS: ningún CSV descargado a mano en ", dir)
            return(invisible(NULL))
        }
        z <- do.call(rbind, lapply(fs, function(f) {
            d <- utils::read.csv(
                f, stringsAsFactors = FALSE, encoding = "UTF-8",
                check.names = FALSE,
                sep = if (grepl(";", readLines(f, 1)[1])) ";" else ","
            )
            d$archivo_sha256 <- .cv_sha(f)
            d$archivo <- basename(f)
            d
        }))
        utils::write.csv(z, salida, row.names = FALSE, fileEncoding = "UTF-8")
        invisible(z)
    }

# --- 5. Verificación de ejecución
# --------------------------------------------------
# Estado por proyecto (regla:coop-ejecucion-v1): sin rastro público < rastro de
# actividad < evaluado.
# Evidencias en modelo/cooperacion/ejecucion.csv. El catálogo de dominios por
# país está en
# modelo/cooperacion/verificacion_dominios.csv.
.cv_estado_ejecucion <- function(niveles) {
    # nivel: existencia (la entidad publica cuentas o memorias) < actividad (se
    # ejecuta) < resultado (informe final o evaluación)
    if (any(niveles == "resultado")) "evaluado"
    else if (any(niveles ==
        "actividad")) "rastro de actividad" else "sin rastro público"
}

#' Busca rastros de ejecución de un proyecto en la web de la entidad ejecutora
#' (robots.txt permitiendo)
#' y en la API abierta de GDELT DOC 2.0 (prensa mundial; documentada para uso
#' programático, 1 petición/5 s).
#' Solo propone candidatos: `aportado_por = asistente:claude`, sin verificar.
coop_ejecucion_buscar <-
    function(proyectos, salida = "modelo/cooperacion/ejecucion.csv", pausa = 6,
        max_por_proyecto = 5) {
        prev <- if (file.exists(salida)) utils::read.csv(
            salida, stringsAsFactors = FALSE, encoding = "UTF-8"
        ) else NULL
        nuevos <- list()
        for (i in seq_len(nrow(proyectos))) {
            p <- proyectos[i, ]
            if (!is.null(prev) && p$id %in% prev$proyecto_id &&
                !isTRUE(p$reintentar)) next
            q <- utils::URLencode(paste0('"', p$consulta, '"'))
            url <- paste0(
                "https://api.gdeltproject.org/api/v2/doc/doc?query=", q,
                "&mode=artlist&maxrecords=", max_por_proyecto,
                "&format=json&sort=datedesc"
            )
            tmp <- tempfile(fileext = ".json")
            r <- tryCatch(
                .cv_get(url, ruta = tmp, pausa = pausa, robots = FALSE),
                error = function(e) NULL
            )
            if (is.null(r)) next
            j <- tryCatch(jsonlite::fromJSON(tmp), error = function(e) NULL)
            if (is.null(j) || is.null(j$articles) || !NROW(j$articles)) next
            a <- j$articles
            for (k in seq_len(nrow(a)))
                nuevos[[length(nuevos) + 1]] <- data.frame(
                    proyecto_id = p$id, tipo = "prensa", enlace = a$url[k],
                    fecha = substr(a$seendate[k], 1, 8), medio = a$domain[k],
                    pais_medio = a$sourcecountry[k], titulo = a$title[k],
                    acredita = "menciona el proyecto o la entidad (candidato)",
                    sha256 = NA_character_,
                    aportado_por = "asistente:claude (sin verificar)",
                    stringsAsFactors = FALSE
                )
        }
        if (!length(nuevos)) return(invisible(prev))
        z <- do.call(rbind, nuevos)
        if (!is.null(prev)) z <- rbind(prev, z[!z$enlace %in% prev$enlace, ])
        utils::write.csv(z, salida, row.names = FALSE, fileEncoding = "UTF-8")
        invisible(z)
    }

# --- Pasada incremental
# --------------------------------------------------------------
#' Una pasada incremental: BOE nuevo → parseo → Consejo de Ministros (mes
#' anterior y actual) → IATI →
#' evidencias (opcional, GDELT con 15 s de pausa) → reexporta la página.
#' Idempotente.
cooperacion_vigilar <-
    function(desde_boe = "2000-01-01", exportar = TRUE, ejecucion = FALSE) {
        # escaneo.csv recuerda los días vistos; repasa los 3 últimos
        coop_boe_escanear(desde = desde_boe)
        coop_boe_parsear()
        coop_moncloa_referencias(desde = format(Sys.Date() - 45, "%Y-%m"))
        coop_iati_refrescar()
        # solo lee CSV bajados a mano; la BDNS no se automatiza
        coop_bdns_importar()
        if (ejecucion) {
            # amplía la cola por prioridad (importe, señalados, denominación)
            coop_ejecucion_cola(max_nuevos = 40)
            pr <- .coop_leer("modelo/cooperacion/ejecucion_proyectos.csv")
            # publicidad activa en la web de las entidades con dominio conocido
            coop_ejecucion_entidades()
            # Lealtad, Coordinadora de ONGD, editores IATI
            coop_ejecucion_directorios(pr$entidad)
            pr <- pr[pr$origen != "Partida del BOE", ]
            pr$consulta <- paste(pr$entidad, pr$pais)
            pr$reintentar <- FALSE
            coop_ejecucion_buscar(
                pr[, c("id", "consulta", "reintentar")], pausa = 15
            )
        }
        if (exportar) cooperacion_exportar()
        invisible(TRUE)
    }

# --- Lo que añade el exportador (cooperacion_exportar() lo mezcla en
# cooperacion.json) -----------
.coop_leer <- function(f) if (file.exists(f)) utils::read.csv(
    f, stringsAsFactors = FALSE, encoding = "UTF-8", na.strings = c("NA", "")
) else NULL

# Legislaturas (modelo/legislaturas/elecciones_generales.csv: del día de la
# elección a la siguiente) y
# gobiernos (modelo/cooperacion/gobiernos.csv: del nombramiento al siguiente).
# Cada año de la serie se reparte
# por PRORRATA DE DÍAS entre las legislaturas que lo cruzan; se omite una
# legislatura con menos del 50 % de sus
# días dentro de la serie. AOD/PIB y AOD/deuda: suma ponderada de AOD ÷ suma
# ponderada del denominador.
.coop_vivo <- function(anios) {
    gob <- .coop_leer("modelo/cooperacion/gobiernos.csv")
    if (!is.null(gob)) {
        gob <- gob[order(gob$desde), ]
        gob$hasta <- c(gob$desde[-1], NA)
    }
    el <- .coop_leer("modelo/legislaturas/elecciones_generales.csv")
    leg <- NULL
    if (!is.null(el)) {
        ex <- .coop_leer("modelo/cooperacion/legislaturas_extra.csv")
        if (!is.null(ex))
            el <- rbind(
                el[, c("voto", "leg", "tipo")], ex[, c("voto", "leg", "tipo")]
            )
        el <- el[el$tipo == "generales", ]
        el <- el[order(el$voto), ]
        ini <- as.Date(el$voto)
        fin <- c(ini[-1], NA)
        ya <- vapply(anios, function(a) a$a, 0)
        a0 <- as.Date(paste0(min(ya), "-01-01"))
        a1 <- as.Date(paste0(max(ya), "-12-31"))
        for (i in seq_len(nrow(el))) {
            f <- if (is.na(fin[i])) a1 else min(fin[i] - 1, a1)
            s <- max(ini[i], a0)
            if (f < s ||
                (
                    as.numeric(f - s) + 1) / as.numeric(min(
                    if (is.na(fin[i])) a1 else fin[i] - 1, a1
                ) - ini[i] + 1) < 0.5) next
            w <- vapply(anios, function(a) {
                y0 <- as.Date(paste0(a$a, "-01-01"))
                y1 <- as.Date(paste0(a$a, "-12-31"))
                max(
                    0, as.numeric(min(f, y1) - max(s, y0)) + 1
                ) / (as.numeric(y1 - y0) + 1)
            }, 0)
            g <- function(k) vapply(
                anios, function(a) as.numeric(a[[k]] %||% NA_real_), 0
            )
            aod <- g("aod_eur")
            aodk <- g("aod_const")
            hab <- g("habitantes")
            pib <- g("pib_eur")
            deu <- g("deuda_eur")
            ocu <- g("ocupados")
            ok <- w > 0
            gas <- vapply(
                anios, function(a) as.numeric(a$cofog$total %||% NA_real_), 0
            )
            # coste anual de un puesto
            # (modelo/cooperacion/coste_profesional.csv): el específico (médico,
            # docente) si está, y si no la media del sector (INE ETCL)
            cp <- .coop_leer("modelo/cooperacion/coste_profesional.csv")
            cpv <- function(sector, especifico) vapply(anios, function(a) {
                z <- cp[cp$anio == a$a, ]
                if (is.null(cp) || !nrow(z)) return(NA_real_)
                v <- z[[especifico]][1]
                if (!is.na(v)) as.numeric(v) else as.numeric(z[[sector]][1])
            }, 0)
            csan <- cpv("sanidad_eur_anual", "medico_eur_anual")
            cedu <- cpv("educacion_eur_anual", "docente_eur_anual")
            pesado <- function(cc) {
                u <- ok & !is.na(cc)
                if (!any(u) || sum(w[u]) / sum(w[ok]) < 0.5)
                    NA_real_ else sum(w[u] * cc[u]) / sum(w[u])
            }
            aod_med <- sum(w * aod, na.rm = TRUE) / sum(w[!is.na(aod)])
            rat <- function(den) {
                u <- ok & !is.na(den) & !is.na(aod)
                if (!any(u))
                    NA_real_ else 100 * sum(w[u] * aod[u]) / sum(w[u] * den[u])
            }
            # euros constantes (base del IPC): solo si TODOS los años con peso
            # tienen deflactor (si no, mezclaría euros de dos clases)
            cok <- all(!is.na(aodk[ok]))
            cte <- if (cok) list(
                aod_anual_const = round(
                    sum(w * aodk, na.rm = TRUE) / sum(w[!is.na(aodk)])
                ),
                aod_total_const = round(sum(w * aodk, na.rm = TRUE)),
                eur_por_ocupado_const = {
                    u <- ok & !is.na(ocu)
                    if (any(u))
                        round(
                            sum(
                                w[u] * aodk[u]
                            ) / (sum(w[u] * ocu[u]) / sum(w[u])),
                            1
                        ) else NA_real_
                },
                aod_hab_const = {
                    u <- ok & !is.na(hab)
                    if (any(u))
                        round(
                            sum(w[u] * aodk[u] / hab[u]) / sum(w[u]), 2
                        ) else NA_real_
                }
            ) else list()
            habl <- {
                u <- ok & !is.na(hab)
                if (any(u))
                    round(
                        sum(w[u] * aod[u] / hab[u]) / sum(w[u]), 2
                    ) else NA_real_
            }
            gb <- if (!is.null(gob)) gob[(
                is.na(gob$hasta) | as.Date(
                    gob$hasta
                ) > s) & as.Date(gob$desde) <= f, ] else NULL
            leg[[length(leg) + 1]] <- c(list(
                leg = el$leg[i], desde = format(s), hasta = format(f),
                anios = round(sum(w), 2),
                aod_anual = round(
                    sum(w * aod, na.rm = TRUE) / sum(w[!is.na(aod)])
                ),
                aod_total = round(sum(w * aod, na.rm = TRUE)),
                pib_pct = rat(pib), deuda_pct = rat(deu), gasto_pct = rat(gas),
                coste_sanidad = round(pesado(csan)),
                coste_educacion = round(pesado(cedu)),
                sanitarios_equiv = if (
                    is.na(pesado(csan))) NA_real_ else round(
                    aod_med / pesado(csan), -2
                ),
                docentes_equiv = if (is.na(pesado(cedu))) NA_real_ else round(
                    aod_med / pesado(cedu), -2
                ),
                deuda_pib_media = {
                    u <- ok & !is.na(deu) & !is.na(pib)
                    if (any(u))
                        100 * sum(
                            w[u] * deu[u]
                        ) / sum(w[u] * pib[u]) else NA_real_
                },
                deuda_por_ocupado = {
                    u <- ok & !is.na(deu) & !is.na(ocu)
                    if (any(u))
                        round(
                            sum(w[u] * deu[u]) / sum(w[u] * ocu[u])
                        ) else NA_real_
                },
                ocupados_medios = {
                    u <- ok & !is.na(ocu)
                    if (any(u))
                        round(sum(w[u] * ocu[u]) / sum(w[u])) else NA_real_
                },
                eur_por_ocupado = {
                    u <- ok & !is.na(ocu) & !is.na(aod)
                    if (any(u))
                        round(
                            sum(
                                w[u] * aod[u]
                            ) / (sum(w[u] * ocu[u]) / sum(w[u])),
                            1
                        ) else NA_real_
                },
                gobierno = if (is.null(gb)) NULL else paste(
                    unique(gb$nombre_corto), collapse = " / "
                ),
                aod_hab = habl
            ), cte)
        }
    }
    # viviendas ≈ AOD de la legislatura ÷ precio típico de una vivienda en
    # ciudad (modelo/cooperacion/precio_vivienda.csv:
    # un precio por año con fuente y sha256; se usa el del último año de la
    # legislatura con dato). Sin filas: sin dato.
    # equivalente en viviendas: cada año de la legislatura compra a SU precio
    # (modelo/cooperacion/precio_vivienda.csv, euros corrientes del mismo año
    # que la AOD):
    # viviendas = Σ (peso del año × AOD del año ÷ precio del año), con la misma
    # prorrata de días que la AOD
    pv <- .coop_leer("modelo/cooperacion/precio_vivienda.csv")
    if (!is.null(pv) && nrow(pv)) for (k in seq_along(leg)) {
        s0 <- as.Date(leg[[k]]$desde)
        f0 <- as.Date(leg[[k]]$hasta)
        viv <- 0
        aodc <- 0
        aodt <- 0
        for (a in anios) {
            y0 <- as.Date(paste0(a$a, "-01-01"))
            y1 <- as.Date(paste0(a$a, "-12-31"))
            w <- max(
                0, as.numeric(min(f0, y1) - max(s0, y0)) + 1
            ) / (as.numeric(y1 - y0) + 1)
            if (w > 0 && !is.null(a$aod_eur)) {
                aodt <- aodt + w * a$aod_eur
                pr <- pv$precio_eur[pv$anio == a$a]
                if (length(pr) && !is.na(pr)) {
                    viv <- viv + w * a$aod_eur / pr
                    aodc <- aodc + w * a$aod_eur
                }
            }
        }
        if (aodt > 0 && aodc / aodt >= 0.9) {
            leg[[k]]$viviendas <- round(viv, -2)
            leg[[k]]$precio_vivienda <- round(aodc / viv)
            leg[[k]]$precio_fuente <- paste0(
                "precio de cada año × 90 m², media ponderada ",
                round(aodc / viv), " €; ", pv$fuente[1], ", ", min(pv$anio),
                "-", max(pv$anio), "; ", pv$ambito[nrow(pv)]
            )
        }
    }
    # viviendas protegidas con calificación definitiva
    # (modelo/cooperacion/vivienda_protegida.csv, mensual): prorrata de días;
    # sin dato si cubre < 50 % de la legislatura
    vp <- .coop_leer("modelo/cooperacion/vivienda_protegida.csv")
    if (!is.null(vp) && nrow(vp)) for (k in seq_along(leg)) {
        s0 <- as.Date(leg[[k]]$desde)
        f0 <- as.Date(leg[[k]]$hasta)
        tot <- 0
        cub <- 0
        for (i in seq_len(nrow(vp))) {
            m0 <- as.Date(paste0(vp$mes[i], "-01"))
            m1 <- seq(m0, by = "month", length.out = 2)[2] - 1
            ov <- as.numeric(min(f0, m1) - max(s0, m0)) + 1
            if (ov > 0) {
                fr <- ov / (as.numeric(m1 - m0) + 1)
                tot <- tot + vp$viviendas[i] * fr
                cub <- cub + ov
            }
        }
        if (cub / (as.numeric(f0 - s0) + 1) >= 0.5) {
            leg[[k]]$vp_terminadas <- round(tot, -1)
            leg[[k]]$vp_cobertura <- round(cub / (as.numeric(f0 - s0) + 1), 2)
            leg[[k]]$vp_fuente <- paste0(
                "Ministerio de Vivienda, estadística de vivienda protegida ",
                "(calificaciones definitivas, planes estatales y autonómicos),",
                " vía ICANE, ",
                substr(min(vp$mes), 1, 4), "-", substr(max(vp$mes), 1, 4)
            )
        }
    }
    if (length(leg) > 1)
        for (k in 2:length(leg))
            leg[[k]]$deuda_pib_cambio <- if (is.na(leg[[k]]$deuda_pib_media) ||
                is.na(
                    leg[[k - 1]]$deuda_pib_media
                )) NA_real_ else leg[[k]]$deuda_pib_media - leg[[k -
                1]]$deuda_pib_media
    # equivalencias año a año (euros corrientes del año): viviendas = AOD ÷
    # precio del año; puestos-año sanitarios y docentes = AOD ÷ coste laboral
    # anual del puesto
    cpA <- .coop_leer("modelo/cooperacion/coste_profesional.csv")
    pvA <- .coop_leer("modelo/cooperacion/precio_vivienda.csv")
    vpA <- .coop_leer("modelo/cooperacion/vivienda_protegida.csv")
    eqa <- lapply(anios, function(a) {
        ao <- as.numeric(a$aod_eur %||% NA)
        pr <- if (is.null(pvA)) NA else pvA$precio_eur[pvA$anio == a$a][1]
        cz <- if (is.null(cpA)) NULL else cpA[cpA$anio == a$a, ]
        cs <- if (is.null(cz) ||
            !nrow(cz)) NA else if (
            !is.na(
                cz$medico_eur_anual[1]
            )) cz$medico_eur_anual[1] else cz$sanidad_eur_anual[1]
        ce <- if (is.null(cz) ||
            !nrow(cz)) NA else if (
            !is.na(
                cz$docente_eur_anual[1]
            )) cz$docente_eur_anual[1] else cz$educacion_eur_anual[1]
        vpa <- if (is.null(vpA)) NA else {
            z <- vpA$viviendas[substr(vpA$mes, 1, 4) == a$a]
            if (length(z) >= 12) sum(z) else NA
        }
        list(
            a = a$a, aod = ao, precio = pr,
            viv = if (is.na(ao) || is.na(pr)) NA_real_ else ao / pr,
            coste_san = cs,
            san = if (is.na(ao) || is.na(cs)) NA_real_ else ao / cs,
            coste_edu = ce,
            edu = if (is.na(ao) || is.na(ce)) NA_real_ else ao / ce, vp = vpa
        )
    })
    vs <- .coop_leer("modelo/cooperacion/vivienda_social_ref.csv")
    vsoc <- if (is.null(vs)) NULL else {
        es <- vs[vs$geo == "ES", ]
        hog <- es$hogares_es_miles[1] * 1e3
        list(
            anio = es$anio[1], hogares = hog,
            cuotas = lapply(
                seq_len(nrow(vs)),
                function(i) list(
                    pais = vs$pais[i], geo = vs$geo[i], cuota = vs$cuota_pct[i],
                    deficit = if (vs$geo[i] == "ES") NA else round(
                        (vs$cuota_pct[i] - es$cuota_pct[1]) / 100 * hog, -3
                    )
                )
            ),
            serie = {
                z <- .coop_leer("modelo/cooperacion/vivienda_social_serie.csv")
                if (is.null(z))
                    list() else lapply(
                    seq_len(nrow(z)),
                    function(i) list(
                        a = z$anio[i], es = z$cuota_es_pct[i],
                        ue = z$cuota_ue_pct[i],
                        hogares = z$hogares_es_miles[i] * 1e3,
                        deficit = round(
                            (
                                z$cuota_ue_pct[i] -
                                    z$cuota_es_pct[i]) / 100 *
                                z$hogares_es_miles[i] * 1e3,
                            -3
                        )
                    )
                )
            },
            fuente = vs$fuente[1], nota = vs$nota[1]
        )
    }
    # vivienda_social (proxy de EU-SILC) retirado de la salida pública: incluía
    # la cesión gratuita familiar y engañaba (ver la ficha); vsoc se conserva
    # solo en memoria
    list(
        equiv_anual = eqa, gobiernos = if (is.null(gob)) list() else gob,
        legislaturas = if (is.null(leg)) list() else leg,
        concesiones_directas = .coop_leer(
            "modelo/cooperacion/concesiones_directas.csv"
        ),
        consejo_ministros = .coop_leer(
            "modelo/cooperacion/consejo_ministros.csv"
        ),
        socios = {
            z <- .coop_leer("modelo/programas/gobiernos.csv")
            if (is.null(z))
                list() else z[z$papel == "socio", c("legislatura", "siglas")]
        },
        iati_denom = tryCatch(.coop_iati_denom(), error = function(e) NULL),
        paci = .coop_leer("modelo/cooperacion/paci_resumen.csv"),
        crs = .coop_leer("modelo/cooperacion/crs_resumen.csv"),
        logos = .coop_leer("modelo/cooperacion/logos.csv"),
        continentes = .coop_leer("modelo/cooperacion/continentes.csv"),
        ejecucion = .coop_ejecucion_resumen()
    )
}

# Estado de ejecución por proyecto (regla:coop-ejecucion-v1):
# ejecucion_proyectos.csv + ejecucion.csv
.coop_ejecucion_resumen <- function() {
    pr <- .coop_leer("modelo/cooperacion/ejecucion_proyectos.csv")
    ev <- .coop_leer("modelo/cooperacion/ejecucion.csv")
    if (is.null(pr)) return(NULL)
    if (is.null(ev))
        ev <- data.frame(
            proyecto_id = character(), tipo = character(), enlace = character(),
            fecha = character(), medio = character(), pais_medio = character(),
            acredita = character(), sha256 = character(), fuerza = character(),
            aportado_por = character(), nivel = character()
        )
    # publicidad activa de la entidad (Ley 19/2013): nivel «existencia», se
    # adjunta a los proyectos de esa entidad
    en <- .coop_leer("modelo/cooperacion/ejecucion_entidades.csv")
    ew <- .coop_leer("modelo/cooperacion/entidades_web.csv")
    if (!is.null(en) && !is.null(ew)) {
        nrm <- function(x) gsub(
            "[^a-z0-9]+", " ", tolower(iconv(x, to = "ASCII//TRANSLIT"))
        )
        ex <- list()
        for (i in seq_len(nrow(pr))) {
            k <- which(
                vapply(
                    ew$patron,
                    function(p) grepl(
                        p, nrm(paste(pr$entidad[i], pr$proyecto[i])),
                        perl = TRUE
                    ),
                    TRUE
                )
            )
            if (!length(k)) next
            e <- en[en$entidad == ew$entidad[k[1]] & !is.na(
                en$enlace
            ), , drop = FALSE]
            if (nrow(e))
                ex[[length(ex) + 1]] <- data.frame(
                    proyecto_id = pr$id[i], tipo = "transparencia_entidad",
                    enlace = e$enlace, fecha = e$fecha,
                    medio = ew$entidad[k[1]], pais_medio = NA,
                    acredita = paste0(
                        "la entidad publica en su web: ", e$texto,
                        " (existencia de publicidad activa; no prueba la ",
                        "ejecución de este proyecto)"
                    ),
                    sha256 = e$sha256, fuerza = "enlace en la portada",
                    aportado_por = e$aportado_por, nivel = "existencia",
                    stringsAsFactors = FALSE
                )
        }
        if (length(ex)) {
            ex <- do.call(rbind, ex)
            ev <- rbind(ev[, names(ex)], ex[, names(ex)])
        }
    }
    # directorios públicos (Lealtad, Coordinadora de ONGD, editores IATI):
    # correspondencia por nombre, nivel «existencia»
    co <- .coop_leer("modelo/cooperacion/ejecucion_correspondencia.csv")
    if (!is.null(co)) {
        et <- c(
            lealtad = "acreditada por Fundación Lealtad",
            coordinadora = "miembro de la Coordinadora de ONGD",
            iati = "editor en el registro IATI"
        )
        ex <- list()
        for (i in seq_len(nrow(pr))) {
            z <- co[co$entidad == pr$entidad[i], , drop = FALSE]
            if (!nrow(z)) next
            ex[[length(ex) + 1]] <- data.frame(
                proyecto_id = pr$id[i], tipo = paste0("directorio_", z$fuente),
                enlace = z$url, fecha = z$fecha, medio = z$fuente,
                pais_medio = NA,
                acredita = paste0(
                    "la entidad figura como ", et[z$fuente],
                    " (existencia; correspondencia por nombre, sin verificar)"
                ),
                sha256 = NA, fuerza = "directorio público",
                aportado_por = z$aportado_por, nivel = "existencia",
                stringsAsFactors = FALSE
            )
        }
        if (length(ex)) {
            ex <- do.call(rbind, ex)
            ev <- rbind(ev[, names(ex)], ex[, names(ex)])
        }
    }
    pr$estado <- vapply(
        pr$id, function(i) .cv_estado_ejecucion(ev$nivel[ev$proyecto_id == i]),
        ""
    )
    pr$regla <- "regla:coop-ejecucion-v1"
    list(
        proyectos = lapply(
            seq_len(nrow(pr)),
            function(i) c(
                as.list(pr[i, ]),
                list(
                    evidencias = ev[ev$proyecto_id == pr$id[i], , drop = FALSE]
                )
            )
        ),
        cobertura = list(
            proyectos = nrow(pr),
            sin_rastro = sum(pr$estado == "sin rastro público"),
            con_publicidad_entidad = sum(
                vapply(
                    pr$id,
                    function(i) any(
                        ev$nivel[ev$proyecto_id == i] == "existencia"
                    ),
                    TRUE
                )
            ),
            actividad = sum(pr$estado == "rastro de actividad"),
            evaluado = sum(pr$estado == "evaluado"), evidencias = nrow(ev)
        )
    )
}

# --- Publicidad activa de las entidades (Ley 19/2013, art. 3.b)
# ----------------------------------
#' Busca en la portada de la web de cada entidad
#' (modelo/cooperacion/entidades_web.csv) enlaces a su portal
#' de transparencia, memorias, cuentas anuales, auditorías o subvenciones. Un
#' hallazgo acredita solo la
#' EXISTENCIA de publicidad activa (nivel «existencia»); no prueba la ejecución
#' de un proyecto concreto.
#' Respeta robots.txt, pausa de 3 s, archiva la portada con sha256 y añade filas
#' a ejecucion_entidades.csv.
coop_ejecucion_entidades <-
    function(csv = "modelo/cooperacion/entidades_web.csv",
        dir = file.path(.CV_DIR, "entidades"),
             salida = "modelo/cooperacion/ejecucion_entidades.csv",
             pausa = 3) {
        z <- .coop_leer(csv)
        if (is.null(z)) return(invisible(NULL))
        dir.create(dir, recursive = TRUE, showWarnings = FALSE)
        rx <-
            paste0("transparen|memoria|cuentas? anuales|auditor|subvencion|",
                    "informe anual|rendici[oó]n de cuentas|annual report|",
                    "financial|accountab")
        filas <- list()
        for (i in seq_len(nrow(z))) {
            fh <- file.path(
                dir,
                paste0(gsub("[^a-z0-9]+", "_", tolower(z$entidad[i])), ".html")
            )
            r <- tryCatch(
                .cv_get(z$web[i], ruta = fh, pausa = pausa),
                error = function(e) NULL
            )
            if (is.null(r)) {
                filas[[length(filas) + 1]] <- data.frame(
                    entidad = z$entidad[i], web = z$web[i], enlace = NA,
                    texto = "sin acceso (robots, error o bloqueo)", sha256 = NA,
                    stringsAsFactors = FALSE
                )
                next
            }
            x <- tryCatch(xml2::read_html(fh), error = function(e) NULL)
            if (is.null(x)) next
            a <- xml2::xml_find_all(x, "//a[@href]")
            tx <- trimws(gsub("\\s+", " ", xml2::xml_text(a)))
            hr <- xml2::xml_attr(a, "href")
            ok <- grepl(
                rx, paste(tx, hr), ignore.case = TRUE
            ) & nzchar(tx) & nchar(tx) < 90
            hr <- vapply(
                hr[ok],
                function(h) if (grepl("^https?://", h)) h else paste0(
                    sub("/$", "", z$web[i]), if (grepl("^/", h)) "" else "/", h
                ),
                ""
            )
            k <- !duplicated(hr)
            hr <- head(hr[k], 4)
            tx <- head(tx[ok][k], 4)
            if (!length(hr))
                filas[[length(filas) + 1]] <- data.frame(
                    entidad = z$entidad[i], web = z$web[i], enlace = NA,
                    texto = paste0(
                        "portada sin enlaces a transparencia, memorias o ",
                        "cuentas"
                    ),
                    sha256 = .cv_sha(fh), stringsAsFactors = FALSE
                )
            else for (j in seq_along(hr)) filas[[length(
                filas
            ) + 1]] <- data.frame(
                entidad = z$entidad[i], web = z$web[i], enlace = hr[j],
                texto = tx[j], sha256 = .cv_sha(fh), stringsAsFactors = FALSE
            )
        }
        o <- do.call(rbind, filas)
        o$nivel <- "existencia"
        o$fecha <- format(Sys.Date())
        o$aportado_por <-
            "regla:coop-ejecucion-v1 (enlace en la portada; sin verificar)"
        utils::write.csv(
            o, salida, row.names = FALSE, fileEncoding = "UTF-8", na = ""
        )
        invisible(o)
    }

# --- Cola priorizada de proyectos a revisar (incremental)
# ----------------------------------------
#' Añade a ejecucion_proyectos.csv los siguientes `max_nuevos` proyectos del
#' BOE, por prioridad: primero los de
#' más importe (los `n_top` mayores), luego los señalados de la fuente
#' declarada y luego los de denominación poco
#' clara. Cada semana entran más, hasta agotar el listado. Solo toma lo que ya
#' está en cooperacion_partidas.json.
coop_ejecucion_cola <-
    function(max_nuevos = 40, n_top = 150, salida = paste0("modelo/cooperacion",
            "/ejecucion_proyectos.csv")) {
        pa <- jsonlite::read_json(
            "web/datos/cooperacion_partidas.json", simplifyVector = TRUE
        )
        pa <- pa[!is.na(pa$p) & !is.na(pa$i) & !grepl("^total\\.?$",
            trimws(pa$p), ignore.case = TRUE
        ), ]
        pa$id <- paste0(
            "boe-", pa$d, "-",
            vapply(
                paste(pa$b, pa$p, pa$i),
                function(x) substr(digest::digest(x, algo = "md5"), 1, 6), ""
            )
        )
        top <- head(pa$id[order(-pa$i)], n_top)
        cb <- pa$id[!is.na(pa$cb) & pa$cb]
        dn <- pa$id[!is.na(pa$dn) & nzchar(pa$dn)]
        orden <- unique(c(top, cb, dn, pa$id[order(-pa$i)]))
        prev <- .coop_leer(salida)
        ya <- if (is.null(prev)) character() else prev$id
        nuevos <- head(setdiff(orden, ya), max_nuevos)
        if (!length(nuevos)) return(invisible(prev))
        z <- pa[match(nuevos, pa$id), ]
        add <- data.frame(
            id = z$id, proyecto = z$p, entidad = z$b,
            pais = ifelse(is.na(z$pa), "", z$pa), importe_eur = z$i,
            fecha = z$f, fuente_primaria = z$d, origen = "Partida del BOE",
            aportado_por = "regla:coop-ejecucion-v1 (cola por prioridad)",
            stringsAsFactors = FALSE
        )
        out <- if (is.null(prev)) add else rbind(prev[, names(add)], add)
        utils::write.csv(
            out, salida, row.names = FALSE, fileEncoding = "UTF-8", na = ""
        )
        invisible(out)
    }

# --- Directorios de entidades: Fundación Lealtad, Coordinadora de ONGD,
# editores IATI -------------------
.cv_toks <- function(x) {
    t <- strsplit(
        gsub("[^a-z0-9]+", " ", tolower(iconv(x, to = "ASCII//TRANSLIT"))), " "
    )[[1]]
    setdiff(
        t[nchar(t) > 1],
        c(
            "de", "la", "el", "los", "las", "y", "del", "en", "para", "por",
            "con", "ong", "ongd", "fundacion", "asociacion", "federacion",
            "the", "of", "and"
        )
    )
}
.cv_match <- function(entidad, nombres, umbral = 0.6) {
    te <- .cv_toks(sub("\\(.*$", "", entidad))
    if (length(te) < 1) return(NULL)
    sc <- vapply(nombres, function(n) {
        tn <- .cv_toks(n)
        if (!length(tn))
            0 else length(intersect(te, tn)) / length(union(te, tn))
    }, 0)
    if (max(sc) < umbral) return(NULL)
    list(i = which.max(sc), puntuacion = round(max(sc), 2))
}

#' Busca cada entidad en tres directorios públicos y guarda la correspondencia
#' en un CSV editable
#' (modelo/cooperacion/ejecucion_correspondencia.csv). Fundación Lealtad:
#' ong-sitemap.xml (pausa 10 s al
#' abrir su ficha); Coordinadora de ONGD: organizaciones-sitemap.xml; IATI:
#' lista de editores del registro.
#' El registro de ONGD calificadas de la AECID no tiene índice enumerable (solo
#' a mano). Robots.txt respetado.
coop_ejecucion_directorios <-
    function(entidades, salida = paste0("modelo/cooperacion/ejecucion_correspo",
            "ndencia.csv"), max_fichas = 8, dir = file.path(.CV_DIR,
                "directorios")) {
        dir.create(dir, recursive = TRUE, showWarnings = FALSE)
        prev <- .coop_leer(salida)
        entidades <- setdiff(
            unique(entidades), if (is.null(prev)) character() else prev$entidad
        )
        if (!length(entidades)) return(invisible(prev))
        slugs <- function(sm, patron) {
            f <- file.path(dir, sm$f)
            if (!file.exists(f)) .cv_get(sm$url, ruta = f, pausa = 3)
            if (!file.exists(f)) return(NULL)
            u <- regmatches(
                readLines(f, warn = FALSE),
                gregexpr("<loc>[^<]+</loc>", readLines(f, warn = FALSE))
            )
            u <- gsub("</?loc>", "", unlist(u))
            u <- u[grepl(patron, u)]
            data.frame(
                url = u, nombre = gsub("-", " ", sub("/$", "", basename(u))),
                stringsAsFactors = FALSE
            )
        }
        D <- list(
            lealtad = slugs(
                list(
                    url = "https://fundacionlealtad.org/ong-sitemap.xml",
                    f = "lealtad_ong_sitemap.xml"
                ),
                "/ong/[^/]+/?$"
            ),
            coordinadora = slugs(
                list(
                    url = paste0("https://coordinadoraongd.org/organizaciones-",
                                  "sitemap.xml"),
                    f = "coordinadora_organizaciones_sitemap.xml"
                ),
                "/organizaciones/[^/]+/?$"
            )
        )
        io <- file.path(dir, "iati_organizaciones.json")
        if (!file.exists(io))
            .cv_get(
                paste0("https://iatiregistry.org/api/3/action/organization_lis",
                        "t?all_fields=true"),
                ruta = io, pausa = 2, robots = FALSE
            )
        if (file.exists(io)) {
            o <- jsonlite::read_json(io, simplifyVector = TRUE)$result
            D$iati <- data.frame(
                url = paste0("https://iatiregistry.org/publisher/", o$name),
                nombre = o$title, paquetes = o$package_count,
                stringsAsFactors = FALSE
            )
        }
        filas <- list()
        fichas <- 0
        for (e in entidades) for (fu in names(D)) {
            d <- D[[fu]]
            if (is.null(d) || !nrow(d)) next
            m <- .cv_match(e, d$nombre)
            if (is.null(m)) next
            acre <- NA
            # comprueba la ficha (pausa de 10 s por su Crawl-delay)
            if (fu == "lealtad" && fichas < max_fichas) {
                fh <- file.path(
                    dir,
                    paste0(
                        "lealtad_", basename(sub("/$", "", d$url[m$i])), ".html"
                    )
                )
                fichas <- fichas + 1
                if (!file.exists(fh))
                    tryCatch(
                        .cv_get(d$url[m$i], ruta = fh, pausa = 10),
                        error = function(e) NULL
                    )
                if (file.exists(fh)) {
                    acre <- grepl(
                        "ONG Acreditada",
                        paste(readLines(fh, warn = FALSE), collapse = " ")
                    )
                    .cv_anotar(
                        d$url[m$i], fh, "texto",
                        paste("Ficha de Fundación Lealtad:", d$nombre[m$i]), NA
                    )
                }
            }
            filas[[length(filas) + 1]] <- data.frame(
                entidad = e, fuente = fu, nombre_fuente = d$nombre[m$i],
                url = d$url[m$i], puntuacion = m$puntuacion,
                comprobado_en_ficha = acre,
                metodo = "coincidencia de palabras del nombre (≥0,6)",
                fecha = format(Sys.Date()),
                aportado_por = paste0(
                    "asistente:claude (correspondencia automática, sin ",
                    "verificar; editable)"
                ),
                stringsAsFactors = FALSE
            )
        }
        out <- if (length(filas)) do.call(rbind, filas) else NULL
        if (!is.null(prev) && !is.null(out))
            out <- rbind(
                prev, out[, names(prev)]
            ) else if (is.null(out)) out <- prev
        if (!is.null(out))
            utils::write.csv(
                out, salida, row.names = FALSE, fileEncoding = "UTF-8", na = ""
            )
        invisible(out)
    }

# Denominación poco clara (regla:coop-denominacion-v1) aplicada a los títulos
# del IATI de la AECID: importe de los compromisos (tipo 2) por año
.coop_iati_denom <-
    function(f = file.path(.CV_DIR, "iati", "aecid-activity.xml")) {
        if (!file.exists(f) || !exists(".coop_denominacion")) return(NULL)
        x <- xml2::read_xml(f)
        acts <- xml2::xml_find_all(x, "//iati-activity")
        mp <- jsonlite::read_json("web/datos/cooperacion_mapa.json")$features
        nombres <- vapply(mp, function(z) z$properties$n, "")
        filas <- lapply(acts, function(a) {
            tr <- xml2::xml_find_all(
                a, "transaction[transaction-type/@code='2']"
            )
            if (!length(tr)) return(NULL)
            anio <- as.integer(
                substr(
                    xml2::xml_attr(
                        xml2::xml_find_first(tr, "transaction-date"), "iso-date"
                    ),
                    1, 4
                )
            )
            val <- as.numeric(xml2::xml_text(xml2::xml_find_first(tr, "value")))
            data.frame(
                titulo = xml2::xml_text(
                    xml2::xml_find_first(a, "title/narrative")
                ),
                anio = anio, eur = val, stringsAsFactors = FALSE
            )
        })
        z <- do.call(rbind, filas)
        z <- z[!is.na(z$eur) & !is.na(z$anio), ]
        z$dn <- .coop_denominacion(
            z$titulo, rep(NA_character_, nrow(z)), nombres
        )
        z$poco <- !is.na(z$dn) & nzchar(z$dn)
        a <- split(z, z$anio)
        lapply(names(a), function(k) list(
            a = as.integer(k), n = nrow(a[[k]]), eur = round(sum(a[[k]]$eur)),
            poco = round(sum(a[[k]]$eur[a[[k]]$poco]))
        ))
    }

# --- Seguimiento PACI (DGPOLDES): volcados anuales de la AOD española proyecto
# a proyecto (todas las administraciones) ---------
# Zips de cooperacionespanola.es archivados en fuentes/COOPERACION/paci/
# (seg_paci_2000..2008, seguimiento_aod_2015_volcado_4…).
# Resumen por año → modelo/cooperacion/paci_resumen.csv: intervenciones,
# importe, importe con título, importe de denominación poco clara.
coop_paci_resumir <-
    function(dir = file.path(.CV_DIR, "paci"),
        salida = "modelo/cooperacion/paci_resumen.csv") {
        norm <- function(x) tolower(
            iconv(as.character(x), to = "ASCII//TRANSLIT")
        )
        tmp <- tempfile()
        dir.create(tmp)
        mp <- jsonlite::read_json("web/datos/cooperacion_mapa.json")$features
        nombres <- vapply(mp, function(z) z$properties$n, "")
        oecd <- jsonlite::read_json(
            "web/datos/cooperacion.json", simplifyVector = FALSE
        )$anios
        aodt <- stats::setNames(
            vapply(oecd, function(a) as.numeric(a$aod_eur %||% NA), 0),
            vapply(oecd, function(a) as.character(a$a), "")
        )
        aodb <- stats::setNames(
            vapply(
                oecd,
                function(a) as.numeric(a$aod_eur %||% NA) * as.numeric(
                    a$bilateral_usd %||% NA
                ) / as.numeric(a$aod_usd %||% NA),
                0
            ),
            vapply(oecd, function(a) as.character(a$a), "")
        )
        fichas <- list(
            "2000" = c("seg_paci_2000.zip", "Listado", 1),
            "2001" = c("seg_paci_2001.zip", "Listado", 1),
            "2002" = c("seg_paci_2002.zip", "Listado", 1),
            "2003" = c("seg_paci_2003.zip", "Listado", 1),
            "2004" = c("seg_paci_2004.zip", "bilaterales", 1),
            "2005" = c("seg_paci_2005.zip", "Bilaterales", 1),
            "2006" = c("seg_paci_2006.zip", "Listado", "BILB"),
            "2007" = c("seg_paci_2007.zip", "Volcado", 2),
            "2008" = c("seg_paci_2008.zip", "xlsx", 1),
            "2015" = c(
                "seguimiento_aod_2015_volcado_4_cooperacion_espanola.zip",
                "xlsx", 1
            )
        )
        out <- list()
        for (y in names(fichas)) {
            z <- fichas[[y]]
            d0 <- file.path(tmp, y)
            dir.create(d0)
            utils::unzip(file.path(dir, z[1]), exdir = d0)
            f <- list.files(
                d0, pattern = z[2], full.names = TRUE, recursive = TRUE,
                ignore.case = TRUE
            )
            f <- f[grepl("\\.xlsx?$", f)][1]
            sh <- if (grepl("^[0-9]+$", z[3])) as.integer(z[3]) else z[3]
            raw <- suppressMessages(
                readxl::read_excel(
                    f, sheet = sh, col_names = FALSE, .name_repair = "minimal",
                    col_types = "text"
                )
            )
            hi <- which(
                vapply(
                    seq_len(min(40, nrow(raw))),
                    function(i) sum(
                        grepl("titulo", norm(unlist(raw[i, ])))
                    ) >= 1 && sum(!is.na(unlist(raw[i, ]))) >= 4,
                    TRUE
                )
            )[1]
            h <- norm(unlist(raw[hi, ]))
            d <- raw[-seq_len(hi), ]
            names(d) <- paste0("c", seq_along(h))
            it <- which(grepl("titulo", h))[1]
            ide <- which(
                grepl(
                    paste0(
                        "descripcion (resumida|del ",
                        "proyec|proy)|^05|descripcion$|^desc\\. ",
                        "proy|descripcion resumi"
                    ),
                    h
                )
            )[1]
            pat <-
                paste0("impgasto|importe gasto|importe total|12\\. total|",
                        "importe aod|^importedesembolsoaod|aod total neta|",
                        "importecomprometidoaod")
            ia <- which(grepl(pat, h))[1]
            num <- function(x) vapply(x, function(v) {
                if (is.na(v)) return(NA_real_)
                v <- trimws(v)
                if (grepl("^-?[0-9.]+(E[+-]?[0-9]+)?$", v))
                    return(as.numeric(v))
                if (grepl("^-?[0-9]{1,3}(\\.[0-9]{3})*(,[0-9]+)?\\s*€?$", v))
                    return(
                        as.numeric(
                            gsub(
                                ",", ".",
                                gsub("\\.", "", gsub("[^0-9,.-]", "", v))
                            )
                        )
                    )
                NA_real_
            }, 0)
            # desembolso, como la OCDE (no el comprometido)
            if (y == "2015") ia <- which(h == "importedesembolsoaod")[1]
            # cabecera con el importe como número: la columna numérica de mayor
            # suma tras el título
            if (is.na(ia) || y %in% c("2007", "2008")) {
                cand <- setdiff(seq_along(h), c(it, ide))
                sums <- vapply(cand, function(j) {
                    v <- suppressWarnings(as.numeric(unlist(d[[j]])))
                    if (mean(!is.na(v)) > 0.8) sum(v, na.rm = TRUE) else -1
                }, 0)
                hn <- suppressWarnings(as.numeric(unlist(raw[hi, ])))
                # la cabecera trae el total de la columna
                hit <- cand[!is.na(hn[cand]) & hn[cand] > 0 & abs(
                    sums[match(cand, cand)] - hn[cand]
                ) / hn[cand] < 0.02]
                ia <- if (length(hit)) hit[1] else cand[which.max(sums)]
                imp <- suppressWarnings(as.numeric(unlist(d[[ia]])))
            } else imp <- if (y == "2015") suppressWarnings(
                as.numeric(unlist(d[[ia]]))
            ) else num(unlist(d[[ia]]))
            tit <- unlist(d[[it]])
            des <- if (is.na(ide)) rep("", nrow(d)) else unlist(d[[ide]])
            # sin título = fila de total o subtotal, no un proyecto
            val <- !is.na(imp) & !is.na(tit) & nchar(trimws(tit)) > 2
            ok <- val & imp > 0
            tx <- paste(
                ifelse(is.na(tit), "", tit), ifelse(is.na(des), "", des)
            )
            ctit <- ok & !is.na(tit) & nchar(trimws(tit)) > 3 & !grepl(
                "^(nd|n/d|-+)$", norm(trimws(tit))
            )
            dn <- .coop_denominacion(
                ifelse(ctit, trimws(tx), NA_character_),
                rep(NA_character_, length(tx)), nombres
            )
            poco <- ok & !is.na(dn) & nzchar(dn)
            out[[y]] <- data.frame(
                anio = as.integer(y), intervenciones = sum(ok),
                eur_total = round(sum(imp[ok])),
                eur_neto = round(sum(imp[val])),
                eur_con_titulo = round(sum(imp[ctit])),
                eur_poco_clara = round(sum(imp[poco])),
                aod_ocde_eur = unname(
                    if (y %in% c("2007", "2008", "2015")) aodt[y] else aodb[y]
                ),
                universo_ocde = if (y %in%
                    c(
                        "2007", "2008", "2015"
                    )) "AOD total (incluye multilateral)" else "AOD bilateral",
                hoja = if (is.character(sh)) sh else excel_sheets_nombre(f, sh),
                archivo = basename(f),
                fuente = paste0(
                    "Seguimiento PACI, volcado anual de la AOD española ",
                    "proyecto a proyecto (DGPOLDES, cooperacionespanola.es); ",
                    "todas las administraciones"
                ),
                aportado_por = paste0(
                    "regla:coop-paci-v1 (importe leído de la columna de ",
                    "importe de cada volcado, sin verificar)"
                ),
                stringsAsFactors = FALSE
            )
            message(
                "PACI ", y, ": ", sum(ok), " intervenciones, ",
                round(sum(imp[ok]) / 1e6), " M€ (col ", h[ia], ")"
            )
        }
        z <- do.call(rbind, out)
        utils::write.csv(z, salida, row.names = FALSE, fileEncoding = "UTF-8")
        invisible(z)
    }
excel_sheets_nombre <- function(f, i) readxl::excel_sheets(f)[i]
