# =============================================================================
# contraste_mercados.R  —  Euríbor, carburantes, electricidad y población
# extranjera
# (notas/plan_cifras.md)
#
# Reglas fijas y públicas, sin modelo: cada una detecta sus frases con patrones
# locales (sin la API) y las compara con una serie descargada y archivada con
# sha256 (acervo_documento). Autor «regla:<serie>-v1». Con los mismos datos, el
# mismo resultado. Pausa de 3 s y User-Agent del proyecto en cada descarga.
#
#   contraste_euribor()      regla:bce-euribor-v1      Euríbor a 12 meses (BCE,
#   API de datos: mensual y diaria)
#   contraste_carburantes()  regla:ue-petrolero-v1     gasolina 95 y gasóleo,
#   España, con impuestos (Boletín Petrolero UE, semanal)
#   contraste_electricidad() regla:ree-omie-v2         precio del mercado
#   diario: media mensual (REE) y diaria (OMIE)
#   contraste_extranjeros()  regla:ine-ecp-extranjeros-v3  población extranjera
#   / nacida fuera (INE ECP, tablas 56936 y 56937)
#   contrastes_mercados()    las lanza todas
# robots.txt: BCE, REE (apidatos), energy.ec.europa.eu, OMIE (file-download) y
# INE (csv_bdsc) no lo vetan.
# =============================================================================

.MK_NUM <- "(\\d{1,3}(?:\\.\\d{3})+|\\d+(?:,\\d+)?)"
.MK_FUT <- paste0(
    "(previs|prev[ée]|prevemos|estim|proyec|augura|calcula|pron[óo]stic|",
    "podr[áa]|podr[íi]a|ser[áa]n?(?!\\p{L})|subir[áa]|bajar[áa]|llegar[áa]|esperamos|",
    "se ",
    "espera|escenario|objetivo|probablemente|todo ",
    "el invierno|si sigue|si contin|hipot[ée]tic|habr[áa])"
)

.mk_cand <- function(con, patron) {
    a <- DBI::dbGetQuery(con, "
        SELECT a.id, a.literal, substr(COALESCE(p.publicado_en,
                a.fecha_dicho, a.creado_en),
            1, 10) AS emision
        FROM afirmacion a
        LEFT JOIN transcripcion tr ON tr.id = substr(a.origen_id, 1,
            instr(a.origen_id, '#') - 1)
        LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id
        WHERE a.tipo = 'dato' AND a.origen_tipo != 'comentario_yt' AND
            a.verificado_por IS NULL AND ((a.estado = 'pendiente' AND
            a.contrastado_por IS NULL) OR a.contrastado_por =
            'regla:triaje-v1')")
    a <- a[
        !duplicated(a$id) &
            grepl(patron, a$literal, ignore.case = TRUE, perl = TRUE) &
            !is.na(a$emision),
    ]
    a
}
.mk_reset <- function(con, autor) if (!isTRUE(getOption("realidad.cd_seco",
    FALSE))) DBI::dbExecute(con,
    "UPDATE afirmacion
    SET estado = 'pendiente', documento_id = NULL, nota_contraste = NULL,
        contrastado_por = NULL
    WHERE contrastado_por = ? AND verificado_por IS NULL", params = list(autor))
# Modo seco (options(realidad.cd_seco = TRUE)): no escribe nada.
.mk_contrastar <- function(...) if (
    isTRUE(getOption("realidad.cd_seco", FALSE))
) invisible(NULL) else afirmacion_contrastar(...)
.mk_es <- function(x, d = 2) format(
    round(x, d), decimal.mark = ",", big.mark = ".", nsmall = d
)
.mk_num <- function(z) as.numeric(
    sub(",", ".", gsub("\\.(?=\\d{3})", "", z, perl = TRUE))
)
.mk_aprox <- paste0(
    "\\b(casi|unos|unas|cerca de|alrededor de|en ",
    "torno a|aproximadamente|rozando|ronda|m[áa]s ", "o menos)\\b"
)
# última observación con fecha <= fecha (x: serie con nombres "YYYY-MM-DD")
.mk_ult <- function(x, fecha, max_dias = 10) {
    f <- as.Date(names(x))
    i <- which(f <= as.Date(fecha) & f >= as.Date(fecha) - max_dias)
    if (!length(i)) return(NULL)
    i <- i[order(f[i], decreasing = TRUE)]
    stats::setNames(x[i], names(x)[i])
}
# mes nombrado -> "YYYYMmm" del último mes ya cerrado con ese nombre
.mk_mes_ant <- function(em, mes_txt) {
    m <- unname(.MESES[mes_txt])
    y <- as.integer(format(as.Date(em), "%Y"))
    mm <- as.integer(format(as.Date(em), "%m"))
    dd <- as.integer(format(as.Date(em), "%d"))
    # mes en curso sin cerrar: no se puede saber
    if (m == mm && dd < 25) return(NA_character_)
    if (m > mm) y <- y - 1L
    sprintf("%dM%02d", y, m)
}

# Mes al que se refiere la frase: solo si lo liga a un verbo o preposición
# («cierra septiembre», «de media en julio»); un mes que sale por otra
# razón («el 11 de junio», «se firmen en agosto») es «ambiguo» y la frase se
# deja sin regla. Devuelve NULL si no hay ningún mes.
.mk_mes_dicho <- function(xl, ligas) {
    ms <- paste(setdiff(names(.MESES), "setiembre"), collapse = "|")
    if (!grepl(paste0("\\b(", ms, ")\\b"), xl, perl = TRUE)) return(NULL)
    m <- regmatches(
        xl,
        regexec(
            paste0(
                "(?<!\\d de )(?<!\\d )\\b(?:", ligas,
                ")\\W+(?:(?:el|del|de|mes)\\W+){0,2}(",
                ms, ")\\b"
            ),
            xl, perl = TRUE
        )
    )[[1]]
    if (
        length(m) == 2 &&
            !grepl(
                paste0(
                    "(", ms,
                    ")\\b[^.]{0,25}\\b(o|y|u)\\s+(en\\s+)?(",
                    ms, ")"
                ),
                xl, perl = TRUE
            )
    ) return(m[2])
    NA_character_
}

# ------------------------------ EURÍBOR ---------------------------------------
.mk_euribor_series <- function(con) {
    base <- "https://data-api.ecb.europa.eu/service/data/FM"
    leer <- function(url, titulo) {
        d <- .of_doc(
            con, "Banco Central Europeo", url, titulo, "Euríbor (BCE)", "csv",
            "https://data.ecb.europa.eu/data/datasets/FM"
        )
        t <- utils::read.csv(.of_ruta(con, d), stringsAsFactors = FALSE)
        list(
            doc = d, x = stats::setNames(as.numeric(t$OBS_VALUE), t$TIME_PERIOD)
        )
    }
    m <- leer(
        paste0(
            base,
            "/M.U2.EUR.RT.MM.EURIBOR1YD_.HSTA?format=csvdata&startPeriod=2015-",
            "01"
        ),
        paste0(
            "BCE: Euríbor a 1 año, media mensual ",
            "(FM.M.U2.EUR.RT.MM.EURIBOR1YD_.HSTA)"
        )
    )
    # el BCE no publica el cierre diario en esta serie (404): solo la media
    # mensual
    names(m$x) <- sub("-", "M", names(m$x))
    list(mensual = m)
}

#' Contrastar «el Euríbor está en el X %» con el BCE
#'
#' Euríbor a 12 meses. Con un mes cerrado nombrado («cierra septiembre en el
#' 3,24 %», «en agosto») se compara con la media mensual; sin mes, con la
#' media de los dos últimos meses cerrados con ±0,15 (el BCE no da el cierre
#' diario; solo «coincide», nunca «no coincide»).
#' Una sola cifra «%», sin «más X» (diferencial), plazos de 1, 3, 6 meses ni
#' previsiones. Tolerancia: ±0,0105 con dos decimales (redondeado o truncado),
#' ±0,055 con uno, ±0,5 entero; el doble con «casi», «unos»; «por encima/debajo
#' del X %» como desigualdad.
#' @export
contraste_euribor <- function(con, autor = "regla:bce-euribor-v1") {
    s <- .mk_euribor_series(con)
    .mk_reset(con, autor)
    c1 <- .mk_cand(con, "eur[íi]bor")
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    for (k in seq_len(nrow(c1))) {
        x <- c1$literal[k]
        xl <- tolower(x)
        em <- c1$emision[k]
        sr <- function() n[["sin_regla"]] <<- n[["sin_regla"]] + 1L
        pc <- regmatches(
            xl,
            gregexpr(paste0(.MK_NUM, "\\s*(?:%|por ciento)"), xl, perl = TRUE)
        )[[1]]
        if (
            length(pc) != 1 ||
                grepl(.MK_FUT, xl, perl = TRUE) ||
                grepl(
                    paste0(
                        "m[áa]s\\s+(un\\s+|el\\s+)?\\d|diferencial|tres ",
                        "meses|seis meses|3 meses|6 meses|mensual|trimestral|",
                        "semestral|\\d+ ",
                        "a[ñn]os|\\b(19|20)\\d\\d\\b|\\d,\\d+(?!\\d*\\s*(%|",
                        "por ",
                        "ciento))|desde|m[íi]nimo|m[áa]ximo|hasta|media ",
                        "del a[ñn]o|a final de a[ñn]o|cierre ", "del a[ñn]o"
                    ),
                    xl, perl = TRUE
                )
        ) {
            sr()
            next
        }
        cif <- sub("\\s*(%|por ciento).*$", "", pc)
        v <- .mk_num(cif)
        dec <- nchar(sub("^[^,]*,?", "", cif))
        ap <- grepl(.mk_aprox, xl)
        tol <- (if (dec >= 2) 0.0105 else if (dec == 1) 0.055 else 0.5) * (
            if (ap) 2 else 1
        )
        pre <- substr(
            xl,
            max(1, regexpr(cif, xl, fixed = TRUE)[[1]] - 25), regexpr(cif,
                xl, fixed = TRUE
            )[[1]]
        )
        rel <- if (grepl(
            "por encima|m[áa]s de|superior|supera|sobre el", pre
        )) ">" else if (grepl(
            "por debajo|menos de|inferior|bajo el", pre
        )) "<" else "="
        if (exists("diario", inherits = FALSE)) rm(diario)
        mes <- .mk_mes_dicho(
            xl,
            paste0(
                "cierra|cierre|cerrado|cerr[óo]|acaba|termina|termin[óo]|",
                "qued[óo]|media|mes ",
                "de|mes|en"
            )
        )
        if (identical(mes, NA_character_)) {
            sr()
            next
        }
        if (!is.null(mes)) {
            key <- .mk_mes_ant(em, mes)
            if (is.na(key)) {
                sr()
                next
            }
            o <- unname(s$mensual$x[key])
            doc <- s$mensual$doc
            que <- sprintf("media mensual de %s", key)
            if (is.na(o)) {
                sr()
                next
            }
            oks <- o
        } else {
            # sin mes: la cifra del día no está en la serie; se admite si cuadra
            # (±0,15) con la media de los dos últimos meses cerrados. Nunca «no
            # coincide».
            if (dec < 1) {
                sr()
                next
            }
            ks <- names(s$mensual$x)
            em_k <- sprintf("%sM%s", substr(em, 1, 4), substr(em, 6, 7))
            ks <- utils::tail(ks[ks < em_k], 2)
            if (!length(ks)) {
                sr()
                next
            }
            doc <- s$mensual$doc
            oks <- unname(s$mensual$x[ks])
            que <- sprintf(
                "media mensual de %s (el cierre diario no está en la serie)",
                paste(ks, collapse = " y ")
            )
            o <- oks[1]
            tol <- max(tol, 0.15)
            diario <- TRUE
        }
        ok <- any(vapply(oks, function(z) switch(rel,
            ">" = z > v, "<" = z < v, abs(z - v) <= tol
        ), TRUE))
        if (!ok && exists("diario", inherits = FALSE)) {
            sr()
            rm(diario)
            next
        }
        estado <- if (ok) "coincide" else "no_coincide"
        .mk_contrastar(con, c1$id[k], estado, doc,
            sprintf(
                "Dice %s %% (Euríbor a 12 meses). BCE, %s: %s %%%s. %s.", cif,
                que, paste(.mk_es(oks, 3), collapse = " / "),
                if (rel != "=") sprintf(
                    " (frase con «%s»)",
                    if (rel == ">") "por encima" else "por debajo"
                ) else "", sprintf("Tolerancia ±%s puntos", .mk_es(tol, 4))
            ),
            autor = autor
        )
        n[[estado]] <- n[[estado]] + 1L
    }
    message(
        sprintf(
            paste0(
                "Euríbor (BCE): %d frases · %d coinciden ",
                "· %d no coinciden · %d sin regla"
            ),
            nrow(c1), n[["coincide"]], n[["no_coincide"]], n[["sin_regla"]]
        )
    )
    invisible(n)
}

# ------------------------------ CARBURANTES -----------------------------------
.mk_oil_serie <- function(con) {
    url <- paste0("https://energy.ec.europa.eu/document/download/906e60ca-8b6a",
                   "-44e7-8589-652854d2fd3f_en?filename=Weekly_Oil_Bulletin_Pr",
                   "ices_History_maticni_4-05-2022.xlsx")
    d <- .of_doc(
        con, "Comisión Europea", url,
        paste0(
            "Weekly Oil Bulletin: histórico de precios ",
            "de consumo con impuestos (UE)"
        ),
        "Boletín Petrolero UE", "xlsx",
        "https://energy.ec.europa.eu/data-and-analysis/weekly-oil-bulletin_en"
    )
    x <- as.data.frame(readxl::read_excel(
        .of_ruta(con, d), sheet = 1, col_names = FALSE, .name_repair = "minimal"
    ))
    h <- as.character(unlist(x[1, ]))
    fe <- suppressWarnings(as.numeric(x[[1]]))
    f <- which(!is.na(fe) & fe > 40000)
    fecha <- format(as.Date(fe[f], origin = "1899-12-30"))
    g <- function(col) {
        z <- suppressWarnings(as.numeric(x[[which(h == col)[1]]][f])) / 1000
        z <- stats::setNames(z, fecha)
        z[!is.na(z)]
    }
    list(
        doc = d, gasolina = g("ES_price_with_tax_euro95"),
        diesel = g("ES_price_with_tax_diesel")
    )
}

#' Contrastar el precio de la gasolina y el diésel con el Boletín Petrolero de
#' la UE
#'
#' Precio medio nacional en España con impuestos (€/litro, semanal; Weekly Oil
#' Bulletin de la Comisión Europea). Dos tipos de frase: un nivel («el litro de
#' diésel cuesta 1,90 de media»), comparado con las dos últimas semanas
#' publicadas antes de la emisión (±0,04 con dos decimales, ±0,06 con uno, ±0,10
#' entero; el doble con «casi», «unos»), o una subida «en un año / en el último
#' año» (±1 punto: ±2 con «casi»), contra la semana de la emisión y la de un año
#' antes. Fuera: gasolineras concretas, calefacción y agrícola, comunidades y
#' ciudades, descuentos, otros países, previsiones y frases con varias cifras.
#' Como el boletín es semanal y llega con retraso, esta regla solo escribe
#' «coincide»; lo que no casa queda sin regla.
#' @export
contraste_carburantes <- function(con, autor = "regla:ue-petrolero-v1") {
    s <- .mk_oil_serie(con)
    .mk_reset(con, autor)
    c1 <- .mk_cand(con, "gasolina|di[ée]sel|gas[óo]leo")
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    fuera <- paste0(
        .MACRO_OTRO,
        "|descuento|bonificaci|rebaja|c[ée]ntimos|gasolinera|estaci[óo]n de ",
        "servicio|calefacci|agr[íi]cola|profesional|\\bpvp\\b|barril|",
        "petr[óo]leo|brent|bombona|furgoneta|ev\\b"
    )
    for (k in seq_len(nrow(c1))) {
        x <- c1$literal[k]
        xl <- tolower(x)
        em <- c1$emision[k]
        sr <- function() n[["sin_regla"]] <<- n[["sin_regla"]] + 1L
        if (
            grepl(fuera, xl, perl = TRUE) ||
                grepl(.MK_FUT, xl, perl = TRUE) ||
                grepl("gasolina", xl) == grepl("di[ée]sel|gas[óo]leo", xl)
        ) {
            sr()
            next
        }
        ser <- if (grepl("gasolina", xl)) s$gasolina else s$diesel
        nom <- if (grepl(
            "gasolina", xl
        )) "gasolina 95" else "gasóleo de automoción"
        pc <- regmatches(
            xl,
            gregexpr(paste0(.MK_NUM, "\\s*(?:%|por ciento)"), xl, perl = TRUE)
        )[[1]]
        eu <- regmatches(
            xl,
            gregexpr(
                paste0("\\b\\d[,.]\\d{1,3}\\s*(?:euros?|€)|",
                        "\\b[12]\\s+euros?\\s+con\\s+\\d{1,2}\\b|\\b[12],",
                        "\\d{1,2}\\s+el\\s+litro"),
                xl, perl = TRUE
            )
        )[[1]]
        ap <- grepl(.mk_aprox, xl)
        if (
            length(gregexpr("\\b\\d,\\d{1,2}\\b", xl, perl = TRUE)[[
                1
            ]
            ][gregexpr("\\b\\d,\\d{1,2}\\b", xl, perl = TRUE)[[1]] >
                0]) > 1
        ) {
            sr()
            next
        }
        if (
            length(pc) == 1 &&
                !length(eu) &&
                grepl(
                    paste0(
                        "(en un a[ñn]o|[úu]ltimo a[ñn]o|hace ",
                        "un a[ñn]o|interanual|respecto ", "al a[ñn]o pasado)"
                    ),
                    xl, perl = TRUE
                ) &&
                grepl(
                    "sub|aument|disparad|encarec|repunt|baj|abarat|cae|desc",
                    xl, perl = TRUE
                )) {
            v <- .mk_num(sub("\\s*(%|por ciento).*$", "", pc))
            neg <- grepl("baj|abarat|cae|desc", xl) && !grepl(
                "sub|aument|disparad|encarec", xl
            )
            u <- .mk_ult(ser, em, 12)
            if (is.null(u)) {
                sr()
                next
            }
            f0 <- as.Date(names(u)[1])
            u0 <- .mk_ult(ser, f0 - 364, 12)
            if (is.null(u0)) {
                sr()
                next
            }
            o <- (u[[1]] / u0[[1]] - 1) * 100
            v <- if (neg) -v else v
            ok <- abs(o - v) <= (if (ap) 2 else 1)
            if (!ok) {
                sr()
                next
            } # el boletín es semanal y con retraso: solo «coincide»
            estado <- "coincide"
            .mk_contrastar(con, c1$id[k], estado, s$doc, sprintf(
                paste0(
                    "Dice %s %% en un año (%s). Boletín ",
                    "Petrolero UE (España, con impuestos): ",
                    "%s €/l el %s frente a %s €/l el ",
                    "%s: %s %%. Tolerancia ±%s puntos."
                ),
                sub("\\s*(%|por ciento).*$", "", pc), nom, .mk_es(u[[
                    1
                ]
                ], 3), names(u)[1], .mk_es(u0[[1]], 3), names(u0)[1], .mk_es(
                    o, 1
                ), if (ap) 2 else 1
            ), autor = autor)
            n[[estado]] <- n[[estado]] + 1L
            next
        }
        if (length(eu) == 1 && !length(pc) && grepl("litro", xl)) {
            v <- if (grepl("euros?\\s+con", eu)) {
                z <- as.numeric(regmatches(eu, gregexpr("\\d+", eu))[[1]])
                z[1] + z[2] / 100
            } else .mk_num(sub("\\s*(euros?|€|el litro).*$", "", eu))
            dec <- if (grepl("euros?\\s+con", eu)) 2 else nchar(sub(
                "^[^,.]*[,.]?", "", sub("\\s*(euros?|€|el litro).*$", "", eu)
            ))
            if (is.na(v) || v < 0.8 || v > 3.5) {
                sr()
                next
            }
            tol <- (if (dec >= 2) 0.04 else if (dec == 1) 0.06 else 0.10) * (
                if (ap) 2 else 1
            )
            u <- .mk_ult(ser, em, 12)
            if (is.null(u)) {
                sr()
                next
            }
            u <- utils::head(u, 2)
            ok <- any(abs(u - v) <= tol + 1e-9)
            if (!ok) {
                sr()
                next
            } # el boletín es semanal y con retraso: solo «coincide»
            estado <- "coincide"
            .mk_contrastar(con, c1$id[k], estado, s$doc, sprintf(
                paste0(
                    "Dice %s €/l (%s). Boletín Petrolero ",
                    "UE (España, con impuestos, precio ",
                    "medio nacional): %s. Tolerancia ", "±%s €."
                ),
                .mk_es(v, 2), nom, paste(
                    sprintf("%s €/l el %s", .mk_es(u, 3), names(u)),
                    collapse = " y "
                ), .mk_es(tol, 2)
            ), autor = autor)
            n[[estado]] <- n[[estado]] + 1L
            next
        }
        sr()
    }
    message(
        sprintf(
            paste0(
                "Carburantes (UE): %d frases · %d ",
                "coinciden · %d no coinciden · %d ", "sin regla"
            ),
            nrow(c1), n[["coincide"]], n[["no_coincide"]], n[["sin_regla"]]
        )
    )
    invisible(n)
}

# ------------------------------ ELECTRICIDAD ----------------------------------
.mk_ree_mensual <- function(con) {
    out <- list()
    doc <- NA
    for (r in list(
        c("2021-01-01", "2022-12-31"), c("2023-01-01", "2023-12-31"),
        c("2024-01-01", "2025-12-31"),
        c("2026-01-01", format(Sys.Date(), "%Y-12-31"))
    )) {
        u <- sprintf(
            paste0("https://apidatos.ree.es/es/datos/mercados/componentes-prec",
                    "io-energia-cierre-desglose?start_date=%sT00:00&end_date=%",
                    "sT23:59&time_trunc=month"),
            r[1], r[2]
        )
        d <- tryCatch(.of_doc(
            con, "Red Eléctrica de España", u, sprintf(
                paste0(
                    "REE: componentes del precio de ",
                    "la energía de cierre, mensual ", "%s a %s"
                ),
                r[1], r[2]
            ), "Precio de la electricidad (REE/OMIE)", "json",
            paste0("https://www.ree.es/es/datos/mercados/componentes-precio-en",
                    "ergia-cierre-desglose")
        ), error = function(e) NA)
        if (is.na(d)) next
        j <- tryCatch(
            jsonlite::fromJSON(.of_ruta(con, d), simplifyVector = FALSE),
            error = function(e) NULL
        )
        if (is.null(j$included)) next
        doc <- d
        for (cc in j$included[[1]]$attributes$content) {
            t <- cc$attributes$title
            t <- if (grepl("^Mercado diario", t)) "pool" else if (
                grepl("^Precio total", t)
            ) "total" else next
            for (v in cc$attributes$values) out[[t]][[substr(
                v$datetime, 1, 7
            )]] <- v$value
        }
    }
    lapply(out, function(z) {
        z <- unlist(z)
        names(z) <- sub("-", "M", names(z))
        z[order(names(z))]
    }) |> (\(z) list(doc = doc, pool = z[["pool"]], total = z[["total"]]))()
}
# media diaria del precio marginal español (EUR/MWh); NULL si no hay archivo
.mk_omie_dia <- function(con, fecha) {
    f <- format(as.Date(fecha), "%Y%m%d")
    u <- sprintf(
        paste0("https://www.omie.es/es/file-download?parents%%5B0%%5D=marginal",
                "pdbc&filename=marginalpdbc_%s.1"),
        f
    )
    d <- tryCatch(
        .of_doc(
            con, "OMIE", u,
            sprintf("OMIE: precio marginal del mercado diario, %s", fecha),
            "Precio de la electricidad (REE/OMIE)", "txt",
            paste0("https://www.omie.es/es/market-results/daily/daily-market/d",
                    "aily-hourly-price")
        ),
        error = function(e) NA
    )
    if (is.na(d)) return(NULL)
    l <- readLines(.of_ruta(con, d), warn = FALSE)
    l <- l[grepl("^\\d{4};", l)]
    if (!length(l)) return(NULL)
    v <- vapply(
        strsplit(l, ";"),
        function(z) suppressWarnings(
            as.numeric(z[length(z) - (z[length(z)] == "")])
        ),
        0
    )
    v <- v[!is.na(v)]
    if (!length(v)) return(NULL)
    list(doc = d, media = mean(v), n = length(v))
}

#' Contrastar el precio de la luz (mercado diario) con REE y OMIE
#'
#' Precio del mercado diario (€/MWh): media mensual de REE (API de datos de
#' mercados, «Mercado diario» y «Precio total») para un mes ya cerrado
#' nombrado, y media diaria de OMIE (archivo `marginalpdbc`, precio español)
#' para
#' «hoy», «ahora», «esta mañana» o «mañana» (día de la emisión o el siguiente).
#' La
#' frase debe dar un solo precio en «euros el megavatio hora / €/MWh» y no
#' hablar de gas, CO2, carbón, futuros ni previsiones. Tolerancia: ±1 €/MWh si
#' va
#' entero (±3 con «casi», «unos»), ±0,05 con decimales; «por encima/debajo de»
#' como
#' desigualdad. Solo escribe «coincide» (la fecha de la emisión no es la del
#' dato). Descarga a lo sumo 40 días
#' nuevos de OMIE por pasada.
#' @export
contraste_electricidad <- function(
    con, autor = "regla:ree-omie-v2", max_dias = 40
) {
    s <- .mk_ree_mensual(con)
    .mk_reset(con, autor)
    c1 <- .mk_cand(con, "megavatio|mwh")
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    desc <- 0L
    for (k in seq_len(nrow(c1))) {
        x <- c1$literal[k]
        xl <- tolower(x)
        em <- c1$emision[k]
        sr <- function() n[["sin_regla"]] <<- n[["sin_regla"]] + 1L
        eu <- regmatches(
            xl,
            gregexpr(
                paste0(
                    .MK_NUM,
                    "\\s*(?:euros?|€)\\s*(?:el|por|/|",
                    "cada)?\\s*(?:megavatios?[ -]hora|mwh)"
                ),
                xl, perl = TRUE
            )
        )[[1]]
        if (
            length(eu) != 1 ||
                grepl(
                    paste0("\\bgas\\b|co2|carb[óo]n|brent|ttf|mibgas|futuros|",
                            "petr[óo]leo|tonelada|cero|negativ"),
                    xl, perl = TRUE
                ) ||
                grepl(.MK_FUT, xl, perl = TRUE) ||
                grepl(.MACRO_OTRO, xl, perl = TRUE) && !grepl(
                    "espa[ñn]a|mercado ib[ée]rico", xl
                )) {
            sr()
            next
        }
        cif <- sub("\\s*(euros?|€).*$", "", eu)
        v <- .mk_num(cif)
        dec <- grepl(",", cif)
        ap <- grepl(.mk_aprox, xl)
        # €/MWh: criterio común
        tol <- v * tolerancia_rel(v, if (ap) "casi" else "")
        pos <- regexpr(cif, xl, fixed = TRUE)[[1]]
        pre <- substr(xl, max(1, pos - 30), pos)
        rel <- if (grepl(
            "por encima|m[áa]s de|superior|supera|sobre los", pre
        )) ">" else if (grepl(
            "por debajo|menos de|inferior|bajo los", pre
        )) "<" else "="
        mes <- .mk_mes_dicho(xl, "en|durante|de|del|mes de|media de")
        if (identical(mes, NA_character_)) {
            sr()
            next
        }
        if (!is.null(mes)) {
            key <- .mk_mes_ant(em, mes)
            if (is.na(key)) {
                sr()
                next
            }
            oks <- c(s$pool[key], if (!is.null(s$total)) s$total[key])
            oks <- oks[!is.na(oks)]
            if (is.null(s$pool) || is.na(s$pool[key])) {
                sr()
                next
            }
            if (!length(oks)) {
                sr()
                next
            }
            ok <- any(switch(rel,
                ">" = oks > v, "<" = oks < v, abs(oks - v) <= tol + 1e-9
            ))
            doc <- s$doc
            nota <- sprintf(
                paste0(
                    "Dice %s €/MWh en %s. REE, precio ",
                    "medio mensual: mercado diario ", "%s €/MWh%s."
                ),
                cif, key, .mk_es(s$pool[key], 2),
                if (!is.null(s$total) && !is.na(s$total[key])) sprintf(
                    "; precio total de cierre %s €/MWh", .mk_es(s$total[key], 2)
                ) else ""
            )
        } else if (
            grepl(
                paste0(
                    "\\b(hoy|ahora mismo|esta ma[ñn]ana|este ",
                    "lunes|este martes|este mi[ée]rcoles|este ",
                    "jueves|este viernes|ma[ñn]ana)\\b"
                ),
                xl, perl = TRUE
            ) &&
                grepl("media|precio medio", xl)
        ) {
            dia <- as.Date(em) + if (
                grepl("\\bma[ñn]ana\\b", xl) &&
                    !grepl("esta ma[ñn]ana", xl)
            ) 1L else 0L
            if (desc >= max_dias) {
                sr()
                next
            }
            desc <- desc + 1L
            o <- .mk_omie_dia(con, dia)
            if (is.null(o)) {
                sr()
                next
            }
            ok <- switch(rel,
                ">" = o$media > v, "<" = o$media < v,
                abs(o$media - v) <= tol + 1e-9
            )
            doc <- o$doc
            nota <- sprintf(
                paste0(
                    "Dice %s €/MWh (media). OMIE, mercado ",
                    "diario, precio marginal español ",
                    "del %s: media %s €/MWh (%d periodos)."
                ),
                cif, format(dia), .mk_es(o$media, 2), o$n
            )
        } else {
            sr()
            next
        }
        if (!ok) {
            sr()
            next
            # fecha de la emisión ≠ fecha del dato, meses ambiguos y «hoy»
            # repetido: solo «coincide»
        }
        estado <- "coincide"
        .mk_contrastar(
            con, c1$id[k], estado, doc,
            paste0(nota, sprintf(" Tolerancia ±%s €/MWh.", .mk_es(tol, 2))),
            autor = autor
        )
        n[[estado]] <- n[[estado]] + 1L
    }
    message(
        sprintf(
            paste0(
                "Electricidad (REE/OMIE): %d frases ",
                "· %d coinciden · %d no coinciden ", "· %d sin regla"
            ),
            nrow(c1), n[["coincide"]], n[["no_coincide"]], n[["sin_regla"]]
        )
    )
    invisible(n)
}

# ------------------------------ POBLACIÓN EXTRANJERA --------------------------
.mk_ecp <- function(con) {
    mm <- c(enero = 1, abril = 4, julio = 7, octubre = 10)
    leer <- function(t, titulo, col1, val, i_edad) {
        d <- .of_doc(
            con, "INE",
            sprintf("https://www.ine.es/jaxiT3/files/t/es/csv_bdsc/%s.csv", t),
            sprintf("INE, ECP: %s (tabla %s)", titulo, t),
            "Población residente (ECP)", "csv",
            paste0("https://www.ine.es/jaxiT3/Tabla.htm?t=", t)
        )
        x <- .ine_csv(.of_ruta(con, d))
        x <- x[
            x[[1]] %in% c(
                "Total", val
            ) & x[[2]] == "Todas las edades" & x[[3]] == "Total",
        ]
        f <- regmatches(x[[4]], regexec("1 de (\\w+) de (\\d{4})", x[[4]]))
        fec <- format(as.Date(
            vapply(
                f, function(z) if (length(z) == 3) sprintf(
                    "%s-%02d-01", z[3], mm[[z[2]]]
                ) else NA_character_,
                ""
            )
        ))
        list(
            doc = d,
            total = stats::setNames(
                x[[5]][x[[1]] == "Total"], fec[x[[1]] == "Total"]
            ), ext = stats::setNames(x[[5]][x[[1]] == val], fec[x[[1]] == val])
        )
    }
    list(
        nacimiento = leer(
            56937, "población por país de nacimiento", "País de nacimiento",
            "Extranjero"
        ),
        nacionalidad = leer(
            56936, "población por nacionalidad", "Nacionalidad", "Extranjera"
        )
    )
}

#' Contrastar la población extranjera con la ECP del INE
#'
#' «N millones de extranjeros / inmigrantes / nacidos en el extranjero» y «los
#' extranjeros son el X % de la población» (presente, España, una cifra), contra
#' la ECP del INE: por país de nacimiento (tabla 56937) si dice «nacidos fuera»,
#' por nacionalidad (56936) si dice «extranjeros» o «población extranjera»;
#' «inmigrantes» vale con cualquiera de las dos. La última cifra publicada puede
#' tener un año o más: se admite la diferencia hasta un crecimiento de 0,6
#' millones (1,2 puntos) por año transcurrido, así que solo hay «no coincide» si
#' la cifra queda fuera de ese margen. Tolerancia de redondeo: 0,05 M con
#' decimales, 0,5 M si es entera, 0,5 puntos en %.
#' @export
contraste_extranjeros <- function(con,
        autor = "regla:ine-ecp-extranjeros-v3") {
    s <- .mk_ecp(con)
    .mk_reset(con, autor)
    c1 <- .mk_cand(con, "extranjer|inmigrantes|nacid[oa]s fuera|extranjero")
    c1$literal <- .norm_miles(c1$literal)
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    fuera <- paste0(
        .MACRO_OTRO,
        "|ilegal|irregular|lleg|entrada|nacionaliz|regulariz|cayuco|patera|",
        "vot|afiliad|parad|ocupad|empleo|trabaj|cotiz|vivienda|compra|detenid|",
        "preso|reclus|delit|pensi|ayuda|sanidad|menores|barrio|pueblo|colegio|",
        "aula|alumn|ciudad|isla|turist|pernoct|viajer|empresa|accion|inversi|",
        "\\bm[áa]s\\b|crec|aument|sub[ií]|ganado|perdido|tendr|\\d+ a[ñn]os|",
        "\\b(19|20)\\d\\d\\b|ingres|contrat|salari|sueldo|cuota|aporta|",
        "recaud|impuesto|\\bgasto|¿|\\bde cada\\b|investigador|solicitant|",
        "convocatori|condena|comet|beneficiari|usuari|pacient|candidat|plaza"
    )
    for (k in seq_len(nrow(c1))) {
        x <- c1$literal[k]
        xl <- tolower(x)
        em <- c1$emision[k]
        sr <- function() n[["sin_regla"]] <<- n[["sin_regla"]] + 1L
        if (grepl(fuera, xl, perl = TRUE) || grepl(.MK_FUT, xl, perl = TRUE)) {
            sr()
            next
        }
        pm <- regmatches(
            xl,
            gregexpr(
                paste0(
                    .MK_NUM,
                    "\\s*millones\\s+de\\s+(?:personas\\s+)?(?:extranjer[oa]s|",
                    "inmigrantes|nacid[oa]s\\s+(?:en\\s+el\\s+extranjero|",
                    "fuera)|residentes\\s+extranjeros)"
                ),
                xl, perl = TRUE
            )
        )[[1]]
        pp <- regmatches(
            xl,
            gregexpr(
                paste0(
                    "(?:extranjer[oa]s|inmigrantes|poblaci[óo]n\\s+extranjera|",
                    "nacid[oa]s\\s+(?:en\\s+el\\s+extranjero|",
                    "fuera))[^.%\\d]{0,40}",
                    .MK_NUM, "\\s*(?:%|por ciento)"
                ),
                xl, perl = TRUE
            )
        )[[1]]
        # una cuota solo es la de la población si la frase dice «población»,
        # «habitantes», «residentes»…: sin ello puede ser la de cualquier grupo
        if (length(pp) && !grepl("poblaci[óo]n|habitantes|residentes|padr[óo]n",
                xl)) pp <- character(0)
        if (length(pm) + length(pp) != 1) {
            sr()
            next
        }
        usa_nac <- grepl("nacid[oa]s", xl)
        usa_nacion <- grepl(
            "extranjer[oa]s|poblaci[óo]n extranjera", xl
        ) && !usa_nac
        series <- if (usa_nac) list(s$nacimiento) else if (usa_nacion) list(
            s$nacionalidad
        ) else list(s$nacimiento, s$nacionalidad)
        ap <- grepl(.mk_aprox, xl)
        if (length(pm)) {
            cif <- sub("\\s*millones.*$", "", pm)
            v <- .mk_num(cif) * 1e6
            dec <- grepl(",", cif)
            if (v < 5e5 || v > 3e7) {
                sr()
                next
            }
            tol <- (if (dec) 5e4 else 5e5) * (if (ap) 2 else 1)
            unidad <- "habitantes"
        } else {
            cif <- sub(
                "\\s*(%|por ciento).*$", "",
                sub("^.*?(?=[\\d])", "", pp, perl = TRUE)
            )
            v <- .mk_num(cif)
            if (is.na(v) || v < 3 || v > 40) {
                sr()
                next
            }
            tol <- 0.5 * (if (ap) 2 else 1)  # se afina con la cuota de cada serie
            unidad <- "%"
        }
        res <- lapply(series, function(S) {
            disp <- names(S$total)[as.Date(names(S$total)) + 90 <= as.Date(em)]
            if (!length(disp)) return(NULL)
            p <- max(disp)
            anos <- as.numeric(as.Date(em) - as.Date(p)) / 365.25
            o <- if (unidad == "%") S$ext[[p]] / S$total[[p]] * 100 else S$ext[[
                p
            ]
            ]
            cre <- max(0, anos - 0.4) * (if (unidad == "%") 1.2 else 6e5)
            # cuotas: criterio común (≥ 20 %: ±5 puntos; menos: ±5 % relativo)
            tl <- if (unidad == "%") (if (o >= 20) 5 else 0.05 * o) *
                (if (ap) 2 else 1) else tol
            list(doc = S$doc, p = p, o = o, tl = tl, lo = o - tl,
                hi = o + cre + tl)
        })
        res <- Filter(Negate(is.null), res)
        if (!length(res)) {
            sr()
            next
        }
        ok <- any(vapply(res, function(r) v >= r$lo && v <= r$hi, TRUE))
        r1 <- res[[1]]
        estado <- if (ok) "coincide" else "no_coincide"
        .mk_contrastar(con, c1$id[k], estado, r1$doc,
            sprintf(
                paste0(
                    "Dice %s %s de población extranjera/nacida ",
                    "fuera. INE (ECP, 1/%s): %s. Margen: ",
                    "±%s de redondeo y hasta %s de ",
                    "crecimiento desde la última cifra ", "publicada."
                ),
                cif, if (unidad == "%") "%" else "millones", format(
                    as.Date(r1$p), "%m/%Y"
                ),
                paste(
                    vapply(
                        res,
                        function(r) if (unidad == "%") paste0(
                            .mk_es(r$o, 1), " %"
                        ) else format(
                            round(r$o), big.mark = ".", decimal.mark = ","
                        ),
                        ""
                    ),
                    collapse = " (nacimiento) / "
                ),
                if (unidad == "%") paste0(.mk_es(
                    r1$tl, 1
                ), " puntos") else format(
                    tol, big.mark = ".", decimal.mark = ","
                ), if (
                    unidad ==
                        "%"
                ) "1,2 puntos por año" else "0,6 millones por año"
            ),
            autor = autor
        )
        n[[estado]] <- n[[estado]] + 1L
    }
    message(
        sprintf(
            paste0(
                "Población extranjera (INE): %d frases ",
                "· %d coinciden · %d no coinciden ", "· %d sin regla"
            ),
            nrow(c1), n[["coincide"]], n[["no_coincide"]], n[["sin_regla"]]
        )
    )
    invisible(n)
}

#' Lanzar los contrastes de mercados y población extranjera
#' @export
contrastes_mercados <- function(con) {
    for (f in list(
        contraste_euribor, contraste_carburantes, contraste_electricidad,
        contraste_extranjeros
    ))
        tryCatch(
            f(con),
            error = function(e) message("Contraste: ", conditionMessage(e))
        )
    invisible(TRUE)
}
