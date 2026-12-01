# =============================================================================
# contraste_interior.R  —  Ministerio del Interior: inmigración irregular
# (informe quincenal) y balance de criminalidad (notas/plan_cifras.md). Reglas
# fijas y públicas, sin modelo de lenguaje.
#
# ACCESO. interior.gob.es responde 403 con desafío de Cloudflare («Just a
# moment») a cualquier cliente que no sea un navegador, y el portal
# estadisticasdecriminalidad.ses.mir.es devuelve «Error 403». No se sortea. Lo
# publicado en esos servidores queda como «solo a mano» en su origen; mientras
# tanto se usa la COPIA DEL INTERNET ARCHIVE de cada PDF oficial (mismos bytes,
# con su sha256 y la URL oficial como identificador; precedente: Infoelectoral,
# interior_electoral). La lista de informes está en
# modelo/contraste/interior_informes.csv (fecha de corte, URL oficial y marca de
# tiempo de la copia).
# robots.txt de web.archive.org: sin vetos para estas rutas; una petición cada 3
# s y User-Agent del proyecto.
#
#   interior_irregulares_cargar(con)   descarga (una vez) los informes
#   quincenales de la lista y los archiva interior_irregulares_datos(con)
#   tabla corte × magnitud (personas y embarcaciones, año en curso y anterior, %
#   de variación) contraste_irregulares(con)
#   regla:interior-irregulares-v1: «han llegado X migrantes a Canarias», «-42 %»
#   (acumulado del año)
# =============================================================================

.IR_PAGINAS <- c(
    "TOTAL INMIGRANTES LLEGADOS A ESPAÑA POR VÍA MARÍTIMA Y TERRESTRE" =
        "total",
    "TOTAL INMIGRANTES LLEGADOS A ESPAÑA POR VÍA MARÍTIMA" = "mar",
    "INMIGRANTES LLEGADOS A LA PENÍNSULA Y BALEARES POR VÍA MARÍTIMA" =
        "peninsula_baleares",
    "INMIGRANTES LLEGADOS A LA PENÍNSULA POR VÍA MARÍTIMA" = "peninsula",
    "INMIGRANTES LLEGADOS A BALEARES POR VÍA MARÍTIMA" = "baleares",
    "INMIGRANTES LLEGADOS A CANARIAS POR VÍA MARÍTIMA" = "canarias",
    "INMIGRANTES LLEGADOS A CEUTA POR VÍA MARÍTIMA" = "ceuta_mar",
    "INMIGRANTES LLEGADOS A MELILLA POR VÍA MARÍTIMA" = "melilla_mar",
    "TOTAL INMIGRANTES LLEGADOS A CEUTA Y MELILLA POR VÍA TERRESTRE" = "tierra",
    "TOTAL INMIGRANTES LLEGADOS A CEUTA POR VÍA TERRESTRE" = "ceuta_tierra",
    "TOTAL INMIGRANTES LLEGADOS A MELILLA POR VÍA TERRESTRE" = "melilla_tierra"
)

#' Archivar los informes quincenales de inmigración irregular de Interior (copia
#' del Internet Archive) con su sha256
#' @export
interior_irregulares_cargar <- function(con, pausa = 3) {
    L <- utils::read.csv(
        file.path(.raiz(), "modelo/contraste/interior_informes.csv"),
        encoding = "UTF-8", stringsAsFactors = FALSE
    )
    for (i in seq_len(nrow(L))) {
        ya <- DBI::dbGetQuery(
            con, "SELECT id FROM acervo_documento WHERE url = ?",
            params = list(L$url[i])
        )
        if (nrow(ya)) next
        tryCatch(
            .serie_archivar(con, "Ministerio del Interior", L$url[i],
                sprintf(
                    paste0(
                        "Interior, informe quincenal de inmigración ",
                        "irregular: acumulado del 1 de enero al %s (copia del ",
                        "Internet Archive del PDF oficial)"
                    ),
                    format(as.Date(L$corte[i]), "%d-%m-%Y")
                ),
                "Inmigración irregular (Interior)", "pdf",
                paste0(
                    "https://www.interior.gob.es/opencms/es/prensa/",
                    "balances-e-informes/"
                ),
                descarga = sprintf(
                    "https://web.archive.org/web/%sid_/%s", L$wayback[i],
                    L$url[i]
                ),
                pausa = pausa
            ),
            error = function(e)
                message("Interior ", L$corte[i], ": ", conditionMessage(e))
        )
    }
    invisible(TRUE)
}

.ir_num <- function(z) as.numeric(gsub("\\.", "", z))
# Una página del informe: personas (año en curso, anterior), % de variación y,
# en las marítimas, embarcaciones
.ir_pagina <- function(t) {
    L <- strsplit(t, "\n")[[1]]
    L <- L[nzchar(trimws(L))]
    i <- grep("DATOS ACUM", L)
    if (!length(i)) return(NULL)
    titulo <- trimws(paste(L[seq_len(i[1] - 1)], collapse = " "))
    titulo <- sub("^.*MINISTERIO DEL INTERIOR\\s*", "", titulo)
    k <- .IR_PAGINAS[titulo]
    if (is.na(k)) return(NULL)
    dos <- regmatches(
        L,
        regexec(
            "^\\s{0,40}(\\d[\\d.]*)\\s{3,}(\\d[\\d.]*)\\s*$",
            L, perl = TRUE
        )
    )
    dos <- dos[lengths(dos) == 3]
    if (!length(dos)) return(NULL)
    pct <- regmatches(t, gregexpr("[+-]?\\d+(?:,\\d+)?%", t, perl = TRUE))[[1]]
    emb <- regmatches(
        L,
        regexec("^\\s{40,}(\\d[\\d.]*)\\s{5,}(\\d[\\d.]*)\\s*$", L, perl = TRUE)
    )
    emb <- emb[lengths(emb) == 3]
    data.frame(
        clave = unname(k), actual = .ir_num(dos[[1]][2]),
        anterior = .ir_num(dos[[1]][3]), pct = if (length(pct))
            as.numeric(sub("%", "", sub(",", ".", pct[1]))) else NA_real_,
        emb_actual = if (length(emb))
            .ir_num(emb[[1]][2]) else
            NA_real_, emb_anterior = if (length(emb))
            .ir_num(emb[[1]][3]) else NA_real_,
        pct_emb = if (length(pct) > 1 && length(emb))
            as.numeric(sub("%", "", sub(",", ".", pct[2]))) else
            NA_real_, stringsAsFactors = FALSE
    )
}

#' Tabla de los informes archivados: corte, año, magnitud, personas (año y
#' anterior), %, embarcaciones, documento
#' @export
interior_irregulares_datos <- function(con) {
    L <- utils::read.csv(
        file.path(.raiz(), "modelo/contraste/interior_informes.csv"),
        encoding = "UTF-8", stringsAsFactors = FALSE
    )
    d <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT d.id, d.url, f.ruta_archivo FROM acervo_documento d JOIN ",
            "fuente f ON f.id = d.fuente_id WHERE d.serie = 'Inmigración ",
            "irregular (Interior)'"
        )
    )
    out <- list()
    for (i in seq_len(nrow(L))) {
        j <- match(L$url[i], d$url)
        if (is.na(j) || !file.exists(d$ruta_archivo[j])) next
        n <- suppressWarnings(
            as.integer(
                sub(
                    "^.*Pages:\\s+(\\d+).*$", "\\1",
                    paste(
                        system2(
                            "pdfinfo", shQuote(d$ruta_archivo[j]),
                            stdout = TRUE, stderr = FALSE
                        ),
                        collapse = " "
                    )
                )
            )
        )
        if (!is.finite(n)) n <- 12L
        for (pg in seq_len(n)) {
            t <- paste(
                system2(
                    "pdftotext",
                    c(
                        "-layout", "-enc", "UTF-8", "-f", pg, "-l", pg,
                        shQuote(d$ruta_archivo[j]), "-"
                    ),
                    stdout = TRUE, stderr = FALSE
                ),
                collapse = "\n"
            )
            r <- .ir_pagina(t)
            if (is.null(r)) next
            out[[length(out) + 1]] <- cbind(
                corte = L$corte[i], anyo = as.integer(substr(L$corte[i], 1, 4)),
                r, doc = d$id[j], stringsAsFactors = FALSE
            )
        }
    }
    if (length(out)) do.call(rbind, out) else NULL
}

.IR_ZONA <- c(
    canarias =
        "canarias|canario|hierro|lanzarote|fuerteventura|tenerife|gran canaria",
    baleares = "baleares|mallorca|menorca|ibiza|formentera",
    ceuta = "\\bceuta\\b", melilla = "\\bmelilla\\b", peninsula =
        paste0(
            "pen[íi]nsula|almer[íi]a|andaluc[íi]a|murcia|cartagena|alicante|",
            "estrecho"
        )
)

#' Contrastar llegadas irregulares (acumulado del año) con el informe quincenal
#' de Interior
#'
#' «Las llegadas a Canarias han caído un 83 %», «más de 32.000 llegadas
#' irregulares por mar en 2025», «casi 4.600 migrantes en Baleares», «127
#' pateras»: se compara con el último informe cuyo corte es anterior a la
#' emisión (acumulado 1-1 al corte; no más de 31 días antes;
#' mismo año) o, si la frase da un año ya cerrado, con el informe del 31-12 de
#' ese año. Una frase con una sola cifra (personas, embarcaciones o %), una zona
#' (o ninguna = total de España) y una vía (mar, tierra o ninguna = total). Sin
#' zona ni vía clara, sin periodo, con otros países, con fallecidos o con
#' recuentos de un día o de una semana, no se contrasta. Solo «coincide» (el «no
#' coincide» se cuenta). Autor `regla:interior-irregulares-v1`.
#' @export
contraste_irregulares <-
    function(con, autor = "regla:interior-irregulares-v1") {
        D <- interior_irregulares_datos(con)
        if (is.null(D)) {
            message("Interior: sin informes archivados")
            return(invisible(NULL))
        }
        .cd_reset(con, autor)
        cand <- .cd_cand(
            con,
            paste0(
                "cayuc|pater|llegadas? (de )?(\\w+ )?irregular|inmigraci[óo]n ",
                "irregular|entradas? irregular|inmigrantes (irregular|ilegal)|",
                "migrantes (irregular|llegad)|llegadas? (de )?(migrantes|",
                "inmigrantes)|llegad\\w+ (a|por) (canarias|baleares|ceuta|",
                "melilla)|han llegado"
            ),
            cifra = "\\d", ctx = FALSE
        )
        n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
        f0 <- function(x) .c2_fmt(x, 0)
        f1 <- function(x) .c2_fmt(x, 1)
        for (k in seq_len(nrow(cand))) {
            x <- cand$literal[k]
            xl <- .c2_num_palabra(tolower(x))
            em <- as.Date(cand$emision[k])
            ye <- as.integer(format(em, "%Y"))
            no <- grepl(.C2_ENCUESTA, xl, perl = TRUE) ||
                grepl(.C2_PROMESA, xl, perl = TRUE) || .cd_fut(xl) ||
                grepl(
                    paste0(
                        "italia|grecia|francia|alemania|reino unido|frontex|",
                        "\\bue\\b|uni[óo]n europea|europa|eeuu|estados unidos|",
                        "libia|t[úu]nez|marruecos|argelia|mauritania|senegal|",
                        "mediterr[áa]neo central|hoy|ayer|esta (semana|",
                        "ma[ñn]ana|noche)|en lo que va de (semana|mes)|fin de ",
                        "semana|\\bun d[íi]a|cada d[íi]a|al d[íi]a|muert|",
                        "fallec|desaparec|v[íi]ctim|ahogad|cad[áa]ver|a bordo ",
                        "de un|un cayuco con|una patera con|interceptad|",
                        "rescatad|intentos|frustr|menores|asil|solicitud|",
                        "expulsi|devoluci|cie\\b|acogid|nacionalidad|rumbo|",
                        "salida|0,\\d|enero|febrero|marzo|abril|mayo|junio|",
                        "julio|agosto|septiembre|octubre|noviembre|diciembre|",
                        "veces|duplic|tripl|el doble|todo el a[ñn]o|durante ",
                        "todo"
                    ),
                    xl, perl = TRUE
                )
            if (no) {
                n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                next
            }
            zs <- names(.IR_ZONA)[
                vapply(.IR_ZONA, function(z) grepl(z, xl, perl = TRUE), NA)
            ]
            if (length(zs) > 1) {
                n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                next
            }
            zona <- if (length(zs)) zs else NA_character_
            tierra <- grepl("terrestre|por tierra|valla|salto|a nado", xl)
            mar <- grepl(
                "mar[ií]tim|por mar|cayuc|pater|costas?\\b|embarcaci", xl
            )
            if (tierra && mar) {
                n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                next
            }
            clave <- if (is.na(zona)) {
                if (tierra) "tierra" else if (mar) "mar" else "total"
            } else if (zona %in% c("ceuta", "melilla"))
                paste0(zona, "_", if (tierra) "tierra" else "mar")
            else if (tierra) NA_character_ else zona
            if (is.na(clave)) {
                n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                next
            }
            # periodo
            comp <- grepl(
                "mismas? (fechas|periodo|per[ií]odo)|mismo periodo", xl
            )
            if (comp && !grepl("%|por ciento", xl)) {
                n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                next
            }
            if (grepl("archipi[ée]lago|\\bislas?\\b", xl) && is.na(zona)) {
                n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                next
            }
            yy <- if (comp) integer(0) else .rt_anios(xl, em)
            ytd <- comp ||
                grepl(
                    paste0(
                        "en lo que va de (a[ñn]o|2\\d{3})|en lo que llevamos ",
                        "de|este a[ñn]o|desde que (comenz|empez)[óo] (este ",
                        ")?(a[ñn]o|2\\d{3})|lo que va del? a[ñn]o|en lo que ",
                        "va de este"
                    ),
                    xl, perl = TRUE
                )
            pasado <- grepl(
                "el a[ñn]o pasado|el pasado a[ñn]o|el a[ñn]o anterior", xl
            )
            if ((ytd || pasado) && length(yy) >= 1) {
                n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                next
            } # dos periodos a la vez: ambiguo
            if (length(yy) > 1 || (length(yy) == 0 && !ytd && !pasado)) {
                n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                next
            }
            Y <- if (length(yy)) yy else if (pasado) ye - 1L else ye
            # año en curso: último informe con corte anterior a la emisión (≤ 31
            # días)
            if (Y == ye) {
                c1 <- unique(
                    D$corte[
                        D$anyo == ye & as.Date(D$corte) <= em &
                            as.Date(D$corte) >= em - 31
                    ]
                )
                if (!length(c1)) {
                    n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                    next
                }
                corte <- max(c1)
                tipo_per <- sprintf(
                    "acumulado del 1-1 al %s", format(as.Date(corte), "%d-%m")
                )
            } else {
                c1 <- D$corte[D$anyo == Y & D$corte == sprintf("%d-12-31", Y)]
                c2 <- D$corte[
                    D$anyo == Y + 1 & D$corte == sprintf("%d-12-31", Y + 1)
                ]
                if (!length(c1)) {
                    n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                    next
                }
                corte <- c1[1]
                tipo_per <- sprintf("año %d completo", Y)
            }
            r <- D[D$corte == corte & D$clave == clave, ]
            if (!nrow(r)) {
                n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                next
            }
            r <- r[1, ]
            q <- Filter(
                function(z) z$kind %in% c("cnt", "bare") && z$v >= 10,
                .c2_qty(xl)
            )
            p <- .cd_pcts(xl)
            # embarcaciones frente a personas: la palabra que sigue al número
            sig <- vapply(q, function(z) {
                t <- substring(xl, z$pos, z$pos + 90)
                sub(
                    paste0(
                        "^[\\d.,]+\\s+(?:(?:millones|mil|",
                        "miles)\\s+)?(?:de\\s+)?([[:alpha:]áéíóúñ]+).*$"
                    ),
                    "\\1", t, perl = TRUE
                )
            }, "")
            bote <- grepl("^(pater|cayuc|embarcaci|barcas|neumatic)", sig)
            pers <- grepl(
                paste0(
                    "^(personas|migrantes|inmigrantes|llegadas|llegados|",
                    "ilegales|irregulares|extranjeros|subsaharianos|hombres|",
                    "menores)"
                ),
                sig
            )
            q <- q[bote | pers]
            bote <- bote[bote | pers]
            if (
                length(p) + length(q) != 1 &&
                    !(length(p) == 0 && length(q) == 2 && sum(bote) == 1)) {
                n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                next
            }
            dos_vias <- FALSE
            if (length(p) == 1) {
                if (
                    !grepl(
                        paste0(
                            "m[áa]s|menos|ca[íi]d|descen|baj|reduc|disminu|",
                            "aument|sub[ií]|crec|repunt|increment|%|por ciento"
                        ),
                        xl
                    ) || !is.finite(r$pct)) {
                    n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                    next
                }
                if (Y != ye && !is.finite(r$pct)) {
                    n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                    next
                }
                neg <- grepl(
                    "ca[íi]d|descen|baj|reduc|disminu|menos|descend", xl
                )
                pos <- grepl(
                    paste0(
                        "aument|sub[ií]|crec|repunt|increment|se dispar|",
                        "m[áa]s llegad"
                    ),
                    xl
                )
                if (neg == pos) {
                    n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                    next
                }
                obs <- if (neg) -r$pct else r$pct
                ok <- .cd_ok_pct(p[[1]], obs, mult = 1)
                dicho <- p[[1]]$v
                unidad <- "%"
                cifra <- paste0(p[[1]]$cif, " %")
                oficial <- r$pct
                texto <- sprintf(
                    paste0(
                        "%s %s %% en el %s (%s personas frente a %s en el ",
                        "mismo periodo del año anterior)"
                    ),
                    if (neg) "descenso" else "aumento", f1(abs(r$pct)),
                    tipo_per, f0(r$actual), f0(r$anterior)
                )
                tol <- if (p[[1]]$dec) "±0,1 puntos" else "±0,5 puntos"
            } else {
                tol_txt <- character()
                oks <- logical()
                for (j in seq_along(q)) {
                    z <- q[[j]]
                    ob <- if (bote[j]) r$emb_actual else r$actual
                    if (!is.finite(ob)) {
                        oks <- c(oks, NA)
                        next
                    }
                    o <- .c2_ok_qty(z, ob)
                    if (!identical(z$rel, "="))
                        o$ok <- o$ok && abs(ob / z$v - 1) <= .35
                    oks <- c(oks, o$ok)
                    tol_txt <- c(
                        tol_txt,
                        sprintf(
                            "%s %s: oficial %s (±%s)",
                            if (bote[j]) "embarcaciones" else "personas", z$cif,
                            f0(ob), f0(o$tol)
                        )
                    )
                }
                if (anyNA(oks)) {
                    n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                    next
                }
                ok <- all(oks)
                z <- q[[1]]
                dicho <- z$v
                unidad <- if (bote[1]) "embarcaciones" else "personas"
                cifra <- paste(
                    vapply(q, function(w) w$cif, ""), collapse = " y "
                )
                oficial <- if (bote[1]) r$emb_actual else r$actual
                texto <- paste(tol_txt, collapse = "; ")
                tol <-
                    paste0(
                        "criterio común (±5 % cifra redonda, ±1 % exacta, ",
                        "desigualdad si «más de»)"
                    )
            }
            if (!ok) {
                n[["no_coincide"]] <- n[["no_coincide"]] + 1L
                .CD$log <- rbind(
                    .CD$log,
                    data.frame(
                        regla = "interior-irregulares", id = cand$id[k],
                        estado = "no_coincide", literal = x, nota = texto,
                        ctx = FALSE, doc = r$doc, stringsAsFactors = FALSE
                    )
                )
                next
            }
            zona_txt <- c(
                total = "España (vía marítima y terrestre)",
                mar = "España (vía marítima)",
                peninsula_baleares = "Península y Baleares (mar)",
                peninsula = "Península (mar)", baleares = "Baleares (mar)",
                canarias = "Canarias (mar)", ceuta_mar = "Ceuta (mar)",
                melilla_mar = "Melilla (mar)",
                tierra = "Ceuta y Melilla (tierra)",
                ceuta_tierra = "Ceuta (tierra)",
                melilla_tierra = "Melilla (tierra)"
            )[[clave]]
            nota <- sprintf(
                paste0(
                    "Dice %s sobre llegadas irregulares a %s. Ministerio del ",
                    "Interior, informe quincenal de inmigración irregular, %s ",
                    "(corte %s; datos provisionales; copia del Internet ",
                    "Archive ",
                    "del PDF oficial): %s. Tolerancia: %s. Contraste por ",
                    "regla, ", "sin verificar por una persona.%s"
                ),
                cifra, zona_txt, tipo_per, format(as.Date(corte), "%d-%m-%Y"),
                texto, tol, if (Y == ye)
                    paste0(
                        " Es el acumulado del año en curso: un recuento ",
                        "posterior sería mayor."
                    )
                else ""
            )
            # relativo: serie anual de la misma magnitud (informes del 31-12) y
            # peso sobre la población si es total
            fin <- D[D$clave == clave & D$corte == paste0(D$anyo, "-12-31"), ]
            fin <- fin[order(fin$anyo), ]
            yrs <- unique(c(fin$anyo - 1L, fin$anyo))
            vals <- stats::setNames(
                c(fin$anterior[1], fin$actual), c(fin$anyo[1] - 1L, fin$anyo)
            )
            filas <- list(list(
                cifra_dicha = cifra, valor_dicho = dicho, unidad = unidad,
                magnitud = sprintf("llegadas irregulares: %s", zona_txt),
                periodo_dicho = if (length(yy)) as.character(Y)
                else tipo_per, serie = "interior_irregulares",
                medida = sprintf(
                    "Interior, informe quincenal de inmigración irregular: %s",
                    zona_txt
                ),
                periodo = tipo_per, valor_oficial = round(oficial, 1),
                valor_inicio = r$anterior, valor_fin = r$actual,
                tendencia = if (length(vals) > 1)
                    cifra_tendencia(vals, 0) else
                    NULL, veredicto = "coincide", seguridad = "alta",
                porque = sprintf(
                    paste0(
                        "La cifra dicha encaja con el informe oficial. Datos ",
                        "de 2022 en adelante (cortes del 31-12 de cada año); ",
                        "las llegadas por mar siguen un ciclo (Canarias: pico ",
                        "en 2023-24) y no se explican por el gobierno de ",
                        "turno solo."
                    ),
                    NULL
                ),
                documento_id = r$doc
            ))
            .cd_w(
                con, cand$id[k], "coincide", r$doc, nota, autor,
                "interior-irregulares", x, cifras = filas
            )
            n[["coincide"]] <- n[["coincide"]] + 1L
        }
        message(
            sprintf(
                paste0(
                    "Interior, llegadas irregulares: %d frases · %d coinciden ",
                    "· %d no coinciden (no escritas) · %d sin regla"
                ),
                nrow(cand), n[["coincide"]], n[["no_coincide"]],
                n[["sin_regla"]]
            )
        )
        invisible(n)
    }
