# =============================================================================
# retribuciones.R  —  Lo que cobra cada diputado según la tabla oficial
#
# Fuente de los importes: «Régimen económico y ayudas de los Diputados» del
# Congreso (modelo/retribuciones/congreso.csv, con URL y fecha de consulta).
# Fuente de los cargos: la ficha de cada diputado en congreso.es, ya
# archivada (fuentes/CONGRESO/fichas/fichas, «Cargos» e «Histórico»).
#
# Cálculo, mensual y bruto:
#   asignación constitucional
#   + indemnización por gastos (Madrid o resto, por su circunscripción)
#   + complementos por cargo en la Mesa, la Junta de Portavoces y las
#     comisiones. «Los de cada grupo no son acumulables»: dentro de cada
#     columna de la tabla (complemento de Mesa, gastos de representación,
#     gastos de libre disposición) cuenta solo el mayor de sus cargos.
# Es lo que fija la tabla para sus cargos, no su nómina: no incluye ayudas
# de alojamiento o transporte ni lo que cobre fuera del Congreso (Gobierno).
# Fecha de referencia: el último día de la XV Legislatura antes de la
# disolución, o su último día como diputado si se fue antes.
#
# Neto estimado: el bruto menos la retención de IRPF que fija el Reglamento
# del IRPF (RD 439/2007, arts. 83 a 86), con la misma escala en toda España.
# La Seguridad Social la paga la Cámara (art. 9 del Reglamento del Congreso;
# congreso.es/cem/protsocial), así que no se descuenta. Supuestos fijos: 12
# pagas (la tabla da importes «al mes» y no cita pagas extra), solo el mínimo
# personal (sin hijos ni otras rentas) y 2.000 € de gastos deducibles (Ley
# del IRPF, art. 19.2.f). La indemnización por gastos está exenta (art.
# 17.2.b) y se suma entera. Es la retención, no el impuesto final: en la
# declaración de la renta cuentan la comunidad autónoma y la familia.
#
# API pública:
#   retribuciones_exportar()  →  web/datos/retribuciones.json
# =============================================================================

.RE_FIN_XV <- "2026-10-05"
# Disolución de las Cortes (RD 806/2026, BOE-A-2026-20742): desde el día
# siguiente solo cobran los miembros de la Diputación Permanente, titulares y
# suplentes (régimen económico del Congreso, archivado: «percibirán … la
# asignación constitucional, la indemnización … y un complemento … equivalente …
# a la totalidad de los que venían percibiendo»). La lista sale de los cargos de
# su ficha del Congreso (archivada después de la disolución).
.RE_DISOLUCION <- "2026-10-06"

# Escala de retención (RIRPF art. 85.1): desde, tipo
.RE_ESCALA <- data.frame(
    desde = c(0, 12450, 20200, 35200, 60000, 300000),
    tipo = c(19, 24, 30, 37, 45, 47) / 100
)
.RE_MINIMO <- 5550 # mínimo personal (Ley del IRPF, art. 57)
.RE_GASTOS <- 2000 # otros gastos deducibles (Ley del IRPF, art. 19.2.f)

.re_escala <- function(b) {
    e <- .RE_ESCALA
    hasta <- c(e$desde[-1], Inf)
    sum(pmax(0, pmin(b, hasta) - e$desde) * e$tipo)
}

# Tipo de retención anual (RIRPF arts. 83 a 86) para un bruto sujeto al mes
.re_tipo_retencion <- function(sujeto_mes, pagas = 12) {
    g <- pagas * sujeto_mes
    base <- g - .RE_GASTOS
    if (base <= .RE_MINIMO) return(0)
    round(100 * max(0, .re_escala(base) - .re_escala(.RE_MINIMO)) / g, 2) / 100
}

# «Thu Aug 17 00:00:00 CEST 2023» → «2023-08-17»
.re_fecha <- function(x) {
    m <- regmatches(
        x,
        regexec("([A-Z][a-z]{2}) ([0-9]{2}) [0-9:]{8} [A-Z]+ ([0-9]{4})", x)
    )
    vapply(
        m, function(v)
            if (length(v) == 4)
                sprintf("%s-%02d-%s", v[4], match(v[2], month.abb), v[3]) else
                NA_character_,
        ""
    )
}

# Cargos de una ficha: texto, desde, hasta
.re_cargos_ficha <- function(ruta) {
    h <- xml2::read_html(gzfile(ruta))
    li <- xml2::xml_find_all(
        h,
        paste0(
            "//div[@id='accordionCargos']/preceding::ul[1]/li | //",
            "ul[@class='cargos']/li"
        )
    )
    t <- trimws(gsub("\\s+", " ", xml2::xml_text(li)))
    t <- t[grepl(" desde el ", t)]
    data.frame(
        cargo = trimws(sub(" desde el .*$", "", sub(" de la ", " ", t))),
        desde = .re_fecha(sub("^.* desde el ", "", t)),
        hasta = .re_fecha(ifelse(grepl(" al ", t), sub("^.* al ", "", t), NA))
    )
}

# Grupo de la tabla oficial al que da derecho un cargo (NA si ninguno)
.re_tipo <- function(cargo) {
    c <- iconv(tolower(cargo), "UTF-8", "ASCII//TRANSLIT")
    ifelse(
        grepl(
            "^president[ae] (mesa del congreso|congreso de los diputados)", c
        ),
        "Presidente",
        ifelse(
            grepl("^vicepresident[ae] .*mesa del congreso", c),
            "Vicepresidentes",
            ifelse(
                grepl("^secretari[oa] .*mesa del congreso", c), "Secretarios",
                ifelse(
                    grepl("^portavoz titular junta de portavoces", c),
                    "Portavoces",
                    ifelse(
                        grepl("^portavoz adjunt[oa] junta de portavoces", c),
                        "Portavoces adjuntos",
                        ifelse(
                            grepl("^president[ae] comision", c),
                            "Presidentes de Comisión",
                            ifelse(
                                grepl(
                                    paste0(
                                        "^vicepresident[ae] (primer[oa]|",
                                        "segund[oa])? ?comision"
                                    ),
                                    c
                                ),
                                "Vicepresidentes de Comisión",
                                ifelse(
                                    grepl(
                                        paste0(
                                            "^secretari[oa] (primer[oa]|",
                                            "segund[oa])? ?comision"
                                        ),
                                        c
                                    ),
                                    "Secretarios de Comisión",
                                    ifelse(
                                        grepl("^portavoz comision", c),
                                        "Portavoces de Comisión", NA_character_
                                    )
                                )
                            )
                        )
                    )
                )
            )
        )
    )
}

# Retribución mensual de una persona en la fecha `d`
.re_calculo <- function(cargos, circ, d, tabla) {
    imp <- function(concepto, cargo)
        tabla$importe_mes[tabla$concepto == concepto & tabla$cargo == cargo]
    vig <- cargos[
        !is.na(cargos$tipo) & cargos$desde <= d &
            (is.na(cargos$hasta) | cargos$hasta >= d),
    ]
    madrid <- identical(circ, "Madrid")
    lineas <- list(
        list(
            concepto = "Asignación constitucional",
            importe = imp("asignacion", "Diputado"), tributa = TRUE
        ),
        list(
            concepto = sprintf(
                "Indemnización por gastos (%s)",
                if (madrid) "Madrid" else "fuera de Madrid"
            ),
            importe = imp(
                "indemnizacion",
                if (madrid) "Madrid" else "Circunscripción distinta de Madrid"
            ),
            tributa = FALSE
        )
    )
    NOMBRE <- c(
        complemento = "Complemento de la Mesa",
        representacion = "Gastos de representación",
        libre_disposicion = "Gastos de libre disposición"
    )
    for (k in names(NOMBRE)) {
        v <- vapply(vig$tipo, function(t) {
            x <- imp(k, t)
            if (length(x)) x else 0
        }, 0)
        if (length(v) && max(v) > 0) {
            j <- which.max(v)
            lineas[[length(lineas) + 1]] <- list(
                concepto = NOMBRE[[k]], cargo = vig$cargo[j], importe = v[[j]],
                tributa = TRUE
            )
        }
    }
    total <- sum(vapply(lineas, `[[`, 0, "importe"))
    sujeto <- sum(
        vapply(Filter(function(l) l$tributa, lineas), `[[`, 0, "importe")
    )
    tipo <- .re_tipo_retencion(sujeto)
    list(
        fecha = d, total = round(total, 2), sujeto = round(sujeto, 2),
        tipo_retencion = tipo, retencion = round(sujeto * tipo, 2),
        neto = round(total - sujeto * tipo, 2),
        lineas = lineas, cargos = unique(vig$cargo)
    )
}

#' Exportar lo que cobra cada diputado de la XV según la tabla oficial
#' @export
retribuciones_exportar <- function(
  con, dir = "web/datos", tabla = "modelo/retribuciones/congreso.csv",
  fichas = "fuentes/CONGRESO/fichas/fichas"
) {
    tb <- utils::read.csv(tabla, encoding = "UTF-8", stringsAsFactors = FALSE)
    tb <- tb[tb$anio == max(tb$anio), ]
    f <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT ente_id, cod_parlamentario FROM congreso_ficha WHERE ",
            "legislatura = 'XV' AND ente_id IS NOT NULL"
        )
    )
    esc <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT ente_a ente_id, desde, hasta, detalle FROM ente_vinculo ",
            "WHERE tipo = 'diputado' AND detalle LIKE 'Leg. XV ·%'"
        )
    )
    esc$circ <- trimws(sub("^Leg. XV · ", "", esc$detalle))
    out <- list()
    for (i in seq_len(nrow(f))) {
        ruta <- file.path(
            fichas, sprintf("L15_%s.html.gz", f$cod_parlamentario[i])
        )
        e <- esc[esc$ente_id == f$ente_id[i], ]
        if (!file.exists(ruta) || !nrow(e)) next
        cg <- tryCatch(.re_cargos_ficha(ruta), error = function(err) NULL)
        if (is.null(cg)) next
        cg$tipo <- .re_tipo(cg$cargo)
        fin <- min(c(.RE_FIN_XV, e$hasta[!is.na(e$hasta)]))
        dp <- any(
            grepl("Diputación Permanente", cg$cargo) & cg$desde <=
                .RE_DISOLUCION & (is.na(cg$hasta) | cg$hasta >= .RE_DISOLUCION)
        )
        out[[f$ente_id[i]]] <- c(
            .re_calculo(cg, e$circ[1], fin, tb),
            list(
                en_ejercicio = fin == .RE_FIN_XV && dp, en_tabla = fin ==
                    .RE_FIN_XV, diputacion_permanente = dp,
                motivo = if (fin == .RE_FIN_XV && !dp)
                    "disolucion" else if (fin < .RE_FIN_XV)
                    "dejo_escano" else NA_character_
            )
        )
    }
    # cargo de Gobierno vigente: sueldo del cargo; si además es diputado, del
    # Congreso solo la indemnización por gastos (LOREG art. 158.1; lectura de
    # asistente:claude, sin verificar)
    gob <- retribuciones_gobierno(con)
    for (id in intersect(names(gob), names(out))) {
        if (isTRUE(out[[id]]$en_ejercicio)) {
            ind <- Filter(function(l) !l$tributa, out[[id]]$lineas)
            gob[[id]]$congreso <- list(
                concepto = ind[[1]]$concepto, importe = ind[[1]]$importe, nota =
                    paste0(
                        "LOREG art. 158.1: una sola remuneración pública, sin ",
                        "perjuicio de dietas e indemnizaciones (lectura de ",
                        "asistente:claude, sin verificar)"
                    )
            )
        }
        out[[id]]$gobierno <- gob[[id]]
    }
    # Senado y Parlamento Europeo
    sen <- retribuciones_senado(con)
    pe <- retribuciones_pe(con)
    solap <- intersect(
        c(names(sen), pe$meps$ente_id), c(names(out), names(gob))
    )
    # los eurodiputados que dejaron el escaño no se solapan
    solap <- setdiff(solap, names(out))
    if (length(solap))
        message(
            paste0(
                "RETRIBUCIONES: personas en dos cargos a revisar ",
                "(incompatibilidad LOREG): "
            ),
            paste(solap, collapse = ", ")
        )
    # referencia de la tabla: los diputados hasta la disolución (la barra
    # compara con todos ellos)
    vivos <- Filter(function(x) x$en_tabla, out)
    tot <- vapply(vivos, `[[`, 0, "total")
    net <- vapply(vivos, `[[`, 0, "neto")
    pres <- names(vivos)[
        vapply(
            vivos, function(x)
                any(
                    grepl(
                        "^President[ae] (Mesa del Congreso|Congreso)", x$cargos
                    )
                ),
            NA
        )
    ][1]
    nom <- DBI::dbGetQuery(
        con,
        sprintf(
            "SELECT id, nombre FROM ente WHERE id IN (%s)", .lista_sql(pres)
        )
    )
    vsen <- Filter(function(x) x$en_tabla, sen)
    tsen <- vapply(vsen, `[[`, 0, "total")
    nsen <- vapply(vsen, `[[`, 0, "neto")
    psen <- names(vsen)[
        vapply(vsen, function(x) "Presidente del Senado" %in% x$tipos, NA)
    ][1]
    nomsen <- if (is.na(psen))
        NA_character_ else
        DBI::dbGetQuery(
            con,
            sprintf(
                "SELECT nombre FROM ente WHERE id IN (%s)", .lista_sql(psen)
            )
        )$nombre[1]
    gi <- attr(gob, "importes")
    res <- list(
        fecha = .RE_FIN_XV, disolucion = list(
            fecha = .RE_DISOLUCION,
            boe = "https://www.boe.es/diario_boe/txt.php?id=BOE-A-2026-20742",
            diputacion_permanente = sum(
                vapply(out, function(x) isTRUE(x$en_ejercicio), NA)
            )
        ),
        anio_tabla = max(tb$anio), fuente = tb$fuente[1],
        consultado = tb$consultado[1], n = length(tot),
        media = round(mean(tot), 2), mediana = round(stats::median(tot), 2),
        minimo = min(tot), maximo = max(tot),
        presidente = list(
            nombre = nom$nombre[1], total = vivos[[pres]]$total,
            neto = vivos[[pres]]$neto
        ),
        neto = list(
            media = round(mean(net), 2), mediana = round(stats::median(net), 2),
            minimo = min(net), maximo = max(net)
        ),
        supuestos = list(
            pagas = 12, minimo_personal = .RE_MINIMO, gastos = .RE_GASTOS,
            seguridad_social = "a cargo de la Cámara",
            normas = c(
                rirpf =
                    "https://www.boe.es/buscar/act.php?id=BOE-A-2007-6820#a85",
                lirpf =
                    "https://www.boe.es/buscar/act.php?id=BOE-A-2006-20764#a17",
                protsocial = "https://www.congreso.es/es/cem/protsocial"
            )
        ),
        senado = list(
            n = length(tsen), media = round(mean(tsen), 2),
            mediana = round(stats::median(tsen), 2), minimo = min(tsen),
            maximo = max(tsen),
            presidente = list(
                nombre = nomsen,
                total = if (is.na(psen)) NA else vsen[[psen]]$total
            ),
            neto = list(
                media = round(mean(nsen), 2),
                mediana = round(stats::median(nsen), 2)
            ),
            pagas = .RE_PAGAS_SEN, anio_tabla = max(attr(sen, "tabla")$anio),
            fuente = attr(sen, "tabla")$fuente[1],
            consultado = attr(sen, "tabla")$consultado[1]
        ),
        pe = list(
            n = nrow(pe$meps), enlazados = sum(!is.na(pe$meps$ente_id)),
            sueldo = pe$tabla$importe_mes[pe$tabla$concepto == "sueldo"],
            fuente = trimws(strsplit(pe$tabla$fuente[1], ";")[[1]][1]),
            archivada = pe$tabla$archivada[1] %in% c("si", "sí"),
            norma = pe$tabla$nota[pe$tabla$concepto == "sueldo"],
            lista = "https://data.europarl.europa.eu/api/v2/meps/show-current"
        ),
        distribucion = list(
            diputado = sort(unname(tot)), senador = sort(unname(tsen))
        ),
        referencias = Filter(Negate(is.null), list(
            list(
                cargo = "Diputado", mediana = round(stats::median(tot), 2),
                n = length(tot)
            ),
            list(
                cargo = "Senador", mediana = round(stats::median(tsen), 2),
                n = length(tsen)
            ),
            list(
                cargo = "Ministro",
                mediana = gi$mensual[gi$cargo == "ministro"],
                n = unname(attr(gob, "n_tipo")["ministro"])
            ),
            list(
                cargo = "Presidente del Gobierno",
                mediana = gi$mensual[gi$cargo == "presidente"], n = 1L
            ),
            list(
                cargo = "Eurodiputado",
                mediana = pe$tabla$importe_mes[pe$tabla$concepto == "sueldo"],
                n = nrow(pe$meps)
            )
        )),
        personas = c(
            lapply(out, function(x) c(
                x[
                    c(
                        "fecha", "total", "sujeto", "tipo_retencion",
                        "retencion", "neto", "lineas", "en_ejercicio",
                        "diputacion_permanente", "motivo"
                    )
                ],
                if (!is.null(x$gobierno)) list(gobierno = x$gobierno)
            )),
            lapply(
                sen, function(x)
                    x[
                        c(
                            "fecha", "total", "sujeto", "tipo_retencion",
                            "retencion", "neto", "lineas", "en_ejercicio",
                            "diputacion_permanente", "motivo", "camara", "pagas"
                        )
                    ]
            ),
            lapply(
                gob[setdiff(names(gob), names(out))],
                function(x) list(en_ejercicio = FALSE, gobierno = x)
            )
        ),
        gobierno = list(
            importes = attr(gob, "importes"),
            subidas = utils::read.csv(
                "modelo/retribuciones/gobierno_subidas.csv", encoding = "UTF-8",
                stringsAsFactors = FALSE
            ),
            ley = "https://www.boe.es/buscar/act.php?id=BOE-A-2022-22128#a21",
            compatibilidad =
                paste0(
                    "https://www.boe.es/buscar/",
                    "act.php?id=BOE-A-1985-11672#acientocincuentayocho"
                )
        )
    )
    # quien pasó del Congreso al Senado tiene dos entradas: queda la que está en
    # ejercicio (o la última)
    pn <- names(res$personas)
    quitar <- unlist(lapply(unique(pn[duplicated(pn)]), function(d) {
        k <- which(pn == d)
        ok <- k[vapply(res$personas[k], function(x) isTRUE(x$en_ejercicio), NA)]
        setdiff(k, if (length(ok)) ok[1] else k[length(k)])
    }))
    if (length(quitar)) res$personas <- res$personas[-quitar]
    # eurodiputados: se añaden a su entrada (si ya la tenían por el Congreso) o
    # crean una
    for (i in which(!is.na(pe$meps$ente_id))) {
        e <- pe$meps$ente_id[i]
        m <- list(
            desde = pe$meps$desde[i], grupo = pe$meps$grupo[i],
            n = nrow(pe$meps), pe_id = pe$meps$id[i]
        )
        if (is.null(res$personas[[e]]))
            res$personas[[e]] <- list(en_ejercicio = TRUE, camara = "pe")
        res$personas[[e]]$pe <- m
    }
    jsonlite::write_json(
        res, file.path(dir, "retribuciones.json"), auto_unbox = TRUE,
        null = "null", na = "null", digits = NA
    )
    message(sprintf(
        paste0(
            "RETRIBUCIONES: %d diputados de la XV · media %.2f €/mes bruto, ",
            "%.2f neto · presidencia %.2f bruto, %.2f neto"
        ),
        length(tot), res$media, res$neto$media, res$presidente$total,
        res$presidente$neto
    ))
    invisible(res)
}

# --- Altos cargos del Gobierno -----------------------------------
#
# Importes: Ley 31/2022 de PGE para 2023, art. 21 (prorrogada desde 2024),
# actualizados con las subidas aprobadas después (modelo/retribuciones/
# gobierno_subidas.csv): cada subida se calcula sobre las retribuciones vigentes
# a 31 de diciembre del año que dice la norma. Presidente, vicepresidentes y
# ministros: doce mensualidades sin pagas extra. Secretarios de Estado: sueldo y
# complemento de destino en doce mensualidades, específico anual y dos pagas
# extra; sin la productividad, que es variable. Sin la antigüedad.
# Cargos: nombramientos y ceses del BOE (sumarios archivados, sección II) y el
# Real Decreto colectivo de nombramiento de ministros, archivado.
# Diputado y miembro del Gobierno: LOREG art. 158.1, «no podrán percibir más de
# una remuneración … sin perjuicio de las dietas e indemnizaciones»: cobra el
# sueldo del cargo de Gobierno y del Congreso solo la indemnización por gastos
# (lectura de asistente:claude, sin verificar por una persona).

.re_gob_importes <- function(
  tabla = "modelo/retribuciones/gobierno.csv",
  subidas = "modelo/retribuciones/gobierno_subidas.csv", anio = 2026
) {
    tb <- utils::read.csv(tabla, encoding = "UTF-8", stringsAsFactors = FALSE)
    sb <- utils::read.csv(subidas, encoding = "UTF-8", stringsAsFactors = FALSE)
    # importe de la Ley 31/2022 (año 2023)
    base23 <- tapply(tb$importe_anual, tb$cargo, sum)
    # adicionales de 2023 sobre 2022
    r <- base23 + base23 / 1.025 * sum(sb$porcentaje[sb$anio == 2023]) / 100
    for (a in 2024:anio) r <- r * (1 + sum(sb$porcentaje[sb$anio == a]) / 100)
    data.frame(
        cargo = names(r), anual = round(as.numeric(r), 2),
        anual_2023 = as.numeric(base23),
        mensual = round(
            as.numeric(r) / ifelse(names(r) == "secretario_estado", 12, 12), 2
        ),
        pagas = ifelse(
            names(r) == "secretario_estado",
            "doce mensualidades y dos pagas extra (mensualizado)",
            "doce mensualidades, sin pagas extra"
        )
    )
}

.re_gob_tipo <- function(x) {
    c <- tolower(x)
    ifelse(
        grepl("^presidente del gobierno$", c), "presidente",
        ifelse(grepl("^vicepresident[ea] .*del gobierno", c), "vicepresidente",
            ifelse(
                grepl("^ministr[oa] ", c), "ministro",
                ifelse(
                    grepl("^secretari[oa] de estado ", c), "secretario_estado",
                    NA_character_
                )
            )
        )
    )
}

#' Cargos de Gobierno según el BOE (nombramientos y ceses)
#' @export
gobierno_cargos <- function(dir = "fuentes/BOE/sumarios", desde = "2023-11-01",
                            colectivos = paste0(
                                "fuentes/BOE/retribuciones/",
                                "BOE-A-2023-23543.html"
                            )) {
    fs <- list.files(dir, pattern = "^\\d{8}\\.json$", full.names = TRUE)
    fs <- fs[
        as.Date(sub("\\.json$", "", basename(fs)), "%Y%m%d") >= as.Date(desde)
    ]
    CARGO <-
        paste0(
            "(Presidente del Gobierno|Vicepresident[ea] \\S+ del Gobierno|",
            "Ministr[oa] (?:de |del |para )[^.]+?|Secretari[oa] de Estado ",
            "(?:de |del |para )[^.]+?)"
        )
    it <- do.call(rbind, lapply(fs, function(f) {
        j <- jsonlite::read_json(f)
        out <- list()
        rec <- function(o) {
            if (is.list(o)) {
                if (
                    !is.null(o$titulo) && !is.null(o$identificador) &&
                        grepl("Real Decreto", o$titulo, fixed = TRUE))
                    out[[length(out) + 1]] <<- data.frame(
                        titulo = o$titulo, id = o$identificador,
                        url = o$url_html %||% NA_character_
                    )
                for (v in o) rec(v)
            }
        }
        rec(j)
        if (length(out))
            cbind(
                fecha = as.character(
                    as.Date(sub("\\.json$", "", basename(f)), "%Y%m%d")
                ),
                do.call(rbind, out)
            )
    }))
    nom <- regmatches(
        it$titulo,
        regexec(
            paste0("por el que se nombra ", CARGO, " a (?:don|doña) (.+?)\\.$"),
            it$titulo, perl = TRUE
        )
    )
    ces <- regmatches(
        it$titulo,
        regexec(
            paste0(
                paste0(
                    "por el que se (?:dispone|declara) el cese de (?:don|",
                    "doña) (.+?) como "
                ),
                CARGO,
                "(?:, (?:a petición propia|por pase a otro destino)[^.]*)?\\.$"
            ),
            it$titulo, perl = TRUE
        )
    )
    n <- do.call(
        rbind,
        lapply(
            which(lengths(nom) == 3), function(i)
                data.frame(
                    fecha = it$fecha[i], cargo = nom[[i]][2],
                    persona = nom[[i]][3], id = it$id[i], url = it$url[i]
                )
        )
    )
    c <- do.call(
        rbind,
        lapply(
            which(lengths(ces) == 3), function(i)
                data.frame(
                    fecha = it$fecha[i], persona = ces[[i]][2],
                    cargo = ces[[i]][3], id = it$id[i], url = it$url[i]
                )
        )
    )
    # nombramientos colectivos de ministros (lista en el texto del Real Decreto
    # archivado)
    for (f in colectivos[file.exists(colectivos)]) {
        t <- xml2::xml_text(xml2::read_html(f))
        id <- sub("\\.html$", "", basename(f))
        l <- regmatches(
            t,
            gregexpr(
                paste0(
                    "(Ministr[oa] (?:de |del |para )[^\\n]+?) a (?:don|doña) ",
                    "([^\\n.]+)\\."
                ),
                t, perl = TRUE
            )
        )[[1]]
        fecha <- it$fecha[it$id == id][1]
        if (length(l)) n <- rbind(n, data.frame(
            fecha = fecha, cargo = sub(" a (don|doña) .*$", "", l),
            persona = sub("^.* a (don|doña) (.+)\\.$", "\\2", l), id = id,
            url = paste0("https://www.boe.es/diario_boe/txt.php?id=", id)
        ))
    }
    n$tipo <- .re_gob_tipo(n$cargo)
    n <- n[!is.na(n$tipo), ]
    norm <- function(x) tolower(.sin_tildes(trimws(x)))
    # fin: su cese en ese cargo o, si el BOE lo da en un título conjunto que no
    # casa, el nombramiento de otra persona para el mismo cargo
    n$hasta <- vapply(seq_len(nrow(n)), function(i) {
        k <- c(
            c$fecha[
                norm(c$persona) == norm(n$persona[i]) & norm(c$cargo) ==
                    norm(n$cargo[i]) & c$fecha >= n$fecha[i]
            ],
            n$fecha[
                norm(n$cargo) == norm(n$cargo[i]) & norm(n$persona) !=
                    norm(n$persona[i]) & n$fecha > n$fecha[i]
            ]
        )
        if (length(k)) min(k) else NA_character_
    }, "")
    n
}

# persona del BOE → ente: todas las palabras del nombre de la ficha están en el
# del BOE, y solo una ficha
.re_gob_ente <- function(con, personas) {
    per <- DBI::dbGetQuery(
        con, "SELECT id, nombre FROM ente WHERE tipo = 'persona'"
    )
    pal <- function(x) strsplit(tolower(.sin_tildes(x)), "[^a-z]+")
    pp <- pal(per$nombre)
    vapply(personas, function(p) {
        w <- pal(p)[[1]]
        k <- which(
            vapply(
                pp, function(q) length(q) >= 2 && all(q[nzchar(q)] %in% w), NA
            )
        )
        if (length(k) == 1) per$id[k] else NA_character_
    }, "", USE.NAMES = FALSE)
}

#' Retribución de los cargos de Gobierno vigentes, para la ficha
#' @export
retribuciones_gobierno <- function(con, hoy = format(Sys.Date())) {
    imp <- .re_gob_importes(anio = as.integer(substr(hoy, 1, 4)))
    g <- gobierno_cargos()
    g$ente_id <- .re_gob_ente(con, g$persona)
    vig <- g[g$fecha <= hoy & (is.na(g$hasta) | g$hasta > hoy), ]
    # titulares vigentes por cargo
    n_tipo <- vapply(
        split(vig$persona, vig$tipo), function(p) length(unique(p)), 0L
    )
    v <- g[
        !is.na(g$ente_id) & g$fecha <= hoy & (is.na(g$hasta) | g$hasta > hoy),
    ]
    rango <- c(
        presidente = 4, vicepresidente = 3, ministro = 2, secretario_estado = 1
    )
    v <- v[order(v$ente_id, -rango[v$tipo]), ]
    out <- lapply(split(v, v$ente_id), function(x) {
        i <- imp[imp$cargo == x$tipo[1], ]
        tipo <- .re_tipo_retencion(i$mensual)
        list(
            cargo = x$cargo[1], otros_cargos = I(unique(x$cargo[-1])),
            tipo = x$tipo[1], desde = x$fecha[1], nombramiento = x$url[1],
            anual = i$anual, mensual = i$mensual, pagas = i$pagas,
            tipo_retencion = tipo, neto = round(i$mensual * (1 - tipo), 2),
            homologos = list(
                n = unname(n_tipo[x$tipo[1]]),
                iguales = unname(n_tipo[x$tipo[1]])
            )
        )
    })
    attr(out, "importes") <- imp
    attr(out, "n_tipo") <- n_tipo
    out
}

# --- Senado
# -------------------------------------------------------
#
# Importes: «Régimen económico» de los senadores
# (modelo/retribuciones/senado.csv, copia archivada en
# fuentes/SENADO/retribuciones). Todas las percepciones, en 14 pagas; la
# indemnización por gastos está exenta. Cargos: la ficha de cada senador (datos
# abiertos, fuentes/SENADO/senadores/<fecha>/ficha_<id>.xml, «cargos»).
# Complementos «incompatibles entre sí, salvo» el del Presidente del Senado con
# el de Presidente de Comisión y los de Portavoz de Grupo con un cargo en
# Comisión (lectura de asistente:claude, sin verificar: la tabla da «asignación»
# y «complemento» del cargo y se suman los dos).

.RE_PAGAS_SEN <- 14

.re_sen_cargos_ficha <- function(ruta) {
    x <- xml2::read_xml(ruta)
    cg <- xml2::xml_find_all(x, "//cargos/cargo")
    g <- function(k)
        vapply(
            cg, function(n) trimws(xml2::xml_text(xml2::xml_find_first(n, k))),
            ""
        )
    f <- function(v)
        ifelse(nzchar(v), format(as.Date(v, "%d/%m/%Y")), NA_character_)
    data.frame(
        clase = g("cargoOrganoTipo"), cargo = g("cargoNombre"),
        organo = g("cargoOrganoNombre"), desde = f(g("cargoAltaFec")),
        hasta = f(g("cargoBajaFec")), stringsAsFactors = FALSE
    )
}

# Cargo de la ficha → concepto de la tabla del Senado (NA si no da complemento)
.re_sen_tipo <- function(clase, cargo) {
    c <- iconv(tolower(cargo), "UTF-8", "ASCII//TRANSLIT")
    t <- rep(NA_character_, length(c))
    m <- clase == "MESA"
    t[m & grepl("^president", c)] <- "Presidente del Senado"
    t[m & grepl("^vicepresident", c)] <- "Vicepresidentes del Senado"
    t[m & grepl("^secretari", c)] <- "Secretarios del Senado"
    g <- clase == "GRUPO"
    t[g & grepl("^portavoz adjunt", c)] <- "Portavoces adjuntos de Grupo"
    t[g & grepl("^portavoz$", c)] <- "Portavoces de Grupo"
    k <- clase == "COMIS"
    t[k & grepl("^president", c)] <- "Presidentes de Comisión"
    t[k & grepl("^vicepresident", c)] <- "Vicepresidentes de Comisión"
    t[k & grepl("^secretari", c)] <- "Secretarios de Comisión"
    t[k & grepl("^portavoz", c)] <- "Portavoces de Comisión"
    t[k & grepl("^viceportavoz", c)] <- "Portavoces adjuntos de Comisión"
    t
}

.re_sen_calculo <- function(cargos, madrid, d, tabla) {
    imp <- function(concepto, cargo)
        tabla$importe_mes[tabla$concepto == concepto & tabla$cargo == cargo]
    vig <- cargos[
        !is.na(cargos$tipo) & !is.na(cargos$desde) & cargos$desde <= d &
            (is.na(cargos$hasta) | cargos$hasta >= d),
    ]
    lineas <- list(
        list(
            concepto = "Asignación constitucional",
            importe = imp("asignacion", "Senador"), tributa = TRUE
        ),
        list(
            concepto = sprintf(
                "Indemnización por gastos (%s)",
                if (madrid) "Madrid" else "fuera de Madrid"
            ),
            importe = imp(
                "indemnizacion",
                if (madrid) "Madrid" else "Circunscripción distinta de Madrid"
            ),
            tributa = FALSE
        )
    )
    # complemento de un cargo: asignación del cargo + complemento
    valor <- function(t)
        sum(
            tabla$importe_mes[
                tabla$cargo == t & tabla$concepto %in%
                    c("asignacion_cargo", "complemento")
            ]
        )
    grupo <- function(t)
        tabla$grupo[tabla$cargo == t & tabla$concepto == "complemento"][1]
    tt <- unique(vig$tipo)
    if (length(tt)) {
        v <- vapply(tt, valor, 0)
        gr <- setNames(vapply(tt, grupo, ""), tt)
        opciones <- as.list(tt) # un solo complemento
        # Portavoz de Grupo con cargo en Comisión
        for (a in tt[gr == "grupo"])
            for (b in tt[gr == "comision"])
                opciones[[length(opciones) + 1]] <- c(a, b)
        if (
            "Presidente del Senado" %in% tt && "Presidentes de Comisión" %in%
                tt)
            opciones[[length(opciones) + 1]] <- c(
                "Presidente del Senado", "Presidentes de Comisión"
            )
        tot <- vapply(opciones, function(o) sum(v[o]), 0)
        for (o in opciones[[which.max(tot)]]) {
            cg <- vig$cargo[which(vig$tipo == o)[1]]
            org <- vig$organo[which(vig$tipo == o)[1]]
            lineas[[length(lineas) + 1]] <- list(
                concepto = c(
                    mesa = "Complemento de la Mesa",
                    grupo = "Complemento de Grupo",
                    comision = "Complemento de Comisión"
                )[[gr[[o]]]],
                cargo = paste0(cg, " · ", org), importe = v[[o]], tributa = TRUE
            )
        }
    }
    total <- sum(vapply(lineas, `[[`, 0, "importe"))
    sujeto <- sum(
        vapply(Filter(function(l) l$tributa, lineas), `[[`, 0, "importe")
    )
    tipo <- .re_tipo_retencion(sujeto, .RE_PAGAS_SEN)
    list(
        fecha = d, total = round(total, 2), sujeto = round(sujeto, 2),
        tipo_retencion = tipo, retencion = round(sujeto * tipo, 2),
        neto = round(total - sujeto * tipo, 2), lineas = lineas,
        cargos = unique(vig$cargo[!is.na(vig$tipo)]), tipos = tt
    )
}

#' Lo que cobra cada senador de la XV según el régimen económico del Senado
#' @export
retribuciones_senado <- function(
  con, tabla = "modelo/retribuciones/senado.csv",
  dir = "fuentes/SENADO/senadores"
) {
    tb <- utils::read.csv(tabla, encoding = "UTF-8", stringsAsFactors = FALSE)
    tb <- tb[tb$anio == max(tb$anio), ]
    cap <- max(list.dirs(dir, recursive = FALSE, full.names = FALSE))
    id <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT ente_id, valor idweb FROM ente_identificador WHERE ",
            "sistema = 'senado_senador'"
        )
    )
    esc <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT ente_a ente_id, desde, hasta, detalle FROM ente_vinculo ",
            "WHERE tipo = 'senador' AND detalle LIKE 'Leg. XV ·%'"
        )
    )
    esc$donde <- trimws(sub("^.*?: ", "", esc$detalle))
    out <- list()
    for (e in unique(esc$ente_id)) {
        ruta <- file.path(
            dir, cap, sprintf("ficha_%s.xml", id$idweb[id$ente_id == e][1])
        )
        if (!file.exists(ruta)) next
        cg <- tryCatch(.re_sen_cargos_ficha(ruta), error = function(err) NULL)
        if (is.null(cg)) next
        cg$tipo <- .re_sen_tipo(cg$clase, cg$cargo)
        x <- esc[esc$ente_id == e, ]
        fin <- min(c(.RE_FIN_XV, x$hasta[!is.na(x$hasta)]))
        dp <- any(
            cg$clase == "DIPPERM" & !is.na(cg$desde) & cg$desde <=
                .RE_DISOLUCION & (is.na(cg$hasta) | cg$hasta >= .RE_DISOLUCION)
        )
        out[[e]] <- c(
            .re_sen_calculo(cg, any(grepl("Madrid", x$donde)), fin, tb),
            list(
                camara = "senado", pagas = .RE_PAGAS_SEN, en_ejercicio = fin ==
                    .RE_FIN_XV, en_tabla = fin == .RE_FIN_XV,
                diputacion_permanente = dp, motivo = if (fin < .RE_FIN_XV)
                    "dejo_escano" else NA_character_
            )
        )
    }
    attr(out, "tabla") <- tb
    out
}

# --- Parlamento Europeo
# -------------------------------------------
#
# Lista: datos abiertos del Parlamento Europeo (data.europarl.europa.eu,
# eurodiputados en ejercicio, archivada en fuentes/PARLAMENTO_EUROPEO). Cruce
# con las personas de la base por las palabras del nombre y, si coincide, por
# Wikidata (P39 «miembro del Parlamento Europeo»). El importe del sueldo
# (Estatuto, art. 10: 38,5 % del sueldo base de un juez del TJUE) está pendiente
# de archivar: modelo/retribuciones/pe.csv.

retribuciones_pe <- function(
  con, dir = "fuentes/PARLAMENTO_EUROPEO", tabla = "modelo/retribuciones/pe.csv"
) {
    f <- max(
        list.files(
            dir, pattern = "^meps_vigentes_.*\\.jsonld$", full.names = TRUE
        )
    )
    d <- jsonlite::read_json(f)$data
    es <- Filter(
        function(x) identical(x[["api:country-of-representation"]], "ES"), d
    )
    pe <- data.frame(
        id = vapply(es, `[[`, "", "identifier"),
        nombre = vapply(es, function(x) paste(x$givenName, x$familyName), ""),
        grupo = vapply(
            es, function(x) x[["api:political-group"]] %||% NA_character_, ""
        ),
        stringsAsFactors = FALSE
    )
    per <- DBI::dbGetQuery(
        con, "SELECT id, nombre, wikidata_qid FROM ente WHERE tipo = 'persona'"
    )
    pal <- function(x) strsplit(tolower(.sin_tildes(x)), "[^a-z]+")
    pp <- pal(per$nombre)
    wd <- system2(
        "sh",
        c(
            "-c",
            shQuote(
                paste0(
                    "zcat fuentes/WIKIDATA/extracto/personas_decl.tsv.gz |",
                    " awk -F'\\t' '$2==\"P39\" && $3==\"Q27169\"'"
                )
            )
        ),
        stdout = TRUE
    )
    wd <- utils::read.delim(
        text = wd, header = FALSE, quote = "",
        col.names = c("qid", "prop", "valor", "inicio", "fin"),
        stringsAsFactors = FALSE
    )
    wd$inicio <- substr(sub("^\\+", "", wd$inicio), 1, 10)
    wd$fin <- substr(sub("^\\+", "", wd$fin), 1, 10)
    wd_vig <- unique(wd$qid[wd$fin == "" & wd$inicio >= "2019-07-01"])
    asig <- vapply(seq_len(nrow(pe)), function(i) {
        w <- pal(pe$nombre[i])[[1]]
        w <- w[nzchar(w)]
        k <- which(vapply(pp, function(q) {
            q <- q[nzchar(q)]
            length(q) >= 2 && all(w %in% q)
        }, NA))
        if (length(k) > 1) k <- k[per$wikidata_qid[k] %in% wd_vig]
        if (length(k) == 1) per$id[k] else NA_character_
    }, "")
    # los que Wikidata da como eurodiputados vigentes y la lista del PE no casó
    # por nombre
    pe$ente_id <- asig
    pe$qid <- per$wikidata_qid[match(pe$ente_id, per$id)]
    pe$desde <- vapply(pe$qid, function(q) {
        v <- wd$inicio[wd$qid == q & wd$fin == ""]
        if (length(v)) max(v) else NA_character_
    }, "")
    list(
        meps = pe,
        tabla = utils::read.csv(
            tabla, encoding = "UTF-8", stringsAsFactors = FALSE
        ),
        lista = f
    )
}
