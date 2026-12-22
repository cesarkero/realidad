# =============================================================================
# contraste_bce_defunciones.R  —  Tipos oficiales del BCE y defunciones por causa
# (2026-12-21, contraste; asistente:claude, sin verificar)
#
# Dos conectores nuevos para indicadores que el usuario veía sin contraste:
#   contraste_tipos_bce()    regla:bce-tipos-v1       «el BCE sube los tipos al
#                            2,75 %»: facilidad de depósito, operaciones
#                            principales y facilidad marginal (API de datos del
#                            BCE, FM.B.U2.EUR.4F.KR.{DFR,MRR_FR,MLFR}.LEV: solo
#                            las fechas de cambio)
#   contraste_defunciones()  regla:ine-defunciones-v1 «se producen el doble de
#                            suicidios que de accidentes de tráfico» (INE, tabla
#                            7947, defunciones según la causa de muerte)
# Reglas fijas y públicas, sin modelo ni API de pago. Descarga con User-Agent del
# proyecto, pausa de 3 s y copia archivada con sha256 (.of_doc). robots.txt: la
# API del BCE no lo veta; ine.es solo veta /cgi-bin/, /buscar/ y similares (los
# csv_bdsc ya se usan). Solo «coincide» o «sin regla» en los tipos: la frase
# puede hablar de cualquiera de los tres y de una decisión aún no efectiva.
# =============================================================================

.TIPOS_BCE <- c(
    dfr = "facilidad de depósito",
    mro = "operaciones principales de financiación",
    mlf = "facilidad marginal de crédito"
)

.bce_tipos_series <- function(con) {
    base <- "https://data-api.ecb.europa.eu/service/data/FM/B.U2.EUR.4F.KR"
    leer <- function(clave, nombre) {
        d <- .of_doc(con, "Banco Central Europeo", sprintf(
            "%s.%s.LEV?format=csvdata&startPeriod=2007-01-01", base, clave),
            sprintf("BCE: tipo de la %s, fechas de cambio (FM.B.U2.EUR.4F.KR.%s.LEV)",
                nombre, clave), "Tipos oficiales (BCE)", "csv",
            "https://data.ecb.europa.eu/data/datasets/FM")
        t <- utils::read.csv(.of_ruta(con, d), stringsAsFactors = FALSE)
        list(doc = d, x = stats::setNames(as.numeric(t$OBS_VALUE),
            t$TIME_PERIOD))
    }
    list(dfr = leer("DFR", .TIPOS_BCE[["dfr"]]),
        mro = leer("MRR_FR", .TIPOS_BCE[["mro"]]),
        mlf = leer("MLFR", .TIPOS_BCE[["mlf"]]))
}

# tipo en vigor en una fecha (último cambio no posterior)
.bce_vigente <- function(x, fecha) {
    i <- which(as.Date(names(x)) <= as.Date(fecha))
    if (!length(i)) return(NA_real_)
    unname(x[max(i)])
}

# nivel al cierre de cada año (para la tendencia)
.bce_anual <- function(x, desde = 2007) {
    y <- desde:as.integer(substr(max(names(x)), 1, 4))
    v <- vapply(y, function(a) .bce_vigente(x, sprintf("%d-12-31", a)), 0)
    stats::setNames(v, y)
}

#' Contrastar «el BCE ha subido los tipos al X %» con los tipos oficiales
#'
#' Compara cada porcentaje de la frase con los tres tipos oficiales en vigor el
#' día en que se dijo (y siete días después, por si la decisión del jueves
#' aún no era efectiva) y con el tamaño del último cambio. Todos los
#' porcentajes de la frase deben cuadrar; si no, queda sin regla (nunca «no
#' coincide»). Tolerancia ±0,0105 con dos decimales y ±0,055 con uno. Fuera:
#' futuro y expectativas del mercado, hipotecas, Euríbor, inflación, bolsa.
#' @export
contraste_tipos_bce <- function(con, autor = "regla:bce-tipos-v1") {
    s <- .bce_tipos_series(con)
    .mk_reset(con, autor)
    c1 <- .mk_cand(con, paste0("(banco central europeo|\\bbce\\b|tipos? (de ",
        "inter[ée]s|oficiales?|de referencia)|facilidad de dep[óo]sito|precio ",
        "oficial del dinero)"))
    fuera <- paste0("hipotec|euribor|inflaci|ibex|selectivo|cotiz|bolsa|cuenta ",
        "remunerada|billete|\\bipc\\b|esperan|apunta|dispone|anticip|descuenta|",
        "mercados? (cree|prev)|nadie duda|se subir[áa]n|va a (subir|anunciar)|",
        "previsiblemente|\\d+ ?meses|a final de a[ñn]o|el pr[óo]ximo|\\bpib\\b|tope|",
        "econom|pr[ée]stamo|remunerad|\\bfed\\b|reserva federal|eeuu|estados ",
        "unidos|objetivo|banca|inversi|crec")
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    for (k in seq_len(nrow(c1))) {
        x <- c1$literal[k]
        xl <- tolower(x)
        em <- c1$emision[k]
        # solo el porcentaje que sigue a la palabra del tipo o de su cambio
        pc <- regmatches(xl, gregexpr(paste0("(?:tipos?|facilidad de dep[óo]",
            "sito|precio (?:oficial )?del dinero|sube|mantiene|situ\\w+|queda",
            "\\w*)[^.]{0,60}?", .MK_NUM, "\\s*(?:%|por ciento)"), xl,
            perl = TRUE))[[1]]
        pc <- sub("^.*?(\\d[\\d.,]*\\s*(?:%|por ciento))$", "\\1", pc,
            perl = TRUE)
        anios <- unlist(regmatches(xl, gregexpr("\\b(19|20)\\d\\d\\b", xl)))
        if (!length(pc) || any(anios != substr(em, 1, 4)) ||
                grepl(.MK_FUT, xl, perl = TRUE) ||
                grepl(fuera, xl, perl = TRUE) ||
                !grepl("subid|sube|subi[óo]|baj|recort|situ|queda|mantien|est[áa]",
                    xl, perl = TRUE)) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next
        }
        cif <- sub("\\s*(%|por ciento).*$", "", pc)
        v <- .mk_num(cif)
        f7 <- as.character(as.Date(em) + 7)
        n0 <- vapply(s, function(z) .bce_vigente(z$x, em), 0)
        n7 <- vapply(s, function(z) .bce_vigente(z$x, f7), 0)
        niveles <- c(n0, n7)
        d <- s$dfr$x
        cambio <- abs(diff(utils::tail(unname(d), 2)))
        ok <- vapply(seq_along(v), function(i) {
            dec <- nchar(sub("^[^,]*,?", "", cif[i]))
            tol <- if (dec >= 2) 0.0105 else if (dec == 1) 0.055 else 0.5
            any(abs(v[i] - c(niveles, cambio)) <= tol, na.rm = TRUE)
        }, TRUE)
        if (!all(ok)) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next
        }
        cuadra <- c(n0, n7)[which.min(abs(c(n0, n7) - v[length(v)]))]
        ult <- if (is.finite(cuadra)) cuadra else n0[["dfr"]]
        pt <- .bce_anual(d)
        .mk_contrastar(con, c1$id[k], "coincide", s$dfr$doc,
            sprintf(paste0("Dice %s %% (tipos de interés del BCE). BCE, tipos ",
                "oficiales en vigor el %s: facilidad de depósito %s %%, ",
                "operaciones principales %s %%, facilidad marginal %s %%; en ",
                "vigor el %s (con la decisión ya anunciada): %s %%, %s %% y ",
                "%s %%. Último cambio: %s puntos. Tolerancia ±0,0105 con dos ",
                "decimales, ±0,055 con uno."), paste(cif, collapse = " / "),
                em, .mk_es(n0[["dfr"]]), .mk_es(n0[["mro"]]),
                .mk_es(n0[["mlf"]]), f7, .mk_es(n7[["dfr"]]),
                .mk_es(n7[["mro"]]), .mk_es(n7[["mlf"]]), .mk_es(cambio)),
            autor = autor,
            cifras = list(list(cifra_dicha = pc[length(pc)],
                valor_dicho = v[length(v)], unidad = "%",
                magnitud = "tipo de interés oficial del BCE",
                periodo_dicho = em, serie = "bce_tipos",
                medida = "BCE, tipos oficiales (facilidad de depósito)",
                periodo = em, valor_oficial = ult, valor_inicio = pt[[1]],
                valor_fin = utils::tail(pt, 1)[[1]],
                tendencia = cifra_tendencia(pt, 2), veredicto = "coincide",
                seguridad = "alta",
                porque = paste0("Tipo ya expresado en %: el relativo es el ",
                    "propio tipo (sin euros que deflactar). Tendencia ",
                    "2007-hoy al cierre de cada año; 2008 y 2020 son ",
                    "rupturas de ciclo."))))
        n[["coincide"]] <- n[["coincide"]] + 1L
    }
    message(sprintf(paste0("Tipos del BCE: %d frases · %d coinciden · %d sin ",
        "regla"), nrow(c1), n[["coincide"]], n[["sin_regla"]]))
    invisible(n)
}

# ---------------------------- DEFUNCIONES (INE) -----------------------------
.ine_defunciones_serie <- function(con) {
    # 29 MB y anual: se reutiliza la copia archivada de los últimos 30 días
    rec <- DBI::dbGetQuery(con, paste0("SELECT d.id, f.ruta_archivo FROM ",
        "acervo_documento d JOIN fuente f ON f.id = d.fuente_id WHERE ",
        "d.titulo LIKE 'INE: defunciones según la causa de muerte%' AND ",
        "d.creado_en >= datetime('now', '-30 days') ORDER BY d.creado_en ",
        "DESC LIMIT 5"))
    rec <- rec[!is.na(rec$ruta_archivo) & file.exists(rec$ruta_archivo) &
        file.size(rec$ruta_archivo) > 0, ]
    d <- if (nrow(rec)) rec$id[1] else .of_doc(con, "INE",
        "https://www.ine.es/jaxiT3/files/t/es/csv_bdsc/7947.csv",
        paste0("INE: defunciones según la causa de muerte (tabla 7947; ",
            "suicidios y accidentes de tráfico, total, todas las edades)"),
        "Defunciones por causa (INE)", "csv",
        "https://www.ine.es/jaxiT3/Tabla.htm?t=7947")
    l <- readLines(.of_ruta(con, d), encoding = "UTF-8", warn = FALSE)
    causas <- c("Todas las causas", "Accidentes de tr.fico",
        "Suicidio y lesiones autoinfligidas")
    l <- l[grepl(paste0("(", paste(causas, collapse = "|"),
        ");Total;Todas las edades"), l)]
    p <- strsplit(l, ";", fixed = TRUE)
    t <- data.frame(causa = vapply(p, `[`, "", 1), anio = as.integer(
        vapply(p, `[`, "", 4)), n = as.numeric(gsub("\\.", "",
        vapply(p, `[`, "", 5))), stringsAsFactors = FALSE)
    g <- function(re) {
        z <- t[grepl(re, t$causa), ]
        stats::setNames(z$n, z$anio)[order(z$anio)]
    }
    list(doc = d, suicidios = g("Suicidio"), trafico = g("tr.fico"),
        todas = g("Todas"))
}

#' Contrastar «el doble de suicidios que de accidentes de tráfico» con el INE
#'
#' Cociente entre las defunciones por suicidio y por accidente de tráfico
#' (INE, Estadística de defunciones según la causa de muerte, todas las
#' edades, total) en los diez últimos años publicados. «Doble», «triple» o «N
#' veces» (rango si se dicen dos): coincide si todos los años caen en el rango
#' con un margen del 10 %. Solo «coincide» o, con una sola cifra y todos los
#' años fuera del margen, «no coincide». La cuenta es la del INE por causa de
#' muerte, no la de la DGT a 24 horas o 30 días.
#' @export
contraste_defunciones <- function(con, autor = "regla:ine-defunciones-v1") {
    .mk_reset(con, autor)
    c1 <- .mk_cand(con, "suicid")
    c1 <- c1[grepl("tr[áa]fico", c1$literal, ignore.case = TRUE), ]
    if (!nrow(c1)) return(invisible(NULL))
    s <- .ine_defunciones_serie(con)
    y <- utils::tail(intersect(names(s$suicidios), names(s$trafico)), 10)
    r <- s$suicidios[y] / s$trafico[y]
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    for (k in seq_len(nrow(c1))) {
        xl <- tolower(c1$literal[k])
        m <- c(doble = 2, triple = 3, `cu[áa]druple` = 4)
        k_ <- unlist(lapply(names(m), function(p)
            if (grepl(paste0("\\b", p, "\\b"), xl, perl = TRUE)) m[[p]]))
        nv <- regmatches(xl, regexpr("\\b(dos|tres|cuatro|\\d+) veces\\b", xl,
            perl = TRUE))
        if (length(nv)) {
            w <- sub(" veces", "", nv)
            k_ <- c(k_, if (grepl("^\\d+$", w)) as.numeric(w) else
                c(dos = 2, tres = 3, cuatro = 4)[[w]])
        }
        k_ <- sort(k_[is.finite(k_)])
        if (!length(k_) || grepl(.MK_FUT, xl, perl = TRUE)) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next
        }
        lo <- min(k_) * 0.9
        hi <- max(k_) * 1.1
        dentro <- r >= lo & r <= hi
        estado <- if (all(dentro)) "coincide" else if (length(k_) == 1 &&
                !any(dentro)) "no_coincide" else NA_character_
        if (is.na(estado)) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next
        }
        ult <- utils::tail(y, 1)
        ps <- s$suicidios[y]
        .mk_contrastar(con, c1$id[k], estado, s$doc,
            sprintf(paste0("Dice %s veces más suicidios que accidentes de ",
                "tráfico. INE (defunciones según la causa de muerte, tabla ",
                "7947): cociente suicidios/tráfico de %s a %s entre %s y %s ",
                "(%s en %s: %s suicidios y %s muertes de tráfico). Margen del ",
                "10 %%. La cuenta del INE por causa de muerte no es la de la ",
                "DGT."), paste(k_, collapse = " o casi "),
                .mk_es(min(r), 1), .mk_es(max(r), 1), y[1], ult,
                .mk_es(r[[ult]], 2), ult,
                format(s$suicidios[[ult]], big.mark = ".", decimal.mark = ","),
                format(s$trafico[[ult]], big.mark = ".", decimal.mark = ",")),
            autor = autor,
            cifras = list(list(cifra_dicha = paste(k_, collapse = "–"),
                valor_dicho = max(k_), unidad = "veces",
                magnitud = "suicidios frente a muertes por accidente de tráfico",
                periodo_dicho = "años recientes", serie = "ine_defunciones",
                medida = "INE, defunciones por causa (cociente)",
                periodo = paste0(y[1], "-", ult), valor_oficial = r[[ult]],
                valor_inicio = r[[1]], valor_fin = r[[ult]],
                tendencia = cifra_tendencia(r, 2), veredicto = estado,
                seguridad = "media",
                porque = paste0("Cociente ya relativo (suicidios por muerte de ",
                    "tráfico); tendencia de los diez últimos años publicados, ",
                    "sin cortes de 2008 en el tramo (2020 está dentro)."))))
        n[[estado]] <- n[[estado]] + 1L
    }
    message(sprintf(paste0("Defunciones (INE): %d frases · %d coinciden · %d no ",
        "coinciden · %d sin regla"), nrow(c1), n[["coincide"]],
        n[["no_coincide"]], n[["sin_regla"]]))
    invisible(n)
}
