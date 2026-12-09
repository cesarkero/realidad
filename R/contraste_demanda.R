# =============================================================================
# contraste_demanda.R — conectores de series oficiales (notas/plan_cifras.md)
#
# Alquiler (INE IPVA), coste laboral (INE ETCL), demografía (INE IDB:
# esperanza de vida, natalidad), generación eléctrica (REE) y resultados de
# generales
# (Infoelectoral), más la tabla alias→serie, la detección «según el INE…» y el
# contexto vecino. Reglas fijas y públicas, sin modelo ni API de Anthropic.
#
# Cautela común: solo se escribe «coincide». Un «no coincide» se cuenta y se
# guarda en el registro de la pasada (.CD$log) pero no se escribe. Tolerancia:
#   porcentajes y variaciones: ±0,1 puntos con decimales, ±0,5 si va entero (×2
#   con aproximativo)
#   magnitudes: ±1 % si es cifra exacta, ±5 % si es redonda, ±10 % con
#   «casi/unos/cerca de»
#   «más de / menos de / por encima de»: desigualdad, sin margen
# Mira las `pendiente` y las que el triaje dejó en `no_comprobable`
# (regla:triaje-v1):
# si una regla las resuelve pasan a `coincide`.
# Modo seco: options(realidad.cd_seco = TRUE) no escribe nada y deja el registro
# en .CD$log.
# =============================================================================

.CD <- new.env()
.CD$log <- NULL

.cd_w <- function(con, id, estado, doc, nota, autor, regla, literal = NA,
        ctx = FALSE, cifras = NULL) {
    if (!is.null(.CD$tol_txt)) { nota <- paste(nota, .CD$tol_txt)
        .CD$tol_txt <- NULL }
    .CD$log <- rbind(.CD$log,
        data.frame(regla = regla, id = id, estado = estado, literal = literal,
            nota = nota, ctx = ctx,
            doc = if (is.null(doc)) NA_character_ else as.character(doc),
            stringsAsFactors = FALSE))
    if (estado != "coincide" ||
            isTRUE(getOption("realidad.cd_seco",
                FALSE))) return(invisible(FALSE))
    afirmacion_contrastar(con, id, estado, doc, nota, autor = autor,
        cifras = cifras)
    invisible(TRUE)
}

.CD_CIUDAD <- paste0("barcelona|madrid|valencia|sevilla|bilbao|palma|",
    "m[áa]laga|zaragoza|granada|c[áa]diz|alicante|tarragona|girona|lleida|",
    "mallorca|ibiza|pamplona|vitoria|san sebasti|donosti|santander|gij[óo]n|",
    "oviedo|vigo|coru[ñn]a|barrio|municipio|provincia|distrito|zonas? ",
    "tensionadas?|pueblo|ciudad|capital|tur[íi]stic|temporada|habitaci[óo]n|",
    "habitaciones|vacacional")
.CD_NEG <- paste0("baj|descen|cae\\b|ca[íi]d|caen|reduc|desplom|disminu|",
    "retroced|recort|abarat|hundi")
.CD_POS <- paste0("sub[ií]|suben|subid|aument|crec|increment|encarec|",
    "disparad|dispara|repunt|alz|avanz")

.cd_num <- function(z) as.numeric(sub(",", ".",
    gsub("\\.(?=\\d{3})", "", z, perl = TRUE)))
.cd_es <- function(x, d = 2) format(round(x, d), decimal.mark = ",",
    big.mark = ".", nsmall = d)

# Porcentajes dichos: vector con valor, cadena, relación y si lleva aproximativo
.cd_pcts <- function(xl) {
    m <- gregexpr(
        "(\\d{1,3}(?:\\.\\d{3})*(?:,\\d+)?|\\d+(?:,\\d+)?)\\s*(?:%|por ciento)",
        xl, perl = TRUE)[[1]]
    if (m[1] == -1) return(NULL)
    L <- attr(m, "match.length")
    lapply(seq_along(m), function(i) {
        s <- substr(xl, m[i], m[i] + L[i] - 1)
        cif <- sub("\\s*(%|por ciento)$", "", s)
        pre <- substr(xl, max(1, m[i] - 30), m[i] - 1)
        list(cif = cif, v = .cd_num(cif), dec = grepl(",", cif),
            rel = if (
                    grepl(
                        paste0("m[áa]s de|por encima|superior|supera|por ",
                            "arriba|sobre el"),
                        pre)) ">" else if (
                                grepl(
                                    paste0("menos de|por debajo|inferior|por ",
                                        "abajo|bajo el"), pre)) "<" else "=",
            aprox = grepl(.mk_aprox, pre))
    })
}
# Años: explícitos (hasta el de la emisión) o «el año pasado»
.cd_anios <- function(xl, em) {
    ye <- as.integer(format(as.Date(em), "%Y"))
    y <- as.integer(regmatches(xl,
        gregexpr("(?<![\\d.,])(?:19|20)\\d\\d(?!\\d|[.,]\\d)", xl,
            perl = TRUE))[[1]])
    y <- unique(y[y <= ye])
    if (grepl("el a[ñn]o pasado|el pasado a[ñn]o|el a[ñn]o anterior",
        xl)) y <- unique(c(y, ye - 1L))
    y
}
# puntos: tolerancia en puntos para CUOTAS de un todo («el margen del 5 % se
# lee en puntos»: 60 % frente a 56 % coincide); el resto de porcentajes
# conserva ±0,5 (±0,1 con decimales)
# cuota = TRUE: tolerancia_cuota() (≥ 20 %: ±5 puntos; < 20 %: ±5 % relativo);
# deja el texto en .CD$tol_txt
# obs: valores admitidos de la serie
.cd_ok_pct <- function(p, obs, mult = 1, puntos = NULL, cuota = FALSE) {
    if (cuota && identical(p$rel, "=")) {
        r <- lapply(obs, function(o) tolerancia_cuota(p$v, o, isTRUE(p$aprox)))
        k <- which(vapply(r, function(z) z$ok, NA))
        k <- if (length(k)) k[1] else 1L
        .CD$tol_txt <- r[[k]]$texto
        .CD$tol_dif <- r[[k]]$dif_puntos
        return(r[[k]]$ok)
    }
    tol <- if (!is.null(puntos)) puntos else (if (p$dec) 0.1 else 0.5) *
        (if (p$aprox) 2 else 1) * mult
    any(switch(p$rel, ">" = obs > p$v, "<" = obs < p$v, abs(obs - p$v) <= tol +
        1e-9))
}
# tolerancia absoluta de una magnitud (criterio común)
.cd_tol_rel <- function(v, cif, aprox) {
    redonda <- !grepl(",", cif) && v >= 100 && v %% 50 == 0
    max(v * tolerancia_rel(v, if (aprox) "casi" else ""),
        if (grepl(",", cif)) 0.05 else 0.5)
}
.cd_fut <- function(xl) grepl(.MK_FUT, xl, perl = TRUE)

# Frase vecina de la transcripción (±k segmentos), para cuando la frase no
# nombra el tema
.cd_contexto <- function(con, ids, k = 2L) {
    a <- DBI::dbGetQuery(con,
        sprintf("SELECT id, origen_id FROM afirmacion WHERE id IN (%s)",
            .lista_sql(ids)))
    out <- stats::setNames(rep("", length(ids)), ids)
    for (i in seq_len(nrow(a))) {
        m <- regmatches(a$origen_id[i],
            regexec("^(tra_[0-9a-f]+)#(\\d+)-(\\d+)$", a$origen_id[i]))[[1]]
        if (length(m) != 4) next
        n1 <- as.integer(m[3])
        n2 <- as.integer(m[4])
        r <- DBI::dbGetQuery(con,
            paste0("SELECT n, texto FROM transcripcion_segmento WHERE ",
                "transcripcion_id = ? AND n BETWEEN ? AND ? AND (n < ? OR n > ",
                "?) AND excluido IS NULL ORDER BY n"),
            params = list(m[2], n1 - k, n2 + k, n1, n2))
        out[a$id[i]] <- paste(r$texto, collapse = " ")
    }
    out
}

# Candidatas: pendientes y las que dejó el triaje, con fecha de emisión. Se
# queda con las que dicen un porcentaje/cifra
# y, o bien nombran el tema (`tema`), o bien lo nombra la frase vecina (solo si
# `ctx`).
.cd_cand <- function(con, tema, cifra = "\\d", ctx = TRUE, max_ctx = 4000L) {
    a <- .mk_cand(con, cifra)
    a <- a[nchar(a$literal) <= 400, ]
    propio <- grepl(tema, a$literal, ignore.case = TRUE, perl = TRUE)
    a$ctx <- ""
    a$via_ctx <- FALSE
    if (ctx) {
        i <- which(!propio & !grepl(.MK_FUT, tolower(a$literal), perl = TRUE))
        if (length(i) > max_ctx) i <- i[seq_len(max_ctx)]
        cx <- .cd_contexto(con, a$id[i])
        ok <- grepl(tema, cx, ignore.case = TRUE, perl = TRUE)
        a$ctx[i[ok]] <- cx[ok]
        a$via_ctx[i[ok]] <- TRUE
        propio[i[ok]] <- TRUE
    }
    a[propio, ]
}

.cd_ine <- function(con, t, nult, titulo, serie) {
    u <- sprintf(
        "https://servicios.ine.es/wstempus/js/ES/DATOS_TABLA/%s?nult=%d", t,
        nult)
    d <- .of_doc(con, "INE", u, titulo, serie, "json",
        paste0("https://www.ine.es/jaxiT3/Tabla.htm?t=", t))
    j <- jsonlite::fromJSON(.of_ruta(con, d), simplifyVector = FALSE)
    s <- lapply(j,
        function(z) data.frame(anyo = vapply(z$Data, function(x) x$Anyo, 0),
            per = vapply(z$Data, function(x) x$FK_Periodo, 0),
            valor = vapply(z$Data,
                function(x) if (is.null(x$Valor)) NA_real_ else x$Valor, 0)))
    names(s) <- vapply(j, function(z) z$COD, "")
    list(doc = d, s = s,
        nombre = stats::setNames(vapply(j, function(z) z$Nombre, ""), names(s)))
}

# ------------------------------ ALQUILER (INE IPVA)
# ---------------------------------
#' Contrastar la variación anual de los alquileres con el IPVA del INE
#'
#' «Los alquileres han subido un X % en 2024»: variación anual del Índice de
#' Precios de
#' Vivienda en Alquiler, total nacional (tabla 59056, serie IPVA5016, anual). La
#' frase
#' debe hablar del alquiler en España (sin ciudad, barrio ni CCAA), dar un solo
#' porcentaje con su signo (subida o bajada) y un año ya publicado.
#' Solo escribe «coincide». Autor `regla:ine-ipva-v1`.
#' @export
contraste_alquiler <- function(con, autor = "regla:ine-ipva-v1") {
    s <- .cd_ine(con, 59056, 15,
        paste0("INE, IPVA: índices nacionales y por comunidades autónomas ",
            "(tabla 59056)"), "Alquiler (INE IPVA)")
    v <- s$s[["IPVA5016"]]
    .cd_reset(con, autor)
    c1 <- .cd_cand(con, "alquiler")
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L, ctx = 0L)
    motivos <- list()
    # año heredado de una frase vecina (R/contraste_contexto.R). No se usa el
    # de la emisión: demasiado flojo para una serie anual. Esta regla solo
    # escribe «coincide», así que un año mal heredado no publica nada falso.
    CTXA <- tryCatch({
        z <- DBI::dbGetQuery(con, paste0(
            "SELECT afirmacion_id, periodo FROM afirmacion_resolucion ",
            "WHERE periodo_origen = 'vecina' AND periodo GLOB ",
            "'[12][0-9][0-9][0-9]'"))
        stats::setNames(as.integer(z$periodo), z$afirmacion_id)
    }, error = function(e) integer(0))
    for (k in seq_len(nrow(c1))) {
        x <- c1$literal[k]
        xl <- tolower(x)
        em <- c1$emision[k]
        tx <- if (c1$via_ctx[k]) paste(xl, tolower(c1$ctx[k])) else xl
        sr <- function() n[["sin_regla"]] <<- n[["sin_regla"]] + 1L
        p <- .cd_pcts(xl)
        y <- .cd_anios(xl, em)
        if (!length(y)) y <- .cd_anios(tx, em)
        y_ctx <- FALSE
        if (!length(y) && !is.na(CTXA[c1$id[k]])) {
            y <- unname(CTXA[c1$id[k]]); y_ctx <- TRUE
        }
        otro <- paste0("salari|sueldo|inflaci|ipc\\b|hipotec|compra|",
            "precio del (m|metro)|euros|desde (el )?(19|20)\\d\\d|",
            "desde que|acumulad|en los [úu]ltimos|en (dos|tres|",
            "cuatro|cinco|seis|siete|\\d+) a[ñn]os|durante ",
            "a[ñn]os|legislatura")
        neg <- grepl(.CD_NEG, xl, perl = TRUE)
        pos <- grepl(.CD_POS, xl, perl = TRUE)
        obs <- v$valor[v$anyo == y[1]]
        m <- guardas_motivo(list(
            "sin porcentaje" = function() length(p) == 0,
            "varios porcentajes" = function() length(p) > 1,
            "sin un año claro" = function() length(y) != 1,
            "previsión o futuro" = function() .cd_fut(xl),
            "una ciudad o barrio, no España" = function()
                grepl(.CD_CIUDAD, tx, perl = TRUE),
            "otro país" = function() grepl(.MACRO_OTRO, tx, perl = TRUE),
            "no habla de alquiler" = function() !grepl("alquiler", tx),
            # qué magnitud dice la frase, según el catálogo de series de
            # vivienda (R/vivienda_magnitud.R): el IPVA mide la renta del
            # alquiler, así que una frase de oferta, de tasación o de
            # compraventas no se compara con él (2026-12-08)
            "no es la magnitud que mide el IPVA" = function() {
                mg <- vivienda_magnitud(tx)
                length(mg) &&
                    (any(c("oferta", "tasacion", "transaccion",
                        "hipoteca") %in% mg) ||
                        !any(c("alquiler", "precio") %in% mg))
            },
            "habla de otra cosa (salarios, IPC, compra…)" = function()
                grepl(otro, xl, perl = TRUE),
            "no se sabe si sube o baja" = function() neg == pos,
            "el INE no publica ese año" = function()
                !length(obs) || is.na(obs)))
        if (!is.na(m)) {
            motivos[[c1$id[k]]] <- m
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next
        }
        p1 <- p[[1]]
        pv <- p1
        pv$v <- if (neg) -p1$v else p1$v
        ok <- .cd_ok_pct(pv, obs)
        nota <- sprintf(
            paste0("Dice %s %% (%s) de alquiler en %d. INE, IPVA nacional, ",
                "variación anual: %s %%. Tolerancia ±%s puntos.%s"),
            p1$cif, if (neg) "bajada" else "subida", y[1], .cd_es(obs, 1),
            if (p1$dec) "0,1" else "0,5",
            paste0(if (c1$via_ctx[k]) " Tema tomado de la frase vecina."
                else "", if (y_ctx)
                " Año tomado del contexto; la frase no lo dice." else ""))
        r <- .cd_w(con, c1$id[k], if (ok) "coincide" else "no_coincide", s$doc,
            nota, autor, "ine-ipva", x, c1$via_ctx[k])
        n[[if (
                ok) "coincide" else "no_coincide"]] <- n[[if (
                        ok) "coincide" else "no_coincide"]] + 1L
        if (ok && c1$via_ctx[k]) n[["ctx"]] <- n[["ctx"]] + 1L
    }
    message(
        sprintf(
            paste0("Alquiler (INE IPVA): %d frases · %d coinciden (%d por ",
                "contexto) · %d no coinciden (no escritas) · %d sin regla"),
            nrow(c1), n[["coincide"]], n[["ctx"]], n[["no_coincide"]],
            n[["sin_regla"]]))
    if (length(motivos))
        tryCatch(contraste_descarte_escribir(con, autor, names(motivos),
            unlist(motivos)), error = function(e)
            message("Descartes de alquiler: ", conditionMessage(e)))
    invisible(n)
}

# ------------------------------ COSTE LABORAL (INE ETCL)
# -----------------------------
#' Contrastar el coste laboral y salarial con la ETCL del INE
#'
#' «El coste laboral es de N euros al mes» / «coste salarial por trabajador»
#' contra la
#' Encuesta Trimestral de Coste Laboral (tabla 6030: ETCL68 coste laboral total,
#' ETCL67
#' coste salarial total, euros por trabajador y mes, total nacional). Vale
#' cualquiera de
#' los 8 últimos trimestres publicados al emitirse. Una cifra, con «coste
#' laboral/salarial»
#' y unidad mensual (o «por trabajador»). Tolerancia: criterio común (1 %, 5 %
#' redonda, 10 % con
#' aproximativo). Solo escribe «coincide». Autor `regla:ine-etcl-v2`.
#' @export
contraste_costelaboral <- function(con, autor = "regla:ine-etcl-v2") {
    s <- .cd_ine(con, 6030, 12,
        "INE, ETCL: coste laboral por trabajador y sectores (tabla 6030)",
        "Coste laboral (INE ETCL)")
    .cd_reset(con, autor)
    c1 <- .cd_cand(con,
        "coste (laboral|salarial)|costes (laborales|salariales)", cifra = "\\d",
        ctx = FALSE)
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    for (k in seq_len(nrow(c1))) {
        x <- c1$literal[k]
        xl <- tolower(x)
        em <- c1$emision[k]
        sr <- function() n[["sin_regla"]] <<- n[["sin_regla"]] + 1L
        mm <- regmatches(xl,
            gregexpr("(\\d{1,3}(?:\\.\\d{3})+|\\d+(?:,\\d+)?)\\s*(?:euros|€)",
                xl, perl = TRUE))[[1]]
        if (length(mm) != 1 || .cd_fut(xl) ||
                grepl(.MACRO_OTRO, xl, perl = TRUE) &&
                !grepl("espa[ñn]a|nacional", xl) ||
                !grepl("al mes|mensual|por trabajador|por empleado|cada mes",
                    xl) || grepl("hora|a[ñn]o|anual|despido|indemniz", xl)) {
            sr()
            next }
        cif <- sub("\\s*(euros|€)$", "", mm)
        v <- .cd_num(cif)
        ap <- grepl(.mk_aprox, xl)
        sal <- grepl("coste salarial|costes salariales|sueldo", xl)
        lab <- grepl("coste laboral|costes laborales", xl)
        cods <- c(if (lab || !sal) "ETCL68", if (sal) "ETCL67")
        ye <- as.Date(em)
        q <- function(a,
                # fecha aproximada de publicación
                p) as.Date(sprintf("%d-%02d-01", a, (p - 19L) * 3L + 1L)) + 95
        tol <- .cd_tol_rel(v, cif, ap)
        rel <- if (grepl("m[áa]s de|por encima|supera|superior",
            xl)) ">" else if (grepl("menos de|por debajo|inferior",
                xl)) "<" else "="
        hit <- NULL
        for (cd in cods) {
            d <- s$s[[cd]]
            d <- d[d$per %in% 19:22 & !is.na(d$valor), ]
            d <- d[q(d$anyo, d$per) <= ye & q(d$anyo, d$per) > ye - 800, ]
            for (i in seq_len(nrow(d))) if (switch(rel, ">" = d$valor[i] > v,
                "<" = d$valor[i] < v, abs(d$valor[i] - v) <= tol + 1e-9)) {
                hit <- list(cd = cd, a = d$anyo[i], t = d$per[i] - 18L,
                    o = d$valor[i])
                break }
            if (!is.null(hit)) break
        }
        if (is.null(hit)) {
            .cd_w(con, c1$id[k], "no_coincide", s$doc,
                "ninguno de los 8 últimos trimestres", autor, "ine-etcl", x)
            n[["no_coincide"]] <- n[["no_coincide"]] + 1L
            next }
        nota <- sprintf(
            paste0("Dice %s euros al mes de %s. INE, ETCL (%s, total ",
                "nacional): %s euros por trabajador y mes en %dT%d. ",
                "Tolerancia ±%s euros (criterio común)."),
            cif, if (hit$cd == "ETCL68") "coste laboral" else "coste salarial",
            hit$cd, .cd_es(hit$o, 2), hit$a, hit$t, .cd_es(tol, 2))
        .cd_w(con, c1$id[k], "coincide", s$doc, nota, autor, "ine-etcl", x)
        n[["coincide"]] <- n[["coincide"]] + 1L
    }
    message(
        sprintf(
            paste0("Coste laboral (INE ETCL): %d frases · %d coinciden · %d ",
                "no coinciden (no escritas) · %d sin regla"), nrow(c1),
            n[["coincide"]], n[["no_coincide"]], n[["sin_regla"]]))
    invisible(n)
}

# ------------------------------ DEMOGRAFÍA (INE IDB)
# ---------------------------------
#' Contrastar la esperanza de vida y la natalidad con los Indicadores
#' Demográficos Básicos
#'
#' «La esperanza de vida en España es de 83,8 años» (tabla 48882: ambos sexos,
#' varones,
#' mujeres; IDB53772/3/4; anual) y «la tasa de natalidad es de 6,3 por mil»
#' (tabla 1381, tasa bruta).
#' Se compara con el último año publicado y el anterior. Una cifra, España, sin
#' región
#' ni mundo. Años: ±0,1 con decimales, ±0,5 entero (criterio común). Solo
#' «coincide».
#' Autor `regla:ine-idb-v1`.
#' @export
contraste_demografia <- function(con, autor = "regla:ine-idb-v1") {
    ev <- .cd_ine(con, 48882, 3,
        "INE, IDB: esperanza de vida al nacimiento según sexo (tabla 48882)",
        "Demografía (INE IDB)")
    tn <- .cd_ine(con, 1381, 3,
        "INE, IDB: tasa bruta de natalidad (tabla 1381)",
        "Demografía (INE IDB)")
    .cd_reset(con, autor)
    c1 <- .cd_cand(con, "esperanza de vida|natalidad", cifra = "\\d",
        ctx = FALSE)
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    for (k in seq_len(nrow(c1))) {
        x <- c1$literal[k]
        xl <- tolower(x)
        sr <- function() n[["sin_regla"]] <<- n[["sin_regla"]] + 1L
        if (.cd_fut(xl) || !grepl("espa[ñn]|nuestro pa[íi]s|espa[ñn]ol", xl) ||
                grepl(.MACRO_OTRO, xl, perl = TRUE) &&
                !grepl("espa[ñn]a", xl) ||
                grepl(
                    paste0("mundo|mundial|edad media|edad media|buena salud|",
                        "sin discapacidad|inferior a|cercana a|casi"), xl)) {
            sr()
            next }
        if (grepl("esperanza de vida", xl)) {
            mm <- regmatches(xl,
                gregexpr("(\\d{2}(?:,\\d+)?)\\s*a[ñn]os", xl, perl = TRUE))[[1]]
            if (length(mm) != 1) { sr()
                next }
            cif <- sub("\\s*a[ñn]os$", "", mm)
            v <- .cd_num(cif)
            p <- list(v = v, dec = grepl(",", cif), rel = "=",
                aprox = grepl(.mk_aprox, xl))
            cod <- if (grepl("mujeres|ellas",
                xl)) "IDB53774" else if (grepl("hombres|varones",
                    xl)) "IDB53773" else "IDB53772"
            d <- ev$s[[cod]]
            d <- d[order(-d$anyo), ][1:2, ]
            ok <- .cd_ok_pct(p, d$valor)
            doc <- ev$doc
            nota <- sprintf(
                paste0("Dice %s años de esperanza de vida%s. INE, IDB (tabla ",
                    "48882): %s años en %d y %s en %d. Tolerancia ±%s años."),
                cif,
                if (cod == "IDB53774") " (mujeres)" else if (cod ==
                        "IDB53773") " (hombres)" else "", .cd_es(d$valor[1], 2),
                d$anyo[1], .cd_es(d$valor[2], 2), d$anyo[2],
                if (p$dec) "0,1" else "0,5")
        } else {
            mm <- regmatches(xl,
                gregexpr(
                    paste0(
                        "(\\d{1,2}(?:,\\d+)?)\\s*(?:nacimientos\\s+)?por\\s+(?",
                        ":cada\\s+)?(?:mil|",
                        "1\\.?000)"), xl, perl = TRUE))[[1]]
            if (length(mm) != 1) { sr()
                next }
            cif <- sub("\\s*(nacimientos\\s+)?por.*$", "", mm)
            p <- list(v = .cd_num(cif), dec = grepl(",", cif), rel = "=",
                aprox = grepl(.mk_aprox, xl))
            d <- tn$s[[grep("Total Nacional", tn$nombre)[1]]]
            if (is.null(d)) { sr()
                next }
            d <- d[order(-d$anyo), ][1:2, ]
            ok <- .cd_ok_pct(p, d$valor)
            doc <- tn$doc
            nota <- sprintf(
                paste0("Dice %s nacimientos por mil habitantes. INE, IDB ",
                    "(tabla 1381, tasa bruta): %s en %d y %s en %d."), cif,
                .cd_es(d$valor[1], 2), d$anyo[1], .cd_es(d$valor[2], 2),
                d$anyo[2])
        }
        .cd_w(con, c1$id[k], if (ok) "coincide" else "no_coincide", doc, nota,
            autor, "ine-idb", x)
        n[[if (
                ok) "coincide" else "no_coincide"]] <- n[[if (
                        ok) "coincide" else "no_coincide"]] + 1L
    }
    message(
        sprintf(
            paste0("Demografía (INE IDB): %d frases · %d coinciden · %d no ",
                "coinciden (no escritas) · %d sin regla"), nrow(c1),
            n[["coincide"]], n[["no_coincide"]], n[["sin_regla"]]))
    invisible(n)
}

# ------------------------------ GENERACIÓN ELÉCTRICA (REE)
# ---------------------------
.cd_ree_gen <- function(con) {
    out <- list()
    doc <- NA
    for (r in list(c("2021-01-01", "2022-12-31"), c("2023-01-01", "2023-12-31"),
        c("2024-01-01", "2025-12-31"),
        c("2026-01-01", format(Sys.Date(), "%Y-12-31")))) {
        u <- sprintf(
            paste0("https://apidatos.ree.es/es/datos/generacion/estructura-gen",
                    "eracion?start_date=%sT00:00&end_date=%sT23:59&time_trunc=",
                    "month"), r[1], r[2])
        d <- tryCatch(.of_doc(con, "Red Eléctrica de España", u,
            sprintf("REE: estructura de la generación, mensual %s a %s", r[1],
                r[2]), "Generación eléctrica (REE)", "json",
            "https://www.ree.es/es/datos/generacion/estructura-generacion"),
            error = function(e) NA)
        if (is.na(d)) next
        j <- tryCatch(jsonlite::fromJSON(.of_ruta(con, d),
            simplifyVector = FALSE), error = function(e) NULL)
        if (is.null(j$included)) next
        doc <- d
        for (cc in j$included) {
            a <- cc$attributes
            for (v in a$values) out[[length(out) +
                1]] <- data.frame(mes = sub("-", "M", substr(v$datetime, 1, 7)),
                    tec = a$title, tipo = if (is.null(a$type)) NA else a$type,
                    mwh = v$value)
        }
    }
    list(doc = doc, d = do.call(rbind, out))
}
#' Contrastar la cuota de renovables (y nuclear, eólica, solar) con REE
#'
#' «Las renovables generaron el 56 % de la electricidad en 2025 / en octubre»:
#' REE, estructura
#' de generación (API de datos), cuota sobre la generación total del mes o del
#' año natural.
#' Una cifra con tecnología (renovables, nuclear, eólica, solar fotovoltaica,
#' ciclo combinado) y
#' periodo (mes cerrado nombrado o año ya terminado). Sin 100 %, objetivos ni
#' previsiones. Solo «coincide». Autor `regla:ree-generacion-v1`.
#' @export
contraste_generacion <- function(con, autor = "regla:ree-generacion-v1") {
    s <- .cd_ree_gen(con)
    .cd_reset(con, autor)
    if (is.null(s$d)) return(invisible(NULL))
    tema <- "renovables?|nuclear|e[óo]lica|fotovoltaica|solar|ciclo combinado"
    c1 <- .cd_cand(con, tema, cifra = "%|por ciento", ctx = TRUE)
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L, ctx = 0L)
    cuota <- function(meses, tec) {
        d <- s$d[s$d$mes %in% meses & s$d$tec != "Generación total", ]
        tot <- s$d[s$d$mes %in% meses & s$d$tec == "Generación total", "mwh"]
        if (length(unique(d$mes)) != length(meses) ||
                !length(tot)) return(NA_real_)
        sel <- if (tec == "ren") d$tipo %in%
            "Renovable" else grepl(tec, d$tec, ignore.case = TRUE)
        sum(d$mwh[sel]) / sum(tot) * 100 }
    for (k in seq_len(nrow(c1))) {
        x <- c1$literal[k]
        xl <- tolower(x)
        em <- c1$emision[k]
        tx <- if (c1$via_ctx[k]) paste(xl, tolower(c1$ctx[k])) else xl
        sr <- function() n[["sin_regla"]] <<- n[["sin_regla"]] + 1L
        p <- .cd_pcts(xl)
        if (length(p) != 1 || p[[1]]$v >= 100 || .cd_fut(xl) ||
                grepl(.MACRO_OTRO, tx, perl = TRUE) &&
                !grepl("espa[ñn]a|nacional|pen[ií]nsula", tx) ||
                grepl(
                    paste0("objetivo|meta\\b|2030|2035|2050|consumo final|",
                        "energ[íi]a primaria|potencia|instalad|capacidad|",
                        "\\bgw\\b|\\bmw\\b|empresa|inversi|ocupad|empleo|",
                        "puestos"), tx, perl = TRUE)) { sr()
            next }
        if (
                !grepl(
                    paste0("electricidad|el[ée]ctric|generaci[óo]n|",
                        "producci[óo]n|mix|demanda"), tx)) { sr()
            next }
        pp <- regexpr("(\\d{1,3}(?:,\\d+)?)\\s*(?:%|por ciento)", xl,
            perl = TRUE)[[1]]
        tl <- c(ren = "renovables?", Nuclear = "nuclear",
            "Eólica" = "e[óo]lica", "Solar fotovoltaica" = "fotovoltaica|solar",
            "Ciclo combinado" = "ciclo combinado")
        dist <- vapply(tl, function(z) { m <- gregexpr(z, xl, perl = TRUE)[[1]]
            if (m[1] == -1) Inf else min(abs(m - pp)) }, 0)
        tec <- if (min(dist) <= 70) names(which.min(dist)) else NA
        if (is.na(tec)) { sr()
            next }
        ye <- as.integer(format(as.Date(em), "%Y"))
        y <- .cd_anios(tx, em)
        mes <- .mk_mes_dicho(tx, "en|durante|de|del|mes de")
        if (identical(mes, NA_character_)) { sr()
            next }
        if (!is.null(mes)) { key <- .mk_mes_ant(em, mes)
            if (is.na(key)) { sr()
                next }
            meses <- key
            etiqueta <- key }
        else if (length(y) == 1 && y < ye) {
            meses <- sprintf("%dM%02d", y, 1:12)
            etiqueta <- as.character(y) } else { sr()
                next }
        o <- cuota(meses, tec)
        if (is.na(o)) { sr()
            next }
        ok <- .cd_ok_pct(p[[1]], o, cuota = TRUE)
        nota <- sprintf(
            paste0("Dice %s %% de %s en %s. REE, estructura de la ",
                "generación: %s %% de la generación total. %s"), p[[1]]$cif,
            if (tec == "ren") "renovables" else tolower(tec), etiqueta,
            .cd_es(o, 1),
            if (c1$via_ctx[k]) " Tema tomado de la frase vecina." else "")
        cif <- list(list(cifra_dicha = paste0(p[[1]]$cif, " %"),
            valor_dicho = p[[1]]$v, unidad = "%",
            magnitud = paste("cuota de",
                if (tec == "ren") "renovables" else tolower(tec),
                "en la generación eléctrica"),
            periodo_dicho = etiqueta, periodo = etiqueta,
            serie = "ree_generacion",
            medida = paste0("REE, estructura de la generación: % sobre la ",
                "generación total"), valor_oficial = round(o, 1),
            veredicto = if (ok) "coincide" else "no_coincide",
            seguridad = "media",
            porque = sprintf("%s: dicho %s %% frente a %s %% oficial. %s",
                if (ok) "Dentro del margen" else "Fuera del margen", p[[1]]$cif,
                .cd_es(o, 1), .CD$tol_txt)))
        .cd_w(con, c1$id[k], if (ok) "coincide" else "no_coincide", s$doc, nota,
            autor, "ree-generacion", x, c1$via_ctx[k], cifras = cif)
        n[[if (
                ok) "coincide" else "no_coincide"]] <- n[[if (
                        ok) "coincide" else "no_coincide"]] + 1L
        if (ok && c1$via_ctx[k]) n[["ctx"]] <- n[["ctx"]] + 1L
    }
    message(
        sprintf(
            paste0("Generación (REE): %d frases · %d coinciden (%d por ",
                "contexto) · %d no coinciden (no escritas) · %d sin regla"),
            nrow(c1), n[["coincide"]], n[["ctx"]], n[["no_coincide"]],
            n[["sin_regla"]]))
    invisible(n)
}

# ------------------------------ ELECTORAL (Infoelectoral, generales)
# -----------------
.cd_electoral <- function(con, dir = "fuentes/INFOELECTORAL/zip") {
    man <- utils::read.csv("fuentes/INFOELECTORAL/manifiesto.csv",
        stringsAsFactors = FALSE)
    man <- man[grepl("^02_\\d{6}_1\\.zip$", man$fichero), ]
    res <- list()
    for (i in seq_len(nrow(man))) {
        anio <- as.integer(substr(man$fichero[i], 4, 7))
        mes <- substr(man$fichero[i], 8, 9)
        td <- tempfile("ie")
        dir.create(td)
        utils::unzip(file.path(dir, man$fichero[i]), exdir = td)
        f <- list.files(td, pattern = "\\.xlsx$", full.names = TRUE)[1]
        if (is.na(f)) next
        x <- as.data.frame(readxl::read_excel(f, col_names = FALSE,
            col_types = "text"))
        h <- unlist(x[4, ])
        b <- x[-(1:4), ]
        s <- function(j) sum(suppressWarnings(as.numeric(b[[j]])), na.rm = TRUE)
        cen <- s(which(h == "Total censo electoral")[1])
        vot <- s(which(h == "Total votantes")[1])
        val <- s(which(h == "Votos válidos")[1])
        part <- which(!is.na(h) & !h %in%
            c("Número de mesas", "Total censo electoral", "Total votantes",
                "Votos válidos", "Votos a candidaturas", "Votos en blanco",
                "Votos nulos") & seq_along(h) > 7)
        pv <- vapply(part, s, 0)
        names(pv) <- toupper(h[part])
        pv <- tapply(pv, names(pv), sum)
        d <- .of_doc_local(con, file.path(dir, man$fichero[i]),
            man$url_wayback[i],
            sprintf(
                paste0("Ministerio del Interior, resultados de las ",
                    "elecciones generales %d-%s (Infoelectoral, copia del ",
                    "Internet Archive)"), anio, mes))
        res[[as.character(anio)]] <- list(doc = d, part = vot / cen * 100,
            pct = pv / val * 100, mes = mes)
        unlink(td, recursive = TRUE)
    }
    res
}
# Registra en el acervo un fichero ya descargado y archivado en fuentes (copia
# al destino que usa acervo_registrar)
.of_doc_local <- function(con, ruta, url, titulo) {
    d <- file.path("fuentes/ACERVO", "Ministerio_del_Interior")
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
    dest <- file.path(d, paste0(digest::digest(url, algo = "md5"), ".zip"))
    if (!file.exists(dest)) file.copy(ruta, dest)
    acervo_registrar(con, "Ministerio del Interior", url, titulo,
        serie = "Resultados electorales (Infoelectoral)", ext = "zip",
        pagina = "https://infoelectoral.interior.gob.es/")
}
#' Contrastar participación y voto de las elecciones generales con Infoelectoral
#'
#' «La participación en las generales de 2023 fue del 70,4 %» y «el PP sacó el
#' 33 % en las
#' generales de 2023»: sumas de los resultados municipales del Ministerio del
#' Interior
#' (zip archivados de Infoelectoral, sin el voto CERA), porcentaje sobre censo
#' (participación)
#' o sobre votos válidos (partido: PP, PSOE, Vox, Sumar, Podemos, Cs). Solo
#' España y generales; excluye las
#' frases de otros países. Tolerancia ±0,5 puntos (sin CERA) con decimales o
#' enteros. Solo «coincide».
#' Autor `regla:infoelectoral-v1`.
#' @export
contraste_electoral <- function(con, autor = "regla:infoelectoral-v1") {
    s <- .cd_electoral(con)
    .cd_reset(con, autor)
    c1 <- .cd_cand(con, "generales|comicios|elecciones", cifra = "%|por ciento",
        ctx = FALSE)
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    pa <- c(pp = "^PP$", psoe = "^PSOE$", vox = "^VOX$", sumar = "SUMAR",
        podemos = "PODEMOS|^UP$|UNIDAS", cs = "^C'?S$|CIUDADANOS")
    for (k in seq_len(nrow(c1))) {
        x <- c1$literal[k]
        xl <- tolower(x)
        sr <- function() n[["sin_regla"]] <<- n[["sin_regla"]] + 1L
        yy <- regmatches(xl,
            regexec(
                paste0("(?:generales|elecciones|",
                    "comicios)\\s+(?:generales\\s+)?(?:de|del|",
                    "en)\\s+(?:(?:abril|noviembre|julio|junio|diciembre|marzo|",
                    "octubre|noviembre)\\s+(?:de\\s+)?)?((?:19|20)\\d\\d)"), xl,
                perl = TRUE))[[1]]
        p <- .cd_pcts(xl)
        if (length(yy) != 2 || length(p) != 1 ||
                grepl(
                    paste0("auton[óo]mic|municipal|europe|andaluz|catal|vasc|",
                        "gallegas|madrile|aut[óo]nom|argentin|franc|ital|alem|",
                        "reino|eeuu|estados unidos|israel|portug|mexic|bras|",
                        "chile|colomb|venezuel|turqu|rusia|presidencial|",
                        "\\bsegunda vuelta|tendr[íi]a|sacar[íi]a|obtendr|",
                        "lograr[íi]a|sondeo|encuesta|bar[óo]metro|estimaci|",
                        "proyecci|por (debajo|encima) de lo|respecto|frente a|",
                        "m[áa]s que|menos que|d[ée]cimas|puntos (m[áa]s|",
                        "menos)|hace un mes"), xl, perl = TRUE) ||
                .cd_fut(xl)) { sr()
            next }
        r <- s[[yy[2]]]
        if (is.null(r)) { sr()
            next }
        quien <- names(pa)[vapply(c("popular|\\bpp\\b", "psoe|socialista",
            "\\bvox\\b", "sumar", "podemos", "ciudadanos|\\bcs\\b"),
            function(z) grepl(z, xl), TRUE)]
        if (grepl("participaci[óo]n|votaron|vot[óo] el|acudi", xl) &&
                !length(quien) &&
                !grepl(
                    paste0("extranjero|cera\\b|ceuta|melilla|provincia|",
                        "pueblo|municipio|ciudad|barrio|j[óo]venes|mayores|",
                        "mujeres|hombres"), xl)) { o <- r$part
            que <- "participación (votantes/censo, sin CERA)" }
        else if (length(quien) == 1 &&
                !grepl(
                    paste0("participaci|ceuta|melilla|provincia|pueblo|",
                        "municipio|ciudad|barrio|extranjero|j[óo]venes|",
                        "mayores|mujeres|hombres|escalo|encuesta|sondeo|",
                        "estimaci"), xl)) { j <- grep(pa[[quien]], names(r$pct))
            if (!length(j)) { sr()
                next }
            o <- sum(r$pct[j])
            que <- paste0("voto a ", toupper(quien), " (sobre votos válidos)") }
        else { sr()
            next }
        # ±0,5 con decimales, ±0,5 entero (sin voto CERA)
        ok <- .cd_ok_pct(p[[1]], o, cuota = TRUE)
        nota <- sprintf(
            paste0("Dice %s %% de %s en las generales de %s. Interior ",
                "(Infoelectoral, suma de municipios, sin CERA): %s %%. ",
                "Tolerancia ±0,5 puntos."), p[[1]]$cif, que, yy[2],
            .cd_es(o, 2))
        .cd_w(con, c1$id[k], if (ok) "coincide" else "no_coincide", r$doc, nota,
            autor, "infoelectoral", x)
        n[[if (
                ok) "coincide" else "no_coincide"]] <- n[[if (
                        ok) "coincide" else "no_coincide"]] + 1L
    }
    message(
        sprintf(
            paste0("Generales (Infoelectoral): %d frases · %d coinciden · %d ",
                "no coinciden (no escritas) · %d sin regla"), nrow(c1),
            n[["coincide"]], n[["no_coincide"]], n[["sin_regla"]]))
    invisible(n)
}

# ------------------------------ ALIAS → SERIE
# ---------------------------------------
#' Tabla alias → serie, sembrada con los contrastes ya escritos
#'
#' Toma las frases contrastadas por una regla (`regla:*`, salvo triaje y
#' limpieza), reúne
#' las palabras y pares de palabras que llevan y deja como alias los que apuntan
#' a una sola
#' serie (≥ 3 casos y ≥ 80 % de las frases contrastadas que los llevan). Escribe
#' `modelo/contraste/alias_serie.csv` (alias, serie, n_coincide, n_no_coincide,
#' n_total). Luego
#' `alias_serie_buscar()` da, para un texto, la serie probable.
#' @export
alias_serie_construir <- function(con,
        ruta = "modelo/contraste/alias_serie.csv", min_n = 3,
        min_pureza = 0.8) {
    a <- DBI::dbGetQuery(con,
        "SELECT literal, estado, contrastado_por
            FROM afirmacion
            WHERE contrastado_por LIKE 'regla:%' AND estado IN
                ('coincide','no_coincide') AND contrastado_por NOT LIKE
                '%triaje%' AND contrastado_por NOT LIKE '%limpieza%'")
    rs <- utils::read.csv("modelo/contraste/reglas_serie.csv",
        stringsAsFactors = FALSE, na.strings = "")
    a$serie <- rs$serie[match(a$contrastado_por, rs$regla)]
    a$serie[is.na(a$serie)] <- sub("^regla:([a-z0-9-]+)-v\\d+$", "\\1",
        a$contrastado_por[is.na(a$serie)])
    sw <- c("para", "pero", "como", "este", "esta", "esto", "esos", "esas",
        "entre", "sobre", "desde", "hasta", "porque", "cuando", "tiene",
        "tienen", "hemos", "hacer", "muy", "mas", "más", "los", "las", "una",
        "uno", "del", "con", "por", "que", "son", "han", "hay", "han", "ser",
        "está", "años", "año", "mil", "millones", "euros", "ciento", "ahora",
        "solo", "casi", "pues", "bueno")
    toks <- function(x) {
        w <- unlist(strsplit(gsub("[^a-záéíóúñü ]", " ", tolower(x)), " +"))
        w <- w[nchar(w) >= 4 & !w %in% sw]
        unique(c(w, if (length(w) > 1) paste(w[-length(w)], w[-1]))) }
    L <- lapply(seq_len(nrow(a)),
        function(i) data.frame(alias = toks(a$literal[i]), serie = a$serie[i],
            estado = a$estado[i], stringsAsFactors = FALSE))
    d <- do.call(rbind, L)
    if (is.null(d)) return(invisible(NULL))
    t1 <- table(d$alias, d$serie)
    tot <- rowSums(t1)
    out <- NULL
    for (al in rownames(t1)[tot >= min_n]) { j <- which.max(t1[al, ])
        if (t1[al, j] / tot[al] >= min_pureza) {
            se <- colnames(t1)[j]
            e <- d[d$alias == al & d$serie == se, "estado"]
            out <- rbind(out,
                data.frame(alias = al, serie = se,
                    n_coincide = sum(e == "coincide"),
                    n_no_coincide = sum(e == "no_coincide"),
                    n_total = length(e), stringsAsFactors = FALSE)) } }
    out <- out[order(out$serie, -out$n_total), ]
    utils::write.csv(out, ruta, row.names = FALSE, fileEncoding = "UTF-8")
    message(
        sprintf(
            "Alias: %d alias para %d series (de %d frases contrastadas) → %s",
            nrow(out), length(unique(out$serie)), nrow(a), ruta))
    invisible(out)
}
#' Serie probable de un texto según la tabla alias → serie
#' @export
alias_serie_buscar <- function(texto,
        ruta = "modelo/contraste/alias_serie.csv") {
    t <- utils::read.csv(ruta, stringsAsFactors = FALSE)
    xl <- tolower(texto)
    vapply(xl, function(x) {
        h <- t[vapply(t$alias,
            function(al) grepl(paste0("\\b", al, "\\b"), x, perl = TRUE),
            TRUE), ]
        if (!nrow(h)) NA_character_ else names(which.max(tapply(h$n_total,
            h$serie, sum))) }, "", USE.NAMES = FALSE)
}

# ------------------------------ «SEGÚN EL INE…»
# -------------------------------------
#' Detectar cifras citadas a un organismo («según el INE…») para ir directo a su
#' serie
#'
#' Busca «según / de acuerdo con / datos de / informe de / publica / recoge / ha
#' publicado» seguido de un
#' organismo de `modelo/acervo/organismos.csv` y una cifra en la misma frase.
#' Devuelve id, organismo y las
#' claves de serie del organismo (`series`), para probar primero esas reglas.
#' @export
cita_organismo_detectar <- function(con, solo_pendientes = FALSE) {
    og <- utils::read.csv("modelo/acervo/organismos.csv",
        stringsAsFactors = FALSE, na.strings = "")
    a <- DBI::dbGetQuery(con,
        sprintf(
            paste0("SELECT id, literal, estado, contrastado_por FROM ",
                "afirmacion WHERE tipo = 'dato' AND verificado_por IS NULL ",
                "AND (%s)"),
            if (
                    solo_pendientes) "estado = 'pendiente'" else paste0(
                        "estado ",
                        "IN ('pendiente','no_comprobable')")))
    a <- a[grepl("\\d", a$literal), ]
    ver <- paste0("(seg[úu]n|de acuerdo con|datos? (de|del|de la)|informe ",
        "(de|del|de la)|estad[íi]sticas? (de|del|de la)|publica|ha publicado|",
        "recoge|revela|apunta|calcula|cifra)")
    out <- NULL
    for (i in seq_len(nrow(og))) {
        pat <- og[[3]][i]
        if (is.na(pat)) next
        h <- grepl(paste0(ver, "[^.]{0,60}", pat), a$literal,
            ignore.case = TRUE, perl = TRUE) |
            grepl(paste0(pat, "[^.]{0,40}", ver), a$literal, ignore.case = TRUE,
                perl = TRUE)
        if (any(h)) out <- rbind(out,
            data.frame(id = a$id[h], organismo = og[[1]][i],
                series = if (is.na(og[[6]][i])) "" else og[[6]][i],
                estado = a$estado[h], stringsAsFactors = FALSE))
    }
    out
}

#' Lanzar los conectores de contraste_demanda.R
#' @export
contrastes_demanda <- function(con) {
    for (f in list(contraste_alquiler, contraste_costelaboral,
        contraste_demografia, contraste_generacion, contraste_electoral))
            tryCatch(f(con),
                error = function(e) message("Contraste: ", conditionMessage(e)))
    invisible(TRUE)
}

.cd_reset <- function(con,
        autor) if (!isTRUE(getOption("realidad.cd_seco", FALSE))) .mk_reset(con,
            autor)
