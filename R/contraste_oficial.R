# =============================================================================
# contraste_oficial.R  —  Más series oficiales para contrastar datos de HECHOS
#
# Reglas fijas y públicas (notas/plan_cifras.md), sin modelo
# de lenguaje, con la serie descargada y archivada con sha256
# (acervo_documento). Cada contraste dice serie, periodo, valor oficial,
# tolerancia y documento, y lleva como autor «regla:<serie>-v1». Con los mismos
# datos, el mismo resultado.
#
#   contraste_pib()      →  regla:eurostat-pib-v2: deuda y déficit públicos, «X
#   % del PIB» (Eurostat)
#   contraste_vivienda() →  regla:vivienda-ine-v3: compraventas de viviendas,
#                           hipotecas sobre viviendas e índice de precios de la
#                           vivienda (INE: tablas 6150, 13896 y 79563)
#   contraste_deficit_vivienda() →  regla:bde-vivienda-v4: «faltan 750.000
#   viviendas»
#                           (Informe Anual 2025 del Banco de España, ya en el
#                           acervo)
#   contrastes_oficiales() las lanza todas
#
# Descargas: User-Agent del proyecto, pausa de 3 s y solo rutas que permite el
# robots.txt (INE: csv_bdsc; Eurostat: /eurostat/api/dissemination, no
# /SDMX/diss-web/rest).
# =============================================================================

.of_ruta <- function(con, doc)
    DBI::dbGetQuery(con,
        paste0("SELECT f.ruta_archivo FROM acervo_documento d JOIN fuente f ",
            "ON f.id = d.fuente_id WHERE d.id = ?"),
        params = list(doc))$ruta_archivo

# Una descarga por día y serie, archivada en el acervo con su sha256.
# Si la descarga falla o llega truncada (p. ej. el boletín petrolero
# de la UE a veces corta el .xlsx), se avisa UNA vez, no se reintenta hasta el
# día siguiente (data/cache/contrastes/descargas_fallidas.rds) y mientras tanto
# se usa la última copia archivada que sea válida.
.of_doc <- function(con, organismo, url, titulo, serie, ext, pagina,
    pausa = 3) {
    fr <- file.path(.ci_dir(), "descargas_fallidas.rds")
    hoy <- as.character(Sys.Date())
    fall <- if (file.exists(fr)) tryCatch(readRDS(fr), error = function(e) NULL)
    if (is.null(fall)) fall <- data.frame(url = character(), dia = character(),
        motivo = character(), stringsAsFactors = FALSE)
    guardar <- function(f) { dir.create(dirname(fr), recursive = TRUE,
        showWarnings = FALSE)
    saveRDS(f, paste0(fr, ".tmp"))
    file.rename(paste0(fr, ".tmp"), fr) }
    if (!(url %in% fall$url[fall$dia == hoy])) {
        r <- tryCatch(.serie_archivar(con, organismo, paste0(url, "#", hoy),
            sprintf("%s (descargada el %s)", titulo, hoy), serie, ext, pagina,
            descarga = url, pausa = pausa),
        error = function(e) e)
        if (!inherits(r, "error")) { if (url %in%
            fall$url) guardar(fall[fall$url != url, , drop = FALSE])
        return(r) }
        message("Descarga fallida de «", titulo, "»: ", conditionMessage(r),
            ". Hoy no se reintenta; se usa la última copia archivada válida.")
        guardar(rbind(fall[fall$url != url, , drop = FALSE],
            data.frame(url = url, dia = hoy, motivo = conditionMessage(r),
                stringsAsFactors = FALSE)))
    }
    prev <- DBI::dbGetQuery(con,
        paste0("SELECT d.id, f.ruta_archivo FROM acervo_documento d JOIN ",
            "fuente f ON f.id = d.fuente_id WHERE substr(d.url, 1, length(?)) ",
            "= ? ORDER BY d.url DESC"),
        params = list(paste0(url, "#"), paste0(url, "#")))
    for (i in seq_len(nrow(prev))) if (.archivo_valido(prev$ruta_archivo[i],
        ext)) return(prev$id[i])
    stop(sprintf("sin copia válida de «%s» (descarga fallida hoy)", titulo),
        call. = FALSE)
}

# Datos pendientes sin contraste, con la fecha de emisión (la de la pieza o, si
# falta, la de alta)
.of_candidatas <- function(con) {
    a <- DBI::dbGetQuery(con, paste0("
        SELECT a.id, a.literal, substr(COALESCE(p.publicado_en,
                a.fecha_dicho, a.creado_en), ",
        "1, 10) AS emision
        FROM afirmacion a
        LEFT JOIN transcripcion tr ON tr.id = substr(a.origen_id, 1, ",
        "instr(a.origen_id, '#') - 1)
        LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id
        WHERE a.tipo = 'dato' AND a.estado = 'pendiente' AND ",
        "a.contrastado_por IS NULL AND a.origen_tipo != 'comentario_yt'"))
    a[!duplicated(a$id), ]
}

.of_reiniciar <- function(con, autor)
    DBI::dbExecute(con,
        paste0("UPDATE afirmacion SET estado = 'pendiente', documento_id = ",
            "NULL, nota_contraste = NULL, contrastado_por = NULL
                         WHERE contrastado_por = ? AND verificado_por IS NULL"),
        params = list(autor))

.of_es <- function(x, d = 1) format(round(x, d), decimal.mark = ",",
    big.mark = ".", nsmall = d)

# Eurostat (JSON-stat) → data.frame con una columna por dimensión y `valor`
.eurostat_leer <- function(ruta) {
    j <- jsonlite::fromJSON(ruta, simplifyVector = FALSE)
    ids <- unlist(j$id)
    cats <- lapply(ids,
        function(d) names(sort(unlist(j$dimension[[d]]$category$index))))
    g <- expand.grid(rev(cats), stringsAsFactors = FALSE)
    g <- g[, rev(seq_along(g)), drop = FALSE]
    names(g) <- ids
    g$valor <- NA_real_
    v <- j$value
    g$valor[as.integer(names(v)) + 1L] <- as.numeric(unlist(v))
    g[!is.na(g$valor), ]
}

.EUROSTAT <-
    "https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data"

# ---------------------------------------------------------------------------
# Eurostat: «X % del PIB»
# ---------------------------------------------------------------------------
#' Contrastar «X % del PIB» (deuda y déficit públicos) con Eurostat
#'
#' Series de las administraciones públicas de España (S13, % del PIB):
#' deuda bruta consolidada trimestral (gov_10q_ggdebt) y anual y saldo
#' (gov_10dd_edpt1). El gasto en educación o sanidad queda fuera: la OCDE, el
#' Ministerio y Eurostat (COFOG) lo miden con definiciones distintas. Solo se
#' contrasta una frase con **una** cifra «X % del PIB» y un solo tema, en
#' presente o en un año ya publicado. Quedan fuera, sin regla: previsiones,
#' objetivos y promesas, años sin publicar, otros países, comunidades, la deuda
#' de hogares o empresas y la defensa (la cifra de la OTAN no es la de COFOG).
#' Tolerancia: ±1 punto si la cifra va entera, ±0,15 con decimales, el doble con
#' «casi», «unos»… «Supera», «más del», «por debajo» se comprueban como
#' desigualdad. Sin año, la deuda se compara con el último trimestre publicado
#' antes de la emisión (100 días tras cerrar el trimestre), el saldo con el
#' último año publicado (a partir de mayo). Sin una marca de España en la frase
#' (España, Gobierno, Hacienda…) no se contrasta, y los meses nombrados (la
#' deuda mensual es del Banco de España) tampoco.
#' @export
contraste_pib <- function(con, autor = "regla:eurostat-pib-v2") {
    pag <- "https://ec.europa.eu/eurostat/databrowser/view/"
    bajar <- function(cod, q, titulo, serie)
        .of_doc(con, "Eurostat",
            sprintf("%s/%s?format=JSON&lang=EN&%s", .EUROSTAT, cod, q), titulo,
            serie, "json", paste0(pag, cod, "/default/table"))
    d_q <- bajar("gov_10q_ggdebt",
        "geo=ES&sector=S13&unit=PC_GDP&na_item=GD&sinceTimePeriod=2015-Q1",
        paste0("Eurostat: deuda bruta de las administraciones públicas, % del ",
            "PIB, trimestral, España (gov_10q_ggdebt)"),
        "Eurostat deuda y déficit")
    d_a <- bajar("gov_10dd_edpt1",
        "geo=ES&sector=S13&unit=PC_GDP&na_item=GD&na_item=B9",
        paste0("Eurostat: deuda y saldo de las administraciones públicas, % ",
            "del PIB, anual, España (gov_10dd_edpt1)"),
        "Eurostat deuda y déficit")
    q <- .eurostat_leer(.of_ruta(con, d_q))
    q <- stats::setNames(q$valor, q$time)
    a <- .eurostat_leer(.of_ruta(con, d_a))
    deuda_a <- a[a$na_item == "GD", ]
    deuda_a <- stats::setNames(deuda_a$valor, deuda_a$time)
    saldo_a <- a[a$na_item == "B9", ]
    saldo_a <- stats::setNames(saldo_a$valor, saldo_a$time)

    .of_reiniciar(con, autor)
    c1 <- .of_candidatas(con)
    pib <- "(?:del|de|al)\\s+(?:pib|producto interior bruto)"
    c1 <- c1[grepl(pib, c1$literal, ignore.case = TRUE, perl = TRUE), ]
    fuera <- paste0(
        "\\b(franc|ital|alem|portug|b[ée]lgic|grecia|griego|reino ",
        "unido|brit[áa]nic|eeuu|estados ",
        "unidos|jap[óo]n|argentin|m[ée]xic|brasil|chin[ao]|rusia|ucrania|",
        "israel|uni[óo]n europea|eurozona|zona euro|europe|europa|ocde|otan|",
        "pa[íi]ses|catal|andaluc|baleares|canarias|galicia|valencia|madrid|",
        "comunidad|ayuntamiento|diputaci[óo]n|primer ministro|rep[úu]blica ",
        "francesa|mundial|hogares|familias|empresas|privad|externa|pensiones|",
        "pobreza|turismo|tur[íi]stic|sector)")
    # «fija el déficit en el 1,8 %», «senda», «máximo» son
    # objetivos, no el dato publicado
    futuro <- paste0(
        "(objetivo|fija\\b|fijar|senda|techo ",
        "de|m[áa]ximo|tope|l[íi]mite|regla de ",
        "gasto|compromet|prometemos|propon|plante|queremos|llegar|alcanzar|",
        "arribar|destinar|vamos a|podr[áa]|podr[íi]a|previs|prev[ée]|prevemos|",
        "estim|proyec|ser[áa]n?\\b|habr[áa]|cierre de|se situar|a mediados|",
        "habr[íi]a|hubier|ten[íi]a|\\bera\\b|\\bfue\\b|hace\\s|lleg[óo]|",
        "alcanz[óo]|record|r[ée]cord|bajar|baja\\b|baj[óo]|subir|sube\\b|",
        "sub[ií]|crec|reducir|reduc|rebaj|recort|aument|baix|puj|creix|",
        "desc[ée]n|desde|des de|des del|por primera vez|per primer|\\b(enero|",
        "febrero|marzo|abril|mayo|junio|julio|agosto|septiembre|octubre|",
        "noviembre|diciembre|gener|febrer|mar[çc]|maig|juny|juliol|agost|",
        "setembre|novembre|desembre)\\b)")
    espana <-
        paste0("(espa[ñn]a|espa[ñn]ol|nuestro pa[íi]s|nuestra deuda|nuestro ",
            "d[ée]ficit|s[áa]nchez|montero|cuerpo|gobierno|hacienda|banco de ",
            "espa[ñn]a|\\bestado\\b)")
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    motivos <- list()
    for (k in seq_len(nrow(c1))) {
        x <- c1$literal[k]
        xl <- tolower(x)
        em <- c1$emision[k]
        anio_em <- as.integer(substr(em, 1, 4))
        mes_em <- as.integer(substr(em, 6, 7))
        pc <- regmatches(xl,
            gregexpr(paste0("\\d+(?:,\\d+)?\\s*(?:%|por ciento)\\s+", pib), xl,
                perl = TRUE))[[1]]
        todos_pc <- regmatches(xl,
            gregexpr("\\d+(?:,\\d+)?\\s*(?:%|por ciento)", xl,
                perl = TRUE))[[1]]
        m <- guardas_motivo(list(
            "sin «% del PIB»" = function() length(pc) == 0,
            "varios «% del PIB»" = function() length(pc) > 1,
            "excluida (otro concepto)" = function()
                grepl(fuera, xl, perl = TRUE),
            "previsión o futuro" = function()
                grepl(futuro, xl, perl = TRUE),
            "no es de España" = function()
                !grepl(espana, xl, perl = TRUE)))
        if (!is.na(m)) {
            motivos[[c1$id[k]]] <- m
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next
        }
        # el patrón de `pc` ya exige «% … del PIB», así que otro porcentaje
        # en la frase no impide reconocer el nuestro; pero con más de uno un
        # «no coincide» no es fiable: solo se confirma (2026-12-08)
        solo_confirmar <- length(todos_pc) != 1
        cifra <- sub("\\s*(%|por ciento).*$", "", pc)
        v <- as.numeric(sub(",", ".", cifra))
        dec <- grepl(",", cifra)
        gasto_w <- "gast|invert|inversi|invierte|destin|dedic|financ|presupuest"
        # el gasto por funciones (educación, sanidad) no se contrasta: la OCDE,
        # el Ministerio y Eurostat (COFOG) lo miden distinto
        tema <- c(if (grepl("deuda|deute", xl) &&
            !grepl("d[ée]ficit", xl)) "deuda",
        if (grepl("d[ée]ficit", xl) &&
            !grepl("deuda|viviendas|vivienda|d[ée]ficit de ", xl)) "deficit")
        if (length(tema) != 1) { n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next }
        anio <- regmatches(xl, gregexpr("\\b20[0-3]\\d\\b", xl))[[1]]
        if (length(anio) > 1 ||
            (length(anio) == 1 && as.integer(anio) >= anio_em) ||
            grepl("\\b(19\\d\\d)\\b",
                xl)) { n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next }
        # periodo y valor oficial
        if (length(anio) == 1) {
            p <- anio
            o <- switch(tema, deuda = deuda_a[p], deficit = -saldo_a[p])
            ser <- "gov_10dd_edpt1"
            doc <- d_a
        } else if (tema == "deuda") {
            fin <- as.Date(paste0(substr(names(q), 1, 4), "-",
                c(Q1 = "03-31", Q2 = "06-30", Q3 = "09-30",
                    Q4 = "12-31")[substr(names(q), 6, 7)]))
            ok <- names(q)[fin + 100 <= as.Date(em)]
            if (!length(ok)) { n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                next }
            p <- ok[length(ok)]
            o <- q[p]
            ser <- "gov_10q_ggdebt"
            doc <- d_q
        } else {
            lim <- anio_em - if (mes_em >= 5) 1L else 2L
            ys <- names(saldo_a)
            ys <- ys[as.integer(ys) <= lim]
            p <- ys[length(ys)]
            o <- -saldo_a[p]
            ser <- "gov_10dd_edpt1"
            doc <- d_a
        }
        if (is.na(o)) { n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next }
        o <- unname(o)
        ap <- grepl(
            paste0("\\b(casi|unos|unas|cerca de|alrededor de|en torno ",
                "a|aproximadamente|m[áa]s o menos|ronda|rozando)\\b"), xl)
        tol <- (if (dec) 0.15 else 1) * (if (ap) 2 else 1)
        mayor <- grepl(
            paste0("\\b(supera|superan|superior|por encima|m[áa]s all[áa] ",
                "del?|m[áa]s del?|sobrepasa)\\b"), xl)
        menor <- grepl("\\b(por debajo|menos del?|inferior)\\b", xl)
        ok <- if (mayor && !menor) o > v else if (menor &&
            !mayor) o < v else abs(o - v) <= tol
        nombre <- c(deuda = "deuda bruta de las administraciones públicas",
            deficit = paste0("déficit (necesidad de financiación) de las ",
                "administraciones públicas"))[[tema]]
        estado <- if (ok) "coincide" else "no_coincide"
        if (estado == "no_coincide" && solo_confirmar) {
            motivos[[c1$id[k]]] <- "otro porcentaje en la frase y no cuadra"
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next
        }
        afirmacion_contrastar(con, c1$id[k], estado, doc,
            sprintf(
                paste0("Dice %s %% del PIB (%s). Eurostat (%s, España, %s): ",
                    "%s %% del PIB. %s."), cifra, nombre, ser, p, .of_es(o),
                if (mayor &&
                    !menor) "Comparación: la frase dice «más de»" else if (
                    menor && !mayor)
                    "Comparación: la frase dice «menos de»" else
                    sprintf("Tolerancia ±%s puntos", .of_es(tol, 2))),
            autor = autor)
        n[[estado]] <- n[[estado]] + 1L
    }
    # sin propagar al grupo: la misma cifra puede hablar de otro país o de otro
    # año en otra frase
    rep <- 0L
    message(sprintf(
        paste0("PIB (Eurostat): %d datos con «%% del PIB» · %d coinciden · %d ",
            "no coinciden · %d sin regla · %d repeticiones"), nrow(c1),
        n[["coincide"]], n[["no_coincide"]], n[["sin_regla"]], rep))
    if (length(motivos))
        tryCatch(contraste_descarte_escribir(con, autor, names(motivos),
            unlist(motivos)), error = function(e)
            message("Descartes de deuda/déficit: ", conditionMessage(e)))
    invisible(n)
}

# ---------------------------------------------------------------------------
# INE: compraventas, hipotecas e índice de precios de la vivienda
# ---------------------------------------------------------------------------
.ine_csv <- function(ruta) {
    x <- utils::read.csv2(ruta, encoding = "UTF-8", stringsAsFactors = FALSE,
        check.names = FALSE, colClasses = "character")
    x[[ncol(x)]] <- as.numeric(sub(",", ".", gsub("\\.", "", x[[ncol(x)]])))
    x
}

#' Contrastar compraventas, hipotecas y precio de la vivienda con el INE
#'
#' Tablas del INE (csv_bdsc; robots.txt solo veta /buscar/ y /cgi-bin/):
#' 6150 (ETDP: compraventas de viviendas, total nacional), 13896 (estadística
#' de hipotecas: número de hipotecas sobre viviendas, total nacional) y 79563
#' (IPV: índice de precios de vivienda, variación anual, nacional). Una
#' frase con una variación («las compraventas cayeron un 11 %») se compara con
#' la variación anual de ese mes, que es la que publica el INE; con «61.000
#' operaciones», con el número del mes. Sin mes, se toma el último publicado
#' (52 días tras cerrar el mes); el IPV exige el trimestre. Si la frase nombra
#' dos temas y dos porcentajes se emparejan por orden. Fuera: acumulados del
#' año, variaciones mensuales o de varios años, comunidades, notarios,
#' registradores y portales. Tolerancia: ±0,5 puntos si la cifra va entera,
#' ±0,15 con decimales, el doble con «casi», «más de»…; 5 % del nivel en cifras.
#' @export
contraste_vivienda <- function(con, autor = "regla:vivienda-ine-v3") {
    pag <- function(t) paste0("https://www.ine.es/jaxiT3/Tabla.htm?t=", t)
    bajar <- function(t, titulo, serie) .of_doc(con, "INE",
        sprintf("https://www.ine.es/jaxiT3/files/t/es/csv_bdsc/%s.csv", t),
        sprintf("%s (tabla %s)", titulo, t), serie, "csv", pag(t), pausa = 3)
    d_c <- bajar(6150,
        "INE, ETDP: compraventas de viviendas según régimen y estado",
        "Compraventa de viviendas (ETDP)")
    d_h <- bajar(13896,
        paste0("INE, hipotecas constituidas sobre el total de fincas por ",
            "naturaleza de la finca"), "Hipotecas (INE)")
    d_i <- bajar(79563,
        paste0("INE, IPV: índices por comunidades autónomas, general, ",
            "vivienda nueva y de segunda mano"),
        "Índice de precios de vivienda (IPV)")
    t <- .ine_csv(.of_ruta(con, d_c))
    t <- t[t[[1]] == "Total Nacional" & t[[4]] == "Viviendas: Total", ]
    compra <- stats::setNames(t[[6]], t[[5]])
    t <- .ine_csv(.of_ruta(con, d_h))
    t <- t[t[[1]] == "Total Nacional" & t[[2]] == "Viviendas" &
        t[[3]] == "Número de hipotecas", ]
    hipo <- stats::setNames(t[[5]], t[[4]])
    t <- utils::read.csv2(.of_ruta(con, d_i), encoding = "UTF-8",
        stringsAsFactors = FALSE, check.names = FALSE, colClasses = "character")
    t <- t[t[[1]] == "Nacional", ]
    t$v <- as.numeric(sub(",", ".", t[[6]]))
    ipv <- list(general = t[t[[3]] == "General" & t[[4]] == "Variación anual",
    ],
    nueva = t[t[[3]] == "Vivienda nueva" & t[[4]] == "Variación anual", ],
    usada = t[t[[3]] == "Vivienda segunda mano" &
        t[[4]] == "Variación anual", ])
    ipv <- lapply(ipv, function(d) stats::setNames(d$v, d[[5]]))

    .of_reiniciar(con, autor)
    c1 <- .of_candidatas(con)
    c1 <- c1[grepl("compraventa|hipotecas|vivienda|viviendas", c1$literal,
        ignore.case = TRUE), ]
    meses <- paste(names(.MESES), collapse = "|")
    fuera <- paste0(
        "(en lo que va de|acumul|primeros|mensual|en cadena|intermensual|mes ",
        "anterior|desde ",
        "20|d[ée]cada|\\ba[ñn]os\\b|notari|registrador|colegio|idealista|",
        "fotocasa|tinsa|portal|catalu|andaluc|madrid|cantabria|baleares|",
        "canarias|galicia|valencia|pa[íi]s vasco|navarra|arag[óo]n|murcia|",
        "sevilla|m[áa]laga|barcelona|extranjer|euribor|alquiler|regi[óo]n)")
    t_comp <- "compraventas?"
    t_hip <-
        paste0("\\bhipotecas\\b(?=.{0,80}(firma|concesi|repunt|ced|cae|ca[ií]|",
                "avanz|constituid|operaciones|descen|suben|sube))|(firma|",
                "concesi[óo]n|constituci[óo]n) de hipotecas")
    t_ipv <-
        paste0("precio (medio )?de (la |las )?viviendas?|vivienda (se )?(ha ",
            ")?(encareci|encarece)|(la )?vivienda (ha )?(subi|sube|aument)")
    neg <-
        paste0("\\b(ca[eí]|cae[n]?|cay[óo]|cayeron|cede[n]?|ced[ií]|",
                "desciende[n]?|descendi|baja[n]?|baj[óo]|retrocede|descenso|",
                "ca[ií]da|reduce|reducci|disminu|vuelve a terreno negativo)")
    pos <-
        paste0("\\b(avanz|repunt|sube|suben|subi[óo]|aument|crec|increment|",
                "encarec|subida|alza)")
    # con «ha vuelto a subir un 1,6 % ... después de cinco meses de caídas» el
    # signo lo da el verbo más cercano antes del porcentaje; «subir/subido/
    # subía» también cuentan como subida
    pos <- paste0(pos, "|\\bsubir\\b|\\bsubid[oa]\\b|\\bsub[ií]a\\b")
    es_neg <- function(ventana, pcx) {
        i <- regexpr(pcx, ventana, fixed = TRUE)[[1]]
        antes <- if (i > 0) substr(ventana, 1, i) else ventana
        ln <- max(gregexpr(neg, antes, perl = TRUE)[[1]])
        lp <- max(gregexpr(pos, antes, perl = TRUE)[[1]])
        if (ln < 0 && lp < 0) { en <- grepl(neg, ventana, perl = TRUE)
            ep <- grepl(pos, ventana, perl = TRUE)
            if (en == ep) NA else en }
        else if (ln < 0) FALSE else if (lp < 0) TRUE else ln > lp
    }
    # último mes publicado: 52 días tras cerrar el mes (la serie va del más
    # reciente al más antiguo)
    mes_ult <- function(serie, em) {
        m <- names(serie)
        fin <- vapply(m,
            function(z) as.numeric(seq(as.Date(sprintf("%s-%s-01",
                substr(z, 1, 4), substr(z, 6, 7))), by = "month",
            length.out = 2)[2] - 1), 0)
        m[fin + 52 <= as.numeric(as.Date(em))][1]
    }
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    nota_n <- 0L
    # por qué se descarta cada frase (R/contraste_guardas.R, 2026-12-08)
    motivos <- list()
    sr <- function(id, m) {
        motivos[[id]] <<- m
        n[["sin_regla"]] <<- n[["sin_regla"]] + 1L
    }
    for (k in seq_len(nrow(c1))) {
        x <- c1$literal[k]
        xl <- tolower(x)
        em <- c1$emision[k]
        if (grepl(fuera, xl, perl = TRUE)) {
            sr(c1$id[k], "excluida (otro ámbito o concepto)"); next }
        if (!grepl(paste(t_comp, t_hip, t_ipv, sep = "|"), xl, perl = TRUE)) {
            sr(c1$id[k], "no nombra compraventas, hipotecas ni precios")
            next }
        pos_t <- c(compra = regexpr(t_comp, xl, perl = TRUE)[[1]],
            hipo = regexpr(t_hip, xl, perl = TRUE)[[1]],
            ipv = regexpr(t_ipv, xl, perl = TRUE)[[1]])
        pos_t <- sort(pos_t[pos_t > 0])
        pc <- gregexpr("\\d+(?:,\\d+)?\\s*(?:%|por ciento)", xl,
            perl = TRUE)[[1]]
        pcv <- if (pc[1] > 0) regmatches(xl, list(pc))[[1]] else character(0)
        niv <- regmatches(xl,
            gregexpr(
                paste0("\\d{1,3}(?:\\.\\d{3})+(?=\\s*(?:operaciones|",
                        "compraventas|hipotecas|viviendas))"), xl,
                            perl = TRUE))[[1]]
        if (!length(pos_t)) { sr(c1$id[k], "sin tema localizado"); next }
        if (length(pcv) + length(niv) == 0) {
            sr(c1$id[k], "sin cifra (ni porcentaje ni número)"); next }
        if (length(pcv) && length(niv)) {
            sr(c1$id[k], "mezcla porcentajes y números absolutos"); next }
        if (length(pos_t) != max(length(pcv), length(niv)) &&
            length(pos_t) != 1L) {
            sr(c1$id[k], "no cuadran los temas con las cifras"); next }
        if (length(pos_t) == 1L && length(pcv) + length(niv) != 1L) {
            sr(c1$id[k], "un tema y varias cifras"); next }
        ap <- grepl(
            paste0("\\b(casi|unos|unas|cerca de|alrededor de|m[áa]s de|menos ",
                "de|en torno a|aproximadamente|roza)\\b"), xl)
        anio_em <- as.integer(substr(em, 1, 4))
        mes_em <- as.integer(substr(em, 6, 7))
        hecho <- FALSE
        res <- list()
        for (j in seq_along(pos_t)) {
            tema <- names(pos_t)[j]
            serie <- switch(tema, compra = compra, hipo = hipo, ipv = NULL)
            if (tema != "ipv") {
                m <- regmatches(xl, regexpr(paste0("\\b(", meses, ")\\b"), xl))
                # con «primer trimestre» y sin mes nombrado no se usa el último
                # mes publicado
                if (!length(m) && (grepl("trimestre", xl) || !grepl(
                        "interanual|a[ñn]o anterior|mismo mes|hace un a[ñn]o",
                        xl))) { hecho <- NA
                    break }
                if (length(m)) { a <- anio_em
                    mm <- .MESES[[m]]
                    if (mm > mes_em) a <- a - 1L
                    per <- sprintf("%dM%02d", a, mm)
                    fuente_per <- "mes nombrado" }
                else { per <- mes_ult(serie, em)
                    fuente_per <- "último mes publicado" }
                if (is.na(per) || is.na(serie[per])) { hecho <- NA
                    break }
                if (length(niv)) {
                    v <- as.numeric(gsub("\\.", "", niv[[j]]))
                    o <- unname(serie[per])
                    tol <- v * tolerancia_rel(v, if (ap) "casi" else "")
                    ok <- abs(v - o) <= tol
                    txt <- sprintf(
                        "%s: dice %s; INE (%s, %s): %s. Tolerancia ±%s.",
                        c(compra = "compraventas de viviendas",
                            hipo = "hipotecas sobre viviendas")[[tema]],
                        niv[[j]], c(compra = "ETDP, tabla 6150",
                            hipo = "hipotecas, tabla 13896")[[tema]], per,
                        .of_es(o, 0), .of_es(tol, 0))
                } else {
                    cifra <- sub("\\s*(%|por ciento).*$", "", pcv[[j]])
                    v <- as.numeric(sub(",", ".", cifra))
                    dec <- grepl(",", cifra)
                    ventana <- substr(xl, max(1, pos_t[[j]] - 60),
                        min(nchar(xl), pos_t[[j]] + 120))
                    es_n <- es_neg(ventana, pcv[[j]])
                    if (is.na(es_n)) { hecho <- NA
                        break }
                    v <- if (es_n) -v else v
                    prev <- sprintf("%dM%s", as.integer(substr(per, 1, 4)) - 1L,
                        substr(per, 6, 7))
                    if (is.na(serie[prev])) { hecho <- NA
                        break }
                    o <- 100 * (serie[[per]] / serie[[prev]] - 1)
                    tol <- (if (dec) 0.15 else 0.5) * (if (ap) 2 else 1)
                    ok <- abs(v - o) <= tol
                    txt <- sprintf(
                        paste0("%s: dice %s %% interanual (%s); INE (%s, %s): ",
                            "%s frente a %s en %s = %s %%. Tolerancia ±%s ",
                            "puntos."),
                        c(compra = "compraventas de viviendas",
                            hipo = "hipotecas sobre viviendas")[[tema]],
                        .of_es(v), fuente_per,
                        c(compra = "ETDP, tabla 6150",
                            hipo = "hipotecas, tabla 13896")[[tema]], per,
                        .of_es(serie[[per]], 0), .of_es(serie[[prev]], 0), prev,
                        .of_es(o), .of_es(tol, 2))
                }
                res[[j]] <- list(ok = ok, txt = txt,
                    doc = if (tema == "compra") d_c else d_h)
            } else {
                tri <- regmatches(xl,
                    regexpr("(primer|segundo|tercer|cuarto) trimestre", xl))
                if (!length(tri) || length(pcv) != 1L) { hecho <- NA
                    break }
                qn <- c(primer = 1, segundo = 2, tercer = 3,
                    cuarto = 4)[[sub(" .*", "", tri)]]
                a <- anio_em
                if (qn * 3 > mes_em) a <- a - 1L
                per <- sprintf("%dT%d", a, qn)
                # el IPV aún no estaba publicado
                if (as.Date(em) < seq(as.Date(sprintf("%d-%02d-01", a, qn * 3)),
                    by = "month", length.out = 2)[2] + 61) { hecho <- NA
                    break }
                s <- if (grepl("segunda mano|usada",
                    xl)) ipv$usada else if (grepl("nueva", xl) &&
                    !grepl("nuevas hip", xl)) ipv$nueva else ipv$general
                if (is.na(s[per])) { hecho <- NA
                    break }
                cifra <- sub("\\s*(%|por ciento).*$", "", pcv[[1]])
                v <- as.numeric(sub(",", ".", cifra))
                dec <- grepl(",", cifra)
                ventana <- substr(xl, max(1, pos_t[[j]] - 60),
                    min(nchar(xl), pos_t[[j]] + 120))
                es_n <- es_neg(ventana, pcv[[1]])
                if (is.na(es_n)) { hecho <- NA
                    break }
                v <- if (es_n) -v else v
                o <- unname(s[per])
                tol <- (if (dec) 0.15 else 0.5) * (if (ap) 2 else 1)
                res[[j]] <- list(ok = abs(v - o) <= tol, doc = d_i,
                    txt = sprintf(
                        paste0("precio de la vivienda: dice %s %% (%s); INE ",
                            "(IPV, tabla 79563, variación anual, %s): %s %%. ",
                            "Tolerancia ±%s puntos."), .of_es(v), tri, per,
                        .of_es(o), .of_es(tol, 2)))
            }
        }
        if (is.na(hecho) || !length(res) ||
            length(res) !=
                length(pos_t)) { n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next }
        ok <- all(vapply(res, `[[`, NA, "ok"))
        estado <- if (ok) "coincide" else "no_coincide"
        afirmacion_contrastar(con, c1$id[k], estado, res[[1]]$doc,
            paste(vapply(res, `[[`, "", "txt"), collapse = " | "),
            autor = autor)
        n[[estado]] <- n[[estado]] + 1L
    }
    # sin propagar al grupo (mismas cifras no implica mismo mes ni misma
    # magnitud)
    rep <- 0L
    if (length(motivos))
        tryCatch(contraste_descarte_escribir(con, autor, names(motivos),
            unlist(motivos)), error = function(e)
            message("Descartes de vivienda: ", conditionMessage(e)))
    message(sprintf(
        paste0("Vivienda (INE): %d datos · %d coinciden · %d no coinciden · ",
            "%d sin regla · %d repeticiones"), nrow(c1), n[["coincide"]],
        n[["no_coincide"]], n[["sin_regla"]], rep))
    invisible(n)
}

# ---------------------------------------------------------------------------
# Banco de España: déficit acumulado de viviendas
# ---------------------------------------------------------------------------
#' Contrastar «faltan 750.000 viviendas» con el Informe Anual 2025 del Banco de
#' España
#'
#' La cifra más repetida de HECHOS sobre vivienda. El Informe Anual 2025 (ya en
#' el acervo, `aco_bd43f200b526783f`) dice que el diferencial acumulado entre
#' viviendas terminadas y hogares creados entre 2021 y 2025 es de «unas 750.000
#' unidades». La regla comprueba que ese fragmento sigue en el PDF archivado
#' (pdftotext) y, si no está, no contrasta nada. Una frase se contrasta si tiene
#' una sola cifra con puntos de millar, entre 600.000 y 999.000 viviendas, con
#' un verbo de falta o déficit, y ningún otro número ni año salvo 2021 y 2025;
#' coincide con ±5 % (±10 % con «casi», «unos», «cerca de»…). Quedan fuera:
#' previsiones («el millón en 2028»), ámbitos locales o de otro país, frases de
#' más de 45 palabras o con otras cifras y preguntas. Una cifra distinta
#' (700.000) solo es «no coincide» si la frase se la atribuye al Banco de
#' España. Es el diferencial del Banco de España, no una «necesidad de vivienda»
#' medida de otra forma: la nota lo dice.
#' @export
contraste_deficit_vivienda <- function(con, autor = "regla:bde-vivienda-v4") {
    doc <- DBI::dbGetQuery(con,
        paste0("SELECT d.id, f.ruta_archivo FROM acervo_documento d JOIN ",
            "fuente f ON f.id = d.fuente_id
                                 WHERE d.url LIKE '%InfAnual_2025.pdf'"))
    if (!nrow(doc))
        stop("Falta el Informe Anual 2025 del Banco de España en el acervo")
    txt <- gsub("\\s+", " ",
        paste(system2("pdftotext",
            c("-layout", shQuote(doc$ruta_archivo[1]), "-"), stdout = TRUE),
        collapse = " "))
    if (!grepl("750.000 viviendas", txt, fixed = TRUE) ||
        !grepl(
            paste0("déficit acumulado de viviendas, que alcanza unas 750.000 ",
                "unidades entre 2021 y 2025"), txt, fixed = TRUE))
        stop(
            paste0("El fragmento «750.000 viviendas, 2021-2025» ya no está en ",
                "el Informe Anual archivado"))
    oficial <- 750000
    .of_reiniciar(con, autor)
    c1 <- .of_candidatas(con)
    c1 <- c1[!is.na(c1$literal) &
        grepl("viviendas|casas", c1$literal, ignore.case = TRUE), ]
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    verbo <-
        paste0("(d[ée]ficit|faltan?|hacen? falta|falta de|nos ",
            "faltan|carencia|escasez|necesit)")
    fuera <-
        paste0("(podr[íi]a|mill[óo]n|2027|2028|2030|previs|prev[ée]|propon|",
                "objetivo|promet|construir|construiremos|vamos a|catalu|",
                "madrid|barcelona|provincia|comunidad|ciudad|portugal|italia|",
                "alquiler|andaluc|valencia|canarias|baleares|vac[íi]as|cada ",
                "a[ñn]o|ofrece|compromis)")
    for (k in seq_len(nrow(c1))) {
        x <- c1$literal[k]
        xl <- tolower(x)
        # frases mal cortadas y preguntas
        if (lengths(strsplit(trimws(xl), "\\s+")) > 45 ||
            grepl("[¿?]", xl)) { n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next }
        num <- regmatches(xl,
            gregexpr("\\d{1,3}(?:\\.\\d{3})+|\\d+", xl, perl = TRUE))[[1]]
        ano <- num[num %in% c("2021", "2025")]
        num <- setdiff(num, c("2021", "2025"))
        gr <- num[grepl("^\\d{3}\\.000$", num) &
            as.numeric(gsub("\\.", "", num)) >= 6e5]
        if (length(num) != 1 || length(gr) != 1 ||
            !grepl(verbo, xl, perl = TRUE) || grepl(fuera, xl, perl = TRUE) ||
            !grepl(paste0(gr,
                "\\s+(viviendas|casas|unidades|hogares)|(viviendas|",
                "casas)\\D{0,25}", gr), xl, perl = TRUE)) {
                    n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next }
        v <- as.numeric(gsub("\\.", "", gr))
        # criterio común de redondeo
        # (R/contraste_tolerancia.R): exacta y redonda ±5 %, aproximativo ±10 %,
        # «más de/menos de» desigualdad
        cmp <- tolerancia_comparar(v, oficial, xl, tolerancia_pos(xl, v))
        ok <- cmp$ok
        # una cifra distinta solo desmiente si la frase se la atribuye al Banco
        # de España; si no, puede ser otra estimación
        if (!ok && !grepl("banco de espa|\\bbde\\b",
            xl)) { n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next }
        estado <- if (ok) "coincide" else "no_coincide"
        afirmacion_contrastar(con, c1$id[k], estado, doc$id[1],
            sprintf(
                paste0("Dice %s viviendas. Banco de España (Informe Anual ",
                    "2025): el déficit acumulado de viviendas (viviendas ",
                    "terminadas menos hogares creados) entre 2021 y 2025 es ",
                    "de unas 750.000 unidades. Desvío %s %%; criterio: %s. Es ",
                    "el diferencial del Banco de España, no otra medida de la ",
                    "necesidad de vivienda."),
                gr, format(round(100 * abs(v - oficial) / oficial, 1),
                    decimal.mark = ","), cmp$motivo), autor = autor)
        n[[estado]] <- n[[estado]] + 1L
    }
    message(sprintf(
        paste0("Déficit de viviendas (Banco de España): %d frases con ",
            "viviendas · %d coinciden · %d no coinciden · %d sin regla"),
        nrow(c1), n[["coincide"]], n[["no_coincide"]], n[["sin_regla"]]))
    invisible(n)
}

#' Lanzar los contrastes de esta tanda
#' @export
contrastes_oficiales <- function(con) {
    # cronómetro por función: «[contraste] nombre N s» en
    # el registro de quien llame
    for (nm in c("contraste_pib", "contraste_vivienda",
        "contraste_deficit_vivienda", "contraste_crecimiento",
        "contraste_poblacion", "contrastes_mercados",
        "contraste_tipos_bce", "contraste_defunciones",
        "contrastes_demanda", "contrastes_debate", "contraste_ipc_acumulado",
        "contraste_ipc_alimentos", "contraste_epa_territorial",
        "contraste_epa_edad", "contraste_ipv_acumulado",
        "contrastes_indicadores_generales", "contraste_sisle",
        "contraste_otan", "contraste_ranking_pib", "contraste_indec",
        "contraste_voto_congreso",
        "contraste_padron_ampliado",
        "contraste_afiliacion_provincia", "contrastes_cifras2", "relativo_lote",
        "relativo_cantidad", "relativo_referencia", "contraste_ficha_dir",
        "contraste_sin_fuente_abierta", "contraste_sin_serie_oficial",
        "contraste_triaje_tramos",
        # el último: anota sobre filas que los conectores de arriba rehacen
        # (si va antes, se pierde; visto el 2026-12-07)
        "pib_habitante_anotar", "contraste_tendencia_anotar")) {
        t0 <- Sys.time()
        tryCatch(get(nm)(con),
            error = function(e) message("Contraste: ", conditionMessage(e)))
        message(sprintf("[contraste]   %-26s %6.0f s", nm,
            as.numeric(difftime(Sys.time(), t0, units = "secs"))))
    }
    invisible(TRUE)
}
