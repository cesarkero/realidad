# =============================================================================
# contraste_ficha_generica.R — ayudas del resolutor por ficha (2026-12-13)
# Cota («por debajo de», «más de») y variación entre periodos. Las usa
# `contraste_ficha_generica()` (regla:ficha-generica-v1, 2026-12-14): la ficha
# de Haiku (indicador, cifra, periodo, cota) contra las series archivadas;
# solo `coincide` y `otra_magnitud`. Autoría: regla; la ficha la extrae un
# modelo y nada está verificado por una persona.
# =============================================================================

#' Relación que dice la frase junto a su cifra: «<», «>» o «=»
#'
#' La ficha manda (`cota_maxima`/`cota_minima`); si no, el texto, aceptando
#' «por debajo del», «más del», «superior al» (la regla común solo veía «de»).
#' @param aproximacion campo `aproximacion` de la ficha
#' @param texto literal de la frase
#' @export
cota_ficha <- function(aproximacion, texto) {
    if (identical(aproximacion, "cota_maxima")) return("<")
    if (identical(aproximacion, "cota_minima")) return(">")
    t <- gsub("\\b(debajo|m[áa]s|menos|superior|inferior) (de)?l\\b", "\\1 de",
        tolower(texto), perl = TRUE)
    t <- gsub("\\b(por debajo|m[áa]s|menos) del\\b", "\\1 de", t, perl = TRUE)
    tolerancia_relacion(t)
}

#' ¿Cumple el valor oficial la cota dicha? `NA` si la frase no es una cota
#' @export
cota_cumple <- function(v, oficial, aproximacion, texto) {
    rel <- cota_ficha(aproximacion, texto)
    switch(rel, "<" = oficial < v, ">" = oficial > v, NA)
}

#' Variación porcentual entre dos periodos de una serie de niveles
#' @param s vector con nombre (periodo)
#' @return `NA` si falta alguno de los dos periodos
#' @export
variacion_pct <- function(s, inicio, fin) {
    if (!all(c(inicio, fin) %in% names(s))) return(NA_real_)
    a <- s[[inicio]]; b <- s[[fin]]
    if (is.na(a) || is.na(b) || a <= 0) return(NA_real_)
    100 * (b / a - 1)
}

.NUM_PAL <- c(un = 1, uno = 1, dos = 2, tres = 3, cuatro = 4, cinco = 5,
    seis = 6, siete = 7, ocho = 8, nueve = 9, diez = 10, once = 11, doce = 12)

#' Año de inicio de una variación: un año explícito distinto del final, o
#' «en los N años» contados desde el año de la frase
#' @return list(inicio, fin, supuesto) o `NULL` si no se puede saber
#' @export
inicio_variacion <- function(comparacion, literal, anio_fin, anio_frase) {
    t <- tolower(paste(comparacion, literal))
    ys <- as.integer(regmatches(t, gregexpr("\\b(19|20)\\d{2}\\b", t))[[1]])
    ys <- unique(ys[ys != anio_fin])
    if (length(ys) == 1 && ys < anio_fin)
        return(list(inicio = ys, fin = anio_fin, supuesto = ""))
    m <- regmatches(t, regexpr(paste0("\\b(\\d{1,2}|", paste(names(.NUM_PAL),
        collapse = "|"), ") a[ñn]os\\b"), t))
    if (length(m)) {
        n <- sub(" a[ñn]os", "", m)
        n <- if (grepl("^\\d+$", n)) as.integer(n) else .NUM_PAL[[n]]
        return(list(inicio = anio_frase - n, fin = anio_frase,
            supuesto = sprintf("«%s»: fin = año de la frase", m)))
    }
    NULL
}

.FG_MES <- c(enero = 1, febrero = 2, marzo = 3, abril = 4, mayo = 5,
    junio = 6, julio = 7, agosto = 8, septiembre = 9, octubre = 10,
    noviembre = 11, diciembre = 12)
.FG_PRESENTE <- paste0("\\b(hoy|este a[ñn]o|ahora|actualmente|en la ",
    "actualidad|a d[íi]a de hoy|en estos momentos|actuales?)\\b")
.FG_REGLA <- "regla:ficha-generica-v1"

#' Palabras de subgrupo que NO admite cada serie (modelo/contraste/)
.fg_subgrupos <- function(f = file.path(.raiz(),
        "modelo/contraste/ficha_subgrupos.csv")) {
    x <- utils::read.csv(f, encoding = "UTF-8", stringsAsFactors = FALSE)
    stats::setNames(as.list(x$patron), x$clave)
}

#' Series archivadas que usa la regla (todo desde copias del acervo)
.fg_series <- function(con) {
    ultimo <- function(cond) DBI::dbGetQuery(con, paste0("SELECT d.id, ",
        "f.ruta_archivo r FROM acervo_documento d JOIN fuente f ON ",
        "f.id=d.fuente_id WHERE ", cond, " ORDER BY d.url DESC LIMIT 1"))
    ine_csv <- function(cond, filtro, col = "Total") {
        r <- ultimo(cond)
        x <- utils::read.csv2(r$r, encoding = "UTF-8", stringsAsFactors = FALSE,
            check.names = FALSE)
        x <- filtro(x)
        v <- x[[col]]  # read.csv2 ya convierte la coma decimal si puede
        if (is.character(v)) v <- as.numeric(sub(",", ".", gsub("\\.", "", v)))
        list(v = stats::setNames(v, x$Periodo), doc = r$id)
    }
    # JSON-stat de Eurostat -> data.frame con una columna por dimensión
    jstat <- function(ruta) {
        j <- jsonlite::fromJSON(ruta, simplifyVector = FALSE)
        id <- unlist(j$id); sz <- unlist(j$size)
        cat_ <- lapply(id, function(d) names(sort(unlist(
            j$dimension[[d]]$category$index))))
        names(cat_) <- id
        k <- as.integer(names(j$value))
        out <- data.frame(valor = as.numeric(unlist(j$value)))
        for (i in seq_along(id)) {
            div <- prod(sz[seq_len(i - 1) + 0][-seq_len(0)][seq_len(i - 1)])
            stride <- if (i == length(id)) 1 else prod(sz[(i + 1):length(id)])
            out[[id[i]]] <- cat_[[i]][(k %/% stride) %% sz[i] + 1]
        }
        out
    }
    euro_doc <- function(like) ultimo(paste0("d.url LIKE '%", like, "%'"))
    S <- list()
    smi <- .smi4_serie()
    S$smi <- list(v = stats::setNames(smi$euros_mes, smi$anio), nivel = "anio",
        unidad = c("euros", "euros_mes"), tipo = "nivel",
        doc = "modelo/contraste/smi_boe.csv")
    afi <- .techo_afi_serie(con)
    S$afi <- list(v = afi$serie, nivel = "mes", unidad = "personas",
        tipo = "nivel", doc = afi$doc)
    ipc <- ine_csv("d.url LIKE '%76134.csv#%'", function(x)
        x[x[[1]] == "Variación anual" & x[[2]] == "Índice general", ])
    names(ipc$v) <- sub("M", "-", names(ipc$v))
    S$ipc <- list(v = ipc$v, nivel = "mes", unidad = "porcentaje",
        tipo = "variacion", doc = ipc$doc)
    paro <- ine_csv("d.url LIKE '%65219.csv#%'", function(x)
        x[x[[1]] == "Total" & x[[2]] == "Ambos sexos", ])
    S$paro <- list(v = paro$v, nivel = "trim", unidad = "porcentaje",
        tipo = "cuota", doc = paro$doc)
    tp <- .tp_series(con)
    S$temp <- list(v = tp$q_total, nivel = "trim", unidad = "porcentaje",
        tipo = "cuota", doc = "INE EPA tablas 65977.. (Tempus)")
    # vivienda: IPV, variación anual, nacional, por tipo
    ipv <- function(g) ine_csv("d.url LIKE '%79563.csv#%'", function(x)
        x[x[[1]] == "Nacional" & x[[2]] == "" & x[[3]] == g &
            x[[4]] == "Variación anual", ], col = "Total")
    S$ipv_general <- c(list(nivel = "trim", unidad = "porcentaje",
        tipo = "variacion"), ipv("General"))
    S$ipv_nueva <- c(list(nivel = "trim", unidad = "porcentaje",
        tipo = "variacion"), ipv("Vivienda nueva"))
    S$ipv_usada <- c(list(nivel = "trim", unidad = "porcentaje",
        tipo = "variacion"), ipv("Vivienda segunda mano"))
    # alquiler: IPVA variación anual nacional (anual)
    r <- ultimo("d.url LIKE '%IPVA5016%'")
    j <- jsonlite::fromJSON(r$r, simplifyVector = FALSE)
    if (!is.null(j$COD)) j <- list(j)
    d <- j[[1]]$Data
    S$alquiler <- list(v = stats::setNames(vapply(d, function(z)
        if (is.null(z$Valor)) NA_real_ else as.numeric(z$Valor), 0),
        vapply(d, function(z) as.character(z$Anyo), "")), nivel = "anio",
        unidad = "porcentaje", tipo = "variacion", doc = r$id)
    # deuda y déficit (Eurostat, % del PIB)
    rq <- euro_doc("gov_10q_ggdebt")
    q <- jstat(rq$r)
    S$deuda_t <- list(v = stats::setNames(q$valor, sub("-Q", "T", q$time)),
        nivel = "trim", unidad = "porcentaje", tipo = "cuota", doc = rq$id)
    ra <- ultimo("d.url LIKE '%gov_10dd_edpt1%'")
    y <- jstat(ra$r)
    S$deuda_a <- list(v = stats::setNames(y$valor[y$na_item == "GD"],
        y$time[y$na_item == "GD"]), nivel = "anio", unidad = "porcentaje",
        tipo = "cuota", doc = ra$id)
    S$deficit_a <- list(v = stats::setNames(-y$valor[y$na_item == "B9"],
        y$time[y$na_item == "B9"]), nivel = "anio", unidad = "porcentaje",
        tipo = "cuota", doc = ra$id)
    # padrón: suma de municipios, 1 de enero (tabla 29005)
    pr <- ultimo("d.url LIKE '%29005.csv#%'")
    pp <- utils::read.csv2(pr$r, encoding = "UTF-8", stringsAsFactors = FALSE,
        check.names = FALSE)
    pp <- pp[pp$Sexo == "Total" & grepl("^\\d{5} ", pp$Municipios), ]
    if (is.character(pp$Total))
        pp$Total <- as.numeric(gsub("\\.", "", pp$Total))
    S$padron <- list(v = tapply(pp$Total, pp$Periodo, sum, na.rm = TRUE),
        nivel = "anio", unidad = "personas", tipo = "nivel", doc = pr$id)
    # generación eléctrica: cuota renovable anual (REE balance, años completos)
    rr <- DBI::dbGetQuery(con, paste0("SELECT d.id, f.ruta_archivo r FROM ",
        "acervo_documento d JOIN fuente f ON f.id=d.fuente_id WHERE ",
        "d.url LIKE ",
        "'%balance-electrico%' GROUP BY substr(d.url,1,200)"))
    ren <- list(); tot <- list()
    for (k in seq_len(nrow(rr))) {
        js <- jsonlite::fromJSON(rr$r[k], simplifyVector = FALSE)
        for (g in js$included) {
            gt <- g$attributes$title
            if (!gt %in% c("Renovable", "No-Renovable")) next
            for (c_ in g$attributes$content) for (v in c_$attributes$values) {
                an <- substr(v$datetime, 1, 4); m <- substr(v$datetime, 6, 7)
                key <- paste(an, m)
                if (gt == "Renovable")
                    ren[[key]] <- (ren[[key]] %||% 0) + v$value
                tot[[key]] <- (tot[[key]] %||% 0) + v$value
            }
        }
    }
    kk <- names(tot)
    an <- substr(kk, 1, 4)
    compl <- names(which(table(an) == 12))
    S$renov <- list(v = stats::setNames(vapply(compl, function(y) 100 *
        sum(unlist(ren[kk[an == y]])) /
        sum(unlist(tot[kk[an == y]])), 0), compl),
        nivel = "anio", unidad = "porcentaje", tipo = "cuota",
        doc = "REE balance eléctrico (apidatos)")


    rp <- ultimo(paste0("d.url LIKE '%nama_10_gdp%CLV_PCH_PRE%' AND ",
        "d.url LIKE '%sinceTimePeriod=2005%'"))
    pa <- .eurostat_leer(rp$r)
    S$pib <- list(v = stats::setNames(pa$valor, pa$time), nivel = "anio",
        unidad = "porcentaje", tipo = "variacion", doc = rp$id)
    ra_ <- ultimo("d.url LIKE '%Cuadros_estadisticos_series_es_es%'")
    ax <- suppressMessages(as.data.frame(readxl::read_excel(ra_$r,
        sheet = "Ingresos tributarios", col_names = FALSE, col_types = "text")))
    ax <- ax[grepl("^(19|20)\\d\\d$", ax[[1]]) & grepl("^\\d+$", ax[[2]]), ]
    tot_m <- suppressWarnings(as.numeric(ax[[7]]))  # miles de euros
    cnt <- table(ax[[1]][!is.na(tot_m)])
    ra_v <- tapply(tot_m, ax[[1]], sum)
    ra_v <- ra_v[names(ra_v) %in% names(cnt)[cnt == 12]] / 1e3  # M euros
    S$recaud <- list(v = ra_v, nivel = "anio", unidad = c("euros",
        "millones_euros"), tipo = "nivel", doc = ra_$id)
    # pensionistas (personas) y pensiones: última instantánea archivada
    pt <- ultimo("d.url LIKE '%PTAS%'")
    px <- suppressMessages(as.data.frame(readxl::read_excel(pt$r,
        sheet = "Resumen de datos", col_names = FALSE, col_types = "text")))
    px <- px[rowSums(!is.na(px)) > 0, colSums(!is.na(px)) > 0]
    ym <- sub(".*PTAS(\\d{4})(\\d{2}).*", "\\1-\\2", DBI::dbGetQuery(con,
        paste0("SELECT url FROM acervo_documento WHERE id='", pt$id,
        "'"))$url)
    S$pensionistas <- list(v = stats::setNames(as.numeric(
        px[which(px[[1]] == "Número de pensionistas"), 2]), ym), nivel = "mes",
        unidad = "personas", tipo = "nivel", doc = pt$id, instantanea = TRUE)
    S$pensiones_n <- list(v = stats::setNames(as.numeric(
        px[which(px[[1]] == "Número de pensiones"), 2]), ym), nivel = "mes",
        unidad = c("pensiones"), tipo = "nivel", doc = pt$id,
        instantanea = TRUE)
    # nuclear: cuota anual de la generación (REE balance)
    nuc <- list(); gen <- list()
    for (k in seq_len(nrow(rr))) {
        js <- jsonlite::fromJSON(rr$r[k], simplifyVector = FALSE)
        for (g in js$included) for (c_ in g$attributes$content) {
            ty <- c_$type
            if (!ty %in% c("Nuclear", "Generación renovable",
                "Generación no renovable")) next
            for (v in c_$attributes$values) {
                key <- paste(substr(v$datetime, 1, 4), substr(v$datetime, 6, 7))
                if (ty == "Nuclear") nuc[[key]] <- (nuc[[key]] %||% 0) + v$value
                else gen[[key]] <- (gen[[key]] %||% 0) + v$value
            }
        }
    }
    kk <- names(gen); an <- substr(kk, 1, 4)
    compl <- names(which(table(an) == 12))
    S$nuclear <- list(v = stats::setNames(vapply(compl, function(y) 100 *
        sum(unlist(nuc[kk[an == y]])) /
        sum(unlist(gen[kk[an == y]])), 0), compl),
        nivel = "anio", unidad = "porcentaje", tipo = "cuota",
        doc = "REE balance eléctrico (apidatos)")

    S
}

.fg_ser <- function(ind, lit, SUB) {
    l <- tolower(lit)
    switch(ind,
        "salario mínimo" = list(s = "smi", sub = SUB$smi),
        "afiliación a la Seguridad Social" = list(s = "afi", sub = SUB$afi),
        "IPC e inflación" = list(s = "ipc", sub = SUB$ipc),
        "paro EPA" = list(s = "paro", sub = SUB$paro),
        "temporalidad (asalariados con contrato temporal)" =
            list(s = "temp", sub = SUB$temp),
        "vivienda" = list(s = if (grepl("segunda mano|usada", l))
            "ipv_usada" else if (grepl("vivienda nueva|obra nueva", l))
            "ipv_nueva" else "ipv_general", sub = SUB$viv),
        "alquiler (variación anual)" = list(s = "alquiler", sub = SUB$alq),
        "deuda y déficit" = list(s = if (grepl("d[ée]ficit", l)) "deficit_a"
            else "deuda", sub = if (grepl("d[ée]ficit", l)) SUB$deficit
            else SUB$deuda),
        "población y migración" = list(s = "padron", sub = SUB$pad),
        "población de origen extranjero" = NULL,
        "PIB y crecimiento" = list(s = "pib", sub = paste0("per c[áa]pita|",
            "regional|potencial|d[ée]ficit|deuda|defensa|gasto|inversi")),
        "recaudación tributaria" = list(s = "recaud", sub = paste0("irpf|",
            "iva|sociedades|banca|energ|tasa|multa|cotizacion|autonom|",
            "comunidad|ayuntamiento|municip|ccaa|fraude|lucha")),
        "pensiones" = if (grepl("pensionista|personas", l))
            list(s = "pensionistas", sub = SUB$pens)
            else NULL,
        "generación eléctrica (renovables y otras)" = if (grepl("nuclear", l))
            list(s = "nuclear", sub = SUB$nuc)
            else list(s = "renov", sub = SUB$ren),
        NULL)
}

# ¿qué dice la frase del periodo? año/mes/trimestre explícitos

.fg_periodo_explicito <- function(lit, per) {
    l <- tolower(lit)
    anio <- regmatches(l, gregexpr("\\b(19|20)\\d{2}\\b", l))[[1]]
    mes <- names(.FG_MES)[vapply(names(.FG_MES), function(m)
        grepl(paste0("\\b", m,
        "\\b"), l), NA)]
    trim <- grepl("trimestre|\\bt[1-4]\\b", l)
    list(anio = anio, mes = mes, trim = trim,
        cierre = grepl("diciembre|finaliza|cierra|cierre|termin[óo]|acab[óo]",
            l))
}



.fg_resolver <- function(z, S, terr, SUB, relajado = FALSE) {
    f <- z$ficha
    r <- list(id = z$id, muestra = z$muestra, estado = NA_character_,
        bloqueo = "", motivo = "", serie = "", periodo = "", oficial = NA_real_,
        dicho = NA_real_, supuestos = "", doc = "", desacuerdo = FALSE)
    blo <- function(m) { r$bloqueo <<- m; r }
    fe <- ficha_entrada(f)
    if (!fe$ok) return(blo(fe$motivo))
    sr <- .fg_ser(fe$indicador, z$literal, SUB)
    if (is.null(sr)) return(blo(if (fe$indicador == "otro")
        "indicador «otro»" else "indicador sin serie cargada"))
    s <- S[[if (sr$s == "deuda") "deuda_a" else sr$s]]
    lit <- z$literal
    if (sr$s == "afi" && grepl("desestacionaliz", tolower(lit)))
        return(blo("afiliación desestacionalizada: serie no cargada"))
    if (!fe$ambito %in% c("espana", "estado"))
        return(blo(paste0("ámbito ", fe$ambito)))
    am <- .res_ambito(lit, terr)
    if (!am$tipo %in% c("sin", "estado"))
        return(blo(paste0("ámbito del texto: ", am$tipo)))
    # subgrupo: solo en el entorno de la cifra (70 antes, 15 después)
    pos <- regexpr(tolower(f$cifra_literal %||% ""), tolower(lit),
        fixed = TRUE)
    ent <- if (pos > 0) substr(tolower(lit), max(1, pos - 70),
        pos + nchar(f$cifra_literal) + 15) else tolower(lit)
    if (grepl(sr$sub, ent, perl = TRUE))
        return(blo("subgrupo o sector en el texto"))
    if (fe$subtipo %in% c("porcentaje_sobre_otro"))
        return(blo("cuota sobre otro total"))
    cmp <- f$comparacion %||% ""
    if (fe$subtipo == "variacion" && fe$unidad != "porcentaje")
        return(blo("variación absoluta entre periodos (no es un nivel)"))
    fanio <- as.integer(substr(z$fecha, 1, 4))
    pe <- .fg_periodo_explicito(lit, f$periodo)
    per <- f$periodo
    pres <- grepl(.FG_PRESENTE, tolower(lit), perl = TRUE)
    # variación pedida (frase afirma una variación)
    var_pedida <- fe$subtipo == "variacion" && fe$unidad == "porcentaje"
    inicio <- NULL
    if (var_pedida && s$tipo == "variacion" && nzchar(cmp) &&
        grepl("desde|acumulad|respecto|durante|mandato|a[ñn]os|marzo|mes",
            tolower(cmp)))
        return(blo("variación acumulada entre periodos (serie interanual)"))
    # periodo (regla 5: nunca el inventado por el modelo)
    anio_f <- if (grepl("^\\d{4}", per)) as.integer(substr(per, 1, 4)) else NA
    if (var_pedida && s$tipo == "nivel") {
        inicio <- inicio_variacion(cmp, lit, if (is.na(anio_f)) fanio else
            anio_f, fanio)
        if (is.null(inicio))
            return(blo("variación entre periodos sin inicio explícito"))
        if (nzchar(inicio$supuesto)) r$supuestos <- inicio$supuesto
        per <- as.character(inicio$fin)
        anio_f <- inicio$fin
    } else {
        explicito <- !is.na(anio_f) && (as.character(anio_f) %in% pe$anio ||
            (grepl("-|T", per) && (length(pe$mes) > 0 || pe$trim)))
        if (!explicito) {
            if (relajado && !is.na(anio_f)) {
                r$supuestos <- "periodo de la ficha (no explícito en el texto)"
            } else if (pres) {
                # último dato ya publicado en la fecha de la pieza
                fd <- as.Date(z$fecha)
                mm <- as.integer(substr(z$fecha, 6, 7))
                per <- if (s$nivel == "mes") format(seq(fd, by = "-1 month",
                    length.out = 3)[if (as.integer(substr(z$fecha, 9, 10)) >=
                    16 || sr$s == "afi") 2 else 3], "%Y-%m") else
                    if (s$nivel == "trim") {
                        q <- (mm - 1) %/% 3 + 1 - 1 - (mm %% 3 == 1)
                        if (q < 1) paste0(fanio - 1, "T", 4 + q) else
                            paste0(fanio, "T", q)
                    } else as.character(fanio)
                anio_f <- as.integer(substr(per, 1, 4))
                r$supuestos <- paste0("periodo: último dato publicado en la ",
                    "fecha de la pieza (verbo de presente): ", per)
            } else if (isTRUE(s$instantanea) &&
                any(abs(as.numeric(as.Date(paste0(names(s$v), "-01")) -
                    as.Date(z$fecha))) <= 75)) {
                per <- names(s$v)[which.min(abs(as.numeric(as.Date(paste0(
                    names(s$v), "-01")) - as.Date(z$fecha))))]
                anio_f <- as.integer(substr(per, 1, 4))
                r$supuestos <- paste0("instantánea más próxima a la pieza (",
                    "≤ 2 meses): ", per)
            } else return(blo("periodo no explícito en el texto"))
        }
    }
    anio <- as.character(anio_f)
    if (anio_f > fanio) return(blo("periodo posterior a la frase"))
    # flujos del año en curso al decirse: previsión, no dato
    if (sr$s %in% c("pib", "recaud") && anio_f == fanio &&
        as.integer(substr(z$fecha, 6, 7)) < 12)
        return(blo("año en curso al decirse (previsión)"))
    k <- switch(s$nivel,
        anio = if (grepl("^\\d{4}$", per)) per else NA,
        mes = if (grepl("^\\d{4}-\\d{2}$", per)) per else if (
            grepl("^\\d{4}$", per) && pe$cierre) paste0(per, "-12") else NA,
        trim = if (grepl("^\\d{4}T[1-4]$", per)) per else if (
            grepl("^\\d{4}$", per) && pe$cierre) paste0(per, "T4") else NA)
    if (sr$s == "deuda") {
        s <- if (grepl("T", per)) S$deuda_t else S$deuda_a
        k <- per
    }
    if (is.na(k)) return(blo("periodo más fino o más grueso que la serie"))
    if (!k %in% names(s$v) || is.na(s$v[[k]]))
        return(blo("periodo fuera de la serie"))
    of <- unname(s$v[[k]])
    r$serie <- sr$s; r$periodo <- k; r$oficial <- of; r$doc <- s$doc
    dicho <- fe$valor
    if (sr$s == "recaud") {
        dicho <- if (fe$unidad == "euros") dicho / 1e6 else dicho
        r$supuestos <- paste(r$supuestos, "oficial en millones de euros")
    }
    r$dicho <- dicho
    # pensiones (nº de pensiones) contadas como personas: otra magnitud
    if (sr$s == "pensionistas" && grepl("pensiones", ent) &&
        !grepl("pensionistas", ent)) {
        pn <- S$pensiones_n$v[[k]]
        r$estado <- "otra_magnitud"
        r$oficial <- pn
        r$motivo <- sprintf(paste0("La frase cuenta pensiones en personas: ",
            "hay %s pensiones y %s pensionistas (magnitudes distintas)."),
            format(round(pn), big.mark = ".", decimal.mark = ","),
            format(round(of), big.mark = ".", decimal.mark = ","))
        return(r)
    }
    # SMI anunciado o aprobado, aún no vigente
    if (sr$s == "smi" && fe$unidad %in% c("euros", "euros_mes") &&
        dicho > of && grepl(paste0("anunci|aprob|acord|sube a|subir[áa] a|",
        "va a subir|se fija|fijar"), ent))
        return(blo("SMI anunciado o aprobado, aún no vigente"))
    # variación acumulada sobre una serie de niveles
    if (!is.null(inicio)) {
        ki <- as.character(inicio$inicio)
        vv <- variacion_pct(s$v, ki, k)
        if (is.na(vv)) return(blo("inicio de la variación fuera de la serie"))
        r$oficial <- vv; r$periodo <- paste0(ki, "→", k)
        cm <- tolerancia_cuota(fe$valor, vv, aprox = grepl(.TOL_APROX, lit,
            perl = TRUE))
        r$motivo <- paste0("Variación oficial ", ki, "→", k, ": ",
            format(round(vv, 1), decimal.mark = ","), " %. ", cm$texto)
        if (cm$ok) r$estado <- "coincide" else {
            r$desacuerdo <- TRUE
            r$bloqueo <- "desacuerdo_bloqueado (no_coincide no se emite)"
        }
        return(r)
    }
    if (!fe$unidad %in% s$unidad) {
        if (fe$unidad == "porcentaje" && s$tipo == "nivel" &&
            fe$subtipo == "variacion") {
            r$estado <- "otra_magnitud"
            r$motivo <- paste0("la frase da una variación; la serie ",
                "cargada es un nivel")
            return(r)
        }
        r$bloqueo <- paste0("unidad «", fe$unidad, "» sin serie en esa unidad")
        return(r)
    }
    if (s$tipo != "nivel" && fe$subtipo == "total" && fe$unidad == "porcentaje"
        && s$tipo == "variacion" &&
        !grepl("inflaci|ipc|precio|sub|crec|alquiler",
            tolower(lit)))
        return(blo("cifra % sin variación explícita en una serie de variación"))
    if (of <= 0) return(blo("valor oficial no positivo"))
    # cota (por debajo de, más de…) o tolerancia común
    cota <- cota_cumple(dicho, of, f$aproximacion, lit)
    if (!is.na(cota)) {
        r$motivo <- sprintf("Cota «%s»: oficial %s frente a %s.",
            cota_ficha(f$aproximacion, lit), format(round(of, 2),
            decimal.mark = ","), format(dicho, decimal.mark = ","))
        if (cota) r$estado <- "coincide" else {
            r$desacuerdo <- TRUE
            r$bloqueo <- "desacuerdo_bloqueado (no_coincide no se emite)"
        }
        return(r)
    }
    cm <- if (s$tipo == "cuota") tolerancia_cuota(dicho, of,
        aprox = grepl(.TOL_APROX, ent, perl = TRUE)) else
        tolerancia_comparar(dicho, of, ent)
    r$motivo <- if (s$tipo == "cuota") cm$texto else cm$motivo
    if (cm$ok) r$estado <- "coincide" else {
        r$desacuerdo <- TRUE
        r$bloqueo <- "desacuerdo_bloqueado (no_coincide no se emite)"
    }
    r
}

#' Documento archivado (`acervo_documento`) de una serie y un periodo
#' @return id `aco_…` o `NA` si no hay uno concreto
.fg_documento <- function(con, serie, periodo, doc) {
    if (grepl("^aco_", doc %||% "")) return(doc)
    anio <- as.integer(sub("^.*?(\\d{4}).*$", "\\1", sub("^.*→", "", periodo)))
    if (serie == "smi") {
        h <- .smi4_serie()
        b <- h$boe_id[match(anio, h$anio)]
        if (is.na(b)) return(NA_character_)
        d <- DBI::dbGetQuery(con, "SELECT id FROM acervo_documento WHERE
            url LIKE ?", params = list(paste0("%id=", b)))
        return(if (nrow(d)) d$id[1] else NA_character_)
    }
    if (serie %in% c("renov", "nuclear")) {
        d <- DBI::dbGetQuery(con, "SELECT id, url FROM acervo_documento
            WHERE url LIKE '%balance-electrico%'")
        a <- as.integer(sub(".*start_date=(\\d{4}).*", "\\1", d$url))
        b <- as.integer(sub(".*end_date=(\\d{4}).*", "\\1", d$url))
        i <- which(a <= anio & anio <= b)
        return(if (length(i)) d$id[i[1]] else NA_character_)
    }
    NA_character_
}

.FG_CLAVE <- c(smi = "boe_smi", afi = "seg_afiliacion", ipc = "ine_ipc",
    paro = "ine_epa", temp = "ine_epa", ipv_general = "ine_ipv",
    ipv_nueva = "ine_ipv", ipv_usada = "ine_ipv", alquiler = "ine_ipva",
    deuda = "eurostat_deuda_deficit", deficit_a = "eurostat_deuda_deficit",
    padron = "ine_padron", renov = "ree_generacion",
    nuclear = "ree_generacion", pib = "eurostat_crecimiento_pib",
    recaud = "aeat_recaudacion", pensionistas = "seg_pensiones",
    pensiones_n = "seg_pensiones")

#' Contrastar fichas con las series archivadas (regla:ficha-generica-v1)
#'
#' No escribe: devuelve una fila por ficha con `estado` (`coincide`,
#' `otra_magnitud` o `NA`), el motivo, la serie (clave de
#' `modelo/fuentes/series.csv`), el periodo, el valor oficial, el
#' `documento_id` y la nota «porque…». `no_coincide` no se emite: los
#' desacuerdos van con `desacuerdo = TRUE`. Con `relajado = TRUE` se acepta
#' el periodo de la ficha aunque la frase no lo diga (solo para medir).
#' @param fichas lista de `ficha_leer()`
#' @export
contraste_ficha_generica <- function(con, fichas, relajado = FALSE) {
    S <- .fg_series(con)
    terr <- .res_territorios()
    SUB <- .fg_subgrupos()
    res <- lapply(fichas, .fg_resolver, S = S, terr = terr, SUB = SUB,
        relajado = relajado)
    o <- do.call(rbind, lapply(res, as.data.frame, stringsAsFactors = FALSE))
    o$serie_clave <- unname(.FG_CLAVE[o$serie])
    o$documento_id <- mapply(function(s, p, d)
        if (nzchar(s)) .fg_documento(con, s, p, d) else NA_character_,
        o$serie, o$periodo, o$doc)
    o$nota <- ifelse(is.na(o$estado) & !o$desacuerdo, NA_character_, paste0(
        "Contraste por ficha (", .FG_REGLA, "; la ficha la extrae un modelo, ",
        "sin verificar por una persona). Serie «", o$serie_clave,
        "», periodo ", o$periodo, ": oficial ",
        format(round(o$oficial, 2), decimal.mark = ",", big.mark = ".",
            scientific = FALSE, trim = TRUE),
        ", dicho ", format(o$dicho, decimal.mark = ",", big.mark = ".",
            scientific = FALSE, trim = TRUE),
        ". ", o$motivo, ifelse(nzchar(o$supuestos),
            paste0(" Supuesto: ", o$supuestos, "."), "")))
    o
}

#' Escribir en `afirmacion` los `coincide` de `contraste_ficha_generica()`
#'
#' Pasa cada fila por la puerta común (cita de tercero), guarda antes una
#' copia TSV de las filas afectadas y escribe en una transacción: estado,
#' documento y nota, con `contrastado_por = regla:ficha-generica-v1` y sin
#' `verificado_por`. Solo toca filas pendientes sin contraste previo.
#' @param o resultado de `contraste_ficha_generica()`
#' @param copia ruta del TSV de la copia previa
#' @param excluir ids que no se escriben (revisión previa)
#' @param estados estados de `o` que se escriben (por defecto `coincide`)
#' @return data.frame con las filas escritas; `attr(, "puerta")`, las caídas
#' @export
ficha_generica_escribir <- function(con, o, copia, excluir = character(),
        estados = "coincide") {
    ok <- o[!is.na(o$estado) & o$estado %in% estados &
        !is.na(o$documento_id) & !o$id %in% excluir, ]
    caen <- character()
    for (i in seq_len(nrow(ok))) {
        p <- .puerta_contraste(con, ok$id[i], ok$estado[i],
            .FG_REGLA)
        if (!is.null(p)) caen <- c(caen, ok$id[i])
    }
    ok <- ok[!ok$id %in% caen, ]
    if (!nrow(ok)) return(invisible(ok))
    ph <- paste(rep("?", nrow(ok)), collapse = ",")
    previa <- DBI::dbGetQuery(con, paste0("SELECT * FROM afirmacion WHERE id ",
        "IN (", ph, ")"), params = as.list(ok$id))
    utils::write.table(previa, copia, sep = "\t", quote = FALSE,
        row.names = FALSE)
    DBI::dbExecute(con, "PRAGMA busy_timeout=300000")
    DBI::dbBegin(con)
    n <- 0L
    for (i in seq_len(nrow(ok))) {
        n <- n + DBI::dbExecute(con, paste0("UPDATE afirmacion SET estado = ",
            "?, documento_id = ?, nota_contraste = ?, ",
            "contrastado_por = ? WHERE id = ? AND estado = 'pendiente' AND ",
            "contrastado_por IS NULL AND verificado_por IS NULL"),
            params = list(ok$estado[i], ok$documento_id[i], ok$nota[i],
                .FG_REGLA, ok$id[i]))
    }
    if (n != nrow(ok)) {
        DBI::dbRollback(con)
        stop("filas escritas ", n, " distinto de ", nrow(ok), ": revertido")
    }
    DBI::dbCommit(con)
    attr(ok, "puerta") <- caen
    ok
}
