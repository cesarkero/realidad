# Resolutor v3 (2026-12-13, sobre el v2: cota, variación, periodo, PIB, pensiones,
# recaudación y nuclear). Resolutor genérico v2 del piloto «ficha fija» (2026-12-13/14; regla de
# prueba `regla:ficha-generica-v1`, asistente:claude, sin verificar).
# ficha -> filtros (ámbito, subgrupo, periodo exacto) -> serie conectada ->
# valor oficial -> tolerancia_*(). Solo emite coincide y otra_magnitud; el
# desacuerdo se guarda como `desacuerdo_bloqueado`. Solo lectura: no escribe
# en la base ni descarga. Uso: Rscript piloto_ficha_fija_resolver2.R
#   <fichas.jsonl> <dir salida>; salida resolutor_v3[_relajado].csv
suppressMessages(devtools::load_all(quiet = TRUE))
a <- commandArgs(TRUE)
fichas <- ficha_leer(a[1])
D <- a[2]
con <- DBI::dbConnect(RSQLite::SQLite(), "data/realidad.sqlite",
    flags = RSQLite::SQLITE_RO)
.of_doc_ro <- function(con, organismo, url, titulo, serie, ext, pagina,
    pausa = 3) {
    p <- DBI::dbGetQuery(con, paste0("SELECT d.id FROM acervo_documento d ",
        "WHERE substr(d.url, 1, ?) = ? ORDER BY d.url DESC"),
        params = list(nchar(url) + 1L, paste0(url, "#")))
    if (!nrow(p)) stop("sin copia archivada de ", url)
    p$id[1]
}
assignInNamespace(".of_doc", .of_doc_ro, "realidad")

# ---- cargadores (todo desde copias archivadas) ----------------------------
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
if (is.character(pp$Total)) pp$Total <- as.numeric(gsub("\\.", "", pp$Total))
S$padron <- list(v = tapply(pp$Total, pp$Periodo, sum, na.rm = TRUE),
    nivel = "anio", unidad = "personas", tipo = "nivel", doc = pr$id)
# generación eléctrica: cuota renovable anual (REE balance, años completos)
rr <- DBI::dbGetQuery(con, paste0("SELECT d.id, f.ruta_archivo r FROM ",
    "acervo_documento d JOIN fuente f ON f.id=d.fuente_id WHERE d.url LIKE ",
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
            if (gt == "Renovable") ren[[key]] <- (ren[[key]] %||% 0) + v$value
            tot[[key]] <- (tot[[key]] %||% 0) + v$value
        }
    }
}
kk <- names(tot)
an <- substr(kk, 1, 4)
compl <- names(which(table(an) == 12))
S$renov <- list(v = stats::setNames(vapply(compl, function(y) 100 *
    sum(unlist(ren[kk[an == y]])) / sum(unlist(tot[kk[an == y]])), 0), compl),
    nivel = "anio", unidad = "porcentaje", tipo = "cuota",
    doc = "REE balance eléctrico (apidatos)")


# ---- series añadidas en v3 (todo desde copias archivadas) ------------------
dpib <- .of_doc(con, "Eurostat", sprintf("%s/%s?format=JSON&lang=EN&%s",
    .EUROSTAT, "nama_10_gdp",
    "geo=ES&na_item=B1GQ&unit=CLV_PCH_PRE&sinceTimePeriod=2005"), "", "",
    "json", "")
pa <- .eurostat_leer(.of_ruta(con, dpib))
S$pib <- list(v = stats::setNames(pa$valor, pa$time), nivel = "anio",
    unidad = "porcentaje", tipo = "variacion", doc = dpib)
ae <- .c2_aeat(con)
ra_ <- tapply(ae$m$total, ae$m$anyo, sum)  # miles de euros
cnt <- table(ae$m$anyo[!is.na(ae$m$total)])
ra_ <- ra_[names(ra_) %in% names(cnt)[cnt == 12]] / 1e3  # M euros
S$recaud <- list(v = ra_, nivel = "anio", unidad = c("euros",
    "millones_euros"), tipo = "nivel", doc = ae$doc)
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
    unidad = c("pensiones"), tipo = "nivel", doc = pt$id, instantanea = TRUE)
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
kk <- names(gen); an <- substr(kk, 1, 4); compl <- names(which(table(an) == 12))
S$nuclear <- list(v = stats::setNames(vapply(compl, function(y) 100 *
    sum(unlist(nuc[kk[an == y]])) / sum(unlist(gen[kk[an == y]])), 0), compl),
    nivel = "anio", unidad = "porcentaje", tipo = "cuota",
    doc = "REE balance eléctrico (apidatos)")

# ---- filtros de la frase --------------------------------------------------
terr <- .res_territorios()
.mes <- c(enero = 1, febrero = 2, marzo = 3, abril = 4, mayo = 5, junio = 6,
    julio = 7, agosto = 8, septiembre = 9, octubre = 10, noviembre = 11,
    diciembre = 12)
# indicador de la ficha -> serie(s) y palabras de subgrupo que NO admite
SUB <- list(
    ipc = "alimento|cesta|subyacente|vivienda|energ|electricidad|carburante|gasolina|grupo|transporte|servicio|medicament|pan |aceite|leche|huevo",
    paro = "juvenil|j[óo]venes|mujer|hombre|sector|extranjer|registrad|larga duraci[óo]n|menores|mayores",
    temp = "sector|p[úu]blic|privad|sanidad|educaci[óo]n|j[óo]venes|mujer|hombre|contrato|administraci|hosteler|construcci|agricultura|industria|servicios|docente|profesor|interin",
    afi = "extranjer|aut[óo]nom|reta|j[óo]venes|mujer|sector|r[ée]gimen|hosteler|construcci|agrari|hogar|pensionista|nuevos|regulariz|creado|creados|han aumentado|mayores|inmigrant",
    smi = "m[áa]s frecuente|medio|medi[ao]n|convenio|pensi[óo]n",
    pad = "extranjer|inmigra|nacid|migra|menores|mayores|edad|mujer|hombre|municipio|pueblo|ciudad|barrio|provincia|capital|rural|vac[íi]|cr[ée]dit|hog|hogares|alumn|padr[óo]n.*(de|en) [A-Z]",
    deuda = "comunidad|auton[óo]mic|hogar|familia|privad|externa|empresa|per c[áa]pita|cada espa|por habitante|ayuntamiento|municipal|local|seguridad social|banc|sanid|d[ée]ficit|proyecci|2050|2070",
    deficit = "comunidad|auton[óo]mic|seguridad social|primario|estructural|ayuntamiento|municipal|local",
    viv = "protegid|alquiler|precio medio|euros|m2|metro|hipotec|compraventa|oferta|portal|idealista|fotocasa|tasaci|ccaa|comunidad|madrid|barcelona|catalu|andaluc|provincia|ciudad|barrio|turistic|okupa|vac[íi]a|d[ée]ficit",
    alq = "portal|oferta|idealista|fotocasa|euros|metro|m2|madrid|barcelona|catalu|ccaa|comunidad|provincia|ciudad|barrio|nuevo contrato|turistic|vivienda en venta",
    ren = "solar|e[óo]lic|hidr[áa]ulic|nuclear|gas|carb[óo]n|ciclo|fotovolt|biomasa|d[íi]a|horas|ma[ñn]ana|tarde|semana|junio|mes de|abril|pico|momento|instant|fines|domingo|s[áa]bado|casi|nacional|mayor[ií]a|en espa")
# cuerpo de reglas por indicador de la ficha
SER <- function(ind, lit) {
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
            list(s = "pensionistas", sub = "viud|jubilad|no contributiva|m[íi]nim|futur|j[óo]venes|mujer|hombre")
            else NULL,
        "generación eléctrica (renovables y otras)" = if (grepl("nuclear", l))
            list(s = "nuclear", sub = sub("nuclear|", "", SUB$ren, fixed = TRUE))
            else list(s = "renov", sub = SUB$ren),
        NULL)
}

# ¿qué dice la frase del periodo? año/mes/trimestre explícitos
periodo_explicito <- function(lit, per) {
    l <- tolower(lit)
    anio <- regmatches(l, gregexpr("\\b(19|20)\\d{2}\\b", l))[[1]]
    mes <- names(.mes)[vapply(names(.mes), function(m) grepl(paste0("\\b", m,
        "\\b"), l), NA)]
    trim <- grepl("trimestre|\\bt[1-4]\\b", l)
    list(anio = anio, mes = mes, trim = trim,
        cierre = grepl("diciembre|finaliza|cierra|cierre|termin[óo]|acab[óo]",
            l))
}


PRESENTE <- paste0("\\b(hoy|este a[ñn]o|ahora|actualmente|en la actualidad|",
    "a d[íi]a de hoy|en estos momentos|actuales?)\\b")
resolver <- function(z) {
    f <- z$ficha
    r <- list(id = z$id, muestra = z$muestra, estado = NA_character_,
        bloqueo = "", motivo = "", serie = "", periodo = "", oficial = NA_real_,
        dicho = NA_real_, supuestos = "", doc = "", desacuerdo = FALSE)
    blo <- function(m) { r$bloqueo <<- m; r }
    fe <- ficha_entrada(f)
    if (!fe$ok) return(blo(fe$motivo))
    sr <- SER(fe$indicador, z$literal)
    if (is.null(sr)) return(blo(if (fe$indicador == "otro")
        "indicador «otro»" else "indicador sin serie cargada"))
    s <- S[[if (sr$s == "deuda") "deuda_a" else sr$s]]
    lit <- z$literal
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
    pe <- periodo_explicito(lit, f$periodo)
    per <- f$periodo
    pres <- grepl(PRESENTE, tolower(lit), perl = TRUE)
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
            if (nzchar(Sys.getenv("RELAX")) && !is.na(anio_f)) {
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
            r$motivo <- "la frase da una variación; la serie cargada es un nivel"
            return(r)
        }
        r$bloqueo <- paste0("unidad «", fe$unidad, "» sin serie en esa unidad")
        return(r)
    }
    if (s$tipo != "nivel" && fe$subtipo == "total" && fe$unidad == "porcentaje"
        && s$tipo == "variacion" && !grepl("inflaci|ipc|precio|sub|crec|alquiler",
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
utils::write.csv(do.call(rbind, lapply(names(S), function(n) data.frame(serie = n, periodo = names(S[[n]]$v), valor = unname(S[[n]]$v), doc = S[[n]]$doc))), file.path(D, "series_cargadas_v3.csv"), row.names = FALSE)
res <- lapply(fichas, resolver)
o <- do.call(rbind, lapply(res, as.data.frame, stringsAsFactors = FALSE))
utils::write.csv(o, file.path(D, if (nzchar(Sys.getenv("RELAX"))) "resolutor_v3_relajado.csv" else "resolutor_v3.csv"), row.names = FALSE)
cat("estados:\n"); print(table(o$estado, useNA = "ifany"))
cat("desacuerdos bloqueados:", sum(o$desacuerdo), "\n")
print(sort(table(o$bloqueo), decreasing = TRUE)[1:16])
