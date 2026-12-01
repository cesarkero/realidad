# =============================================================================
# wikidata_extracto.R  —  Lectura del extracto del volcado de Wikidata
#
# Wikidata prohíbe a los programas el SPARQL, la API y Special:EntityData en su
# robots.txt; lo permitido es el volcado completo de dumps.wikimedia.org. Los
# scripts procesos/10_recoger/wikidata_extraer.py y
# procesos/10_recoger/wikidata_extraer_entidades.py lo leen en
# flujo y dejan en fuentes/WIKIDATA/extracto/ (notas/plan_parentescos.md):
#   personas.jsonl.gz       humanos de España o con artículo en las Wikipedias
#                           de España, con sus declaraciones
#   entidades.jsonl.gz      lo que no son personas y el proyecto cita
#   etiquetas.tsv.gz        etiqueta y descripción de todos los elementos
#   humanos.tsv.gz          número de Wikipedias y sexo de todos los humanos
#   parentesco_ref.tsv.gz   parentescos de todos los humanos con referencias
# Los sha256 están en manifiesto.json y manifiesto_entidades.json.
# =============================================================================

.WD_EXTRACTO <- "fuentes/WIKIDATA/extracto"

.wd_ruta <- function(nombre, dir = .WD_EXTRACTO) {
    r <- file.path(dir, nombre)
    if (!file.exists(r))
        stop("Falta el extracto de Wikidata: ", r,
            " (ver procesos/10_recoger/wikidata_extraer.py)")
    r
}

# sha256 de un fichero del extracto, tomado de su manifiesto
.wd_sha <- function(nombre, dir = .WD_EXTRACTO) {
    for (m in c("manifiesto.json", "manifiesto_entidades.json",
        "manifiesto_obras.json")) {
        f <- file.path(dir, m)
        if (file.exists(f)) {
            s <- jsonlite::fromJSON(f)$sha256[[nombre]]
            if (!is.null(s)) return(s)
        }
    }
    NA_character_
}

# Tabla TSV comprimida del extracto, opcionalmente solo las filas cuya primera
# columna está en `qids` (se filtra con grep antes de leer: etiquetas.tsv.gz
# tiene 110 millones de filas).
.wd_tsv <- function(nombre, qids = NULL, dir = .WD_EXTRACTO) {
    r <- .wd_ruta(nombre, dir)
    cab <- strsplit(readLines(gzfile(r), n = 1), "\t")[[1]]
    if (is.null(qids)) {
        d <- data.table::fread(cmd = sprintf("zcat %s", shQuote(r)), sep = "\t",
            quote = "",
            colClasses = "character", na.strings = "", encoding = "UTF-8")
        return(as.data.frame(d))
    }
    qids <- unique(stats::na.omit(qids))
    if (!length(qids))
        return(stats::setNames(as.data.frame(matrix(character(0), 0,
            length(cab))), cab))
    pat <- tempfile(fileext = ".txt")
    on.exit(unlink(pat))
    writeLines(paste0(qids, "\t"), pat)
    lin <- system2("sh",
        c("-c", shQuote(sprintf("zcat %s | LC_ALL=C grep -F -f %s", shQuote(r),
            shQuote(pat)))),
        stdout = TRUE)
    if (!length(lin))
        return(stats::setNames(as.data.frame(matrix(character(0), 0,
            length(cab))), cab))
    d <- as.data.frame(data.table::fread(text = c(paste(cab, collapse = "\t"),
        lin), sep = "\t", quote = "",
        colClasses = "character", na.strings = "", encoding = "UTF-8"))
    d[d[[1]] %in% qids, , drop = FALSE]
}

# Etiqueta en español (o mul, o inglés) de cada QID
.wd_etiquetas <- function(qids) {
    e <- .wd_tsv("etiquetas.tsv.gz", qids)
    stats::setNames(e$etiqueta[match(qids, e$qid)], qids)
}

# Filtro jq sobre un JSONL del extracto; devuelve las líneas de salida
.wd_jq <- function(nombre, filtro, dir = .WD_EXTRACTO) {
    r <- .wd_ruta(nombre, dir)
    system2("sh",
        c("-c", shQuote(sprintf("zcat %s | jq -r %s", shQuote(r),
            shQuote(filtro)))), stdout = TRUE)
}

# Tablas planas de las personas (wikidata_tablas(), R/wikidata_tablas.R), leídas
# una vez por sesión
.wd_cache <- new.env(parent = emptyenv())
.wd_personas_nombres <- function(dir = .WD_EXTRACTO) {
    if (is.null(.wd_cache$nombres))
        .wd_cache$nombres <- .wd_tsv("personas_nombres.tsv.gz", dir = dir)
    .wd_cache$nombres
}
.wd_personas_decl <- function(dir = .WD_EXTRACTO) {
    if (is.null(.wd_cache$decl)) {
        d <- .wd_tsv("personas_decl.tsv.gz", dir = dir)
        d$dia <- grepl("^\\+?-?[0-9]{4}-[0-9]{2}-[0-9]{2}", d$valor) &
            !grepl("-00", substr(d$valor, 1, 11))
        # fechas como las daba SPARQL: sin «+» y con mes y día 01 si la
        # precisión es menor
        for (k in c("valor", "inicio", "fin"))
            d[[k]] <- sub("^([0-9]{4}-[0-9]{2})-00", "\\1-01",
                sub("^([0-9]{4})-00-00", "\\1-01-01", sub("^\\+", "", d[[k]])))
        .wd_cache$decl <- d
    }
    .wd_cache$decl
}
