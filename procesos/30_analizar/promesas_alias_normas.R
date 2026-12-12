# Alias de normas para promesas_sin_realizar() (2026-12-12; asistente:claude)
# Entrada: modelo/promesas/normas_alias_candidatas.csv (clave, alias, ini, q).
# 1. Cuenta cuántas promesas «no medible» de partidos de Gobierno nombran cada
#    norma (psr_alias: el nombre, no el tema); solo siguen las que aparecen.
# 2. Resuelve su BOE-A-… con la API de datos abiertos del BOE (búsqueda por
#    número oficial, título que empiece por `ini`), con pausa de 2 s y el
#    User-Agent del proyecto; archiva el análisis consolidado (sha256).
# 3. Escribe modelo/promesas/normas_alias.csv.
# Uso: Rscript procesos/30_analizar/promesas_alias_normas.R [--sin-red]
suppressMessages(devtools::load_all(quiet = TRUE))
red <- !"--sin-red" %in% commandArgs(TRUE)
dir <- "fuentes/PROGRAMAS/normas_alias"
dir.create(dir, showWarnings = FALSE, recursive = TRUE)
ua <- "realidad-proyecto/0.1 (investigacion)"
api <- "https://www.boe.es/datosabiertos/api/legislacion-consolidada"
con <- DBI::dbConnect(RSQLite::SQLite(), "data/realidad.sqlite",
    flags = RSQLite::SQLITE_RO)
gob <- programas_gobiernos(con)
d <- utils::read.csv("data/promesas/desenlace/desenlace.csv",
    stringsAsFactors = FALSE, na.strings = "", encoding = "UTF-8")
p <- DBI::dbGetQuery(con, "SELECT q.id, q.frase, e.legislatura, e.siglas
    FROM programa_promesa q JOIN programa_electoral e ON e.id = q.programa_id")
x <- merge(d[d$origen == "programa" & d$desenlace == "no_medible", c("id")],
    p, by.x = 1, by.y = "id")
x <- p[p$id %in% d$id[d$origen == "programa" & d$desenlace == "no_medible" &
    !grepl("no gobern|no form", d$motivo_d)], ]
x <- x[paste(x$legislatura, x$siglas) %in% paste(gob$legislatura[!is.na(
    gob$desde)], gob$siglas[!is.na(gob$desde)]), ]
f <- gsub("\\s+", " ", x$frase)
cand <- utils::read.csv("modelo/promesas/normas_alias_candidatas.csv",
    stringsAsFactors = FALSE, encoding = "UTF-8")
# la cita por número (Ley 27/2013) es un nombre exacto: se añade a cada
# candidata con número y se buscan las citas que el diccionario no trae
num_alias <- function(n) {
    z <- strsplit(n, "/")[[1]]
    sprintf("(ley|decreto|\\bRDL?|\\bLO)[^0-9/]{0,25}%s\\s*/\\s*%s", z[1],
        z[2])
}
tn <- grepl("\\d+/\\d{4}", cand$ini)
cand$alias[tn] <- paste0(cand$alias[tn], "|", vapply(sub("^.*?(\\d+/\\d{4}).*$",
    "\\1", cand$ini[tn]), num_alias, ""))
cit <- regmatches(f, gregexpr(paste0("(?i)(ley(\\s+org[aá]nica)?|",
    "real\\s+decreto(-ley|\\s+legislativo)?|\\bRDL?|\\bLO)\\s+\\d+\\s*/",
    "\\s*\\d{4}"), f,
    perl = TRUE))
cit <- unique(tolower(gsub("\\s+", " ", unlist(cit))))
cit <- cit[!vapply(cit, function(z) any(grepl(sub("^.*?(\\d+/\\d{4}).*$",
    "\\1", z), cand$ini, fixed = TRUE)), TRUE)]
if (length(cit)) {
    nn <- sub("^.*?(\\d+/\\d{4}).*$", "\\1", cit)
    pre <- ifelse(grepl("^ley org", cit), "Ley Orgánica",
        ifelse(grepl("^(rdl|real decreto-ley)", cit), "Real Decreto-ley",
        ifelse(grepl("^real decreto leg", cit), "Real Decreto Legislativo",
        ifelse(grepl("^(rd|real decreto)", cit), "Real Decreto",
        ifelse(grepl("^lo", cit), "Ley Orgánica", "Ley")))))
    cand <- rbind(cand[, c("clave", "alias", "ini", "q")], data.frame(
        clave = paste("Cita", nn), alias = vapply(nn, num_alias, ""),
        ini = paste(pre, nn), q = sprintf("numero_oficial:\"%s\"", nn),
        stringsAsFactors = FALSE))
}
cand$n_promesas <- vapply(cand$alias, function(a) sum(grepl(psr_alias(a), f,
    perl = TRUE)), 1L)
cat("promesas de Gobierno no medibles:", nrow(x), "\n")
cat("candidatas:", nrow(cand), "con alguna promesa:",
    sum(cand$n_promesas > 0), "\n")
cand <- cand[cand$n_promesas > 0, ]
get <- function(url, ...) {
    Sys.sleep(2)
    httr2::request(url) |> httr2::req_user_agent(ua) |>
        httr2::req_url_query(...) |>
        httr2::req_headers(Accept = "application/json") |>
        httr2::req_retry(max_tries = 2) |> httr2::req_perform()
}
out <- list()
for (i in seq_len(nrow(cand))) {
    if (!red) break
    r <- tryCatch(get(api, query = sprintf(
        "{\"query\":{\"query_string\":{\"query\":%s}}}",
        jsonlite::toJSON(cand$q[i], auto_unbox = TRUE)), limit = 50),
        error = function(e) NULL)
    if (is.null(r)) { message("sin respuesta: ", cand$clave[i]); next }
    j <- httr2::resp_body_json(r)$data
    if (!length(j) || !is.list(j[[1]])) {
        message("sin resultados: ", cand$clave[i])
        next
    }
    t <- vapply(j, function(z) z$titulo, "")
    est <- vapply(j, function(z) identical(z$ambito$codigo, "1"), TRUE)
    k <- which(startsWith(t, cand$ini[i]) & est)
    if (length(k) != 1) { message("no resuelta: ", cand$clave[i], " (",
        length(k), ")"); next }
    z <- j[[k]]
    id <- z$identificador
    m <- get(sprintf("%s/id/%s/metadatos", api, id))
    meta <- httr2::resp_body_string(m)
    der <- grepl("\"estatus_derogacion\":\\s*\"S\"", meta)
    an <- httr2::req_perform(httr2::req_headers(httr2::req_user_agent(
        httr2::request(sprintf("%s/id/%s/analisis", api, id)), ua),
        Accept = "application/xml"))
    Sys.sleep(2)
    fn <- file.path(dir, sprintf("%s_analisis_20261212.xml", id))
    writeBin(httr2::resp_body_raw(an), fn)
    out[[length(out) + 1]] <- data.frame(alias = cand$alias[i],
        boe_id = id, nombre = sub("\\.$", "", z$titulo), rango = z$rango$texto,
        fecha_publicacion = sub("(\\d{4})(\\d\\d)(\\d\\d)", "\\1-\\2-\\3",
        z$fecha_publicacion), derogada = der, n_promesas = cand$n_promesas[i],
        fuente = sprintf("https://www.boe.es/buscar/act.php?id=%s", id),
        autoria = "asistente:claude, sin verificar; 2026-12-12",
        stringsAsFactors = FALSE)
    message(i, "/", nrow(cand), " ", id, " ", substr(z$titulo, 1, 60))
}
if (length(out)) {
    r <- do.call(rbind, out)
    utils::write.csv(r, "modelo/promesas/normas_alias.csv", row.names = FALSE,
        fileEncoding = "UTF-8")
    fs <- list.files(dir, pattern = "xml$", full.names = TRUE)
    writeLines(sprintf("%s  %s", vapply(fs, function(z)
        digest::digest(z, "sha256", file = TRUE), ""), basename(fs)),
        file.path(dir, "manifiesto_sha256.txt"))
}
cat("FIN\n")
