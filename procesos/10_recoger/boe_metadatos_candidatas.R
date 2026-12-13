# Metadatos (estatus_derogacion) de las normas BOE candidatas de promesas
# (2026-12-12). API abierta legislacion-consolidada: UA del proyecto, pausa de
# 2 s, archivo con sha256. Las que no son consolidadas (404) se anotan como
# tales. Uso: Rscript procesos/10_recoger/boe_metadatos_candidatas.R <cand.json>
a <- commandArgs(TRUE)
ua <- "realidad-proyecto/0.1 (investigacion)"
api <- "https://www.boe.es/datosabiertos/api/legislacion-consolidada"
dir <- "fuentes/BOE/metadatos"
dir.create(dir, showWarnings = FALSE, recursive = TRUE)
cand <- jsonlite::read_json(a[1])
ids <- unique(unlist(lapply(cand, function(v) vapply(Filter(function(c)
    c$src == "BOE", v), function(c) c$ref, ""))))
nc <- file.path(dir, "no_consolidadas.txt")
no <- if (file.exists(nc)) readLines(nc) else character()
for (id in ids) {
    fn <- file.path(dir, sprintf("%s_metadatos.json", id))
    if (file.exists(fn) || id %in% no) next
    Sys.sleep(2)
    r <- tryCatch(httr2::request(sprintf("%s/id/%s/metadatos", api, id)) |>
        httr2::req_user_agent(ua) |>
        httr2::req_headers(Accept = "application/json") |>
        httr2::req_error(is_error = function(r) FALSE) |>
        httr2::req_perform(), error = function(e) NULL)
    if (is.null(r)) { message("sin respuesta ", id); next }
    if (httr2::resp_status(r) != 200) { no <- c(no, id); next }
    writeBin(httr2::resp_body_raw(r), fn)
}
writeLines(sort(unique(no)), nc)
fs <- list.files(dir, pattern = "json$", full.names = TRUE)
writeLines(sprintf("%s  %s", vapply(fs, function(z) digest::digest(z,
    "sha256", file = TRUE), ""), basename(fs)),
    file.path(dir, "manifiesto_sha256.txt"))
cat(length(fs), "metadatos;", length(no), "no consolidadas\n")
