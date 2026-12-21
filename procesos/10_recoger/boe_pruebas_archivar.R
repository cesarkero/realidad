# Archiva en local (PDF + sha256, tabla fuente) las disposiciones del BOE que
# se citan como prueba en promesa_desenlace y aún no tienen copia
# (2026-12-21, usuario: «quiero tener las bases documentales consultadas»).
# La web sigue enlazando a boe.es; esto es la copia propia por si cambian.
# Uso: Rscript procesos/10_recoger/boe_pruebas_archivar.R [ids.txt ...]
#      (ids.txt opcionales: más identificadores BOE-A-..., uno por línea)
source("procesos/_params.R")
devtools::load_all(ROOT, quiet = TRUE)
dir <- file.path(DIR_RAW, "BOE", "disposiciones")
con <- db_conectar(DB_SQLITE)
on.exit(DBI::dbDisconnect(con))
DBI::dbExecute(con, "PRAGMA busy_timeout = 60000")
ids <- DBI::dbGetQuery(con, "SELECT DISTINCT evidencia_id id
    FROM promesa_desenlace WHERE evidencia_id LIKE 'BOE-%'")$id
for (f in commandArgs(TRUE)) ids <- c(ids, readLines(f))
ids <- unique(trimws(ids[grepl("^BOE-[A-Z]-[0-9]{4}-[0-9]+$", trimws(ids))]))
d <- DBI::dbGetQuery(con, paste0("SELECT b.* FROM boe_disposicion b
    WHERE b.identificador IN (", paste(rep("?", length(ids)), collapse = ","),
    ") AND b.url_pdf IS NOT NULL AND NOT EXISTS (SELECT 1 FROM fuente f
    WHERE f.url_original = b.url_html)"), params = as.list(ids))
message(length(ids), " identificadores · ", nrow(d), " por archivar · ",
    sum(!ids %in% DBI::dbGetQuery(con,
        "SELECT identificador FROM boe_disposicion")$identificador),
    " sin fila en boe_disposicion")
ok <- 0L
for (i in seq_len(nrow(d))) {
    r <- tryCatch(boe_registrar(con, d[i, ], dir), error = function(e) {
        message(d$identificador[i], ": ", conditionMessage(e))
        NA_character_
    })
    if (!is.na(r)) ok <- ok + 1L
    Sys.sleep(2)  # pausa entre peticiones a boe.es
}
# comprobación: cada fichero registrado existe y su sha256 coincide
f <- DBI::dbGetQuery(con, "SELECT ruta_archivo, sha256 FROM fuente
    WHERE ruta_archivo LIKE '%/BOE/disposiciones/%'")
mal <- f$ruta_archivo[!file.exists(f$ruta_archivo) | vapply(f$ruta_archivo,
    function(x) if (file.exists(x)) digest::digest(file = x,
        algo = "sha256") else "", "") != f$sha256]
message("archivadas ahora ", ok, " de ", nrow(d), " · en la carpeta ",
    nrow(f), " · con fallo de sha256 o sin fichero ", length(mal))
if (length(mal)) stop("revisar: ", paste(head(mal, 5), collapse = ", "))
