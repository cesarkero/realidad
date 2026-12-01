# Carga los Diarios del Senado XII-XIV descargados por
# procesos/99_archivo/senado_diarios_bajar.py (sin pasar por
# senado_listar_diarios(), que hace HEAD cada segundo: el robots.txt del
# Senado pide Crawl-delay 60 s). Registra la fuente con sha256 y extrae
# turnos. Tarea larga:
#   systemd-run --user --collect --unit=realidad-tarea-senado-historico \
#     --nice=15 Rscript procesos/10_recoger/senado_cargar_historico.R
# (registro en fuentes/SENADO/carga_historico.log).
suppressMessages(devtools::load_all(here::here(), quiet = TRUE))
source(here::here("procesos", "_params.R"))
con <- db_conectar(DB_SQLITE)
DBI::dbExecute(con, "PRAGMA busy_timeout = 300000")
on.exit(DBI::dbDisconnect(con))
dir <- here::here("fuentes/SENADO/diarios")
f <- list.files(
    dir, pattern = "^DS_(P|DP)_1[2-4]_[0-9]+\\.PDF$", full.names = TRUE
)
for (ruta in f) {
    b <- basename(ruta)
    n <- as.integer(sub("^DS_[A-Z]+_([0-9]+)_.*$", "\\1", b))
    serie <- sub("^DS_([A-Z]+)_.*$", "\\1", b)
    leg <- as.character(utils::as.roman(n))
    url <- sprintf(
        "https://www.senado.es/legis%d/publicaciones/pdf/senado/ds/%s", n, b
    )
    r <- NULL
    for (i in 1:6) {
        r <- tryCatch(
            {
                if (!identical(readBin(ruta, "raw", 4), charToRaw(
                    "%PDF"
                ))) stop("no es PDF")
                meta <- .senado_meta_diario(ruta)
                id <- .senado_fuente(con, url, ruta, sprintf(
                    "Diario de Sesiones del Senado, %s, núm. %s (Leg. %s)", sub(
                        "^Senado: ", "", .SENADO_ORGANO[[serie]]
                    ),
                    sub("^.*_([0-9]+)\\.PDF$", "\\1", b), leg
                ), fecha_publicacion = meta$fecha, licencia = "Diario de Sesiones del Senado")
                senado_extraer_diario(con, id, leg)
            },
            error = function(e) {
                message("  ERROR ", b, " (", i, "): ", conditionMessage(e))
                NA
            }
        )
        if (!identical(r, NA)) break
        Sys.sleep(20 * i)
    }
}
message(format(Sys.time()), " · FIN")
