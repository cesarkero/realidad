# =============================================================================
# congreso_diarios_nuevos.R — Carga de los Diarios de Sesiones XII-XIV (Pleno,
# Comisiones, Investigación) descargados con
# procesos/99_archivo/congreso_diarios_bajar.sh (2026-11-14). Como tarea de
# systemd:
#   systemd-run --user --collect --unit=realidad-tarea-diarios-nuevos \
#       -p WorkingDirectory="$PWD" bash -c 'nice -n 15 Rscript \
#       procesos/10_recoger/congreso_diarios_nuevos.R PL \
#       >> fuentes/CONGRESO/diarios_carga.log 2>&1'
# Argumento: tipos separados por coma (PL, CO, CI). Reanudable (salta fuentes ya
# cargadas).
# Una transacción corta por PDF; busy_timeout de 5 min (la cola escribe a la
# vez).
# =============================================================================
tipos <- strsplit(commandArgs(TRUE)[1], ",")[[1]]
suppressMessages(devtools::load_all(here::here(), quiet = TRUE))
source(here::here("procesos", "_params.R"))
con <- db_conectar(DB_SQLITE)
DBI::dbExecute(con, "PRAGMA busy_timeout = 300000")
on.exit(DBI::dbDisconnect(con))
dir_pdf <- file.path(DIR_RAW, "CONGRESO", "diarios")
f <- list.files(dir_pdf,
    pattern = sprintf("^DSCD-1[2-4]-(%s)-[0-9]+\\.PDF$",
        paste(tipos, collapse = "|")), full.names = TRUE)
b <- basename(f)
leg <- as.integer(sub("^DSCD-([0-9]+)-.*$", "\\1", b))
num <- as.integer(sub("^.*-([0-9]+)\\.PDF$", "\\1", b))
f <- f[order(-leg, num)]
message(format(Sys.time()), " · PDF a revisar: ", length(f), " (",
    paste(tipos, collapse = ","), ")")
tb <- congreso_oradores_tabla(con)
t0 <- Sys.time()
tot <- c(turnos = 0, enlazados = 0)
hechos <- 0L
for (k in seq_along(f)) {
    r <- NULL
    # la cola de medios bloquea la base a ratos: reintentar con pausa
    for (intento in 1:6) {
        r <- tryCatch(congreso_cargar_diario_pdf(con, f[k], tb),
            error = function(e) {
                message("  ERROR ", basename(f[k]), " (intento ", intento,
                    "): ", conditionMessage(e))
                NA })
        if (!identical(r, NA)) break
        Sys.sleep(20 * intento)
    }
    if (identical(r, NA)) r <- NULL
    if (!is.null(r)) { tot <- tot + r
        hechos <- hechos + 1L }
    if (k %% 10 == 0 || k == length(f))
        message(format(Sys.time()),
            sprintf(
                paste0(" · %d/%d PDF (%d cargados ahora) · %d turnos, %d ",
                    "enlazados (%.1f%%) · %.0f min"),
                k, length(f), hechos, tot[["turnos"]], tot[["enlazados"]],
                100 * tot[["enlazados"]] / max(1, tot[["turnos"]]),
                as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}
message(format(Sys.time()), " · FIN")
