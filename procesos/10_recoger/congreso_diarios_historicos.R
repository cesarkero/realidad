# =============================================================================
# congreso_diarios_historicos.R  —  Carga de los Diarios de Pleno SIN índice
# oficial (Leg. XIV hacia atrás) desde los PDF de fuentes/CONGRESO/diarios/.
#
# Hecha (763 de 781 PDF; los 18 restantes no dan turnos). Salió de la cola de
# CPU el 2026-11-30. Relanzar, si hace falta, como tarea de systemd:
#   systemd-run --user --collect --unit=realidad-tarea-diarios-historicos \
#       -p WorkingDirectory="$PWD" bash -c 'nice -n 15 Rscript \
#       procesos/10_recoger/congreso_diarios_historicos.R \
#       >> fuentes/CONGRESO/diarios_carga.log 2>&1'
#
# Reanudable: congreso_cargar_diario_pdf() salta los PDF ya cargados. Orden:
# XIV, XIII, XII, XI, X; dentro de cada una, por número. Una transacción corta
# por PDF (la cola de medios escribe a la vez); busy_timeout de 5 min.
# Regla: regla:congreso_cabecera-v1 (R/congreso_diarios_pdf.R).
# =============================================================================
suppressMessages(devtools::load_all(here::here(), quiet = TRUE))
source(here::here("procesos", "_params.R"))
con <- db_conectar(DB_SQLITE)
DBI::dbExecute(con, "PRAGMA busy_timeout = 300000")
on.exit(DBI::dbDisconnect(con))

dir_pdf <- file.path(DIR_RAW, "CONGRESO", "diarios")
f <- list.files(
    dir_pdf, pattern = "^DSCD-(1[0-4])-PL-[0-9]+\\.PDF$", full.names = TRUE
)
b <- basename(f)
leg <- as.integer(sub("^DSCD-([0-9]+)-.*$", "\\1", b))
num <- as.integer(sub("^.*-([0-9]+)\\.PDF$", "\\1", b))
f <- f[order(-leg, num)]
message(format(Sys.time()), " · PDF a revisar: ", length(f))
tb <- congreso_oradores_tabla(con)
t0 <- Sys.time()
tot <- c(turnos = 0, enlazados = 0)
hechos <- 0L
for (k in seq_along(f)) {
    r <- tryCatch(congreso_cargar_diario_pdf(con, f[k], tb),
        error = function(e) {
            message("  ERROR ", basename(f[k]), ": ", conditionMessage(e))
            NULL
        }
    )
    if (!is.null(r)) {
        tot <- tot + r
        hechos <- hechos + 1L
    }
    if (k %% 10 == 0 || k == length(f))
        message(format(Sys.time()), sprintf(
            paste0(
                " · %d/%d PDF (%d cargados ahora) · %d turnos, %d enlazados ",
                "(%.1f%%) · %.0f min"
            ),
            k, length(f), hechos, tot[["turnos"]], tot[["enlazados"]],
            100 * tot[["enlazados"]] /
                max(1, tot[["turnos"]]),
            as.numeric(difftime(Sys.time(), t0, units = "mins"))
        ))
}
message(format(Sys.time()), " · FIN")
