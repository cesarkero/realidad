# =============================================================================
# exportar_hechos.R  —  Fichas de HECHOS en un proceso aparte
#
#   flock -n data/.hechos_exportar.lock Rscript
#   procesos/40_publicar/exportar_hechos.R [--completa]
#
# Lo lanzan procesar.R (cada 15 minutos sin esperar: flock -n, si ya hay una
# exportación en curso no se lanza otra; y al final de la tanda esperando su
# turno, flock -w 7200) y posproceso.R. Abre su propia conexión, exporta y la
# cierra. Incremental: si nada de lo que lee cambió desde la última pasada,
# sale en segundos (R/hechos_firma.R); una vez al día se exporta igualmente;
# `--completa` lo fuerza. Va aparte para no parar el bucle de captura
# (notas/plan_optimizacion.md).
# Registros: los mensajes, en data/registros/medios/registro.log; una línea de
# tiempos por pasada (fases, escritos, sin cambios), en exportar_hechos.log.
# =============================================================================

source("procesos/_params.R")
devtools::load_all(ROOT, quiet = TRUE)

log <- file(file.path(DIR_DATA, "registros", "medios", "registro.log"),
            open = "a")
sink(log, type = "message")
t0 <- Sys.time()
message("--- exportar_hechos ", format(t0), " (PID ", Sys.getpid(), ") ---")

completa <- "--completa" %in% commandArgs(TRUE)
con <- db_conectar(DB_SQLITE)
ok <- tryCatch({ hechos_exportar_si_cambia(con,
                     file.path(DIR_EXPORT, "hechos"), completa); TRUE },
               error = function(e) { message("HECHOS (exportación aparte): ",
                                             conditionMessage(e)); FALSE })
DBI::dbDisconnect(con)
message(sprintf("exportar_hechos: %s en %.1f min",
                if (ok) "hecha" else "fallida",
                as.numeric(difftime(Sys.time(), t0, units = "mins"))))
sink(type = "message")
close(log)
if (!ok) quit(save = "no", status = 1)
