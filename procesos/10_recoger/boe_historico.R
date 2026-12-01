# =============================================================================
# boe_historico.R  —  Sumarios del BOE de 1977 a febrero de 2008
#                 (notas/plan_verdad.md)
#
# Para comprobar los programas electorales de los partidos que gobernaron antes
# de 2008 con la misma regla que los actuales (programas_comprobar()): leyes y
# reales decretos (secciones I y III → boe_disposicion) y los nombramientos de
# Presidente del Gobierno (sección II: se leen del JSON guardado, no se
# indexan).
#
# Fuente: API de datos abiertos del BOE (sumario diario), la misma que
# boe_indice(). robots.txt no la excluye. La legislación consolidada no sirve:
# solo trae una parte de las leyes (8 de unas 50 leyes estatales de 1982).
#
# Reanudable: salta los días con JSON ya guardado o anotados como «sin BOE»
# (404). Orden: de 2008 hacia atrás, así cada periodo de gobierno queda completo
# antes de empezar el anterior. Pausa de 3 s entre peticiones.
#
# Hecho el 2026-11-10 (11.222 de 11.231 días; 9 errores). Relanzar, si hace
# falta, como tarea de systemd:
#   systemd-run --user --collect --unit=realidad-tarea-boe-historico \
#       -p WorkingDirectory="$PWD" Rscript procesos/10_recoger/boe_historico.R
#   Vigilar:  tail -f fuentes/BOE/historico.log
#   Parar:    touch fuentes/BOE/.historico_parar   (acaba el día en curso y
#             sale)
# =============================================================================

args  <- commandArgs(trailingOnly = TRUE)
desde <- as.Date(if (length(args) >= 1) args[1] else "1977-06-01")
hasta <- as.Date(if (length(args) >= 2) args[2] else "2008-02-29")
pausa <- 3
dir   <- "fuentes/BOE/sumarios"
log_f <- "fuentes/BOE/historico.log"
sin_f <- "fuentes/BOE/historico_sin_boe.txt"
parar <- "fuentes/BOE/.historico_parar"
ua    <- "realidad-proyecto/0.1 (investigacion)"

suppressMessages(devtools::load_all(".", quiet = TRUE))
log <- function(...) cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), sprintf(...),
                         "\n", file = log_f, append = TRUE)

con <- db_conectar()
DBI::dbExecute(con, "PRAGMA busy_timeout = 300000")
on.exit(DBI::dbDisconnect(con))

dias <- rev(seq(desde, hasta, by = "day"))
sin  <- if (file.exists(sin_f)) readLines(sin_f) else character(0)
ya   <- DBI::dbGetQuery(con, "SELECT fecha FROM boe_sumario_dia")$fecha

# indexa un JSON ya guardado (si aún no está en boe_sumario_dia)
indexar <- function(d, ruta) {
    dd <- .boe_disposiciones(jsonlite::read_json(ruta, simplifyVector = FALSE),
                             d)
    dd <- dd[grepl("^(I|III)\\.", dd$seccion), , drop = FALSE]
    .transaccion(con, {
        if (nrow(dd)) DBI::dbExecute(con,
                                     paste0("INSERT OR IGNORE INTO ",
                                            "boe_disposicion VALUES (?, ?, ?, ",
                                            "?, ?, ?, ?, ?)"),
                                     params = unname(as.list(dd)))
        DBI::dbExecute(con,
                       paste0("INSERT OR IGNORE INTO boe_sumario_dia VALUES ",
                              "(?, ?, ?, ?, ?)"),
                       params = list(d, normalizePath(ruta),
                                     digest::digest(file = ruta,
                                                    algo = "sha256"), nrow(dd),
                                     .ahora()))
    })
    nrow(dd)
}

pend <- dias[!format(dias) %in% c(sin, ya)]
log("inicio: %d días en el rango, %d pendientes (%s → %s)", length(dias),
    length(pend), max(dias), min(dias))
n_ok <- n_404 <- n_err <- 0L; seguidos <- 0L
for (i in seq_along(pend)) {
    if (file.exists(parar)) { log("parado por %s", parar); break }
    d <- format(pend[i])
    ruta <- file.path(dir, paste0(gsub("-", "", d), ".json"))
    # descargado pero sin indexar
    if (file.exists(ruta) && file.size(ruta) > 1000) {
        indexar(d, ruta); next
    }
    r <-
        tryCatch(httr2::request(sprintf(paste0("https://www.boe.es/datosabiert",
                                               "os/api/boe/sumario/%s"),
                                                   gsub("-", "", d))) |>
                      httr2::req_headers(Accept = "application/json") |>
                          httr2::req_user_agent(ua) |>
                      httr2::req_timeout(120) |>
                          httr2::req_error(is_error = function(r) FALSE) |>
                      httr2::req_perform(), error = function(e) e)
    Sys.sleep(pausa)
    st <- if (inherits(r, "error")) NA_integer_ else httr2::resp_status(r)
    if (identical(st, 404L)) {
        cat(d, "\n", file = sin_f, append = TRUE, sep = "")
        DBI::dbExecute(con,
                       paste0("INSERT OR IGNORE INTO boe_sumario_dia VALUES ",
                              "(?, NULL, NULL, 0, ?)"),
                                  params = list(d, .ahora()))
        n_404 <- n_404 + 1L; seguidos <- 0L; next
    }
    if (!identical(st, 200L)) {
        n_err <- n_err + 1L; seguidos <- seguidos + 1L
        log("error %s en %s: %s", st, d,
            if (inherits(r, "error")) conditionMessage(r) else "")
        if (seguidos >= 5) { log("5 errores seguidos: espera de 15 min")
                             Sys.sleep(900) }
        if (seguidos >=
            15) { log("15 errores seguidos: se detiene (reanudar más tarde)")
                  break }
        Sys.sleep(30); next
    }
    seguidos <- 0L
    writeBin(httr2::resp_body_raw(r), ruta)
    k <- tryCatch(indexar(d, ruta),
                  error = function(e) { log("no se indexó %s: %s", d,
                                            conditionMessage(e)); NA })
    n_ok <- n_ok + 1L
    if (n_ok %% 100 == 0)
        log("%d descargados · %d sin BOE · %d errores · último %s · quedan %d",
            n_ok, n_404, n_err, d, length(pend) - i)
}
log("fin: %d descargados · %d sin BOE · %d errores", n_ok, n_404, n_err)
