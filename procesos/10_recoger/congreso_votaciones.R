# =============================================================================
# congreso_votaciones.R  —  Recogida de votaciones nominales del Congreso
#
#   Rscript procesos/10_recoger/congreso_votaciones.R        # legislatura XV
#   Rscript procesos/10_recoger/congreso_votaciones.R XIV    # otra
#
# Reanudable: congreso_cargar_votacion() salta las votaciones ya cargadas y
# los JSON ya descargados se reutilizan. Una petición a la vez, con 1 s de
# pausa (2026-11-30; antes, 4 a la vez con 0,3 s). Las migraciones no se
# aplican aquí: son del principal (y las aplica procesar.R en cada tanda).
# =============================================================================

args <- commandArgs(trailingOnly = TRUE)
leg <- if (length(args) >= 1) args[1] else "XV"

suppressMessages(devtools::load_all(here::here(), quiet = TRUE))
source(here::here("procesos", "_params.R"))
con <- db_conectar(DB_SQLITE)
on.exit(DBI::dbDisconnect(con))

dir_vot <- file.path(DIR_RAW, "CONGRESO", "votaciones")
dias <- sort(congreso_dias_votacion(leg), decreasing = TRUE)
message(
    format(Sys.time()), " · Leg. ", leg, ": ", length(dias),
    " días con votaciones"
)

# Por día: primero se descargan los JSON que falten, uno a uno y con pausa
# (sin fork: la conexión a la base está abierta); después se guardan todas las
# votaciones del día en una sola transacción, que en un disco mecánico es mucho
# más rápido que una por votación. Si algo falla al guardar, se repite el día
# votación a votación.
ruta_json <- function(u) {
    p <- regmatches(
        u, regexec("Leg([0-9]+)/Sesion([0-9]+)/([0-9]{8})/Votacion([0-9]+)/", u)
    )[[1]]
    file.path(
        dir_vot, paste0("L", p[2]), p[4],
        sprintf("Votacion%s_%s", p[5], basename(u))
    )
}
n_vot <- 0L
sin_datos <- character(0)
for (k in seq_along(dias)) {
    enlaces <- tryCatch(congreso_enlaces_votacion(dias[k], leg),
        error = function(e) {
            message("  ERROR día ", dias[k], ": ", conditionMessage(e))
            character(0)
        }
    )
    if (!length(enlaces)) sin_datos <- c(sin_datos, format(dias[k]))
    falta <- enlaces[!file.exists(vapply(enlaces, ruta_json, ""))]
    for (u in falta) {
        r <- ruta_json(u)
        dir.create(dirname(r), showWarnings = FALSE, recursive = TRUE)
        tryCatch(.congreso_get(u, r), error = function(e) {
            unlink(r)
            message("  ERROR descarga ", u, ": ", conditionMessage(e))
        })
        Sys.sleep(1)
    }
    listos <- enlaces[file.exists(vapply(enlaces, ruta_json, ""))]
    ok <- tryCatch(
        {
            .transaccion(
                con,
                for (u in listos) congreso_cargar_votacion(con, u, dir_vot, leg)
            )
            length(listos)
        },
        error = function(e) {
            message(
                "  día ", dias[k], ": se repite votación a votación (",
                conditionMessage(e), ")"
            )
            sum(vapply(listos, function(u) tryCatch(
                {
                    congreso_cargar_votacion(con, u, dir_vot, leg)
                    TRUE
                },
                error = function(e) {
                    message("  ERROR ", u, ": ", conditionMessage(e))
                    FALSE
                }
            ), NA))
        }
    )
    n_vot <- n_vot + ok
    if (k %% 10 == 0 || k == length(dias))
        message(
            format(Sys.time()),
            sprintf(
                " · %d/%d días · %d votaciones procesadas", k, length(dias),
                n_vot
            )
        )
}
if (length(sin_datos))
    message(
        "Días sin datos publicados todavía: ", paste(sin_datos, collapse = ", ")
    )
