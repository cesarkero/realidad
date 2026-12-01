# =============================================================================
# encuestas_estimar.R  —  ENCUESTAS: bootstrap de Poisson del método por
# defecto (2026-11-24; notas/plan_encuestas.md). Viene de RCIS
# (procesos/20_exportar_web.R, parte de la simulación).
# Semilla y réplicas de modelo/encuestas/parametros.csv (3584 y 500, las de
# RCIS); unos 15 min. Se lanza como tarea:
#   systemd-run --user --collect --unit=realidad-tarea-encuestas \
#       --working-directory="$PWD" Rscript procesos/30_analizar/encuestas_estimar.R
# Salida: data/encuestas/simulacion_cis_3584.csv.gz (réplica × provincia ×
# candidatura). Después: Rscript procesos/40_publicar/encuestas_exportar.R
# Uso: Rscript procesos/30_analizar/encuestas_estimar.R [B]
# =============================================================================
suppressMessages(devtools::load_all(quiet = TRUE))
par <- .enc_modelo("parametros.csv")
par <- stats::setNames(par$valor, par$parametro)
args <- commandArgs(TRUE)
B <- if (length(args)) as.integer(args[1]) else as.integer(par[["B"]])
semilla <- as.integer(par[["semilla"]])

d <- encuestas_cis_leer("3584")
refs <- encuestas_refs()
escd <- utils::read.csv(
    file.path("data", "encuestas", "ref_escanos.csv"),
    colClasses = c(prov = "character")
)
escanos <- stats::setNames(escd$escanos_2026, escd$prov)
validos <- stats::setNames(as.numeric(escd$validos), escd$prov)
message("Bootstrap: ", B, " réplicas, semilla ", semilla)
t0 <- Sys.time()
sim <- encuestas_simular(
    d, refs$resultados, escanos, validos, encuestas_params(), B = B,
    semilla = semilla
)
message("  ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min")
f <- file.path("data", "encuestas", "simulacion_cis_3584.csv.gz")
data.table::fwrite(sim, f)
message("Escrito ", f, " (", nrow(sim), " filas)")
