# =============================================================================
# afirmaciones_atribuidas.R  —  Lo que dice cada persona pública entra en
# `afirmacion` con el orador identificado por la fuente (regla:atribucion-v1).
#   Rscript procesos/30_analizar/afirmaciones_atribuidas.R <fuente> [desde]
#       [hasta] [--aplicar]
#   fuente: moncloa | intervencion | publicacion. Sin --aplicar solo mide.
# Requiere la migración con fecha_dicho, atribucion y equivale_a
# (inst/sql/075_afirmacion_atribuida.sql). Sin API. Es idempotente
# (UNIQUE origen_tipo, origen_id, literal). Con la cola escribiendo, usa
# busy_timeout y lotes; lanzar con systemd-run --user
# --unit=realidad-tarea-atribuidas-<fuente>.
# =============================================================================
source("procesos/_params.R")
devtools::load_all(ROOT, quiet = TRUE)
a <- commandArgs(trailingOnly = TRUE)
aplicar <- "--aplicar" %in% a
a <- setdiff(a, "--aplicar")
fuente <- a[1]
desde <- if (length(a) >= 2) a[2] else "2018-01-01"
hasta <- if (length(a) >= 3) a[3] else "9999-12-31"
con <- db_conectar(DB_SQLITE)
cols <- DBI::dbGetQuery(con, "PRAGMA table_info(afirmacion)")$name
if (!all(c("fecha_dicho", "atribucion", "equivale_a") %in% cols))
    stop("Falta la migración de afirmacion (fecha_dicho, atribucion, ",
        "equivale_a): inst/sql/075_afirmacion_atribuida.sql")
tx <- atribuidas_textos(con, fuente, desde, hasta)
message(sprintf("%s: %d textos, %d personas", fuente, nrow(tx),
    length(unique(tx$quien_ente_id))))
if (aplicar) {
    n <- afirmaciones_atribuidas(con, tx)
    .historial(con, "afirmacion", paste0("atribuidas:", fuente),
        "atribuidas", list(version = .ATRIBUCION_VERSION, desde = desde,
            hasta = hasta, textos = nrow(tx), nuevas = n))
    message("Afirmaciones nuevas: ", n)
}
DBI::dbDisconnect(con)
