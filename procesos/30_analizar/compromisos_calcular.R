# Compromisos de los miembros del Gobierno: cálculo (compromisos_calcular(),
# R/compromisos.R) y exportación a web/datos/compromisos/ (CSV de trabajo en
# data/compromisos/). Solo lee la base.
#   Rscript procesos/30_analizar/compromisos_calcular.R
# A mano, p. ej. tras cargar Diarios de Sesiones nuevos; el diario
# (procesos/40_publicar/diario.R) llama a las funciones directamente.
suppressMessages(devtools::load_all(here::here(), quiet = TRUE))
source(here::here("procesos", "_params.R"))
con <- DBI::dbConnect(RSQLite::SQLite(), DB_SQLITE, flags = RSQLite::SQLITE_RO)
DBI::dbExecute(con, "PRAGMA busy_timeout = 120000")
res <- compromisos_calcular(con, dir = here::here("data/compromisos"))
print(res$compromisos[,
    c("hablante_id", "etiqueta", "primera_fecha", "n_citas", "estado")])
compromisos_exportar(con, dir = here::here("web/datos/compromisos"),
    csv = here::here("data/compromisos"))
DBI::dbDisconnect(con)
