# altas_electos_2026.R — Alta de ente (persona) de los electos provisionales
# del Congreso (29-N) que solo tenían ficha mínima. regla:altas-electos-v1.
# Entrada: fuentes/FUENTES/electos_altas_<fecha>.csv. Fuente: BOE-A-2026-23103
# (listas proclamadas; fue_6d107a3c82175f00). Deshacer: borrar las filas con
# creado_por 'regla:altas-electos-v1' y creado_en >= 2026-12-09T23:04 (ente, ente_identificador,
# persona_fuente). Uso: Rscript procesos/30_analizar/altas_electos_2026.R <csv>
suppressMessages(devtools::load_all(".", quiet = TRUE))
a <- utils::read.csv(commandArgs(TRUE)[1], stringsAsFactors = FALSE)
Sys.setenv(REALIDAD_USUARIO = "regla:altas-electos-v1")
con <- db_conectar("data/realidad.sqlite")
DBI::dbExecute(con, "PRAGMA busy_timeout = 300000")
url <- "https://www.boe.es/diario_boe/txt.php?id=BOE-A-2026-23103"
sha <- "23ec5acc704563fdbaccf1e95ef319d485cfcf45e1cdf460817998b9ff907c27"
n <- 0L
for (i in seq_len(nrow(a))) {
    if (nrow(DBI::dbGetQuery(con, paste0("SELECT 1 FROM ente_identificador ",
        "WHERE sistema='candidato_2026' AND valor=?"), params = list(a$cand_id[i]))))
        next
    id <- alta_ente(con, "persona", a$nombre[i], descripcion = sprintf(
        paste0("Electo/a provisional del Congreso (29-N 2026; %s, %s, nº %s): ",
            "por escaños de prensa y orden de la lista proclamada, sin ",
            "proclamación oficial"), a$partido[i], a$provincia[i], a$orden[i]))
    DBI::dbExecute(con, paste0("INSERT INTO ente_identificador (ente_id, ",
        "sistema, valor) VALUES (?, 'candidato_2026', ?)"),
        params = list(id, a$cand_id[i]))
    DBI::dbExecute(con, paste0("INSERT INTO persona_fuente (persona_ref, ",
        "nombre, tipo, url, origen, regla, estado, cargo, institucion, ",
        "captura, archivo, sha256, creado_por, creado_en) VALUES ",
        "(?, ?, 'boletin', ?, 'boe_listas2026', 'regla:altas-electos-v1', ",
        "'regla', 'Candidato/a al Congreso 2026 (lista proclamada); electo/a ",
        "provisional', 'BOE', '2026-11-24', ",
        "'fuentes/VINCULOS/BOE/txt/2026/BOE-A-2026-23103.html', ?, ?, ?)"),
        params = list(id, a$nombre[i], url, sha, usuario_actual(), .ahora()))
    n <- n + 1L
}
message("Altas: ", n)
