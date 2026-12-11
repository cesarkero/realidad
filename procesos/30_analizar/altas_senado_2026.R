# altas_senado_2026.R — Alta de ente (persona) de los senadores electos
# provisionales del 29-N sin ficha (misma lógica que procesos/99_archivo/30_analizar/altas_electos_2026.R) y
# fuente de RTVE para los 208. regla:senado-prensa-v1 (asistente:claude, sin
# verificar). Entrada: modelo/listas/senado_2026_prensa.csv.
# Deshacer: DELETE FROM persona_fuente WHERE creado_por =
# 'regla:senado-prensa-v1'; borrar de ente_identificador (sistema =
# 'candidato_2026') y de ente las filas con creado_por
# 'regla:senado-prensa-v1'. Uso: Rscript procesos/30_analizar/altas_senado_2026.R
suppressMessages(devtools::load_all(".", quiet = TRUE))
a <- utils::read.csv("modelo/listas/senado_2026_prensa.csv",
    stringsAsFactors = FALSE)
Sys.setenv(REALIDAD_USUARIO = "regla:senado-prensa-v1")
con <- db_conectar("data/realidad.sqlite")
DBI::dbExecute(con, "PRAGMA busy_timeout = 300000")
url <- "https://www.boe.es/diario_boe/txt.php?id=BOE-A-2026-23103"
sha <- "23ec5acc704563fdbaccf1e95ef319d485cfcf45e1cdf460817998b9ff907c27"
ins <- paste0("INSERT OR IGNORE INTO persona_fuente (persona_ref, nombre, ",
    "tipo, url, origen, regla, estado, cargo, institucion, captura, archivo, ",
    "sha256, creado_por, creado_en) VALUES (?, ?, ?, ?, ?, ",
    "'regla:senado-prensa-v1', 'regla', ?, ?, ?, ?, ?, ?, ?)")
en <- DBI::dbGetQuery(con, "SELECT id, nombre FROM ente WHERE tipo='persona'")
n <- 0L; amb <- character()
for (i in seq_len(nrow(a))) {
    ref <- NA_character_
    if (a$con_ficha[i]) {
        k <- en$id[en$nombre == a$h[i]]
        if (length(k) == 1) ref <- k else amb <- c(amb, a$h[i])
    } else {
        k <- DBI::dbGetQuery(con, paste0("SELECT ente_id FROM ",
            "ente_identificador WHERE sistema='candidato_2026' AND valor=?"),
            params = list(a$h[i]))$ente_id
        if (length(k)) ref <- k[1] else {
            ref <- alta_ente(con, "persona", a$nombre_alta[i], descripcion =
                sprintf(paste0("Electo/a provisional del Senado (29-N 2026; ",
                    "%s, %s, nº %s): por votos de RTVE y candidaturas ",
                    "proclamadas, sin proclamación oficial"),
                    a$sigla[i], a$provincia[i], a$o[i]))
            DBI::dbExecute(con, paste0("INSERT INTO ente_identificador (",
                "ente_id, sistema, valor) VALUES (?, 'candidato_2026', ?)"),
                params = list(ref, a$h[i]))
            DBI::dbExecute(con, ins, params = list(ref, a$nombre_alta[i],
                "boletin", url, "boe_listas2026",
                "Candidato/a al Senado 2026 (lista proclamada)", "BOE",
                "2026-11-24", "fuentes/VINCULOS/BOE/txt/2026/BOE-A-2026-23103.html",
                sha, usuario_actual(), .ahora()))
            n <- n + 1L
        }
    }
    if (is.na(ref)) next
    f <- sprintf("fuentes/RESULTADOS_PRENSA/rtve/%s",
        basename(Sys.glob(sprintf(
        "fuentes/RESULTADOS_PRENSA/rtve/*senado_%s.gz", a$circunscripcion[i]))[1]))
    DBI::dbExecute(con, ins, params = list(ref, a$nombre_alta[i], "web",
        a$url[i], "rtve_senado_2026", sprintf(paste0("Senador/a electo/a ",
        "provisional (29-N 2026, %s): provisional, una sola fuente (RTVE), ",
        "comprobada contra las candidaturas del BOE"), a$provincia[i]),
        "Senado", "2026-12-10", f, a$sha256[i], usuario_actual(), .ahora()))
}
message("Altas: ", n, "; ambiguos sin fuente: ", paste(amb, collapse = "; "))
