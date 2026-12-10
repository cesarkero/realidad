# listas_parentesis_migrar.R — migra a los ids `cand_` nuevos tras corregir
# .listas_persona() (paréntesis en medio del nombre; regla:listas-parentesis-v1,
# asistente:claude, sin verificar). Entrada: modelo/listas/ids_parentesis_2026.csv
# (nombre e id antes y después). Idempotente. Cambia en la base:
# ente_identificador (candidato_2026), persona_fuente (persona_ref y nombre),
# ente.nombre de las altas con el nombre cortado; en modelo/listas/
# senado_2026_prensa.csv, nombre, nombre_alta y h.
# Deshacer: copia en procesos/90_mantener/_copias/2026-12-10_listas_parentesis/
# (o invertir el CSV: id_despues -> id_antes). Uso: Rscript este_archivo.R
suppressMessages(devtools::load_all(".", quiet = TRUE))
m <- utils::read.csv("modelo/listas/ids_parentesis_2026.csv",
    stringsAsFactors = FALSE)
con <- db_conectar("data/realidad.sqlite")
DBI::dbExecute(con, "PRAGMA busy_timeout = 300000")
DBI::dbBegin(con)
for (i in seq_len(nrow(m))) {
    a <- m$id_antes[i]; b <- m$id_despues[i]
    ent <- DBI::dbGetQuery(con, paste0("SELECT ente_id FROM ente_identificador",
        " WHERE sistema='candidato_2026' AND valor=?"), params = list(a))$ente_id
    DBI::dbExecute(con, paste0("UPDATE ente_identificador SET valor=? WHERE ",
        "sistema='candidato_2026' AND valor=?"), params = list(b, a))
    DBI::dbExecute(con, "UPDATE persona_fuente SET persona_ref=?, nombre=? WHERE
        persona_ref=?", params = list(b, m$nombre_despues[i], a))
    for (e in ent) {
        DBI::dbExecute(con, "UPDATE persona_fuente SET nombre=? WHERE
            persona_ref=? AND nombre=?",
            params = list(m$nombre_despues[i], e, m$nombre_antes[i]))
        DBI::dbExecute(con, "UPDATE ente SET nombre=? WHERE id=? AND nombre=?",
            params = list(m$nombre_despues[i], e, m$nombre_antes[i]))
    }
}
DBI::dbCommit(con)
DBI::dbDisconnect(con)
f <- "modelo/listas/senado_2026_prensa.csv"
s <- utils::read.csv(f, stringsAsFactors = FALSE, check.names = FALSE)
for (i in seq_len(nrow(m))) {
    j <- which(s$provincia == m$provincia[i] & s$nombre == m$nombre_antes[i])
    s$nombre[j] <- m$nombre_despues[i]
    s$nombre_alta[j] <- m$nombre_despues[i]
    # h = «senado-prensa-v1» era un fallo (`t$p` casaba con `pr`): sin ficha
    # la clave es el id cand_
    s$h[j] <- ifelse(s$h[j] == "senado-prensa-v1", m$id_despues[i], s$h[j])
    s$con_ficha[j] <- !grepl("^(cand_|senado-prensa-v1)", s$h[j])
}
utils::write.csv(s, f, row.names = FALSE, na = "NA")
message("migrados: ", nrow(m))
