# regla:voz-vacia-v1: mensaje sin hablante, cifras ni núcleo se descarta.
test_that("limpieza: voz_sin_id solo descarta mensajes vacíos", {
    raiz <- normalizePath(testthat::test_path("..", ".."))
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    suppressMessages(db_migrar(con))
    DBI::dbExecute(con, "PRAGMA foreign_keys = OFF")
    ins <- function(id, quien, cifras, tipo = "mensaje") DBI::dbExecute(con,
        paste0("INSERT INTO afirmacion (id, origen_tipo, origen_id, quien_ente_id,
        cifras, literal, tipo, version_reglas, creado_en) VALUES ('", id,
        "', 'transcripcion', 'tra_x#1', ", quien, ", ", cifras, ", 'Debemos ",
        "profundizar un poquito mas en ", id, "', '", tipo, "', 'v', 't')"))
    ins("a1", "NULL", "NULL")
    ins("a2", "'ente_x'", "NULL")
    ins("a3", "NULL", "'5 %'")
    ins("a4", "NULL", "NULL", "dato")
    r <- file.path(raiz, "modelo")
    suppressMessages(utils::capture.output(afirmaciones_limpiar(con,
        reglas = file.path(r, "afirmaciones/limpieza.csv"),
        publicidad = file.path(r, "hechos/publicidad.txt"),
        irrelevante = file.path(r, "afirmaciones/irrelevante.csv"),
        aplicar = TRUE)))
    e <- DBI::dbGetQuery(con, "SELECT id, estado FROM afirmacion ORDER BY id")
    expect_equal(e$estado, c("descartada", "pendiente", "pendiente", "pendiente"))
})
