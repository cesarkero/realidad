# regla:seccion-ocio-v1: sección de ocio + voz sin identificar se descarta;
# persona identificada se conserva.
test_that("limpieza: sección de ocio solo descarta voces sin identificar", {
    raiz <- normalizePath(testthat::test_path("..", ".."))
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    suppressMessages(db_migrar(con))
    DBI::dbExecute(con, "PRAGMA foreign_keys = OFF")
    for (f in c("f1", "f2")) DBI::dbExecute(con, paste0(
        "INSERT INTO fuente (id, tipo, titulo, url_original, descubierto_via,
        creado_por, creado_en) VALUES ('", f, "', 'audio', '",
        if (f == "f1") "Los Libros: una novela" else "Ciencia y ficción | x",
        "', 'u", f, "', 't', 't', 't')"))
    ins <- function(id, f, quien) DBI::dbExecute(con, paste0(
        "INSERT INTO afirmacion (id, origen_tipo, origen_id, fuente_id,
        quien_ente_id, literal, tipo, version_reglas, creado_en) VALUES ('",
        id, "', 'transcripcion', 'tra_", f, "#1', '", f, "', ", quien, ", '",
        "El Gobierno aprobó la ley ", id, " de vivienda aprobada por el Consejo de Ministros durante este año pasado', 'dato', 'v', 't')"))
    ins("a1", "f1", "NULL")
    ins("a2", "f1", "'ente_x'")
    ins("a3", "f2", "NULL")
    r <- file.path(raiz, "modelo")
    suppressMessages(utils::capture.output(afirmaciones_limpiar(con,
        reglas = file.path(r, "afirmaciones/limpieza.csv"),
        publicidad = file.path(r, "hechos/publicidad.txt"),
        irrelevante = file.path(r, "afirmaciones/irrelevante.csv"),
        aplicar = TRUE)))
    e <- DBI::dbGetQuery(con, "SELECT id, estado FROM afirmacion ORDER BY id")
    expect_equal(e$estado, c("descartada", "pendiente", "descartada"))
})
