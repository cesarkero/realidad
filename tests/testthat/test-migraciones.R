# Todas las migraciones de inst/sql/ se aplican en orden sobre una base vacía y
# una segunda pasada no aplica nada (idempotencia).
test_that("db_migrar() crea el esquema desde cero en SQLite en memoria", {
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    DBI::dbExecute(con, "PRAGMA foreign_keys = ON")

    ficheros <- list.files(system.file("sql", package = "realidad"), pattern = "^[0-9]{3}_.*\\.sql$")
    expect_gt(length(ficheros), 0)

    aplicadas <- suppressMessages(db_migrar(con))
    expect_setequal(aplicadas, as.integer(substr(ficheros, 1, 3)))
    expect_equal(db_version(con), max(aplicadas))

    otra <- suppressMessages(db_migrar(con))
    expect_length(otra, 0)
})
