# regla:promesa-nucleo-v1 y regla:promesa-iniciativa-v1 (XV Legislatura)
raiz <- normalizePath(testthat::test_path("../.."))
bd <- file.path(raiz, "data/realidad.sqlite")
test_that("el núcleo verificable y la iniciativa caducada se detectan", {
    skip_if_not(file.exists(bd))
    old <- setwd(raiz); on.exit(setwd(old), add = TRUE)
    con <- DBI::dbConnect(RSQLite::SQLite(), bd,
                          flags = RSQLite::SQLITE_RO)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    id <- function(pat) DBI::dbGetQuery(con, paste0("SELECT q.id FROM ",
        "programa_promesa q JOIN programa_electoral e ON e.id = q.programa_id ",
        "WHERE e.legislatura = 'XV' AND q.frase LIKE '", pat, "'"))$id[1]
    r <- promesas_nucleo(con, ids = id("Crearemos el Consejo Nacional por la%"))
    expect_equal(r$ev_id, "BOE-A-2024-15701")
    i <- promesas_iniciativa(con, ids = id("Aprobaremos la Ley de Función%"))
    expect_equal(i$ev_id, "121/000031/0000")
    expect_match(i$motivo, "regla:promesa-iniciativa-v1")
})
