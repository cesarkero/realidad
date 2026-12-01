# Bandeja del mini PC: el manifiesto y los sha256 cuadran y se detecta un cambio.
test_that("la bandeja deja manifiesto verificable y detecta alteraciones", {
    raiz <- withr::local_tempdir()
    lote <- minipc_bandeja_abrir("prueba", "v1", raiz)
    writeLines("hola", file.path(lote$dir, "a.txt"))
    lote <- minipc_bandeja_anadir(lote, "a.txt", origen = "local")
    dir <- minipc_bandeja_cerrar(lote)
    expect_true(file.exists(file.path(dir, "LISTO")))
    expect_true(all(minipc_bandeja_verificar(dir)$ok))
    writeLines("otra", file.path(dir, "a.txt"))
    expect_false(any(minipc_bandeja_verificar(dir)$ok))
    m <- read.delim(file.path(dir, "manifiesto.tsv"))
    expect_equal(m$autoria, "minipc:prueba")
})
