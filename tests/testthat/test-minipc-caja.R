# Puerta y caja del mini PC (fase 2): sin red, sin base real.
test_that("la puerta decide por la antigüedad de publicado.txt", {
    f <- withr::local_tempfile()
    ahora <- as.POSIXct("2026-11-28 14:00:00", tz = "UTC")
    writeLines("2026-11-28T13:00:00Z", f)
    expect_equal(as.character(minipc_puerta(f, ahora)), "encendido")
    writeLines("2026-11-28T11:59:00Z", f)
    p <- minipc_puerta(f, ahora)
    expect_equal(as.character(p), "apagado")
    expect_gt(attr(p, "edad_h"), 2)
    # justo en el umbral: aún encendido
    writeLines("2026-11-28T12:00:00Z", f)
    expect_equal(as.character(minipc_puerta(f, ahora)), "encendido")
})

test_that("la puerta es prudente: falta, basura o futuro = encendido", {
    ahora <- as.POSIXct("2026-11-28 14:00:00", tz = "UTC")
    expect_equal(as.character(minipc_puerta("/no/existe", ahora)), "encendido")
    f <- withr::local_tempfile()
    writeLines("mañana", f)
    expect_equal(as.character(minipc_puerta(f, ahora)), "encendido")
    writeLines(character(), f)
    expect_equal(as.character(minipc_puerta(f, ahora)), "encendido")
    writeLines("2026-11-29T00:00:00Z", f)
    expect_equal(attr(minipc_puerta(f, ahora), "motivo"), "hora futura")
})

.caja_simulada <- function(raiz, pub, ahora, items) {
    local_mocked_bindings(
        .fr_cliente = function(dir, ...) {
            writeLines("x", paste0(dir, "registro_peticiones.csv"))
            NULL
        },
        .fr_robots_ok = function(...) list(ok = TRUE, perm = "ok"),
        .feed_items = function(u) items,
        .package = "realidad")
    cn <- file.path(raiz, "canales.csv")
    utils::write.csv(data.frame(id = "c1", plataforma = "rss",
        estado = "activo", feed = "https://x.test/feed"), cn,
        row.names = FALSE)
    writeLines(pub, file.path(raiz, "pub.txt"))
    minipc_caja_feeds(file.path(raiz, "pub.txt"), ahora, raiz = raiz,
                      canales = cn, pausa = 0, novedades = NULL)
}

test_that("la caja no repite, no trabaja encendida y se recupera de un corte", {
    raiz <- withr::local_tempdir()
    ahora <- as.POSIXct("2026-11-28 14:00:00", tz = "UTC")
    items <- data.frame(
        url = c("https://x.test/a", "https://x.test/b", "https://x.test/vieja"),
        url_media = NA, titulo = "t", descripcion = "d",
        publicado_en = c("2026-11-28T10:00:00Z", NA, "2026-11-20T10:00:00Z"),
        duracion_s = NA_integer_)
    # encendido: no hace nada
    expect_null(.caja_simulada(raiz, "2026-11-28T13:30:00Z", ahora, items))
    expect_length(list.dirs(file.path(raiz, "caja"), recursive = FALSE), 0)
    # apagado: entra a y b (b sin fecha); la vieja queda fuera
    d1 <- .caja_simulada(raiz, "2026-11-28T08:00:00Z", ahora, items)
    expect_true(file.exists(file.path(d1, "LISTO")))
    expect_setequal(minipc_caja_urls(raiz),
                    c("https://x.test/a", "https://x.test/b"))
    # repetición: la segunda tanda no trae entradas
    Sys.sleep(1.1)
    d2 <- .caja_simulada(raiz, "2026-11-28T08:00:00Z", ahora, items)
    expect_length(list.files(file.path(d2, "items")), 0)
    # corte: tanda sin LISTO se borra y no cuenta como URL
    inc <- file.path(raiz, "caja", "2026-11-28T150000_feeds_comprobar")
    dir.create(file.path(inc, "items"), recursive = TRUE)
    writeLines("url\nhttps://x.test/z", file.path(inc, "items", "c1.csv"))
    expect_false("https://x.test/z" %in% minipc_caja_urls(raiz))
    expect_equal(minipc_caja_limpiar(raiz), basename(inc))
    expect_false(dir.exists(inc))
    reg <- readLines(file.path(raiz, "caja", "registro.tsv"))
    expect_true(any(grepl("\tencendido\t", reg)))
})

test_that("el importador en seco separa entra, en_base y repetida", {
    skip_if_not_installed("RSQLite")
    raiz <- withr::local_tempdir()
    base <- file.path(raiz, "b.sqlite")
    con <- DBI::dbConnect(RSQLite::SQLite(), base)
    DBI::dbExecute(con, "CREATE TABLE pieza (url TEXT UNIQUE)")
    DBI::dbExecute(con, "INSERT INTO pieza VALUES ('https://x.test/ya')")
    DBI::dbDisconnect(con)
    mk <- function(nombre, urls) {
        l <- list(dir = file.path(raiz, "caja", nombre), tarea = "t",
                  version = "v3", raiz = raiz, filas = list())
        dir.create(file.path(l$dir, "items"), recursive = TRUE)
        utils::write.csv(data.frame(url = urls),
                         file.path(l$dir, "items", "c1.csv"),
                         row.names = FALSE)
        l <- minipc_bandeja_anadir(l, "items/c1.csv")
        minipc_bandeja_cerrar(l)
    }
    mk("2026-11-28T010000_feeds_comprobar",
       c("https://x.test/ya", "https://x.test/it's", "https://x.test/n1"))
    mk("2026-11-28T020000_feeds_comprobar",
       c("https://x.test/n1", "https://x.test/n2"))
    x <- minipc_caja_importar_seco(file.path(raiz, "caja"), base)
    expect_equal(as.list(table(x$estado))[c("en_base", "entra", "repetida")],
                 list(en_base = 1L, entra = 3L, repetida = 1L))
    # una tanda alterada se salta
    writeLines("url\nhttps://x.test/otra", file.path(
        raiz, "caja", "2026-11-28T020000_feeds_comprobar", "items", "c1.csv"))
    x <- minipc_caja_importar_seco(file.path(raiz, "caja"), base)
    expect_equal(attr(x, "tandas_mal"), "2026-11-28T020000_feeds_comprobar")
    expect_false(any(x$tanda == "2026-11-28T020000_feeds_comprobar"))
})

test_that("novedades: valida enlace y titulo, ordena y respeta la puerta", {
    raiz <- withr::local_tempdir()
    dest <- file.path(raiz, "salida", "novedades.json")
    dir.create(dirname(dest))
    pub <- file.path(raiz, "pub.txt")
    writeLines("2026-11-28T08:00:00Z", pub)
    ahora <- as.POSIXct("2026-11-28 14:00:00", tz = "UTC")
    cn <- file.path(raiz, "canales.csv")
    utils::write.csv(data.frame(
        id = "c1", url = "https://www.x.test/rss", feed = "https://x.test/f",
        ente = "Medio X"), cn, row.names = FALSE)
    t <- file.path(raiz, "caja", "2026-11-28T090000_feeds_comprobar")
    dir.create(file.path(t, "items"), recursive = TRUE)
    writeLines("", file.path(t, "LISTO"))
    utils::write.csv(data.frame(
        url = c("https://x.test/ok", "https://sub.x.test/ok2",
                "http://x.test/http", "https://u:p@x.test/cred",
                "https://x.test.malo.com/x", "https://malo.com/x",
                "https://x.test/vieja", "https://x.test/sin"),
        titulo = c("Bueno", paste0("<b>Dos</b>\n", strrep("a", 300)),
                   "h", "c", "d", "e", "f", "<i></i>"),
        publicado_en = c("2026-11-28T10:00:00Z", "2026-11-28T11:00:00Z",
                         rep("2026-11-28T12:00:00Z", 4),
                         "2026-11-27T10:00:00Z", "2026-11-28T12:00:00Z")),
        file.path(t, "items", "c1.csv"), row.names = FALSE)
    r <- minipc_novedades_escribir(dest, raiz, pub, ahora, canales = cn)
    expect_equal(r, dest)
    j <- jsonlite::fromJSON(dest)
    expect_equal(j$items$url, c("https://sub.x.test/ok2", "https://x.test/ok"))
    expect_equal(j$items$medio, c("Medio X", "Medio X"))
    expect_equal(nchar(j$items$titulo[1]), 200)
    expect_false(grepl("[<>[:cntrl:]]", j$items$titulo[1]))
    expect_equal(j$desde, "2026-11-28T08:00:00Z")
    expect_equal(j$generado, "2026-11-28T14:00:00Z")
    expect_length(list.files(dirname(dest), all.files = TRUE, no.. = TRUE), 1)
    # tope de ítems y de bytes: se pierden los más antiguos
    r <- minipc_novedades_escribir(dest, raiz, pub, ahora, canales = cn,
                                   max_items = 1L)
    expect_equal(jsonlite::fromJSON(dest)$items$url, "https://sub.x.test/ok2")
    minipc_novedades_escribir(dest, raiz, pub, ahora, canales = cn,
                              max_bytes = 600L)
    expect_equal(nrow(jsonlite::fromJSON(dest)$items), 1L)
    # PC encendido en la segunda consulta: no escribe y no deja temporales
    unlink(dest)
    writeLines("2026-11-28T13:30:00Z", pub)
    expect_null(minipc_novedades_escribir(dest, raiz, pub, ahora,
                                          canales = cn))
    expect_length(list.files(dirname(dest), all.files = TRUE, no.. = TRUE), 0)
})
