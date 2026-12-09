# Filtros de privacidad de lo que sale a la web (R/publicar_filtros.R,
# 2026-12-09): un excluido desaparece también de los JSON viejos que no
# cambian, y si el filtro falla, la subida se para (sin parar al exportador).
test_that(".excluir_en_salida() limpia lo viejo y falla cerrado", {
    td <- withr::local_tempdir()
    withr::local_dir(td)
    withr::local_envvar(REALIDAD_PRIVADO = file.path(td, "privado"))
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    DBI::dbWriteTable(con, "ente", data.frame(id = c("ent_x", "ent_y"),
        nombre = c("Fulanito de Tal", "Menganita Pérez")))
    DBI::dbWriteTable(con, "intervencion", data.frame(hablante_id = "ent_z",
        cargo = "diputada", orador_literal = "Zeta, Ana"))
    dir.create("modelo/publicar", recursive = TRUE)
    reglas <- function(...) writeLines(c("campo,patron", ...),
        "modelo/publicar/hablantes_excluidos.csv")
    dir.create("datos")
    viejo <- function(f, txt) {
        writeLines(txt, f)
        Sys.setFileTime(f, Sys.time() - 86400)
    }
    viejo("datos/ent_x.json", '{"id":"ent_x"}')
    viejo("datos/otra.json", paste0('{"a":"habla Fulanito de Tal",',
        '"b":"y Menganita Pérez"}'))
    desde <- Sys.time() - 1

    # exclusión nueva: se mira todo aunque los archivos sean viejos
    reglas("ente_id,ent_x")
    .excluir_en_salida(con, "datos", desde)
    expect_false(file.exists("datos/ent_x.json"))
    expect_match(readLines("datos/otra.json"), "habla \\[nombre retirado\\]")
    expect_match(readLines("datos/otra.json"), "Menganita")

    # víctima con nombre junto a violencia machista: se tapa; sin ese
    # contexto, no
    viejo("datos/tv.json", paste0('{"texto":"Investigan el asesinato de ',
        'Irene, de 61 años, víctima de la violencia machista."}'))
    viejo("datos/eta.json", '{"texto":"La familia de Paco Cano, asesinado."}')
    file.remove("data/cache/publicar/datos.rds")
    .excluir_en_salida(con, "datos", desde)
    expect_match(readLines("datos/tv.json"), "asesinato de \\[nombre ret")
    expect_true(jsonlite::validate(readLines("datos/tv.json")))
    expect_match(readLines("datos/eta.json"), "Paco Cano")

    # otra exclusión más tarde: vuelve a mirarlo todo
    viejo("datos/otra.json", readLines("datos/otra.json"))
    reglas("ente_id,ent_x", "ente_id,ent_y")
    .excluir_en_salida(con, "datos", desde)
    expect_no_match(readLines("datos/otra.json"), "Menganita")

    # un patrón roto para la publicación hasta que el filtro vuelva a pasar
    reglas("ente_id,ent_x", "cargo,(diput")
    expect_message(.excluir_en_salida(con, "datos", desde), "subida parada")
    expect_true(file.exists("data/.publicar_parado/datos"))
    reglas("ente_id,ent_x")
    .excluir_en_salida(con, "datos", desde)
    expect_false(file.exists("data/.publicar_parado/datos"))
})
