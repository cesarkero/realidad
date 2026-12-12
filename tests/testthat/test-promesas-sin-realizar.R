# regla:promesa-sin-realizar-v1: alias de norma y fechas de modificación
test_that("un tema no es una norma, el nombre sí", {
    a <- psr_alias("c[oó]digo\\s+penal")
    expect_true(grepl(a, "Reformaremos el Código Penal", perl = TRUE))
    iva <- psr_alias("\\bIVA\\b")
    expect_false(grepl(iva, "Bajaremos el IVA de los libros", perl = TRUE))
    expect_true(grepl(iva, "Reformar el régimen del IVA", perl = TRUE))
    v <- psr_alias("violencia de género")
    expect_false(grepl(v, "Lucha contra la violencia de género", perl = TRUE))
})

test_that("la fecha de una modificación sale del texto del BOE", {
    f <- .psr_fecha_texto(paste0("SE MODIFICA el art. 5, por Ley Orgánica ",
        "7/2012, de 27 de diciembre"), "BOE-A-2012-15647")
    expect_equal(f, "2012-12-27")
    expect_true(is.na(.psr_fecha_texto("SE AÑADE el art. 5", "BOE-A-2012-1")))
})

test_that("sin realizar exige XV, cero cambios, cero iniciativas y nombre", {
    d <- withr::local_tempdir()
    writeLines(c("<response><data><analisis><posteriores>",
        "<posterior><id_norma>BOE-A-2025-1</id_norma><relacion>SE MODIFICA",
        "</relacion><texto>art. 1, por Ley 1/2025, de 5 de mayo</texto>",
        "</posterior></posteriores></analisis></data></response>"),
        file.path(d, "BOE-A-1990-1_analisis_x.xml"))
    writeLines("<response><data><analisis><posteriores/></analisis></data>
        </response>", file.path(d, "BOE-A-1990-2_analisis_x.xml"))
    al <- file.path(d, "al.csv")
    utils::write.csv(data.frame(alias = c("ley\\s+alfa", "ley\\s+beta"),
        boe_id = c("BOE-A-1990-1", "BOE-A-1990-2"), nombre = c("Ley Alfa",
        "Ley Beta"), fecha_publicacion = "1990-01-01", derogada = FALSE),
        al, row.names = FALSE)
    des <- file.path(d, "des.csv")
    utils::write.csv(data.frame(origen = "programa",
        id = c("a", "b", "c", "d"), tipo = "normativa",
        desenlace = "no_medible", motivo_d = "x"), des, row.names = FALSE)
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    DBI::dbExecute(con, "CREATE TABLE programa_promesa (id, frase,
        programa_id)")
    DBI::dbExecute(con, "CREATE TABLE programa_electoral (id, legislatura,
        siglas)")
    DBI::dbExecute(con, "CREATE TABLE boe_disposicion (identificador, fecha,
        titulo)")
    DBI::dbExecute(con, "CREATE TABLE iniciativa_legislativa (num_expediente,
        legislatura, objeto, resultado)")
    DBI::dbWriteTable(con, "programa_electoral", data.frame(id = 1:2,
        legislatura = c("XV", "X"), siglas = "PSOE"), append = TRUE)
    DBI::dbWriteTable(con, "programa_promesa", data.frame(
        id = c("a", "b", "c", "d"), programa_id = c(1, 1, 1, 2),
        frase = c("Reformaremos la Ley Beta.", "Reformaremos la Ley Alfa.",
        "Aprobaremos una nueva Ley Beta.", "Reformaremos la Ley Beta.")),
        append = TRUE)
    gob <- data.frame(legislatura = c("XV", "X"), siglas = "PSOE",
        desde = c("2023-11-17", "2011-12-21"),
        hasta = c("2026-10-06", "2015-10-27"))
    r <- promesas_sin_realizar(con, "2026-12-12", gob, des, al, d)
    e <- setNames(r$estado_nuevo, r$id)
    expect_equal(e[["a"]], "sin_realizar") # XV, sin cambios ni iniciativas
    expect_equal(e[["b"]], "parcial") # modificada el 2025, dentro del periodo
    expect_equal(e[["d"]], "sin_evidencia") # fuera de la XV
    expect_equal(e[["c"]], "no_medible") # ley «nueva»: no se mide
})
