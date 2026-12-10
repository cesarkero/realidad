# Desviaciones 29-N (2026-12-09; notas/plan_encuestas.md): funciones de cálculo.
test_that("disimilitud: mitad de la suma de diferencias", {
    expect_equal(desv_disimilitud(c(50, 30, 20), c(50, 30, 20)), 0)
    expect_equal(desv_disimilitud(c(60, 40), c(40, 60)), 20)
    expect_equal(desv_disimilitud(c(25, 50, 25), c(50, 25, 25)), 25)
})

test_that("cambio absoluto y relativo, con base cero", {
    x <- desv_cambio(c(100, 0), c(300, 5))
    expect_equal(x$abs, c(200, 5))
    expect_equal(x$rel[1], 2)
    expect_true(is.na(x$rel[2]))
})

test_that("descomposición del cambio de votantes suma el total", {
    d <- desv_descomponer_votantes(55150, 27472, 57087, 40335, 0.704, 0.795)
    expect_equal(d$censo + d$nacional + d$propio, d$total)
    expect_equal(d$total, 40335 - 27472)
    expect_equal(round(d$censo), 965)
    expect_equal(round(d$nacional), 5195)
    # sin cambios: todo cero
    z <- desv_descomponer_votantes(100, 60, 100, 60, 0.6, 0.6)
    expect_equal(c(z$censo, z$nacional, z$propio), c(0, 0, 0))
})

test_that("binomial: 186 pronósticos al 99 %", {
    b <- desv_binomial_fallos(186, 0.01)
    expect_equal(b$esperados, 1.86)
    expect_equal(round(b$p_ninguno, 3), 0.154)
    expect_equal(round(b$p_1_o_mas, 3), 0.846)
    expect_equal(round(b$p_2_o_mas, 3), 0.556)
    expect_equal(sum(desv_binomial_fallos(186, 0.01, 186)$tabla$p), 1)
})

test_that("bloque de sigla: PSOE, PP con AP y UPN, VOX y resto", {
    s <- c("PSOE", "P.S.O.E.", "PSOE-PROGR.", "PSC-PSOE", "PP", "P.P.",
        "AP-PDP-PL", "U.P.N.", "VOX", "IU", "UCD")
    expect_equal(desv_bloque_sigla(s), c("PSOE", "PSOE", "PSOE", "PSOE", "PP",
        "PP", "PP", "PP", "VOX", "RESTO", "RESTO"))
})

test_that("frecuencia: cuántos alcanzan un umbral", {
    f <- desv_frecuencia(c(1, 5, 24.6, 30, NA), 24.6)
    expect_equal(f$n, 4)
    expect_equal(f$k, 2)
    expect_equal(f$parte, 0.5)
})

test_that("exceso sobre el cambio medio de su elección", {
    e <- desv_exceso_nacional(c(10, 0, 3, 3), c(1, 1, 1, 3),
        c("a", "a", "b", "b"))
    expect_equal(unname(e), c(5, -5, 0, 0))
})

test_that("histórico: con los ficheros de Interior, Melilla 2019-23 y máximos", {
    skip_if_not(file.exists(file.path(
        testthat::test_path("..", ".."), "data", "desviaciones",
        "historico_generales.csv")))
    old <- setwd(normalizePath(testthat::test_path("..", "..")))
    on.exit(setwd(old))
    h <- desv_historico()
    expect_equal(nrow(h), 572)
    m <- h[h$prov == "52" & h$par == "2019-11|2023-07", ]
    expect_equal(round(m$d, 1), 28.6)
    expect_lt(max(h$dpart), 17)
})
