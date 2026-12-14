test_that("la cota entiende «por debajo del» y la ficha", {
    expect_equal(cota_ficha("exacto", "reducir el déficit por debajo del 3%"),
        "<")
    expect_equal(cota_ficha("cota_minima", "tenemos 22 millones"), ">")
    expect_true(cota_cumple(3, 2.4, "cota_maxima", "por debajo del 3%"))
    expect_false(cota_cumple(10, 9.5, "cota_minima", "más de 10"))
    expect_true(is.na(cota_cumple(3, 2.4, "exacto", "el déficit es 3")))
})

test_that("la variación acumulada se calcula entre dos periodos", {
    s <- c("2018" = 735.9, "2026" = 1221)
    expect_equal(variacion_pct(s, "2018", "2026"), 65.9, tolerance = 0.01)
    expect_true(is.na(variacion_pct(s, "2017", "2026")))
    i <- inicio_variacion("", "en los ocho años de gobierno", 2026, 2026)
    expect_equal(i$inicio, 2018)
    i <- inicio_variacion("desde 2018", "ha subido", 2025, 2025)
    expect_equal(i$inicio, 2018)
    expect_null(inicio_variacion("", "desde que es presidente", 2026, 2026))
})

test_that("los subgrupos y el periodo explícito se leen", {
    s <- .fg_subgrupos(testthat::test_path("..", "..", "modelo", "contraste",
        "ficha_subgrupos.csv"))
    expect_true(all(c("smi", "afi", "pens", "nuc") %in% names(s)))
    p <- .fg_periodo_explicito("en 2025 y en marzo, hoy", "2025")
    expect_equal(p$anio, "2025")
    expect_equal(p$mes, "marzo")
    expect_true(grepl(.FG_PRESENTE, "hoy tenemos", perl = TRUE))
})
