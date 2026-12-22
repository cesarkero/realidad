test_that("es_prevision separa previsión de dato publicado", {
    expect_false(is.na(es_prevision(paste0("el Banco de España empeora las ",
        "expectativas con un déficit el año que viene del 2,7%"))))
    expect_false(is.na(es_prevision("un déficit del 2,7% en 2027", 2026)))
    expect_true(is.na(es_prevision("el déficit fue del 2,4% en 2025", 2026)))
    expect_true(is.na(es_prevision("la proyección española de que crece")))
})
