test_that("guardas_motivo devuelve la primera guarda que corta", {
    g <- list(
        "sin porcentaje" = function() FALSE,
        "subgrupo" = function() TRUE,
        "nunca se evalúa" = function() stop("no debería llegar aquí"))
    expect_equal(guardas_motivo(g), "subgrupo")
    expect_true(is.na(guardas_motivo(list(a = function() FALSE))))
})

test_that("una guarda que falla no tumba la pasada", {
    g <- list("rota" = function() stop("x"), "buena" = function() TRUE)
    expect_equal(guardas_motivo(g), "buena")
})

test_that("con varios porcentajes se elige el más cercano a «IPC»", {
    x <- "la recaudación subió un 15% y la inflación se quedó en el 3%"
    pc <- regmatches(x, gregexpr("\\d+(,\\d+)?\\s*(%|por ciento)", x))[[1]]
    expect_equal(pc[realidad:::.ipc_pc_cercano(x, pc)], "3%")
})

test_that("sin mención del IPC no se elige ningún porcentaje", {
    x <- "el paro bajó un 2% y los salarios subieron un 4%"
    pc <- regmatches(x, gregexpr("\\d+(,\\d+)?\\s*(%|por ciento)", x))[[1]]
    expect_true(is.na(realidad:::.ipc_pc_cercano(x, pc)))
})

test_that("(*UCP): \\b reconoce el final de palabra tras vocal acentuada", {
    # sin (*UCP), PCRE no ve el límite de palabra tras «ó» y «cerró»,
    # «subió» o «bajó» no casaban nunca (hallado el 2026-12-05)
    expect_false(grepl("\\bcerr[óo]\\b", "el IPC cerró en el 2,9%",
        perl = TRUE))
    expect_true(grepl("(*UCP)\\bcerr[óo]\\b", "el IPC cerró en el 2,9%",
        perl = TRUE))
})

# el catálogo se lee desde la raíz del repositorio; testthat corre dentro de
# tests/testthat
.cat_viv <- function()
    vivienda_series(testthat::test_path("../../modelo/contraste",
        "vivienda_series.csv"))

test_that("vivienda: la oferta no se compara con series de precio", {
    # «la oferta de alquiler ha bajado un 30 %» se dio por buena contra el
    # IPVA (precios) el 2026-12-08: no deben quedar series comparables
    m <- vivienda_magnitud("la oferta de alquiler ha disminuido un 30 %")
    expect_equal(m, "oferta")
    expect_equal(nrow(vivienda_comparables(m, .cat_viv())), 0L)
})

test_that("vivienda: cada magnitud va con sus series", {
    cmp <- function(x)
        vivienda_comparables(vivienda_magnitud(x), .cat_viv())$clave
    expect_true("ine_ipva" %in% cmp("los alquileres subieron un 2,7 % en 2022"))
    expect_equal(cmp("se vendieron 50.000 viviendas menos"),
        "ine_compraventas")
    expect_true(all(c("mivau_tasada", "tinsa_imie") %in%
        cmp("el precio de tasación cayó un 3 %")))
})
