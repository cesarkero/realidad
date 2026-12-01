# Criterio común de tolerancia para contrastar cifras dichas (R/contraste_tolerancia.R).
test_that("tolerancia_relacion() lee «más de» y «menos de»", {
    expect_equal(tolerancia_relacion("hay más de dos millones"), ">")
    expect_equal(tolerancia_relacion("menos de 300.000 personas"), "<")
    expect_equal(tolerancia_relacion("son 300.000 personas"), "=")
})

test_that("tolerancia_comparar(): ±5 %, ±10 % con aproximativo y desigualdades", {
    expect_true(tolerancia_comparar(104, 100)$ok)
    expect_false(tolerancia_comparar(106, 100)$ok)
    expect_true(tolerancia_comparar(108, 100, "casi 108")$ok)
    expect_equal(tolerancia_comparar(108, 100, "unos 108")$tol, 0.10)
    expect_true(tolerancia_comparar(100, 120, "más de 100")$ok)
    expect_false(tolerancia_comparar(100, 90, "más de 100")$ok)
})

test_that("tolerancia_cuota(): puntos a partir del 20 %, relativo por debajo", {
    expect_true(tolerancia_cuota(44, 40)$ok)
    expect_equal(tolerancia_cuota(44, 40)$unidad, "puntos")
    expect_false(tolerancia_cuota(7, 12)$ok)
    expect_equal(tolerancia_cuota(7, 12)$unidad, "relativo")
})

test_that("cifra_redonda()", {
    expect_true(cifra_redonda(750000))
    expect_true(cifra_redonda(5500))
    expect_false(cifra_redonda(5432))
    expect_false(cifra_redonda(12.5))
})
