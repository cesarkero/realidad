# Reglas v4 del SMI y v3 de afiliación (2026-12-11): casos fijos, sin base.
h <- utils::read.csv(testthat::test_path("../../modelo/contraste/smi_boe.csv"),
    stringsAsFactors = FALSE, encoding = "UTF-8")
h <- h[order(h$anio), ]

test_that("smi-v4: subida acumulada desde 2018", {
    r <- .smi4_juzgar("El SMI ha subido un 66% desde 2018.", "2026-11-05", h)
    expect_equal(r$estado, "coincide")
    r <- .smi4_juzgar("El salario mínimo ha subido un 75% desde 2018.",
        "2026-11-17", h)
    expect_equal(r$estado, "no_coincide")
})

test_that("smi-v4: cuantía vigente y cuantía ajena", {
    r <- .smi4_juzgar("El salario mínimo está en 1184 euros al mes.",
        "2025-02-26", h)
    expect_equal(r$estado, "coincide")
    r <- .smi4_juzgar("Un salario mínimo de 1.123 euros de IRPF.",
        "2024-01-22", h)
    expect_true(is.na(r$estado))
})

test_that("smi-v4: propuestas y porcentajes de otra cosa no se juzgan", {
    r <- .smi4_juzgar("Vamos a subir el salario mínimo un 66% en 2027.",
        "2026-11-05", h)
    expect_true(is.na(r$estado))
    r <- .smi4_juzgar("Sube el sueldo de los funcionarios un 4,5%; y el SMI.",
        "2026-11-17", h)
    expect_true(is.na(r$estado))
})

test_that("afiliacion-v3: total en millones frente a la serie", {
    s <- c("2026-10" = 22624165, "2026-09" = 22437553)
    r <- .afi3_juzgar("Hay 22,6 millones de afiliados.", "2026-11-10", s)
    expect_equal(r$estado, "coincide")
    r <- .afi3_juzgar("Hay 3,4 millones de autónomos afiliados.",
        "2026-11-10", s)
    expect_true(is.na(r$estado))
    r <- .afi3_juzgar("Aspiraba a 22,6 millones de afiliados.",
        "2026-11-10", s)
    expect_true(is.na(r$estado))
})
