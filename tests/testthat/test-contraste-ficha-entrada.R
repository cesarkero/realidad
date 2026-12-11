# Entrada por ficha de las reglas (2026-12-11): casos fijos, sin base.
h <- utils::read.csv(testthat::test_path("../../modelo/contraste/smi_boe.csv"),
    stringsAsFactors = FALSE, encoding = "UTF-8")
h <- h[order(h$anio), ]
f <- function(...) ficha_entrada(modifyList(list(tiene_valor = TRUE,
    cita_tercero = FALSE, subtipo = "total", ambito_tipo = "espana",
    periodo = "2024", unidad = "euros", valor_num = 1134,
    indicador = "salario mínimo", cifra_literal = "1134 euros"), list(...)))

test_that("la ficha da cifra y año; sin ficha, la regla lee el texto", {
    x <- "Este Gobierno lo ha subido a 1134 euros, mientras ustedes."
    expect_true(is.na(.smi4_juzgar(x, "2024-11-27", h)$estado))
    expect_equal(.smi4_juzgar(x, "2024-11-27", h, f())$estado, "coincide")
})

test_that("una ficha que no sirve o de otro indicador no contrasta", {
    x <- "El salario mínimo está en 1134 euros."
    j <- function(...) .smi4_juzgar(x, "2024-11-27", h, f(...))
    expect_match(j(cita_tercero = TRUE)$motivo, "cita de tercero")
    expect_match(j(subtipo = "propuesta")$motivo, "propuesta")
    expect_match(j(indicador = "IPC e inflación")$motivo, "no es del SMI")
    expect_match(j(unidad = "personas")$motivo, "unidad incompatible")
    expect_match(.smi4_juzgar(x, "2024-11-27", h, ficha_entrada(NULL))$motivo,
        "sin ficha")
})

test_that("afiliación toma el mes de la ficha", {
    s <- c("2026-02" = 21670636, "2026-01" = 21500000)
    g <- function(periodo = "2026-02")
        .afi3_juzgar("La afiliación roza los 21,7 millones.", "2026-03-03", s,
            ficha = f(periodo = periodo, unidad = "personas",
                valor_num = 21.7e6, cifra_literal = "21,7 millones",
                indicador = "afiliación a la Seguridad Social"))
    expect_equal(g()$estado, "coincide")
    expect_match(g(periodo = "2026-07")$motivo, "periodo sin dato")
})
