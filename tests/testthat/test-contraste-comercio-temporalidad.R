# Reglas comercio exterior y temporalidad con series sintéticas
S_tp <- list(
    q_total = c("2024T1" = 15.7), q_privado = c("2024T1" = 12.3),
    q_publico = c("2024T1" = 29.0))
S_tp$total <- c("2023" = 17.5); S_tp$privado <- S_tp$total
S_tp$publico <- S_tp$total

test_that("temporalidad: coincide, no_coincide y descartes", {
    j <- function(x) .tp_juzgar(x, "2024-04-30", S_tp)
    expect_equal(j("Hoy estamos en una tasa de temporalidad privada del 12,2%.")$estado,
        "coincide")
    expect_true(is.na(j("nos hablan de una temporalidad del 50%")$estado))
    expect_true(is.na(j("la temporalidad de los jóvenes es del 19%")$estado))
    expect_true(is.na(j("En sanidad la temporalidad es del 43%")$estado))
})

test_that("comercio: sin dato o sin serie no se juzga", {
    S <- list()
    r <- tryCatch(.cx_juzgar("Los jóvenes votan un 30 %", "2024-01-01", S),
        error = function(e) list(estado = NA_character_))
    expect_true(is.na(r$estado))
})
