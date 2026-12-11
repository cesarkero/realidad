# El cargo del clip solo es de quien va en aposición (2026-12-10): «El
# diputado del PP ha dicho…, tras lo que Angélica Rubio…» habla de otro.
test_that(".vin_aposicion distingue aposición de otro sujeto", {
    f1 <- "El diputado del PP, Manuel Cobo, dice X"
    cab <- "El diputado del PP"
    expect_true(.vin_aposicion(f1, cab, regexpr("Manuel", f1)))
    f2 <- paste0("El diputado del PP ha afirmado que Sánchez es X, tras lo ",
                 "que Angélica Rubio le ha preguntado")
    expect_false(.vin_aposicion(f2, cab, regexpr("Angélica", f2)))
    expect_false(.vin_aposicion(f2, cab, -1))
})
