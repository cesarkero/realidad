# regla:promesa-medible-v1
test_that("una norma con nombre o una cifra es medible", {
    expect_true(promesa_medible(paste("Reformar el artículo 24 bis de la",
        "Ley 27/2013 de Racionalización y."))$medible)
    expect_true(promesa_medible(paste("Eliminar la obligatoriedad del",
        "recurso de alzada y hacerlo potestativo."))$medible)
    expect_true(promesa_medible("Reduciremos el IVA al 10 % en libros")$medible)
})

test_that("un verbo de esfuerzo sin objeto no lo es", {
    m <- promesa_medible("Impulsaremos medidas para mejorar la salud mental.")
    expect_false(m$medible)
    expect_match(m$por_que, "esfuerzo")
    expect_false(promesa_medible("Aumentar la igualdad de todos.")$medible)
})
