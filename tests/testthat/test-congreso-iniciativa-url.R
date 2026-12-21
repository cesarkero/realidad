test_that("congreso_iniciativa_url da la ficha pública de la iniciativa", {
    u <- congreso_iniciativa_url(c("121/000011/0000", "122/000243/0000", NA),
        c("Leg.15", "XV", "Leg.15"))
    expect_match(u[1], "_iniciativas_legislatura=XV&", fixed = TRUE)
    expect_match(u[1], "_iniciativas_id=121%2F000011%2F0000$")
    expect_match(u[2], "legislatura=XV&_iniciativas_id=122%2F000243%2F0000",
        fixed = TRUE)
    expect_true(is.na(u[3]))
})
