# Piezas delicadas de los scripts pasados de Python a R (2026-11-25): tienen
# que dar exactamente lo mismo que Python para que los ids y las reglas no
# cambien.

test_that(".vz_py escribe los números como repr() de Python", {
    expect_equal(.vz_py(0), "0.0")
    expect_equal(.vz_py(299.2), "299.2")
    expect_equal(.vz_py(600), "600.0")
    expect_equal(.vz_py(0.1 + 0.2), "0.30000000000000004")
    expect_equal(.vz_py(NULL), "None")
    expect_equal(.vz_py(NA), "None")
})

test_that(".vz_frases corta como re.split y conserva el trozo vacío final", {
    expect_equal(.vz_frases("Hola. ¿Qué tal? Bien"),
                 c("Hola.", "¿Qué tal?", "Bien"))
    expect_equal(.vz_frases("Hola. "), c("Hola.", ""))
    expect_equal(.vz_frases("sin punto"), "sin punto")
})

test_that(".vz_sin y .fe_norm normalizan como Python", {
    expect_equal(.vz_sin("  Ñandú   PÉREZ "), "nandu perez")
    expect_equal(.fe_norm("María-José Núñez, (PP)"), "maria jose nunez pp")
})

test_that("los patrones de voces reconocen letras acentuadas", {
    P <- .vz_P()
    m <- .vz_m(P$SOY, "Buenos días, soy Óscar López y vengo")
    expect_equal(m$g1, "Óscar López")
})
