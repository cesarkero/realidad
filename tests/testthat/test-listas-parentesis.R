test_that(".listas_persona quita paréntesis sin comerse los apellidos", {
    f <- function(x) .listas_persona(x)$nombre
    expect_equal(
        f("Juan Carlos (Txitxo) Abascal Candas"), "Juan Carlos Abascal Candas"
    )
    expect_equal(f("Irene Jódar Pérez [SDP (PSOE-IU-MS)]"), "Irene Jódar Pérez")
    expect_equal(f("Ana Pérez (SDP (PSOE-IU-MS))"), "Ana Pérez")
    expect_equal(f("Luis Gil (Independiente)."), "Luis Gil")
    expect_equal(f("Don Pedro Sanz –el Empecinado–."), "Pedro Sanz")
    expect_equal(f("Eva Ruiz (sin cierre"), "Eva Ruiz")
})
