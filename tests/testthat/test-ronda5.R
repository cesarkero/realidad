# Piezas comunes de la ronda 5 (2026-11-24, notas/plan_limpieza.md): JSON con
# sangría, title() y bool() como Python, y códigos de seudónimo idénticos a
# los del .py (valores de referencia calculados con Python y una sal de
# prueba, no la real).

test_that(".py_json_ind() escribe como json.dump(indent=)", {
    x <- list(a = list(1L, 2.5), b = stats::setNames(list(), character(0)))
    expect_identical(
        .py_json_ind(x, 1L),
        "{\n \"a\": [\n  1,\n  2.5\n ],\n \"b\": {}\n}"
    )
    expect_identical(.py_json_ind(list(t = "ñ"), NULL, ascii = TRUE),
                     "{\"t\": \"\\u00f1\"}")
})

test_that(".py_title() y .py_bool() siguen a Python", {
    expect_identical(.py_title("d'ARTAGNAN 1a"), "D'Artagnan 1A")
    expect_false(.py_bool(list()))
    expect_false(.py_bool(""))
    expect_true(.py_bool(list(1)))
    expect_false(.py_bool(0L))
})

test_that(".bls_codigo() da los mismos códigos que el HMAC del .py", {
    expect_identical(
        .bls_codigo("sal-de-prueba", c("x", "youtube"), c("123", "UC\u00f1")),
        c("794T4NVHLKX9", "HZDBSMG2B9PB")
    )
})
