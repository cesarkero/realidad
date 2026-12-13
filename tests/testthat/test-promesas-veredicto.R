# regla:promesa-veredicto-v1
pr <- function(src, fecha, texto, estado = "", cob = "total") data.frame(
    id = "X1", src = src, fecha = fecha, texto = texto, estado = estado,
    cobertura = cob, stringsAsFactors = FALSE)
v <- function(p, f = "Aprobaremos una ley de montes de socios.")
    promesa_veredicto(f, p, dir = "../../modelo/promesas")

test_that("acto firme total = cumplida; parte explicita = parcial", {
    expect_equal(v(pr("BOE", "2025-03-01", "Ley 1/2025"))$veredicto,
        "cumplida")
    expect_equal(v(pr("BOE", "2025-03-01", "Ley 1/2025", cob = "parte"))$
        veredicto, "parcial")
})
test_that("tema afin o sin prueba = incumplida por ausencia", {
    r <- v(pr("BOE", "2025-03-01", "Ley 1/2025", cob = "afin"))
    expect_equal(c(r$veredicto, r$motivo), c("incumplida", "ausencia"))
    expect_equal(v(NULL)$motivo, "ausencia")
})
test_that("caducada = incumplida; en tramite no pasa de parcial", {
    r <- v(pr("CONGRESO", "2024-03-01", "Proyecto de Ley X", "Caducado"))
    expect_equal(c(r$veredicto, r$motivo), c("incumplida", "frustrada"))
    r <- v(pr("CONGRESO", "2024-03-01", "Proyecto de Ley X", "En trámite"))
    expect_equal(c(r$veredicto, r$motivo), c("parcial", "en_tramite"))
})
test_that("acto previo o posterior al periodo no cuenta a favor", {
    expect_equal(v(pr("BOE", "2023-08-22", "RD 729/2023"))$motivo,
        "ausencia_previa")
    expect_equal(v(pr("CM", "2026-10-13", "Licitacion"))$motivo, "ausencia")
})
test_that("verbo de esfuerzo = no comprobable y explica por que", {
    r <- promesa_veredicto("Ampliaremos los programas de concienciacion",
        NULL, dir = "../../modelo/promesas")
    expect_equal(r$veredicto, "no_comprobable")
    r <- promesa_veredicto("Ampliaremos los programas de concienciación",
        NULL, dir = "../../modelo/promesas")
    expect_match(r$porque, "sensibilización")
})
test_that("sin cobertura valorada no se afirma nada", {
    expect_true(is.na(v(pr("BOE", "2025-03-01", "Ley", cob = NA))$veredicto))
})

test_that("el estado del BOE se lee de los metadatos archivados", {
    d <- tempfile()
    dir.create(d)
    w <- function(id, s) writeLines(sprintf(
        '{"data":[{"estatus_derogacion":"%s"}]}', s),
        file.path(d, paste0(id, "_metadatos.json")))
    w("A", "S")
    w("B", "N")
    expect_equal(promesa_estado_boe("A", d), "derogada")
    expect_equal(promesa_estado_boe("B", d), "vigente")
    expect_equal(promesa_estado_boe("C", d), "")
    r <- promesa_veredicto("Aprobaremos la ley X", data.frame(id = "B1",
        src = "BOE", fecha = "2025-03-01", texto = "RDL 1/2025",
        estado = "derogada", cobertura = "total", stringsAsFactors = FALSE),
        dir = "../../modelo/promesas")
    expect_equal(r$motivo, "frustrada")
})

test_that("patrones de veredicto_vago.csv (13-12): fragmentos y exterior", {
    nc <- function(f) promesa_veredicto(f, NULL,
        dir = "../../modelo/promesas")$motivo == "vago"
    expect_true(nc("Pondremos en marcha el."))
    expect_true(nc("Impulsaremos su sostenimiento económico."))
    expect_true(nc("Impulsaremos la reforma de la Presidencia de la UE."))
    expect_true(nc("Impulsaremos las negociaciones para un acuerdo internacional."))
    expect_true(nc("Mejoraremos la percepción de la sociedad sobre X."))
    expect_false(nc("Aprobaremos una ley de montes de socios."))
    expect_false(nc("Crearemos un comité para las mismas clínicas."))
})
