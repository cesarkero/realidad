# ENCUESTAS (2026-11-24; notas/plan_encuestas.md). Viene de RCIS
# (procesos/03_referencias.R y procesos/30_comprobar_js.mjs).
#   1. D'Hondt: casos de manual y el resultado oficial de 2023 (350 escaños,
#      candidatura a candidatura) con los votos de la JEC.
#   2. LOREG art. 162: los escaños del RD 806/2026 con el Padrón 2025.
#   3. JavaScript = R (procesos/90_mantener/encuestas_comprobar_js.mjs).
# Las pruebas con datos se saltan fuera del repositorio.
raiz_enc <- function() {
    d <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
    if (dir.exists(file.path(d, "data", "encuestas"))) d else NA_character_
}

test_that("D'Hondt de manual: cocientes, barrera y desempate", {
    # 3 escaños: 50.000, 30.000 y 15.000 → 2, 1, 0
    e <- encuestas_dhondt(c(A = 50000, B = 30000, C = 15000), 3)
    expect_equal(unname(e), c(2L, 1L, 0L))
    # la barrera deja fuera a quien no llega al 3 % de los válidos
    e <- encuestas_dhondt(c(A = 600, B = 380, C = 20), 5, validos = 1000)
    expect_equal(unname(e["C"]), 0L)
    # empate de cocientes: gana quien tiene más votos (art. 163.1.d)
    e <- encuestas_dhondt(c(A = 200, B = 100), 2)
    expect_equal(unname(e), c(2L, 0L))
    expect_equal(sum(encuestas_dhondt(c(A = 1, B = 1, C = 1), 0)), 0L)
})

test_that("D'Hondt con los votos de 2023 da los escaños oficiales", {
    r <- raiz_enc()
    skip_if(is.na(r), "data/encuestas no disponible")
    lee <- function(f) {
        utils::read.csv(
            file.path(r, "data", "encuestas", f),
            colClasses = c(cod_prov = "character")
        )
    }
    v <- lee("congreso_2023_votos_candidaturas.csv")
    res <- lee("congreso_2023_resumen_provincias.csv")
    esc <- lee("escanos_congreso_2023_2026.csv")
    v$cand <- v$candidatura
    calc <- encuestas_dhondt_provincias(
        data.frame(prov = v$cod_prov, cand = v$cand, votos = v$votos),
        stats::setNames(esc$escanos_2023, esc$cod_prov),
        stats::setNames(res$validos, res$cod_prov)
    )
    k <- match(paste(v$cod_prov, v$cand), paste(calc$prov, calc$cand))
    expect_equal(calc$escanos[k], as.integer(v$escanos))
    expect_equal(sum(calc$escanos), 350L)
})

test_that("LOREG art. 162 con el Padrón 2025 = RD 806/2026", {
    r <- raiz_enc()
    skip_if(is.na(r), "data/encuestas no disponible")
    esc <- utils::read.csv(
        file.path(r, "data", "encuestas", "escanos_congreso_2023_2026.csv"),
        colClasses = c(cod_prov = "character")
    )
    # población de derecho por provincia del Padrón a 1-01-2025 (tabla 29005)
    old <- options(realidad.raiz = r)
    on.exit(options(old))
    calc <- encuestas_loreg_escanos(encuestas_poblacion_provincias())
    expect_equal(
        unname(calc[esc$cod_prov]), as.integer(esc$escanos_2026)
    )
    expect_equal(sum(calc), 350L)
})

test_that("el modelo en JavaScript da lo mismo que en R", {
    r <- raiz_enc()
    skip_if(is.na(r), "data/encuestas no disponible")
    skip_if(Sys.which("node") == "", "node no está instalado")
    f <- file.path(r, "web", "datos", "encuestas", "cis_3584_modelo.json")
    skip_if(!file.exists(f), "sin cis_3584_modelo.json")
    s <- system2(
        "node",
        file.path(r, "procesos", "90_mantener", "encuestas_comprobar_js.mjs"),
        stdout = TRUE, stderr = TRUE
    )
    expect_true(any(grepl("^OK", s)), info = paste(s, collapse = "\n"))
})

test_that("otros métodos de reparto dan en Cáceres 2023 lo calculado a mano", {
    v <- c(
        PSOE = 91692, PP = 89633, VOX = 32076, SUMAR = 16354, BQEX = 1922,
        "Somos Cc" = 963, PACMA = 814, FO = 316, "PUM+J" = 249,
        "RECORTES CERO" = 111
    )
    r <- function(m) {
        unname(encuestas_reparto(v, 4, 235851, metodo = m)[1:4])
    }
    expect_equal(r("dhondt"), c(2L, 2L, 0L, 0L))
    expect_equal(r("sainte_lague"), c(2L, 1L, 1L, 0L))
    expect_equal(r("sl14"), c(2L, 2L, 0L, 0L))
    expect_equal(r("sl12"), c(2L, 2L, 0L, 0L))
    expect_equal(r("hare"), c(2L, 2L, 0L, 0L))
    expect_equal(r("droop"), c(2L, 2L, 0L, 0L))
    # D'Hondt por reparto = D'Hondt de manual
    expect_equal(
        encuestas_reparto(v, 4, 235851), encuestas_dhondt(v, 4, 235851)
    )
    # VOX necesita 44.817 votos (el cociente del PP es 44.816,5) o 8.494
    # si se los quita al PP
    w <- v
    w[["VOX"]] <- 44817
    expect_equal(encuestas_reparto(w, 4, 235851)[["VOX"]], 1L)
    w[["VOX"]] <- 44816
    expect_equal(encuestas_reparto(w, 4, 235851)[["VOX"]], 0L)
    w <- v
    w[["VOX"]] <- 32076 + 8494
    w[["PP"]] <- 89633 - 8494
    expect_equal(encuestas_reparto(w, 4, 235851)[["VOX"]], 1L)
    w[["VOX"]] <- 32076 + 8493
    w[["PP"]] <- 89633 - 8493
    expect_equal(encuestas_reparto(w, 4, 235851)[["VOX"]], 0L)
})

test_that("Gallagher: 0 si es proporcional y valor conocido", {
    expect_equal(encuestas_gallagher(c(50, 50), c(1, 1)), 0)
    # 60-40 de votos y 100-0 de escaños: √(½(40² + 40²)) = 40
    expect_equal(encuestas_gallagher(c(60, 40), c(2, 0)), 40)
})
