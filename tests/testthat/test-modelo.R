# Las reglas públicas de modelo/ son CSV legibles con cabecera.
# Algunos empiezan con líneas de comentario «#» (autoría y criterio): se saltan antes de leer.
# modelo/ no va en el paquete construido (.Rbuildignore): la prueba se salta fuera del repositorio.
dir_modelo <- function() {
    d <- testthat::test_path("..", "..", "modelo")
    if (dir.exists(d)) normalizePath(d) else NA_character_
}

# Archivos que su lector parte línea a línea (no son CSV estrictos): solo se comprueba la cabecera.
solo_cabecera <- c("botlab/lenguaje_pesos.csv")

test_that("cada CSV de modelo/ se lee y tiene cabecera", {
    d <- dir_modelo()
    skip_if(is.na(d), "modelo/ no está disponible (paquete instalado)")
    csv <- list.files(d, pattern = "\\.csv$", recursive = TRUE, full.names = TRUE)
    expect_gt(length(csv), 0)
    for (f in csv) {
        rel <- sub(paste0("^", d, "/"), "", f)
        l <- readLines(f, encoding = "UTF-8", warn = FALSE)
        while (length(l) && (startsWith(l[1], "#") || !nzchar(trimws(l[1])))) l <- l[-1]
        expect_gt(length(l), 0)
        cab <- strsplit(sub("^﻿", "", l[1]), ",", fixed = TRUE)[[1]]
        expect_true(length(cab) >= 1 && all(nzchar(trimws(gsub('"', "", cab)))), info = rel)
        if (rel %in% solo_cabecera) next
        x <- tryCatch(utils::read.csv(text = paste(utils::head(l, 200), collapse = "\n"), check.names = FALSE),
                      error = function(e) e)
        expect_false(inherits(x, "error"), info = rel)
    }
})
