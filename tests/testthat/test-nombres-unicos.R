# Cada función o constante del paquete se define una sola vez (2026-11-24).
# Si dos archivos de R/ asignan el mismo nombre, al cargar el paquete gana
# el último por orden alfabético y el otro deja de usarse sin aviso (pasó
# con .fp_norm y .LISTAS_PROV al pasar scripts de Python a R).

test_that("ningún nombre se define dos veces en R/", {
    raiz <- testthat::test_path("..", "..")
    f <- list.files(file.path(raiz, "R"), "\\.R$", full.names = TRUE)
    skip_if(!length(f), "sin carpeta R/")
    nombres <- unlist(lapply(f, function(x) {
        e <- parse(x, keep.source = FALSE)
        n <- vapply(e, function(z) {
            asigna <- is.call(z) &&
                as.character(z[[1]])[1] %in% c("<-", "=") &&
                is.name(z[[2]])
            if (asigna) as.character(z[[2]]) else NA_character_
        }, "")
        n <- n[!is.na(n)]
        stats::setNames(rep(basename(x), length(n)), n)
    }))
    dup <- names(nombres)[duplicated(names(nombres))]
    detalle <- vapply(unique(dup), function(n) {
        paste0(n, " (", paste(nombres[names(nombres) == n], collapse = ", "),
               ")")
    }, "")
    expect(length(dup) == 0,
           paste("definidos dos veces:", paste(detalle, collapse = "; ")))
})
