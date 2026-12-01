#!/usr/bin/env Rscript
# Glosario común de la web (2026-11-17, petición del usuario).
# Fuente única: modelo/glosario/terminos.csv (editable). Genera:
#   about/glosario.md          -> sección «Glosario» de about.qmd, con un ancla
#   por término (#g-<id>)
#   web/datos/glosario.json    -> para tooltips en cualquier página ({id:
#   {termino, definicion, url}})
# Uso: Rscript procesos/40_publicar/glosario_generar.R   (lo llama también
# procesos/40_publicar/diario.R)
raiz <- normalizePath(file.path(dirname(normalizePath(sub("^--file=", "",
    grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))), "..", ".."))
if (is.na(raiz) || !dir.exists(file.path(raiz, "modelo"))) raiz <- getwd()
g <- utils::read.csv(file.path(raiz, "modelo/glosario/terminos.csv"),
    stringsAsFactors = FALSE, encoding = "UTF-8")
g[is.na(g)] <- ""
stopifnot(!anyDuplicated(g$id), all(grepl("^[a-z0-9-]+$", g$id)))

grupos <- unique(g$grupo)
md <- c("## Glosario {#glosario}", "",
    paste0("Conceptos económicos, estadísticos y de verificación que usa la ",
        "web, explicados para todo el público. Cada término tiene su enlace ",
        "propio para citarlo desde cualquier página."), "")
for (gr in grupos) {
    x <- g[g$grupo == gr, ]
    x <- x[order(tolower(x$termino)), ]
    md <- c(md, paste0("### ", gr), "")
    for (i in seq_len(nrow(x))) {
        md <- c(md, sprintf("[%s]{#g-%s}", x$termino[i], x$id[i]),
            paste0(":   ", x$definicion[i],
                if (nzchar(x$ejemplo[i])) paste0(" *Ejemplo:* ",
                    x$ejemplo[i]) else ""), "")
    }
}
writeLines(md, file.path(raiz, "about/glosario.md"), useBytes = TRUE)

js <- stats::setNames(lapply(seq_len(nrow(g)), function(i)
    list(termino = g$termino[i], definicion = g$definicion[i],
        url = paste0("about.html#g-", g$id[i]))), g$id)
for (d in c("web/datos", "web/_site/datos")) if (dir.exists(file.path(raiz, d)))
    jsonlite::write_json(js, file.path(raiz, d, "glosario.json"),
        auto_unbox = TRUE, pretty = FALSE)
message(sprintf("Glosario: %d términos en %d grupos", nrow(g), length(grupos)))
