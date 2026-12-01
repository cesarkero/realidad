#!/usr/bin/env Rscript
# Registro de correcciones (2026-11-20, usuario; subagente hechos).
# Fuente única: modelo/correcciones/correcciones.csv (fecha, pestana,
# pieza_o_ficha, enlace, antes, ahora, porque, fuente, autor).
# Genera about/correcciones.md (sección «Registro de correcciones» de About; lo
# incluye about.qmd). Sin datos de quien pide la corrección.
# HECHOS lee el mismo CSV en hechos_exportar() y marca «Corregido el DD-MM-AAAA»
# en cada afirmación o ficha afectada.
# Uso: Rscript procesos/40_publicar/correcciones_generar.R
raiz <- normalizePath(
    file.path(
        dirname(
            normalizePath(
                sub(
                    "^--file=", "",
                    grep("^--file=", commandArgs(FALSE), value = TRUE)[1]
                )
            )
        ),
        "..", ".."
    )
)
if (is.na(raiz) || !dir.exists(file.path(raiz, "modelo"))) raiz <- getwd()
z <- utils::read.csv(
    file.path(raiz, "modelo/correcciones/correcciones.csv"),
    colClasses = "character", encoding = "UTF-8", na.strings = character(0)
)
stopifnot(all(grepl("^\\d{4}-\\d{2}-\\d{2}$", z$fecha)))
z <- z[order(z$fecha, decreasing = TRUE), ]
esc <- function(x) gsub("\\s*\\n\\s*", " ", gsub("\\|", "\\\\|", x))
dmy <- function(f) format(as.Date(f), "%d-%m-%Y")
donde <- ifelse(
    nzchar(z$enlace), sprintf("[%s](%s)", esc(z$pestana), z$enlace),
    esc(z$pestana)
)
porque <- paste0(
    esc(z$porque),
    ifelse(nzchar(z$fuente), sprintf(" ([fuente](%s))", z$fuente), "")
)
autor <- ifelse(
    grepl("^asistente:", z$autor), paste0("`", z$autor, "`, sin verificar"),
    paste0("`", z$autor, "`")
)
md <- c(
    "## Registro de correcciones {#registro-correcciones}", "",
    paste0(
        "Cada corrección de una afirmación, una ficha o un dato queda ",
        "aquí con su fecha, lo que decía, lo que dice ahora, el porqué y ",
        "la fuente. Sin datos de quien la pidió. En DICEN, la afirmación ",
        "corregida lleva la marca «Corregido el …» con este detalle. Para ",
        "pedir una corrección: [Correcciones y retiradas](#correcciones)."
    ),
    "", "| Fecha | Dónde | Antes | Ahora | Por qué y fuente | Autoría |",
    "|---|---|---|---|---|---|",
    sprintf(
        "| %s | %s | %s | %s | %s | %s |", dmy(z$fecha), donde, esc(z$antes),
        esc(z$ahora), porque, autor
    ),
    ""
)
writeLines(md, file.path(raiz, "about/correcciones.md"), useBytes = TRUE)
message(sprintf("Correcciones: %d filas en about/correcciones.md", nrow(z)))
