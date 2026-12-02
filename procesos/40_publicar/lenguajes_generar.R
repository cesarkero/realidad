#!/usr/bin/env Rscript
# Lenguajes de la web (2026-11-21, propuesta 20261120-141749-c9f7d5 aprobada por
# el usuario; código: asistente:claude).
# Barra apilada de lenguajes «como la de GitHub» en el desplegable «Proceso»
# (web/estilo/progreso.html).
# Cuenta bytes de código por lenguaje SOLO de lo que entraría en el repositorio
# público:
#   git ls-files --cached --others --exclude-standard  (respeta la lista blanca
#   de .gitignore: sin datos, fuentes ni claves).
# Como GitHub linguist, deja fuera: documentación (docs/, *.md), lo generado
# (man/*.Rd de roxygen2), lo de terceros (web/estilo/terceros/, *.min.js) y los
# formatos de datos (csv, json, txt, yml…).
# Lenguaje por extensión; un .html cuenta entero como HTML (sus <script> no
# cuentan aparte), igual que linguist.
# Salida: web/datos/lenguajes.json  {fecha, total_bytes, lenguajes: [{lenguaje,
# bytes, pct, archivos, color}]} Uso: Rscript
# procesos/40_publicar/lenguajes_generar.R   (lo llama
# procesos/40_publicar/diario.R)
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
# Contar una copia antigua (2026-11-27, usuario): --copia=<carpeta>
# --fecha=<AAAA-MM-DD> [--tipo=copia|reconstruida] solo escribe su fila del
# histórico, sin JSON ni caché. Lo usa codigo_historico_reconstruir.R.
arg <- function(k) {
    v <- grep(paste0("^--", k, "="), commandArgs(TRUE), value = TRUE)[1]
    sub("^--[a-z]+=", "", v)
}
proyecto <- raiz
copia <- arg("copia")
if (!is.na(copia)) {
    raiz <- normalizePath(copia)
    if (!dir.exists(file.path(raiz, ".git")))
        system2("git", c("-C", shQuote(raiz), "init", "-q"))
}

# extensión -> lenguaje y color de GitHub linguist (languages.yml)
LENG <- data.frame(
    ext = c("r", "py", "js", "qmd", "scss", "html", "sh", "sql", "css"),
    lenguaje = c(
        "R", "Python", "JavaScript", "Quarto", "SCSS", "HTML", "Shell", "SQL",
        "CSS"
    ),
    color = c(
        "#198CE7", "#3572A5", "#f1e05a", "#75AADB", "#c6538c", "#e34c26",
        "#89e051", "#e38c00", "#663399"
    ),
    stringsAsFactors = FALSE
)
FUERA <- c(
    "^docs/", # documentación y demo generada (linguist: documentation)
    "^man/", # .Rd generados por roxygen2 (linguist: generated)
    "(^|/)terceros/", # bibliotecas de terceros copiadas (linguist: vendored)
    "[.-]min[.](js|css)$"
) # minificados (linguist: vendored)

f <- system2(
    "git",
    c(
        "-C", shQuote(raiz), "ls-files", "--cached", "--others",
        "--exclude-standard"
    ),
    stdout = TRUE
)
f <- f[!grepl(paste(FUERA, collapse = "|"), f)]
ext <- tolower(sub(".*\\.", "", basename(f)))
f <- f[ext %in% LENG$ext]
ext <- ext[ext %in% LENG$ext]
# Un .qmd que es solo texto (notas del cuaderno, About, aviso legal) es
# documentación, no código: cuenta solo si tiene algún bloque de código
# («```{»). Respaldos, copias, archivo, bitácora y notas ya quedan fuera
# por .gitignore o por extensión (2026-11-27, usuario).
prosa <- ext == "qmd" & !vapply(file.path(raiz, f), function(p)
    any(startsWith(readLines(p, warn = FALSE), "```{")), TRUE)
f <- f[!prosa]
ext <- ext[!prosa]
bytes <- file.size(file.path(raiz, f))
ok <- !is.na(bytes)
# Caché (2026-11-24): si ningún archivo contado cambió de tamaño ni de fecha
# desde la última vez (y el JSON existe), no se rehace. Lo llama cada hora
# procesos/40_publicar/publicar_hora.sh; con "--forzar" se rehace siempre.
salida <- file.path(raiz, "web/datos/lenguajes.json")
firma_f <- file.path(raiz, "data/.lenguajes_firma")
info <- file.info(file.path(raiz, f))
firma <- paste(
    c(f, info$size, as.numeric(info$mtime)), collapse = "|"
)
firma <- unname(tools::md5sum({
    tf <- tempfile(); writeLines(firma, tf); tf
}))
if (is.na(copia) && !"--forzar" %in% commandArgs(TRUE) &&
    file.exists(salida) &&
    file.exists(firma_f) && identical(readLines(firma_f, 1), firma)) {
    message("lenguajes.json: sin cambios")
    quit(save = "no")
}
x <- merge(aggregate(list(bytes = bytes[ok]), list(ext = ext[ok]), sum),
    aggregate(list(archivos = bytes[ok]), list(ext = ext[ok]), length),
    by = "ext"
)
x <- merge(x, LENG, by = "ext")
x <- x[order(-x$bytes), ]
# El tamaño en el tiempo cuenta todo el código (también .qmd y .sql), para
# no romper la serie; la barra, como GitHub (2026-12-02, propuesta
# 20261201-232214-4a5d66 aprobada por el usuario): linguist trata .qmd como
# RMarkdown de tipo prosa y .sql como datos, y no salen en la barra.
tot_todo <- sum(x$bytes)
x <- x[!x$lenguaje %in% c("Quarto", "SQL"), ]
tot <- sum(x$bytes)
x$pct <- round(100 * x$bytes / tot, 1)
# Tamaño del código en el tiempo (2026-11-27, usuario): archivos y líneas de
# lo mismo que cuenta la barra (código, sin datos, documentación ni
# terceros), para ver si el repositorio crece o se aligera. Una fila por
# día en data/lenguajes_historico.csv (la del día se reescribe). `tipo`:
# «real» (este guion, desde el 27-11-2026), «copia» (respaldo diario del
# código) o «reconstruida» (aproximada, codigo_historico_reconstruir.R).
# `peso`: bytes sin espacios en blanco, que no cambian al partir líneas ni
# al cambiar la sangría (el formato a 80 columnas del 25/26-11 subió las
# líneas un 50 % sin añadir código); es la medida que se pinta.
ESP <- as.raw(c(9L, 10L, 11L, 12L, 13L, 32L))
cuentas <- vapply(file.path(raiz, f[ok]), function(p) {
    b <- readBin(p, "raw", file.size(p))
    c(sum(b == as.raw(10L)) + (length(b) > 0 &&
        b[length(b)] != as.raw(10L)), sum(!b %in% ESP))
}, c(0, 0))
lineas <- cuentas[1, ]
peso <- sum(cuentas[2, ])
hist_f <- file.path(proyecto, "data/lenguajes_historico.csv")
hoy <- data.frame(fecha = if (is.na(arg("fecha"))) format(Sys.Date()) else
    arg("fecha"), archivos = sum(ok), lineas = sum(lineas), bytes = tot_todo,
    peso = peso,
    tipo = if (is.na(copia)) "real" else if (is.na(arg("tipo"))) "copia" else
        arg("tipo"))
h <- if (file.exists(hist_f)) utils::read.csv(hist_f) else hoy[0, ]
if (!"tipo" %in% names(h)) h$tipo <- rep("real", nrow(h))
if (!"peso" %in% names(h)) h$peso <- rep(NA_real_, nrow(h))
h <- h[names(hoy)]
h <- rbind(h[h$fecha != hoy$fecha, ], hoy)
h <- h[order(h$fecha), ]
utils::write.csv(h, hist_f, row.names = FALSE)
if (!is.na(copia)) {
    message(hoy$fecha, " (", hoy$tipo, "): ", hoy$archivos, " archivos, ",
        hoy$lineas, " líneas, ", hoy$peso, " bytes sin espacios")
    quit(save = "no")
}
js <- list(
    fecha = format(Sys.Date()), total_bytes = tot,
    total_archivos = sum(ok), total_lineas = sum(lineas),
    historico = lapply(seq_len(nrow(h)), function(i) as.list(h[i, ])),
    lenguajes = lapply(seq_len(nrow(x)), function(i)
        list(
            lenguaje = x$lenguaje[i], bytes = x$bytes[i], pct = x$pct[i],
            archivos = x$archivos[i], color = x$color[i]
        ))
)
dir.create(file.path(raiz, "web/datos"), showWarnings = FALSE)
jsonlite::write_json(
    js, file.path(raiz, "web/datos/lenguajes.json"), auto_unbox = TRUE,
    pretty = FALSE
)
writeLines(firma, firma_f)
message(
    "lenguajes.json: ", nrow(x), " lenguajes, ", format(tot, big.mark = " "),
    " bytes, ", sum(ok), " archivos, ", format(sum(lineas), big.mark = " "),
    " líneas"
)
