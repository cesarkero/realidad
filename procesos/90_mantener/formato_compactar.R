# Junta en una línea las llamadas partidas que caben en 80 caracteres
# (2026-11-24, usuario: «compacta las llamadas cortas»).
#
#   Rscript procesos/90_mantener/formato_compactar.R archivo.R [más.R …]
#
# Tras el reformateo, algunas llamadas cortas quedaron con un argumento por
# línea. Esta herramienta busca llamadas f(…) que ocupan varias líneas y, si
# juntas caben en 80 caracteres, las deja en una. Solo junta lo que va entre
# paréntesis (ahí un salto de línea no significa nada en R) y nunca toca un
# tramo con llaves {}, comentarios o textos de varias líneas. Así solo
# cambian espacios y saltos de línea. Cada archivo se comprueba con
# formato_comprobar.R contra su versión anterior y solo se sustituye si sale
# «igual».
args <- commandArgs(TRUE)
stopifnot(length(args) >= 1)
ANCHO <- 80
raiz <- normalizePath(file.path(dirname(normalizePath(sub(
    "^--file=", "",
    grep("^--file=", commandArgs(FALSE), value = TRUE)[1]
))), "..", ".."))
comprobar <- file.path(raiz, "procesos", "90_mantener",
                       "formato_comprobar.R")

# une las líneas de un tramo: sin espacio tras «(» o «[» ni antes de «)»,
# «]» o «,»; con un espacio en el resto
unir <- function(l) {
    l <- trimws(l)
    out <- l[1]
    for (s in l[-1]) {
        pegado <- grepl("[([]$", out) || grepl("^[])},]", s)
        out <- paste0(out, if (pegado) "" else " ", s)
    }
    out
}

compactar <- function(x) {
    repeat {
        tf <- tempfile(fileext = ".R")
        writeLines(x, tf)
        p <- utils::getParseData(parse(tf, keep.source = TRUE))
        unlink(tf)
        # tramos con algo que impide juntar: llaves, comentarios y textos
        # de varias líneas
        malos <- p[p$terminal & (p$token %in% c("'{'", "'}'", "COMMENT") |
                                     (p$token == "STR_CONST" &
                                          p$line1 != p$line2)), ]
        # llamadas f(…) en varias líneas: el «expr» padre de un
        # SYMBOL_FUNCTION_CALL
        f <- p[p$token == "SYMBOL_FUNCTION_CALL", ]
        abuelos <- p$parent[match(f$parent, p$id)]
        cand <- p[p$id %in% abuelos & p$line2 > p$line1, ]
        if (!nrow(cand)) break
        cand <- cand[order(cand$line1 - cand$line2), ]   # las más largas antes
        usado <- logical(length(x))
        cambio <- FALSE
        for (i in seq_len(nrow(cand))) {
            a <- cand$line1[i]
            b <- cand$line2[i]
            if (any(usado[a:b])) next
            if (any(malos$line1 <= b & malos$line2 >= a)) next
            nueva <- paste0(sub("^(\\s*).*$", "\\1", x[a]), unir(x[a:b]))
            if (nchar(nueva) > ANCHO) next
            x <- c(x[seq_len(a - 1)], nueva, x[-seq_len(b)])
            usado <- c(usado[seq_len(a - 1)], TRUE, usado[-seq_len(b)])
            cambio <- TRUE
            break   # las posiciones cambian: se vuelve a analizar
        }
        if (!cambio) break
    }
    x
}

# Dentro de una llamada que no cabe entera, agrupa los argumentos que van
# uno por línea (con la misma sangría y cerrados en sí mismos) en líneas de
# hasta 80 caracteres.
agrupar <- function(x) {
    tf <- tempfile(fileext = ".R")
    writeLines(x, tf)
    p <- utils::getParseData(parse(tf, keep.source = TRUE))
    unlink(tf)
    malas <- unique(unlist(lapply(which(p$terminal & (
        p$token == "COMMENT" |
            (p$token == "STR_CONST" & p$line1 != p$line2))), function(i) {
        p$line1[i]:p$line2[i]
    })))
    equilibrada <- function(s) {
        s <- gsub('"([^"\\\\]|\\\\.)*"|\'([^\'\\\\]|\\\\.)*\'', '""', s)
        a <- nchar(gsub("[^([{]", "", s))
        c <- nchar(gsub("[^])}]", "", s))
        a == c
    }
    sangria <- function(s) nchar(sub("^(\\s*).*$", "\\1", s))
    out <- character(0)
    i <- 1
    n <- length(x)
    while (i <= n) {
        s <- x[i]
        ok <- !(i %in% malas) && equilibrada(s) && grepl(",\\s*$", s) &&
            !grepl("[{}]", s) && nchar(trimws(s)) > 0
        if (!ok) {
            out <- c(out, s)
            i <- i + 1
            next
        }
        # grupo de líneas-argumento seguidas con la misma sangría
        j <- i
        while (j + 1 <= n && !((j + 1) %in% malas) &&
                   sangria(x[j + 1]) == sangria(s) &&
                   equilibrada(x[j + 1]) && !grepl("[{}]", x[j + 1]) &&
                   nchar(trimws(x[j + 1])) > 0 &&
                   grepl(",\\s*$", x[j])) {
            j <- j + 1
        }
        pre <- strrep(" ", sangria(s))
        linea <- ""
        for (k in i:j) {
            trozo <- trimws(x[k])
            prueba <- if (nzchar(linea)) paste(linea, trozo) else trozo
            if (nchar(pre) + nchar(prueba) <= ANCHO || !nzchar(linea)) {
                linea <- prueba
            } else {
                out <- c(out, paste0(pre, linea))
                linea <- trozo
            }
        }
        out <- c(out, paste0(pre, linea))
        i <- j + 1
    }
    out
}

for (f in args) {
    x <- readLines(f, warn = FALSE, encoding = "UTF-8")
    y <- compactar(agrupar(compactar(x)))
    if (identical(x, y)) {
        message(f, ": sin cambios")
        next
    }
    tmp <- tempfile(fileext = ".R", tmpdir = dirname(f))
    writeLines(y, tmp, useBytes = TRUE)
    ok <- system2("Rscript", c(shQuote(comprobar), shQuote(f), shQuote(tmp)),
                  stdout = FALSE, stderr = FALSE) == 0
    if (!ok) {
        unlink(tmp)
        message(f, ": NO se sustituye (el comprobador no dice «igual»)")
        next
    }
    Sys.chmod(tmp, file.info(f)$mode)
    file.rename(tmp, f)
    message(sprintf("%s: %d → %d líneas", f, length(x), length(y)))
}
