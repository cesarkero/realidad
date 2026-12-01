# Reparte en líneas de 80 caracteres los textos SQL de varias líneas
# (2026-11-26, usuario: punto 3 de la limpieza de R/).
#
#   Rscript procesos/90_mantener/formato_sql.R entrada.R salida.R
#
# Un SQL entre comillas que ocupa varias líneas suele quedar largo por la
# sangría de sus líneas. Esta herramienta lo vuelve a sangrar (4 espacios
# más que la línea donde empieza, conservando la sangría relativa entre sus
# líneas) y parte en un espacio lo que siga largo. Solo cambia espacios y
# saltos de línea fuera de las comillas del SQL, que SQLite no distingue;
# si la línea queda larga por el código que sigue al texto, lo pasa a la
# línea siguiente, y un comentario al final de la línea sube encima. No
# toca un SQL con «/*», barras invertidas o comillas sin cerrar. Los
# comentarios «--» del SQL suben encima como comentarios de R.
# Después, formato_comprobar.R --sql antes.R despues.R tiene que decir
# «igual».
args <- commandArgs(TRUE)
stopifnot(length(args) == 2, file.exists(args[1]))
ANCHO <- 80
CLAVES <- paste0("^\\s*(SELECT|WITH|INSERT|UPDATE|CREATE|DELETE|REPLACE|",
    "PRAGMA|ALTER|DROP|AND|OR|FROM|WHERE|JOIN|LEFT|ORDER|GROUP|COALESCE|",
    "\\(|SUM|COUNT|CASE)\\b")

bytes <- function(l, desde, hasta) {
    b <- charToRaw(l)
    r <- rawToChar(b[seq_len(length(b))[seq_along(b) >= desde &
        seq_along(b) <= hasta]])
    Encoding(r) <- "UTF-8"
    r
}

# palabras del SQL (separadas por espacios fuera de comillas simples), con
# la profundidad de paréntesis al empezar cada una
palabras <- function(v) {
    ch <- strsplit(v, "")[[1]]
    dentro <- cumsum(ch == "'") %% 2 == 1
    esp <- grepl("\\s", ch) & !dentro
    g <- cumsum(esp)
    w <- vapply(split(ch[!esp], g[!esp]), paste, "", collapse = "")
    w <- unname(w[nzchar(w)])
    prof <- vapply(w, function(t) {
        t <- gsub("'[^']*'", "", t)
        lengths(regmatches(t, gregexpr("\\(", t))) -
            lengths(regmatches(t, gregexpr("\\)", t)))
    }, 0)
    list(w = w, prof = c(0, cumsum(prof))[seq_along(w)])
}

# cláusulas que empiezan línea (fuera de paréntesis)
CLAUSULA <- c("FROM", "WHERE", "JOIN", "LEFT", "INNER", "CROSS", "GROUP",
    "ORDER", "HAVING", "LIMIT", "UNION", "VALUES", "SET", "RETURNING",
    "EXCEPT", "INTERSECT", "ON CONFLICT")

# reparte el SQL: cada cláusula en su línea con `sang` espacios y lo que no
# quepa, 4 más; la primera línea sigue al código (`antes` y la comilla)
rellenar <- function(cuerpo, antes, q, sang, cola = 0) {
    pw <- palabras(cuerpo)
    w <- pw$w
    sigue <- c(w[-1], "")
    nueva <- w %in% CLAUSULA & pw$prof <= 0
    # «LEFT JOIN», «INNER JOIN»: una sola cláusula
    nueva[w == "JOIN" & c("", w[-length(w)]) %in% c("LEFT", "INNER",
        "CROSS")] <- FALSE
    nueva[w == "ON" & sigue == "CONFLICT" & pw$prof <= 0] <- TRUE
    nueva[1] <- FALSE
    ini <- if (grepl("^\\s", cuerpo)) "" else NULL
    lin <- if (is.null(ini)) paste0(antes, q) else NULL
    out <- if (is.null(ini)) character(0) else paste0(antes, q)
    if (!is.null(ini)) lin <- strrep(" ", sang)
    vacia <- TRUE
    for (i in seq_along(w)) {
        if (nueva[i]) {
            out <- c(out, lin)
            lin <- strrep(" ", sang)
            vacia <- TRUE
        } else if (!vacia && nchar(lin) + 1 + nchar(w[i]) +
                (if (i == length(w)) cola else 0) > ANCHO - 1) {
            out <- c(out, lin)
            lin <- strrep(" ", sang + 4)
            vacia <- TRUE
        }
        lin <- paste0(lin, if (vacia) "" else " ", w[i])
        vacia <- FALSE
    }
    if (grepl("\\s$", cuerpo)) lin <- paste0(lin, " ")
    c(out, lin)
}

# líneas de comentario de R, a 80 caracteres, con la sangría dada
comentar <- function(textos, sangria) {
    unlist(lapply(textos[nzchar(textos)], function(t) {
        paste0(strrep(" ", sangria), "# ",
            strwrap(t, width = ANCHO - sangria - 2))
    }))
}

# comentario al final de una línea de código (posición en bytes) o NA
comentario <- function(p, lin) {
    cm <- p[p$token == "COMMENT" & p$line1 == lin, ]
    if (nrow(cm)) cm$col1[1] else NA
}

x <- readLines(args[1], warn = FALSE)
tf <- tempfile(fileext = ".R")
writeLines(x, tf)
p <- utils::getParseData(parse(tf, keep.source = TRUE))
p <- p[p$terminal, ]
s <- p[p$token == "STR_CONST" & p$line2 > p$line1, ]
s <- s[order(-s$line1), ]
hechos <- 0
for (k in seq_len(nrow(s))) {
    l1 <- s$line1[k]
    l2 <- s$line2[k]
    if (!any(nchar(x[l1:l2]) > ANCHO)) next
    txt <- s$text[k]
    q <- substr(txt, 1, 1)
    if (!q %in% c("\"", "'") || grepl("/\\*|\\\\", txt)) next
    cuerpo <- substr(txt, 2, nchar(txt) - 1)
    if (!grepl(CLAVES, cuerpo, ignore.case = TRUE)) next
    if (q == "'" || lengths(regmatches(cuerpo, gregexpr("'", cuerpo))) %% 2)
        next
    filas <- strsplit(cuerpo, "\n", fixed = TRUE)[[1]]
    if (length(filas) != l2 - l1 + 1) next
    antes <- bytes(x[l1], 1, s$col1[k] - 1)
    resto <- bytes(x[l2], s$col2[k] + 1, nchar(x[l2], "bytes"))
    base <- nchar(sub("^( *).*", "\\1", x[l1]))
    # comentario al final de la última línea: sube encima
    cm <- comentario(p, l2)
    sube <- character(0)
    if (!is.na(cm) && cm > s$col2[k]) {
        corte <- cm - s$col2[k]
        rb <- charToRaw(resto)
        com <- rawToChar(rb[corte:length(rb)])
        Encoding(com) <- "UTF-8"
        resto <- sub("\\s+$", "", rawToChar(rb[seq_len(corte - 1)]))
        Encoding(resto) <- "UTF-8"
        sube <- comentar(sub("^#+\\s*", "", com), base)
    }
    # los comentarios «--» del SQL suben encima como comentarios de R
    if (grepl("--", cuerpo, fixed = TRUE)) {
        par <- 0
        coms <- character(0)
        for (i in seq_along(filas)) {
            ch <- strsplit(filas[i], "")[[1]]
            dentro <- (par + cumsum(ch == "'")) %% 2 == 1
            g <- which(ch == "-" & c(ch[-1], "") == "-" & !dentro)
            if (length(g)) {
                coms <- c(coms, trimws(substr(filas[i], g[1] + 2,
                    nchar(filas[i]))))
                filas[i] <- sub("\\s+$", "", substr(filas[i], 1, g[1] - 1))
                ch <- ch[seq_len(g[1] - 1)]
            }
            par <- par + sum(ch == "'")
        }
        cuerpo <- paste(filas, collapse = "\n")
        sube <- c(comentar(coms, base), sube)
    }
    # si el texto empieza muy a la derecha tras «(» o «,», baja de línea
    pre <- character(0)
    if (nchar(antes) > 48 && grepl("[(,] ?$", antes) &&
            !grepl("^\\s", cuerpo)) {
        pre <- sub(" $", "", antes)
        antes <- strrep(" ", base + 4)
    }
    sang <- base + 4
    # lo que sigue a la comilla de cierre cuenta en la última línea, salvo
    # «, …», que puede bajar a la siguiente
    cola <- if (grepl("^, *\\S", resto)) 1 else nchar(resto)
    nuevas <- rellenar(cuerpo, antes, q, sang, cola)
    n <- length(nuevas)
    ult <- paste0(nuevas[n], q, resto)
    if (nchar(ult) > ANCHO && grepl("^, *\\S", resto)) {
        nuevas[n] <- paste0(nuevas[n], q, ",")
        nuevas <- c(nuevas, paste0(strrep(" ", base + 4),
            sub("^, *", "", resto)))
    } else {
        nuevas[n] <- ult
    }
    x <- c(x[seq_len(l1 - 1)], sube, pre, nuevas, x[-seq_len(l2)])
    hechos <- hechos + 1
}
writeLines(x, args[2])
message(hechos, " SQL repartidos; quedan ", sum(nchar(x) > ANCHO),
    " líneas de más de ", ANCHO, " caracteres")
