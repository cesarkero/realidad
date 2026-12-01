# Parte las órdenes de shell de más de 80 caracteres (2026-11-25,
# asistente:claude; tanda de formato de los .sh, notas/plan_repositorio.md).
#
#   Rscript procesos/90_mantener/formato_sh_partir.R <entrada.sh> \
#       > <salida.sh>
#
# Solo corta fuera de comillas, con «\» al final de la línea: primero antes
# de «|», «&&» o «||» (que pasan al principio de la línea siguiente) y, si no
# hay, entre argumentos. No toca comentarios, cuerpos de heredoc ni cadenas
# (una cadena larga se queda larga). No cambia el código: compruébalo con
# formato_sh_comprobar.sh y pasa shfmt después.

ANCHO <- 80

# Posiciones donde se puede cortar: espacios fuera de toda comilla, a
# cualquier nivel de $( ) y ( ) (una pila de contextos: «'», «"», «`»,
# «$(» y «(»). Devuelve data.frame(pos, op): pos = índice del espacio;
# op = TRUE si tras el espacio viene «|», «&&» o «||»
cortes <- function(l) {
    ch <- strsplit(l, "")[[1]]
    n <- length(ch)
    pila <- character(0)
    arriba <- function() if (length(pila)) pila[length(pila)] else ""
    en_comillas <- function() any(pila %in% c("'", "\"", "`"))
    pos <- integer(0)
    op <- logical(0)
    i <- 1
    while (i <= n) {
        c <- ch[i]
        a <- arriba()
        if (a == "'") {
            if (c == "'") pila <- pila[-length(pila)]
        } else if (c == "\\") {
            i <- i + 2
            next
        } else if (c == "'" && a != "\"") {
            pila <- c(pila, "'")
        } else if (c == "\"") {
            pila <- if (a == "\"") pila[-length(pila)] else c(pila, "\"")
        } else if (c == "`") {
            pila <- if (a == "`") pila[-length(pila)] else c(pila, "`")
        } else if (c == "$" && i < n && ch[i + 1] == "(") {
            pila <- c(pila, "$(")
            i <- i + 2
            next
        } else if (c == "(" && a != "\"") {
            pila <- c(pila, "(")
        } else if (c == ")" && a %in% c("$(", "(")) {
            pila <- pila[-length(pila)]
        } else if (c == "#" && !length(pila) && (i == 1 || ch[i - 1] == " ")) {
            break
        } else if (c == " " && !en_comillas() && i > 1 && ch[i - 1] != " " &&
                   i < n && ch[i + 1] != " ") {
            sig <- paste(ch[(i + 1):min(n, i + 3)], collapse = "")
            pos <- c(pos, i)
            op <- c(op, grepl("^(\\|\\||&&|\\|[^|])", sig) ||
                        identical(sig, "|"))
        }
        i <- i + 1
    }
    data.frame(pos = pos, op = op)
}

partir_linea <- function(l) {
    if (nchar(l) <= ANCHO) return(l)
    sangria <- sub("^([[:space:]]*).*$", "\\1", l)
    mas <- paste0(sangria, "    ")
    fuera <- character(0)
    resto <- l
    pre <- ""
    repeat {
        linea <- paste0(pre, resto)
        if (nchar(linea) <= ANCHO) break
        k <- cortes(linea)
        # que la línea quede ≤ 78 (deja sitio a « \»); no cortar en la sangría
        k <- k[k$pos > nchar(pre) + 1 & k$pos <= ANCHO - 2, ]
        if (!nrow(k)) break
        p <- if (any(k$op)) max(k$pos[k$op]) else max(k$pos)
        # un corte entre argumentos que deja la primera línea muy corta no
        # compensa
        if (!any(k$op) && p < nchar(pre) + 20) break
        fuera <- c(fuera, paste0(substr(linea, 1, p - 1), " \\"))
        resto <- substring(linea, p + 1)
        pre <- mas
    }
    c(fuera, paste0(pre, resto))
}

a <- commandArgs(TRUE)
if (length(a) != 1) stop("uso: formato_sh_partir.R <entrada.sh>")
x <- readLines(a[1], warn = FALSE, encoding = "UTF-8")
sal <- character(0)
fin_heredoc <- NULL
for (l in x) {
    if (!is.null(fin_heredoc)) {
        sal <- c(sal, l)
        if (identical(trimws(l), fin_heredoc)) fin_heredoc <- NULL
        next
    }
    h <- regmatches(l, regexec("<<-?[[:space:]]*['\"]?([A-Za-z_][A-Za-z0-9_]*)",
                                l))[[1]]
    es_com <- grepl("^[[:space:]]*#", l)
    sal <- c(sal, if (es_com || startsWith(l, "#!")) l else partir_linea(l))
    if (length(h) && !es_com) fin_heredoc <- h[2]
}
writeLines(sal, useBytes = TRUE)
