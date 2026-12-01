# Parte las líneas de código de más de 80 caracteres (2026-11-26, usuario:
# punto 3 de la limpieza de R/).
#
#   Rscript procesos/90_mantener/formato_partir_codigo.R entrada.R salida.R
#
# Corta solo donde un salto de línea no cambia nada en R: tras «(», «[» o
# «,» dentro de paréntesis o corchetes; tras un operador binario («&&»,
# «||», «+», «<-», «%||%»…), tras el «)» de la condición de un if, while o
# for o de los argumentos de function, tras «else» y tras «{». El resto
# baja con 4 espacios más que la línea. Un comentario al final de una línea
# larga sube encima. Nunca corta dentro de un texto. Después hay que pasar
# formato_comprobar.R (antes contra después): tiene que decir «igual».
args <- commandArgs(TRUE)
stopifnot(length(args) == 2, file.exists(args[1]))
ANCHO <- 80
TRAS <- c("','", "'('", "'['", "LBB", "AND2", "OR2", "AND", "OR", "'+'",
    "'*'", "'/'", "SPECIAL", "LEFT_ASSIGN", "EQ_ASSIGN", "EQ_SUB",
    "EQ_FORMALS", "GT", "LT", "EQ", "NE", "GE", "LE", "PIPE", "ELSE",
    "'{'")

bytes_a_car <- function(l, b) {
    r <- rawToChar(charToRaw(l)[seq_len(b)])
    Encoding(r) <- "UTF-8"
    nchar(r)
}

# puntos de corte (columna en caracteres tras el token) de una línea
cortes <- function(pd, lin, l) {
    t <- pd[pd$terminal & pd$line1 == lin & pd$line2 == lin, ]
    if (!nrow(t)) return(data.frame(col = integer(0), pref = integer(0)))
    ok <- t$token %in% TRAS
    # «)» de if/while/function o de la condición de un for
    cierra <- t$token == "')'"
    if (any(cierra)) {
        ok[cierra] <- vapply(t$parent[cierra], function(pa) {
            hermanos <- pd$token[pd$parent == pa]
            any(hermanos %in% c("IF", "WHILE", "FUNCTION", "'\\\\'")) ||
                identical(pd$token[pd$id == pa], "forcond")
        }, TRUE)
    }
    t <- t[ok, ]
    # preferencia: 1 comas, «&&», «||», «)» de if, else y «{»; 2 el resto
    # de operadores; 3 «(», «[» y «=» de un argumento
    pref <- ifelse(t$token %in% c("','", "AND2", "OR2", "AND", "OR",
        "')'", "ELSE", "'{'"), 1L, ifelse(t$token %in% c("'('", "'['",
        "LBB", "EQ_SUB", "EQ_FORMALS"), 3L, 2L))
    data.frame(col = vapply(t$col2, function(b) bytes_a_car(l, b), 0L),
        pref = pref)
}

x <- readLines(args[1], warn = FALSE)
nuestra <- rep(NA_integer_, length(x))
hechos <- 0
repeat {
    tf <- tempfile(fileext = ".R")
    writeLines(x, tf)
    pd <- utils::getParseData(parse(tf, keep.source = TRUE))
    largas <- rev(which(nchar(x) > ANCHO))
    cambio <- FALSE
    for (lin in largas) {
        l <- x[lin]
        sangria <- nchar(sub("^( *).*", "\\1", l))
        # dentro de un texto de varias líneas no se toca
        dentro <- pd[pd$token == "STR_CONST" & pd$line1 < lin &
            pd$line2 >= lin, ]
        if (nrow(dentro)) next
        # comentario al final: sube encima
        cm <- pd[pd$token == "COMMENT" & pd$line1 == lin, ]
        if (nrow(cm) && cm$col1[1] > sangria + 1) {
            c1 <- bytes_a_car(l, cm$col1[1] - 1)
            com <- substr(l, c1 + 1, nchar(l))
            cod <- sub("\\s+$", "", substr(l, 1, c1))
            x <- c(x[seq_len(lin - 1)], paste0(strrep(" ", sangria), com),
                cod, x[-seq_len(lin)])
            nuestra <- c(nuestra[seq_len(lin - 1)], NA, nuestra[lin],
                nuestra[-seq_len(lin)])
            hechos <- hechos + 1
            cambio <- TRUE
            break
        }
        cs <- cortes(pd, lin, l)
        cs <- cs[cs$col <= ANCHO & cs$col >= sangria + 12 &
            cs$col < nchar(l), ]
        if (!nrow(cs)) next
        # el mejor tipo de corte que deje al menos 30 caracteres arriba
        largos <- cs[cs$col >= sangria + 30, ]
        if (nrow(largos)) cs <- largos
        cs <- cs[cs$pref == min(cs$pref), ]
        k <- max(cs$col)
        resto <- sub("^\\s+", "", substr(l, k + 1, nchar(l)))
        if (!nzchar(resto)) next
        nueva <- if (is.na(nuestra[lin])) sangria + 4 else nuestra[lin]
        x <- c(x[seq_len(lin - 1)], sub("\\s+$", "", substr(l, 1, k)),
            paste0(strrep(" ", nueva), resto), x[-seq_len(lin)])
        nuestra <- c(nuestra[seq_len(lin - 1)], nuestra[lin], nueva,
            nuestra[-seq_len(lin)])
        hechos <- hechos + 1
        cambio <- TRUE
        break
    }
    if (!cambio) break
}
writeLines(x, args[2])
message(hechos, " cortes; quedan ", sum(nchar(x) > ANCHO),
    " líneas de más de ", ANCHO, " caracteres")
