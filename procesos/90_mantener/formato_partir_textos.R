# Parte los textos largos de una línea en trozos con paste0() (2026-11-26,
# usuario: punto 3 de la limpieza de R/, líneas de más de 80 caracteres).
#
#   Rscript procesos/90_mantener/formato_partir_textos.R entrada.R salida.R
#
# Un texto entre comillas que deja su línea por encima de 80 caracteres se
# escribe como paste0("trozo 1", "trozo 2", …): el valor es el mismo, solo
# cambia el aspecto. Corta entre caracteres (nunca dentro de un «\n» o un
# «á»), mejor tras un espacio, «|» o «,». No toca los textos de varias
# líneas, los textos crudos r"(…)", los nombres (antes de «=»), lo que va
# tras «$», «@» o «::» ni lo que está dentro de library(), require(),
# quote(), bquote(), substitute(), expression() o alist(). Después hay que
# pasar formato_comprobar.R (antes contra después): tiene que decir «igual».
args <- commandArgs(TRUE)
stopifnot(length(args) == 2, file.exists(args[1]))
ANCHO <- 80
NO_TOCAR <- c("library", "require", "requireNamespace", "quote", "bquote",
    "substitute", "expression", "alist")

# trozos indivisibles del texto tal como está escrito (sin las comillas)
unidades <- function(s) {
    re <- paste0("\\\\(x[0-9a-fA-F]{1,2}|u\\{[0-9a-fA-F]+\\}|",
        "u[0-9a-fA-F]{1,4}|U\\{[0-9a-fA-F]+\\}|U[0-9a-fA-F]{1,8}|",
        "[0-7]{1,3}|.)|.")
    regmatches(s, gregexpr(re, s, perl = TRUE))[[1]]
}

# reparte las unidades en trozos de como mucho `primero` (el primero) y
# `resto` caracteres (los demás), cortando mejor tras un espacio, «|» o «,»
repartir <- function(u, primero, resto) {
    trozos <- character(0)
    i <- 1
    n <- length(u)
    while (i <= n) {
        cab <- if (length(trozos)) resto else primero
        w <- cumsum(nchar(u[i:n]))
        if (w[length(w)] <= cab) {
            trozos <- c(trozos, paste(u[i:n], collapse = ""))
            break
        }
        k <- max(1L, max(which(w <= cab), 0L))
        v <- u[i:min(n, i + k)]
        buenos <- which(v[seq_len(k)] %in% c(" ", "|") |
            (v[seq_len(k)] == "," & !grepl("^[0-9}]", v[-1][seq_len(k)])))
        buenos <- buenos[buenos >= k * 0.4]
        if (length(buenos)) k <- max(buenos)
        trozos <- c(trozos, paste(u[i:(i + k - 1)], collapse = ""))
        i <- i + k
    }
    trozos
}

# un texto candidato de la línea larga, o NULL
candidato <- function(p, lin) {
    s <- p[p$token == "STR_CONST" & p$line1 == lin & p$line2 == lin, ]
    if (!nrow(s)) return(NULL)
    s <- s[!grepl("^[rR]", s$text) & nchar(s$text) >= 12, ]
    ok <- vapply(seq_len(nrow(s)), function(k) {
        o <- p[order(p$line1, p$col1), ]
        j <- which(o$id == s$id[k])
        sig <- if (j < nrow(o)) o$token[j + 1] else ""
        ant <- if (j > 1) o$token[j - 1] else ""
        if (sig %in% c("EQ_SUB", "EQ_FORMALS")) return(FALSE)
        if (ant %in% c("'$'", "'@'", "NS_GET", "NS_GET_INT")) return(FALSE)
        # ya es un trozo de paste0() o paste()
        pd <- attr(p, "todo")
        llam <- pd$parent[pd$id == pd$parent[pd$id == s$id[k]]]
        h <- pd[pd$parent == llam & pd$token == "expr", "id"]
        f <- pd$text[pd$parent %in% h & pd$token == "SYMBOL_FUNCTION_CALL"]
        # en paste() (con separador) se envuelve en paste0(), sin juntar
        if (any(f == "paste0")) {
            # se parte en su sitio (formato_comprobar.R junta los textos
            # seguidos de un paste0); no si es el valor de un argumento
            # con nombre como collapse
            return(!ant %in% c("EQ_SUB"))
        }
        # llamadas que lo rodean
        dentro <- o[o$token == "SYMBOL_FUNCTION_CALL" &
            (o$line1 < lin | (o$line1 == lin & o$col1 < s$col1[k])), ]
        if (any(dentro$text %in% NO_TOCAR)) {
            # solo si alguna de esas llamadas lo contiene de verdad
            pd <- attr(p, "todo")
            id <- s$id[k]
            repeat {
                id <- pd$parent[pd$id == id]
                if (!length(id) || id <= 0) break
                h <- pd[pd$parent == id & pd$token == "expr", ]
                f <- pd[pd$parent %in% h$id &
                    pd$token == "SYMBOL_FUNCTION_CALL", ]
                if (nrow(f) && any(f$text %in% NO_TOCAR)) return(FALSE)
            }
        }
        TRUE
    }, TRUE)
    s <- s[ok, ]
    if (!nrow(s)) return(NULL)
    s <- s[which.max(nchar(s$text)), ]
    pd <- attr(p, "todo")
    llam <- pd$parent[pd$id == pd$parent[pd$id == s$id]]
    h <- pd[pd$parent == llam & pd$token == "expr", "id"]
    f <- pd$text[pd$parent %in% h & pd$token == "SYMBOL_FUNCTION_CALL"]
    s$dentro <- any(f == "paste0")
    s
}

x <- readLines(args[1], warn = FALSE)
hechos <- 0
repeat {
    tf <- tempfile(fileext = ".R")
    writeLines(x, tf)
    pd <- utils::getParseData(parse(tf, keep.source = TRUE))
    p <- pd[pd$terminal, ]
    attr(p, "todo") <- pd
    largas <- rev(which(nchar(x) > ANCHO))
    cambio <- FALSE
    for (lin in largas) {
        s <- candidato(p, lin)
        if (is.null(s)) next
        l <- x[lin]
        q <- substr(s$text, 1, 1)
        cuerpo <- substr(s$text, 2, nchar(s$text) - 1)
        # getParseData() cuenta las columnas en bytes
        b <- charToRaw(l)
        antes <- rawToChar(b[seq_len(s$col1 - 1)])
        despues <- rawToChar(b[-seq_len(s$col2)])
        Encoding(antes) <- Encoding(despues) <- "UTF-8"
        c1 <- nchar(antes) + 1
        sangria <- nchar(sub("^( *).*", "\\1", l))
        # los trozos van alineados tras «paste0(» o, si eso queda muy a la
        # derecha, con 8 espacios más que la línea
        col <- c1 + 7
        if (col > sangria + 8 && col > 40) col <- sangria + 8
        primero <- ANCHO - (c1 + 6) - 3
        resto <- ANCHO - col - 3
        if (resto < 20) next
        u <- unidades(cuerpo)
        if (s$dentro) {
            # ya es un trozo de paste0(): más trozos en su sitio
            primero <- resto <- ANCHO - c1 - 2
            if (resto < 20) next
            tr <- repartir(u, primero, resto)
            # cabe, pero lo que sigue al texto alarga la línea: corta antes
            if (length(tr) < 2 && primero - nchar(despues) >= 15) {
                tr <- repartir(u, primero - nchar(despues), resto)
            }
            if (length(tr) < 2) next
            lineas <- paste0(c(antes, rep(strrep(" ", c1 - 1),
                length(tr) - 1)), q, tr, q)
            n <- length(lineas)
            lineas[-n] <- paste0(lineas[-n], ",")
            lineas[n] <- paste0(lineas[n], despues)
            x <- c(x[seq_len(lin - 1)], lineas, x[-seq_len(lin)])
            hechos <- hechos + 1
            cambio <- TRUE
            break
        }
        if (primero < 15) {
            tr <- repartir(u, resto, resto)
            lineas <- c(paste0(antes, "paste0("),
                paste0(strrep(" ", col), q, tr, q))
        } else {
            tr <- repartir(u, primero, resto)
            lineas <- c(paste0(antes, "paste0(", q, tr[1], q),
                if (length(tr) > 1) paste0(strrep(" ", col), q, tr[-1], q))
        }
        if (length(tr) < 2) next
        n <- length(lineas)
        if (substr(lineas[1], nchar(lineas[1]), nchar(lineas[1])) == "(") {
            lineas[2:(n - 1)] <- paste0(lineas[2:(n - 1)], ",")
        } else {
            lineas[-n] <- paste0(lineas[-n], ",")
        }
        lineas[n] <- paste0(lineas[n], ")", despues)
        x <- c(x[seq_len(lin - 1)], lineas, x[-seq_len(lin)])
        hechos <- hechos + 1
        cambio <- TRUE
        break
    }
    if (!cambio) break
}
writeLines(x, args[2])
message(hechos, " textos partidos; quedan ", sum(nchar(x) > ANCHO),
    " líneas de más de ", ANCHO, " caracteres")
