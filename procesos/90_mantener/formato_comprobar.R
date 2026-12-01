# Comprueba que un cambio de formato no cambia el código (2026-11-24,
# usuario: «ve corrigiendo a mano para que todos queden bien formateados»).
#
#   Rscript procesos/90_mantener/formato_comprobar.R antes.R despues.R
#
# Compara las dos versiones pieza a pieza del lenguaje (tokens de R), sin
# espacios, saltos de línea, «;» ni comentarios. Además da por iguales:
#   - un texto con comillas simples o dobles (se compara su valor);
#   - un texto largo partido en trozos con paste0("a", "b") o paste("a", "b")
#     (solo textos, sin más argumentos): se compara el texto que resulta.
#   - dentro de paste0(), dos textos seguidos (aunque haya más argumentos).
# Si coinciden, el código hace exactamente lo mismo: solo ha cambiado su
# aspecto. Avisa también de las líneas de más de 80 caracteres que quedan.
#
# Con --sql (para formato_sql.R), en los textos que empiezan como un SQL da
# por iguales los espacios y saltos de línea fuera de comillas simples (y su
# falta junto a «,», «(» y «)»), que SQLite no distingue:
#   Rscript formato_comprobar.R --sql antes.R despues.R
args <- commandArgs(TRUE)
SQL <- "--sql" %in% args
args <- setdiff(args, "--sql")
stopifnot(length(args) == 2, all(file.exists(args)))
SQL_INICIO <- paste0("^\\s*(SELECT|WITH|INSERT|UPDATE|CREATE|DELETE|",
    "REPLACE|PRAGMA|ALTER|DROP|AND|OR|FROM|WHERE|JOIN|LEFT|ORDER|GROUP|",
    "COALESCE|\\(|SUM|COUNT|CASE)\\b")

# un SQL con los espacios fuera de comillas simples reducidos a uno
sql_plano <- function(v) {
    if (!SQL || grepl("/\\*", v)) return(v)
    ch <- strsplit(v, "")[[1]]
    dentro <- cumsum(ch == "'") %% 2 == 1
    # los comentarios «--» (hasta el final de la línea) no cuentan
    i <- 1
    quita <- logical(length(ch))
    while (i < length(ch)) {
        if (!dentro[i] && ch[i] == "-" && ch[i + 1] == "-") {
            j <- i
            while (j <= length(ch) && ch[j] != "\n") j <- j + 1
            quita[i:(j - 1)] <- TRUE
            i <- j
        }
        i <- i + 1
    }
    ch <- ch[!quita]
    if (!grepl(SQL_INICIO, paste(ch, collapse = ""), ignore.case = TRUE))
        return(v)
    dentro <- cumsum(ch == "'") %% 2 == 1
    esp <- grepl("\\s", ch) & !dentro
    ch[esp] <- " "
    quita <- esp & c(FALSE, esp[-length(esp)])
    ch <- ch[!quita]
    esp <- esp[!quita]
    dentro <- dentro[!quita]
    # junto a «,», «(» o «)» un espacio tampoco cuenta
    sep <- ch %in% c(",", "(", ")") & !dentro
    junto <- esp & (c(sep[-1], FALSE) | c(FALSE, sep[-length(sep)]))
    paste(ch[!junto], collapse = "")
}

piezas <- function(f) {
    p <- utils::getParseData(parse(f, keep.source = TRUE))
    # «;» separa como un salto de línea: no cuenta
    p <- p[p$terminal & !p$token %in% c("COMMENT", "';'"), ]
    p <- p[order(p$line1, p$col1), ]
    tok <- p$token
    txt <- p$text
    es_txt <- tok == "STR_CONST"
    txt[es_txt] <- vapply(txt[es_txt], function(s) {
        encodeString(sql_plano(eval(parse(text = s))), quote = '"')
    }, "")
    # paste0("a", "b") y paste("a", "b") con solo textos: un texto; se
    # repite hasta que no cambie (paste("a", paste0("b", "c")))
    repeat {
        r <- unir_paste(tok, txt)
        if (length(r$t) == length(tok)) break
        tok <- r$t
        txt <- r$x
    }
    juntar_paste0(tok, txt)
}

unir_paste <- function(tok, txt) {
    out_t <- character(0)
    out_x <- character(0)
    i <- 1
    n <- length(tok)
    while (i <= n) {
        unido <- NULL
        if (tok[i] == "SYMBOL_FUNCTION_CALL" &&
                txt[i] %in% c("paste", "paste0") &&
                i + 2 <= n && tok[i + 1] == "'('") {
            j <- i + 2
            partes <- character(0)
            ok <- TRUE
            repeat {
                if (j > n || tok[j] != "STR_CONST") { ok <- FALSE; break }
                partes <- c(partes, eval(parse(text = txt[j])))
                j <- j + 1
                if (j <= n && tok[j] == "','") { j <- j + 1; next }
                if (j <= n && tok[j] == "')'") break
                ok <- FALSE
                break
            }
            if (ok && length(partes)) {
                sep <- if (txt[i] == "paste") " " else ""
                unido <- encodeString(paste(partes, collapse = sep),
                                      quote = '"')
                i <- j + 1
            }
        }
        if (!is.null(unido)) {
            out_t <- c(out_t, "STR_CONST")
            out_x <- c(out_x, unido)
        } else {
            out_t <- c(out_t, tok[i])
            out_x <- c(out_x, txt[i])
            i <- i + 1
        }
    }
    list(t = out_t, x = out_x)
}

# dentro de paste0(), dos textos seguidos («"a", "b"») son uno («"ab"»),
# aunque la llamada lleve más argumentos
juntar_paste0 <- function(tok, txt) {
    pila <- logical(0)
    ot <- character(0)
    ox <- character(0)
    for (i in seq_along(tok)) {
        if (tok[i] == "'('") {
            pila <- c(pila, i > 1 && tok[i - 1] == "SYMBOL_FUNCTION_CALL" &&
                txt[i - 1] == "paste0")
        } else if (tok[i] == "')'") {
            pila <- pila[-length(pila)]
        }
        n <- length(ot)
        if (tok[i] == "STR_CONST" && n >= 2 && ot[n] == "','" &&
                ot[n - 1] == "STR_CONST" && length(pila) &&
                pila[length(pila)]) {
            v <- paste0(eval(parse(text = ox[n - 1])),
                eval(parse(text = txt[i])))
            ot <- ot[-n]
            ox <- ox[-n]
            ox[n - 1] <- encodeString(v, quote = '"')
            next
        }
        ot <- c(ot, tok[i])
        ox <- c(ox, txt[i])
    }
    paste(ot, ox)
}
a <- piezas(args[1])
b <- piezas(args[2])
largas <- which(nchar(readLines(args[2], warn = FALSE)) > 80)

if (identical(a, b)) {
    message("igual: mismo código (", length(a), " piezas)")
} else {
    m <- min(length(a), length(b))
    k <- which(a[seq_len(m)] != b[seq_len(m)])[1]
    if (is.na(k)) k <- m + 1
    message("DISTINTO desde la pieza ", k, ": «", a[k], "» frente a «",
            b[k], "»")
}
if (length(largas)) {
    message("líneas de más de 80 caracteres: ",
            paste(utils::head(largas, 20), collapse = ", "),
            if (length(largas) > 20) " …")
}
quit(status = if (identical(a, b)) 0 else 1)
