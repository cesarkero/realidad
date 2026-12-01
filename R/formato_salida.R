# =============================================================================
# formato_salida.R — Ayudas para leer y escribir texto como lo hacía Python
#
# (notas/plan_limpieza.md). Los scripts de recogida
# pasados de Python a R deben escribir los mismos archivos, byte a byte:
# CSV con las reglas del módulo `csv` de Python, números con la forma corta
# de `str(float)`, entidades HTML como `html.unescape()` y espacios como
# `str.strip()` y `\s`. Aquí viven esas piezas para no repetirlas.
# =============================================================================

# Espacios de Python (`str.isspace()`): `\s` en una regex de texto y `strip()`
.PY_ESP <- paste0(
    "[\t\n\v\f\r\u001c-\u001f \u0085\u00a0\u1680\u2000-\u200a",
    "\u2028\u2029\u202f\u205f\u3000]"
)

# `s.strip()` de Python
.py_strip <- function(x) {
    gsub(sprintf("^%s+|%s+$", .PY_ESP, .PY_ESP), "", x, perl = TRUE)
}

# `re.sub(r"\s+", " ", s)` de Python
.py_espacios <- function(x) {
    gsub(paste0(.PY_ESP, "+"), " ", x, perl = TRUE)
}

# Orden de `sorted()` de Python para textos (por punto de código)
.orden_c <- function(x) sort(x, method = "radix")

# `str(x)` de Python para un número real: la forma más corta que vuelve
# al mismo número, con «.0» si es entero y notación exponencial fuera de
# [1e-4, 1e16)
.py_float <- function(x) {
    out <- character(length(x))
    for (i in seq_along(x)) {
        v <- x[i]
        if (is.na(v)) {
            out[i] <- "nan"
            next
        }
        if (is.infinite(v)) {
            out[i] <- if (v > 0) "inf" else "-inf"
            next
        }
        if (v == 0) {
            out[i] <- if (1 / v < 0) "-0.0" else "0.0"
            next
        }
        for (d in 1:17) {
            s <- sprintf("%.*e", d - 1L, v)
            if (as.numeric(s) == v) break
        }
        mant <- sub("e.*$", "", s)
        ex <- as.integer(sub("^.*e", "", s))
        dig <- gsub("[-.]", "", mant)
        neg <- startsWith(mant, "-")
        if (ex < -4 || ex >= 16) {
            m <- if (nchar(dig) > 1) {
                paste0(substr(dig, 1, 1), ".", substring(dig, 2))
            } else {
                dig
            }
            r <- sprintf("%se%s%02d", m, if (ex < 0) "-" else "+", abs(ex))
        } else if (ex < 0) {
            r <- paste0("0.", strrep("0", -ex - 1L), dig)
        } else if (nchar(dig) <= ex + 1L) {
            r <- paste0(dig, strrep("0", ex + 1L - nchar(dig)), ".0")
        } else {
            r <- paste0(substr(dig, 1, ex + 1L), ".", substring(dig, ex + 2L))
        }
        out[i] <- paste0(if (neg) "-" else "", r)
    }
    out
}

# Un campo con las reglas de `csv.writer` (QUOTE_MINIMAL): entre comillas
# si lleva el separador, comillas o un salto de línea
.csv_campo <- function(x, sep = ",") {
    x <- as.character(x)
    x[is.na(x)] <- ""
    hace <- grepl(paste0("[", sep, "\"\r\n]"), x, perl = TRUE)
    x[hace] <- paste0("\"", gsub("\"", "\"\"", x[hace], fixed = TRUE), "\"")
    x
}

# Filas de una tabla como líneas de `csv.writer` (sin el fin de línea)
.csv_lineas <- function(df, sep = ",", cabecera = TRUE) {
    cols <- lapply(df, .csv_campo, sep = sep)
    filas <- if (length(cols) && nrow(df)) {
        do.call(paste, c(cols, sep = sep))
    } else {
        character(0)
    }
    if (cabecera) filas <- c(paste(.csv_campo(names(df), sep), collapse = sep),
                             filas)
    # una fila de un solo campo vacío sale como «""» (como en Python)
    if (length(df) == 1) filas[filas == ""] <- "\"\""
    filas
}

# Escribe líneas en UTF-8 tal cual, con el fin de línea pedido
.escribir_lineas <- function(lineas, ruta, eol = "\n", append = FALSE) {
    force(lineas)
    con <- file(ruta, if (append) "ab" else "wb")
    on.exit(close(con))
    if (length(lineas)) {
        writeBin(charToRaw(enc2utf8(paste0(lineas, eol, collapse = ""))), con)
    }
    invisible(ruta)
}

# Tabla a CSV como `csv.writer` de Python (por defecto, fin de línea \r\n)
.csv_escribir <- function(df, ruta, sep = ",", eol = "\r\n",
                          cabecera = TRUE, append = FALSE) {
    .escribir_lineas(.csv_lineas(df, sep, cabecera), ruta, eol, append)
}

# Lee un CSV o TSV como `csv.DictReader`: todo texto, sin quitar espacios,
# con «""» dentro de un campo entre comillas como una comilla (fread no lo
# hace con tabuladores) y saltos de línea dentro de las comillas
.csv_leer <- function(ruta, sep = ",", comillas = TRUE) {
    if (!file.exists(ruta) || file.size(ruta) == 0) return(NULL)
    d <- utils::read.table(
        ruta, header = TRUE, sep = sep, quote = if (comillas) "\"" else "",
        colClasses = "character", na.strings = character(0),
        strip.white = FALSE, comment.char = "", check.names = FALSE,
        fill = TRUE, blank.lines.skip = TRUE, encoding = "UTF-8",
        allowEscapes = FALSE, stringsAsFactors = FALSE
    )
    data.table::as.data.table(d)
}

# --- html.unescape() de Python -------------------------------------------
.html5_env <- new.env(parent = emptyenv())

.html5_tabla <- function() {
    if (is.null(.html5_env$t)) {
        f <- system.file("extdata", "html5_entidades.tsv", package = "realidad")
        if (!nzchar(f)) f <- file.path(.raiz(), "inst", "extdata",
                                       "html5_entidades.tsv")
        d <- utils::read.delim(f, quote = "", colClasses = "character",
                               na.strings = NULL)
        txt <- vapply(strsplit(d$codigos, " ", fixed = TRUE), function(h) {
            intToUtf8(strtoi(h, 16L))
        }, "")
        .html5_env$t <- stats::setNames(txt, d$nombre)
    }
    .html5_env$t
}

# Referencias numéricas que Python corrige (Windows-1252 y otras)
.HTML_REF_MAL <- c(
    "0" = "FFFD", "D" = "D", "80" = "20AC", "81" = "81", "82" = "201A",
    "83" = "192", "84" = "201E", "85" = "2026", "86" = "2020", "87" = "2021",
    "88" = "2C6", "89" = "2030", "8A" = "160", "8B" = "2039", "8C" = "152",
    "8D" = "8D", "8E" = "17D", "8F" = "8F", "90" = "90", "91" = "2018",
    "92" = "2019", "93" = "201C", "94" = "201D", "95" = "2022", "96" = "2013",
    "97" = "2014", "98" = "2DC", "99" = "2122", "9A" = "161", "9B" = "203A",
    "9C" = "153", "9D" = "9D", "9E" = "17E", "9F" = "178"
)
.HTML_COD_MAL <- c(1:8, 0xB, 0xE:0x1F, 0x7F:0x9F, 0xFDD0:0xFDEF,
                   as.vector(outer(c(0xFFFE, 0xFFFF), (0:16) * 0x10000, "+")))

.html_ref <- function(s) {
    if (substr(s, 1, 1) == "#") {
        num <- if (substr(s, 2, 2) %in% c("x", "X")) {
            as.numeric(paste0("0x", sub(";$", "", substring(s, 3))))
        } else {
            as.numeric(sub(";$", "", substring(s, 2)))
        }
        k <- sprintf("%X", as.integer(min(num, 1e9)))
        if (num <= 0x9F && k %in% names(.HTML_REF_MAL)) {
            return(intToUtf8(strtoi(.HTML_REF_MAL[[k]], 16L)))
        }
        if ((num >= 0xD800 && num <= 0xDFFF) || num > 0x10FFFF) {
            return("�")
        }
        if (num %in% .HTML_COD_MAL) return("")
        return(intToUtf8(num))
    }
    t <- .html5_tabla()
    if (!is.na(t[s])) return(t[[s]])
    n <- nchar(s)
    if (n >= 3) {
        for (x in (n - 1):2) {
            p <- substr(s, 1, x)
            if (!is.na(t[p])) return(paste0(t[[p]], substring(s, x + 1)))
        }
    }
    paste0("&", s)
}

#' `html.unescape()` de Python: entidades con y sin «;» y referencias
#' numéricas, con las mismas correcciones
#' @noRd
.html_unescape <- function(x) {
    x <- as.character(x)
    i <- which(!is.na(x) & grepl("&", x, fixed = TRUE))
    rx <- "&(#[0-9]+;?|#[xX][0-9a-fA-F]+;?|[^\\t\\n\\f <&#;]{1,32};?)"
    for (j in i) {
        m <- gregexpr(rx, x[j], perl = TRUE)
        if (m[[1]][1] == -1) next
        ent <- regmatches(x[j], m)[[1]]
        regmatches(x[j], m) <- list(vapply(substring(ent, 2), .html_ref, "",
                                           USE.NAMES = FALSE))
    }
    x
}

# --- direcciones y bytes como en Python ------------------------------------

# `urllib.parse.quote_plus()`: todo menos [A-Za-z0-9_.~-], espacio como «+»
.quote_plus <- function(x) {
    gsub("%20", "+", .quote_url(x, seguro = ""), fixed = TRUE)
}

# `urllib.parse.quote()`: como arriba, con «/» sin cifrar por defecto
.quote_url <- function(x, seguro = "/") {
    libres <- c(utf8ToInt(paste0(
        "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789_.~-"
    )), utf8ToInt(seguro))
    vapply(enc2utf8(as.character(x)), function(s) {
        b <- as.integer(charToRaw(s))
        paste0(ifelse(b %in% libres, vapply(b, function(i) {
            rawToChar(as.raw(i))
        }, ""), sprintf("%%%02X", b)), collapse = "")
    }, "", USE.NAMES = FALSE)
}

# `bytes.decode("utf-8", "replace")`
.texto_utf8 <- function(b) {
    s <- rawToChar(b)
    Encoding(s) <- "UTF-8"
    if (!validUTF8(s)) s <- iconv(s, "UTF-8", "UTF-8", sub = "\uFFFD")
    s
}

# --- urllib.parse de Python 3.12: urlsplit, urlparse, urlunparse, urljoin --

.PY_USA_RED <- c("", "ftp", "http", "gopher", "nntp", "telnet", "imap", "wais",
                 "file", "mms", "https", "shttp", "snews", "prospero", "rtsp",
                 "rtsps", "rtspu", "rsync", "svn", "svn+ssh", "sftp", "nfs",
                 "git", "git+ssh", "ws", "wss", "itms-services")
.PY_USA_REL <- c("", "ftp", "http", "gopher", "nntp", "imap", "wais", "file",
                 "https", "shttp", "mms", "prospero", "rtsp", "rtsps", "rtspu",
                 "sftp", "svn", "svn+ssh", "ws", "wss")
.PY_USA_PAR <- c("", "ftp", "hdl", "prospero", "http", "imap", "https",
                 "shttp", "rtsp", "rtsps", "rtspu", "sip", "sips", "mms",
                 "sftp", "tel")

# `urlsplit()`: list(scheme, netloc, path, query, fragment)
.py_urlsplit <- function(url, scheme = "") {
    url <- gsub("[\t\r\n]", "", sub("^[\001-\037 ]+", "", url, perl = TRUE))
    netloc <- query <- fragment <- ""
    i <- regexpr(":", url, fixed = TRUE)
    if (i > 1 && grepl("^[A-Za-z][A-Za-z0-9+.-]*$", substr(url, 1, i - 1))) {
        scheme <- tolower(substr(url, 1, i - 1))
        url <- substring(url, i + 1)
    }
    if (startsWith(url, "//")) {
        resto <- substring(url, 3)
        j <- regexpr("[/?#]", resto, perl = TRUE)
        netloc <- if (j > 0) substr(resto, 1, j - 1) else resto
        url <- if (j > 0) substring(resto, j) else ""
    }
    j <- regexpr("#", url, fixed = TRUE)
    if (j > 0) {
        fragment <- substring(url, j + 1)
        url <- substr(url, 1, j - 1)
    }
    j <- regexpr("?", url, fixed = TRUE)
    if (j > 0) {
        query <- substring(url, j + 1)
        url <- substr(url, 1, j - 1)
    }
    list(scheme = scheme, netloc = netloc, path = url, query = query,
         fragment = fragment)
}

# `urlparse()`: como urlsplit, con `params` (lo que sigue a «;» en el
# último tramo de la ruta)
.py_urlparse <- function(url, scheme = "") {
    p <- .py_urlsplit(url, scheme)
    p$params <- ""
    if (p$scheme %in% .PY_USA_PAR && grepl(";", p$path, fixed = TRUE)) {
        u <- p$path
        barra <- max(gregexpr("/", u, fixed = TRUE)[[1]])
        if (barra > 0) {
            r <- regexpr(";", substring(u, barra), fixed = TRUE)
            i <- if (r > 0) barra + r - 1 else -1
        } else {
            i <- regexpr(";", u, fixed = TRUE)
        }
        if (i > 0) {
            p$params <- substring(u, i + 1)
            p$path <- substr(u, 1, i - 1)
        }
    }
    p
}

.py_urlunparse <- function(p) {
    url <- p$path
    if (!is.null(p$params) && nzchar(p$params)) {
        url <- paste0(url, ";", p$params)
    }
    if (nzchar(p$netloc) || (nzchar(p$scheme) && p$scheme %in% .PY_USA_RED &&
                                 substr(url, 1, 2) != "//")) {
        if (nzchar(url) && substr(url, 1, 1) != "/") url <- paste0("/", url)
        url <- paste0("//", p$netloc, url)
    }
    if (nzchar(p$scheme)) url <- paste0(p$scheme, ":", url)
    if (nzchar(p$query)) url <- paste0(url, "?", p$query)
    if (nzchar(p$fragment)) url <- paste0(url, "#", p$fragment)
    url
}

# `urljoin(base, url)`
.py_urljoin <- function(base, url) {
    if (!nzchar(base)) return(url)
    if (!nzchar(url)) return(base)
    b <- .py_urlparse(base)
    u <- .py_urlparse(url, b$scheme)
    if (u$scheme != b$scheme || !u$scheme %in% .PY_USA_REL) return(url)
    if (u$scheme %in% .PY_USA_RED) {
        if (nzchar(u$netloc)) return(.py_urlunparse(u))
        u$netloc <- b$netloc
    }
    if (!nzchar(u$path) && !nzchar(u$params)) {
        u$path <- b$path
        u$params <- b$params
        if (!nzchar(u$query)) u$query <- b$query
        return(.py_urlunparse(u))
    }
    tramos <- function(x) strsplit(paste0(x, "\001"), "/", fixed = TRUE)[[1]]
    fin <- function(x) sub("\001$", "", x)
    bp <- fin(tramos(b$path))
    if (bp[length(bp)] != "") bp <- bp[-length(bp)]
    if (substr(u$path, 1, 1) == "/") {
        seg <- fin(tramos(u$path))
    } else {
        seg <- c(bp, fin(tramos(u$path)))
        if (length(seg) > 2) {
            medio <- seg[2:(length(seg) - 1)]
            seg <- c(seg[1], medio[nzchar(medio)], seg[length(seg)])
        }
    }
    res <- character(0)
    for (s in seg) {
        if (s == "..") {
            if (length(res)) res <- res[-length(res)]
        } else if (s != ".") {
            res <- c(res, s)
        }
    }
    if (seg[length(seg)] %in% c(".", "..")) res <- c(res, "")
    u$path <- paste(res, collapse = "/")
    if (!nzchar(u$path)) u$path <- "/"
    .py_urlunparse(u)
}

# Todas las coincidencias de una regex y sus grupos, como `re.finditer()`
# de Python (`\s`, `\w`, `\b` y `\d` de Unicode): matriz con una columna por
# coincidencia (fila 1, todo; las demás, los grupos; "" si no casa).
# Trabaja por bytes en modo UTF de PCRE: por caracteres, `gregexpr()` y
# `regmatches()` cuentan desde el principio en cada coincidencia. Aun así,
# con decenas de miles de coincidencias en un texto de megas tarda (mide
# el texto en cada una); ICU (stringi) era aún más lento con estas reglas.
# El texto debe ser UTF-8 válido.
.rx_todas <- function(rx, t) {
    m <- regmatches(t, gregexec(paste0("(*UTF)(*UCP)", rx), t, perl = TRUE,
                                useBytes = TRUE))[[1]]
    if (!length(m)) return(matrix(character(0), 0, 0))
    Encoding(m) <- "UTF-8"
    m
}

# JSON como `json.dump(x, ensure_ascii=False)` de Python: separadores «, » y
# «: », números reales con `.py_float()`, NULL → null. Una lista con nombres
# es un objeto y sin nombres, un array; un vector de largo 1, un escalar.
.py_json <- function(x) {
    esc <- function(s) {
        cp <- utf8ToInt(enc2utf8(s))
        paste0("\"", paste0(vapply(cp, function(i) {
            switch(as.character(i), "34" = "\\\"", "92" = "\\\\",
                   "10" = "\\n", "13" = "\\r", "9" = "\\t", "8" = "\\b",
                   "12" = "\\f",
                   if (i < 32L) sprintf("\\u%04x", i) else intToUtf8(i))
        }, ""), collapse = ""), "\"")
    }
    if (is.null(x)) return("null")
    if (is.list(x)) {
        if (!is.null(names(x))) {
            if (!length(x)) return("{}")
            return(paste0("{", paste0(vapply(names(x), esc, ""), ": ",
                                      vapply(x, .py_json, ""),
                                      collapse = ", "), "}"))
        }
        return(paste0("[", paste(vapply(x, .py_json, ""), collapse = ", "),
                      "]"))
    }
    if (length(x) != 1) {
        return(paste0("[", paste(vapply(as.list(x), .py_json, ""),
                                 collapse = ", "), "]"))
    }
    if (is.na(x)) return("null")
    if (is.logical(x)) return(if (x) "true" else "false")
    if (is.integer(x)) return(as.character(x))
    if (is.numeric(x)) return(.py_float(x))
    esc(as.character(x))
}

# --- JSON como Python, con sangría y ensure_ascii ---------------------------

# Un texto JSON como lo escribe `json.dumps()`: con `ascii = TRUE`
# (ensure_ascii, lo que hace Python por defecto) todo lo que no está entre
# el espacio y «~» sale como \uXXXX (pares sustitutos fuera del plano
# básico); sin él, solo comillas, barras y controles. Vectorizado.
.py_json_txt <- function(s, ascii = FALSE) {
    s <- enc2utf8(as.character(s))
    s <- gsub("\\", "\\\\", s, fixed = TRUE)
    s <- gsub("\"", "\\\"", s, fixed = TRUE)
    s <- gsub("\n", "\\n", s, fixed = TRUE)
    s <- gsub("\r", "\\r", s, fixed = TRUE)
    s <- gsub("\t", "\\t", s, fixed = TRUE)
    s <- gsub("\b", "\\b", s, fixed = TRUE)
    s <- gsub("\f", "\\f", s, fixed = TRUE)
    raro <- if (ascii) "[^ -~]" else "[\001-\037]"
    i <- which(grepl(raro, s, perl = TRUE))
    for (j in i) {
        cp <- utf8ToInt(s[j])
        s[j] <- paste0(vapply(cp, function(k) {
            if (k >= 32L && (k <= 126L || !ascii)) return(intToUtf8(k))
            if (k > 0xFFFF) {
                k <- k - 0x10000
                return(sprintf("\\u%04x\\u%04x", 0xD800 + k %/% 1024,
                               0xDC00 + k %% 1024))
            }
            sprintf("\\u%04x", k)
        }, ""), collapse = "")
    }
    paste0("\"", s, "\"")
}

# Valor escalar a JSON (texto, número, lógico, NULL/NA)
.py_json_esc <- function(x, ascii) {
    if (is.null(x) || (length(x) == 1 && is.na(x))) return("null")
    if (is.logical(x)) return(if (x) "true" else "false")
    if (is.integer(x)) return(as.character(x))
    if (is.numeric(x)) return(.py_float(x))
    .py_json_txt(x, ascii)
}

# JSON como `json.dump(x, indent = indent, ensure_ascii = ascii)` de
# Python. `indent = NULL`: en una línea, con «, » y «: ». Con sangría (0
# también), un elemento por línea y «,» al final. Una lista con nombres es
# un objeto (vacía y con nombres: «{}»); sin nombres, un array; un vector
# atómico de largo distinto de 1, un array; de largo 1, un escalar (para
# un array de uno, `as.list()`).
.py_json_ind <- function(x, indent = NULL, ascii = FALSE, nivel = 0L) {
    es_obj <- is.list(x) && !is.null(names(x))
    if (!is.list(x)) {
        if (length(x) == 1 || is.null(x)) return(.py_json_esc(x, ascii))
        x <- as.list(x)
    }
    if (!length(x)) return(if (es_obj) "{}" else "[]")
    vals <- vapply(x, .py_json_ind, "", indent = indent, ascii = ascii,
                   nivel = nivel + 1L, USE.NAMES = FALSE)
    if (es_obj) vals <- paste0(.py_json_txt(names(x), ascii), ": ", vals)
    a <- if (es_obj) c("{", "}") else c("[", "]")
    if (is.null(indent)) {
        return(paste0(a[1], paste(vals, collapse = ", "), a[2]))
    }
    dentro <- paste0("\n", strrep(" ", indent * (nivel + 1L)))
    fuera <- paste0("\n", strrep(" ", indent * nivel))
    paste0(a[1], dentro, paste(vals, collapse = paste0(",", dentro)), fuera,
           a[2])
}

# sha256 de un archivo, en hexadecimal
.sha256_archivo <- function(ruta) digest::digest(file = ruta, algo = "sha256")

# Lee un .jsonl(.gz) a trozos y llama a `f(lineas)` con cada trozo de
# líneas (texto UTF-8), para no tener todo el archivo en memoria
.jsonl_trozos <- function(ruta, f, n = 50000L) {
    con <- if (grepl("\\.gz$", ruta)) gzfile(ruta, "r") else file(ruta, "r")
    on.exit(close(con))
    repeat {
        l <- readLines(con, n = n, encoding = "UTF-8", warn = FALSE)
        if (!length(l)) break
        f(l)
    }
    invisible(NULL)
}

# El QID de una línea del extracto («{"id": "Q…", …»), sin leer el JSON:
# como `linea[8:linea.index('"', 8)]` de Python
.wd_qid_linea <- function(l) {
    sub("^.{8}([^\"]*)\".*$", "\\1", l, perl = TRUE)
}

# `bool(x)` de Python para un valor leído de JSON: falso si es null, false,
# 0, "" o una lista u objeto vacíos
.py_bool <- function(x) {
    if (is.null(x) || !length(x)) return(FALSE)
    if (is.list(x)) return(TRUE)
    if (length(x) > 1) return(TRUE)
    if (is.na(x)) return(FALSE)
    if (is.logical(x)) return(x)
    if (is.numeric(x)) return(x != 0)
    nzchar(x)
}

# `str.title()` de Python: mayúscula la primera letra con caja de cada
# tramo de letras y minúscula el resto (tras un dígito o un apóstrofo
# también va mayúscula)
.py_title <- function(x) {
    vapply(x, function(s) {
        if (is.na(s)) return(s)
        ch <- strsplit(s, "", fixed = TRUE)[[1]]
        out <- character(length(ch))
        prev <- FALSE
        for (i in seq_along(ch)) {
            up <- toupper(ch[i])
            lo <- tolower(ch[i])
            caja <- up != lo || up != ch[i] || lo != ch[i]
            out[i] <- if (!caja) ch[i] else if (prev) lo else up
            prev <- caja
        }
        paste(out, collapse = "")
    }, "", USE.NAMES = FALSE)
}
