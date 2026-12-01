# Comentarios de shell a 80 columnas (2026-11-25, asistente:claude; tanda de
# formato de los .sh, notas/plan_repositorio.md).
#
#   Rscript procesos/90_mantener/formato_sh_comentarios.R <entrada.sh> \
#       > <salida.sh>
#
# Primero junta los párrafos de comentario partidos (líneas sueltas que dejó
# un corte anterior, «…ninguna / clave: / el token…») y los vuelve a partir
# a 80, solo si así ocupan menos líneas. Un párrafo acaba en un «#» vacío, en
# un punto de lista o una etiqueta («Uso: »), en una línea que acaba en «\»
# o en una con sangría distinta; los cuerpos de heredoc no se tocan.
# Después, solo en las líneas de más de 80 caracteres:
#   - comentario solo: lo parte por palabras, con el mismo prefijo («  # »)
#     y, si es un punto de lista («- », «1. »), con su sangría;
#   - código con comentario al final («orden  # nota»): sube el comentario a
#     su propia línea, encima y con la misma sangría (si no hay comillas
#     abiertas antes del «#»).
# No cambia el código: compruébalo con formato_sh_comprobar.sh.

ANCHO <- 80

partir <- function(prefijo, texto, extra = "") {
    ancho <- max(20, ANCHO - nchar(prefijo) - nchar(extra))
    trozos <- strwrap(texto, width = ancho)
    c(paste0(prefijo, trozos[1]),
      if (length(trozos) > 1) paste0(prefijo, extra, trozos[-1]))
}

# ¿Comillas sin cerrar en x? (simple: cuenta ' y " fuera de escapes)
comillas_abiertas <- function(x) {
    x <- gsub("\\\\.", "", x)
    s <- lengths(regmatches(x, gregexpr("'", x)))
    d <- lengths(regmatches(x, gregexpr("\"", x)))
    s %% 2 == 1 || d %% 2 == 1
}

reformar <- function(l) {
    if (nchar(l) <= ANCHO || startsWith(l, "#!")) return(l)
    m <- regmatches(l, regexec("^([[:space:]]*#+[[:space:]]*)(.*)$", l))[[1]]
    if (length(m)) {
        lista <- regmatches(m[3], regexec("^((-|\\*|[0-9]+\\.)[[:space:]]+)",
                                          m[3]))[[1]]
        # «Uso: orden…», «Parar: …»: la etiqueta tal cual y la continuación,
        # bajo el texto
        etq <- regmatches(m[3], regexec("^([[:alpha:]]{2,12}:[[:space:]]+)",
                                        m[3]))[[1]]
        if (!length(lista) && length(etq)) {
            r <- partir("", substring(m[3], nchar(etq[2]) + 1),
                        strrep(" ", nchar(m[2]) + nchar(etq[2])))
            r[1] <- paste0(m[2], etq[2], r[1])
            r[-1] <- sub("^ +", "", r[-1])
            r[-1] <- paste0(m[2], strrep(" ", nchar(etq[2])), r[-1])
            return(r)
        }
        extra <- if (length(lista)) strrep(" ", nchar(lista[2])) else ""
        return(partir(m[2], m[3], extra))
    }
    # orden + comentario al final: espacio, «#» y espacio (antes de shfmt
    # suelen ser dos o más espacios; se exige uno al menos)
    p <- regexpr("[[:space:]]+#[[:space:]]", l)
    if (p > 0) {
        codigo <- sub("[[:space:]]+$", "", substr(l, 1, p - 1))
        if (!comillas_abiertas(codigo)) {
            sangria <- sub("^([[:space:]]*).*$", "\\1", l)
            nota <- sub("^[[:space:]]*#[[:space:]]*", "",
                        substr(l, p, nchar(l)))
            return(c(partir(paste0(sangria, "# "), nota), codigo))
        }
    }
    l
}

# --- párrafos partidos ------------------------------------------------------

MARCA <- "^((-|\\*|[0-9]+\\.)[[:space:]]+|[[:alpha:]]{2,12}:[[:space:]]+)"
# también empiezan párrafo una fecha con «:» o «(» («2026-11-11: …») y «Uso»;
# los párrafos de «Uso» (varias órdenes, una por línea) no se rehacen
INICIO <- "^([0-9]{4}-[0-9]{2}-[0-9]{2}(:| \\()|Uso\\b)"

# Una línea de comentario solo: base («  # »), sangría extra y texto; NULL si
# no lo es (código, «#!», «#» vacío)
trocear <- function(l) {
    m <- regmatches(l, regexec("^([[:space:]]*# )( *)([^ ].*)$", l))[[1]]
    if (!length(m) || startsWith(l, "#!")) return(NULL)
    list(base = m[2], extra = nchar(m[3]), texto = m[4])
}

# Vuelve a partir un párrafo (vector de líneas); lo deja igual si no ahorra
# líneas
rehacer <- function(lineas) {
    if (length(lineas) < 2) return(lineas)
    t <- lapply(lineas, trocear)
    if (startsWith(t[[1]]$texto, "Uso")) return(lineas)
    sangria <- t[[1]]$base
    marca <- regmatches(t[[1]]$texto, regexec(MARCA, t[[1]]$texto))[[1]]
    colgar <- if (length(marca)) nchar(marca[1]) else 0
    texto <- paste(vapply(t, `[[`, "", "texto"), collapse = " ")
    r <- strwrap(texto, width = ANCHO - nchar(sangria) + 1, exdent = colgar)
    if (length(r) >= length(lineas)) return(lineas)
    paste0(sangria, r)
}

juntar <- function(x) {
    sal <- character(0)
    par <- character(0)
    colgar <- 0
    cerrar <- function() {
        sal <<- c(sal, rehacer(par))
        par <<- character(0)
    }
    fin_heredoc <- NULL
    for (l in x) {
        if (!is.null(fin_heredoc)) {
            cerrar()
            sal <- c(sal, l)
            if (identical(trimws(l), fin_heredoc)) fin_heredoc <- NULL
            next
        }
        t <- trocear(l)
        sigue <- !is.null(t) && length(par) &&
            t$base == trocear(par[1])$base && !endsWith(par[length(par)], "\\")
        if (sigue) {
            nueva <- t$extra == 0 &&
                (grepl(MARCA, t$texto) || grepl(INICIO, t$texto))
            sigue <- !nueva && t$extra == colgar
        }
        if (!sigue) cerrar()
        if (is.null(t) || endsWith(l, "\\")) {
            sal <- c(sal, l)
        } else if (sigue) {
            par <- c(par, l)
        } else {
            # empieza párrafo: punto de lista o etiqueta (con su sangría
            # colgante), o texto sin sangría extra; con otra sangría, suelta
            marca <- regmatches(t$texto, regexec(MARCA, t$texto))[[1]]
            if (t$extra > 0) {
                sal <- c(sal, l)
            } else {
                par <- l
                colgar <- if (length(marca)) nchar(marca[1]) else 0
            }
        }
        h <- regmatches(l, regexec(
            "<<-?[[:space:]]*['\"]?([A-Za-z_][A-Za-z0-9_]*)", l))[[1]]
        if (length(h) && is.null(t) && !grepl("^[[:space:]]*#", l)) {
            cerrar()
            fin_heredoc <- h[2]
        }
    }
    cerrar()
    sal
}

a <- commandArgs(TRUE)
if (length(a) != 1) stop("uso: formato_sh_comentarios.R <entrada.sh>")
x <- readLines(a[1], warn = FALSE, encoding = "UTF-8")
writeLines(unlist(lapply(juntar(x), reformar)), useBytes = TRUE)
