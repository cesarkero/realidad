# Reglas de DICEN aplicadas a frases sueltas, para el piloto en vivo
# (2026-11-13; asistente:claude; regla:vivo-v1).
# NO duplica reglas: lee los mismos CSV de modelo/ que R/acervo.R (tipo.csv +
# tipo_propuesta.csv, irrelevante.csv,
# no_comprobable.csv, hechos/publicidad.txt) y las aplica igual (perl, sin
# mayúsculas, «excepto», orden menor manda).
# Uso: Rscript procesos/30_analizar/vivo_reglas.R entrada.json salida.json
# (entrada: [{"id":..,"texto":..},..])
suppressMessages(library(jsonlite))
setwd(Sys.getenv("REALIDAD_RAIZ", "."))
lee <- function(f, ...) utils::read.csv(
    f, encoding = "UTF-8", stringsAsFactors = FALSE, colClasses = "character",
    ...
)
args <- commandArgs(TRUE)
x <- fromJSON(args[1], simplifyDataFrame = TRUE)
if (!is.data.frame(x) || !nrow(x)) {
    write_json(list(), args[2])
    quit(save = "no")
}
txt <- x$texto
n <- nrow(x)
# v2 (2026-11-13): «antes» = frase anterior (contexto). El tipo sale de la
# propia frase; si ninguna regla la reconoce y la
# anterior tampoco, se prueba con anterior + frase y solo se admiten mensaje,
# propuesta y predicción («por_contexto»).
# Las cifras, el filtro de frases vacías y el contraste salen SIEMPRE de la
# propia frase.
antes <- if (!is.null(x$antes)) vapply(
    x$antes, function(v) if (length(v)) as.character(v[length(v)]) else "", ""
) else rep("", n)
# --- tipo (acervo.R: afirmacion_reglas + afirmaciones_detectar)
r <- lee("modelo/afirmaciones/tipo.csv")
r$excepto[is.na(r$excepto)] <- ""
p <- lee("modelo/afirmaciones/tipo_propuesta.csv")
p$excepto[is.na(p$excepto)] <- ""
r <- rbind(
    r[, c("orden", "tipo", "patron", "excepto")],
    p[!p$tipo %in% r$tipo, c("orden", "tipo", "patron", "excepto")]
)
r <- r[order(as.numeric(r$orden)), ]
tipar <- function(tx) {
    tp <- rep(NA_character_, length(tx))
    mc <- rep(NA_character_, length(tx))
    for (k in rev(seq_len(nrow(r)))) {
        m <- regmatches(
            tx, gregexpr(r$patron[k], tx, perl = TRUE, ignore.case = TRUE)
        )
        hay <- lengths(m) > 0
        if (nzchar(r$excepto[k])) hay <- hay & !grepl(
            r$excepto[k], tx, perl = TRUE, ignore.case = TRUE
        )
        tp[hay] <- r$tipo[k]
        mc[hay] <- vapply(m[hay], function(v) {
            v <- unique(tolower(trimws(v)))
            v <- v[!grepl("^[\\d.,%]+$", v, perl = TRUE)]
            if (length(v)) paste(v, collapse = "; ") else NA_character_
        }, "")
    }
    list(tipo = tp, marcas = mc)
}
o <- tipar(txt)
tipo <- o$tipo
marcas <- o$marcas
por_contexto <- rep(FALSE, n)
tant <- tipar(antes)$tipo
j <- which(is.na(tipo) & nzchar(antes) & is.na(tant))
if (length(j)) {
    oc <- tipar(paste(antes[j], txt[j]))
    ok <- !is.na(oc$tipo) & oc$tipo %in% c("mensaje", "propuesta", "prediccion")
    tipo[j[ok]] <- oc$tipo[ok]
    marcas[j[ok]] <- oc$marcas[ok]
    por_contexto[j[ok]] <- TRUE
}
# cifras (como .cifras_en, simplificado: números con su unidad)
cif <- regmatches(
    txt,
    gregexpr(
        "\\d[\\d.,]*\\s*(?:%|por ciento|millones|mil|euros|€)?", txt,
        perl = TRUE
    )
)
cifras <- vapply(
    cif,
    function(v) if (length(v)) paste(trimws(
        v
    ), collapse = "; ") else NA_character_,
    ""
)
# --- estado: descartada (irrelevante.csv, publicidad) / no_comprobable
# (prediccion y no_comprobable.csv) / pendiente
estado <- ifelse(
    is.na(tipo), NA, ifelse(tipo == "prediccion", "no_comprobable", "pendiente")
)
motivo <- rep(NA_character_, n)
pub <- grep(
    "^\\s*(#|$)",
    readLines("modelo/hechos/publicidad.txt", warn = FALSE, encoding = "UTF-8"),
    value = TRUE, invert = TRUE
)
palabras <- lengths(strsplit(trimws(txt), "\\s+"))
if (length(pub)) {
    h <- Reduce(
        `|`,
        lapply(pub, function(q) grepl(q, txt, ignore.case = TRUE, perl = TRUE)),
        FALSE
    )
    h <- h & !is.na(tipo)
    motivo[h] <- "publicidad"
    estado[h] <- "descartada"
}
ir <- lee("modelo/afirmaciones/irrelevante.csv")
ir <- ir[ir$activa == "1", ]
ir <- ir[order(as.integer(ir$orden)), ]
for (j in seq_len(nrow(ir))) {
    tj <- if ("tipos" %in% names(ir) && nzchar(ir$tipos[j])) strsplit(
        ir$tipos[j], "\\|"
    )[[1]] else "dato"
    h <- !is.na(tipo) & is.na(motivo) & palabras <= 70 & tipo %in% tj & grepl(
        ir$patron[j], txt, ignore.case = TRUE, perl = TRUE
    )
    if (nzchar(ir$excepto[j])) h <- h & !grepl(
        ir$excepto[j], txt, ignore.case = TRUE, perl = TRUE
    )
    motivo[h] <- ir$motivo[j]
    estado[h] <- "descartada"
}
nc <- lee("modelo/afirmaciones/no_comprobable.csv")
nc <- nc[nzchar(nc$patron), ]
for (j in seq_len(nrow(nc))) {
    h <- !is.na(tipo) & estado == "pendiente" & grepl(
        nc$patron[j], txt, ignore.case = TRUE, perl = TRUE
    )
    if (nc$motivo[j] == "otro país") h <- h & !grepl(
        "\\bespa[ñn]a\\b", txt, ignore.case = TRUE, perl = TRUE
    )
    motivo[h] <- nc$motivo[j]
    estado[h] <- "no_comprobable"
}
h <- !is.na(tipo) & estado == "pendiente" & palabras > 70
motivo[h] <- "frase mal cortada"
estado[h] <- "no_comprobable"
out <- data.frame(
    id = x$id, por_contexto = por_contexto, tipo = tipo, marcas = marcas,
    cifras = cifras, estado = estado, motivo = motivo, stringsAsFactors = FALSE
)
write_json(out, args[2], na = "null", auto_unbox = TRUE)
