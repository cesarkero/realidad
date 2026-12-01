# =============================================================================
# INVENTE (Inventario de Entes del Sector Público Local, Ministerio de
# Hacienda): lee el HTML guardado en fuentes/INVENTE y escribe
# data/borme/invente_dependientes.csv (entes dependientes de una entidad
# local), con sha256 y fecha de consulta. Piloto BORME, 2026-11-26.
#   Rscript procesos/10_recoger/invente_leer.R [archivo.html]
# =============================================================================
args <- commandArgs(TRUE)
f <- if (length(args)) args[1] else
    "fuentes/INVENTE/ListadoInventario_20261126.html"
t <- paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
filas <- strsplit(t, "</tr>", fixed = TRUE)[[1]]
dec <- function(z) {
    for (i in which(grepl("&#x", z, fixed = TRUE))) {
        h <- unique(regmatches(z[i], gregexpr("&#x[0-9A-Fa-f]+;", z[i]))[[1]])
        for (k in h) z[i] <- gsub(k, intToUtf8(strtoi(gsub("[&#x;]", "", k),
            16L)), z[i], fixed = TRUE)
    }
    gsub("&amp;", "&", gsub("&quot;", "\"", z, fixed = TRUE), fixed = TRUE)
}
celda <- function(x) {
    m <- strsplit(x, "</td>", fixed = TRUE)[[1]]
    m <- sub("^.*<td[^>]*>", "", m[grepl("<td", m, fixed = TRUE)])
    trimws(dec(gsub("<[^>]+>", "", m)))
}
x <- lapply(filas, celda)
x <- x[lengths(x) == 19]
m <- do.call(rbind, x)
d <- data.frame(ente_cif = m[, 1], ente_prov = m[, 3], ente_corp = m[, 4],
    ente = m[, 8], dep_cif = m[, 9], dep_prov = m[, 11], dep = m[, 16],
    dep_tipo = paste(m[, 13], m[, 14], sep = ""), clasificacion = m[, 17],
    fecha_sectorizacion = m[, 18], participacion_mayoritaria = m[, 19],
    stringsAsFactors = FALSE)
d <- d[nzchar(d$dep), ]
# fecha de consulta: la del nombre del archivo (_AAAAMMDD.html); si no la
# lleva, la de modificación del archivo (2026-11-30; antes, fija)
fe <- regmatches(basename(f), regexpr("[0-9]{8}(?=\\.html$)", basename(f),
    perl = TRUE))
d$fecha_consulta <- if (length(fe)) format(as.Date(fe, "%Y%m%d")) else
    format(file.mtime(f), "%Y-%m-%d")
d$sha256 <- strsplit(readLines(sub("\\.html$", ".sha256", f), warn = FALSE),
    " ")[[1]][1]
utils::write.csv(d, "data/borme/invente_dependientes.csv", row.names = FALSE)
cat(nrow(d), "entes dependientes\n")
