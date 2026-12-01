# =============================================================================
# datos_abiertos.R  —  Documentación del paquete descargable de parquet
#
# Tras exportar_publico(), escribe:
#   - <dir>/LEEME_datos.md: avisos (fuentes, licencias, sin verificar, base
#     legal de quien reutiliza, corrección y retirada, versión y cambios),
#     archivos con filas y tamaño, y diccionario de columnas, a partir de
#     modelo/publicar/ (LEEME_datos.md, archivos.csv, diccionario.csv,
#     cambios.csv)
#   - about/datos_abiertos.md: la sección «Datos abiertos» de About (solo al
#     exportar a web/datos; la demo no la toca)
# =============================================================================

# Tamaño legible (KB/MB, coma decimal)
.tam_legible <- function(b) ifelse(b >= 1e6,
    paste(formatC(b / 1e6, format = "f", digits = 1, decimal.mark = ","),
        "MB"),
    paste(formatC(round(b / 1e3), format = "d", big.mark = ".",
        decimal.mark = ","), "KB"))

.num_es <- function(n) format(n, big.mark = ".", decimal.mark = ",",
    scientific = FALSE, trim = TRUE)

#' Documentar los datos abiertos
#'
#' @param tablas Tablas escritas como parquet (lista con nombre).
#' @param dir Carpeta de los parquet.
#' @param fecha Fecha de exportación (ISO 8601).
#' @param modelo Carpeta con la plantilla y los metadatos.
#' @param about Sección de About que se reescribe (NULL: ninguna).
#' @return Invisible: ruta del LEEME.
#' @export
datos_abiertos_documentar <- function(tablas, dir, fecha = .ahora(),
        modelo = "modelo/publicar",
        about = if (identical(normalizePath(dir, mustWork = FALSE),
            normalizePath("web/datos", mustWork = FALSE)))
            "about/datos_abiertos.md" else NULL) {
    lee <- function(f) utils::read.csv(file.path(modelo, f),
        colClasses = "character", encoding = "UTF-8")
    meta <- lee("archivos.csv")
    dic <- lee("diccionario.csv")
    cam <- lee("cambios.csv")
    n <- names(tablas)
    f <- paste0(n, ".parquet")
    tam <- file.size(file.path(dir, f))
    k <- match(n, meta$archivo)
    desc <- ifelse(is.na(k), "", meta$descripcion[k])
    lic <- ifelse(is.na(k), "CC BY 4.0", meta$licencia[k])
    fue <- ifelse(is.na(k), "", meta$fuente[k])
    filas <- vapply(tablas, nrow, integer(1))
    archivos <- c("| Archivo | Qué es | Filas | Tamaño | Fuente | Licencia |",
        "|---|---|---:|---:|---|---|",
        sprintf("| `%s` | %s | %s | %s | %s | %s |", f, desc, .num_es(filas),
            .tam_legible(tam), fue, lic))
    tipo <- function(v) if (is.logical(v)) "lógico" else if
        (is.numeric(v)) "número" else "texto"
    diccionario <- unlist(lapply(n, function(t) {
        x <- tablas[[t]]
        x <- x[setdiff(names(x), "ruta_local")]
        d <- vapply(names(x), function(cn) {
            i <- which(dic$tabla == t & dic$columna == cn)
            if (!length(i)) i <- which(dic$tabla == "*" & dic$columna == cn)
            if (length(i)) dic$descripcion[i[1]] else ""
        }, "")
        c(sprintf("### `%s`", t), "", "| Columna | Tipo | Qué es |",
            "|---|---|---|",
            sprintf("| `%s` | %s | %s |", names(x),
                vapply(x, tipo, ""), d), "")
    }))
    cambios <- sprintf("- %s · %s", cam$fecha, cam$cambio)
    plantilla <- paste(readLines(file.path(modelo, "LEEME_datos.md"),
        warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    texto <- plantilla
    for (r in list(c("{{fecha}}", substr(fecha, 1, 10)),
            c("{{archivos}}", paste(archivos, collapse = "\n")),
            c("{{diccionario}}", paste(diccionario, collapse = "\n")),
            c("{{cambios}}", paste(cambios, collapse = "\n"))))
        texto <- gsub(r[1], r[2], texto, fixed = TRUE)
    leeme <- file.path(dir, "LEEME_datos.md")
    writeLines(texto, leeme, useBytes = TRUE)
    if (!is.null(about)) writeLines(c(
        "## Datos abiertos {#datos-abiertos}", "",
        sprintf(paste0("Versión del %s, regenerada cada día. Formato ",
            "Parquet. Avisos, licencias y diccionario de columnas: ",
            "[LEEME](datos/LEEME_datos.md)."), substr(fecha, 1, 10)), "",
        "| Archivo | Qué es | Tamaño | Licencia |", "|---|---|---:|---|",
        sprintf("| [%s](datos/%s) | %s | %s | %s |", n, f, desc,
            .tam_legible(tam), lic), "",
        paste0("La licencia no autoriza a tratar datos personales. Para ",
            "corregir o retirar un dato: [Correcciones y retiradas]",
            "(#correcciones); lo corregido desaparece de la versión ",
            "siguiente.")),
        about, useBytes = TRUE)
    invisible(leeme)
}
