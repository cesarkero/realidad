# =============================================================================
# manifiesto_sha256.R  —  Manifiesto de sha256 de una carpeta de fuentes/
# =============================================================================

#' Manifiesto de sha256 de una carpeta de fuentes
#'
#' Para archivos sin fila propia en la tabla `fuente` (listados de episodios,
#' copias de normas, conjuntos de referencia…): escribe
#' `<carpeta>/manifiesto_sha256.json` con ruta relativa, bytes, fecha de
#' modificación y sha256 de cada archivo. Solo lee los archivos. Si el
#' manifiesto ya existe, reutiliza el sha256 de los archivos cuyo tamaño y fecha
#' no han cambiado. `fuentes_registro()` cuenta los sha256 por la columna
#' `manifiesto` de `modelo/fuentes/series.csv`. Uso: `Rscript -e
#' 'devtools::load_all(); manifiesto_sha256("fuentes/CONGRESO/retribuciones")'`
#' @param carpetas una o varias carpetas
#' @export
manifiesto_sha256 <- function(carpetas) {
    nombre <- "manifiesto_sha256.json"
    js <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE))
    for (carpeta in carpetas) {
        destino <- file.path(carpeta, nombre)
        previo <- if (file.exists(destino)) jsonlite::fromJSON(destino)$archivos
        if (!is.data.frame(previo))
            previo <- data.frame(
                ruta = character(), bytes = numeric(), modificado = character(),
                sha256 = character()
            )
        rel <- list.files(
            carpeta, recursive = TRUE, all.files = TRUE, no.. = TRUE
        )
        rel <- sort(rel[basename(rel) != nombre], method = "radix")
        ar <- data.frame(
            ruta = rel, bytes = file.size(file.path(carpeta, rel)),
            modificado = format(
                file.mtime(file.path(carpeta, rel)), "%Y-%m-%dT%H:%M:%S"
            ),
            sha256 = NA_character_
        )
        k <- match(ar$ruta, previo$ruta)
        igual <- !is.na(k) & ar$bytes == previo$bytes[k] & ar$modificado ==
            previo$modificado[k]
        ar$sha256[igual] <- previo$sha256[k[igual]]
        ar$sha256[!igual] <- vapply(
            file.path(carpeta, ar$ruta[!igual]),
            function(f) digest::digest(file = f, algo = "sha256"), ""
        )
        # mismo formato que el json.dump(indent=0) de antes
        filas <- sprintf(
            paste0(
                "{\n\"ruta\": %s,\n\"bytes\": %.0f,\n\"modificado\": %s,",
                "\n\"sha256\": %s\n}"
            ),
            vapply(ar$ruta, js, ""), ar$bytes, vapply(ar$modificado, js, ""),
            vapply(ar$sha256, js, "")
        )
        cat(
            sprintf(
                paste0(
                    "{\n\"carpeta\": %s,\n\"generado\": %s,",
                    "\n\"generado_por\": \"R: manifiesto_sha256()\",",
                    "\n\"archivos\": %s\n}"
                ),
                js(carpeta), js(format(Sys.time(), "%Y-%m-%dT%H:%M:%S")),
                if (nrow(ar))
                    paste0("[\n", paste(filas, collapse = ",\n"), "\n]")
                else "[]"
            ),
            file = destino
        )
        message(sprintf("%s: %d archivos", carpeta, nrow(ar)))
    }
    invisible(NULL)
}
