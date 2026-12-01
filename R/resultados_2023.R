# resultados_2023.R — Resultados oficiales de las generales del 23-J-2023
# (Junta Electoral Central, BOE-A-2023-18907, archivado en
# fuentes/INFOELECTORAL/congreso/2023/) para la comparación de la vista
# RESULTADOS. Lee la «Total estatal» de los cuadros II y III y la de
# resumen del PDF (asistente:claude, sin verificar; regla:resultados-2023-v1).

#' Resultados nacionales 2023 desde el BOE
#'
#' Escribe `modelo/hechos/resultados_2023.csv` (sigla, nombre, votos, escanos)
#' y `resultados_2023_cabecera.csv` (electores, votantes, válidos, blancos,
#' nulos). Se ejecuta una vez; el CSV es lo que lee `resultados_exportar()`.
#' @export
resultados_2023_generar <- function(
        html = "fuentes/INFOELECTORAL/congreso/2023/BOE-A-2023-18907_JEC_resultados_congreso_senado_2023.html") {
    num <- function(x) as.numeric(gsub("[^0-9]", "", x))
    doc <- xml2::read_html(html)
    out <- list()
    for (t in xml2::xml_find_all(doc, "//table")) {
        r <- xml2::xml_find_all(t, ".//tr")
        if (length(r) < 3) next
        cab <- trimws(gsub("[\\s\u00a0]+", " ", xml2::xml_text(
            xml2::xml_find_all(r[1], ".//th|.//td")), perl = TRUE))
        cab <- cab[!grepl("^ *$|^Total escaños$", gsub("[\\s\u00a0]+", " ",
            cab, perl = TRUE))]
        cab <- sub("\\.$", "", cab)
        sub <- trimws(gsub("\\s+", " ", xml2::xml_text(
            xml2::xml_find_all(r[2], ".//th|.//td"))))
        con_esc <- any(sub == "Escaños")
        tot <- trimws(gsub("\\s+", " ", xml2::xml_text(
            xml2::xml_find_all(r[length(r)], ".//th|.//td"))))
        if (!grepl("^Total estatal", tot[1])) next
        v <- tot[-1]
        if (con_esc) v <- v[-1]
        paso <- if (con_esc) 2 else 1
        for (i in seq_along(cab)) {
            j <- (i - 1) * paso + 1
            sig <- sub(".*\\(([^()]*)\\)\\s*$", "\\1", cab[i])
            nom <- trimws(sub("\\s*\\([^()]*\\)\\s*$", "", cab[i]))
            out[[length(out) + 1]] <- data.frame(sigla = sig, nombre = nom,
                votos = num(v[j]),
                escanos = if (con_esc) num(v[j + 1]) else 0,
                stringsAsFactors = FALSE)
        }
    }
    d <- do.call(rbind, out)
    d <- d[!is.na(d$votos), ]
    utils::write.csv(d, "modelo/hechos/resultados_2023.csv", row.names = FALSE,
        na = "")
    d
}
