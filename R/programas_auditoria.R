# =============================================================================
# programas_auditoria.R — auditoría de la extracción de promesas de los
# programas
# (notas/plan_programas.md). Solo lee: ni escribe en la base ni toca
# los PDF.
#   programas_auditar(frases)  -> una fila de recuentos por problema para un
#   vector de frases
#   programas_auditar_paginas(ruta, f, n) -> comprueba n frases al azar contra
#   su página del PDF
# =============================================================================

.AUD_FIN <- paste0("(?i)\\b(el|la|los|las|un|una|unos|unas|de|del|al|a|en|con|",
                    "por|para|y|e|o|u|ni|que|su|sus|se|lo|sobre|entre|sin|",
                    "como|i|amb|per|als|les|dels|els|do|da|dos|das|polo|pola)$")
.AUD_INI <- paste0("^(?i)(y|e|o|u|ni|pero|que|i|amb|per|de|del|la|el|los|las|",
                    "con|por|para|y)\\s")

#' Recuento de problemas de extracción en un vector de frases
#' @export
programas_auditar <- function(frases) {
    fr <- trimws(frases)
    n <- length(fr)
    sin_p <- sub("[.;:]+$", "", fr)
    pal <- lengths(strsplit(fr, "\\s+"))
    c(
        n = n,
        ini_mal = sum(
            grepl("^[\\p{Ll},;)]", fr, perl = TRUE) |
                grepl("^(?i)(y|e|o|u|ni|pero|i)\\s", fr, perl = TRUE)
        ),
        fin_mal = sum(
            grepl(.AUD_FIN, sin_p, perl = TRUE) |
                grepl(",$", fr) |
                !grepl("[.;:!?)»\"…]$", fr)
        ),
        corta = sum(pal < 6),
        pegada = sum(
            grepl(
                "\\b\\p{Lu}{3,}(\\s+[\\p{Lu}0-9,:]{2,}){3,}",
                fr, perl = TRUE
            ) |
                grepl(
                    "[.;]\\s+\\p{Lu}\\p{Ll}+(remos|aremos|eremos|iremos)\\b",
                    fr, perl = TRUE
                )
        ),
        maquetacion = sum(grepl(
            paste0("[•▪●◦§]|\\p{Ll}- \\p{Ll}|\\s\\d{1,3}\\s*$|^\\d{1,3}\\s|",
                    "\\.\\s*\\d{1,3}\\s+\\p{Lu}|\\s[|]\\s"),
            fr, perl = TRUE
        )),
        duplicada = sum(
            duplicated(tolower(gsub("[^[:alnum:]]", "", substr(fr, 1, 60))))
        ),
        caracteres = sum(
            grepl("[ﬀ-ﬆ�-]|Ã|Â|´[aeiou]|[aeiou]¨", fr, perl = TRUE)
        )
    )
}

#' ¿Está de verdad el comienzo de cada frase en la página citada del PDF?
#' @export
programas_auditar_paginas <- function(ruta, f, n = 10, semilla = 1) {
    set.seed(semilla)
    i <- sample(nrow(f), min(n, nrow(f)))
    norm <- function(x) gsub(
        "[^[:alnum:]]", "", tolower(gsub("-\\s*\n\\s*", "", x))
    )
    ok <- vapply(i, function(j) {
        pg <- paste(
            system2(
                "pdftotext",
                c(
                    "-enc", "UTF-8", "-f", f$pagina[j], "-l", f$pagina[j],
                    shQuote(ruta), "-"
                ),
                stdout = TRUE, stderr = FALSE
            ),
            collapse = "\n"
        )
        ini <- norm(substr(f$frase[j], 1, 45))
        grepl(ini, norm(pg), fixed = TRUE)
    }, logical(1))
    c(probadas = length(i), en_su_pagina = sum(ok))
}
