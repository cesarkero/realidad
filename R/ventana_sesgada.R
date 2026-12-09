# =============================================================================
# ventana_sesgada.R  —  ¿El dato aguanta si se mira otro periodo?
#
# 2026-12-08 (usuario): «muchas afirmaciones se dan en contextos sesgados, con
# series cortadas al marco de interés». Decir «los alquileres han bajado» es
# cierto o falso según dónde se empiece a contar: el truco no está en la
# cifra, está en la ventana.
#
# Esto no juzga la intención, que no se puede saber. Compara la ventana que
# usa la frase con las demás ventanas razonables de la misma serie
# (`periodo_ventanas()`, `modelo/contraste/periodos.csv`) y dice si el signo
# se sostiene o solo aparece ahí. El resultado es una nota para la ficha,
# nunca un veredicto: una ventana corta puede estar perfectamente justificada
# (un dato recién publicado, un cambio de ley).
#
#   ventana_sesgada()  →  list(signo, aguantan, total, solo_aqui, texto)
# =============================================================================

#' ¿El signo del cambio se sostiene en otras ventanas?
#'
#' @param nivel serie de niveles con nombres de periodo (como
#' `periodo_ventanas()`).
#' @param inicio,fin periodos que usa la frase.
#' @return lista con el signo en la ventana de la frase, cuántas de las demás
#' ventanas razonables comparten ese signo, y un texto para la ficha.
#' NULL si no hay con qué comparar.
#' @export
ventana_sesgada <- function(nivel, inicio, fin = NULL) {
    fin <- fin %||% names(nivel)[length(nivel)]
    if (!(inicio %in% names(nivel)) || !(fin %in% names(nivel))) return(NULL)
    dicha <- nivel[[fin]] - nivel[[inicio]]
    sg <- sign(dicha)
    v <- periodo_ventanas(nivel, fin)
    if (is.null(v) || !nrow(v)) return(NULL)
    # la ventana de la frase no cuenta como «otra»
    v <- v[v$inicio != inicio, ]
    if (!nrow(v)) return(NULL)
    igual <- sum(sign(v$dif) == sg)
    rupturas <- unique(v$cruza[nzchar(v$cruza)])
    txt <- sprintf(
        "De %s a %s, %s. En %s de esta serie, %s.",
        inicio, fin,
        if (sg > 0) "sube" else if (sg < 0) "baja" else "no cambia",
        if (nrow(v) == 1) "la otra ventana razonable"
        else sprintf("las otras %d ventanas razonables", nrow(v)),
        if (igual == nrow(v)) "el cambio va en el mismo sentido"
        else if (igual == 0) "va en sentido contrario en todas"
        else sprintf(paste0("va en el mismo sentido en %d y en sentido ",
            "contrario en %d"), igual, nrow(v) - igual))
    if (length(rupturas))
        txt <- paste0(txt, sprintf(" Alguna de esas ventanas cruza %s, ",
            paste(rupturas, collapse = " y ")),
            "que rompe la serie.")
    list(signo = sg, aguantan = igual, total = nrow(v),
        solo_aqui = igual == 0, texto = txt)
}
