# =============================================================================
# encuestas_escanos.R  —  ENCUESTAS: del voto a los escaños
# (notas/plan_encuestas.md). Viene de RCIS (R/escanos.R).
#
# LOREG (Ley Orgánica 5/1985 del Régimen Electoral General):
#   art. 162: 350 diputados; 2 por provincia, 1 Ceuta y 1 Melilla; los 248
#             restantes, por población de derecho y resto mayor.
#   art. 163: barrera del 3 % de los votos válidos de la circunscripción (el
#             voto en blanco es válido, art. 96.5), D'Hondt y, si empatan los
#             cocientes, gana la candidatura con más votos totales.
# web/js/encuestas_modelo.js repite estas cuentas en el navegador.
# =============================================================================

#' Escaños por provincia según el art. 162 de la LOREG
#'
#' @param poblacion vector con nombres (código INE de provincia, «01»…«52») y
#'   población de derecho (cifras oficiales del Padrón).
#' @param total diputados (350).
#' @param minimo mínimo inicial por provincia (2).
#' @return vector entero con nombres: escaños por provincia.
#' @export
encuestas_loreg_escanos <- function(poblacion, total = 350L, minimo = 2L) {
    stopifnot(!is.null(names(poblacion)))
    ciudades <- names(poblacion) %in% c("51", "52")
    esc <- stats::setNames(integer(length(poblacion)), names(poblacion))
    esc[ciudades] <- 1L
    prov <- poblacion[!ciudades]
    restantes <- total - sum(esc[ciudades]) - minimo * length(prov)
    cuota <- sum(prov) / restantes
    entero <- floor(prov / cuota)
    resto <- prov / cuota - entero
    faltan <- restantes - sum(entero)
    extra <- integer(length(prov))
    extra[order(-resto)[seq_len(faltan)]] <- 1L
    esc[!ciudades] <- minimo + as.integer(entero) + extra
    esc
}

#' Reparto D'Hondt en una circunscripción
#'
#' @param votos vector con nombres: votos (o proporciones) por candidatura.
#' @param escanos escaños a repartir.
#' @param validos votos válidos de la circunscripción (candidaturas + blanco);
#'   por defecto, la suma de `votos`.
#' @param umbral fracción mínima de los válidos (0,03 en el Congreso).
#' @return vector entero con nombres: escaños por candidatura.
#' @export
encuestas_dhondt <- function(votos, escanos, validos = sum(votos),
                             umbral = 0.03) {
    votos[is.na(votos)] <- 0
    res <- stats::setNames(integer(length(votos)), names(votos))
    ok <- votos >= umbral * validos & votos > 0
    if (!any(ok) || escanos < 1) return(res)
    v <- votos[ok]
    div <- seq_len(escanos)
    q <- data.frame(
        c = rep(names(v), each = escanos),
        q = as.vector(t(outer(v, div, "/"))),
        v = rep(v, each = escanos)
    )
    # cociente mayor; empate → más votos totales (art. 163.1.d)
    q <- q[order(-q$q, -q$v), ][seq_len(escanos), ]
    t <- table(factor(q$c, levels = names(v)))
    res[names(t)] <- as.integer(t)
    res
}

#' D'Hondt en todas las provincias
#'
#' @param votos data.frame con columnas prov, cand, votos.
#' @param escanos vector con nombres (prov) de escaños.
#' @param validos vector con nombres (prov) de votos válidos (con blanco).
#' @param umbral barrera (0,03).
#' @param excluir candidaturas que suman votos válidos pero no optan a escaño
#'   como bloque («OTROS», agregado de muchas listas pequeñas, y el blanco).
#' @export
encuestas_dhondt_provincias <- function(votos, escanos, validos,
                                        umbral = 0.03,
                                        excluir = c("OTROS", "BLANCO")) {
    out <- lapply(split(votos, votos$prov), function(d) {
        p <- d$prov[1]
        d <- d[!d$cand %in% excluir, ]
        e <- encuestas_dhondt(
            stats::setNames(d$votos, d$cand), escanos[[p]], validos[[p]],
            umbral
        )
        data.frame(prov = p, cand = names(e), escanos = as.integer(e))
    })
    do.call(rbind, out)
}
