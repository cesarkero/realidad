# Criterio común de redondeo para cifras dichas (plan_cifras.md).
#   cifra exacta: ±5 % («abre el margen de error al menos al 5 %»)
#   cifra redonda («700.000», «dos millones»): ±5 % también (no se amplía más:
#   sería arbitrario y las cifras muy redondas ya caben en ±5 %)
#   con «casi / unos / cerca de / en torno a / del orden de…»: ±10 %
#   «más de / menos de»: desigualdad sin margen (no cuenta como aproximativo)
# Margen relativo: |dicha − oficial| / oficial. Los porcentajes y precios con
# decimales de algunas reglas conservan su tolerancia absoluta en puntos.
# Reglas que lo usan: bde-vivienda-v4, padron-v4, ine-prop-v2, ss-pensiones-v2,
# bde-deuda-ccaa-v2, aeat-recaudacion-v2, ine-etcl-v2, ine-ecp-v2, ree-omie-v2,
# vivienda-ine-v3, ficha.

.TOL_APROX <- paste0("\\b(casi|unos|unas|cerca de|alrededor de|en torno a|",
    "del orden de|aproximadamente|rozando|roza|ronda|apenas|poco m[áa]s de|",
    "poco menos de|algo m[áa]s de|algo menos de|m[áa]s o menos|y pico|",
    "entorno)\\b")
.TOL_MAS   <- paste0("(?<!poco )(?<!algo )\\b(m[áa]s de|por encima de|como ",
    "m[íi]nimo|al menos|superior a|superad[oa]s?|supera|superan|superar|",
    "sobrepas\\w+|rebas\\w+)\\b")
.TOL_MENOS <- paste0("(?<!poco )(?<!algo )\\b(menos de|por debajo de|no ",
    "supera|no llega|como m[áa]ximo)\\b")

#' ¿Es una cifra redonda? (sin decimales, múltiplo de 50 de su orden: 750.000,
#' 5.500, 2.000)
#' @export
cifra_redonda <- function(v) {
    if (is.na(v) || v < 100 || v != round(v)) return(FALSE)
    u <- 10^(floor(log10(v)) - 2)
    v %% (50 * max(u, 1)) == 0
}

#' Relación que dice la frase: «>» (más de), «<» (menos de) o «=»
#'
#' Con `pos` (dónde empieza la cifra que se contrasta) solo se miran los
#' `ventana` caracteres de delante: el modificador va pegado a su cifra
#' («más de 9.000 personas»). Sin `pos` se mira la frase entera, como antes.
#' Importa: «Más de 9.000 personas han llegado a la islita, que apenas tiene
#' 12.000 habitantes» no es un «más de» sobre los 12.000, y tomarlo por tal
#' daba por buena esa cifra contra la población de Canarias entera
#' (2026-12-07, visto al heredar el territorio del contexto).
#' @export
tolerancia_relacion <- function(texto, pos = NA, ventana = 40) {
    t <- tolower(texto)
    if (!is.na(pos) && pos > 1)
        t <- substr(t, max(1, pos - ventana), pos + 10)
    if (grepl(.TOL_MENOS, t, perl = TRUE)) "<" else if (grepl(.TOL_MAS, t,
        perl = TRUE)) ">" else "="
}

#' Dónde está una cifra dentro de la frase
#'
#' Para poder mirar «más de» / «menos de» solo junto a la cifra que se
#' contrasta. Prueba las formas en que suele estar escrita (1234, 1.234,
#' 1234,5, «1,2 millones»). Devuelve NA si no la encuentra: entonces
#' `tolerancia_relacion()` mira la frase entera, como siempre.
#' @export
tolerancia_pos <- function(texto, v) {
    if (is.na(v) || !nzchar(texto %||% "")) return(NA_integer_)
    formas <- unique(c(
        format(v, scientific = FALSE, trim = TRUE),
        format(v, big.mark = ".", decimal.mark = ",", scientific = FALSE,
            trim = TRUE),
        sub("\\.", ",", format(v, scientific = FALSE, trim = TRUE)),
        if (v >= 1e6 && v %% 1e5 == 0)
            sub("\\.", ",", format(v / 1e6, scientific = FALSE,
                trim = TRUE)),
        if (v >= 1000 && v %% 100 == 0)
            format(v / 1000, scientific = FALSE, trim = TRUE)))
    for (f in formas[nzchar(formas)]) {
        p <- regexpr(f, texto, fixed = TRUE)
        if (p[1] > 0) return(as.integer(p[1]))
    }
    NA_integer_
}

#' Tolerancia relativa del criterio común (0,05 / 0,10 con aproximativo)
#' @export
tolerancia_rel <- function(v,
        texto = "") if (grepl(.TOL_APROX, tolower(texto),
            perl = TRUE)) .10 else .05

#' Aplica el criterio: devuelve list(ok, tol, rel, motivo)
#' @param v cifra dicha; oficial valor oficial; texto la frase
#' @export
tolerancia_comparar <- function(v, oficial, texto = "", pos = NA) {
    rel <- tolerancia_relacion(texto, pos)
    tol <- tolerancia_rel(v, texto)
    motivo <- if (rel == ">") "«más de»: desigualdad" else if (rel ==
            "<") "«menos de»: desigualdad" else
                sprintf("±%s %% (%s)", format(100 * tol),
                    if (tol ==
                            .10) "con aproximativo" else if (
                                    cifra_redonda(
                                        v)) "cifra redonda" else "cifra exacta")
    ok <- switch(rel, ">" = oficial > v, "<" = oficial < v, abs(v - oficial) /
        oficial <= tol + 1e-9)
    list(ok = ok, tol = tol, rel = rel, motivo = motivo)
}

#' Tolerancia de las CUOTAS de un total (modelo/contraste/tolerancias.csv)
#'
#' Cifras que son un porcentaje o una cuota de un total (reparto de generación,
#' voto, extranjeros sobre la población, tasas de
#' actividad, empleo o paro, % del PIB): si el valor oficial es del 20 % o más,
#' margen de ±5 puntos; si es menor, el criterio común
#' de ±5 % relativo (así 7 % frente a 12 % no coincide). Con «casi», «unos»… el
#' margen se duplica. Las variaciones (IPC, crecimiento)
#' siguen con el criterio relativo común.
#' @return list(ok, tol, unidad = "puntos"|"relativo", dif_puntos, texto)
#' @export
tolerancia_cuota <- function(v, oficial, aprox = FALSE, umbral = 20) {
    pts <- oficial >= umbral
    tol <- if (pts) 5 * (if (aprox) 2 else 1) else 0.05 * (if (aprox) 2 else 1)
    dif <- v - oficial
    ok <- if (pts) abs(dif) <= tol + 1e-9 else abs(dif) / oficial <= tol + 1e-9
    f <- function(x) format(round(x, 1), decimal.mark = ",")
    list(ok = ok, tol = tol, unidad = if (pts) "puntos" else "relativo",
        dif_puntos = dif,
        texto = sprintf(
            "Diferencia %s puntos (dicho %s, oficial %s); margen %s.", f(dif),
            f(v), f(oficial),
            if (pts) sprintf("±%s puntos (cuota de %s %% o más)", f(tol),
                umbral) else sprintf("±%s %% relativo (cuota menor del %s %%)",
                    f(100 * tol), umbral)))
}
