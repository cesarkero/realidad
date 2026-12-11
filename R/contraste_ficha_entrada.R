# =============================================================================
# contraste_ficha_entrada.R — entrada común por ficha (2026-12-11)
#
# Las reglas smi-v4, afiliacion-v3, comercio-exterior-v1 y epa-temporalidad-v1
# aceptan un argumento opcional `ficha`: lo que devuelve `ficha_entrada()`.
# Con ficha toman indicador, cifra, unidad y periodo de ella, no del texto;
# sin ella (NULL) leen la frase como hasta ahora. Las guardas de texto
# (previsión, subgrupo, sector…) siguen igual. Piloto: notas/plan_cifras.md.
# =============================================================================

#' Ficha de una frase (lista del jsonl del piloto) en la forma que leen las
#' reglas. `ok = FALSE` con `motivo` si no sirve para contrastar.
#' @param f lista con indicador, valor_num, unidad, periodo, subtipo,
#'   ambito_tipo, cifra_literal, tiene_valor y cita_tercero
#' @export
ficha_entrada <- function(f) {
    mal <- function(m) list(ok = FALSE, motivo = m)
    if (is.null(f)) return(mal("sin ficha"))
    if (!isTRUE(f$tiene_valor) || is.null(f$valor_num))
        return(mal("la ficha no trae cifra"))
    if (isTRUE(f$cita_tercero)) return(mal("la ficha marca cita de tercero"))
    if (f$subtipo %in% c("prevision", "propuesta", "objetivo"))
        return(mal("la ficha marca previsión, propuesta u objetivo"))
    p <- f$periodo
    list(ok = TRUE, motivo = "", indicador = f$indicador,
        valor = as.numeric(f$valor_num), unidad = f$unidad,
        subtipo = f$subtipo, ambito = f$ambito_tipo,
        literal = tolower(f$cifra_literal),
        anio = if (grepl("^\\d{4}(-\\d{2}|T[1-4])?$", p))
            as.integer(substr(p, 1, 4)) else NA_integer_,
        mes = if (grepl("^\\d{4}-\\d{2}$", p)) p else NA_character_,
        trim = if (grepl("^\\d{4}T[1-4]$", p)) p else NA_character_)
}

#' Lee un jsonl de fichas: lista con nombre = id, con `ficha` y `fecha`
#' @export
ficha_leer <- function(ruta) {
    l <- lapply(readLines(ruta, encoding = "UTF-8"), jsonlite::fromJSON,
        simplifyVector = FALSE)
    stats::setNames(l, vapply(l, function(z) z$id, ""))
}

# Ficha de una frase dentro de `fichas` (NULL = sin fichas: la regla lee el
# texto; con fichas pero sin esa frase, `ok = FALSE`)
.ficha_de <- function(fichas, id) {
    if (is.null(fichas)) return(NULL)
    ficha_entrada(fichas[[id]]$ficha)
}
