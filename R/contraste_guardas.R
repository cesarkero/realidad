# =============================================================================
# contraste_guardas.R  —  Guardas con nombre para los conectores de contraste
#
# 2026-12-05 (usuario: «hay que implementar un sistema de mejora, lo más local
# posible»; decisión 1 de la tanda). Hasta ahora cada conector descartaba una
# frase con una condición monolítica y contaba «sin regla» sin decir cuál de
# las comprobaciones había cortado: no se podía saber qué guarda sobra ni
# cuántas frases pierde. `guardas_motivo()` evalúa una lista con nombre, en
# orden, y devuelve el nombre de la primera que corta (NA si pasan todas).
#
# El motivo se guarda en `contraste_descarte` (migración 077), una fila por
# afirmación y regla, para poder medir guarda a guarda y para que la web
# pueda decir por qué una cifra sigue pendiente.
#
#   guardas_motivo(lista)            →  nombre de la guarda que corta, o NA
#   contraste_descarte_escribir()    →  guarda los motivos de una pasada
#   contraste_descarte_resumen()     →  reparto de motivos por regla
# =============================================================================

#' Primera guarda que descarta una frase
#'
#' @param guardas Lista con nombre de funciones sin argumentos que devuelven
#' TRUE si la frase se descarta. Se evalúan en orden y se para en la primera
#' que corta (las siguientes no llegan a ejecutarse).
#' @return El nombre de esa guarda, o NA_character_ si ninguna corta.
#' @export
guardas_motivo <- function(guardas) {
    for (n in names(guardas)) {
        v <- tryCatch(guardas[[n]](), error = function(e) FALSE)
        if (isTRUE(v)) return(n)
    }
    NA_character_
}

#' Cuál de varias cifras es la del tema
#'
#' Con varios porcentajes en una frase («la recaudación subió un 15 % y la
#' inflación se quedó en el 3 %»), cuál es el que habla del indicador: el más
#' cercano a su palabra clave, mirando primero **detrás** de la mención («la
#' inflación se queda en el 3 %») y solo si no hay ninguno detrás, delante
#' («un 4,9 % de inflación»). NA si no hay mención o si empatan dos cifras
#' distintas. 2026-12-08: sale de `.ipc_pc_cercano()`, que hacía esto mismo
#' solo para el IPC.
#' @param x frase. @param cifras las encontradas, en orden.
#' @param clave expresión regular de la palabra del indicador.
#' @param patron expresión regular con la que se encontraron las cifras.
#' @return posición en `cifras`, o NA.
#' @export
cifra_del_tema <- function(x, cifras, clave,
        patron = "\\d+(,\\d+)?\\s*(%|por ciento)") {
    m <- gregexpr(clave, x, ignore.case = TRUE, perl = TRUE)[[1]]
    if (m[1] == -1) return(NA_integer_)
    pos <- gregexpr(patron, x, perl = TRUE)[[1]]
    if (length(pos) != length(cifras)) return(NA_integer_)
    delante <- vapply(pos, function(p) {
        k <- m[m <= p]
        if (length(k)) p - max(k) else Inf
    }, 0)
    d <- if (any(is.finite(delante))) delante else
        vapply(pos, function(p) min(abs(m - p)), 0)
    i <- which(d == min(d))
    if (length(i) > 1 && length(unique(cifras[i])) > 1) return(NA_integer_)
    i[1]
}

#' Guardar los motivos de descarte de una pasada de contraste
#'
#' Sustituye los motivos anteriores de esa misma regla.
#' @param con Conexión. @param regla Autor de la regla («regla:ipc-v3»).
#' @param ids Identificadores de afirmación. @param motivos Motivo de cada
#' una (NA = no se descartó: no se guarda).
#' @export
contraste_descarte_escribir <- function(con, regla, ids, motivos) {
    stopifnot(length(ids) == length(motivos))
    hay <- !is.na(motivos)
    .transaccion(con, {
        DBI::dbExecute(con,
            "DELETE FROM contraste_descarte WHERE regla = ?",
            params = list(regla))
        if (any(hay))
            DBI::dbAppendTable(con, "contraste_descarte", data.frame(
                afirmacion_id = ids[hay], regla = regla,
                motivo = motivos[hay], creado_en = .ahora(),
                stringsAsFactors = FALSE))
    })
    invisible(sum(hay))
}

#' Reparto de motivos de descarte
#' @export
contraste_descarte_resumen <- function(con, regla = NULL) {
    q <- paste0("SELECT regla, motivo, COUNT(*) n FROM contraste_descarte ",
        if (is.null(regla)) "" else "WHERE regla = ? ",
        "GROUP BY regla, motivo ORDER BY n DESC")
    if (is.null(regla)) DBI::dbGetQuery(con, q)
    else DBI::dbGetQuery(con, q, params = list(regla))
}
