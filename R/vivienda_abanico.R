# =============================================================================
# vivienda_abanico.R  —  Qué dice cada fuente, y qué mide cada una
#
# 2026-12-08 (usuario): «hay mucha trampa en cómo se afirman los datos de
# vivienda; debemos combinar fuentes». Aquí se juntan las fuentes conectadas
# para su último dato publicado, **sin sumarlas ni promediarlas**: miden cosas
# distintas (tasación, transacción, renta del alquiler) y la diferencia entre
# ellas es lo que permite decir «sube» o «baja» según a quién se cite.
#
# Fuentes y su estado (ver `modelo/contraste/vivienda_series.csv`):
#   Tinsa IMIE (tasación, mensual)        conectado, R/tinsa.R
#   Eurostat HPI (transacción, trimestral) conectado aquí
#   INE IPVA (renta del alquiler, anual)  conectado, contraste_alquiler()
#   idealista y Fotocasa (oferta)         SOLO A MANO: 403 y robots Disallow
#   SERPAVI (alquiler oficial detallado)  SOLO A MANO: reCAPTCHA
#
#   hpi_espana()        →  precio de transacción, variación interanual
#   vivienda_abanico()  →  una fila por fuente, con lo que mide
# =============================================================================

#' Precio de la vivienda en España (Eurostat HPI), variación interanual
#'
#' `prc_hpi_q`, unidad RCH_A (variación sobre el mismo trimestre del año
#' anterior), compra total. Mide **transacción**, como el IPV del INE, pero
#' con las series etiquetadas de forma legible.
#' @return data.frame periodo, valor (del más antiguo al más reciente).
#' @export
hpi_espana <- function(con, trimestres = 8) {
    e <- .c2_eurostat(con, "prc_hpi_q",
        paste0("unit=RCH_A&purchase=TOTAL&geo=ES&lastTimePeriod=",
            trimestres),
        paste0("Eurostat, precio de la vivienda (HPI): variación sobre el ",
            "mismo trimestre del año anterior (prc_hpi_q)"),
        "eurostat_hpi")
    d <- e$d
    if (is.null(d) || !nrow(d)) return(NULL)
    d <- d[order(d$time), c("time", "valor")]
    names(d) <- c("periodo", "valor")
    structure(d, doc = e$doc)
}

#' Abanico de fuentes del precio de la vivienda
#'
#' Lo que dice cada fuente para su último dato publicado, dejando claro que
#' **no miden lo mismo**: tasación (Tinsa), transacción escriturada (INE IPV)
#' y renta del alquiler declarada (INE IPVA). Cuando se separan mucho, la
#' diferencia es información, no ruido: suele ser lo que permite decir «los
#' pisos suben» o «bajan» según a quién se cite.
#' @return data.frame serie, mide, periodo, interanual.
#' @export
vivienda_abanico <- function(con) {
    out <- list()
    t <- tryCatch(tinsa_imie(con), error = function(e) NULL)
    if (!is.null(t) && !is.na(t$interanual))
        out[[length(out) + 1L]] <- data.frame(serie = "tinsa_imie",
            mide = "tasación", periodo = sprintf("%d-%02d", t$anio, t$mes),
            interanual = t$interanual, stringsAsFactors = FALSE)
    # Transacción: se usa Eurostat (HPI) y no el IPV del INE porque la tabla
    # 79563 trae varias series sin etiqueta legible y elegir a ojo sería
    # inventar; el HPI mide lo mismo y viene etiquetado (2026-12-08).
    h <- tryCatch(hpi_espana(con), error = function(e) NULL)
    if (!is.null(h) && nrow(h))
        out[[length(out) + 1L]] <- data.frame(serie = "eurostat_hpi",
            mide = "transacción (precio de compraventa)",
            periodo = h$periodo[nrow(h)], interanual = h$valor[nrow(h)],
            stringsAsFactors = FALSE)
    alq <- tryCatch({
        s <- .cd_ine(con, 59056, 15, "INE, IPVA (tabla 59056)",
            "Alquiler (INE IPVA)")
        s$s[["IPVA5016"]]
    }, error = function(e) NULL)
    if (!is.null(alq)) {
        a <- alq[!is.na(alq$valor), ]
        a <- a[order(a$anyo), ]
        if (nrow(a)) out[[length(out) + 1L]] <- data.frame(
            serie = "ine_ipva", mide = "renta del alquiler declarada",
            periodo = as.character(a$anyo[nrow(a)]),
            interanual = a$valor[nrow(a)], stringsAsFactors = FALSE)
    }
    if (!length(out)) return(NULL)
    do.call(rbind, out)
}
