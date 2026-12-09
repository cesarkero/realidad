# =============================================================================
# vivienda_magnitud.R  —  De qué habla exactamente una frase de vivienda
#
# 2026-12-08 (usuario): «hay mucha trampa en cómo se afirman los datos de
# vivienda». La trampa no suele estar en la cifra, sino en **qué mide**: no es
# lo mismo el precio que piden los anuncios (idealista, Fotocasa) que el que
# se escritura (INE, registradores), ni la tasación (Tinsa, Ministerio), ni la
# renta de los contratos nuevos (fianzas de Incasòl), ni cuántas viviendas se
# ofertan. Todas suben y bajan a ritmos distintos, y a veces en sentidos
# distintos.
#
# Aquí se decide de qué habla la frase y con qué series se puede comparar,
# según `modelo/contraste/vivienda_series.csv`. Dos frases reales que costaron
# un falso cada una:
#   «la OFERTA de alquiler ha disminuido un 30 %»  → no es precio: no se
#       compara con el IPVA.
#   «el precio de la vivienda sube un 12 % según idealista» → es precio de
#       OFERTA: no se desmiente con el INE, que mide otra cosa.
#
#   vivienda_magnitud()  →  qué magnitud dice la frase
#   vivienda_series()    →  catálogo (CSV) con qué mide cada fuente
#   vivienda_comparables()  →  series que miden esa magnitud
# =============================================================================

.VM_PATRONES <- list(
    oferta = paste0("\\boferta\\b|anuncios?|se ofertan|pisos? en venta|",
        "stock|parque de (viviendas|alquiler)|disponibil|escasez|",
        "n[úu]mero de (viviendas|pisos)"),
    tasacion = "tasaci|tasad[oa]s?|valor de tasaci|imie|tinsa",
    transaccion = paste0("escritur|notari|registr|compraventas?|",
        "operaciones de (compra|venta)|se vendieron|se compraron"),
    alquiler = paste0("alquiler|alquileres|arrendamiento|renta del alquiler|",
        "inquilin"),
    hipoteca = "hipotec",
    precio = paste0("precio|cuesta|cuestan|vale|valen|euros? el metro|",
        "euros?/m2|euros? por metro|m2|metro cuadrado|se paga"))

#' Catálogo de series de vivienda
#' @export
vivienda_series <- function(f = "modelo/contraste/vivienda_series.csv")
    utils::read.csv(f, encoding = "UTF-8", stringsAsFactors = FALSE)

#' De qué magnitud habla una frase de vivienda
#'
#' @return vector con las magnitudes encontradas, de la más específica a la
#' más general: «oferta», «tasacion», «transaccion», «hipoteca», «alquiler»,
#' «precio». Vacío si no se reconoce ninguna.
#' @export
vivienda_magnitud <- function(texto) {
    x <- tolower(texto)
    v <- names(.VM_PATRONES)[vapply(.VM_PATRONES,
        function(p) grepl(p, x, perl = TRUE), NA)]
    # «oferta» manda sobre todo lo demás: «la oferta de alquiler ha bajado un
    # 30 %» habla de cuántas viviendas hay, no de lo que cuestan
    if ("oferta" %in% v) return("oferta")
    # «precio» solo cuenta si no hay otra más concreta que lo explique
    if (length(v) > 1 && "precio" %in% v &&
        any(c("tasacion", "transaccion") %in% v))
        v <- setdiff(v, "precio")
    v
}

#' Series que pueden contrastar esa magnitud
#'
#' Devuelve las filas del catálogo cuya columna `mide` casa con la magnitud
#' de la frase. Si la frase habla de oferta y la serie mide transacción (o al
#' revés), **no son comparables**: esa es la trampa que se quiere evitar.
#' @param magnitudes lo que devuelve `vivienda_magnitud()`.
#' @export
vivienda_comparables <- function(magnitudes, cat = vivienda_series()) {
    if (!length(magnitudes)) return(cat[0, ])
    casa <- function(mide) {
        m <- tolower(mide)
        cantidad <- grepl("n[úu]mero|operaciones|unidades", m)
        c(# ninguna serie del catálogo mide cuánta vivienda se oferta:
            # una frase de oferta se queda sin con qué compararse, y eso es
            # justo lo que hay que decir
            oferta = FALSE,
            tasacion = grepl("tasaci", m),
            transaccion = grepl("n[úu]mero de compraventas|operaciones", m),
            alquiler = grepl("alquiler", m),
            hipoteca = grepl("hipotec", m),
            precio = grepl("precio|renta", m) && !cantidad)
    }
    ok <- vapply(cat$mide, function(m) any(casa(m)[magnitudes]), NA)
    cat[ok, ]
}
