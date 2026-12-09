# =============================================================================
# tinsa.R  —  IMIE de Tinsa: el precio de TASACIÓN, mes a mes
#
# 2026-12-08 (usuario: «hay que combinar fuentes… y usar organismos no
# oficiales que publican estudios»). El IMIE mide el valor de **tasación** de
# la vivienda, no lo que se escritura (INE) ni lo que se pide en los anuncios
# (idealista). Es mensual, así que llega mucho antes que el INE, y eso es
# justo lo que lo hace útil y lo que lo hace peligroso si se compara con otra
# cosa: ver `modelo/contraste/vivienda_series.csv`.
#
# robots.txt de www.tinsa.es (comprobado el 2026-12-08): permite el sitio
# salvo `/blog`, `/tag` y las versiones en otros idiomas. Se respeta: una
# petición por página, pausa de 3 s y el User-Agent del proyecto. El PDF de
# cada informe se archiva con sha256 como cualquier otra fuente primaria.
#
#   tinsa_informes()  →  informes mensuales publicados (url y mes)
#   tinsa_imie()      →  variación interanual del último informe, con su PDF
#                        archivado
# =============================================================================

.TINSA_IDX <- "https://www.tinsa.es/informes/imie-general/"
.TINSA_MESES <- c("enero", "febrero", "marzo", "abril", "mayo", "junio",
    "julio", "agosto", "septiembre", "octubre", "noviembre", "diciembre")

.tinsa_get <- function(url, pausa = 3) {
    Sys.sleep(pausa)
    r <- req_ca(url) |>
        httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_timeout(60) |>
        httr2::req_perform()
    httr2::resp_body_string(r)
}

#' Informes mensuales del IMIE publicados
#' @return data.frame url, mes, anio (los más recientes primero).
#' @export
tinsa_informes <- function() {
    h <- .tinsa_get(.TINSA_IDX)
    u <- unique(regmatches(h, gregexpr(
        "https://www\\.tinsa\\.es/informes/imie-general/tinsa-imie-[^\"']+/",
        h))[[1]])
    if (!length(u)) return(NULL)
    mes <- sub("^.*tinsa-imie-([a-zá-ú]+)-.*$", "\\1", u)
    anio <- suppressWarnings(as.integer(
        sub("^.*tinsa-imie-[a-zá-ú]+-(\\d{4}).*$", "\\1", u)))
    d <- data.frame(url = u, mes = match(mes, .TINSA_MESES), anio = anio,
        stringsAsFactors = FALSE)
    d <- d[!is.na(d$mes) & !is.na(d$anio), ]
    d[order(-d$anio, -d$mes), ]
}

#' Variación interanual del IMIE del último informe
#'
#' Archiva el PDF del informe con sha256 (fuente primaria) y lee de la página
#' la variación interanual que Tinsa destaca.
#' @return list(anio, mes, interanual, doc) o NULL si no se encuentra.
#' @export
tinsa_imie <- function(con) {
    d <- tinsa_informes()
    if (is.null(d) || !nrow(d)) {
        message("Tinsa: sin informes en el índice")
        return(NULL)
    }
    h <- .tinsa_get(d$url[1])
    # el PDF del mes, que es la fuente primaria que se archiva
    pdf <- unique(regmatches(h, gregexpr(
        "https://www\\.tinsa\\.es/wp-content/uploads/[^\"']+\\.pdf",
        h))[[1]])
    pdf <- pdf[grepl("imie", pdf, ignore.case = TRUE) &
        !grepl("-ENG", pdf, fixed = TRUE)]
    doc <- NA_character_
    if (length(pdf))
        doc <- tryCatch(acervo_registrar(con, "Tinsa", pdf[1],
            sprintf("Tinsa, IMIE General: informe de %s de %d",
                .TINSA_MESES[d$mes[1]], d$anio[1]),
            serie = "IMIE (Tinsa)", ext = "pdf", tipo_fuente = "privada",
            pagina = d$url[1]), error = function(e) NA_character_)
    # «…interanual en un 14,2 %…» (texto visible de la página)
    m <- regmatches(h, regexpr(
        "interanual[^.<]{0,40}?(\\d+,\\d+|\\d+)\\s*%", h, perl = TRUE))
    v <- if (length(m)) as.numeric(sub(",", ".",
        regmatches(m, regexpr("(\\d+,\\d+|\\d+)(?=\\s*%)", m,
            perl = TRUE)))) else NA_real_
    if (is.na(v)) message("Tinsa: no se ha podido leer la variación")
    list(anio = d$anio[1], mes = d$mes[1], interanual = v, doc = doc,
        pagina = d$url[1])
}
