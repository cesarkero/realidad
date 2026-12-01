# =============================================================================
# cnmv_participaciones.R — Participaciones significativas declaradas en la
# CNMV
# =============================================================================

#' Participaciones significativas declaradas en la CNMV
#'
#' Registro oficial (Real Decreto 1362/2007): quién declara un porcentaje
#' significativo de derechos de voto en una sociedad cotizada española.
#' Fuente primaria de «grandes fortunas» (regla:cnmv_accionista-v1 en
#' `R/parentescos.R`).
#'
#' 1. Busca en «Participaciones significativas y autocartera»
#'    (`busqueda?id=7`) los emisores con notificaciones desde `desde`
#'    → `lista.html`.
#' 2. Por cada emisor (NIF): `ps_ac_ini?nif=` → enlace qS →
#'    `Notificaciones-Participaciones?qS=`.
#' 3. Guarda cada HTML con su sha256 (`manifiesto.tsv`) y la tabla de
#'    accionistas significativos en `participaciones.tsv`.
#'
#' robots.txt de cnmv.es (24-6-2025) solo prohíbe `*.shtml`. Pausa de 4 s
#' entre peticiones, User-Agent del proyecto, sin correo; las cookies de
#' sesión viven solo en un temporal del proceso. Un error en un emisor se
#' anota y se sigue tras 30 s, sin reintentos.
#' @param out carpeta de salida (se reescriben manifiesto y tabla)
#' @param desde fecha inicial de la búsqueda (dd/mm/aaaa)
#' @param base dirección de las consultas de la CNMV
#' @param pausa segundos entre peticiones
#' @return número de emisores, invisible
#' @export
cnmv_participaciones <- function(
        out = file.path(.raiz(), "fuentes", "PARENTESCOS", "CNMV"),
        desde = "01/01/2018",
        base = "https://www.cnmv.es/portal/Consultas/", pausa = 4) {
    dir.create(out, showWarnings = FALSE, recursive = TRUE)
    galletas <- tempfile("cnmv_cookies_")
    on.exit(unlink(galletas), add = TRUE)
    man <- file.path(out, "manifiesto.tsv")
    .escribir_lineas("archivo\turl\tsha256\tcapturado", man)
    pedir <- function(url, datos = NULL, nombre = NULL) {
        Sys.sleep(pausa)
        r <- httr2::request(url) |>
            httr2::req_user_agent(.UA_PROYECTO) |>
            httr2::req_cookie_preserve(galletas) |>
            httr2::req_timeout(60)
        if (!is.null(datos)) {
            r <- httr2::req_body_raw(r, datos,
                                     "application/x-www-form-urlencoded")
        }
        b <- httr2::resp_body_raw(httr2::req_perform(r))
        if (!is.null(nombre)) {
            writeBin(b, file.path(out, nombre))
            .escribir_lineas(paste(
                nombre, url, digest::digest(b, algo = "sha256",
                                            serialize = FALSE),
                format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), sep = "\t"
            ), man, append = TRUE)
        }
        .texto_utf8(b)
    }
    url <- paste0(base, "busqueda?id=7")
    t <- pedir(url)
    m <- regmatches(t, gregexec(paste0(
        "<input[^>]*type=\"hidden\"[^>]*name=\"([^\"]+)\"[^>]*",
        "value=\"([^\"]*)\""
    ), t, perl = TRUE))[[1]]
    campos <- list()
    for (j in seq_len(ncol(m))) campos[[m[2, j]]] <- .html_unescape(m[3, j])
    pre <- "ctl00$ContentPrincipal$"
    campos[[paste0(pre, "wNombreEntidad$txtDenominacion")]] <- ""
    campos[[paste0(pre, "wFechas$fecha_desde")]] <- desde
    campos[[paste0(pre, "wFechas$fecha_hasta")]] <- format(Sys.Date(),
                                                           "%d/%m/%Y")
    campos[[paste0(pre, "btnOk")]] <- "Buscar"
    cuerpo <- paste(.quote_plus(names(campos)),
                    .quote_plus(unlist(campos)), sep = "=", collapse = "&")
    t <- pedir(url, charToRaw(enc2utf8(cuerpo)), "lista.html")
    emisores <- .cnmv_emisores(t)
    message("emisores: ", nrow(emisores))
    tab <- file.path(out, "participaciones.tsv")
    .escribir_lineas(.CNMV_CAB, tab)
    for (i in seq_len(nrow(emisores))) {
        nif <- emisores$nif[i]
        emisor <- emisores$emisor[i]
        tryCatch({
            t <- pedir(paste0(base, "derechosvoto/ps_ac_ini?nif=",
                              .quote_url(nif)))
            q <- regmatches(t, regexpr(paste0(
                "Notificaciones-Participaciones\\.aspx\\?qS=",
                "\\{[0-9a-fA-F-]+\\}"
            ), t, perl = TRUE))
            if (!length(q)) {
                message("sin qS: ", nif, " ", emisor)
            } else {
                nombre <- paste0(gsub("[^A-Za-z0-9]", "", nif), ".html")
                t <- pedir(paste0(
                    base, "derechosvoto/Notificaciones-Participaciones.aspx",
                    "?qS=", .quote_url(sub("^.*qS=", "", q))
                ), NULL, nombre)
                .escribir_lineas(.cnmv_filas(t, nif, emisor, nombre), tab,
                                 append = TRUE)
            }
        }, error = function(e) {
            message("error: ", nif, " ", emisor, " ", conditionMessage(e))
            Sys.sleep(30)
        })
    }
    message("hecho")
    invisible(nrow(emisores))
}

.CNMV_CAB <- paste(
    "nif", "emisor", "titular", "pct_acciones", "pct_directo",
    "pct_indirecto", "pct_instrumentos", "pct_total", "fecha_registro",
    "archivo", sep = "\t"
)

# Texto de una celda: sin etiquetas, entidades resueltas, espacios juntos
.cnmv_limpio <- function(x) {
    .py_strip(.py_espacios(.html_unescape(gsub("<[^>]+>", " ", x,
                                               perl = TRUE))))
}

# Emisores (NIF y nombre) de la página de resultados
.cnmv_emisores <- function(t) {
    m <- regmatches(t, gregexec("<option[^>]*value=\"([^\"]+)\">([^<]*)", t,
                                perl = TRUE))[[1]]
    if (!length(m)) return(data.frame(nif = character(), emisor = character()))
    data.frame(nif = m[2, ], emisor = .cnmv_limpio(m[3, ]),
               stringsAsFactors = FALSE)
}

# Filas de la tabla de accionistas significativos de un emisor
.cnmv_filas <- function(t, nif, emisor, nombre) {
    g <- regmatches(t, regexpr(paste0(
        "(?s)id=\"ctl00_ContentPrincipal_gridAccionistasSignificativos\"",
        ".*?</table>"
    ), t, perl = TRUE))
    if (!length(g)) return(character(0))
    trs <- regmatches(g, gregexec("(?s)<tr[^>]*>(.*?)</tr>", g,
                                  perl = TRUE))[[1]]
    out <- character(0)
    for (fila in if (length(trs)) trs[2, ] else character(0)) {
        tds <- regmatches(fila, gregexec("(?s)<td[^>]*>(.*?)</td>", fila,
                                         perl = TRUE))[[1]]
        cel <- if (length(tds)) .cnmv_limpio(tds[2, ]) else character(0)
        if (length(cel) >= 7 && nzchar(cel[1])) {
            out <- c(out, paste(c(nif, emisor, cel[1:7], nombre),
                                collapse = "\t"))
        }
    }
    out
}
