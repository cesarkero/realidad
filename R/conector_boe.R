# =============================================================================
# conector_boe.R  —  Boletín Oficial del Estado (API de datos abiertos)
#
# Origen: boe (modelo/origenes/origenes.csv).
#   Sumario diario: https://www.boe.es/datosabiertos/api/boe/sumario/AAAAMMDD
#
# El BOE es la fuente de HECHOS documentados: normas, nombramientos,
# convocatorias… Sirve para contrastar promesas (cumplimiento /
# incumplimiento) y para acreditar hechos como la disolución de las Cortes.
# Cada disposición registrada se archiva en PDF (sha256 en la fuente).
#
# API pública:
#   boe_sumario()             →  data.frame de disposiciones de un día
#   boe_registrar()           →  fuente (documento_oficial) de una disposición
# =============================================================================

#' Disposiciones del BOE de un día
#'
#' @param fecha `Date` o texto `AAAA-MM-DD`.
#' @return data.frame `identificador`, `titulo`, `seccion`, `departamento`,
#'   `url_pdf`, `url_html`, `fecha`.
#' @export
boe_sumario <- function(fecha) {
    f <- format(as.Date(fecha), "%Y%m%d")
    j <- httr2::request(
        sprintf("https://www.boe.es/datosabiertos/api/boe/sumario/%s", f)
    ) |>
        httr2::req_headers(Accept = "application/json") |>
        httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_retry(max_tries = 3) |>
        httr2::req_perform() |>
        httr2::resp_body_json(simplifyVector = FALSE)

    filas <- list()
    recorrer <- function(o, seccion = NA, departamento = NA) {
        if (!is.list(o)) return()
        if (!is.null(o$nombre) && !is.null(o$codigo) &&
            is.null(o$identificador)) {
            if (grepl("^[0-9A-Z]+$", o$codigo) && nchar(o$codigo) <= 3)
                seccion <- o$nombre
            else departamento <- o$nombre
        }
        if (!is.null(o$identificador) && !is.null(o$titulo) &&
            grepl("^BOE-A-", o$identificador)) {
            filas[[length(filas) + 1]] <<- data.frame(
                identificador = o$identificador, titulo = o$titulo,
                seccion = seccion, departamento = departamento,
                url_pdf = o$url_pdf$texto %||% NA_character_,
                url_html = o$url_html %||% NA_character_,
                fecha = format(as.Date(fecha))
            )
        }
        for (v in o) recorrer(v, seccion, departamento)
    }
    recorrer(j$data$sumario)
    if (!length(filas)) return(data.frame())
    unique(do.call(rbind, filas))
}

#' Registrar una disposición del BOE como fuente
#'
#' Descarga y archiva el PDF. Idempotente: si la URL ya es fuente, la devuelve.
#'
#' @param disposicion Una fila de `boe_sumario()`.
#' @param dir Carpeta de archivo (p.ej. `fuentes/BOE`).
#' @return id de la fuente.
#' @export
boe_registrar <- function(con, disposicion, dir) {
    previo <- .como_conector("boe")
    on.exit(.restaurar_usuario(previo), add = TRUE)
    url <- disposicion$url_html
    f <- fuente_por_url(con, url)
    if (!is.na(f)) return(f)

    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    ruta <- file.path(dir, paste0(disposicion$identificador, ".pdf"))
    if (!file.exists(ruta)) .congreso_get(disposicion$url_pdf, ruta)

    alta_fuente(con, "documento_oficial", url,
        descubierto_via = "conector:boe", titulo = disposicion$titulo,
        fecha_publicacion = disposicion$fecha, fecha_captura = .ahora(),
        sha256 = digest::digest(file = ruta, algo = "sha256"),
        ruta_archivo = ruta, origen_id = "boe",
        licencia = "BOE (reutilización libre con cita de la fuente)",
        notas = paste0(
            disposicion$identificador, if (!is.na(disposicion$departamento))
                paste0(" · ", disposicion$departamento)
        )
    )
}
