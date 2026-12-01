# =============================================================================
# falsedades.R  —  Acervo de falsedades de cada persona
#
# Una falsedad es una afirmación literal de la persona, con su fuente, que
# otras pruebas contradicen. Cada prueba es un documento descargado y
# archivado con su sha256; la frase literal que se guarda TIENE que estar en
# ese documento (si no está, la prueba se rechaza). Nada se apunta de memoria.
# Estado según la prueba más fuerte (notas/plan_titulos.md):
#   reconocida  la persona lo admite (prueba «propia»)
#   probada     un documento institucional lo contradice
#   senalada    al menos dos medios distintos lo publican
#   indicio     solo cambios de biografía o un único medio
#
# API pública:
#   falsedad_alta()    →  la afirmación (literal y fuente)
#   falsedad_prueba()  →  una prueba: descarga, archiva y comprueba el literal
#   falsedades_estado() → recalcula el estado de cada falsedad
# =============================================================================

#' Dar de alta una afirmación contradicha
#'
#' @param afirmacion Texto literal de la persona (p. ej. su biografía oficial).
#' @param fuente URL de la fuente de la afirmación (ya archivada o pública).
#' @export
falsedad_alta <-
    function(con, ente_id, afirmacion, fuente, fecha = NA, tema = "titulo") {
        ya <- DBI::dbGetQuery(
            con,
            paste0(
                "SELECT id FROM falsedad WHERE ente_id = ? AND tema = ? ",
                "AND afirmacion = ?"
            ),
            params = list(ente_id, tema, afirmacion)
        )
        if (nrow(ya)) return(ya$id)
        id <- nuevo_id("fal")
        .insertar(con, "falsedad", c(list(
            id = id, ente_id = ente_id, tema = tema, afirmacion = afirmacion,
            afirmacion_fuente = fuente, afirmacion_fecha = fecha,
            estado = "indicio", actualizado_en = .ahora()
        ), .firma()))
        .historial(
            con, "falsedad", id, "alta",
            list(ente_id = ente_id, afirmacion = afirmacion, fuente = fuente)
        )
        id
    }

# Texto visible de una página HTML (o de un fichero de texto), en una línea
.fal_texto <- function(ruta) {
    raw <- readBin(ruta, "raw", file.info(ruta)$size)
    txt <- tryCatch(
        {
            h <- xml2::read_html(raw)
            xml2::xml_remove(
                xml2::xml_find_all(h, "//script|//style|//noscript")
            )
            xml2::xml_text(h)
        },
        error = function(e) rawToChar(raw)
    )
    gsub("\\s+", " ", gsub("[“”«»\"]", "\"", gsub("[‘’]", "'", txt)))
}

#' Añadir una prueba a una falsedad
#'
#' Descarga `url`, la archiva en `dir` con su sha256 como fuente y guarda la
#' frase `literal` solo si está, tal cual (sin distinguir comillas ni
#' espacios), en el texto del documento. Si no está, no guarda nada y avisa.
#' @param tipo propia, institucional, prensa o biografia.
#' @param quien Quién dice la frase (la persona, la universidad, el medio).
#' @export
falsedad_prueba <-
    function(
      con, falsedad_id, url, literal, tipo, quien = NA, medio = NA, fecha = NA,
      dir = "fuentes/FALSEDADES"
    ) {
        stopifnot(tipo %in% c("propia", "institucional", "prensa", "biografia"))
        dir.create(dir, recursive = TRUE, showWarnings = FALSE)
        ruta <- file.path(
            dir, paste0(digest::digest(url, algo = "md5"), ".html")
        )
        if (!file.exists(ruta)) {
            r <- tryCatch(
                httr2::request(url) |> httr2::req_user_agent(.UA_PROYECTO) |>
                    httr2::req_timeout(60) |> httr2::req_retry(
                        max_tries = 3
                    ) |> httr2::req_perform(),
                error = function(e) NULL
            )
            if (is.null(r)) {
                message("No se pudo descargar: ", url)
                return(invisible(NA_character_))
            }
            writeBin(httr2::resp_body_raw(r), ruta)
        }
        norm <- function(x) tolower(
            gsub("\\s+", " ", gsub("[“”«»\"]", "\"", gsub("[‘’]", "'", x)))
        )
        if (!grepl(norm(literal), norm(.fal_texto(ruta)), fixed = TRUE)) {
            message(
                "RECHAZADA: la frase no está en el documento archivado (", url,
                "): «", literal, "»"
            )
            return(invisible(NA_character_))
        }
        sha <- digest::digest(file = ruta, algo = "sha256")
        fu <- fuente_por_url(con, url)
        if (is.na(fu)) fu <- alta_fuente(con, "texto", url,
            descubierto_via = "falsedades", fecha_publicacion = fecha,
            fecha_captura = .ahora(), sha256 = sha,
            ruta_archivo = normalizePath(ruta),
            notas = paste0(
                "Prueba de falsedad (", tipo, ")",
                if (!is.na(medio)) paste0(" · ", medio)
            )
        )
        id <- nuevo_id("fpr")
        DBI::dbExecute(
            con,
            paste0(
                "INSERT OR IGNORE INTO falsedad_prueba VALUES (?, ?, ?, ",
                "?, ?, ?, ?, ?, ?, ?, ?)"
            ),
            params = list(
                id, falsedad_id, tipo, literal, quien, medio, fecha, url, fu,
                sha, .ahora()
            )
        )
        .historial(
            con, "falsedad_prueba", id, "alta",
            list(
                falsedad_id = falsedad_id, tipo = tipo, url = url, sha256 = sha
            )
        )
        falsedades_estado(con)
        invisible(id)
    }

#' Recalcular el estado de cada falsedad según sus pruebas
#' @export
falsedades_estado <- function(con) {
    f <- DBI::dbGetQuery(con, "SELECT id FROM falsedad")
    for (id in f$id) {
        p <- DBI::dbGetQuery(
            con,
            "SELECT tipo, medio FROM falsedad_prueba WHERE falsedad_id = ?",
            params = list(id)
        )
        e <-
            if (any(p$tipo == "propia"))
                "reconocida" else if (any(p$tipo == "institucional")) "probada"
            else if (length(unique(stats::na.omit(p$medio[p$tipo ==
                "prensa"]))) >=
                2) "senalada" else "indicio"
        DBI::dbExecute(
            con,
            paste0(
                "UPDATE falsedad SET estado = ?, actualizado_en = ? WHERE ",
                "id = ? AND estado <> ?"
            ),
            params = list(e, .ahora(), id, e)
        )
    }
    invisible(
        DBI::dbGetQuery(
            con, "SELECT estado, COUNT(*) n FROM falsedad GROUP BY 1"
        )
    )
}
