# =============================================================================
# programas_europeos.R — Programas de las elecciones europeas
# (notas/plan_programas.md)
#
# Inventario: modelo/programas/inventario_europeo.csv (asistente:claude, sin
# verificar).
# Archivo: fuentes/PROGRAMAS/PE-AAAA/, con sha256; fila en programa_electoral
# con ambito = 'europeo'
# y legislatura «PE-AAAA». Las promesas se trocean con programas_promesas(con,
# ids = ...), las mismas reglas.
# Solo la web del partido (oficial); lo bloqueado (Cloudflare, Incapsula) no se
# sortea: va a fuentes/BUZON/PROGRAMAS_PE/.
# =============================================================================

#' Archivar los programas europeos del inventario (estado «oficial»)
#' @export
programas_archivar_pe <- function(con,
    inventario = "modelo/programas/inventario_europeo.csv",
    dir = "fuentes/PROGRAMAS", pausa = 3) {
    x <- utils::read.csv(inventario, colClasses = "character",
        encoding = "UTF-8")
    x <- x[x$estado == "oficial" & nzchar(x$url_oficial), ]
    ids <- character(0)
    fallos <- character(0)
    for (i in seq_len(nrow(x))) {
        r <- x[i, ]
        ya <- DBI::dbGetQuery(con,
            "SELECT id FROM programa_electoral WHERE url_descarga = ?",
            params = list(r$url_oficial))
        if (nrow(ya)) {
            ids <- c(ids, ya$id)
            next
        }
        d <- file.path(dir, r$legislatura)
        dir.create(d, recursive = TRUE, showWarnings = FALSE)
        ruta <- file.path(d,
            paste0(gsub("[^A-Za-z0-9]+", "_", r$siglas), "_",
                substr(digest::digest(r$url_oficial, algo = "md5"), 1, 10),
                ".pdf"))
        res <- tryCatch(
            {
                httr2::request(r$url_oficial) |>
                    httr2::req_user_agent(.UA_PROYECTO) |>
                    httr2::req_timeout(300) |>
                    httr2::req_retry(max_tries = 3, backoff = function(k) 10 *
                        k) |>
                    httr2::req_perform(path = ruta)
                if (file.size(ruta) < 2000) stop("archivo demasiado pequeño")
                TRUE
            },
            error = function(e) {
                unlink(ruta)
                conditionMessage(e)
            }
        )
        Sys.sleep(pausa)
        if (!isTRUE(res)) {
            fallos <- c(fallos,
                sprintf("%s %s: %s", r$legislatura, r$siglas, res))
            next
        }
        sha <- digest::digest(file = ruta, algo = "sha256")
        fu <- alta_fuente(con, "documento_oficial", r$url_oficial,
            descubierto_via = "programas_electorales",
            titulo = paste0("Programa electoral ", r$siglas, " (europeas ",
                substr(r$fecha_eleccion, 1, 4), ")",
                if (nzchar(r$titulo_documento)) paste0(": ",
                    r$titulo_documento)),
            fecha_captura = .ahora(), sha256 = sha,
            ruta_archivo = normalizePath(ruta),
            notas = paste0("Programa de elecciones europeas; vía oficial. ",
                "Inventario: asistente:claude, sin verificar.")
        )
        id <- nuevo_id("pro")
        .insertar(con, "programa_electoral", list(
            id = id, legislatura = r$legislatura,
            fecha_eleccion = r$fecha_eleccion, partido = r$partido,
            siglas = r$siglas, titulo = r$titulo_documento,
            url_oficial = r$url_oficial, url_descarga = r$url_oficial,
            via = "oficial", fuente_id = fu, notas = r$notas,
            inventariado_por = r$inventariado_por, verificado_por = NA,
            creado_en = .ahora(), ambito = "europeo"
        ))
        ids <- c(ids, id)
    }
    message(sprintf("Programas europeos: %d en la base · %d fallos",
        length(ids), length(fallos)))
    if (length(fallos)) message(paste(" ", fallos, collapse = "\n"))
    invisible(ids)
}
