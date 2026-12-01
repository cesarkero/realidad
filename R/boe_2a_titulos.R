# =============================================================================
# boe_2a_titulos.R — Títulos de la sección II.A del BOE con nombre
# =============================================================================

#' Títulos de la sección II.A del BOE (nombramientos y ceses) con nombre
#'
#' Para el censo de perfiles mediáticos de METAPOLÍTICA (Activos): los
#' títulos de II.A dan el nombre de la persona nombrada o cesada («…por el
#' que se nombra Director General de… a don X»). Lee los sumarios diarios ya
#' archivados en `fuentes/BOE/sumarios/` (los baja el conector del BOE, con
#' su sha256 en `boe_sumario_dia`); no descarga nada. El cruce con los
#' nombres lo hacen las reglas de `R/activos.R` (regla:perfil-mediatico-v1).
#'
#' Escribe `<salida>/boe_2a.tsv` (identificador, fecha, departamento,
#' epigrafe, titulo, sumario) y `<salida>/boe_2a_manifiesto.json` (sha256 de
#' la salida y número de sumarios leídos).
#' @param entrada carpeta de sumarios (`AAAAMMDD.json`)
#' @param salida carpeta de salida
#' @return número de títulos, invisible
#' @export
boe_2a_titulos <- function(entrada = file.path(.raiz(), "fuentes", "BOE",
                                               "sumarios"),
                           salida = file.path(.raiz(), "fuentes",
                                              "PERFIL_MEDIATICO")) {
    dir.create(salida, showWarnings = FALSE, recursive = TRUE)
    # un objeto suelto o una lista de objetos, siempre como lista
    lista <- function(x) {
        if (is.null(x) || identical(x, FALSE) || length(x) == 0) return(list())
        if (is.null(names(x))) x else list(x)
    }
    txt <- function(x) if (is.null(x)) "" else as.character(x)
    g <- function(x, k) if (is.list(x)) x[[k]] else NULL
    # yyjsonr (Suggests) es unas 5 veces más rápido; si no está, jsonlite
    yy <- requireNamespace("yyjsonr", quietly = TRUE)
    op <- if (yy) yyjsonr::opts_read_json(
        arr_of_objs_to_df = FALSE, obj_of_arrs_to_df = FALSE,
        length1_array_asis = TRUE
    )
    archivos <- .orden_c(list.files(entrada, pattern = "\\.json$"))
    n_sum <- 0L
    filas <- vector("list", length(archivos))
    for (k in seq_along(archivos)) {
        f <- archivos[k]
        d <- tryCatch(
            if (yy) {
                yyjsonr::read_json_file(file.path(entrada, f), opts = op)
            } else {
                jsonlite::read_json(file.path(entrada, f))
            },
            error = function(e) NULL
        )
        if (is.null(d)) next
        n_sum <- n_sum + 1L
        fecha <- sprintf("%s-%s-%s", substr(f, 1, 4), substr(f, 5, 6),
                         substr(f, 7, 8))
        datos <- g(d, "data")
        if (!is.list(datos) || !length(datos)) datos <- list()
        out <- list()
        for (diario in lista(g(g(datos, "sumario"), "diario"))) {
            for (sec in lista(g(diario, "seccion"))) {
                if (!identical(g(sec, "codigo"), "2A")) next
                for (dep in lista(g(sec, "departamento"))) {
                    dn <- gsub("\t", " ", txt(g(dep, "nombre")), fixed = TRUE)
                    for (ep in lista(g(dep, "epigrafe"))) {
                        en <- gsub("\t", " ", txt(g(ep, "nombre")),
                                   fixed = TRUE)
                        for (it in lista(g(ep, "item"))) {
                            t <- gsub("[\t\n]", " ", txt(g(it, "titulo")))
                            if (!grepl(" don | doña |Don |Doña ", t)) next
                            out[[length(out) + 1L]] <- c(
                                txt(g(it, "identificador")), fecha, dn, en, t, f
                            )
                        }
                    }
                }
            }
        }
        filas[[k]] <- vapply(out, paste, "", collapse = "\t")
    }
    filas <- unlist(filas)
    ruta <- file.path(salida, "boe_2a.tsv")
    .escribir_lineas(c(paste("identificador", "fecha", "departamento",
                             "epigrafe", "titulo", "sumario", sep = "\t"),
                       filas), ruta)
    h <- digest::digest(file = ruta, algo = "sha256")
    # mismo texto que el json.dump(indent=2) de antes
    cat(sprintf(paste0(
        "{\n  \"regla\": \"regla:perfil-mediatico-v1\",\n",
        "  \"sumarios\": %d,\n  \"titulos\": %d,\n",
        "  \"sha256\": {\n    \"boe_2a.tsv\": \"%s\"\n  }\n}"
    ), n_sum, length(filas), h),
    file = file.path(salida, "boe_2a_manifiesto.json"))
    message(sprintf("%d sumarios, %d títulos de II.A con nombre", n_sum,
                    length(filas)))
    invisible(length(filas))
}
