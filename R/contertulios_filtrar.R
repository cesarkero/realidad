# =============================================================================
# contertulios_filtrar.R — Filtro de seguridad para las fotos de Wikidata de
# los contertulios
#
# Lanzador: procesos/30_analizar/contertulios_filtrar.R (lo llama
# procesos/10_recoger/contertulios_fotos.sh).
# =============================================================================

.CF_OK_OFICIO <- c(
    "político", "periodista", "politólogo", "economista",
    "profesor universitario", "historiador", "abogado", "sociólogo",
    "filósofo", "columnista", "periodista de opinión", "comentarista"
)
.CF_ES <- paste0(
    "(*UCP)(?i)español|española|catal[aá]n|catalana|vasc|gallego|gallega|",
    "valenciano|valenciana|navarr|asturian|andaluz|andaluza|canari|balear|",
    "aragon"
)

#' Filtro de seguridad para las fotos de Wikidata de los contertulios
#'
#' Entrada: la salida de `firmas_wikidata()` (coincidencia por nombre en el
#' extracto local de Wikidata) para los contertulios sin foto de la base.
#' Un nombre común puede ser de otra persona, así que se descartan:
#' - descripciones que no sean de España (español, catalán, vasco, gallego
#'   o similares) o sin descripción;
#' - quien solo tiene oficios de espectáculo o artísticos (sin política,
#'   periodismo, academia, economía o derecho);
#' - quien murió antes del último día en que se le ve en antena (rango de
#'   años en la descripción).
#' Se fusiona con el TSV ya existente, que también pasa el filtro. Sigue
#' siendo una coincidencia por nombre: sin verificar.
#' @param nuevo TSV nuevo (de `firmas_wikidata()`)
#' @param json_t `web/datos/tertulias.json`
#' @param existente TSV ya publicado
#' @param salida TSV de salida
#' @return invisible: filas escritas
#' @export
contertulios_filtrar <- function(nuevo, json_t, existente, salida) {
    vin <- jsonlite::fromJSON(json_t, simplifyVector = FALSE)[["vinculos"]]
    hasta <- list()
    for (v in vin) {
        h <- substr(if (is.null(v[["hasta"]])) "" else v[["hasta"]], 1, 4)
        if (grepl("^[0-9]+$", h)) {
            nom <- v[["nombre"]]
            hasta[[nom]] <- max(c(hasta[[nom]], as.integer(h)))
        }
    }
    d <- rbind(.csv_leer(existente, sep = "\t"), .csv_leer(nuevo, sep = "\t"),
               fill = TRUE)
    filas <- list()
    anad <- 0L
    descartes <- 0L
    for (i in seq_len(nrow(d))) {
        r <- d[i, ]
        if (!is.null(filas[[r[["firma"]]]])) next
        ds <- r[["descripcion"]]
        oc <- strsplit(r[["ocupaciones"]], "|", fixed = TRUE)[[1]]
        m <- regmatches(ds, regexec(
            "(*UCP)\\((?:n\\. )?\\d{4}\\s*-\\s*(\\d{4})\\)", ds, perl = TRUE
        ))[[1]]
        h <- if (is.null(hasta[[r[["firma"]]]])) 0L else hasta[[r[["firma"]]]]
        muerto_antes <- length(m) > 0 && as.integer(m[2]) < h
        artista <- grepl("entrenador|humorista|actor|artista", ds,
                         perl = TRUE) && !"político" %in% oc
        if (!grepl(.CF_ES, ds, perl = TRUE) || !any(oc %in% .CF_OK_OFICIO) ||
                muerto_antes || artista) {
            descartes <- descartes + 1L
            message("descartado: ", r[["firma"]], " | ", ds)
            next
        }
        filas[[r[["firma"]]]] <- r
        anad <- anad + 1L
    }
    cab <- c("firma", "qid", "archivo", "ocupaciones", "descripcion",
             "creado_por")
    k <- .orden_c(names(filas))
    df <- as.data.frame(lapply(stats::setNames(cab, cab), function(c) {
        vapply(k, function(x) {
            v <- filas[[x]][[c]]
            if (is.null(v) || is.na(v)) "" else v
        }, "", USE.NAMES = FALSE)
    }), stringsAsFactors = FALSE, check.names = FALSE)
    .csv_escribir(df, salida, sep = "\t", eol = "\n")
    message("añadidos ", anad, " · descartados ", descartes, " · total ",
            length(filas))
    invisible(length(filas))
}
