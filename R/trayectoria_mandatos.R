# =============================================================================
# trayectoria_mandatos.R  —  Mandatos de Infoelectoral en la trayectoria
# (regla:infoelectoral-*)
#
# Los electos de Infoelectoral que listas enlaza con una persona viven en
# persona_fuente (creado_por regla:infoelectoral-*). Aquí pasan a la
# trayectoria de las fichas `ent_`, un cargo por legislatura, con la fuente
# (el zip, con su sha256) y su regla.
#
# Qué pasa (acierto medido el 2026-11-24 contra las biografías oficiales):
#  - municipales: enlaces «provincia+familia» y «provincia» (96 % y 97 %);
#  - el resto de tipos (Senado, Cabildos, Parlamento Europeo): solo
#    «provincia+familia», porque «provincia» sola no está medida;
#  - «familia» sola, «posible» y las fichas `cand_`: no pasan.
# El motivo del enlace no está en la base: se lee de los hallazgos_*.csv de
# fuentes/FUENTES/electos/. Sin ese CSV no pasa nada (no se inventa).
# Años: solo mandatos completos (de las elecciones a las siguientes: 2019-2023
# cuenta 2019-2022). El fichero no trae sustituciones ni dimisiones: es el
# mandato de la lista, no lo que la persona ejerció. Un mandato en curso se
# muestra, sin años.
# =============================================================================

.MANDATOS_DIR <- "fuentes/FUENTES/electos"

# motivo del enlace (persona_ref + origen) de los hallazgos_*.csv
.mandatos_motivos <- function(dir = .MANDATOS_DIR) {
    fs <- list.files(dir, pattern = "^hallazgos_(infoelectoral|muni).*\\.csv$",
        full.names = TRUE)
    if (!length(fs)) return(NULL)
    d <- do.call(rbind, lapply(fs, function(f) {
        x <- utils::read.csv(f, colClasses = "character", na.strings = "")
        x[, c("persona_ref", "origen", "motivo")]
    }))
    d[!duplicated(paste(d$persona_ref, d$origen)), ]
}

#' Mandatos de Infoelectoral como filas de trayectoria
#'
#' @param con Conexión DBI (solo lectura).
#' @param ids Identificadores `ent_` de las fichas.
#' @param vin Vínculos oficiales (ente_a, tipo, desde, hasta): un mandato de
#'   Diputado/a o Senador/a de Infoelectoral que ya está ahí no se repite.
#' @return Data frame con las columnas de `v_publico_trayectoria` más `regla`
#'   y `sha256`.
trayectoria_mandatos <- function(con, ids, vin = NULL, dir = .MANDATOS_DIR) {
    vacio <- data.frame(ente_id = character(), orden = integer(),
        texto_literal = character(), anios = character(),
        ambito = character(), regla_orden = integer(),
        fuente_url = character(), regla = character(),
        sha256 = character(), stringsAsFactors = FALSE)
    mot <- .mandatos_motivos(dir)
    if (is.null(mot)) return(vacio)
    f <- DBI::dbGetQuery(con, paste(
        "SELECT persona_ref, url, origen, cargo, institucion, desde, hasta,",
        "sha256, creado_por FROM persona_fuente",
        "WHERE creado_por LIKE 'regla:infoelectoral-%' AND estado = 'regla'",
        "AND persona_ref LIKE 'ent_%'"))
    f <- f[f$persona_ref %in% ids, ]
    motivo <- mot$motivo[match(paste(f$persona_ref, f$origen),
        paste(mot$persona_ref, mot$origen))]
    muni <- grepl("^Concejal", f$cargo)
    f <- f[!is.na(motivo) & (motivo == "provincia+familia" |
        (muni & motivo == "provincia")), ]
    if (!nrow(f)) return(vacio)
    # Congreso y Senado: lo oficial (vínculos) manda; solo pasa lo que no cubre
    if (!is.null(vin) && nrow(f)) {
        tipo <- ifelse(grepl("^Diputado", f$cargo), "diputado",
            ifelse(grepl("^Senador", f$cargo), "senador", NA_character_))
        dup <- vapply(seq_len(nrow(f)), function(i) {
            if (is.na(tipo[i])) return(FALSE)
            o <- vin[vin$ente_a == f$persona_ref[i] & vin$tipo == tipo[i], ]
            if (!nrow(o)) return(FALSE)
            h <- ifelse(is.na(f$hasta[i]), "9999", f$hasta[i])
            any(o$desde < h & ifelse(is.na(o$hasta), "9999", o$hasta) >
                f$desde[i])
        }, logical(1))
        f <- f[!dup, ]
    }
    if (!nrow(f)) return(vacio)
    f <- f[order(f$persona_ref, f$desde), ]
    a <- as.integer(substr(f$desde, 1, 4))
    b <- as.integer(substr(f$hasta, 1, 4))
    completo <- !is.na(b) & b - 1L >= a
    data.frame(ente_id = f$persona_ref, orden = 1000L + seq_len(nrow(f)),
        texto_literal = paste0(f$cargo, " · ", f$institucion),
        anios = ifelse(completo, paste0(a, "-", b - 1L), NA_character_),
        ambito = "publico", regla_orden = NA_integer_,
        fuente_url = f$url, regla = f$creado_por, sha256 = f$sha256,
        stringsAsFactors = FALSE)
}
