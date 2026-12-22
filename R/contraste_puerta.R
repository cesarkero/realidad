# =============================================================================
# contraste_puerta.R  —  Puerta común de los contrastes automáticos
# (2026-12-01, contraste; asistente:claude, sin verificar)
#
# Todo veredicto de una regla pasa por `afirmacion_contrastar()` y, antes de
# escribirse, por `.puerta_contraste()`. Dos filtros públicos, sin LLM:
#
# 1. regla:cita-tercero-v1: si la frase pone la cifra en boca de otros o la cita
#    para criticarla («ustedes dicen que», «según el Gobierno», una cifra entre
#    comillas, una pregunta retórica con cifra, «la inefable cifra»), no se
#    contrasta como propia del orador: queda `no_comprobable` con la nota.
# 2. Separador de miles con espacio («80 000», «6 278 000»): las reglas que no
#    lo leen bien (todas salvo las de `.REGLAS_MILES_OK`) no escriben veredicto;
#    la frase se queda como estaba. Las que sí lo leen llaman a `.norm_miles()`.
#
# Periodo de referencia (regla común, cada regla la aplica con su serie): el
# periodo que cita la frase («desde 2018», «en 2013») y, si no cita ninguno, la
# fecha en que se dijo; nunca un dato posterior a esa fecha. Sin dato de ese
# periodo, no hay veredicto (no se usa el último).
# =============================================================================

.ESP_MILES <- "[    ]"
.RE_MILES <- paste0("(?<![\\d.,])\\d{1,3}(?:", .ESP_MILES,
    "\\d{3})+(?!\\d|[.,]\\d)")

#' «80 000» y «6 278 000» → «80.000» y «6.278.000» (espacio como separador de
#' miles, con espacio normal, duro o fino)
#' @param x vector de textos
#' @return textos con los miles separados por punto
#' @export
.norm_miles <- function(x) {
    m <- gregexpr(.RE_MILES, x, perl = TRUE)
    regmatches(x, m) <- lapply(regmatches(x, m), function(z)
        gsub(.ESP_MILES, ".", z))
    x
}

.tiene_miles_espacio <- function(x) grepl(.RE_MILES, x, perl = TRUE)

# Reglas que ya leen «80 000» (llaman a .norm_miles) y pueden escribir
.REGLAS_MILES_OK <- c(
    "regla:padron-v6", "regla:ine-ecp-extranjeros-v3", "regla:epa-edad-v2",
    "regla:smi-v3", "regla:smi-v4", "regla:afiliacion-v3",
    "regla:comercio-exterior-v1", "regla:epa-temporalidad-v1",
    "regla:otan-defensa-v2", "regla:eurostat-ranking-pib-v2"
)

.CITA_TERCERO <- paste0(
    "(*UCP)(?:",
    # «ustedes dicen», «el Gobierno asegura»…
    "\\b(?:ustedes|usted|vosotros|ellos|ellas|el gobierno|el pp|el psoe|vox|",
    "sumar|el presidente|el ministro|la ministra|el partido popular|la ",
    "oposici[óo]n|los de enfrente)\\s+(?:nos\\s+)?(?:dicen|dice|dijeron|dijo|",
    "dec[íi]an|dec[íi]a|afirman|afirma|aseguran|asegura|sostienen|sostiene|",
    "presumen|presume|alardean|repiten|repite|cuentan|cuenta)\\b",
    # «dicen que», «han dicho que», «decían que»
    "|\\b(?:dicen|dec[íi]an|dijeron|han dicho|ha dicho|afirman|aseguran|",
    "sostienen|presumen|alardean|creen|pretenden)\\s+(?:ustedes\\s+)?que\\b",
    # «según ustedes», «según el Gobierno» (no «según el INE»)
    "|\\bseg[úu]n\\s+(?:ustedes|usted|vosotros|ellos|su\\s|sus\\s|el\\s+",
    "(?:gobierno|pp|psoe|presidente|ministro|partido|se[ñn]or|portavoz)|la\\s+",
    "(?:ministra|portavoz|se[ñn]ora))",
    "|\\b(?:como|lo que)\\s+(?:dicen|dice)\\b|\\bse le dice\\b|",
    "\\bese dato\\b[^.]{0,40}no corresponde",
    # cifra señalada con ironía
    "|\\b(?:inefable|famos[oa]s?|supuest[oa]s?|presunt[oa]s?)\\s+",
    "(?:cifra|dato|",
    "\\d|crecimiento|r[ée]cord|\\p{L}+\\s+(?:del|de)\\s+\\d)",
    ")"
)

# Cifra entre comillas o en una pregunta retórica
.cita_comillas <- function(x) {
    q <- unlist(regmatches(x, gregexpr("[«\"“][^»\"”]{4,}[»\"”]", x,
        perl = TRUE)))
    pr <- unlist(regmatches(x, gregexpr("¿[^?]{4,}\\?", x, perl = TRUE)))
    any(grepl("\\d", c(q, pr)))
}

#' ¿Pone la frase la cifra en boca de otros, o la cita para criticarla?
#' @param literal texto de la afirmación
#' @return `NA` si no, o el patrón que casó
#' @export
cita_tercero <- function(literal) {
    x <- tolower(literal)
    m <- regmatches(x, regexpr(.CITA_TERCERO, x, perl = TRUE))
    if (length(m)) return(m)
    if (.cita_comillas(literal)) return("cifra entre comillas o en pregunta")
    NA_character_
}

# regla:prevision-v1 (2026-12-21): una previsión no se compara con el dato
# publicado. Marcas de previsión o de periodo aún no cerrado cuando se dijo.
.PREVISION <- paste0(
    "(*UCP)\\b(?:previs\\w+|prev[ée]|prevemos|expectativas?|augura\\w*|",
    "se espera|esperamos|",
    "el a[ñn]o que viene|el pr[óo]ximo a[ñn]o|el a[ñn]o pr[óo]ximo|",
    "el mes que viene|el pr[óo]ximo (?:trimestre|ejercicio)|",
    "cerrar[áa]|cerrando el a[ñn]o|cerraremos|terminar[áa] el a[ñn]o)\\b"
)

#' ¿Habla la frase de una previsión o de un periodo futuro? (regla:prevision-v1)
#'
#' Marcas: «prevé», «previsión», «expectativas», «el año que viene», «cerrará»
#' o un año posterior al de emisión («en 2027»). Con ellas, el dato oficial
#' publicado no es comparable: la serie no cubre ese periodo.
#' @param literal texto de la afirmación
#' @param anio_emision año en que se dijo (NA: no se mira el año citado)
#' @return el texto que casó, o `NA`
#' @export
es_prevision <- function(literal, anio_emision = NA) {
    x <- tolower(literal)
    m <- regmatches(x, regexpr(.PREVISION, x, perl = TRUE))
    if (length(m)) return(m)
    if (!is.na(anio_emision)) {
        a <- as.integer(unlist(regmatches(x, gregexpr("\\b20[2-4]\\d\\b", x))))
        if (any(a > as.integer(anio_emision))) return(paste(a[a > anio_emision][1]))
    }
    NA_character_
}

#' Puerta común de los contrastes: ¿se escribe el veredicto tal cual?
#' @return `NULL` (adelante), `list(accion = "saltar")` (no escribir) o
#'   `list(accion = "cita", nota, autor)` (escribir `no_comprobable`)
.puerta_contraste <- function(con, id, estado, autor) {
    if (!grepl("^regla:", autor) ||
            grepl("^regla:(triaje|sin-|cita-)", autor) ||
            !estado %in% c("coincide", "no_coincide", "otra_magnitud"))
        return(NULL)
    lit <- DBI::dbGetQuery(con, "SELECT literal FROM afirmacion WHERE id = ?",
        params = list(id))$literal
    if (!length(lit) || is.na(lit)) return(NULL)
    if (estado == "no_coincide") {
        em <- DBI::dbGetQuery(con, "SELECT substr(COALESCE(p.publicado_en,
                a.fecha_dicho, a.creado_en), 1, 4) AS y FROM afirmacion a
            LEFT JOIN transcripcion tr ON tr.id = substr(a.origen_id, 1,
                instr(a.origen_id, '#') - 1)
            LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id
            WHERE a.id = ?", params = list(id))$y
        pv <- es_prevision(lit, if (length(em)) em[1] else NA)
        if (!is.na(pv))
            return(list(accion = "cita", estado = "otra_magnitud",
                autor = "regla:prevision-v1",
                nota = sprintf(paste0("Previsión o periodo futuro (marca «%s»)",
                    ": la frase habla de lo que se espera, y la serie oficial",
                    " publicada no cubre ese periodo, así que no se compara ",
                    "como dato (no es «no coincide»). Regla prevision-v1, ",
                    "sin verificar por una persona."), substr(pv, 1, 40))))
    }
    p <- cita_tercero(lit)
    if (!is.na(p))
        return(list(accion = "cita", autor = "regla:cita-tercero-v1",
            nota = sprintf(paste0("Cita de terceros o ironía (patrón «%s»): ",
                "la frase atribuye la cifra a otros o la cita para criticarla,",
                " ",
                "así que no se contrasta como afirmación propia del orador. ",
                "Regla cita-tercero-v1, sin verificar por una persona."),
                substr(p, 1, 60))))
    if (.tiene_miles_espacio(lit) && !autor %in% .REGLAS_MILES_OK)
        return(list(accion = "saltar"))
    NULL
}
