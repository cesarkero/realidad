# =============================================================================
# Afirmaciones atribuidas (regla:atribucion-v1, 2026-12-01, usuario, paso 1 de
# «Diseño final de AHORA», notas/plan_hoy.md)
# Lo que dice cada persona pública entra en `afirmacion` con `quien_ente_id`
# puesto por una fuente que identifica al orador, nunca por «voz N»:
#   moncloa       turnos de ruedas de prensa (regla:moncloa-hablante-v1)
#   intervencion  Congreso y Senado (`intervencion.hablante_id`, Diario oficial)
#   publicacion   publicaciones de canales propios con ente y comprobado_via
# Las frases salen con las mismas reglas locales que DICEN
# (afirmaciones_detectar(): tipo, cifras, partir); sin API.
# Columnas de la migración propuesta (notas/plan_hechos.md, 2026-12-01):
#   fecha_dicho  día en que se dijo (el contraste lo necesita: la fecha de
#                creación de la fila no sirve)
#   atribucion   cómo se identificó al orador (moncloa, intervencion, canal)
#   equivale_a   afirmación canónica si la misma frase ya estaba
# Moncloa usa origen_tipo «intervencion» con origen_id «tof_…#n» (el prefijo
# lo distingue de las intervenciones de las Cortes) para no rehacer el CHECK.
# =============================================================================

.ATRIBUCION_VERSION <- "atribucion-v1"

# --- Fuentes: cada una devuelve las columnas que espera afirmaciones_detectar()
# más `fecha` y `atribucion`. Solo texto del propio orador. -------------------

.atr_vacio <- function() data.frame(origen_tipo = character(),
    origen_id = character(), fuente_id = character(),
    quien_ente_id = character(), quien_literal = character(),
    t_inicio = numeric(), texto = character(), fecha = character(),
    atribucion = character(), stringsAsFactors = FALSE)

.atr_moncloa <- function(con, desde) {
    m <- moncloa_turnos_atribuidos(con, desde = desde, min_car = 0,
        max_turnos = 1e6)
    if (!nrow(m)) return(.atr_vacio())
    # el texto completo del turno (la regla devuelve solo un extracto)
    tt <- DBI::dbGetQuery(con, "SELECT o.id AS doc, o.url, t.n, t.texto
        FROM transcripcion_oficial_turno t
        JOIN transcripcion_oficial o ON o.id = t.transcripcion_oficial_id
        WHERE o.fecha >= ?", params = list(desde))
    i <- match(paste(m$url, m$n), paste(tt$url, tt$n))
    m <- m[!is.na(i), ]
    tt <- tt[i[!is.na(i)], ]
    data.frame(origen_tipo = "intervencion",
        origen_id = paste0("tof_", sub("^tof_", "", tt$doc), "#", tt$n),
        fuente_id = NA_character_, quien_ente_id = m$ente_id,
        quien_literal = m$hablante, t_inicio = NA_real_, texto = tt$texto,
        fecha = m$fecha, atribucion = paste0("moncloa:", m$como),
        stringsAsFactors = FALSE)
}

.atr_intervencion <- function(con, desde, hasta = "9999-12-31") {
    x <- DBI::dbGetQuery(con, "SELECT id, fuente_id, hablante_id,
            orador_literal, texto, sesion, clave_externa
        FROM intervencion
        WHERE hablante_id IS NOT NULL AND texto IS NOT NULL AND
            sesion >= ? AND sesion <= ?
        ORDER BY sesion, id", params = list(desde, hasta))
    if (!nrow(x)) return(.atr_vacio())
    data.frame(origen_tipo = "intervencion", origen_id = x$id,
        fuente_id = x$fuente_id, quien_ente_id = x$hablante_id,
        quien_literal = x$orador_literal, t_inicio = NA_real_,
        texto = x$texto, fecha = x$sesion,
        atribucion = ifelse(grepl("^senado:", x$clave_externa),
            "intervencion:senado", "intervencion:congreso"),
        stringsAsFactors = FALSE)
}

.atr_publicacion <- function(con, desde) {
    x <- DBI::dbGetQuery(con, "SELECT p.id, p.fuente_id, p.autor_nombre,
            p.texto, substr(p.publicado_en, 1, 10) AS fecha, c.ente_id, p.red
        FROM publicacion p JOIN canal c ON c.id = p.canal_id
        WHERE c.propio = 1 AND c.ente_id IS NOT NULL AND
            c.comprobado_via IS NOT NULL AND p.tipo <> 'republicacion' AND
            p.texto IS NOT NULL AND substr(p.publicado_en, 1, 10) >= ?
        ORDER BY p.publicado_en", params = list(desde))
    if (!nrow(x)) return(.atr_vacio())
    data.frame(origen_tipo = "publicacion", origen_id = x$id,
        fuente_id = x$fuente_id, quien_ente_id = x$ente_id,
        quien_literal = x$autor_nombre, t_inicio = NA_real_, texto = x$texto,
        fecha = x$fecha, atribucion = paste0("canal:", x$red),
        stringsAsFactors = FALSE)
}

#' Textos de una fuente con orador identificado
#' @param fuente `moncloa`, `intervencion` o `publicacion`.
#' @param desde,hasta Fechas AAAA-MM-DD (`hasta` solo en `intervencion`).
#' @export
atribuidas_textos <- function(con, fuente = c("moncloa", "intervencion",
        "publicacion"), desde = "2018-01-01", hasta = "9999-12-31") {
    fuente <- match.arg(fuente)
    switch(fuente, moncloa = .atr_moncloa(con, desde),
        intervencion = .atr_intervencion(con, desde, hasta),
        publicacion = .atr_publicacion(con, desde))
}

#' Pasar textos con orador identificado por las reglas locales de afirmación
#'
#' Por lotes y por la misma ruta que las transcripciones
#' (`afirmaciones_detectar()`: tipo, cifras, partir). Después pone
#' `fecha_dicho` y `atribucion` a lo nuevo. Sin API.
#' @param textos Salida de `atribuidas_textos()`.
#' @param lote Textos por lote (acota memoria y deja respirar a la cola).
#' @return Invisible: número de afirmaciones nuevas.
#' @export
afirmaciones_atribuidas <- function(con, textos, lote = 2000L) {
    if (!nrow(textos)) return(invisible(0L))
    # lo que ya dio afirmaciones no se reanaliza (la frase partida se
    # duplicaría); los textos sin ninguna afirmación sí se repiten
    ya <- DBI::dbGetQuery(con, sprintf("SELECT DISTINCT origen_id FROM
        afirmacion WHERE atribucion IS NOT NULL AND origen_tipo IN (%s)",
        .lista_sql(unique(textos$origen_tipo))))$origen_id
    textos <- textos[!textos$origen_id %in% sub("#f[0-9]+$", "", ya), ,
        drop = FALSE]
    if (!nrow(textos)) return(invisible(0L))
    rf <- afirmacion_reglas()
    n <- 0L
    lotes <- split(seq_len(nrow(textos)),
        ceiling(seq_len(nrow(textos)) / lote))
    for (k in seq_along(lotes)) {
        tx <- textos[lotes[[k]], , drop = FALSE]
        n <- n + afirmaciones_detectar(con, tx[, c("origen_tipo",
            "origen_id", "fuente_id", "quien_ente_id", "quien_literal",
            "t_inicio", "texto")], rf, idioma = "es")
        DBI::dbExecute(con, "CREATE TEMP TABLE IF NOT EXISTS atr_mapa (
            origen_id TEXT PRIMARY KEY, fecha TEXT, atribucion TEXT)")
        DBI::dbExecute(con, "DELETE FROM atr_mapa")
        DBI::dbWriteTable(con, "atr_mapa", data.frame(
            origen_id = tx$origen_id, fecha = tx$fecha,
            atribucion = tx$atribucion), append = TRUE)
        # la frase partida lleva «#f<k>» tras el origen_id: rango, no LIKE
        # (usa el índice único)
        cond <- "afirmacion.origen_id = m.origen_id OR
            (afirmacion.origen_id >= m.origen_id || '#f' AND
            afirmacion.origen_id < m.origen_id || '#g')"
        DBI::dbExecute(con, sprintf("UPDATE afirmacion SET
            fecha_dicho = (SELECT m.fecha FROM atr_mapa m WHERE %s),
            atribucion = (SELECT m.atribucion FROM atr_mapa m WHERE %s)
            WHERE fecha_dicho IS NULL AND origen_tipo IN ('intervencion',
                'publicacion') AND EXISTS (SELECT 1 FROM atr_mapa m
                WHERE %s)", cond, cond, cond))
    }
    # una pregunta (retórica casi siempre) o una frase de menos de 6 palabras
    # no afirma un dato: se aparta, no se borra (regla:atribucion-v1)
    DBI::dbExecute(con, "UPDATE afirmacion SET estado = 'descartada',
            nota_contraste = 'Pregunta o frase de menos de 6 palabras: no
                afirma un dato (regla:atribucion-v1).',
            contrastado_por = 'regla:atribucion-v1'
        WHERE atribucion IS NOT NULL AND estado = 'pendiente' AND
            verificado_por IS NULL AND (literal LIKE '%?' OR
            length(trim(literal)) - length(replace(trim(literal), ' ', ''))
                < 5)")
    invisible(n)
}

# Equivalencias con transcripciones de medios: la misma frase (en minúsculas,
# sin signos ni espacios dobles) ya recogida por voz. `equivale_a` va en la
# fila de medios y apunta a la atribuida, que es la canónica (fuente oficial,
# orador identificado); no se borra ni se copia la atribución a la fila de
# medios. Con `aplicar = FALSE` solo cuenta.
#' @export
afirmaciones_atribuidas_enlazar <- function(con, aplicar = FALSE,
        min_car = 60L) {
    norm <- function(x) trimws(gsub("[^[:alnum:]]+", " ", tolower(x)))
    a <- DBI::dbGetQuery(con, "SELECT id, literal FROM afirmacion
        WHERE atribucion IS NOT NULL")
    m <- DBI::dbGetQuery(con, "SELECT id, literal FROM afirmacion
        WHERE origen_tipo = 'transcripcion' AND equivale_a IS NULL")
    a$k <- norm(a$literal)
    m$k <- norm(m$literal)
    a <- a[nchar(a$k) >= min_car & !duplicated(a$k), ]
    h <- m[m$k %in% a$k, ]
    h$canonica <- a$id[match(h$k, a$k)]
    if (aplicar && nrow(h)) .transaccion(con, for (i in seq_len(nrow(h)))
        DBI::dbExecute(con, "UPDATE afirmacion SET equivale_a = ?
            WHERE id = ? AND verificado_por IS NULL",
            params = list(h$canonica[i], h$id[i])))
    h[, c("id", "canonica")]
}
