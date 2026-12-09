# Piezas que la cola de medios no consigue descargar (2026-12-02, a petición
# del usuario). Sin columna nueva: el contador de fallos vive en
# data/registros/medios/fallos.csv (pieza_id, intentos, ultimo, motivo,
# marcada) y, al llegar a COLA_MAX_FALLOS fallos seguidos, la pieza pasa a
# estado 'descartada' con revisado_por = 'regla:cola-fallidas-v1' (la cola solo
# toma 'capturar'). No se borra nada. Reintento a mano: cola_reintentar().
COLA_MAX_FALLOS <- 3L
COLA_FALLOS_MIN_HORAS <- 1 # dos fallos más juntos cuentan como uno

.cola_fallos_ruta <- function() {
    file.path(DIR_DATA, "registros", "medios", "fallos.csv")
}

.cola_fallos_leer <- function() {
    f <- .cola_fallos_ruta()
    if (!file.exists(f)) {
        return(data.frame(
            pieza_id = character(), intentos = integer(),
            ultimo = character(), motivo = character(),
            marcada = character()
        ))
    }
    utils::read.csv(f, colClasses = "character")
}

.cola_fallos_guardar <- function(x) {
    x$intentos <- as.integer(x$intentos)
    utils::write.csv(x, .cola_fallos_ruta(), row.names = FALSE)
}

#' Anota un fallo de captura; al llegar al tope marca la pieza como no
#' descargable. Devuelve TRUE si la marca.
cola_fallo <- function(con, id, motivo, max_fallos = COLA_MAX_FALLOS) {
    x <- .cola_fallos_leer()
    ahora <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
    k <- match(id, x$pieza_id)
    if (is.na(k)) {
        x <- rbind(x, data.frame(
            pieza_id = id, intentos = 0L, ultimo = "", motivo = "",
            marcada = ""
        ))
        k <- nrow(x)
    }
    h <- if (nzchar(x$ultimo[k])) as.numeric(difftime(
        Sys.time(), as.POSIXct(x$ultimo[k], format = "%Y-%m-%dT%H:%M:%S%z"),
        units = "hours"
    )) else Inf
    if (h >= COLA_FALLOS_MIN_HORAS) {
        x$intentos[k] <- as.integer(x$intentos[k]) + 1L
        x$ultimo[k] <- ahora
    }
    x$motivo[k] <- substr(gsub("[\r\n]+", " ", motivo), 1, 300)
    marcar <- as.integer(x$intentos[k]) >= max_fallos
    if (marcar) {
        x$marcada[k] <- ahora
        DBI::dbExecute(
            con, "UPDATE pieza SET estado = 'descartada',
                  revisado_por = 'regla:cola-fallidas-v1', revisado_en = ?
                  WHERE id = ? AND estado = 'capturar'",
            params = list(ahora, id)
        )
    }
    .cola_fallos_guardar(x)
    marcar
}

#' Borra el contador de una pieza (captura lograda).
cola_exito <- function(id) {
    x <- .cola_fallos_leer()
    if (id %in% x$pieza_id) .cola_fallos_guardar(x[x$pieza_id != id, ])
    invisible(NULL)
}

#' Reintento a mano: devuelve la pieza a la cola y borra su contador.
cola_reintentar <- function(con, id) {
    DBI::dbExecute(
        con, "UPDATE pieza SET estado = 'capturar', revisado_por = NULL,
              revisado_en = NULL WHERE id = ? AND revisado_por =
              'regla:cola-fallidas-v1'", params = list(id)
    )
    cola_exito(id)
}
