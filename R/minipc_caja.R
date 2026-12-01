# =============================================================================
# Mini PC autónomo, fase 2: puerta y caja.
# La puerta decide si el PC de trabajo está «encendido» (publicó hace poco) o
# «apagado» (más de 2 h sin publicar). La caja es la bandeja de solo añadir
# donde el mini PC deja lo nuevo mientras el PC está apagado; el PC la lee al
# volver (por ahora solo en seco). Nada de esto toca la base ni el sitio
# público. Reutiliza las funciones de R/minipc_bandeja.R.
# =============================================================================

#' ¿Está encendido el PC de trabajo? Lee `publicado.txt` (solo lectura)
#'
#' `publicar_minipc.sh` escribe en el sitio la hora UTC de cada subida.
#' «Apagado» es que esa hora tenga más de `umbral_h` horas. Si el archivo
#' falta, no se lee, no se entiende o está en el futuro, devuelve «encendido»
#' (prudente: el mini PC no trabaja).
#'
#' @param ruta Ruta de `publicado.txt` en el sitio del mini PC.
#' @param ahora Hora actual (POSIXct), para poder probarla.
#' @param umbral_h Horas sin publicar a partir de las que se considera apagado.
#' @return `"encendido"` o `"apagado"`, con atributos `publicado` (POSIXct o
#'   NA), `edad_h` y `motivo`.
#' @export
minipc_puerta <- function(
        ruta = "/srv/realidad/sitio/datos/publicado.txt",
        ahora = Sys.time(), umbral_h = 2) {
    res <- function(estado, motivo, pub = as.POSIXct(NA), edad = NA_real_) {
        structure(estado, publicado = pub, edad_h = edad, motivo = motivo)
    }
    txt <- tryCatch(suppressWarnings(readLines(ruta, 1L, warn = FALSE)),
                    error = function(e) character())
    if (!length(txt)) return(res("encendido", "sin publicado.txt"))
    pub <- as.POSIXct(trimws(txt[1]), format = "%Y-%m-%dT%H:%M:%SZ",
                      tz = "UTC")
    if (is.na(pub)) return(res("encendido", "hora ilegible"))
    edad <- as.numeric(difftime(ahora, pub, units = "hours"))
    if (edad < 0) return(res("encendido", "hora futura", pub, edad))
    if (edad > umbral_h) res("apagado", "sin publicar", pub, edad)
    else res("encendido", "publicado hace poco", pub, edad)
}

#' Añade una línea al registro de la caja (`caja/registro.tsv`, solo añadir)
#' @param estado Estado de la puerta o de la tarea.
#' @param detalle Texto corto.
#' @param raiz Ver [minipc_raiz()].
#' @return Invisible.
#' @export
minipc_caja_registrar <- function(estado, detalle, raiz = minipc_raiz()) {
    dir.create(file.path(raiz, "caja"), showWarnings = FALSE, recursive = TRUE)
    cat(format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), estado, detalle, sep = "\t",
        file = file.path(raiz, "caja", "registro.tsv"), append = TRUE)
    cat("\n", file = file.path(raiz, "caja", "registro.tsv"), append = TRUE)
    invisible(NULL)
}

# Tandas de la caja: con marca LISTO (cerradas) o sin ella (incompletas).
.minipc_caja_tandas <- function(raiz, cerradas = TRUE) {
    d <- list.dirs(file.path(raiz, "caja"), recursive = FALSE)
    d <- d[!startsWith(basename(d), ".")]
    d[file.exists(file.path(d, "LISTO")) == cerradas]
}

#' URL que la caja ya tiene (tandas con LISTO)
#' @param raiz Ver [minipc_raiz()].
#' @return Vector de URL.
#' @export
minipc_caja_urls <- function(raiz = minipc_raiz()) {
    fs <- unlist(lapply(.minipc_caja_tandas(raiz), function(d) {
        list.files(file.path(d, "items"), full.names = TRUE)
    }))
    unique(unlist(lapply(fs, function(f) {
        utils::read.csv(f, stringsAsFactors = FALSE)$url
    })))
}

#' Quita las tandas incompletas (sin LISTO) que dejó un corte
#'
#' Seguro porque la tarea corre bajo `flock`: no hay otra escribiendo. Lo que
#' llevaban vuelve a aparecer como nuevo en la ejecución siguiente.
#'
#' @param raiz Ver [minipc_raiz()].
#' @return Nombres de las tandas borradas.
#' @export
minipc_caja_limpiar <- function(raiz = minipc_raiz()) {
    d <- .minipc_caja_tandas(raiz, cerradas = FALSE)
    unlink(d, recursive = TRUE)
    basename(d)
}

#' Feeds nuevos a la caja, si el PC de trabajo está apagado
#'
#' Pasa por [minipc_puerta()]: con el PC encendido sale sin leer nada y lo
#' registra. Con el PC apagado limpia lo incompleto y llama a
#' [minipc_feeds_comprobar()] con `sub = "caja"`, saltando las URL que la caja
#' ya tiene y lo publicado antes de la última publicación (menos 1 h de
#' margen).
#'
#' @param ruta,ahora,umbral_h Ver [minipc_puerta()].
#' @param raiz Ver [minipc_raiz()].
#' @param novedades Destino de [minipc_novedades_escribir()]; `NULL` no lo
#'   escribe.
#' @param ... Resto de argumentos de [minipc_feeds_comprobar()] (`tope`...).
#' @return Ruta de la tanda (invisible), o `NULL` si el PC está encendido.
#' @export
minipc_caja_feeds <- function(
        ruta = "/srv/realidad/sitio/datos/publicado.txt", ahora = Sys.time(),
        umbral_h = 2, raiz = minipc_raiz(),
        novedades = "/srv/realidad/sitio/datos/minipc/novedades.json", ...) {
    p <- minipc_puerta(ruta, ahora, umbral_h)
    if (p == "encendido") {
        minipc_caja_registrar("encendido", paste0(
            attr(p, "motivo"), "; edad_h=", round(attr(p, "edad_h"), 2),
            "; no lee nada"), raiz)
        return(invisible(NULL))
    }
    borradas <- minipc_caja_limpiar(raiz)
    if (length(borradas)) minipc_caja_registrar(
        "recuperada", paste("incompleta borrada:", paste(borradas,
                                                         collapse = ",")), raiz)
    minipc_caja_registrar("apagado", paste0(
        "edad_h=", round(attr(p, "edad_h"), 2), "; empieza"), raiz)
    dir <- minipc_feeds_comprobar(
        raiz = raiz, sub = "caja", ya = minipc_caja_urls(raiz),
        desde = attr(p, "publicado") - 3600, ...)
    minipc_caja_registrar("cerrada", paste0(
        basename(dir), if (isTRUE(attr(dir, "bloqueo"))) "; BLOQUEO"), raiz)
    if (!is.null(novedades)) {
        cn <- list(...)$canales
        if (is.null(cn)) cn <- file.path(
            raiz, "codigo/modelo/medios/canales.csv")
        r <- tryCatch(minipc_novedades_escribir(
            novedades, raiz, ruta, umbral_h = umbral_h, canales = cn),
            error = function(e) paste("error:", conditionMessage(e)))
        minipc_caja_registrar("novedades", if (is.character(r)) r else
            if (is.null(r)) "no escrito" else "escrito", raiz)
    }
    invisible(dir)
}

#' Dominio registrable (dos últimos niveles) del host de una URL
#' @noRd
.minipc_dominio <- function(host) {
    p <- strsplit(tolower(host), ".", fixed = TRUE)[[1]]
    paste(utils::tail(p, 2), collapse = ".")
}

#' ¿Enlace aceptable para publicar? https, sin credenciales ni espacios, con
#' host igual al dominio de los `dominios` o subdominio suyo.
#' @noRd
.minipc_url_ok <- function(url, dominios) {
    ok <- grepl(paste0("^https://[^/?#[:space:][:cntrl:]]+",
                       "([/?#][^[:space:][:cntrl:]]*)?$"), url) &
        nchar(url) <= 2000
    host <- sub("^https://([^/?#]*).*$", "\\1", url)
    ok <- ok & !grepl("@", host, fixed = TRUE)
    host <- sub(":[0-9]+$", "", tolower(host))
    ok & vapply(host, function(h) any(h == dominios |
        endsWith(h, paste0(".", dominios))), logical(1))
}

#' Título limpio: sin controles ni etiquetas, hasta 200 caracteres
#' @noRd
.minipc_titulo_limpio <- function(x) {
    x <- gsub("<[^>]*>", " ", x)
    x <- gsub("[<>]", "", x)
    x <- gsub("[[:cntrl:]]", " ", x)
    x <- trimws(gsub("[[:space:]]+", " ", x))
    substr(x, 1L, 200L)
}

#' Novedades de la caja para AHORA (`datos/minipc/novedades.json`)
#'
#' Con el PC de trabajo apagado, deja en el sitio una lista corta (más nuevo
#' primero) de lo recogido en la caja desde la última publicación, que AHORA
#' enseña como bloque aparte. Valida al escribir: enlace `https` sin
#' credenciales con host del dominio del canal, título sin controles ni
#' etiquetas (200 caracteres), tope de `max_items` y `max_bytes` (recorta los
#' más antiguos). Escritura atómica; justo antes del `rename` vuelve a
#' consultar [minipc_puerta()] y, si el PC está encendido, no escribe.
#'
#' @param destino Ruta del JSON (su carpeta debe existir).
#' @param raiz Ver [minipc_raiz()].
#' @param ruta_pub Ruta de `publicado.txt`.
#' @param ahora,umbral_h Ver [minipc_puerta()]. `ahora` se toma al llamar
#'   (no al empezar la tanda) para que la segunda consulta sea fresca.
#' @param canales Ruta de `canales.csv` (medio y dominio de cada canal).
#' @param max_items,max_bytes Topes.
#' @return Ruta escrita, o `NULL` si no se escribió.
#' @export
minipc_novedades_escribir <- function(
        destino, raiz = minipc_raiz(),
        ruta_pub = "/srv/realidad/sitio/datos/publicado.txt",
        ahora = Sys.time(), umbral_h = 2,
        canales = file.path(raiz, "codigo/modelo/medios/canales.csv"),
        max_items = 60L, max_bytes = 50000L) {
    if (!dir.exists(dirname(destino))) return(NULL)
    cn <- utils::read.csv(canales, stringsAsFactors = FALSE)
    desde <- trimws(readLines(ruta_pub, 1L, warn = FALSE))
    filas <- list()
    for (t in .minipc_caja_tandas(raiz)) {
        for (f in list.files(file.path(t, "items"), full.names = TRUE)) {
            id <- sub("\\.csv$", "", basename(f))
            c1 <- cn[cn$id == id, , drop = FALSE]
            if (nrow(c1) != 1L) next
            hosts <- sub("^https?://([^/?#:]*).*$", "\\1",
                         c(c1$url, c1$feed))
            doms <- unique(vapply(hosts[nzchar(hosts)], .minipc_dominio, ""))
            it <- utils::read.csv(f, colClasses = "character",
                                  encoding = "UTF-8")
            if (!nrow(it)) next
            it$titulo <- .minipc_titulo_limpio(it$titulo)
            it <- it[!is.na(it$url) & !is.na(it$publicado_en) &
                         it$publicado_en >= desde & nzchar(it$titulo) &
                         .minipc_url_ok(it$url, doms), , drop = FALSE]
            if (nrow(it)) filas[[length(filas) + 1L]] <- data.frame(
                titulo = it$titulo, canal = id,
                medio = if (nzchar(c1$ente)) c1$ente else id,
                url = it$url, publicado_en = it$publicado_en)
        }
    }
    x <- if (length(filas)) do.call(rbind, filas) else data.frame(
        titulo = character(), canal = character(), medio = character(),
        url = character(), publicado_en = character())
    x <- x[!duplicated(x$url), , drop = FALSE]
    x <- x[order(x$publicado_en, decreasing = TRUE), , drop = FALSE]
    x <- utils::head(x, max_items)
    json <- function(d) jsonlite::toJSON(list(
        generado = format(ahora, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        desde = desde, items = d), auto_unbox = TRUE, pretty = TRUE,
        dataframe = "rows")
    while (nrow(x) > 0L && nchar(json(x), "bytes") > max_bytes) {
        x <- x[-nrow(x), , drop = FALSE]
    }
    tmp <- tempfile(".novedades-", dirname(destino), ".tmp")
    writeLines(json(x), tmp, useBytes = TRUE)
    if (minipc_puerta(ruta_pub, ahora, umbral_h) != "apagado") {
        unlink(tmp)
        return(NULL)
    }
    if (!file.rename(tmp, destino)) {
        unlink(tmp)
        stop("no se pudo renombrar")
    }
    invisible(destino)
}

#' Importador en seco: qué entraría de la caja y qué se ignoraría
#'
#' Verifica cada tanda (sha256 y manifiesto) y clasifica cada URL de los
#' ítems: `entra` (no está en la base ni en una tanda anterior), `en_base`
#' (`pieza.url` ya la tiene) o `repetida` (ya venía en otra tanda de la caja).
#' La base se abre solo para leer. No escribe nada.
#'
#' @param caja Directorio de la caja recogida (con las tandas dentro).
#' @param base Ruta de la base SQLite.
#' @return `data.frame` con `tanda`, `canal`, `url`, `estado`; atributo
#'   `tandas_mal` con las tandas que no pasan la verificación (se saltan).
#' @export
minipc_caja_importar_seco <- function(caja, base = "data/realidad.sqlite") {
    d <- list.dirs(caja, recursive = FALSE)
    d <- d[file.exists(file.path(d, "LISTO"))]
    d <- d[order(basename(d))]
    mal <- character()
    filas <- list()
    for (t in d) {
        ok <- tryCatch(all(minipc_bandeja_verificar(t)$ok),
                       error = function(e) FALSE)
        if (!ok) {
            mal <- c(mal, basename(t))
            next
        }
        for (f in list.files(file.path(t, "items"), full.names = TRUE)) {
            it <- utils::read.csv(f, stringsAsFactors = FALSE)
            it <- it[!is.na(it$url), , drop = FALSE]
            if (nrow(it)) filas[[length(filas) + 1L]] <- data.frame(
                tanda = basename(t), canal = sub("\\.csv$", "", basename(f)),
                url = it$url)
        }
    }
    x <- if (length(filas)) do.call(rbind, filas) else data.frame(
        tanda = character(), canal = character(), url = character())
    con <- db_conectar(base, solo_lectura = TRUE)
    on.exit(DBI::dbDisconnect(con))
    DBI::dbExecute(con, "PRAGMA busy_timeout = 20000")
    en_base <- .minipc_urls_en_base(con, unique(x$url))
    x$estado <- ifelse(x$url %in% en_base, "en_base",
                       ifelse(duplicated(x$url), "repetida", "entra"))
    attr(x, "tandas_mal") <- mal
    x
}

#' Importar la caja en la base (escritura real, una sola dirección)
#'
#' Cada tanda verificada (sha256 y manifiesto) y aún sin marca `IMPORTADA`
#' entra canal a canal con [.guardar_piezas()] (`accion = "minipc"`), la misma
#' función de la lectura de feeds de siempre: salta las URL que la base ya
#' tiene, así que importar dos veces no duplica nada. Al acabar bien una
#' tanda deja `IMPORTADA` (resumen) en su carpeta local; las que fallan la
#' verificación o traen un canal que la base no conoce se saltan y se dicen.
#' Lo lanza `importar_caja.sh --aplicar` al encender el PC de trabajo, antes
#' de la cola de medios.
#'
#' @param caja Directorio de la caja recogida (con las tandas dentro).
#' @param con Conexión a la base (escritura).
#' @param claves,reglas Como en [medios_descubrir()].
#' @return `data.frame` con `tanda`, `canal`, `items`, `nuevas`, `error`.
#' @export
minipc_caja_importar <- function(
        caja, con, claves = medios_claves(con),
        reglas = utils::read.csv("modelo/medios/tipo_pieza.csv",
                                 colClasses = "character",
                                 encoding = "UTF-8")) {
    d <- list.dirs(caja, recursive = FALSE)
    d <- d[file.exists(file.path(d, "LISTO")) &
           !file.exists(file.path(d, "IMPORTADA"))]
    canales <- DBI::dbGetQuery(con, "SELECT id FROM canal")$id
    res <- list()
    fila <- function(t, c, n, g, e) data.frame(
        tanda = basename(t), canal = c, items = n, nuevas = g, error = e)
    for (t in d[order(basename(d))]) {
        ok <- tryCatch(all(minipc_bandeja_verificar(t)$ok),
                       error = function(e) FALSE)
        if (!ok) {
            res[[length(res) + 1L]] <- fila(t, NA, 0L, 0L, "verificación")
            next
        }
        for (f in list.files(file.path(t, "items"), full.names = TRUE)) {
            c <- sub("\\.csv$", "", basename(f))
            it <- utils::read.csv(f, colClasses = "character",
                                  encoding = "UTF-8")
            it$duracion_s <- suppressWarnings(as.integer(it$duracion_s))
            if (!c %in% canales) {
                res[[length(res) + 1L]] <- fila(t, c, nrow(it), 0L,
                                                "canal desconocido")
                next
            }
            g <- .guardar_piezas(con, c, it, claves, reglas,
                                 accion = "minipc")
            res[[length(res) + 1L]] <- fila(t, c, nrow(it), g$nuevas, NA)
        }
        r <- do.call(rbind, res)
        r <- r[r$tanda == basename(t), , drop = FALSE]
        writeLines(c(format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
                     sprintf("items=%d nuevas=%d", sum(r$items),
                             sum(r$nuevas))), file.path(t, "IMPORTADA"))
    }
    if (length(res)) do.call(rbind, res) else fila(character(), character(),
                                                   integer(), integer(),
                                                   character())
}
