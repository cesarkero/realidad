# =============================================================================
# Mini PC autónomo, fase 1: bandeja de entrega y tareas ligeras.
# Todo el código que corre en el mini PC es este (se despliega con rsync, ver
# procesos/90_mantener/minipc/autonomo/LEEME.md). Nada de esto toca la base:
# cada ejecución deja un lote de ficheros con manifiesto y sha256.
# Autoría de lo que salga: minipc:<tarea> o regla:<nombre>-vN.
# =============================================================================

#' Raíz del trabajo autónomo (en el mini PC, `~/autonomo`)
#'
#' @param raiz Directorio con `codigo/` y `bandeja/`. Por defecto la variable
#'   `AUTONOMO_RAIZ` o `~/autonomo`.
#' @return Ruta.
#' @export
minipc_raiz <- function(raiz = Sys.getenv("AUTONOMO_RAIZ", "")) {
    if (nzchar(raiz)) raiz else file.path(path.expand("~"), "autonomo")
}

#' Sello de versión del código desplegado (`VERSION_CODIGO`)
#' @param raiz Ver [minipc_raiz()].
#' @return Texto, o «sin-version».
#' @export
minipc_version_codigo <- function(raiz = minipc_raiz()) {
    f <- file.path(raiz, "codigo", "VERSION_CODIGO")
    if (!file.exists(f)) return("sin-version")
    trimws(readLines(f, 1L, warn = FALSE))
}

#' Abre un lote en la bandeja
#'
#' @param tarea Nombre de la tarea (sin espacios).
#' @param version Versión del proceso, p. ej. «v1».
#' @param raiz Ver [minipc_raiz()].
#' @param sub Subdirectorio de `raiz`: `bandeja` (fase 1) o `caja` (fase 2).
#' @return Lista de lote (`dir`, `tarea`, `version`, `raiz`, `filas`).
#' @export
minipc_bandeja_abrir <- function(tarea, version, raiz = minipc_raiz(),
                                 sub = "bandeja") {
    lote <- paste0(format(Sys.time(), "%Y-%m-%dT%H%M%S"), "_", tarea)
    dir <- file.path(raiz, sub, lote)
    dir.create(dir, recursive = TRUE)
    list(dir = dir, tarea = tarea, version = version, raiz = raiz,
         filas = list())
}

#' Añade un archivo ya escrito en el lote al manifiesto
#'
#' @param lote Resultado de [minipc_bandeja_abrir()].
#' @param archivo Ruta relativa al directorio del lote.
#' @param origen URL de la que sale, o «local» si es un informe propio.
#' @param autoria Por defecto `minipc:<tarea>`; las reglas, `regla:<nombre>-vN`.
#' @return El lote actualizado.
#' @export
minipc_bandeja_anadir <- function(lote, archivo, origen = "local",
                                  autoria = NULL) {
    ruta <- file.path(lote$dir, archivo)
    stopifnot(file.exists(ruta))
    if (is.null(autoria)) autoria <- paste0("minipc:", lote$tarea)
    lote$filas[[length(lote$filas) + 1L]] <- data.frame(
        archivo = archivo,
        sha256 = digest::digest(ruta, algo = "sha256", file = TRUE),
        origen = origen,
        fecha = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
        proceso = paste0(lote$tarea, "-", lote$version),
        codigo = minipc_version_codigo(lote$raiz),
        autoria = autoria
    )
    lote
}

#' Cierra el lote: `manifiesto.tsv`, `SHA256SUMS` y, la última, la marca `LISTO`
#' @param lote Resultado de [minipc_bandeja_anadir()].
#' @return La ruta del lote, invisible.
#' @export
minipc_bandeja_cerrar <- function(lote) {
    m <- do.call(rbind, lote$filas)
    utils::write.table(m, file.path(lote$dir, "manifiesto.tsv"), sep = "\t",
                       quote = FALSE, row.names = FALSE)
    writeLines(paste0(m$sha256, "  ", m$archivo),
               file.path(lote$dir, "SHA256SUMS"))
    writeLines(format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
               file.path(lote$dir, "LISTO"))
    invisible(lote$dir)
}

#' Verifica un lote recogido: sha256 de cada archivo y del manifiesto
#'
#' @param dir Directorio del lote.
#' @return `data.frame` con `archivo`, `esperado`, `real`, `ok`.
#' @export
minipc_bandeja_verificar <- function(dir) {
    m <- utils::read.delim(file.path(dir, "manifiesto.tsv"),
                           stringsAsFactors = FALSE)
    real <- vapply(m$archivo, function(a) {
        r <- file.path(dir, a)
        if (file.exists(r)) digest::digest(r, algo = "sha256", file = TRUE)
        else NA_character_
    }, "")
    data.frame(archivo = m$archivo, esperado = m$sha256, real = unname(real),
               ok = !is.na(real) & real == m$sha256)
}

#' Lee los feeds públicos de los canales con la misma lectura del descubrimiento
#'
#' Para cada canal activo de `modelo/medios/canales.csv` (sin YouTube ni X):
#' comprueba robots.txt con el cliente prudente del proyecto (`.fr_robots_ok`,
#' pausa y registro de peticiones) y lee el feed con `.feed_items()`, la misma
#' función que usa [medios_descubrir()]. Deja en la bandeja un CSV de ítems por
#' canal (columnas de `.feed_items()`), el estado por canal y el registro de
#' peticiones. No escribe en la base. Se para al primer 403/429 o si existe
#' `~/trabajos/PARAR`.
#'
#' @param canales Ruta de `canales.csv`.
#' @param tope Máximo de canales (0 = todos), para pruebas.
#' @param pausa Segundos entre peticiones al mismo servidor.
#' @param raiz Ver [minipc_raiz()].
#' @param sub Dónde deja el lote: `bandeja` (por defecto) o `caja`.
#' @param ya URL que no se guardan (las que la caja ya tiene).
#' @param desde Hora (POSIXct): solo ítems publicados desde entonces; los que
#'   no traen fecha se guardan.
#' @return Ruta del lote (invisible); atributo `bloqueo` si se paró.
#' @export
minipc_feeds_comprobar <- function(
        canales = file.path(minipc_raiz(), "codigo/modelo/medios/canales.csv"),
        tope = 0L, pausa = 3, raiz = minipc_raiz(), sub = "bandeja",
        ya = character(), desde = NULL) {
    x <- utils::read.csv(canales, stringsAsFactors = FALSE)
    x <- x[!x$plataforma %in% c("youtube", "x") & x$estado == "activo" &
               x$feed != "", ]
    if (tope > 0L) x <- utils::head(x, tope)
    lote <- minipc_bandeja_abrir("feeds_comprobar", "v3", raiz, sub)
    dir.create(file.path(lote$dir, "items"))
    dir.create(file.path(lote$dir, "red"))
    cli <- .fr_cliente(paste0(lote$dir, "/red/"), tope = 50, pausa = pausa)
    parar <- file.path(path.expand("~"), "trabajos", "PARAR")
    est <- list()
    bloqueo <- FALSE
    for (i in seq_len(nrow(x))) {
        if (bloqueo || file.exists(parar)) break
        u <- x$feed[i]
        # la misma sustitución que hace .feed_items() para RTVE
        u_rev <- if (grepl("rtve\\.es/api/programas/", u)) sub(
            "\\.json$", ".rss", u) else u
        fila <- data.frame(canal_id = x$id[i], url_feed = u,
                           items = NA_integer_, nuevos = NA_integer_,
                           error = NA_character_)
        rb <- .fr_robots_ok(cli, u_rev)
        if (!rb$ok) {
            fila$error <- paste0("robots: ", rb$perm)
            if (grepl("bloq_(403|429)", rb$perm)) bloqueo <- TRUE
        } else {
            Sys.sleep(pausa)
            it <- tryCatch(.feed_items(u), error = function(e) {
                conditionMessage(e)
            })
            if (is.character(it)) {
                fila$error <- it
                if (grepl("\\b(403|429)\\b", it)) bloqueo <- TRUE
            } else if (is.null(it)) {
                fila$error <- "feed sin elementos"
            } else {
                fila$items <- nrow(it)
                it <- it[!is.na(it$url) & !it$url %in% ya, ]
                if (!is.null(desde)) it <- it[is.na(it$publicado_en) |
                    it$publicado_en >= format(desde, "%Y-%m-%dT%H:%M:%SZ",
                                              tz = "UTC"), ]
                fila$nuevos <- nrow(it)
                if (nrow(it)) {
                    rel <- file.path("items", paste0(x$id[i], ".csv"))
                    utils::write.csv(it, file.path(lote$dir, rel),
                                     row.names = FALSE)
                    lote <- minipc_bandeja_anadir(lote, rel, origen = u)
                }
            }
        }
        est[[i]] <- fila
    }
    utils::write.csv(do.call(rbind, est),
                     file.path(lote$dir, "feeds_estado.csv"), row.names = FALSE)
    lote <- minipc_bandeja_anadir(lote, "feeds_estado.csv",
                                  origen = "modelo/medios/canales.csv")
    lote <- minipc_bandeja_anadir(lote, "red/registro_peticiones.csv")
    dir <- minipc_bandeja_cerrar(lote)
    if (bloqueo) attr(dir, "bloqueo") <- TRUE
    invisible(dir)
}

#' Cuántos ítems de un lote de feeds serían piezas nuevas (solo lectura)
#'
#' Destino de la recogida: cada `items/<canal>.csv` entraría con
#' `.guardar_piezas(con, canal_id, items, claves, reglas, accion = "minipc")`,
#' que ya salta las URL existentes. Aquí solo se cuentan, con la base en modo
#' de solo lectura.
#'
#' @param dir Lote recogido.
#' @param base Ruta de la base SQLite.
#' @return `data.frame` canal, items, nuevos.
#' @export
minipc_items_nuevos <- function(dir, base = "data/realidad.sqlite") {
    con <- db_conectar(base, solo_lectura = TRUE)
    on.exit(DBI::dbDisconnect(con))
    DBI::dbExecute(con, "PRAGMA busy_timeout = 20000")
    fs <- list.files(file.path(dir, "items"), full.names = TRUE)
    do.call(rbind, lapply(fs, function(f) {
        it <- utils::read.csv(f, stringsAsFactors = FALSE)
        u <- unique(it$url[!is.na(it$url)])
        ya <- .minipc_urls_en_base(con, u)
        data.frame(canal = sub("\\.csv$", "", basename(f)), items = nrow(it),
                   nuevos = length(setdiff(u, ya)))
    }))
}

# URL de `u` que ya están en `pieza` (solo lectura; cita bien los apóstrofos).
.minipc_urls_en_base <- function(con, u) {
    ya <- character()
    for (g in split(u, ceiling(seq_along(u) / 500))) {
        ya <- c(ya, DBI::dbGetQuery(con, sprintf(
            "SELECT url FROM pieza WHERE url IN (%s)",
            paste(DBI::dbQuoteString(con, g), collapse = ", ")))$url)
    }
    ya
}

#' Pasa los tests del paquete y deja el informe en la bandeja
#'
#' @param codigo Raíz del código (con `DESCRIPTION` y `tests/`).
#' @param raiz Ver [minipc_raiz()].
#' @return Ruta del lote (invisible).
#' @export
minipc_pruebas_paquete <- function(
        codigo = file.path(minipc_raiz(), "codigo"), raiz = minipc_raiz()) {
    lote <- minipc_bandeja_abrir("pruebas_paquete", "v1", raiz)
    sal <- character()
    res <- NULL
    sal <- utils::capture.output(res <- tryCatch(
        as.data.frame(testthat::test_local(
            codigo, reporter = "summary", stop_on_failure = FALSE)),
        error = function(e) {
            cat("ERROR:", conditionMessage(e), "\n")
            NULL
        }))
    msg <- if (is.null(res)) "no se pudo ejecutar" else sprintf(
        "tests=%d fallos=%d errores=%d omitidos=%d", nrow(res),
        sum(res$failed), sum(res$error), sum(res$skipped))
    writeLines(c(paste("codigo:", minipc_version_codigo(raiz)), msg, "", sal),
               file.path(lote$dir, "informe_tests.txt"))
    lote <- minipc_bandeja_anadir(lote, "informe_tests.txt")
    invisible(minipc_bandeja_cerrar(lote))
}
