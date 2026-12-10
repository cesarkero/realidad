# resultados.R — Resultados electorales de la vista RESULTADOS (DICEN ·
# campaña). Fuente oficial: Ministerio del Interior; su servidor bloquea al
# robot, así que las cifras oficiales las carga una persona en
# modelo/hechos/resultados_*.csv (ver resultados_LEEME.md). Mientras no estén
# (o no existan sus datos abiertos), se muestra la composición de prensa
# (R/resultados_prensa.R, regla:resultados-prensa-v1); con las oficiales, la
# composición pasa a contraste. Exporta web/datos/resultados.json
# (asistente:claude, sin verificar).

#' Exportar los resultados electorales
#'
#' Lee `modelo/hechos/resultados_cabecera.csv` y `resultados_partidos.csv` y
#' escribe `<dir>/resultados.json`: por convocatoria, participación, % de voto
#' sobre votos válidos, escaños y % de escaños. Hasta la fecha
#' `resultados_actualizar_fin` (modelo/calendario.csv) el estado se fuerza a
#' «provisional» si no es «definitivo».
#' @export
resultados_exportar <- function(dir = "web/datos") {
    num <- function(x) suppressWarnings(as.numeric(x))
    cab <- .mitin_leer("resultados_cabecera.csv")
    par <- .mitin_leer("resultados_partidos.csv")
    el <- .mitin_leer("mitin_elecciones.csv")
    fin <- as.character(.calendario("resultados_actualizar_fin"))
    # composición de prensa y vigilancia del Ministerio: como mucho una vez
    # por hora / cada 3 h, solo hasta la fecha de corte, sin romper la pasada
    if (Sys.Date() <= as.Date(fin)) {
        tryCatch(resultados_prensa_actualizar(), error = function(e)
            message("Resultados (prensa): ", conditionMessage(e)))
        tryCatch(resultados_oficial_vigilar(), error = function(e)
            message("Resultados (vigilancia): ", conditionMessage(e)))
    }
    pr <- tryCatch(resultados_prensa_componer(), error = function(e) {
        message("Resultados (composición): ", conditionMessage(e))
        NULL
    })
    cv <- lapply(seq_len(nrow(cab)), function(i) {
        id <- cab$eleccion[i]
        ps <- par[par$eleccion == id, , drop = FALSE]
        vot <- num(cab$votantes[i]); cen <- num(cab$censo[i])
        nul <- num(cab$nulos[i])
        val <- vot - nul
        et <- ps[order(-num(ps$votos)), , drop = FALSE]
        et$votos <- num(et$votos); et$escanos <- num(et$escanos)
        tot <- num(cab$escanos_total[i])
        list(id = id,
            nombre = el$nombre[el$id == id][1],
            fecha = el$fecha[el$id == id][1],
            fuente = "oficial",
            estado = if (cab$estado[i] == "definitivo") "definitivo" else
                "provisional",
            actualizado = cab$actualizado[i],
            escrutado_pct = num(cab$escrutado_pct[i]),
            fuente_url = cab$fuente_url[i], sha256 = cab$sha256[i],
            nota = cab$nota[i],
            censo = cen, votantes = vot, blancos = num(cab$blancos[i]),
            nulos = nul, validos = val,
            participacion_pct = round(100 * vot / cen, 2),
            escanos_total = tot,
            partidos = lapply(seq_len(nrow(et)), function(j) list(
                partido = et$partido[j], marca = et$marca[j],
                votos = et$votos[j],
                votos_pct = round(100 * et$votos[j] / val, 2),
                escanos = et$escanos[j],
                escanos_pct = round(100 * et$escanos[j] / tot, 2))),
            prensa = if (id == "generales-2026") .resultados_de_prensa(
                pr, el) else NULL)
    })
    ids <- vapply(cv, function(x) x$id, "")
    if (!is.null(pr) && !("generales-2026" %in% ids)) {
        cv <- c(cv, list(.resultados_de_prensa(pr, el, principal = TRUE)))
    }
    # hemiciclo: orden, comparación con 2023 y electos provisionales
    # (R/resultados_hemiciclo.R); solo con la composición de prensa
    cv <- lapply(cv, function(x) {
        if (!identical(x$fuente, "prensa")) return(x)
        h <- tryCatch(.resultados_hemiciclo(x, dir), error = function(e) {
            message("Resultados (hemiciclo): ", conditionMessage(e)); NULL })
        if (is.null(h)) return(x)
        x$partidos <- h$partidos; x$ref23 <- h$ref23; x$personas <- h$personas
        x$senado <- tryCatch(.senado_prensa_bloque(), error = function(e) NULL)
        x
    })
    aviso <- file.path("data/resultados_prensa", "aviso_ministerio.json")
    of <- if (file.exists(aviso)) jsonlite::read_json(aviso) else NULL
    jsonlite::write_json(list(generado = .ahora(), actualizar_hasta = fin,
        convocatorias = cv,
        oficial_disponible = if (isTRUE(of$disponible)) of else NULL,
        regla = "asistente:claude (sin verificar)"),
    file.path(dir, "resultados.json"), auto_unbox = TRUE, null = "null",
    digits = NA, na = "null")
    invisible(length(cv))
}

# Convocatoria de las generales del 29-N a partir de la composición de prensa
# (principal = TRUE: es lo que se muestra; si no, solo contraste de lo oficial)
.resultados_de_prensa <- function(pr, el, principal = FALSE) {
    if (is.null(pr)) return(NULL)
    id <- "generales-2026"
    cb <- pr$cab
    val <- if (!is.null(cb$votantes) && !is.null(cb$nulos))
        cb$votantes - cb$nulos
    tiempos <- vapply(pr$medios, function(m) m$captura %||% "", "")
    r <- list(id = id, nombre = el$nombre[el$id == id][1],
        fecha = el$fecha[el$id == id][1], fuente = "prensa",
        etiqueta = "Composición de prensa · provisional",
        estado = "provisional", actualizado = max(tiempos),
        escrutado_pct = cb$escrutado, censo = cb$censo,
        votantes = cb$votantes, blancos = cb$blancos, nulos = cb$nulos,
        validos = val, escanos_total = cb$escanos_total,
        participacion_pct = if (!is.null(cb$votantes) && !is.null(cb$censo))
            round(100 * cb$votantes / cb$censo, 2),
        minimo_medios = pr$minimo, medios = pr$medios, partidos = pr$partidos,
        circunscripciones = pr$circunscripciones, sin_dato = pr$sin_dato)
    if (principal) r else r[c("medios", "partidos", "circunscripciones",
        "sin_dato", "actualizado", "escrutado_pct")]
}
