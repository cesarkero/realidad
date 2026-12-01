# Congreso «solo a mano»
#
# Si el Congreso bloquea la descarga (respondió 403 a una firma antigua del
# proyecto), no se hace pasar por navegador (CLAUDE.md): los datos abiertos se
# bajan a mano con el navegador y se dejan en fuentes/CONGRESO/manual/
# (instrucciones: procesos/10_recoger/congreso_a_mano.md).
# congreso_manual_cargar() los reconoce por su nombre,
# los mueve a la carpeta de su conjunto (donde los habría guardado la descarga
# automática) y los carga con las mismas funciones de siempre. Lo que no
# reconoce lo deja donde está y lo dice.

# Conjuntos con un único JSON vigente: patrón del nombre → carpeta.
.CONGRESO_MANUAL <- c(
    "^(DiputadosActivos|DiputadosDeBaja)__[0-9]+\\.json$" = "diputados",
    "^IntervencionesCronologicamente__[0-9]+\\.json$" = "intervenciones",
    "^(ProyectosDeLey|ProposicionesDeLey)__[0-9]+\\.json$" = "iniciativas")

# Último JSON guardado de un conjunto (para cuando la página da 403).
.congreso_local <- function(dir, cj) {
    loc <- sort(list.files(dir, paste0("^", cj, "__[0-9]+\\.json$")))
    if (!length(loc)) stop("sin copia guardada de ", cj, ": solo a mano ",
        "(procesos/10_recoger/congreso_a_mano.md)")
    loc[length(loc)]
}

# URL canónica de una votación a partir de su propio JSON (el nombre que da
# el navegador, VOT_<marca>.json, no lleva sesión ni número).
.congreso_url_votacion_local <- function(ruta, legislatura) {
    inf <- jsonlite::fromJSON(ruta, simplifyVector = TRUE)$informacion
    f <- as.Date(inf$fecha, "%d/%m/%Y")
    if (is.null(inf$sesion) || is.null(inf$numeroVotacion) || is.na(f))
        stop("no parece una votación del Congreso: ", basename(ruta))
    sprintf(paste0("%s/webpublica/opendata/votaciones/Leg%d/Sesion%s/%s/",
        "Votacion%03d/%s"), .CONGRESO_BASE,
        as.integer(utils::as.roman(legislatura)), inf$sesion,
        format(f, "%Y%m%d"), as.integer(inf$numeroVotacion),
        sub("^Votacion[0-9]+_", "", basename(ruta)))
}

#' Cargar lo bajado a mano del Congreso
#'
#' Lee `dir/manual/`: JSON de diputados, intervenciones, iniciativas y
#' votaciones (`VOT_*.json`, sueltos o en un .zip), con el nombre que les da
#' la web del Congreso. Mueve cada uno a su carpeta y lo carga. Idempotente.
#' @param dir Carpeta del Congreso en fuentes/.
#' @return Lista con lo cargado por conjunto, invisible.
#' @export
congreso_manual_cargar <- function(con, dir = "fuentes/CONGRESO",
        legislatura = "XV",
        reglas_trayectoria = "modelo/trayectoria/reglas.csv") {
    man <- file.path(dir, "manual")
    dir.create(man, showWarnings = FALSE, recursive = TRUE)
    r <- list()
    # los .zip se abren en una carpeta propia dentro de manual/
    for (z in list.files(man, "\\.zip$", full.names = TRUE)) {
        dz <- file.path(man, sub("\\.zip$", "", basename(z)))
        utils::unzip(z, exdir = dz, junkpaths = TRUE)
        file.rename(z, file.path(dz, basename(z)))
    }
    js <- list.files(man, "\\.json$", full.names = TRUE, recursive = TRUE)
    if (!length(js)) return(invisible(r))
    conocido <- rep(FALSE, length(js))
    for (p in names(.CONGRESO_MANUAL)) {
        sel <- grepl(p, basename(js))
        if (!any(sel)) next
        dd <- file.path(dir, .CONGRESO_MANUAL[[p]])
        dir.create(dd, showWarnings = FALSE, recursive = TRUE)
        file.rename(js[sel], file.path(dd, basename(js[sel])))
        conocido[sel] <- TRUE
        r[[.CONGRESO_MANUAL[[p]]]] <- sum(sel)
    }
    if (!is.null(r$diputados)) {
        d <- congreso_descargar_diputados(file.path(dir, "diputados"))
        congreso_cargar_diputados(con, d)
        congreso_cargar_trayectoria(con, d,
            trayectoria_reglas(reglas_trayectoria))
    }
    if (!is.null(r$intervenciones))
        congreso_cargar_intervenciones(con,
            congreso_descargar_intervenciones(file.path(dir,
                "intervenciones")))
    if (!is.null(r$iniciativas))
        congreso_iniciativas(con, file.path(dir, "iniciativas"))
    # votaciones: se copian donde las dejaría la descarga y se cargan
    vot <- which(!conocido & grepl("VOT_[0-9]+\\.json$", basename(js)))
    r$votaciones <- 0L
    for (i in vot) {
        u <- tryCatch(.congreso_url_votacion_local(js[i], legislatura),
            error = function(e) {
                message("Congreso (manual): ", conditionMessage(e))
                NA_character_
            })
        if (is.na(u)) next
        partes <- regmatches(u, regexec(
            "Leg([0-9]+)/Sesion[0-9]+/([0-9]{8})/Votacion([0-9]+)/", u))[[1]]
        destino <- file.path(dir, "votaciones", paste0("L", partes[2]),
            partes[3])
        dir.create(destino, showWarnings = FALSE, recursive = TRUE)
        file.rename(js[i], file.path(destino,
            sprintf("Votacion%s_%s", partes[4], basename(u))))
        congreso_cargar_votacion(con, u, file.path(dir, "votaciones"),
            legislatura)
        conocido[i] <- TRUE
        r$votaciones <- r$votaciones + 1L
    }
    if (any(!conocido)) message("Congreso (manual): sin reconocer, se ",
        "quedan en manual/: ", paste(basename(js[!conocido]), collapse = ", "))
    message("Congreso (manual): ", paste(names(r), unlist(r),
        collapse = " · "))
    invisible(r)
}
