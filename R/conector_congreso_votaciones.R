# =============================================================================
# conector_congreso_votaciones.R  —  Votaciones nominales del Congreso
#
# Origen: congreso_opendata. https://www.congreso.es/es/opendata/votaciones
#
# La página trae en JavaScript la lista de días con votaciones de cada
# legislatura (diasVotaciones = [AAAAMMDD, …]); la página de cada día enlaza
# un JSON por votación (…/Votacion001/VOT_….json) con el resultado y el voto
# de cada diputado. Los JSON se archivan en fuentes/CONGRESO/votaciones/.
#
# Los días más recientes pueden tener solo imágenes (los datos se publican
# después): se saltan y se recogen en una ejecución posterior.
#
# API pública:
#   congreso_dias_votacion()      →  fechas con votaciones de una legislatura
#   congreso_enlaces_votacion()   →  URLs de los JSON de un día
#   congreso_cargar_votacion()    →  votación + votos (idempotente)
#   votante_alias()               →  variante del nombre en las votaciones
#                                    (sistema congreso_votante) y reasigna votos
# =============================================================================

.congreso_url_votaciones <- function(legislatura, fecha = NULL) {
    u <- paste0(
        "https://www.congreso.es/es/opendata/votaciones?p_p_id=votaciones&p_p_",
        "lifecycle=0",
        "&p_p_state=normal&p_p_mode=view&targetLegislatura=", legislatura)
    if (!is.null(fecha)) u <- paste0(u, "&targetDate=",
        format(as.Date(fecha), "%d/%m/%Y"))
    u
}

#' Días con votaciones de una legislatura
#' @param legislatura En números romanos (p.ej. `"XV"`).
#' @return Vector `Date`.
#' @export
congreso_dias_votacion <- function(legislatura = "XV") {
    html <- .congreso_get(.congreso_url_votaciones(legislatura))
    lista <- regmatches(html,
        regexpr("diasVotaciones = \\[[0-9, \n]*\\]", html))
    if (!length(lista)) stop("No se encuentra la lista de días de votación.")
    as.Date(regmatches(lista, gregexpr("[0-9]{8}", lista))[[1]], "%Y%m%d")
}

#' Enlaces a los JSON de las votaciones de un día
#' @return Vector de URLs (vacío si aún no hay datos publicados).
#' @export
congreso_enlaces_votacion <- function(fecha, legislatura = "XV") {
    html <- .congreso_get(.congreso_url_votaciones(legislatura, fecha))
    rel <- unique(regmatches(html, gregexpr(
        paste0("/webpublica/opendata/votaciones/Leg[0-9]+/Sesion[0-9]+/[0-9]{8",
                "}/Votacion[0-9]+/VOT_[0-9]+\\.json"), html))[[1]])
    if (length(rel)) paste0(.CONGRESO_BASE, rel) else character(0)
}

#' Cargar una votación y sus votos
#'
#' @param url URL del JSON de la votación.
#' @param dir Carpeta de archivo.
#' @return Invisible: id de la votación (nueva o existente).
#' @export
congreso_cargar_votacion <- function(con, url, dir, legislatura = "XV") {
    previo <- .como_conector("congreso_opendata")
    on.exit(.restaurar_usuario(previo), add = TRUE)
    partes <- regmatches(url,
        regexec("Leg([0-9]+)/Sesion([0-9]+)/([0-9]{8})/Votacion([0-9]+)/",
            url))[[1]]
    clave <- paste(partes[2:5], collapse = "|")
    ya <- DBI::dbGetQuery(con,
        "SELECT id FROM votacion WHERE clave_externa = ?",
        params = list(clave))$id
    if (length(ya)) return(invisible(ya))

    destino <- file.path(dir, paste0("L", partes[2]), partes[4])
    dir.create(destino, showWarnings = FALSE, recursive = TRUE)
    ruta <- file.path(destino,
        sprintf("Votacion%s_%s", partes[5], basename(url)))
    if (!file.exists(ruta)) .congreso_get(url, ruta)
    j <- jsonlite::fromJSON(ruta, simplifyVector = TRUE)
    inf <- j$informacion
    tot <- j$totales
    n0 <- function(x) if (is.null(x) || !length(x) ||
        (is.character(x) && !nzchar(x))) NA else x

    .transaccion(con, {
        fuente <- fuente_por_url(con, url)
        if (is.na(fuente))
            fuente <- alta_fuente(con, "documento_oficial", url,
                descubierto_via = "conector:congreso_opendata",
                titulo = sprintf("Votación %s/%s (Leg. %s, %s): %s", inf$sesion,
                    inf$numeroVotacion, legislatura, inf$fecha,
                    substr(n0(inf$titulo) %||% "", 1, 120)),
                fecha_publicacion = format(as.Date(partes[4], "%Y%m%d")),
                fecha_captura = .ahora(),
                sha256 = digest::digest(file = ruta, algo = "sha256"),
                ruta_archivo = ruta,
                origen_id = "congreso_opendata", medio_id = .congreso_ente(con),
                licencia = "Datos abiertos del Congreso")

        id <- nuevo_id("vot")
        .insertar(con, "votacion", c(list(
            id = id, clave_externa = clave, fuente_id = fuente,
            legislatura = legislatura,
            sesion = n0(inf$sesion), numero = n0(inf$numeroVotacion),
            fecha = format(as.Date(partes[4], "%Y%m%d")),
            titulo = n0(inf$titulo),
            texto_expediente = n0(gsub("\\s+", " ", inf$textoExpediente %||%
                "")),
            titulo_subgrupo = n0(inf$tituloSubGrupo),
            texto_subgrupo = n0(inf$textoSubGrupo),
            asentimiento = n0(tot$asentimiento), presentes = n0(tot$presentes),
            a_favor = n0(tot$afavor),
            en_contra = n0(tot$enContra), abstenciones = n0(tot$abstenciones),
            no_votan = n0(tot$noVotan)),
        .firma()))

        v <- j$votaciones
        if (length(v) && nrow(v)) {
            entes <- DBI::dbGetQuery(con,
                paste0("SELECT valor, ente_id FROM ente_identificador
                                           WHERE sistema IN ",
                    "('congreso_diputado', 'congreso_votante')"))
            votos <- data.frame(votacion_id = id, diputado_literal = v$diputado,
                ente_id = entes$ente_id[match(v$diputado, entes$valor)],
                asiento = v$asiento, grupo = v$grupo, voto = v$voto)
            DBI::dbAppendTable(con, "voto",
                votos[!duplicated(votos$diputado_literal), ])
        }
        invisible(id)
    })
}

#' Registrar una variante del nombre de un diputado en las votaciones
#'
#' Las votaciones a veces escriben el nombre distinto que la ficha de
#' diputados (p. ej. con el segundo nombre). Se guarda como identificador
#' `congreso_votante` y se asignan los votos sin ente con ese literal.
#'
#' @param literal Nombre tal como aparece en `voto.diputado_literal`.
#' @param ente_id Diputado al que corresponde.
#' @param motivo Por qué es la misma persona (queda en el historial).
#' @return Número de votos reasignados.
#' @export
votante_alias <- function(con, literal, ente_id, motivo) {
    .transaccion(con, {
        DBI::dbExecute(con,
            "INSERT INTO ente_identificador (ente_id, sistema, valor)
                             VALUES (?, 'congreso_votante', ?)",
            params = list(ente_id, literal))
        n <- DBI::dbExecute(con,
            paste0("UPDATE voto SET ente_id = ? WHERE ente_id IS NULL AND ",
                "diputado_literal = ?"),
            params = list(ente_id, literal))
        .historial(con, "ente", ente_id, "alias_votante",
            list(literal = literal, votos = n, motivo = motivo))
        n
    })
}
