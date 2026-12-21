# =============================================================================
# promesas_nucleo.R  —  Núcleo verificable de una promesa ambigua
#                       (regla:promesa-nucleo-v1; sin verificar)
#
# Una promesa «no medible» puede tener un núcleo comprobable aunque su
# finalidad sea vaga («crearemos el Consejo Nacional por la Productividad para
# profundizar en el análisis…»): crear un órgano, plan, estrategia, fondo o
# reglamento con nombre. La regla reintenta esas promesas con el emparejador
# del BOE de promesas_desenlace_institucional(), con tres relajaciones:
# «por» cuenta como parte del nombre, una palabra distintiva basta (el BOE ha de
# traer cabeza y palabra juntas tras «se crea/aprueba») y, si no hay
# disposición, la promesa NO cambia (un nombre ambiguo no prueba que no se
# creara). Solo mide el núcleo; la finalidad queda siempre sin medir, y se dice.
# Constitución, reuniones e informes: no están en el BOE; van a la web oficial
# del órgano (no se consulta aquí): se dice «sin comprobar».
# Actividad posterior: otras disposiciones del BOE con el mismo nombre.
# API: promesas_nucleo(con, legislatura, aplicar)
# =============================================================================

#' Núcleo verificable de las promesas «no medibles» de los partidos de Gobierno
#'
#' @param aplicar `FALSE` (por defecto) solo devuelve la propuesta; `TRUE`
#'   actualiza `promesa_desenlace` (cumplida, regla:promesa-nucleo-v1).
#' @export
promesas_nucleo <- function(con, legislatura = "XV", hoy = format(Sys.Date()),
                            aplicar = FALSE, ids = NULL) {
    regla <- "regla:promesa-nucleo-v1"
    if (is.null(ids)) ids <- DBI::dbGetQuery(con, "SELECT d.promesa_id id FROM promesa_desenlace d
        JOIN programa_promesa q ON q.id = d.promesa_id
        JOIN programa_electoral e ON e.id = q.programa_id
        WHERE d.promesa_origen = 'programa' AND d.desenlace = 'no_medible'
            AND d.motivo NOT LIKE '%no formó Gobierno%'
            AND d.motivo NOT LIKE '%no gobern%' AND e.legislatura = ?",
        params = list(legislatura))$id
    r <- promesas_desenlace_institucional(con, hoy, ids = ids)
    if (is.null(r)) return(invisible(NULL))
    r <- r[!is.na(r$ev_id), ]
    if (!nrow(r)) return(invisible(NULL))
    boe <- DBI::dbGetQuery(con, "SELECT identificador, fecha, titulo FROM
        boe_disposicion WHERE fecha >= '2023-01-01'")
    boe$tn <- .pd_norm(boe$titulo)
    r$posterior <- vapply(seq_len(nrow(r)), function(i) {
        o <- sub("^.*«(.*)» en el BOE.*$", "\\1", r$motivo[i])
        d <- .pd_organismo(paste("crear", gsub("(?i)\\bpor\\b", "de", o,
                                               perl = TRUE)),
                           paste0(.PD_HEADS, "|reglamento"))
        k <- if (is.null(d)) integer(0) else which(
            boe$fecha > r$ev_fecha[i] & boe$identificador != r$ev_id[i] &
                grepl(paste0("\\b", .pd_norm(d$cabeza)), boe$tn) &
                vapply(boe$tn, function(z) all(vapply(d$distintivas,
                    function(w) grepl(paste0("\\b", .pd_norm(d$cabeza),
                        "\\b.{0,40}\\b", w), z, perl = TRUE), TRUE)), TRUE))
        if (!length(k)) return("sin otra disposición posterior del BOE")
        paste(sprintf("%s (%s)", boe$identificador[k], boe$fecha[k])[
            seq_len(min(3, length(k)))], collapse = "; ")
    }, "")
    r$motivo <- sprintf(paste0("%s · núcleo comprobado: %s, «%s», %s. Sigue sin",
        " medirse la finalidad de la promesa (qué hace el órgano). ",
        "Constitución, reuniones e informes: sin comprobar en fuente ",
        "primaria (web oficial no consultada). Otras disposiciones del BOE ",
        "con el mismo nombre: %s"), regla,
        sub("^.*?(Real Decreto|Orden|Ley|Resolución|Acuerdo).*$", "\\1",
            r$ev_titulo, perl = TRUE), sub("^.*«(.*)» en el BOE.*$", "\\1",
            r$motivo), paste0("creado/aprobado por ", r$ev_id, " el ",
            r$ev_fecha, " (periodo de gobierno)"), r$posterior)
    if (aplicar) {
        ahora <- .ahora()
        .transaccion(con, for (i in seq_len(nrow(r))) DBI::dbExecute(con,
            "UPDATE promesa_desenlace SET desenlace = 'cumplida', regla = ?,
                motivo = ?, explicacion = ?, evidencia_id = ?,
                evidencia_titulo = ?, evidencia_fecha = ?, evidencia_url = ?,
                creado_por = 'regla:promesa-desenlace-v1', creado_en = ?
             WHERE promesa_origen = 'programa' AND promesa_id = ?",
            params = list(regla, r$motivo[i], paste0("Cumplida (núcleo): ",
                sub("^regla:[^ ]+ · ", "", r$motivo[i]), " [", regla,
                ", sin verificar]"), r$ev_id[i], r$ev_titulo[i],
                r$ev_fecha[i], r$ev_url[i], ahora, r$id[i])))
    }
    invisible(r)
}

#' Promesas de ley «vencidas» cuya iniciativa del propio partido no prosperó
#'
#' Cruza las promesas normativas de partidos de Gobierno en desenlace
#' «vencida» (ninguna ley con ese nombre en el BOE) con las iniciativas del
#' Congreso de esa legislatura presentadas por el Gobierno o por el grupo del
#' partido sobre el mismo objeto. Si la iniciativa acabó caducada, decaída,
#' rechazada o retirada, hay prueba oficial de que no se aprobó:
#' «incumplida» (`regla:promesa-iniciativa-v1`). Si se aprobó, no se toca.
#' @export
promesas_iniciativa <- function(con, legislatura = "XV", aplicar = FALSE,
                                ids = NULL) {
    regla <- "regla:promesa-iniciativa-v1"
    p <- DBI::dbGetQuery(con, "SELECT q.id, q.frase, q.objeto_tipo,
            q.objeto_texto, e.siglas FROM promesa_desenlace d
        JOIN programa_promesa q ON q.id = d.promesa_id
        JOIN programa_electoral e ON e.id = q.programa_id
        WHERE d.promesa_origen = 'programa' AND d.desenlace = 'vencida' AND
            d.tipo = 'normativa' AND e.legislatura = ?",
        params = list(legislatura))
    if (!is.null(ids)) p <- DBI::dbGetQuery(con, "SELECT q.id, q.frase,
            q.objeto_tipo, q.objeto_texto, e.siglas FROM programa_promesa q
        JOIN programa_electoral e ON e.id = q.programa_id")
    if (!is.null(ids)) p <- p[p$id %in% ids, ]
    ini <- DBI::dbGetQuery(con, "SELECT num_expediente, objeto, autor,
        fecha_presentacion, resultado, legislatura FROM iniciativa_legislativa
        WHERE resultado GLOB 'Caducado*' OR resultado GLOB 'Decaído*' OR
            resultado GLOB 'Rechazado*' OR resultado GLOB 'Retirado*'")
    ini$fuente_url <- congreso_iniciativa_url(ini$num_expediente,
        ini$legislatura)  # ficha pública, no el JSON de datos abiertos
    # una prórroga o reforma de otra ley no es la ley prometida
    ini <- ini[!grepl("(?i)pr[oó]rrog|modific|reforma de la|por la que se",
                      ini$objeto, perl = TRUE), ]
    grupo <- c(PSOE = "Socialista", Sumar = "SUMAR", IU = "SUMAR",
        `Compromís-Sumar` = "SUMAR", `Sumar-ECP` = "SUMAR")
    out <- list()
    for (i in seq_len(nrow(p))) {
        if (!p$objeto_tipo[i] %in% c("ley", "presupuestos") ||
            is.na(grupo[p$siglas[i]])) next
        nn <- .nombre_norma(paste(p$objeto_texto[i], p$frase[i]),
                            p$objeto_tipo[i])
        if (is.null(nn) || length(nn$raices) < 2) next
        k <- ini[(ini$autor == "Gobierno" | grepl(grupo[p$siglas[i]],
            ini$autor)) & .contiene_todas(.cabeza_titulo(ini$objeto),
            nn$raices), ]
        if (!nrow(k)) next
        k <- k[order(k$fecha_presentacion), ][1, ]
        out[[length(out) + 1]] <- data.frame(id = p$id[i], siglas = p$siglas[i],
            ev_id = k$num_expediente, ev_titulo = k$objeto,
            ev_fecha = k$fecha_presentacion, ev_url = k$fuente_url,
            motivo = sprintf(paste0("%s · «%s» no está en el BOE durante el ",
                "periodo de gobierno y la iniciativa del Congreso sobre ese ",
                "objeto (%s, de %s, presentada el %s) acabó «%s»: la ley no ",
                "llegó a aprobarse. Porque se compara por palabras del ",
                "título, puede no ser la misma ley prometida"), regla,
                nn$nombre, k$num_expediente, k$autor, k$fecha_presentacion,
                k$resultado), stringsAsFactors = FALSE)
    }
    r <- do.call(rbind, out)
    if (aplicar && !is.null(r)) {
        ahora <- .ahora()
        .transaccion(con, for (i in seq_len(nrow(r))) DBI::dbExecute(con,
            "UPDATE promesa_desenlace SET desenlace = 'incumplida', regla = ?,
                motivo = ?, explicacion = ?, evidencia_id = ?,
                evidencia_titulo = ?, evidencia_fecha = ?, evidencia_url = ?,
                creado_en = ?
             WHERE promesa_origen = 'programa' AND promesa_id = ?",
            params = list(regla, r$motivo[i], paste0("Incumplida: ",
                sub("^regla:[^ ]+ · ", "", r$motivo[i]), " [", regla,
                ", sin verificar]"), r$ev_id[i], substr(r$ev_titulo[i], 1,
                200), r$ev_fecha[i], r$ev_url[i], ahora, r$id[i])))
    }
    invisible(r)
}
