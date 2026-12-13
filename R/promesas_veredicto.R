# =============================================================================
# promesas_veredicto.R - veredicto de una promesa a partir de pruebas
# (regla:promesa-veredicto-v1; asistente:claude, sin verificar)
#
# El modelo (o el recuperador local) solo propone las pruebas y sus atributos;
# el veredicto lo pone esta regla escrita, determinista y pública
# (modelo/promesas/veredicto_reglas.csv). Definición según el CPPG (Royed):
# cumplida = acto del periodo que hace lo prometido en lo esencial; parcial =
# acto que cubre una parte explícita (no tema afín); incumplida = sin acto
# tras buscar en BOE, CM y Congreso, o iniciativa caducada / norma derogada;
# no comprobable = verbo de esfuerzo sin hito. Un acto anterior al periodo no
# cuenta a favor ni en contra. Una iniciativa en trámite no pasa de parcial.
#
# pruebas: data.frame con id, src (BOE|CM|CONGRESO), fecha (ISO), texto,
# estado y cobertura (total|parte|afin|ninguna; NA = sin valorar). Sin API.
# =============================================================================

.PV_FRUSTRADA <- paste0("(?i)(caducad|retirad|rechazad|decaíd|derogad|",
    "no\\s+convalidad|anulad)")

#' Clase de una prueba frente al periodo de Gobierno
#' @return firme | en_tramite | frustrada | previa | posterior
#' @export
promesa_prueba_clase <- function(src, fecha, texto, estado = "",
        inicio = "2023-11-17", fin = "2026-10-06") {
    if (grepl(.PV_FRUSTRADA, estado, perl = TRUE)) return("frustrada")
    if (fecha < inicio) return("previa")
    if (fecha > fin) return("posterior")
    ley <- grepl("(?i)^\\W*(anteproyecto|proyecto|proposici[oó]n)\\s+de\\s+ley",
        sub("^.*?:\\s*", "", texto), perl = TRUE) ||
        grepl("(?i)^\\W*(anteproyecto|proyecto|proposici[oó]n)\\s+de\\s+ley",
            texto, perl = TRUE)
    if (ley && src != "BOE") return("en_tramite")
    "firme"
}

.pv_vago <- function(frase, dir) {
    v <- utils::read.csv(file.path(dir, "veredicto_vago.csv"),
        stringsAsFactors = FALSE)
    for (i in seq_len(nrow(v)))
        if (grepl(v$patron[i], frase, perl = TRUE)) return(v$motivo[i])
    NA_character_
}

.pv_texto <- function(plantilla, ...) {
    a <- list(...)
    for (k in names(a)) plantilla <- gsub(paste0("{", k, "}"), a[[k]],
        plantilla, fixed = TRUE)
    plantilla
}

#' Veredicto de una promesa (regla:promesa-veredicto-v1)
#'
#' @param frase texto de la promesa
#' @param pruebas data.frame (ver cabecera) o NULL
#' @param comprobable lógico; si es NULL se decide con veredicto_vago.csv y
#'   `promesa_medible()`. Un modelo puede fijarlo si lo propone.
#' @return lista: veredicto (cumplida|parcial|incumplida|no_comprobable),
#'   motivo, prueba (id o ""), porque, confianza.
#' @export
promesa_veredicto <- function(frase, pruebas = NULL, comprobable = NULL,
        dir = "modelo/promesas", inicio = "2023-11-17", fin = "2026-10-06") {
    rg <- utils::read.csv(file.path(dir, "veredicto_reglas.csv"),
        stringsAsFactors = FALSE)
    por <- stats::setNames(rg$porque, rg$regla)
    sal <- function(v, m, regla, p = NULL, conf = "media", ...) {
        list(veredicto = v, motivo = m, regla = regla,
            prueba = if (is.null(p)) "" else p$id,
            porque = .pv_texto(por[[regla]],
                prueba = if (is.null(p)) "" else p$id,
                texto = if (is.null(p)) "" else p$texto,
                fecha = if (is.null(p)) "" else p$fecha,
                estado = if (is.null(p)) "" else p$estado, ...),
            confianza = conf)
    }
    mv <- if (isFALSE(comprobable)) "decidido por el proponente" else
        if (isTRUE(comprobable)) NA_character_ else .pv_vago(frase, dir)
    if (!is.na(mv)) return(sal("no_comprobable", "vago", "vago",
        motivo_vago = mv, conf = "media"))
    p <- pruebas
    if (is.null(p) || !nrow(p)) p <- data.frame(id = character(),
        src = character(), fecha = character(), texto = character(),
        estado = character(), cobertura = character())
    p$clase <- mapply(promesa_prueba_clase, p$src, p$fecha, p$texto,
        p$estado, MoreArgs = list(inicio = inicio, fin = fin))
    cu <- p$cobertura %in% c("total", "parte")
    # `paso` toma la primera prueba de la clase y cobertura pedidas
    paso <- function(cl, cob) {
        k <- which(p$clase %in% cl & p$cobertura %in% cob)
        if (length(k)) p[k[1], ] else NULL
    }
    x <- paso("firme", "total")
    if (!is.null(x)) return(sal("cumplida", "acto_firme", "cumplida", x,
        "alta"))
    x <- paso("firme", "parte")
    if (!is.null(x)) return(sal("parcial", "parte_explicita",
        "parcial_firme", x))
    x <- paso("frustrada", c("total", "parte"))
    if (!is.null(x)) return(sal("incumplida", "frustrada",
        "incumplida_frustrada", x, "alta"))
    x <- paso("en_tramite", c("total", "parte"))
    if (!is.null(x)) return(sal("parcial", "en_tramite", "parcial_tramite",
        x))
    x <- paso("previa", c("total", "parte"))
    if (!is.null(x)) return(sal("incumplida", "ausencia_previa",
        "previa", x))
    # sin cobertura valorada no se puede afirmar ausencia: falta el atributo
    if (any(is.na(p$cobertura) & p$clase %in% c("firme", "en_tramite")))
        return(list(veredicto = NA_character_, motivo = "falta_cobertura",
            regla = "", prueba = "", confianza = "",
            porque = "hay candidatas del periodo sin valorar su cobertura"))
    sal("incumplida", "ausencia", "ausencia")
}

#' Estado de una norma del BOE: «derogada», «vigente» o «» si no se sabe
#'
#' Lee `<dir>/<id>_metadatos.json` (API legislacion-consolidada archivada por
#' procesos/10_recoger/boe_metadatos_candidatas.R). Solo las normas
#' consolidadas tienen metadatos: sin fichero no se afirma nada.
#' @export
promesa_estado_boe <- function(id, dir = "fuentes/BOE/metadatos") {
    f <- file.path(dir, paste0(id, "_metadatos.json"))
    if (!file.exists(f)) return("")
    d <- jsonlite::read_json(f)$data[[1]]
    if (identical(d$estatus_derogacion, "S")) "derogada" else "vigente"
}
