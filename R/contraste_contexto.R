# =============================================================================
# contraste_contexto.R  —  De dónde habla y de cuándo habla una cifra
#
# 2026-12-06 (usuario: «adelante»). Una cifra suelta no se puede contrastar:
# «la cuantía mínima supera los 700 euros» no dice de dónde ni de cuándo, pero
# la frase anterior sí («en Melilla hay un 46 % de perceptores»). Medido el
# 2026-12-05: el 72 % de las afirmaciones pendientes con cifra no nombra
# ningún ámbito y el 77 % no nombra periodo; en el padrón, 762 se descartan
# por «sin territorio».
#
# Aquí se hereda ese contexto, con cuatro reglas que evitan inventar:
#   1. Solo se hereda si en la ventana hay UNA mención y una sola. Dos
#      territorios distintos cerca → no se hereda (no se adivina cuál es).
#   2. Solo se hereda de frases del mismo tema: si la de al lado habla de
#      otra cosa, su territorio no vale.
#   3. A un indicador estatal (PIB, IPC, deuda, SMI…) no se le hereda
#      territorio: «un 12 % del PIB» no es de Granada aunque se acabe de
#      nombrar Granada. Error real de la primera pasada (2026-12-06).
#   4. Lo heredado vale para decir «coincide», nunca para «no coincide»: si
#      el dato no cuadra puede ser que el contexto no fuera ese. Esa
#      asimetría es la que hizo seguro el contraste del IPC (2026-12-05).
#
# Orden de búsqueda, y se para en el primero que da algo:
#   propia → vecina (±2 afirmaciones de la misma transcripción) → pieza
#   (título del programa) → emisión (solo para el periodo).
#
# Lo escribe en `afirmacion_resolucion` (columnas de la migración 078). No
# toca ningún veredicto: los conectores lo leen cuando quieran usarlo.
#
#   contraste_contexto()  →  rellena ámbito y periodo heredados
#   contexto_resumen()    →  cuánto se hereda y de dónde
# =============================================================================

.CTX_VENTANA <- 2L

# Indicadores que solo existen a escala de todo el Estado: por mucho que la
# conversación nombre una provincia, «el 12 % del PIB» o «el IPC» no son de
# Granada. No se les hereda territorio (2026-12-06, tras ver justamente ese
# error al revisar la primera pasada).
.CTX_ESTATALES <- c("PIB y crecimiento", "deuda y déficit",
    "IPC e inflación", "salario mínimo", "pensiones",
    "tipos generales del IVA y de Sociedades", "deuda pública",
    "prima de riesgo", "tipos de interés", "recaudación tributaria",
    "gasto en defensa en % del PIB (países de la OTAN)",
    "Next Generation (fondos europeos)", "carburantes",
    "precio de la electricidad", "prima de riesgo")

# tramo inicial de un origen_id «tra_xxx#23-25» (para ordenar y medir
# cercanía); NA si no tiene esa forma
.ctx_tramo <- function(origen) {
    n <- suppressWarnings(as.integer(sub("^.*#(\\d+).*$", "\\1", origen)))
    n
}

.ctx_transcripcion <- function(origen)
    ifelse(grepl("#", origen), sub("#.*$", "", origen), NA_character_)

#' Heredar ámbito y periodo del contexto
#'
#' @param con Conexión. @param limite Cuántas afirmaciones como mucho.
#' @return data.frame con el recuento por origen.
#' @export
contraste_contexto <- function(con, limite = NULL) {
    d <- DBI::dbGetQuery(con, paste0(
        "SELECT r.afirmacion_id, r.indicador, r.ambito_tipo, r.ambito, ",
        "r.periodo_tipo, ",
        "r.periodo, a.literal, a.origen_id, p.titulo AS pieza_titulo, ",
        "substr(COALESCE(p.publicado_en, a.fecha_dicho, a.creado_en), 1, 4) ",
        "AS anio_emision ",
        "FROM afirmacion_resolucion r ",
        "JOIN afirmacion a ON a.id = r.afirmacion_id ",
        "LEFT JOIN transcripcion tr ON tr.id = substr(a.origen_id, 1, ",
        "instr(a.origen_id, '#') - 1) ",
        "LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id",
        if (is.null(limite)) "" else paste(" LIMIT", limite)))
    if (!nrow(d)) return(invisible(NULL))
    terr <- .res_territorios()
    d$tra <- .ctx_transcripcion(d$origen_id)
    d$tramo <- .ctx_tramo(d$origen_id)
    d <- d[order(d$tra, d$tramo, na.last = TRUE), ]
    # ámbito y periodo que nombra cada frase (ya calculados por
    # contraste_resolver(), pero se recalculan por si cambió el catálogo)
    amb <- lapply(d$literal, .res_ambito, terr = terr)
    d$a_tipo <- vapply(amb, `[[`, "", "tipo")
    d$a_val <- vapply(amb, function(x)
        if (length(x$valor) && !is.na(x$valor[1])) as.character(x$valor[1])
        else NA_character_, "")
    per <- lapply(d$literal, .res_periodo)
    d$p_tipo <- vapply(per, `[[`, "", "tipo")
    d$p_val <- vapply(per, function(x)
        if (length(x$valor) && !is.na(x$valor[1])) as.character(x$valor[1])
        else NA_character_, "")
    # --- vecinas: una sola mención distinta en la ventana, o nada ---
    unico <- function(v) {
        v <- unique(v[!is.na(v)])
        if (length(v) == 1) v else NA_character_
    }
    n <- nrow(d)
    d$amb_h <- NA_character_
    d$amb_o <- NA_character_
    d$per_h <- NA_character_
    d$per_o <- NA_character_
    for (k in seq_len(n)) {
        if (d$a_tipo[k] != "sin") {
            d$amb_h[k] <- d$a_val[k]; d$amb_o[k] <- "propia"
        }
        if (d$p_tipo[k] != "sin") {
            d$per_h[k] <- d$p_val[k]; d$per_o[k] <- "propia"
        }
        if (!is.na(d$amb_o[k]) && !is.na(d$per_o[k])) next
        i <- seq(max(1L, k - .CTX_VENTANA), min(n, k + .CTX_VENTANA))
        i <- i[i != k]
        i <- i[!is.na(d$tra[i]) & !is.na(d$tra[k]) & d$tra[i] == d$tra[k]]
        # un indicador estatal no toma el territorio de la conversación
        estatal <- !is.na(d$indicador[k]) &&
            d$indicador[k] %in% .CTX_ESTATALES
        if (estatal && is.na(d$amb_o[k])) {
            d$amb_h[k] <- "España"; d$amb_o[k] <- "indicador"
        }
        # solo se hereda de vecinas del mismo tema (o sin tema reconocido):
        # si la de al lado habla de otra cosa, su territorio no vale
        mismo <- i[is.na(d$indicador[i]) | is.na(d$indicador[k]) |
            d$indicador[i] == d$indicador[k]]
        # sin tema reconocido no se hereda territorio: no hay serie que
        # consultar y solo añade ruido («las glaciaciones duraron 70
        # millones de años» no es de España). El periodo sí se hereda:
        # es barato y sirve en cuanto se le reconozca el tema.
        if (is.na(d$indicador[k])) mismo_amb <- integer(0) else
            mismo_amb <- mismo
        if (is.na(d$amb_o[k]) && length(mismo_amb)) {
            v <- unico(d$a_val[mismo_amb])
            if (!is.na(v)) { d$amb_h[k] <- v; d$amb_o[k] <- "vecina" }
        }
        if (is.na(d$per_o[k]) && length(mismo)) {
            v <- unico(d$p_val[mismo])
            if (!is.na(v)) { d$per_h[k] <- v; d$per_o[k] <- "vecina" }
        }
    }
    # --- pieza: el título del programa («Melilla, el voto por correo») ---
    falta <- is.na(d$amb_o) & !is.na(d$pieza_titulo) & !is.na(d$indicador) &
        !(d$indicador %in% .CTX_ESTATALES)
    if (any(falta)) {
        tit <- lapply(d$pieza_titulo[falta], .res_ambito, terr = terr)
        v <- vapply(tit, function(x)
            if (x$tipo %in% c("provincia", "autonomia", "estado") &&
                length(x$valor) && !is.na(x$valor[1]))
                as.character(x$valor[1]) else NA_character_, "")
        d$amb_h[falta] <- v
        d$amb_o[falta][!is.na(v)] <- "pieza"
    }
    # --- emisión: el periodo, cuando nadie lo dice, es el año de emisión ---
    falta <- is.na(d$per_o) & !is.na(d$anio_emision)
    d$per_h[falta] <- d$anio_emision[falta]
    d$per_o[falta] <- "emision"
    .transaccion(con, {
        for (k in seq_len(n))
            DBI::dbExecute(con, paste0(
                "UPDATE afirmacion_resolucion SET ambito = ?, ",
                "ambito_origen = ?, periodo = ?, periodo_origen = ? ",
                "WHERE afirmacion_id = ?"),
                params = list(d$amb_h[k], d$amb_o[k], d$per_h[k],
                    d$per_o[k], d$afirmacion_id[k]))
    })
    invisible(contexto_resumen(con))
}

#' Cuánto contexto se hereda y de dónde
#' @export
contexto_resumen <- function(con) {
    list(
        ambito = DBI::dbGetQuery(con, paste0(
            "SELECT COALESCE(ambito_origen, 'sin ámbito') origen, ",
            "COUNT(*) n FROM afirmacion_resolucion GROUP BY origen ",
            "ORDER BY n DESC")),
        periodo = DBI::dbGetQuery(con, paste0(
            "SELECT COALESCE(periodo_origen, 'sin periodo') origen, ",
            "COUNT(*) n FROM afirmacion_resolucion GROUP BY origen ",
            "ORDER BY n DESC")))
}
