# =============================================================================
# entes.R  —  Altas idempotentes de entes y vínculos para conectores
#
# Los conectores cargan una y otra vez los mismos datos (cada descarga
# diaria). Estas funciones buscan antes de crear:
#   - un ente se reconoce por su identificador externo (sistema + valor)
#   - un vínculo se reconoce por (ente_a, ente_b, tipo, desde); si cambian
#     `hasta` o `detalle` (p.ej. el diputado causa baja) se actualiza
#
# API pública:
#   ente_por_identificador()  →  id del ente (lo crea si no existe)
#   vincular()                →  id del vínculo (alta, cambio o nada)
#   fuente_por_url()          →  id de la fuente con esa URL (o NA)
#   fusionar_entes()          →  une un ente duplicado en otro
#   entes_duplicados_grafia() →  personas repetidas por tildes o guiones
# =============================================================================

#' Ente por identificador externo, creándolo si no existe
#'
#' @param sistema Nombre del sistema externo (p.ej. `"congreso_diputado"`).
#' @param valor Identificador en ese sistema.
#' @param tipo,nombre,... Datos para `alta_ente()` si hay que crearlo.
#' @return id del ente.
#' @export
ente_por_identificador <- function(con, sistema, valor, tipo, nombre, ...) {
    id <- DBI::dbGetQuery(con,
        paste0("SELECT ente_id FROM ente_identificador WHERE sistema = ? AND ",
            "valor = ?"),
        params = list(sistema, valor))$ente_id
    if (length(id)) return(id)

    id <- alta_ente(con, tipo, nombre, ...)
    DBI::dbExecute(con,
        paste0("INSERT INTO ente_identificador (ente_id, sistema, valor) ",
            "VALUES (?, ?, ?)"),
        params = list(id, sistema, valor))
    id
}

#' Crear o actualizar un vínculo entre entes
#'
#' @param tipo Tipo de vínculo (p.ej. `"diputado"`, `"miembro_grupo"`).
#' @param desde,hasta Fechas ISO (`AAAA-MM-DD`) o `NA`.
#' @param fuente_id Fuente que acredita el vínculo.
#' @return Invisible: id del vínculo.
#' @export
vincular <- function(con, ente_a, ente_b, tipo, desde = NA, hasta = NA,
                     detalle = NA, fuente_id = NA) {
    previo <- DBI::dbGetQuery(con,
        "SELECT id, hasta, detalle FROM ente_vinculo
         WHERE ente_a = ? AND ente_b = ? AND tipo = ?
           AND (desde = ? OR (desde IS NULL AND ? IS NULL))",
        params = list(ente_a, ente_b, tipo, desde, desde))

    if (!nrow(previo))
        return(invisible(.insertar(con, "ente_vinculo", c(list(
            id = nuevo_id("vin"), ente_a = ente_a, ente_b = ente_b, tipo = tipo,
            desde = desde, hasta = hasta, detalle = detalle,
            fuente_id = fuente_id),
        .firma()))))

    igual <- identical(previo$hasta, hasta) ||
        (is.na(previo$hasta) && is.na(hasta))
    igual <- igual &&
        (identical(previo$detalle, detalle) ||
            (is.na(previo$detalle) && is.na(detalle)))
    if (!igual) {
        .transaccion(con, {
            DBI::dbExecute(con,
                paste0("UPDATE ente_vinculo SET hasta = ?, detalle = ?, ",
                    "fuente_id = ? WHERE id = ?"),
                params = list(hasta, detalle, fuente_id, previo$id))
            .historial(con, "ente_vinculo", previo$id, "cambio",
                list(hasta = hasta, detalle = detalle, fuente_id = fuente_id))
        })
    }
    invisible(previo$id)
}

#' Fuente ya registrada con esa URL
#' @return id o `NA`.
#' @export
fuente_por_url <- function(con, url) {
    id <- DBI::dbGetQuery(con, "SELECT id FROM fuente WHERE url_original = ?",
        params = list(url))$id
    if (length(id)) id else NA_character_
}

#' Fusionar un ente duplicado en otro
#'
#' Mueve todas las referencias de `de` a `a` (intervenciones, declaraciones,
#' vínculos, identificadores, fuentes, orígenes, propuestas), borra `de` y
#' deja constancia en el historial. Para duplicados creados por error o
#' identidades confirmadas (p.ej. vía Wikidata).
#'
#' @param de Ente que desaparece.
#' @param a Ente que se conserva.
#' @param motivo Texto para el historial.
#' @export
fusionar_entes <- function(con, de, a, motivo) {
    if (identical(de, a)) stop("de y a son el mismo ente.")
    antes <- DBI::dbGetQuery(con, "SELECT * FROM ente WHERE id = ?",
        params = list(de))
    if (nrow(antes) != 1) stop("No existe el ente ", de)

    # Todas las columnas que apuntan a ente(id), leídas de las claves foráneas:
    # así las tablas nuevas se mueven solas. UPDATE OR IGNORE (SQLite) deja en
    # `de` las filas que chocarían con una única de `a`; esas sobran y se
    # borran. En PostgreSQL habría que borrar antes los duplicados.
    refs <- do.call(rbind, lapply(DBI::dbListTables(con), function(t) {
        fk <- DBI::dbGetQuery(con, sprintf("PRAGMA foreign_key_list(%s)", t))
        fk <- fk[fk$table == "ente", , drop = FALSE]
        if (nrow(fk)) data.frame(tabla = t, columna = fk$from) else NULL
    }))
    movidos <- .transaccion(con, {
        n <- stats::setNames(vapply(seq_len(nrow(refs)), function(k) {
            m <- DBI::dbExecute(con,
                sprintf("UPDATE OR IGNORE %s SET %s = ? WHERE %s = ?",
                    refs$tabla[k], refs$columna[k], refs$columna[k]),
                params = list(a, de))
            DBI::dbExecute(con,
                sprintf("DELETE FROM %s WHERE %s = ?", refs$tabla[k],
                    refs$columna[k]), params = list(de))
            m
        }, 0), paste(refs$tabla, refs$columna, sep = "."))
        # el QID verificado pasa al que se conserva si este no tenía; antes
        # se quita del que desaparece (wikidata_qid es único en ente)
        DBI::dbExecute(con,
            "UPDATE ente SET wikidata_qid = NULL WHERE id = ?",
            params = list(de))
        if (!is.na(antes$wikidata_qid[1]))
            DBI::dbExecute(con,
                paste0("UPDATE ente SET wikidata_qid = COALESCE(wikidata_qid, ",
                    "?) WHERE id = ?"), params = list(antes$wikidata_qid[1], a))
        DBI::dbExecute(con, "DELETE FROM ente WHERE id = ?", params = list(de))
        .historial(con, "ente", de, "fusion",
            list(en = a, motivo = motivo, ente_borrado = as.list(antes[1, ]),
                referencias_movidas = as.list(n[n > 0])))
        n
    })
    invisible(movidos)
}


#' Personas repetidas por grafía (tildes, guiones, mayúsculas)
#'
#' «Alvaro Cuesta Martínez» y «Álvaro Cuesta Martínez» son la misma persona
#' que el Congreso escribió distinto en dos legislaturas. Se agrupan por el
#' nombre sin tildes ni signos; se conserva el que tiene QID verificado, si
#' no el de grafía con más tildes (la correcta) y, a igualdad, el de más
#' vínculos. Por defecto es un ensayo (no fusiona).
#' @export
entes_duplicados_grafia <- function(con, aplicar = FALSE) {
    e <- DBI::dbGetQuery(con, paste0("SELECT e.id, e.nombre, e.wikidata_qid,
                                      (SELECT COUNT(*) FROM ente_vinculo v ",
        "WHERE v.ente_a = e.id) vinculos
                               FROM ente e WHERE e.tipo = 'persona'"))
    e$k <- gsub("\\s+", " ",
        trimws(gsub("[^a-z ]", "",
            gsub("-", " ",
                tolower(iconv(e$nombre, "UTF-8", "ASCII//TRANSLIT"))))))
    d <- e[e$k %in% e$k[duplicated(e$k)], ]
    if (!nrow(d)) { message("Sin duplicados de grafía")
        return(invisible(NULL)) }
    d$tildes <- nchar(gsub("[A-Za-z -]", "", d$nombre))
    g <- lapply(split(d, d$k), function(x) {
        x <- x[order(is.na(x$wikidata_qid), -x$tildes, -x$vinculos), ]
        data.frame(conserva = x$id[1], nombre = x$nombre[1], fusiona = x$id[-1],
            de_nombre = x$nombre[-1])
    })
    g <- do.call(rbind, g)
    # dos QID verificados distintos en el mismo grupo: no se toca (serían
    # personas distintas)
    q <- stats::setNames(e$wikidata_qid, e$id)
    g <- g[is.na(q[g$fusiona]) | is.na(q[g$conserva]) |
        q[g$fusiona] == q[g$conserva], ]
    if (!aplicar) return(g)
    for (i in seq_len(nrow(g))) fusionar_entes(con, g$fusiona[i], g$conserva[i],
        "misma persona con otra grafía (tildes o guiones)")
    message("Fusionadas ", nrow(g), " personas repetidas por grafía")
    invisible(g)
}
