# =============================================================================
# conector_wikidata.R  —  Emparejamiento de personas con Wikidata
#
# Origen: wikidata (modelo/origenes/origenes.csv).
#
# Wikidata da un identificador común (QID) para cruzar con otras fuentes y
# desambiguar homónimos. El emparejamiento es automático, así que NO se
# aplica directamente: se guarda en identificador_propuesta y solo pasa a
# ente.wikidata_qid cuando una persona lo verifica.
#
# Método para diputados (cargo Q18171345, "miembro del Congreso de los
# Diputados", con calificador de legislatura P2937):
#   - candidato = misma etiqueta o alias en español (normalizados)
#   - puntuación = 0.5 por el nombre + 0.5 × fracción de legislaturas de la
#     persona en la base que también constan en Wikidata
#   - si un mismo nombre tiene varios QID, se proponen todos (con su puntuación)
#
# API pública:
#   wikidata_diputados()             →  personas con el cargo en Wikidata
# (extracto del volcado)
#   wikidata_proponer_diputados()    →  propuestas en identificador_propuesta
#   verificar_identificador()        →  aplica una propuesta
#   descartar_identificador()
# =============================================================================

.WD_CARGO_DIPUTADO <- "Q18171345"

# QIDs de legislatura (P2937) → etiqueta usada en la base. Algunas
# legislaturas tienen dos elementos en Wikidata ("de España" y "del Congreso").
.WD_LEGISLATURAS <- c(
    Q2468674 = "Constituyente", Q2136698 = "I", Q2785872 = "II",
    Q958373 = "III", Q3270360 = "IV", Q2542134 = "V", Q2219850 = "VI",
    Q2185077 = "VII", Q2228075 = "VIII",
    Q3248397 = "IX", Q2498034 = "X", Q21857364 = "XI", Q24025404 = "XII",
    Q61782411 = "XIII", Q77345372 = "XIII", Q68472211 = "XIV",
    Q77871368 = "XIV", Q118800859 = "XV", Q121224917 = "XV"
)

#' Personas con el cargo de diputado en Wikidata
#'
#' @return data.frame `qid`, `etiqueta`, `alias` (separados por `|`),
#'   `legislaturas` (separadas por `|`).
#' @export
wikidata_diputados <- function() {
    # Desde el extracto del volcado (wikidata_extracto.R): el SPARQL está
    # prohibido a programas por el robots.txt de Wikidata
    l <- .wd_jq("personas.jsonl.gz", sprintf(
        paste(
            paste0('select(.etiquetas.es != null) | [(.declaraciones.P39 // ',
                    '[])[] | select(.v == "%s")] as $c'),
            '| select($c | length > 0)',
            paste0('| [.id, .etiquetas.es, (.alias | join("|")), ([$c[] | ',
                    '(.q.P2937 // [])[]] | unique | join("|"))] | @tsv')
        ),
        .WD_CARGO_DIPUTADO
    ))
    b <- utils::read.delim(
        text = l, header = FALSE, sep = "\t", quote = "",
        colClasses = "character",
        col.names = c("qid", "etiqueta", "alias", "legs"),
        na.strings = character(0)
    )
    legs <- vapply(
        strsplit(b$legs, "|", fixed = TRUE), function(q)
            paste(unique(stats::na.omit(.WD_LEGISLATURAS[q])), collapse = "|"),
        character(1)
    )
    data.frame(
        qid = b$qid, etiqueta = b$etiqueta, alias = b$alias, legislaturas = legs
    )
}

#' Proponer QIDs de Wikidata para las personas diputadas de la base
#'
#' @param wd Salida de `wikidata_diputados()`.
#' @return Invisible: número de propuestas nuevas.
#' @export
wikidata_proponer_diputados <- function(con, wd = wikidata_diputados()) {
    previo <- .como_conector("wikidata")
    on.exit(.restaurar_usuario(previo), add = TRUE)

    # Índice nombre normalizado → filas de wd (etiqueta y alias)
    nombres <- strsplit(
        paste(wd$etiqueta, wd$alias, sep = "|"), "|", fixed = TRUE
    )
    idx <- data.frame(
        clave = .clave_apellidos(unlist(nombres)),
        fila = rep(seq_len(nrow(wd)), lengths(nombres))
    )
    idx <- unique(idx[nzchar(idx$clave), ])

    personas <- DBI::dbGetQuery(con, "
        SELECT e.id, e.nombre, GROUP_CONCAT(DISTINCT v.detalle) AS detalles
        FROM ente e
        JOIN ente_identificador i ON i.ente_id = e.id AND i.sistema =
            'congreso_diputado'
        JOIN ente_vinculo v ON v.ente_a = e.id AND v.tipo = 'diputado'
        WHERE e.wikidata_qid IS NULL
        GROUP BY e.id, e.nombre")
    legs_persona <- lapply(
        regmatches(
            personas$detalles, gregexpr("Leg\\. [A-Za-z]+", personas$detalles)
        ),
        function(x) unique(sub("Leg\\. ", "", x))
    )

    nuevas <- 0L
    .transaccion(con, for (k in seq_len(nrow(personas))) {
        filas <- unique(
            idx$fila[idx$clave == .clave_apellidos(personas$nombre[k])]
        )
        for (f in filas) {
            legs_wd <- strsplit(wd$legislaturas[f], "|", fixed = TRUE)[[1]]
            comunes <- intersect(legs_persona[[k]], legs_wd)
            punt <- 0.5 + 0.5 * length(
                comunes
            ) / max(1, length(legs_persona[[k]]))
            existe <- DBI::dbGetQuery(
                con, "SELECT 1
                    FROM identificador_propuesta
                    WHERE ente_id = ? AND sistema = 'wikidata' AND valor = ?",
                params = list(personas$id[k], wd$qid[f])
            )
            if (nrow(existe)) next
            .insertar(con, "identificador_propuesta", c(list(
                id = nuevo_id("idp"), ente_id = personas$id[k],
                sistema = "wikidata", valor = wd$qid[f],
                metodo = "nombre_exacto+legislaturas",
                puntuacion = round(punt, 3),
                detalle = sprintf(
                    paste0(
                        "Wikidata: %s · leg. en base: %s · leg. en ",
                        "Wikidata: %s · comunes: %s%s"
                    ),
                    wd$etiqueta[f], paste(legs_persona[[k]], collapse = ","),
                    paste(legs_wd, collapse = ","),
                    paste(comunes, collapse = ","), if (length(filas) > 1)
                        sprintf(
                            " · AMBIGUO (%d candidatos)", length(filas)
                        ) else ""
                ),
                estado = "candidata"
            ), .firma()))
            nuevas <- nuevas + 1L
        }
    })
    message(
        "Propuestas Wikidata nuevas: ", nuevas, " (de ", nrow(personas),
        " personas sin QID)"
    )
    invisible(nuevas)
}

#' Verificar una propuesta de identificador
#'
#' Pasa la propuesta a verificada, registra el identificador y, si es de
#' Wikidata, rellena `ente.wikidata_qid`. Descarta las demás propuestas del
#' mismo ente y sistema.
#' @export
verificar_identificador <- function(con, id, verificador = usuario_actual()) {
    p <- DBI::dbGetQuery(
        con, "SELECT * FROM identificador_propuesta WHERE id = ?",
        params = list(id)
    )
    if (nrow(p) != 1) stop("No existe la propuesta ", id)
    .transaccion(con, {
        DBI::dbExecute(
            con, "UPDATE identificador_propuesta
                SET estado = 'verificada', verificado_por = ?, verificado_en =
                    ?
                WHERE id = ?",
            params = list(verificador, .ahora(), id)
        )
        DBI::dbExecute(
            con, "UPDATE identificador_propuesta
                SET estado = 'descartada', verificado_por = ?, verificado_en =
                    ?
                WHERE ente_id = ? AND sistema = ? AND id <> ? AND estado =
                    'candidata'",
            params = list(verificador, .ahora(), p$ente_id, p$sistema, id)
        )
        DBI::dbExecute(
            con,
            paste0(
                "INSERT INTO ente_identificador (ente_id, sistema, valor) ",
                "VALUES (?, ?, ?)"
            ),
            params = list(p$ente_id, p$sistema, p$valor)
        )
        if (p$sistema == "wikidata")
            DBI::dbExecute(
                con, "UPDATE ente SET wikidata_qid = ? WHERE id = ?",
                params = list(p$valor, p$ente_id)
            )
        .historial(
            con, "identificador_propuesta", id, "verificada",
            list(verificado_por = verificador)
        )
    })
    invisible(id)
}

#' Descartar una propuesta de identificador
#' @export
descartar_identificador <- function(con, id, verificador = usuario_actual()) {
    .cambiar_estado(
        con, "identificador_propuesta", id, "descartada", verificador
    )
}
