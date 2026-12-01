# Hechos sin cifra contra fuente oficial.
# Reglas públicas en modelo/contraste/ (CSV); sin LLM.
#  - votaciones: datos abiertos del Congreso (tablas votacion y voto) ->
#   regla:votacion-v1; si el JSON de un día no está publicado,
#    resultado del Diario de Sesiones archivado
# (modelo/contraste/votaciones_diario.csv) -> regla:votacion-diario-v1 (solo
# totales).
#  - normas: API del BOE por fecha (boe_sumario) y texto por id; NUNCA /buscar/
#   (vetado por robots.txt) -> regla:norma-boe-v1.
#  - sentencias: CENDOJ, solo a mano (no se automatiza).
# El estado de un hecho solo cambia cuando la fuente oficial lo decide; lo que
# falta deja el hecho «pendiente» con el porqué.

.ho_csv <- function(x) utils::read.csv(
    file.path(.raiz(), "modelo/contraste", x),
    encoding = "UTF-8", stringsAsFactors = FALSE
)

# boe_sumario(): definido en R/conector_boe.R (una sola definición en el
# paquete).

# grupos nombrados en una frase -> data.frame(nombre, tipo, valor)
.ho_grupos <- function(x) {
    g <- .ho_csv("grupos_voto.csv")
    g[vapply(
        g$alias,
        function(a) grepl(
            paste0("\\b(", a, ")\\b"), x, perl = TRUE, ignore.case = TRUE
        ),
        TRUE
    ), ]
}

#' Hechos de votación contra los datos abiertos del Congreso (regla:votacion-v1)
#'
#' Una frase «X, Y y Z votaron en contra de la ley» se comprueba con el voto de
#' cada grupo (mayoría de sus diputados; UPN, por su diputado).
#' Coincide si todos los grupos nombrados votaron en el sentido dicho; no
#' coincide si alguno no.
#' @export
hechos_votacion <- function(con, seco = FALSE, autor = "regla:votacion-v1") {
    DBI::dbExecute(con, "PRAGMA busy_timeout=300000")
    r <- .ho_csv("votaciones_hechos.csv")
    h <- DBI::dbGetQuery(
        con,
        paste0("SELECT id, literal FROM afirmacion WHERE tipo IN ('hecho',",
                "'dato') AND estado = 'pendiente' AND verificado_por IS NULL")
    )
    h <- h[!duplicated(h$id), ]
    res <- list()
    for (i in seq_len(nrow(r)))
        for (
            k in which(
                vapply(
                    h$literal,
                    function(x) grepl(
                        r$patron[i], x, perl = TRUE, ignore.case = TRUE
                    ),
                    TRUE
                )
        )) {
            x <- h$literal[k]
            v <- DBI::dbGetQuery(
                con,
                paste0(
                    "SELECT id, fecha, a_favor, en_contra, abstenciones, ",
                    "fuente_id FROM votacion WHERE titulo LIKE ? AND ",
                    "texto_expediente LIKE ? ORDER BY numero LIMIT 1"
                ),
                params = list(
                    paste0(r$titulo[i], "%"), paste0(r$expediente[i], "%")
                )
            )
            if (!nrow(v)) next
            sentido <-
                if (grepl(paste0("en contra|tumb|derog|unieron sus votos|",
                                  "rechaz"), x, ignore.case = TRUE)) "No" else
                                      if (grepl("abst", x, ignore.case = TRUE))
                                      "Abstención" else
                                      if (grepl(paste0("a favor|votaron s[ií]|",
                                              "votado s[ií]"), x, ignore.case =
                                                  TRUE)) "Sí" else NA
            g <- .ho_grupos(x)
            if (!nrow(g) && nzchar(r$grupos_si_no_se_nombran[i]))
                g <- .ho_grupos(r$grupos_si_no_se_nombran[i])
            if (is.na(sentido) || !nrow(g)) next
            vt <- DBI::dbGetQuery(
                con,
                paste0(
                    "SELECT diputado_literal, grupo, voto FROM voto WHERE ",
                    "votacion_id = ?"
                ),
                params = list(v$id)
            )
            filas <- list()
            ok <- TRUE
            for (j in seq_len(nrow(g))) {
                z <-
                    if (g$tipo[j] == "grupo")
                        vt[vt$grupo ==
                            g$valor[j], ] else vt[vt$diputado_literal ==
                                g$valor[j], ]
                if (!nrow(z)) {
                    ok <- NA
                    next
                }
                tb <- table(z$voto)
                mayor <- names(tb)[which.max(tb)]
                acierta <- mayor == sentido
                ok <- ok && acierta
                filas[[length(filas) + 1]] <- list(
                    cifra_dicha = paste0(g$nombre[j], ": ", sentido),
                    unidad = "votos",
                    magnitud = "voto del grupo en la votación",
                    periodo = v$fecha,
                    medida = paste0(
                        "Congreso, votación nominal: ",
                        paste(names(tb), tb, collapse = "; ")
                    ),
                    valor_oficial = as.numeric(tb[[mayor]]), veredicto = if (
                        acierta) "coincide" else "no_coincide",
                            seguridad = "alta",
                    porque = sprintf(
                        "%s votó %s (%s de %d diputados).", g$nombre[j], mayor,
                        tb[[mayor]], sum(tb)
                    )
                )
            }
            if (is.na(ok) || !length(filas)) next
            doc <- DBI::dbGetQuery(
                con, "SELECT id FROM acervo_documento WHERE fuente_id = ?",
                params = list(v$fuente_id)
            )$id[1]
            res[[length(res) + 1]] <- list(
                id = h$id[k], estado = if (ok) "coincide" else "no_coincide",
                doc = doc, filas = filas,
                nota = sprintf(
                    paste0(
                        "%s Voto por grupo (Congreso, datos abiertos): %s ",
                        "Resultado total: %d a favor, %d en contra, %d ",
                        "abstenciones. %s"
                    ),
                    r$nota[i],
                    paste(vapply(filas, `[[`, "", "porque"), collapse = " "),
                    v$a_favor, v$en_contra, v$abstenciones, if (ok)
                        paste0(
                            "Coincide: todos los grupos nombrados votaron ",
                            "en ese sentido."
                        ) else paste0(
                        "No coincide: alguno de los grupos nombrados ",
                        "votó distinto."
                    )
                )
            )
        }
    for (x in res) if (!seco) {
        if (is.na(x$doc)) x$doc <- NA
        afirmacion_contrastar(
            con, x$id, x$estado, x$doc, x$nota, autor = autor, cifras = x$filas
        )
    }
    invisible(res)
}

#' Hechos sobre los decretos de vivienda del 2-10-2026 (Diario de Sesiones +
#' texto del BOE)
#'
#' Sin JSON nominal del día, solo se sabe el resultado total (Diario de
#' Sesiones, archivado): «rechazó los decretos» coincide; lo que atribuye el
#' voto a un grupo
#' queda pendiente. Una frase «votaron en contra de [medida]» comprueba además
#' si la medida está en el texto del BOE archivado
#' (modelo/contraste/hechos_norma.csv),
#' pero el hecho sigue pendiente: falta quién votó qué. Autor
#' regla:votacion-diario-v1 / regla:norma-boe-v1.
#' @export
hechos_decretos_vivienda <- function(con, seco = FALSE) {
    DBI::dbExecute(con, "PRAGMA busy_timeout=300000")
    vd <- .ho_csv("votaciones_diario.csv")
    nm <- .ho_csv("hechos_norma.csv")
    h <- DBI::dbGetQuery(
        con,
        paste0("SELECT a.id, a.literal, a.tipo FROM afirmacion a WHERE a.tipo ",
                "IN ('hecho','dato') AND a.estado = 'pendiente' AND ",
                "a.verificado_por IS NULL AND a.creado_en >= '2026-10-02'")
    )
    h <- h[!duplicated(h$id), ]
    docd <- DBI::dbGetQuery(
        con, "SELECT id FROM acervo_documento WHERE fuente_id = ?",
        params = list(vd$diario_fuente[1])
    )$id[1]
    tot <- sprintf(
        paste0(
            "Diario de Sesiones del 2-10-2026: Real Decreto-ley 26/2026 ",
            "derogado (%d a favor, %d en contra) y Real Decreto-ley ",
            "27/2026 derogado (%d a favor, %d en contra)."
        ),
        vd$a_favor[1], vd$en_contra[1], vd$a_favor[2], vd$en_contra[2]
    )
    n <- c(coincide = 0L, pendiente = 0L)
    for (k in seq_len(nrow(h))) {
        x <- h$literal[k]
        if (grepl(paste0("rechazado hoy los decretos de vivienda|decretos de ",
            "vivienda.{0,40}(rechaz|derog|tumb)"), x, ignore.case = TRUE,
            perl = TRUE) && !nrow(.ho_grupos(x))) {
            if (!seco)
                afirmacion_contrastar(
                    con, h$id[k], "coincide", docd,
                    paste0(
                        "Dice que el Congreso rechazó los decretos de ",
                        "vivienda. ",
                        tot, " Porque el resultado oficial coincide."
                    ),
                    autor = "regla:votacion-diario-v1",
                    cifras = list(
                        list(
                            cifra_dicha = "decretos de vivienda rechazados",
                            unidad = "votos",
                            magnitud = "resultado de la convalidación",
                            periodo = "2026-10-02",
                            medida = "Diario de Sesiones del Congreso",
                            veredicto = "coincide", seguridad = "alta",
                            porque = tot, documento_id = docd
                        )
                    )
                )
            n[["coincide"]] <- n[["coincide"]] + 1L
            next
        }
        if (!grepl("\\bvot(ó|aron|ado|ar|an)\\b", x, ignore.case = TRUE,
            perl = TRUE)) next
        i <- which(
            vapply(
                nm$patron,
                function(p) grepl(p, x, perl = TRUE, ignore.case = TRUE), TRUE
            )
        )[1]
        if (is.na(i) &&
            !(
                grepl(
                    "(dos )?reales decretos|decretos de vivienda", x,
                    ignore.case = TRUE
                ) && nrow(.ho_grupos(x)))) next
        ev <- if (!is.na(i)) {
            f <- DBI::dbGetQuery(
                con,
                paste0(
                    "SELECT f.ruta_archivo FROM acervo_documento d JOIN ",
                    "fuente f ON f.id = d.fuente_id WHERE d.id = ?"
                ),
                params = list(nm$norma[i])
            )$ruta_archivo
            t <- gsub(
                "\\s+", " ",
                gsub(
                    "<[^>]+>", " ",
                    paste(
                        readLines(f, warn = FALSE, encoding = "UTF-8"),
                        collapse = " "
                    )
                )
            )
            m <- gregexpr(
                nm$evidencia[i], t, perl = TRUE, ignore.case = TRUE
            )[[1]]
            sprintf(
                "BOE: «%s» %s en el texto archivado (%d menciones).",
                nm$medida[i], if (m[1] > 0) "aparece" else "NO aparece",
                sum(m > 0)
            )
        } else "Atribuye el voto a grupos concretos."
        if (seco) message(h$id[k], " | ", substr(x, 1, 120))
        nota <- paste(
            c(
                paste0(
                    "Pendiente: falta quién votó qué (el JSON nominal del ",
                    "2-10-2026 aún no está publicado por el Congreso)."
                ),
                ev, tot
            ),
            collapse = " "
        )
        if (!seco) {
            DBI::dbExecute(
                con,
                paste0(
                    "UPDATE afirmacion SET nota_contraste = ? WHERE id = ",
                    "? AND verificado_por IS NULL"
                ),
                params = list(nota, h$id[k])
            )
            DBI::dbExecute(
                con,
                paste0(
                    "DELETE FROM contraste_cifra WHERE afirmacion_id = ? ",
                    "AND autor = 'regla:norma-boe-v1'"
                ),
                params = list(h$id[k])
            )
            contraste_cifra_escribir(
                con, h$id[k],
                list(
                    list(
                        cifra_dicha = "(hecho sin cifra)",
                        veredicto = "sin_dato", seguridad = "media",
                        porque = substr(paste(ev, tot), 1, 480),
                        documento_id = if (!is.na(i)) nm$norma[i] else docd
                    )
                ),
                autor = "regla:norma-boe-v1"
            )
        }
        n[["pendiente"]] <- n[["pendiente"]] + 1L
    }
    n
}
