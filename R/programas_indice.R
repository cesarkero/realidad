# =============================================================================
# programas_indice.R — Índice de cumplimiento por programa (fase 4,
# notas/plan_programas.md)
#
# Una fila por programa (legislatura × partido) con denominador y cobertura
# explícitos:
#   total        promesas extraídas del programa
#   evaluables   cumplida (o parcial) + incumplida, solo de los tipos que
#                pasan el umbral de precisión. v3 (2026-12-01): sale de
#                promesa_desenlace (antes del estado heredado). sin_evidencia
#                = vencida: plazo pasado sin prueba, neutra, se da aparte
#   indice       cumplidas / evaluables (v1 incluía vencidas en el
#                denominador)
#   cobertura    evaluables / total
#   ic95         intervalo de Wilson del índice
#   en_plazo     pendiente + en_curso (legislatura en curso: fuera del
#   denominador)
#   sin_determinar   indeterminada (sin regla aplicable)
# Partidos que no gobernaron: no hay «cumplida»; solo `oposicion` con lo
# localizado (impulsada, voto afín) como
# candidato sin verificar (regla:promesa-oposicion-emb-v1), nunca sumado al
# índice.
# @export
# =============================================================================
programas_indice <- function(con, ruta = "web/datos/programas_indice.json",
                             oposicion_csv = paste0("fuentes/PROGRAMAS/oposici",
                                     "on/candidatos.csv")) {
    q <- function(sql) DBI::dbGetQuery(con, sql)
    # v3 (2026-12-01): las cifras salen de promesa_desenlace (la misma
    # medición que la página y las fichas), no del estado heredado
    p <- q("SELECT e.id programa_id, e.legislatura, e.siglas, q.estado,
            COALESCE(d.desenlace, 'sin_desenlace') desenlace,
            COALESCE(d.cuenta_desenlace, 0) cuenta, COUNT(*) n
        FROM programa_promesa q
        JOIN programa_electoral e ON e.id = q.programa_id
        LEFT JOIN promesa_desenlace d ON d.promesa_origen = 'programa' AND
            d.promesa_id = q.id
        WHERE e.ambito = 'general'
        GROUP BY 1, 2, 3, 4, 5, 6")
    gob <- programas_gobiernos(con)
    papel <- stats::setNames(gob$papel, paste(gob$legislatura, gob$siglas))
    wilson <- function(k, n, z = 1.96) if (n == 0) c(NA, NA, NA) else {
        ph <- k / n
        d <- 1 + z^2 / n
        c0 <- ph + z^2 / (2 * n)
        a <- z * sqrt(ph * (1 - ph) / n + z^2 / (4 * n^2))
        round(c(ph, (c0 - a) / d, (c0 + a) / d), 3)
    }
    # varios documentos del mismo partido y legislatura (versiones del mismo
    # programa): se usa el más largo, sin sumar duplicados
    tot <- stats::aggregate(n ~ programa_id + legislatura + siglas, p, sum)
    tot <- tot[order(-tot$n), ]
    tot <- tot[!duplicated(paste(tot$legislatura, tot$siglas)), ]
    p <- p[p$programa_id %in% tot$programa_id, ]
    ids <- unique(p[, c("legislatura", "siglas")])
    op <- if (file.exists(oposicion_csv)) utils::read.csv(
        oposicion_csv, encoding = "UTF-8", stringsAsFactors = FALSE
    )
    out <- lapply(seq_len(nrow(ids)), function(i) {
        x <- ids[i, ]
        e <- p[p$legislatura == x$legislatura & p$siglas == x$siglas, ]
        g <- function(s) sum(e$n[e$estado %in% s])
        total <- sum(e$n)
        pap <- papel[paste(x$legislatura, x$siglas)]
        r <- list(
            legislatura = x$legislatura, siglas = x$siglas,
            papel = if (is.na(pap)) "oposicion" else unname(pap), total = total
        )
        if (r$papel != "oposicion") {
            # cumplida (o parcial) e incumplida solo si su tipo pasa el umbral
            # de precisión (cuenta_desenlace); vencida = plazo pasado sin
            # prueba, neutra; el resto, no medible o con resultado sin sumar
            gd <- function(d, cu = NULL) sum(e$n[e$desenlace %in% d &
                if (is.null(cu)) TRUE else e$cuenta == cu])
            cum <- gd(c("cumplida", "parcial"), 1)
            inc <- gd("incumplida", 1)
            ev <- cum + inc
            w <- wilson(cum, ev)
            r <- c(r, list(
                cumplida = cum, cumplida_propuesta = 0L, no_alcanzada = inc,
                sin_evidencia = gd("vencida"), en_plazo = gd("en_plazo"),
                sin_determinar = total - cum - inc - gd("vencida") -
                    gd("en_plazo"), evaluables = ev,
                indice = if (ev) w[1], ic95 = if (ev) w[2:3], cobertura = round(
                    ev / total, 3
                )
            ))
        } else r <- c(r, list(sin_gobierno = g("sin_gobierno")))
        r
    })
    res <- list(
        version = "regla:programa-indice-v3",
        generado = format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), programas = out
    )
    jsonlite::write_json(
        res, ruta, auto_unbox = TRUE, null = "null", na = "null", digits = NA,
        pretty = TRUE
    )
    invisible(res)
}
