# =============================================================================
# encuestas_metodos.R  —  ENCUESTAS: otros métodos de reparto de escaños
# (notas/plan_encuestas.md). Misma barrera
# y mismas circunscripciones que D'Hondt; solo cambia cómo se reparten los
# escaños de cada circunscripción. Traducción literal en JavaScript:
# web/js/encuestas_modelo.js (`reparto()`).
#
#   dhondt        divisores 1, 2, 3…                 España, Portugal, Bélgica
#   sainte_lague  divisores 1, 3, 5…                 Alemania (Bundestag),
#                                                    Nueva Zelanda
#   sl14          1,4, 3, 5…  (Sainte-Laguë modificado) Noruega (valgloven
#                                                    11-4)
#   sl12          1,2, 3, 5…  (Sainte-Laguë modificado) Suecia (vallagen
#                                                    14 kap. 3 §)
#   hare          cuota Hare = V / M, restos mayores    Italia (antes);
#                                                    Alemania (hasta 2008)
#   droop         cuota Droop = ⌊V / (M+1)⌋ + 1, restos mayores
#
# V = votos de las candidaturas que superan la barrera. Empates: gana quien
# tiene más votos totales (como D'Hondt en España).
# =============================================================================

.ENC_METODOS <- c(
    dhondt = "D'Hondt", sainte_lague = "Sainte-Laguë",
    sl14 = "Sainte-Laguë modificado (1,4)",
    sl12 = "Sainte-Laguë modificado (1,2)",
    hare = "Cuota Hare, restos mayores",
    droop = "Cuota Droop, restos mayores"
)

# primer divisor de los métodos de divisores sucesivos
.enc_divisores <- function(metodo, n) {
    switch(
        metodo,
        dhondt = seq_len(n),
        sainte_lague = 2 * seq_len(n) - 1,
        sl14 = c(1.4, 2 * seq_len(n)[-1] - 1),
        sl12 = c(1.2, 2 * seq_len(n)[-1] - 1),
        stop("método sin divisores: ", metodo)
    )
}

#' Reparto de una circunscripción con el método elegido
#'
#' @param votos vector con nombres: votos por candidatura.
#' @param escanos escaños a repartir.
#' @param validos votos válidos (con blanco) para la barrera.
#' @param umbral fracción mínima de los válidos.
#' @param metodo uno de `names(.ENC_METODOS)`.
#' @return vector entero con nombres: escaños por candidatura.
#' @export
encuestas_reparto <- function(votos, escanos, validos = sum(votos),
                              umbral = 0.03, metodo = "dhondt") {
    votos[is.na(votos)] <- 0
    res <- stats::setNames(integer(length(votos)), names(votos))
    ok <- votos >= umbral * validos & votos > 0
    if (!any(ok) || escanos < 1) return(res)
    v <- votos[ok]
    if (metodo %in% c("hare", "droop")) {
        tot <- sum(v)
        cuota <- if (metodo == "hare") {
            tot / escanos
        } else {
            floor(tot / (escanos + 1)) + 1
        }
        enteros <- floor(v / cuota)
        # Droop no puede dar más escaños de los que hay; por seguridad
        resto <- v / cuota - enteros
        faltan <- escanos - sum(enteros)
        if (faltan > 0) {
            o <- order(-resto, -v)[seq_len(faltan)]
            enteros[o] <- enteros[o] + 1
        }
        res[names(v)] <- as.integer(enteros)
        return(res)
    }
    div <- .enc_divisores(metodo, escanos)
    q <- data.frame(
        c = rep(names(v), each = escanos),
        q = as.vector(t(outer(v, div, function(x, d) x / d))),
        v = rep(v, each = escanos)
    )
    q <- q[order(-q$q, -q$v), ][seq_len(escanos), ]
    t <- table(factor(q$c, levels = names(v)))
    res[names(t)] <- as.integer(t)
    res
}

#' Reparto en todas las circunscripciones con el método elegido
#' @inheritParams encuestas_dhondt_provincias
#' @param metodo uno de `names(.ENC_METODOS)`.
#' @export
encuestas_reparto_provincias <- function(votos, escanos, validos,
                                         umbral = 0.03,
                                         excluir = c("OTROS", "BLANCO"),
                                         metodo = "dhondt") {
    out <- lapply(split(votos, votos$prov), function(d) {
        p <- d$prov[1]
        d <- d[!d$cand %in% excluir, ]
        e <- encuestas_reparto(
            stats::setNames(d$votos, d$cand), escanos[[p]], validos[[p]],
            umbral, metodo
        )
        data.frame(prov = p, cand = names(e), escanos = as.integer(e))
    })
    do.call(rbind, out)
}

#' Índice de desproporcionalidad de Gallagher (mínimos cuadrados)
#'
#' \eqn{G = \sqrt{\tfrac12 \sum (v_i - s_i)^2}} con \eqn{v_i} y \eqn{s_i} en
#' puntos porcentuales (Gallagher 1991). 0 = reparto exactamente
#' proporcional.
#' @param votos votos por candidatura.
#' @param escanos escaños por candidatura (mismo orden).
#' @export
encuestas_gallagher <- function(votos, escanos) {
    v <- 100 * votos / sum(votos)
    s <- 100 * escanos / sum(escanos)
    sqrt(0.5 * sum((v - s)^2))
}

#' Comparación de métodos con el resultado de 2023
#'
#' Reparte los 350 escaños con cada método, provincia a provincia (mismas
#' circunscripciones, mismos escaños de 2023 y misma barrera), y con una
#' circunscripción única nacional de 350 escaños y barrera del 3 % de los
#' válidos nacionales. Devuelve escaños por candidatura y Gallagher.
#' @export
encuestas_comparar_metodos <- function(votos, escanos, validos,
                                       umbral = 0.03) {
    nac_v <- tapply(votos$votos, votos$cand, sum)
    nac_v <- nac_v[names(nac_v) != "BLANCO"]
    out <- list()
    for (m in names(.ENC_METODOS)) {
        e <- encuestas_reparto_provincias(
            votos, escanos, validos, umbral, excluir = "BLANCO", metodo = m
        )
        s <- tapply(e$escanos, e$cand, sum)
        out[[m]] <- data.frame(
            escenario = m, ambito = "provincias", cand = names(nac_v),
            votos = as.numeric(nac_v),
            escanos = as.integer(s[names(nac_v)])
        )
    }
    val_nac <- sum(validos)
    for (m in c("dhondt", "sainte_lague")) {
        e <- encuestas_reparto(nac_v, 350, val_nac, umbral, m)
        out[[paste0("nacional_", m)]] <- data.frame(
            escenario = paste0("nacional_", m), ambito = "nacional",
            cand = names(nac_v), votos = as.numeric(nac_v),
            escanos = as.integer(e[names(nac_v)])
        )
    }
    # sin barrera (como los Países Bajos, que no la tienen)
    for (m in c("dhondt", "sainte_lague")) {
        e <- encuestas_reparto(nac_v, 350, val_nac, 0, m)
        out[[paste0("nacional0_", m)]] <- data.frame(
            escenario = paste0("nacional0_", m), ambito = "nacional",
            cand = names(nac_v), votos = as.numeric(nac_v),
            escanos = as.integer(e[names(nac_v)])
        )
    }
    out <- do.call(rbind, out)
    out$escanos[is.na(out$escanos)] <- 0L
    rownames(out) <- NULL
    out
}

#' JSON de la comparación de métodos con el resultado de 2023
#'
#' Escenarios, Gallagher y, por candidatura con escaño en alguno, votos,
#' escaños y diferencia con D'Hondt en escaños y en relativo.
#' @export
encuestas_exportar_metodos <- function(dir = .enc_ruta("web", "datos",
                                                       "encuestas")) {
    vot <- .enc_leer_datos("congreso_2023_votos_candidaturas.csv")
    res <- .enc_leer_datos("congreso_2023_resumen_provincias.csv")
    esc <- .enc_leer_datos("escanos_congreso_2023_2026.csv")
    sig <- ifelse(is.na(vot$siglas) | vot$siglas == "", vot$candidatura,
                  vot$siglas)
    d <- rbind(
        data.frame(prov = vot$cod_prov, cand = sig, votos = vot$votos),
        data.frame(prov = res$cod_prov, cand = "BLANCO", votos = res$blancos)
    )
    r <- encuestas_comparar_metodos(
        d, stats::setNames(esc$escanos_2023, esc$cod_prov),
        stats::setNames(res$validos, res$cod_prov)
    )
    gal <- vapply(split(r, r$escenario), function(x) {
        encuestas_gallagher(x$votos, x$escanos)
    }, 0)
    con <- unique(r$cand[r$escanos > 0])
    r$cand2 <- ifelse(r$cand %in% con, r$cand, "RESTO")
    k <- stats::aggregate(
        cbind(votos, escanos) ~ escenario + ambito + cand2, r, sum
    )
    names(k)[3] <- "cand"
    base <- k[k$escenario == "dhondt", c("cand", "escanos")]
    k$dif <- k$escanos - base$escanos[match(k$cand, base$cand)]
    k$dif_rel <- ifelse(
        base$escanos[match(k$cand, base$cand)] > 0,
        k$dif / base$escanos[match(k$cand, base$cand)], NA
    )
    tot <- sum(k$votos[k$escenario == "dhondt"])
    k$p <- k$votos / tot
    .enc_json(list(
        generado = format(Sys.time(), "%Y-%m-%d %H:%M"),
        fuente = "JEC, BOE-A-2023-18907; escaños de 2023 por provincia",
        metodos = as.list(.ENC_METODOS),
        gallagher = as.list(round(gal, 3)),
        colores = as.list(.enc_colores_2023()),
        filas = .enc_columnar(k)
    ), file.path(dir, "reparto_2023.json"), digits = 5)
}

# colores de las cuatro grandes (de modelo/listas/marcas_2026.csv, vía
# candidaturas.csv; Sumar toma el de su heredera, Frente Amplio)
.enc_colores_2023 <- function() {
    cc <- encuestas_candidaturas()
    col <- stats::setNames(cc$color, cc$cand)
    c(PP = col[["PP"]], PSOE = col[["PSOE"]], VOX = col[["VOX"]],
      SUMAR = col[["FA"]])
}
