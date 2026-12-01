# =============================================================================
# encuestas_estimar.R  —  ENCUESTAS: estimación de voto por provincia a partir
# de los microdatos (notas/plan_encuestas.md). Viene de RCIS
# (R/estimacion.R), con las mismas cuentas.
#
# Todo se calcula sobre un «cubo»: suma de pesos provinciales (PESOPROV) por
# provincia × respuesta (intención directa, voto + simpatía o cascada) ×
# recuerdo 2023 × probabilidad de votar. La web hace las mismas cuentas sobre
# el mismo cubo: web/js/encuestas_modelo.js es su traducción literal (prueba
# en tests/testthat/test-encuestas.R).
#
# Pasos (cada uno con su parámetro; valores y porqué en
# modelo/encuestas/parametros.csv):
#   1. base           «cad» cascada, «vs» voto + simpatía o «int» directa.
#   2. recuerdo       corrección por recuerdo de voto 2023 (post-
#                     estratificación = matriz de transferencias aplicada al
#                     resultado real de 2023): fuerza alfa en [0, 1] y
#                     suavizado lambda hacia la comunidad.
#   3. participación  «todos», «umbral» (probvoto >= k) o «prob»
#                     ((probvoto/10)^gamma); rho para quien no votó en 2023.
#   4. indecisos      «excluir» (reparto proporcional implícito) o «recuerdo»
#                     (a la candidatura heredera de su voto de 2023).
#   5. reparto        D'Hondt con barrera del 3 % (R/encuestas_escanos.R).
# =============================================================================

.ENC_REC_OBJ <- c(
    "PSOE", "PP", "VOX", "SUMAR", "ERC", "JUNTS", "BILDU", "PNV", "BNG", "CC",
    "UPN", "OTROS", "BLANCO", "NULO", "ABST"
)

#' Parámetros por defecto del modelo (modelo/encuestas/parametros.csv)
#' @export
encuestas_params <- function() {
    p <- .enc_modelo("parametros.csv")
    v <- stats::setNames(as.list(p$valor), p$parametro)
    num <- c("alfa", "lambda", "tope", "gamma", "umbral_pv", "rho")
    v[num] <- lapply(v[num], as.numeric)
    v[c("base", "alfa", "lambda", "tope", "part", "gamma", "umbral_pv",
        "rho", "indecisos")]
}

#' Cubo agregado de microdatos
#'
#' w = suma de PESOPROV (estimación dentro de cada provincia); wc = suma de
#' PESOCCAA (para suavizar hacia la comunidad); n = entrevistas. `rep`
#' multiplica los pesos (bootstrap de Poisson); 1 = sin remuestreo.
#' @export
encuestas_cubo <- function(d, rep = 1) {
    pv <- ifelse(is.na(d$probvoto), -1, d$probvoto)
    rec <- ifelse(is.na(d$rec), "NR", d$rec)
    k <- data.frame(
        prov = d$prov, ccaa = d$ccaa, int = d$int, vs = d$vs, cad = d$cad,
        rec = rec, pv = pv
    )
    a <- stats::aggregate(
        list(
            w = d$peso_prov * rep, wc = d$peso_ccaa * rep,
            n = rep(1, nrow(d)) * rep
        ),
        k, sum
    )
    a[a$w > 0, ]
}

#' Factores de corrección por recuerdo, por provincia y categoría
#'
#' @param cubo encuestas_cubo()
#' @param objetivo data.frame prov, rec, p: resultado real de 2023 en
#'   proporción del censo de residentes (incluida la abstención «ABST»).
#' @export
encuestas_factores_recuerdo <- function(cubo, objetivo, alfa = 1,
                                        lambda = 300, tope = 5) {
    base <- cubo[cubo$rec %in% .ENC_REC_OBJ, ]
    mp <- stats::aggregate(
        list(w = base$w, wc = base$wc, n = base$n),
        base[c("prov", "ccaa", "rec")], sum
    )
    mp$tot <- stats::ave(mp$w, mp$prov, FUN = sum)
    mp$np <- stats::ave(mp$n, mp$prov, FUN = sum)
    mp$p_prov <- mp$w / mp$tot
    # misma proporción en la comunidad, con su peso autonómico (PESOCCAA)
    mc <- stats::aggregate(list(wc = mp$wc), mp[c("ccaa", "rec")], sum)
    mc$p_ccaa <- mc$wc / stats::ave(mc$wc, mc$ccaa, FUN = sum)
    mp <- merge(mp, mc[c("ccaa", "rec", "p_ccaa")], by = c("ccaa", "rec"))
    # suavizado: la muestra provincial pesa np, la autonómica lambda
    mp$p_mues <- (mp$np * mp$p_prov + lambda * mp$p_ccaa) / (mp$np + lambda)
    # categorías con objetivo pero sin nadie en la muestra de esa provincia:
    # no se pueden corregir; el objetivo se renormaliza sobre las presentes
    mp <- merge(mp, objetivo, by = c("prov", "rec"), all.x = TRUE)
    mp$p[is.na(mp$p)] <- 0
    mp$p <- mp$p / stats::ave(mp$p, mp$prov, FUN = sum)
    mp$p_mues <- mp$p_mues / stats::ave(mp$p_mues, mp$prov, FUN = sum)
    f <- (mp$p / mp$p_mues)^alfa
    f <- pmin(pmax(f, 1 / tope), tope)
    mp$f <- f
    # se conserva el peso total del grupo con recuerdo válido en la provincia
    mp$f <- mp$f * mp$tot / stats::ave(mp$w * mp$f, mp$prov, FUN = sum)
    mp[c("prov", "rec", "f", "p_prov", "p_mues", "p")]
}

#' Estimación por provincia
#'
#' @return data.frame prov, cand, p (proporción sobre válidos, con blanco) y
#'   atributo «participacion» (proporción estimada que vota, por provincia).
#' @export
encuestas_estimar <- function(cubo, objetivo, params = encuestas_params()) {
    pr <- utils::modifyList(encuestas_params(), params)
    c <- cubo
    c$resp <- c[[pr$base]]
    # 2. recuerdo
    c$f <- 1
    if (pr$alfa > 0) {
        fr <- encuestas_factores_recuerdo(
            c, objetivo, pr$alfa, pr$lambda, pr$tope
        )
        c <- merge(
            c, fr[c("prov", "rec", "f")], by = c("prov", "rec"),
            all.x = TRUE, suffixes = c(".x", "")
        )
        c$f[is.na(c$f)] <- 1
        c$f.x <- NULL
    }
    # 3. participación (NS/NC en la escala cuentan como 5 sobre 10)
    g <- switch(pr$part,
        todos = rep(1, nrow(c)),
        umbral = as.numeric(c$pv >= pr$umbral_pv),
        prob = (ifelse(c$pv < 0, 5, c$pv) / 10)^pr$gamma
    )
    g <- g * ifelse(c$rec == "ABST", pr$rho, 1)
    c$wf <- c$w * c$f * g
    # 4. indecisos
    if (pr$indecisos == "recuerdo") {
        her <- .enc_heredera(c$rec)
        ind <- c$resp %in% c("NS", "NC") & !is.na(her)
        c$resp[ind] <- her[ind]
    }
    part <- tapply(c$wf * !(c$resp %in% c("NOVOTA")), c$prov, sum) /
        tapply(c$w * c$f, c$prov, sum)
    val <- c[!c$resp %in% c("NS", "NC", "NOVOTA", "NULO"), ]
    a <- stats::aggregate(
        list(v = val$wf), list(prov = val$prov, cand = val$resp), sum
    )
    a$p <- a$v / stats::ave(a$v, a$prov, FUN = sum)
    out <- a[c("prov", "cand", "p")]
    attr(out, "participacion") <- part
    out
}

#' De proporciones provinciales a escaños y voto nacional
#'
#' @param est encuestas_estimar()
#' @param escanos vector con nombres (prov)
#' @param validos_ref votos válidos de referencia por provincia (vector con
#'   nombres): ponderan las provincias en el agregado nacional.
#' @export
encuestas_proyectar <- function(est, escanos, validos_ref, umbral = 0.03) {
    est$votos <- est$p * validos_ref[est$prov]
    val <- tapply(est$votos, est$prov, sum)
    e <- encuestas_dhondt_provincias(
        est[c("prov", "cand", "votos")], escanos, val, umbral
    )
    nac <- stats::aggregate(list(votos = est$votos), list(cand = est$cand), sum)
    nac$p <- nac$votos / sum(nac$votos)
    en <- stats::aggregate(list(escanos = e$escanos), list(cand = e$cand), sum)
    nac <- merge(nac, en, all.x = TRUE)
    nac$escanos[is.na(nac$escanos)] <- 0L
    pr <- merge(est, e, all.x = TRUE)
    pr$escanos[is.na(pr$escanos)] <- 0L # OTROS, BLANCO
    list(provincias = pr, nacional = nac[order(-nac$p), ])
}

#' Bootstrap de Poisson por entrevista: horquillas de escaños (P5-P95)
#' @export
encuestas_simular <- function(d, objetivo, escanos, validos_ref,
                              params = encuestas_params(), B = 500,
                              semilla = 3584) {
    set.seed(semilla)
    res <- vector("list", B)
    for (b in seq_len(B)) {
        cb <- encuestas_cubo(d, stats::rpois(nrow(d), 1))
        pr <- encuestas_proyectar(
            encuestas_estimar(cb, objetivo, params), escanos, validos_ref
        )
        res[[b]] <- data.frame(
            b = b, prov = pr$provincias$prov, cand = pr$provincias$cand,
            p = pr$provincias$p, escanos = pr$provincias$escanos
        )
    }
    do.call(rbind, res)
}
