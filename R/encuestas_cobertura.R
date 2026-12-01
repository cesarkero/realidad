# =============================================================================
# encuestas_cobertura.R  —  ENCUESTAS: la muestra frente a la población
# (notas/plan_encuestas.md). La parte nacional viene de RCIS (R/cobertura.R);
# la provincial es nueva (entrevistas, pesos y desviaciones provincia a
# provincia).
#
#   pob   = proporción en la población de referencia (INE / JEC)
#   bruto = proporción en la muestra sin ponderar
#   pond  = proporción ponderada (PESO en lo nacional; PESOPROV dentro de
#           cada provincia, que es el peso que el CIS da para estimarla)
# Índice de representación = muestra / población (1 = exacta).
# Índice de disimilitud de Duncan = ½ Σ |muestra − población|: parte de la
# muestra que habría que cambiar de grupo para igualar la población.
# =============================================================================

# 65 o más frente al resto de adultos (los grupos de edad del CER y del CIS)
.enc_edad65 <- function(edad_g) {
    ifelse(as.character(edad_g) %in% c("65-74", "75+"), "65 o más", "18-64")
}

#' Índice de disimilitud de Duncan entre dos distribuciones
#' @export
encuestas_disimilitud <- function(p, q) 0.5 * sum(abs(p - q))

.enc_comparar <- function(d, var, ref, ref_var = var,
                          filtro = rep(TRUE, nrow(d)), dim = var,
                          peso = "peso") {
    s <- d[filtro & !is.na(d[[var]]), ]
    m <- stats::aggregate(
        list(n = rep(1, nrow(s)), w = s[[peso]]), list(cat = s[[var]]), sum
    )
    r <- stats::aggregate(list(pob = ref$n), list(cat = ref[[ref_var]]), sum)
    x <- merge(r, m, all = TRUE)
    x[is.na(x)] <- 0
    data.frame(
        dim = dim, cat = x$cat, pob = x$pob / sum(x$pob),
        bruto = x$n / sum(x$n), pond = x$w / sum(x$w), n = x$n
    )
}

# Lo mismo con los tres pesos del CIS: `pond` = PESOPROV (el de la
# provincia), `pond_ccaa` = PESOCCAA y `pond_peso` = PESO.
.enc_multi <- function(d, var, ref, ref_var = var,
                       filtro = rep(TRUE, nrow(d)), dim = var) {
    x <- .enc_comparar(d, var, ref, ref_var, filtro, dim, "peso_prov")
    otros <- c(pond_ccaa = "peso_ccaa", pond_peso = "peso")
    for (col in names(otros)) {
        y <- .enc_comparar(d, var, ref, ref_var, filtro, dim, otros[[col]])
        x[[col]] <- y$pond[match(x$cat, y$cat)]
    }
    x
}

#' Referencias de población que usa la cobertura
#'
#' Lee las tablas intermedias de data/encuestas/ (procesos/30_analizar/
#' encuestas_referencias.R las escribe).
#' @export
encuestas_refs <- function() {
    lee <- function(f) {
        utils::read.csv(
            .enc_datos(f), colClasses = c(prov = "character"),
            encoding = "UTF-8"
        )
    }
    list(
        cer = lee("ref_cer_2026.csv"),
        estudios = lee("ref_estudios_censo.csv"),
        tamuni = lee("ref_tamuni_cer.csv"),
        nacimiento = utils::read.csv(
            .enc_datos("ref_nacimiento.csv"), encoding = "UTF-8"
        ),
        nacimiento_prov = lee("ref_nacimiento_prov.csv"),
        resultados = lee("ref_resultados_2023.csv"),
        ficha = lee("ft3584_provincias.csv")
    )
}

#' Cobertura nacional: muestra frente a población por grupo
#' @export
encuestas_cobertura <- function(d, refs = encuestas_refs()) {
    cer <- refs$cer
    nac <- refs$nacimiento
    r23 <- refs$resultados
    ccaa <- unique(d[c("prov", "ccaa_nom")])
    cer$ccaa_nom <- ccaa$ccaa_nom[match(cer$prov, ccaa$prov)]
    cer$sexo_edad <- paste(cer$sexo, cer$edad_g)
    d$sexo_edad <- paste(d$sexo, d$edad_g)
    d$nac <- ifelse(d$nacido_esp, "España", "Extranjero")
    nac$nac <- nac$pais
    d25 <- d$edad >= 25
    # recuerdo 2023: entre quienes podían votar en 2023 y dicen qué votaron
    r23n <- stats::aggregate(list(n = r23$votos), list(rec = r23$rec), sum)
    okrec <- !is.na(d$rec) & !d$rec %in% c("NUEVO", "NR")
    out <- rbind(
        .enc_comparar(d, "sexo", cer),
        .enc_comparar(d, "edad_g", cer),
        .enc_comparar(d, "sexo_edad", cer),
        .enc_comparar(d, "ccaa_nom", cer),
        .enc_comparar(d, "prov", cer),
        .enc_comparar(d, "estudios_g", refs$estudios, "nivel", d25),
        .enc_comparar(d, "tamuni_nom", refs$tamuni),
        .enc_comparar(d, "nac", nac),
        .enc_comparar(d, "rec", r23n, filtro = okrec)
    )
    out$indice <- out$bruto / out$pob
    out$indice_pond <- out$pond / out$pob
    out
}

#' Cobertura provincia a provincia
#'
#' Para cada provincia: entrevistas frente al reparto proporcional al CER y al
#' diseño de la ficha técnica, pesos (suma de PESO frente a su parte del CER,
#' tamaño efectivo de Kish, mínimo y máximo) y, dentro de la provincia, la
#' muestra bruta y la ponderada (PESOPROV) frente a la población por sexo ×
#' edad, tamaño de municipio, estudios (25+), lugar de nacimiento y recuerdo
#' de voto de 2023.
#' @return lista con `provincias` (una fila por provincia), `tablas` (una
#'   fila por provincia × dimensión × grupo) y `disimilitud`.
#' @export
encuestas_cobertura_prov <- function(d, refs = encuestas_refs()) {
    cer <- refs$cer
    ft <- refs$ficha
    p <- encuestas_provincias()
    # --- entrevistas y pesos
    cer_p <- tapply(cer$n, cer$prov, sum)
    n_p <- table(d$prov)
    prov <- data.frame(prov = p$prov)
    prov$n <- as.integer(n_p[prov$prov])
    prov$cer <- as.numeric(cer_p[prov$prov])
    prov$cuota_cer <- prov$cer / sum(prov$cer)
    prov$n_prop <- sum(prov$n) * prov$cuota_cer
    k <- match(prov$prov, ft$prov)
    prov$n_disenada <- ft$n_disenada[k]
    prov$peso_medio_ft <- ft$peso_medio[k]
    prov$error_ft <- ft$error_ft[k]
    prov$error <- 200 * sqrt(0.25 / prov$n)
    sw <- tapply(d$peso, d$prov, sum)
    prov$cuota_peso <- as.numeric(sw[prov$prov]) / sum(d$peso)
    est <- function(w, f) as.numeric(tapply(w, d$prov, f)[prov$prov])
    prov$peso_medio <- est(d$peso, mean)
    prov$peso_min <- est(d$peso, min)
    prov$peso_max <- est(d$peso, max)
    prov$pprov_medio <- est(d$peso_prov, mean)
    prov$pprov_min <- est(d$peso_prov, min)
    prov$pprov_max <- est(d$peso_prov, max)
    prov$kish <- est(d$peso_prov, encuestas_kish)
    prov$kish_peso <- est(d$peso, encuestas_kish)
    prov$error_kish <- 200 * sqrt(0.25 / prov$kish)
    # --- referencias por provincia
    cer$sexo_edad <- paste(cer$sexo, cer$edad_g)
    d$sexo_edad <- paste(d$sexo, d$edad_g)
    cer$edad65 <- .enc_edad65(cer$edad_g)
    d$edad65 <- .enc_edad65(d$edad_g)
    d$nac <- ifelse(d$nacido_esp, "España", "Extranjero")
    np <- refs$nacimiento_prov
    np$nac <- np$pais
    r23 <- refs$resultados
    r23$n <- r23$votos
    okrec <- !is.na(d$rec) & !d$rec %in% c("NUEVO", "NR")
    d25 <- d$edad >= 25
    tablas <- list()
    for (pv in prov$prov) {
        en <- d$prov == pv
        dd <- d[en, ]
        sub_ref <- function(r) r[r$prov == pv, ]
        cmp <- function(var, ref, ref_var = var,
                        filtro = rep(TRUE, nrow(dd))) {
            .enc_multi(dd, var, sub_ref(ref), ref_var, filtro)
        }
        t <- rbind(
            cmp("sexo_edad", cer),
            cmp("edad65", cer),
            cmp("tamuni_nom", refs$tamuni),
            cmp("estudios_g", refs$estudios, "nivel", d25[en]),
            cmp("nac", np),
            cmp("rec", r23, filtro = okrec[en])
        )
        t$prov <- pv
        tablas[[pv]] <- t
    }
    tablas <- do.call(rbind, tablas)
    rownames(tablas) <- NULL
    dis <- do.call(rbind, lapply(
        split(tablas, list(tablas$prov, tablas$dim), drop = TRUE),
        function(x) {
            data.frame(
                prov = x$prov[1], dim = x$dim[1],
                bruto = encuestas_disimilitud(x$bruto, x$pob),
                pond = encuestas_disimilitud(x$pond, x$pob),
                pond_ccaa = encuestas_disimilitud(x$pond_ccaa, x$pob),
                pond_peso = encuestas_disimilitud(x$pond_peso, x$pob)
            )
        }
    ))
    rownames(dis) <- NULL
    # --- porqué del recuerdo: las dos categorías que más se apartan
    rec <- tablas[tablas$dim == "rec", ]
    porque <- vapply(prov$prov, function(pv) {
        x <- rec[rec$prov == pv, ]
        x <- x[order(-abs(x$pond - x$pob)), ][1:2, ]
        paste0(
            x$cat, " ", ifelse(x$pond >= x$pob, "+", "−"),
            formatC(
                100 * abs(x$pond - x$pob), format = "f", digits = 1,
                decimal.mark = ","
            ),
            " p.", collapse = " · "
        )
    }, "")
    prov$rec_porque <- unname(porque)
    list(provincias = prov, tablas = tablas, disimilitud = dis)
}
