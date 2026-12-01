# =============================================================================
# encuestas_pesos.R  —  ENCUESTAS: qué hacen PESO, PESOCCAA y PESOPROV
# (notas/plan_encuestas.md).
#
#   dist   = histograma de cada peso en cada provincia y en toda España
#            (contadores por tramo: no se publica ninguna fila individual)
#   grupos = por ámbito (provincia o «00» = España), dimensión y grupo:
#            población (`pob`), muestra bruta y muestra ponderada con cada
#            peso. La situación laboral (jubilado o pensionista) no tiene
#            población de referencia en `fuentes/POBLACION/encuestas/`, así
#            que va solo con la muestra (`pob` = NA).
# =============================================================================

.ENC_PESOS <- c(peso = "PESO", peso_ccaa = "PESOCCAA", peso_prov = "PESOPROV")

# Tramos de peso: potencias de 2 de 1/16 a 16, de media en media potencia
.ENC_TRAMOS_PESO <- 2^seq(-4, 4, by = 0.5)

.enc_histo <- function(w) {
    w <- pmin(pmax(w, .ENC_TRAMOS_PESO[1] * 1.0001),
        .ENC_TRAMOS_PESO[17] * 0.9999)
    as.integer(table(cut(w, .ENC_TRAMOS_PESO, labels = FALSE), useNA = "no")[
        as.character(seq_len(16))
    ])
}

.enc_resumen_pesos <- function(dd) {
    do.call(rbind, lapply(names(.ENC_PESOS), function(v) {
        w <- dd[[v]]
        data.frame(
            peso = .ENC_PESOS[[v]], n = length(w), media = mean(w),
            mediana = stats::median(w), min = min(w), max = max(w),
            kish = encuestas_kish(w), cuenta = I(list(.enc_histo(w)))
        )
    }))
}

.enc_grupos_ambito <- function(dd, refs_a, ambito) {
    dd$sexo_edad <- paste(dd$sexo, dd$edad_g)
    dd$edad65 <- .enc_edad65(dd$edad_g)
    d25 <- dd$edad >= 25
    est <- refs_a$estudios
    t <- rbind(
        .enc_multi(dd, "edad65", refs_a$cer),
        .enc_multi(dd, "edad_g", refs_a$cer),
        .enc_multi(dd, "estudios_g", est, "nivel", d25)
    )
    # situación laboral: solo muestra (sin población de referencia archivada)
    jub <- grepl("^(Jubilado|Pensionista)", as.character(dd$sitlab))
    jub[is.na(dd$sitlab)] <- NA
    dd$jub <- ifelse(jub, "Jubilado o pensionista", "Resto")
    s <- dd[!is.na(dd$jub), ]
    sw <- function(v) {
        as.numeric(tapply(s[[v]], s$jub, sum)[c("Jubilado o pensionista",
                                                  "Resto")])
    }
    nn <- as.numeric(table(s$jub)[c("Jubilado o pensionista", "Resto")])
    tj <- data.frame(
        dim = "jubilado", cat = c("Jubilado o pensionista", "Resto"),
        pob = NA_real_, bruto = nn / sum(nn),
        pond = sw("peso_prov") / sum(sw("peso_prov")),
        pond_ccaa = sw("peso_ccaa") / sum(sw("peso_ccaa")),
        pond_peso = sw("peso") / sum(sw("peso")), n = nn
    )
    t <- rbind(t, tj)
    t$ambito <- ambito
    t
}

#' Los tres pesos del CIS: distribución y efecto en los grupos
#'
#' @return lista con `dist` (por ámbito y peso: resumen y contadores por
#'   tramo), `tramos` (límites) y `grupos` (por ámbito, dimensión y grupo).
#' @export
encuestas_pesos <- function(d, refs = encuestas_refs()) {
    p <- encuestas_provincias()
    cer <- refs$cer
    cer$sexo_edad <- paste(cer$sexo, cer$edad_g)
    cer$edad65 <- .enc_edad65(cer$edad_g)
    ambitos <- c("00", p$prov)
    dist <- list()
    grupos <- list()
    for (a in ambitos) {
        en <- if (a == "00") rep(TRUE, nrow(d)) else d$prov == a
        ref_a <- if (a == "00") {
            list(cer = cer, estudios = refs$estudios)
        } else {
            list(
                cer = cer[cer$prov == a, ],
                estudios = refs$estudios[refs$estudios$prov == a, ]
            )
        }
        r <- .enc_resumen_pesos(d[en, ])
        r$ambito <- a
        dist[[a]] <- r
        grupos[[a]] <- .enc_grupos_ambito(d[en, ], ref_a, a)
    }
    dist <- do.call(rbind, dist)
    dist$cuenta <- lapply(dist$cuenta, as.integer)
    grupos <- do.call(rbind, grupos)
    rownames(dist) <- rownames(grupos) <- NULL
    list(
        generado = format(Sys.time(), "%Y-%m-%d %H:%M"),
        tramos = .ENC_TRAMOS_PESO,
        dist = dist,
        grupos = .enc_columnar(grupos)
    )
}
