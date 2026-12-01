# =============================================================================
# cooperacion_contexto.R — contexto de la pestaña Cooperación (METAPOLÍTICA)
#
# Salida: web/datos/cooperacion_contexto.json (autoría:
# regla:cooperacion-contexto-v1;
# el texto de la metodología que lo acompaña es de asistente:claude, sin
# verificar).
#   1) Gasto público por funciones (Eurostat gov_10a_exp, COFOG nivel 1-2,
#   millones de
#      euros, S13): reglas de las cajas en modelo/cooperacion/cofog_cajas.csv.
# La caja
#      de ayuda exterior (GF0102) NO se dibuja: la AOD de la OCDE entra como
# caja propia.
#   2) Calidad de la AOD española: % ligada/no ligada (OCDE DAC7B) y % a países
#   menos
#      adelantados (OCDE DAC2a, medida 206, LDC frente a DPGC).
#   3) Resultados en los receptores: mortalidad de menores de 5 años (UN IGME,
#   vía
#      UNICEF SDMX) e IDH (PNUD, HDR 2025). El Banco Mundial (WDI/PIP) bloquea
# las
#      descargas automáticas (WAF, 502): pobreza extrema, solo a mano.
# Sin escribir en la base. Ejecutar con devtools::load_all();
# cooperacion_contexto_exportar().
# =============================================================================
cooperacion_contexto_exportar <-
    function(dir = "web/datos",
             receptores = c(
                 "CUB", "NIC", "GTM", "PER", "COL", "SLV", "PSE", "BOL", "MAR",
                 "HND"
             )) {
        base <- "fuentes/COOPERACION"
        # --- 1) COFOG
        # --------------------------------------------------------------
        j <- jsonlite::fromJSON(
            file.path(base, "eurostat", "cofog_nivel2_es.json"),
            simplifyVector = FALSE
        )
        cod <- names(unlist(j$dimension$cofog99$category$index))
        cod <- cod[order(unlist(j$dimension$cofog99$category$index))]
        tm <- names(unlist(j$dimension$time$category$index))
        tm <- tm[order(unlist(j$dimension$time$category$index))]
        nt <- length(tm)
        val <- function(c, t) {
            i <- (match(c, cod) - 1L) * nt + (match(t, tm) - 1L)
            x <- j$value[[as.character(i)]]
            if (is.null(x)) NA_real_ else x
        }
        cajas <- utils::read.csv(
            "modelo/cooperacion/cofog_cajas.csv",
            stringsAsFactors = FALSE, encoding = "UTF-8"
        )
        defl <-
            .coop_deflactor() # k = IPC base / IPC del año (NA antes de 2002)
        anios <- lapply(tm[as.integer(tm) >= 2000], function(t) {
            tot <- val("TOTAL", t)
            if (is.na(tot)) return(NULL)
            v <- list()
            ayuda <- val("GF0102", t)
            for (g in unique(cajas$grupo_cod)) {
                z <- cajas[cajas$grupo_cod == g, ]
                gt <- val(g, t)
                hijos <- z[z$caja_cod != "RESTO", ]
                s <- 0
                for (k in seq_len(nrow(hijos))) {
                    x <- val(hijos$caja_cod[k], t)
                    s <- s + x
                    if (nzchar(hijos$caja[k]))
                        v[[hijos$caja_cod[k]]] <- round(x, 1)
                }
                v[[paste0(g, "_RESTO")]] <- round(gt - s, 1)
            }
            k <- if (is.null(defl)) NA_real_ else defl$k[match(
                as.integer(t), defl$anyo
            )]
            list(
                a = as.integer(t), total = tot, ayuda_cofog = ayuda, v = v,
                k = if (is.na(k)) NULL else round(k, 5)
            )
        })
        anios <- Filter(Negate(is.null), anios)
        cj <- cajas[nzchar(cajas$caja), ]
        cj$id <- ifelse(
            cj$caja_cod == "RESTO", paste0(cj$grupo_cod, "_RESTO"), cj$caja_cod
        )
        cajas_out <- lapply(
            seq_len(nrow(cj)),
            function(i) list(
                id = cj$id[i], g = cj$grupo_cod[i], gn = cj$grupo[i],
                n = cj$caja[i]
            )
        )

        # --- 2) Calidad de la AOD
        # --------------------------------------------------
        d7 <- utils::read.csv(
            file.path(base, "oecd", "dac7b_esp.csv"),
            check.names = FALSE, stringsAsFactors = FALSE
        )
        d7 <- d7[d7$MEASURE == 71 & d7$PRICE_BASE == "V", ]
        g7 <- function(ts) stats::setNames(
            d7$OBS_VALUE[d7$TYING_STATUS == ts],
            d7$TIME_PERIOD[d7$TYING_STATUS == ts]
        )
        tot <- g7("500")
        unt <- g7("510")
        lig <- g7("530")
        ys <- sort(intersect(names(tot), names(unt)))
        ys <- ys[as.integer(ys) >= 2000]
        ligamiento <- lapply(ys, function(y) list(
            a = as.integer(y), no_ligada = round(100 * unt[[y]] / tot[[y]], 1),
            ligada = if (y %in% names(lig)) round(
                100 * lig[[y]] / tot[[y]], 1
            ) else 0, total_musd = round(tot[[y]], 1)
        ))
        rd <- function(f) {
            x <- utils::read.csv(
                file.path(base, "oecd", f), check.names = FALSE,
                stringsAsFactors = FALSE, encoding = "UTF-8"
            )
            names(x) <- sub(":.*$", "", names(x))
            x
        }
        d2 <- rbind(
            rd("dac2a_esp.csv")[
                ,
                c(
                    "RECIPIENT", "MEASURE", "UNIT_MEASURE", "PRICE_BASE",
                    "TIME_PERIOD", "OBS_VALUE"
                )
            ],
            {
                h <- rd("dac2a_esp_hist.csv")
                h[, c(
                    "RECIPIENT", "MEASURE", "UNIT_MEASURE", "PRICE_BASE",
                    "TIME_PERIOD", "OBS_VALUE"
                )]
            }
        )
        d2[] <- lapply(
            d2, function(c) if (is.character(c)) sub(":.*$", "", c) else c
        )
        d2 <-
            d2[d2$MEASURE == "206" & d2$UNIT_MEASURE == "USD" & d2$PRICE_BASE ==
                "V" & d2$RECIPIENT %in% c("LDC", "DPGC"), ]
        d2 <- d2[!duplicated(d2[, c("RECIPIENT", "TIME_PERIOD")]), ]
        pmi <- stats::setNames(
            d2$OBS_VALUE[d2$RECIPIENT == "LDC"],
            d2$TIME_PERIOD[d2$RECIPIENT == "LDC"]
        )
        dp <- stats::setNames(
            d2$OBS_VALUE[d2$RECIPIENT == "DPGC"],
            d2$TIME_PERIOD[d2$RECIPIENT == "DPGC"]
        )
        yl <- sort(intersect(names(pmi), names(dp)))
        yl <- yl[as.integer(yl) >= 2000]
        pma <- lapply(yl, function(y) list(
            a = as.integer(y), pct = round(100 * pmi[[y]] / dp[[y]], 1),
            musd = round(pmi[[y]], 1)
        ))

        # --- 3) Resultados en los receptores
        # ---------------------------------------
        cm <- utils::read.csv(
            file.path(base, "unicef", "cme_u5mr_receptores.csv"),
            stringsAsFactors = FALSE
        )
        cm <- cm[cm$REF_AREA %in% receptores & cm$SEX == "_T", ]
        u5 <- lapply(split(cm, cm$REF_AREA), function(z) {
            z <- z[order(z$TIME_PERIOD), ]
            stats::setNames(as.list(round(z$OBS_VALUE, 1)), z$TIME_PERIOD)
        })
        hd <- utils::read.csv(
            file.path(
                base, "undp", "HDR25_Composite_indices_complete_time_series.csv"
            ),
            stringsAsFactors = FALSE, fileEncoding = "latin1",
            check.names = FALSE
        )
        hcols <- grep("^hdi_[0-9]{4}$", names(hd), value = TRUE)
        idh <- function(iso) {
            z <- hd[hd$iso3 == iso, hcols, drop = FALSE]
            if (!nrow(z)) return(NULL)
            v <- suppressWarnings(as.numeric(unlist(z[1, ])))
            names(v) <- sub("hdi_", "", hcols)
            v <- v[!is.na(v) & as.integer(names(v)) >= 1995]
            as.list(round(v, 3))
        }
        idh_l <- stats::setNames(
            lapply(c(receptores, "ZZB.HHD", "ZZC.MHD", "ZZK.WORLD"), idh),
            c(receptores, "ZZB.HHD", "ZZC.MHD", "ZZK.WORLD")
        )
        idh_l <- Filter(Negate(is.null), idh_l)

        # --- 4) Gasto público total (TE, gov_10a_main, S13, M€): llega a 2025
        # cuando la COFOG (gov_10a_exp) aún no tiene ese año ---
        jm <- jsonlite::fromJSON(
            file.path(base, "eurostat", "gasto_economico_es.json"),
            simplifyVector = FALSE
        )
        tm2 <- names(
            unlist(jm$dimension$time$category$index)
        )[order(unlist(jm$dimension$time$category$index))]
        nai <- names(
            unlist(jm$dimension$na_item$category$index)
        )[order(unlist(jm$dimension$na_item$category$index))]
        te <- list()
        for (t in tm2[as.integer(tm2) >= 2000]) {
            x <- jm$value[[as.character(
                (match("TE", nai) - 1L) * length(tm2) + (match(t, tm2) - 1L)
            )]]
            if (!is.null(x)) te[[t]] <- x
        }

        out <- list(
            generado = format(Sys.time(), "%Y-%m-%d %H:%M"),
            autoria = "regla:cooperacion-contexto-v1", cajas = cajas_out,
            anios = anios, gasto_total = te, ligamiento = ligamiento, pma = pma,
            receptores = as.list(receptores), u5mr = u5, idh = idh_l,
            fuentes = list(
                cofog = list(
                    n = "Eurostat gov_10a_exp (COFOG, AAPP S13, M€)",
                    f = "fuentes/COOPERACION/eurostat/cofog_nivel2_es.json"
                ),
                ligamiento = list(
                    n = "OCDE CAD, DAC7B (compromisos bilaterales)",
                    f = "fuentes/COOPERACION/oecd/dac7b_esp.csv"
                ),
                pma = list(
                    n = "OCDE CAD, DAC2a (desembolsos, USD corrientes)",
                    f = "fuentes/COOPERACION/oecd/dac2a_esp.csv"
                ),
                u5mr = list(
                    n = "UN IGME vía UNICEF SDMX (CME)",
                    f = "fuentes/COOPERACION/unicef/cme_u5mr_receptores.csv"
                ),
                idh = list(
                    n = "PNUD, HDR 2025 (series IDH 1990-2023)",
                    f = paste0("fuentes/COOPERACION/undp/HDR25_Composite_indic",
                                "es_complete_time_series.csv")
                )
            ),
            hashes = lapply(
                list(
                    cofog = "eurostat/cofog_nivel2_es.json",
                    ligamiento = "oecd/dac7b_esp.csv",
                    u5mr = "unicef/cme_u5mr_receptores.csv",
                    idh = paste0("undp/HDR25_Composite_indices_complete_time_s",
                                  "eries.csv")
                ),
                function(f) unname(.coop_sha(file.path(base, f)))
            )
        )
        out$hashes$gasto_total <- unname(
            .coop_sha(file.path(base, "eurostat", "gasto_economico_es.json"))
        )
        jsonlite::write_json(
            out, file.path(dir, "cooperacion_contexto.json"),
            auto_unbox = TRUE, null = "null", na = "null", digits = NA
        )
        message(
            "cooperacion_contexto: ", length(anios), " años COFOG, ",
            length(ligamiento), " DAC7B, ", length(pma), " PMA, ", length(u5),
            " receptores"
        )
        invisible(out)
    }
