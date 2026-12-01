# =============================================================================
# contraste_vut.R  —  INE: Viviendas turísticas en España (estadística
#                     experimental, operación VTE, tablas 39364 y 39365)
# (notas/plan_cifras.md). Regla fija y pública, sin modelo de lenguaje.
#
# Serie nacional de viviendas turísticas (publicadas en los portales de
# alquiler) y su peso sobre las viviendas censadas, con cortes de febrero, mayo,
# agosto y noviembre desde agosto de 2020. API Tempus del INE (servicios.ine.es,
# sin robots.txt, pausa de 3 s, User-Agent del proyecto). Es una estadística
# EXPERIMENTAL (datos de anuncios, no de registros): la nota lo dice siempre.
#   contraste_vut()  regla:ine-vut-v1  «hay 340.000 pisos turísticos», «el pico
#                                      fue en 2024 con 403.000», «ha caído un 13
#                                      % desde mayo»
# Solo total nacional: con territorio (comunidad, provincia, municipio) no se
# contrasta (tablas por territorio sin conector).
# =============================================================================

.vut_datos <- function(con) {
    a <- .cd_ine(con, 39364, 40,
                 paste0("INE, Viviendas turísticas en España (estadística ",
                        "experimental): viviendas, plazas y plazas por ",
                        "vivienda, total nacional, CCAA y provincias (tabla ",
                        "39364)"), "Viviendas turísticas (INE)")
    b <- .cd_ine(con, 39365, 40,
                 paste0("INE, Viviendas turísticas en España (estadística ",
                        "experimental): porcentaje sobre el total de ",
                        "viviendas censadas (tabla 39365)"),
                            "Viviendas turísticas (INE)")
    v <- a$s$VTE71; v$fecha <- as.Date(sprintf("%d-%02d-15", v$anyo, v$per))
    v <- v[order(v$fecha), ]
    pc <- b$s$VTE287
    pc$fecha <- as.Date(sprintf("%d-%02d-15", pc$anyo, pc$per))
    v$pct_censadas <- pc$valor[match(v$fecha, pc$fecha)]
    list(v = v, doc = a$doc, doc_pct = b$doc)
}

#' Contrastar el número de viviendas turísticas con el INE (estadística
#' experimental)
#' @export
contraste_vut <- function(con, autor = "regla:ine-vut-v1") {
    S <- .vut_datos(con); v <- S$v; .cd_reset(con, autor)
    cand <- .cd_cand(con,
                     paste0("viviendas tur[íi]sticas|pisos ",
                            "tur[íi]sticos|apartamentos ",
                            "tur[íi]sticos|alquiler tur[íi]stico|viviendas de ",
                            "uso tur[íi]stico|alojamientos tur[íi]sticos"),
                                cifra = "\\d", ctx = FALSE)
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    f0 <- function(x) .c2_fmt(x, 0); f1 <- function(x) .c2_fmt(x, 1)
    mes <- c(febrero = 2, mayo = 5, agosto = 8, verano = 8, noviembre = 11)
    for (k in seq_len(nrow(cand))) {
        x <- cand$literal[k]; xl <- .c2_num_palabra(tolower(x))
        em <- as.Date(cand$emision[k]); ye <- as.integer(format(em, "%Y"))
        if (grepl(.C2_ENCUESTA, xl, perl = TRUE) ||
            grepl(.C2_PROMESA, xl, perl = TRUE) || .cd_fut(xl) ||
            grepl(.C2_TERR, xl, perl = TRUE) ||
            grepl(paste0("islas?\\b|barrio|distrito|zona|centro|manzana|calle|",
                         "iva|impuesto|multa|ordenanza|plazas|hoteles|hotel|",
                         "precio|alquiler de|alquileres|euros|%.*%"), xl,
                             perl = TRUE) ||
            grepl(paste0("ilegal|ileg|sin licencia|clandest|prohib|revoc|",
                         "bloqueo|anuncios|portal|airbnb|booking|retirad|",
                         "eliminad|cerrad|dados de baja|inspecci|expediente"),
                             xl,
                             perl = TRUE)) { n[["sin_regla"]] <-
                             n[["sin_regla"]] + 1L; next }
        # «en Málaga…» (nombre propio) = territorio
        if (!grepl(paste0("espa[ñn]a|en el pa[íi]s|a nivel ",
                          "nacional|nacional|en todo el pa[íi]s|disponibles"),
                              xl) &&
                              grepl("\\ben\\s+[A-ZÁÉÍÓÚ]",
                                    x)) { n[["sin_regla"]] <- n[["sin_regla"]] +
                                    1L; next }
        q <- Filter(function(z) z$kind %in% c("cnt", "bare") && z$v >= 1e4,
                    .c2_qty(xl)); p <- .cd_pcts(xl)
        # último corte publicado y no muy antiguo
        disponibles <- v[v$fecha <= em & v$fecha >= em - 300, ]
        yy <- .rt_anios(xl, em)
        ult <- if (nrow(disponibles)) disponibles[nrow(disponibles), ] else NULL
        if (length(q) == 1 && !length(p)) {
            q1 <- q[[1]]
            pico <- grepl("pico|m[áa]ximo|r[ée]cord|m[áa]s alto", xl)
            fila <- if (pico) v[which.max(v$valor), ] else if (length(yy) == 1)
                v[v$anyo == yy, ] else if (!is.null(ult)) ult else NULL
            if (is.null(fila) ||
                !nrow(fila)) { n[["sin_regla"]] <- n[["sin_regla"]] + 1L; next }
            oks <- vapply(seq_len(nrow(fila)),
                          function(i) .c2_ok_qty(q1, fila$valor[i])$ok &&
                          (identical(q1$rel, "=") ||
                           abs(fila$valor[i] / q1$v - 1) <= .35), NA)
            if (!any(oks)) { n[["no_coincide"]] <- n[["no_coincide"]] + 1L
                             next }
            j <- which(oks)[1]; r <- fila[j, ]
            cual <- if (pico) "máximo de la serie" else if (length(yy) == 1)
            sprintf("corte de %s",
                    format(r$fecha,
                           "%m/%Y")) else sprintf("último corte publicado (%s)",
                                                  format(r$fecha, "%m/%Y"))
            dicho <- q1$v; unidad <- "viviendas"; cifra <- q1$cif
            oficial <- r$valor; vi <- v$valor[1]; vf <- r$valor
            texto <-
                sprintf(paste0("%s viviendas turísticas en España (%s) frente ",
                               "a %s dichas; tolerancia ±%s (criterio común)"),
                                   f0(r$valor), cual, f0(q1$v),
                                   f0(.c2_ok_qty(q1, r$valor)$tol))
            per <- format(r$fecha, "%Y-%m")
        } else if (length(p) == 1 && !length(q)) {
            p1 <- p[[1]]
            mm <- regmatches(xl,
                             regexec(paste0("desde (?:el )?(mayo|agosto|",
                                            "febrero|noviembre|verano)"), xl,
                                                perl = TRUE))[[1]]
            neg <- grepl("ca[íi]d|descen|baj|reduc|disminu|menos|pierd", xl)
            pos <- grepl("aument|sub[ií]|crec|incrementa", xl)
            if (length(mm) != 2 || neg == pos ||
                is.null(ult)) { n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                                next }
            y0 <- if (mes[[mm[2]]] > as.integer(format(ult$fecha,
                "%m"))) ult$anyo - 1L else ult$anyo
                r0 <- v[v$anyo == y0 & v$per == mes[[mm[2]]], ]
            if (!nrow(r0) ||
                r0$fecha >= ult$fecha) { n[["sin_regla"]] <- n[["sin_regla"]] +
                1L; next }
            obs <- 100 * (ult$valor / r0$valor - 1)
            obs <- if (neg) -obs else obs
            ok <- .cd_ok_pct(p1, obs, mult = 2)
            if (!ok) { n[["no_coincide"]] <- n[["no_coincide"]] + 1L; next }
            dicho <- p1$v; unidad <- "%"; cifra <- paste0(p1$cif, " %")
            oficial <- round(100 * (ult$valor / r0$valor - 1), 1)
            vi <- r0$valor; vf <- ult$valor; r <- ult
            texto <-
                sprintf(paste0("%s viviendas turísticas (%s) → %s (%s): %s ",
                               "%%; tolerancia ±%s puntos (×2)"), f0(r0$valor),
                                   format(r0$fecha, "%m/%Y"), f0(ult$valor),
                                   format(ult$fecha, "%m/%Y"), f1(oficial),
                                   if (p1$dec) "0,2" else "1")
            per <- sprintf("%s→%s", format(r0$fecha, "%Y-%m"),
                           format(ult$fecha, "%Y-%m"))
        } else { n[["sin_regla"]] <- n[["sin_regla"]] + 1L; next }
        habs <- NA
        tend <- cifra_tendencia(stats::setNames(v$valor,
                                                format(v$fecha, "%Y-%m")), 0)
        nota <-
            sprintf(paste0("Dice %s sobre viviendas turísticas en España. ",
                           "INE, Viviendas turísticas en España (estadística ",
                           "EXPERIMENTAL: viviendas anunciadas en portales, ",
                           "cortes de feb., may., ago. y nov.): %s. En ",
                           "relativo: %s %% de las viviendas censadas en el ",
                           "último corte (%s %% en %s). Mide anuncios, no ",
                           "licencias ni viviendas legales; una vivienda con ",
                           "varios anuncios cuenta una vez. Contraste por ",
                           "regla, sin verificar por una persona."),
                        cifra, texto, f1(r$pct_censadas), f1(v$pct_censadas[1]),
                            format(v$fecha[1], "%m/%Y"))
        filas <- list(list(cifra_dicha = cifra, valor_dicho = dicho,
                           unidad = unidad,
                           magnitud = "viviendas turísticas en España",
                           periodo_dicho = if (length(yy) == 1)
                           as.character(yy) else NA, serie = "ine_vut",
                           medida = paste0("INE, viviendas turísticas, total ",
                                           "nacional (estadística ",
                                           "experimental, tabla 39364)"),
                                               periodo = per,
                                               valor_oficial = oficial,
                                               valor_inicio = vi,
                                               valor_fin = vf,
                                               pct_pib_inicio = NA,
                                               tendencia = tend,
                           veredicto = "coincide", seguridad = "media",
                               porque = sprintf(paste0("La cifra dicha encaja ",
                                                       "con la serie ",
                                                       "experimental del INE ",
                                                       "(%s). Pico en agosto ",
                                                       "de 2024 (403.267) y ",
                                                       "descenso desde ",
                                                       "entonces; la serie ",
                                                       "solo empieza en ",
                                                       "agosto de 2020 ",
                                                       "(covid: base baja)."),
                                                           format(r$fecha,
                                                           "%m/%Y")),
                                                       documento_id = S$doc))
        .cd_w(con, cand$id[k], "coincide", S$doc, nota, autor, "ine-vut", x,
              cifras = filas)
        n[["coincide"]] <- n[["coincide"]] + 1L
    }
    message(sprintf(paste0("INE, viviendas turísticas: %d frases · %d ",
                           "coinciden · %d no coinciden (no escritas) · %d ",
                           "sin regla"), nrow(cand), n[["coincide"]],
                               n[["no_coincide"]], n[["sin_regla"]]))
    invisible(n)
}
