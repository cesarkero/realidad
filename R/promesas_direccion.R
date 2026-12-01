# =============================================================================
# promesas_direccion.R  —  «reducir / bajar X» sin cifra frente a una serie
# oficial (regla:promesa-direccion-v1)
#
# Recall de «no medible»: hay promesas de
# programas de Gobierno que dicen el sentido («reducir la inflación», «reducir
# la deuda pública», «reducir el abandono escolar»), no la cifra. Se miden con
# la serie oficial (Eurostat, archivada con sha256 en el acervo) entre el último
# año completo antes del periodo de gobierno y el último año completo dentro de
# él. Cumplida: la serie se mueve en el sentido prometido más del umbral;
# incumplida: se mueve en sentido contrario más del umbral; entre medias,
# vencida. NO atribuye causalidad: dice lo que hizo la serie durante el periodo
# de gobierno, no que el Gobierno lo causara. Sin verificar. Indicadores:
# inflación (IPCA), deuda pública y déficit (% del PIB), abandono escolar
# temprano, paro, pobreza o exclusión (AROPE).
# =============================================================================

.DIR_IND <- list(
    inflacion = list(
        pat = paste0("(?:reducir|reduciremos|bajar|bajaremos|disminuir|",
                      "rebajar)\\w*\\b[^.;]{0,25}\\binflaci[o\\x{00f3}]n"),
                          sentido = -1,
        cod = "prc_hicp_aind",
        q = "geo=ES&coicop=CP00&unit=RCH_A_AVG&sinceTimePeriod=1990", signo = 1,
        filtro = NULL,
        titulo = paste0("Eurostat: inflación (IPCA, media anual), España ",
            "(prc_hicp_aind)"), unidad = "%"),
    deuda = list(
        pat = paste0("(?:reducir|reduciremos|disminuir|rebajar|",
                      "bajar)\\w*\\b[^.;]{0,35}\\b(?:deuda\\s+p[u\\x{00fa}]bli",
                      "ca|endeudamiento\\s+p[u\\x{00fa}]blico|",
                      "endeudamiento\\s+del\\s+estado|",
                      "la\\s+deuda\\b(?!\\s+(?:de|exterior|privada|externa)))"),
                          sentido = -1,
        cod = "gov_10dd_edpt1",
        q = "geo=ES&sector=S13&na_item=GD&unit=PC_GDP&sinceTimePeriod=1990",
        signo = 1, filtro = NULL,
        titulo = paste0("Eurostat: deuda de las administraciones públicas, % ",
            "del PIB, España (gov_10dd_edpt1)"), unidad = "% del PIB"),
    deficit = list(
        pat = paste0("(?:reducir|reduciremos|eliminar|eliminaremos|corregir|",
                      "rebajar|disminuir)\\w*\\b[^.;]{0,",
                      "25}\\bd[e\\x{00e9}]ficit(?:\\s+p[u\\x{00fa}]blico)?(?!",
                      "\\s+(?:de|comercial|energ|tarifa|exterior|democr|",
                      "h[i\\x{00ed}]dr|habit|social|estructural))"),
                          sentido = -1,
        cod = "gov_10dd_edpt1",
        q = "geo=ES&sector=S13&na_item=B9&unit=PC_GDP&sinceTimePeriod=1990",
        signo = -1, filtro = NULL,
        titulo = paste0("Eurostat: déficit de las administraciones públicas ",
            "(capacidad/necesidad de financiación cambiada de signo), % del ",
            "PIB, España (gov_10dd_edpt1)"), unidad = "% del PIB"),
    abandono = list(
        pat = paste0("(?:reducir|reduciremos|disminuir|rebajar|",
                      "bajar)\\w*\\b[^.;]{0,30}\\babandono\\s+(?:escolar|",
                      "educativo|temprano)"), sentido = -1,
        cod = "edat_lfse_14", q = "geo=ES&sex=T&sinceTimePeriod=1990",
        signo = 1, filtro = list(wstatus = "POP", age = "Y18-24"),
        titulo = paste0("Eurostat: abandono temprano de la educación y la ",
            "formación, 18-24 años, España (edat_lfse_14)"), unidad = "%"),
    paro = list(
        pat = paste0("(?:reducir|reduciremos|bajar|bajaremos|disminuir|",
                      "rebajar)\\w*\\b[^.;]{0,25}\\b(?:paro|",
                      "desempleo)\\b(?!\\s+(?:juvenil|de\\s+larga|femenino|",
                      "entre|de\\s+los\\s+j))"), sentido = -1,
        cod = "une_rt_a",
        q = "geo=ES&age=Y15-74&sex=T&unit=PC_ACT&sinceTimePeriod=1990",
        signo = 1, filtro = NULL,
        titulo = "Eurostat: tasa de paro, 15-74 años, España (une_rt_a)",
        unidad = "%"),
    pobreza = list(
        pat = paste0("(?:reducir|reduciremos|disminuir|rebajar|",
                      "bajar)\\w*\\b[^.;]{0,25}\\b(?:pobreza|",
                      "exclusi[o\\x{00f3}]n\\s+social)(?!\\s+(?:infantil|",
                      "energ|laboral|severa))"), sentido = -1,
        cod = "ilc_peps01n",
        q = "geo=ES&age=TOTAL&sex=T&unit=PC&sinceTimePeriod=2003", signo = 1,
        filtro = NULL,
        titulo = paste0("Eurostat: población en riesgo de pobreza o exclusión ",
            "(AROPE), España (ilc_peps01n)"), unidad = "%"))

#' Promesas de sentido («reducir X») frente a la serie oficial
#' @export
promesas_desenlace_direccion <- function(con, hoy = format(Sys.Date()),
    gob = programas_gobiernos(con), nopaso = NULL) {
    regla <- "regla:promesa-direccion-v1"
    p <- DBI::dbGetQuery(con,
        paste0("SELECT q.id, q.frase, e.legislatura, e.siglas FROM ",
            "programa_promesa q JOIN programa_electoral e ON e.id = ",
            "q.programa_id"))
    p$frase <- gsub("[[:space:]]+", " ", p$frase)
    p <- p[nchar(p$frase) <= 300 & !grepl("\\d|diferencial", p$frase), ]
    ser <- lapply(names(.DIR_IND), function(n) {
        z <- .DIR_IND[[n]]
        Sys.sleep(1)
        r <- tryCatch(.c2_eurostat(con, z$cod, z$q, z$titulo,
            paste0("Eurostat ", z$cod)), error = function(e) NULL)
        if (is.null(r)) return(NULL)
        d <- r$d
        if (!is.null(z$filtro)) for (k in names(z$filtro)) d <- d[d[[k]] ==
            z$filtro[[k]], ]
        list(v = stats::setNames(z$signo * d$valor, d$time), doc = r$doc)
    })
    names(ser) <- names(.DIR_IND)
    out <- list()
    for (n in names(.DIR_IND)) {
        z <- .DIR_IND[[n]]
        s <- ser[[n]]
        if (is.null(s)) next
        hit <- grepl(paste0("(*UCP)(?i)", z$pat), p$frase, perl = TRUE)
        for (i in which(hit)) {
            if (!is.null(nopaso) && p$id[i] %in% nopaso) next
            g <- gob[gob$legislatura == p$legislatura[i] &
                gob$siglas == p$siglas[i] & !is.na(gob$desde), ]
            if (!nrow(g)) next
            desde <- min(g$desde)
            hasta <- max(g$hasta)
            abierto <- is.na(hasta) || hasta >= hoy
            yd <- as.integer(substr(desde, 1, 4))
            md <- as.integer(substr(desde, 6, 7))
            yb <- if (md <= 6) yd - 1L else yd
            if (abierto) { d <- "en_plazo"
                m <- sprintf("%s · periodo de gobierno abierto (desde %s)",
                    regla, desde)
                e <- NULL }
            else {
                yh <- as.integer(substr(hasta, 1, 4))
                mh <- as.integer(substr(hasta, 6, 7))
                ye <- if (mh >= 6) yh else yh - 1L
                # sin dato del año anterior: el año de inicio
                if (!as.character(yb) %in% names(s$v)) yb <- yd
                if (!all(c(as.character(yb), as.character(ye)) %in%
                    names(s$v)) || ye <= yb) next
                v0 <- unname(s$v[as.character(yb)])
                v1 <- unname(s$v[as.character(ye)])
                dl <- v1 - v0
                umbral <- max(if (n == "inflacion") 0.5 else 0.3,
                    0.05 * abs(v0))
                moved <- if (abs(dl) < umbral) 0 else sign(dl)
                f <- function(x) sub("\\.", ",",
                    format(round(x, 1), nsmall = 1))
                if (moved == z$sentido) d <- "cumplida" else if (moved ==
                    -z$sentido) d <- "incumplida" else d <- "vencida"
                m <- sprintf(
                    paste0("%s · %s: %s %s en %d (año anterior al Gobierno) y ",
                        "%s %s en %d (último año completo de gobierno, %s a ",
                        "%s): %s. Dice lo que hizo la serie durante el ",
                        "periodo, sin atribuir causalidad"), regla, z$titulo,
                    f(abs(v0)), z$unidad, yb, f(abs(v1)), z$unidad, ye, desde,
                    hasta, if (d == "cumplida")
                        "se movió en el sentido prometido" else if (d ==
                        "incumplida") "se movió en sentido contrario" else
                        sprintf("variación inferior al umbral (%s)", f(umbral)))
            }
            out[[length(out) + 1]] <- data.frame(id = p$id[i],
                tipo = "cuantitativa", regla = regla, desenlace = d, motivo = m,
                ev_id = s$doc, ev_titulo = z$titulo,
                ev_fecha = as.character(if (abierto) NA else ye),
                ev_url = NA_character_, indicador = n, stringsAsFactors = FALSE)
        }
    }
    r <- do.call(rbind, out)
    if (!is.null(r)) r <- r[!duplicated(r$id), ]
    r
}
