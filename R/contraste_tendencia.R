# =============================================================================
# contraste_tendencia.R  —  Tendencia y relativo de los contrastes ya resueltos
# (2026-12-21, contraste; regla:tendencia-v1)
#
# «Siempre relativo y en el tiempo» (CLAUDE.md, regla:relativo-v1): un contraste
# completo lleva el valor oficial, la tendencia (serie de varios años, con 2008
# y 2020 como rupturas, `cifra_rupturas()`) y el valor relativo según el
# indicador. Las reglas viejas solo escribían una fila mínima. Este paso, que va
# el último de `contrastes_oficiales()` (las reglas reescriben sus filas),
# rellena en la fila de `contraste_cifra`, SIN tocar el veredicto, solo con
# series ya archivadas con sha256 y sin API:
#
#   IPC (ipc-v3/v4)         tendencia: tasa anual de diciembre; relativo: ya es
#                           una tasa (se marca en la nota)
#   afiliación (v2/v3)      tendencia: afiliados medios de cada diciembre;
#                           relativo: afiliados por habitante (INE, ECP)
#   SMI (v3/v4)             tendencia: euros/mes de cada año (BOE); relativo:
#                           variación en euros constantes (IPC) desde 2008
#   Euríbor (bce-euribor)   tendencia: media anual; relativo: ya es una tasa
#
# Lo que no entra aquí (padrón municipal, EPA, tipos del BOE, vivienda…) sigue
# como contraste incompleto. Una fila ya completa o con otra tendencia no se
# toca. La nota termina con «[regla:tendencia-v1]» y, si el indicador es una
# tasa, con «[relativo: tasa]».
# =============================================================================

.TD_AUTORES <- c(
    ipc = "regla:ipc-v3|regla:ipc-v4",
    afil = "regla:afiliacion-v2|regla:afiliacion-v3",
    smi = "regla:smi-v3|regla:smi-v4",
    eur = "regla:bce-euribor-v1"
)

# último archivo válido de una serie archivada (por título)
.td_archivo <- function(con, like) {
    d <- DBI::dbGetQuery(con, paste0("SELECT f.ruta_archivo FROM ",
        "acervo_documento d JOIN fuente f ON f.id = d.fuente_id WHERE ",
        "d.titulo LIKE ? ORDER BY d.creado_en DESC LIMIT 12"),
        params = list(like))$ruta_archivo
    ok <- !is.na(d) & file.exists(d) & file.size(d) > 0
    if (!any(ok)) stop("sin copia archivada de «", like, "»", call. = FALSE)
    d[ok][1]
}

.td_ipc <- function(con) {
    t <- utils::read.csv2(.td_archivo(con, "IPC: tasa de variación del índice general%"),
        encoding = "UTF-8", stringsAsFactors = FALSE, check.names = FALSE)
    names(t) <- c("tipo", "grupo", "periodo", "valor")
    t <- t[t$grupo == "Índice general" & t$tipo == "Variación anual", ]
    v <- stats::setNames(as.numeric(sub(",", ".", t$valor)), t$periodo)
    dic <- v[grepl("M12$", names(v))]
    names(dic) <- substr(names(dic), 1, 4)
    dic <- dic[as.integer(names(dic)) >= 2007]
    dic[order(names(dic))]
}

.td_afiliados <- function(con) {
    ruta <- .td_archivo(con, "Afiliados medios en alta por regímenes%")
    d <- as.data.frame(readxl::read_excel(ruta, col_names = FALSE,
        .name_repair = "minimal"))
    jt <- which(trimws(unlist(d[2, ])) == "TOTAL SISTEMA")
    f <- grepl(paste0("^(", paste(names(.MESES), collapse = "|"),
        ") \\d{4}$"), tolower(trimws(d[[1]])))
    per <- tolower(trimws(d[[1]][f]))
    x <- stats::setNames(as.numeric(d[[jt]][f]), sprintf("%sM%02d",
        sub(".* ", "", per), .MESES[sub(" .*", "", per)]))
    x[!is.na(x)]
}

.td_euribor <- function(con) {
    t <- utils::read.csv(.td_archivo(con, "BCE: Euríbor a 1 año, media mensual%"),
        stringsAsFactors = FALSE)
    m <- tapply(as.numeric(t$OBS_VALUE), substr(t$TIME_PERIOD, 1, 4), mean)
    m[as.integer(names(m)) >= 2015]
}

.td_num <- function(x) as.numeric(sub(",", ".", gsub("\\.(?=\\d{3})", "", x,
    perl = TRUE)))

# periodo «2026M10» o «2026-10» de una nota
.td_per <- function(x) {
    p <- regmatches(x, regexpr("\\b20\\d\\d(M|-)\\d\\d\\b", x))
    if (length(p)) sub("-", "M", p) else NA_character_
}

#' Añadir tendencia y relativo a los contrastes resueltos que no los tienen
#'
#' @param con conexión a la base.
#' @param seco TRUE: solo cuenta lo que cambiaría.
#' @return data.frame con las filas tocadas por familia (invisible).
#' @export
contraste_tendencia_anotar <- function(con, seco = FALSE) {
    r <- DBI::dbGetQuery(con, paste0("SELECT id, autor, veredicto, porque, ",
        "valor_oficial, serie, unidad FROM contraste_cifra WHERE veredicto IN ",
        "('coincide', 'no_coincide', 'otra_magnitud') AND (tendencia IS NULL ",
        "OR tendencia = '')"))
    fam <- vapply(r$autor, function(a) {
        k <- names(.TD_AUTORES)[vapply(.TD_AUTORES, function(p)
            grepl(paste0("^(", p, ")$"), a), TRUE)]
        if (length(k)) k[1] else NA_character_
    }, "")
    r$fam <- fam
    r <- r[!is.na(r$fam), ]
    if (!nrow(r)) return(invisible(r))
    den <- tryCatch(relativo_denominadores(con, "Nacional", desde = 2002),
        error = function(e) NULL)
    tocadas <- r[0, ]
    sf <- function(x) format(round(x, 1), decimal.mark = ",")
    for (f in unique(r$fam)) {
        z <- r[r$fam == f, ]
        s <- tryCatch(switch(f, ipc = .td_ipc(con), afil = .td_afiliados(con),
            smi = {
                m <- utils::read.csv(file.path(.raiz(),
                    "modelo/contraste/smi_boe.csv"), stringsAsFactors = FALSE)
                stats::setNames(m$euros_mes, m$anio)
            }, eur = .td_euribor(con)), error = function(e) {
            message("Tendencia ", f, ": ", conditionMessage(e))
            NULL
        })
        if (is.null(s)) next
        ultimo <- utils::tail(s, 1)
        # tendencia: anual (diciembre) hasta el último dato; en afiliación,
        # el diciembre de cada año y el último mes publicado
        tend <- if (f == "afil") {
            y <- 2007:max(as.integer(substr(names(s), 1, 4)))
            v <- vapply(y, function(a) {
                k <- paste0(a, "M12")
                if (k %in% names(s)) s[[k]] else NA_real_
            }, 0)
            v <- stats::setNames(v, y)
            v <- v[!is.na(v)]
            c(v, stats::setNames(ultimo, names(ultimo)))
        } else s
        for (i in seq_len(nrow(z))) {
            p <- z$porque[i]
            if (grepl("regla:tendencia-v1", p, fixed = TRUE)) next
            per <- .td_per(p)
            of <- z$valor_oficial[i]
            rel <- NA_real_
            col <- NULL
            nota <- NULL
            if (f == "ipc") {
                if (is.na(of)) {
                    m <- regmatches(p, regexpr("publica [0-9,.]+ %", p))
                    if (length(m)) of <- .td_num(gsub("[^0-9,.]", "", m))
                }
                nota <- paste0("Tendencia: tasa anual de diciembre ",
                    names(tend)[1], "-", utils::tail(names(tend), 1),
                    " (INE, tabla 76134); 2008 y 2020 son rupturas. [relativo: ",
                    "tasa]")
            } else if (f == "eur") {
                if (is.na(of)) {
                    m <- regmatches(p, regexpr("[0-9]+,[0-9]+ %\\.?$|[0-9]+,[0-9]+ %",
                        p))
                    if (length(m)) of <- .td_num(sub(" %.*", "", m))
                }
                nota <- paste0("Tendencia: media anual del Euríbor a 12 meses ",
                    names(tend)[1], "-", utils::tail(names(tend), 1),
                    " (BCE); 2020-2021 son tipos negativos, 2022 el salto. ",
                    "[relativo: tasa]")
            } else if (f == "afil") {
                if (is.na(of)) {
                    m <- regmatches(p, regexpr("[0-9]{1,3}(\\.[0-9]{3})+ afiliados",
                        p))
                    if (length(m)) of <- .td_num(sub(" afiliados", "", m))
                }
                anio <- if (!is.na(per)) as.integer(substr(per, 1, 4)) else NA
                h <- if (!is.null(den) && !is.na(anio))
                    den$habitantes[den$anyo == anio] else numeric(0)
                if (!is.na(of) && of > 1e6 && length(h) && is.finite(h)) {
                    rel <- round(of / h, 4)
                    col <- "por_habitante"
                }
                nota <- paste0("Tendencia: afiliados medios de cada diciembre ",
                    names(tend)[1], "-", utils::tail(names(tend), 1),
                    " (Seguridad Social); 2008 y 2020 son rupturas.",
                    if (!is.na(rel)) sprintf(paste0(" Relativo: %s afiliados ",
                        "por cada 100 habitantes en %d (INE, ECP)."),
                        sf(100 * rel), anio) else "")
            } else if (f == "smi") {
                if (is.na(of)) {
                    m <- regmatches(p, regexpr("SMI de [0-9]{4} en [0-9.,]+",
                        p))
                    if (length(m)) of <- .td_num(sub(".* en ", "", m))
                }
                if (is.na(of)) {
                    m <- regmatches(p, regexpr("frase: [0-9,]+ %", p))
                    if (length(m)) of <- .td_num(gsub("[^0-9,]", "", m))
                }
                a1 <- suppressWarnings(as.integer(sub(".*SMI de ([0-9]{4}).*",
                    "\\1", p)))
                if (!grepl("SMI de [0-9]{4}", p)) a1 <- max(as.integer(names(s)))
                if (!is.null(den) && a1 %in% den$anyo && "2008" %in% names(s)) {
                    real <- function(y) s[[as.character(y)]] *
                        den$ipc[den$anyo == 2025] / den$ipc[den$anyo == y]
                    if (a1 %in% as.integer(names(s))) {
                        rel <- round(100 * (real(a1) / real(2008) - 1), 1)
                        col <- "constantes_pct"
                    }
                }
                nota <- paste0("Tendencia: SMI en euros/mes de cada año ",
                    names(tend)[1], "-", utils::tail(names(tend), 1),
                    " (BOE, 14 pagas); 2008 y 2020 son rupturas.",
                    if (!is.na(rel)) sprintf(paste0(" Relativo: en euros ",
                        "constantes de 2025 (IPC del INE) el SMI de %d es un ",
                        "%s %% %s que el de 2008."), a1, sf(abs(rel)),
                        if (rel >= 0) "mayor" else "menor") else "")
            }
            tocadas <- rbind(tocadas, z[i, ])
            if (seco) next
            DBI::dbExecute(con, paste0("UPDATE contraste_cifra SET tendencia ",
                "= ?, valor_inicio = ?, valor_fin = ?, serie = COALESCE(NULLIF(",
                "serie, ''), ?), valor_oficial = COALESCE(valor_oficial, ?), ",
                if (!is.null(col)) paste0(col, " = ?, ") else "",
                "porque = ? WHERE id = ?"),
                params = c(list(cifra_tendencia(tend, 4), unname(tend[[1]]),
                    unname(utils::tail(tend, 1)[[1]]),
                    c(ipc = "ine_ipc", afil = "seg_afiliacion", smi = "boe_smi",
                        eur = "bce_euribor")[[f]],
                    if (is.na(of)) NA_real_ else of),
                    if (!is.null(col)) list(rel) else NULL,
                    list(paste(sub("\\s+$", "", p), nota, "[regla:tendencia-v1]"),
                        z$id[i])))
        }
    }
    message(sprintf("Tendencia y relativo: %d filas %s (%s)", nrow(tocadas),
        if (seco) "que cambiarían" else "completadas",
        paste(names(table(tocadas$fam)), table(tocadas$fam), collapse = ", ")))
    invisible(tocadas)
}
