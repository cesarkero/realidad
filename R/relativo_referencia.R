# =============================================================================
# relativo_referencia.R  —  referencia del mismo periodo para separar política
# de ciclo (regla:relativo-v1)
#
# «Redujo un 44 % el gasto en infraestructuras de 2009 a 2022» no se puede
# juzgar solo: entre 2009 y 2022 el gasto del conjunto de las comunidades
# autónomas cayó mucho más (crisis de 2008, consolidación fiscal, covid). Esta
# regla toma la variación porcentual de gasto o inversión que dice una frase,
# averigua el periodo (años explícitos o mandato de
# modelo/contraste/mandatos.csv) y lo compara con la serie oficial del conjunto
# en ese mismo periodo (Eurostat, COFOG: S1312 comunidades, S13 total):
# variación corriente y en euros constantes, % del PIB, por habitante, el aviso
# de los cortes de 2008 y 2020 (cifra_rupturas) y de año de partida en pico.
# Sin periodo, aplica regla:periodo-v1 (ventanas). No da veredicto: la
# referencia es otra magnitud (el conjunto, no la entidad).
#   Reglas públicas: modelo/contraste/referencias.csv (tema -> serie),
#   mandatos.csv (frase -> años).
# =============================================================================

.rr_csv <- function(f)
    utils::read.csv(
        file.path(.raiz(), "modelo/contraste", f), encoding = "UTF-8",
        stringsAsFactors = FALSE, na.strings = ""
    )

#' Variación porcentual de gasto o inversión en una frase: tema, signo, %,
#' periodo y ámbito (o NULL)
#' @export
relativo_variacion <- function(texto) {
    t <- tolower(texto)
    R <- .rr_csv("referencias.csv")
    pct <- regmatches(t, regexpr("\\d+([.,]\\d+)? ?%", t, perl = TRUE))
    if (!length(pct)) return(NULL)
    if (
        length(
            unlist(
                regmatches(t, gregexpr("\\d+([.,]\\d+)? ?%", t, perl = TRUE))
            )
        ) > 1) return(NULL)
    baja <- grepl(
        paste0(
            "redujo|recort[oó]|baj[oó]|disminuy|cay[oó]|reducci[oó]n|recorte|",
            "ha (reducido|recortado|bajado)"
        ),
        t, perl = TRUE
    )
    sube <- grepl(
        paste0(
            "aument[oó]|subi[oó]|increment[oó]|cre[cs]i[oó]|aumento|",
            "incremento|ha (aumentado|subido|incrementado)"
        ),
        t, perl = TRUE
    )
    if (baja == sube) return(NULL)
    pp <- regexpr("\\d+([.,]\\d+)? ?%", t, perl = TRUE)[1]
    # el tema debe estar junto a la cifra
    w <- substr(t, max(1, pp - 70), pp + 80)
    if (
        !grepl(
            paste0("\\b(gasto|inversi[oó]n|inversiones|presupuesto|",
                    "financiaci[oó]n)\\b"),
            w, perl = TRUE
        ) ||
            grepl(
                paste0(
                    "ciberataque|visitante|turista|precios?\\b|empresas e ",
                    "instituciones|votantes|compromiso|vamos a|promet|",
                    "objetivo|propuest|encuesta|barÃ³metro|bar[oó]metro"
                ),
                t, perl = TRUE
            )) return(NULL)
    k <- which(vapply(R$patron, function(p) grepl(p, t, perl = TRUE), TRUE))[1]
    if (is.na(k)) return(NULL)
    v <- as.numeric(sub(",", ".", gsub("[ %]", "", pct))) *
        (if (baja) -1 else 1)
    M <- .rr_csv("mandatos.csv")
    m <- which(vapply(M$patron, function(p) grepl(p, t, perl = TRUE), TRUE))[1]
    y <- as.integer(
        unlist(
            regmatches(
                t, gregexpr("\\b(19[89]\\d|20[0-3]\\d)\\b", t, perl = TRUE)
            )
        )
    )
    y <- unique(y)
    desde <- hasta <- NA_integer_
    fuente <- NA_character_
    sujeto <- NA_character_
    ambito <- NA_character_
    if (length(y) == 2) {
        desde <- min(y)
        hasta <- max(y)
        fuente <- "años explícitos"
    } else if (length(y) == 1 && grepl(paste0("\\b(desde|a partir de)( el)?( ",
            "a[ñn]o)? *(19|20)\\d\\d"), t, perl = TRUE)) {
        desde <- y
        hasta <- NA_integer_
        fuente <- "desde un año explícito hasta el último dato"
        ambito <- NA_character_
    } else if (is.na(m) && grepl(paste0("\\b(en )?(estos|los últimos|los ",
            "ultimos) (ocho|8) a[ñn]os\\b"), t, perl = TRUE)) {
        desde <- 2018L
        hasta <- NA_integer_
        fuente <- "mandato: Sánchez (estos ocho años)"
        sujeto <- "Sánchez"
        ambito <- "ESP"
    } else if (!is.na(m)) {
        desde <- as.integer(M$desde[m])
        hasta <- if (is.na(M$hasta[m])) NA_integer_ else as.integer(M$hasta[m])
        fuente <- paste0("mandato: ", M$sujeto[m])
        sujeto <- M$sujeto[m]
        ambito <- M$ambito[m]
    }
    if (is.na(ambito))
        ambito <- if (
            grepl(
                paste0(
                    "\\b(junta|xunta|generalitat|comunidad aut[oó]noma|",
                    "comunidad de madrid|gobierno (vasco|de canarias|de ",
                    "arag[oó]n|balear)|consejer[ií]a|autonom[ií]a)\\b"
                ),
                t, perl = TRUE
            )) "CCAA"
        else "ESP"
    # sin sujeto público: puede ser una entidad concreta
    if (
        ambito == "ESP" && is.na(sujeto) &&
            !grepl(
                paste0(
                    "gobierno|estado|ejecutivo|administraci|p[uú]blic|",
                    "espa[ñn]a|pa[ií]s|mandato|rajoy|zapatero|s[aá]nchez|aznar"
                ),
                t, perl = TRUE
            )) return(NULL)
    list(
        valor = v, tema = R$clave[k], desde = desde, hasta = hasta,
        periodo_fuente = fuente, ambito = ambito, sujeto = sujeto
    )
}

#' Serie de referencia Eurostat (S1312 comunidades, S13 total) archivada con
#' sha256
#' @return list(doc, y = vector con nombres de año)
#' @export
relativo_serie_ref <- function(con, clave, sector) {
    R <- .rr_csv("referencias.csv")
    r <- R[R$clave == clave, ]
    d <- .c2_eurostat(
        con, r$dataset,
        sprintf(
            "geo=ES&sector=%s&unit=MIO_EUR&%s&sinceTimePeriod=1995", sector,
            r$consulta
        ),
        sprintf(
            "Eurostat: %s de %s, millones de euros, España (%s, %s)",
            r$etiqueta, if (sector == "S1312")
                "las comunidades autónomas" else
                "las administraciones públicas",
            r$dataset, sector
        ),
        "Eurostat COFOG"
    )
    list(
        doc = d$doc, y = stats::setNames(d$d$valor, d$d$time),
        etiqueta = r$etiqueta, medida = r$medida
    )
}

#' Referencia del mismo periodo: variación, euros constantes, % del PIB, por
#' habitante y ciclo
#' @export
relativo_referencia_calcular <- function(
  con, clave, sector, desde, hasta,
  den = relativo_denominadores(con, "Nacional")
) {
    s <- relativo_serie_ref(con, clave, sector)
    y <- s$y
    if (is.na(hasta))
        hasta <- max(
            as.integer(intersect(names(y), den$anyo[den$ipc_meses >= 12]))
        )
    a <- as.character(desde)
    b <- as.character(hasta)
    if (!all(c(a, b) %in% names(y)))
        return(
            list(
                ok = FALSE,
                motivo = sprintf(
                    "la serie oficial no cubre %s-%s (hay %s-%s)", desde, hasta,
                    names(y)[1], names(y)[length(y)]
                )
            )
        )
    g <- function(an, col) den[[col]][den$anyo == an]
    nom <- 100 * (y[[b]] / y[[a]] - 1)
    con_ <- 100 * ((y[[b]] / g(hasta, "ipc")) / (y[[a]] / g(desde, "ipc")) - 1)
    pib <- c(
        100 * y[[a]] * 1e6 / g(desde, "pib_euros"),
        100 * y[[b]] * 1e6 / g(hasta, "pib_euros")
    )
    hab <- (y[[b]] * 1e6 / g(hasta, "habitantes")) /
        (y[[a]] * 1e6 / g(desde, "habitantes")) - 1
    ciclo <- cifra_ciclo(y, desde, hasta, ventana = 2)
    cortes <- cifra_rupturas()
    cruza <- cortes[cortes >= desde & cortes <= hasta]
    list(
        ok = TRUE, hasta = as.integer(hasta), doc = s$doc,
        etiqueta = s$etiqueta, medida = s$medida, nominal = nom,
        constantes = con_, pib = pib, por_habitante_constantes = 100 *
            (((1 + hab) * g(desde, "ipc") / g(hasta, "ipc")) - 1),
        inicio = y[[a]], fin = y[[b]], ciclo = ciclo$texto, pico = ciclo$pico,
        valle = ciclo$valle, cruza = cruza, tendencia = y[names(y) >= "2005"]
    )
}

#' Contrasta con referencia las frases pendientes de variación de gasto o
#' inversión
#'
#' Escribe filas en `contraste_cifra` (autor regla:relativo-v1, veredicto
#' `otra_magnitud`: la referencia es el conjunto, no la entidad) y deja la nota
#' «Pendiente: falta el dato de la entidad. Referencia del mismo periodo…». No
#' cambia el estado de la frase. Sin periodo: regla:periodo-v1 (ventanas).
#' @param ids ids concretos (por defecto, todas las pendientes que cumplen la
#' regla). @param seco no escribe.
#' @export
relativo_referencia <- function(
  con, ids = NULL, seco = FALSE, autor = "regla:relativo-v1"
) {
    DBI::dbExecute(con, "PRAGMA busy_timeout=300000")
    a <- DBI::dbGetQuery(con, paste0(
        paste0(
            "SELECT id, literal FROM afirmacion WHERE tipo = 'dato' AND ",
            "estado = 'pendiente' AND verificado_por IS NULL AND origen_tipo ",
            "!= 'comentario_yt'"
        ),
        if (!is.null(ids))
            sprintf(" AND id IN (%s)", paste0("'", ids, "'", collapse = ","))
        else ""
    ))
    a <- a[!duplicated(a$id), ]
    den <- relativo_denominadores(con, "Nacional")
    f1 <- function(x, d = 1)
        format(round(x, d), decimal.mark = ",", big.mark = ".", nsmall = d)
    out <- list()
    for (i in seq_len(nrow(a))) {
        v <- relativo_variacion(a$literal[i])
        if (is.null(v)) next
        sector <- if (v$ambito == "CCAA") "S1312" else "S13"
        ent <- if (sector == "S1312")
            "el conjunto de las comunidades autónomas" else
            "el conjunto de las administraciones públicas"
        if (is.na(v$desde)) {
            out[[length(out) + 1]] <- data.frame(
                id = a$id[i], caso = "sin periodo",
                literal = substr(a$literal[i], 1, 120)
            )
            next
        }
        r <- tryCatch(
            relativo_referencia_calcular(
                con, v$tema, sector, v$desde, v$hasta, den
            ),
            error = function(e) list(ok = FALSE, motivo = conditionMessage(e))
        )
        if (!isTRUE(r$ok)) {
            out[[length(out) + 1]] <- data.frame(
                id = a$id[i], caso = paste("sin referencia:", r$motivo),
                literal = substr(a$literal[i], 1, 120)
            )
            next
        }
        porque <- sprintf(
            paste0(
                "Referencia %d-%d (%s): %s %s %s %% en euros corrientes y %s ",
                "%% en constantes; del %s %% al %s %% del PIB. Dicho: %s %%. ",
                "%s%s%s"
            ),
            v$desde, r$hasta, v$periodo_fuente, ent, r$medida, f1(r$nominal),
            f1(r$constantes), f1(r$pib[1], 2), f1(r$pib[2], 2), f1(v$valor),
            if (length(r$cruza) || (v$desde - 1L) %in% cifra_rupturas())
                paste0(
                    if ((v$desde - 1L) %in% cifra_rupturas())
                        paste0(
                            "Parte del año siguiente al corte de ",
                            v$desde - 1L, ". "
                        )
                    else "", if (length(r$cruza))
                        paste0(
                            "El periodo cruza el corte de ",
                            paste(r$cruza, collapse = " y "), ". "
                        )
                    else ""
                )
            else "", r$ciclo,
            paste0(
                " Es la referencia del conjunto, no el dato de la entidad: ",
                "sirve para separar política de ciclo, no da veredicto."
            )
        )
        if (!seco) {
            filas <- list(list(
                cifra_dicha = paste0(f1(v$valor), " %"), valor_dicho = v$valor,
                unidad = "%", magnitud = paste("variación de", r$etiqueta),
                periodo_dicho = sprintf("%d→%d", v$desde, r$hasta),
                serie = "eurostat_cofog",
                medida = paste0("Eurostat, ", r$medida, " de ", ent),
                periodo = sprintf("%d→%d", v$desde, r$hasta),
                valor_oficial = round(r$nominal, 1),
                valor_inicio = round(r$inicio), valor_fin = round(r$fin),
                constantes_pct = round(r$constantes, 1),
                pct_pib_inicio = round(r$pib[1], 2),
                pct_pib_fin = round(r$pib[2], 2),
                tendencia = cifra_tendencia(r$tendencia, 0),
                veredicto = "otra_magnitud", seguridad = "media",
                porque = porque, documento_id = r$doc
            ))
            DBI::dbExecute(
                con,
                paste0(
                    "DELETE FROM contraste_cifra WHERE afirmacion_id = ? AND ",
                    "autor = ?"
                ),
                params = list(a$id[i], autor)
            )
            contraste_cifra_escribir(
                con, a$id[i], filas, autor = autor, documento_id = r$doc
            )
            DBI::dbExecute(
                con,
                paste0(
                    "UPDATE afirmacion SET nota_contraste = ? WHERE id = ? ",
                    "AND verificado_por IS NULL AND nota_contraste IS NULL"
                ),
                params = list(
                    paste0(
                        "Pendiente: falta el dato de la entidad aludida. ",
                        porque, " (regla:relativo-v1; sin verificar)"
                    ),
                    a$id[i]
                )
            )
        }
        out[[length(out) + 1]] <- data.frame(
            id = a$id[i], caso = "referencia",
            literal = substr(a$literal[i], 1, 120), dicho = v$valor,
            ref_nominal = round(r$nominal, 1),
            ref_constantes = round(r$constantes, 1)
        )
    }
    if (length(out)) do.call(rbind, lapply(out, function(z) {
        for (n in c("dicho", "ref_nominal", "ref_constantes"))
            if (!n %in% names(z)) z[[n]] <- NA_real_
        z
    })) else NULL
}
