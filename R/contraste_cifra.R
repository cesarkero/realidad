# =============================================================================
# Contraste estructurado por cifra (tabla `contraste_cifra`, migración 066).
# Auxiliares comunes de las reglas y de las escrituras del asistente:
#   - ciclos y rupturas: toda tendencia se lee con los dos grandes cortes, la
#     crisis de 2008 (consolidación fiscal 2010-2014) y la covid (2020-2021);
#   - aviso de año de partida en pico o de llegada en valle, con el % que sale
#     con otros años de partida;
#   - referencia del mismo periodo (UE, resto de CCAA) para no atribuir al
#     gobierno lo que es ciclo;
#   - filas mínimas para los contrastes de texto que aún no tienen fila
#     (contraste_cifra_minimas).
# Autor de las filas: el del contraste (regla:<nombre>-vN o asistente:claude),
# sin verificar.
# =============================================================================

#' Años de ruptura que marca toda tendencia (crisis de 2008 y covid)
#' @export
cifra_rupturas <- function() {
    f <- file.path(.raiz(), "modelo/afirmaciones/ciclos.csv")
    v <- if (file.exists(f)) utils::read.csv(
        f, stringsAsFactors = FALSE, encoding = "UTF-8"
    ) else NULL
    if (is.null(v) || !"rupturas" %in% v$clave) return(c(2008L, 2020L))
    as.integer(strsplit(v$valor[v$clave == "rupturas"], ";")[[1]])
}

#' Tendencia en el formato de `contraste_cifra.tendencia` (JSON:
#' lista de pares periodo, valor).
#' @export
cifra_tendencia <- function(v, digitos = 4) {
    v <- v[is.finite(v)]
    as.character(
        jsonlite::toJSON(
            unname(
                Map(
                    function(n, x) list(n, round(unname(x), digitos)), names(v),
                    v
                )
            ),
            auto_unbox = TRUE
        )
    )
}

#' Variación % entre dos periodos de una serie con nombre
#' @export
cifra_var <- function(v, a, b) 100 * (
    v[[as.character(b)]] / v[[as.character(a)]] - 1)

#' ¿El año de partida es un pico (o el final un valle) del ciclo? Devuelve texto
#' corto y los % con otros inicios
#' @param v serie anual con nombres de año; @param y0 inicio; @param y1 fin;
#'   @param ventana años a cada lado
#' @export
cifra_ciclo <- function(v, y0, y1, ventana = 2, decimales = 0) {
    a <- as.integer(names(v))
    ent <- a[abs(a - y0) <= ventana & a < y1]
    pico <- v[[as.character(y0)]] >= max(v[as.character(ent)]) - 1e-9
    ent1 <- a[abs(a - y1) <= ventana & a > y0]
    valle <- v[[as.character(y1)]] <= min(v[as.character(ent1)]) + 1e-9
    alt <- vapply(setdiff(ent, y0), function(y) cifra_var(v, y, y1), 0)
    names(alt) <- setdiff(ent, y0)
    f <- function(x) format(round(x, decimales), decimal.mark = ",")
    list(
        pico = pico, valle = valle, alternativas = alt,
        texto = paste0(
            if (pico)
                sprintf(
                    "El %d es el máximo de su entorno (pico del ciclo). ", y0
                ) else "",
            if (valle)
                sprintf("El %d es el mínimo de su entorno. ", y1) else "",
            if (length(alt))
                paste0(
                    "Con otro inicio: ",
                    paste(
                        sprintf("%s %s %%", names(alt), f(alt)), collapse = "; "
                    ),
                    "."
                ) else ""
        )
    )
}

# Estructura de la generación y demanda en barras de central (REE, apidatos
# balance-electrico), anual, MWh
# Uso a mano: procesos/99_archivo/debate_2026-11-19_cifras.R (contraste
# publicado del 60 % de renovables, debate del 19-11); no borrar.
.cc_ree_balance <- function(con) {
    ren <- nren <- dem <- list()
    docs <- character()
    for (
        r in list(
            c("2018-01-01", "2018-12-31"), c("2019-01-01", "2019-12-31"),
            c("2020-01-01", "2020-12-31"), c("2021-01-01", "2021-12-31"),
            c("2022-01-01", "2022-12-31"), c("2023-01-01", "2023-12-31"),
            c("2024-01-01", "2025-12-31"),
            c("2026-01-01", format(Sys.Date(), "%Y-12-31"))
    )) {
        u <- sprintf(
            paste0("https://apidatos.ree.es/es/datos/balance/balance-electrico",
                    "?start_date=%sT00:00&end_date=%sT23:59&time_trunc=month"),
            r[1], r[2]
        )
        d <- tryCatch(.of_doc(
            con, "Red Eléctrica de España", u,
            sprintf(
                paste0(
                    "REE: balance eléctrico nacional (generación por ",
                    "tecnología y demanda en barras de central), mensual ",
                    "%s a %s"
                ),
                r[1], r[2]
            ),
            "Generación eléctrica (REE)", "json",
            "https://www.ree.es/es/datos/balance/balance-electrico"
        ), error = function(e) {
            message("REE ", r[1], ": ", conditionMessage(e))
            NA
        })
        if (is.na(d)) next
        j <- tryCatch(
            jsonlite::fromJSON(.of_ruta(con, d), simplifyVector = FALSE),
            error = function(e) NULL
        )
        if (is.null(j$included)) next
        docs <- c(docs, d)
        g <- function(tit) {
            for (cc in j$included)
                for (x in cc$attributes$content)
                    if (grepl(tit, x$attributes$title))
                        return(
                            data.frame(
                                mes = substr(
                                    vapply(
                                        x$attributes$values,
                                        function(v) v$datetime, ""
                                    ),
                                    1, 7
                                ),
                                v = vapply(
                                    x$attributes$values, function(v) v$value, 0
                                )
                            )
                        )
            NULL
        }
        ren[[length(ren) + 1]] <- g("^Generación renovable( total)?$")
        nren[[length(nren) + 1]] <- g("^Generación no renovable( total)?$")
        dem[[length(dem) + 1]] <- g("^Demanda en b\\.c\\.")
    }
    anual <- function(l, meses = NULL) {
        z <- do.call(rbind, l)
        if (!is.null(meses)) z <- z[z$mes %in% meses, ]
        tapply(z$v, substr(z$mes, 1, 4), sum)
    }
    m26 <- sort(unique(do.call(rbind, ren)$mes))
    m26 <- m26[substr(m26, 1, 4) == "2026"]
    list(
        doc = docs[length(docs)], docs = docs, ren = anual(ren),
        nren = anual(nren), dem = anual(dem), meses26 = m26,
        ytd = function(l) anual(
            l, paste0("2026-", sprintf("%02d", 1:12))[1:length(m26)]
        )
    )
}

#' Filas mínimas para los contrastes que solo tienen texto
#'
#' Crea una fila por afirmación ya contrastada (coincide, no_coincide,
#' otra_magnitud, no_comprobable) que aún no tenga ninguna:
#' (no el triaje: se rehace cada pasada y dejaría filas huérfanas), cifra dicha,
#' veredicto, documento, autor y un «porque» de las dos primeras frases de la
#' nota. No inventa valor oficial.
#' Se rehace sin tocar las filas completas (las que tienen valor_oficial o las
#' de otro autor).
#' @export
contraste_cifra_minimas <- function(con, seco = FALSE, id = NULL) {
    a <- DBI::dbGetQuery(
        con, paste0(
            "SELECT a.id, a.estado, a.cifras, a.literal, a.documento_id,
                    a.nota_contraste, a.contrastado_por
                FROM afirmacion a
                WHERE a.estado IN
                    ('coincide', 'no_coincide', 'otra_magnitud',
                    'no_comprobable', 'sin_dato_oficial')
                    AND a.nota_contraste IS NOT NULL AND
                    COALESCE(a.contrastado_por, '') NOT LIKE 'regla:triaje%'
                    AND a.cifras IS NOT NULL AND a.cifras != '' AND NOT EXISTS
                    (SELECT 1 FROM contraste_cifra c WHERE c.afirmacion_id =
                    a.id)",
            if (!is.null(id))
                sprintf(" AND a.id = '%s'", gsub("'", "", id)) else ""
        )
    )
    if (!nrow(a) || seco) return(invisible(nrow(a)))
    corto <- function(z) {
        z <- gsub("\\s+", " ", z)
        s <- unlist(strsplit(z, "(?<=[.!?])\\s+(?=[A-ZÁÉÍÓÚ«])", perl = TRUE))
        s <- s[!grepl("^(Contraste del asistente|Seguridad)", s)]
        z <- paste(utils::head(s, 2), collapse = " ")
        if (nchar(z) > 320) paste0(substr(z, 1, 317), "…") else z
    }
    for (i in seq_len(nrow(a))) {
        ci <- trimws(strsplit(a$cifras[i], ";")[[1]])[1]
        num <- suppressWarnings(
            as.numeric(
                sub(
                    ",", ".",
                    gsub(
                        "\\.(?=\\d{3})", "", sub("^([0-9.,]+).*", "\\1", ci),
                        perl = TRUE
                    )
                )
            )
        )
        contraste_cifra_escribir(con, a$id[i], list(list(
            cifra_dicha = ci, valor_dicho = if (is.finite(num)) num else NA,
            unidad = if (grepl("%", ci)) "%" else NA,
            veredicto = if (a$estado[i] ==
                "no_comprobable") "sin_dato" else a$estado[i],
            porque = corto(a$nota_contraste[i])
        )),
        autor = a$contrastado_por[i] %||% "regla:desconocida",
        documento_id = a$documento_id[i]
        )
    }
    invisible(nrow(a))
}
