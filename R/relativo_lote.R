# =============================================================================
# relativo_lote.R  —  contraste relativo en lote: nivel 1 (contexto) y nivel 2
# (veredicto)
# («el cruce en cifras relativas se ejecuta siempre»;
# regla:relativo-v1; sin modelo ni API).
#
#   Nivel 1  Toda frase de cifra monetaria con importe extraíble
# (R/relativo_importe.R) recibe un CONTEXTO, sin veredicto:
#            euros constantes (IPC del INE), euros por habitante del territorio,
# % del PIB del territorio y, si hay serie,
#            por persona en necesidad. Se guarda como `tipo = "contexto"` (id
# `ctx_<afirmacion>`) en data/relativo/contrastes.jsonl.
#   Nivel 2  Superlativos de gasto («el que más», «récord», «nunca antes») con
# serie oficial del numerador:
#              · territorio con informes IGAE (comunidades, Ceuta, Melilla):
# relativo_contrastar() con las dos medidas de siempre
#                (euros constantes por habitante y cuota del total estatal);
#              · ámbitos nacionales (sanidad, educación, defensa, vivienda,
# vejez, orden público, gasto público total):
#                COFOG de Eurostat (gov_10a_exp), en euros constantes por
# habitante y % del PIB, por presidente o por año.
#            Se guarda como `tipo = "contraste"` (id `rel_<afirmacion>`), con
# estado coincide / no_coincide / otra_magnitud / sin_dato_oficial.
#   No toca la tabla `afirmacion`. Lo dudoso no se publica: queda en
# data/relativo/sin_extraer.csv con su motivo.
#   Incremental: data/relativo/indice.csv guarda la huella (versión de reglas +
# mes de datos + literal + fecha); solo se recalcula lo que cambia.
#   Llamado desde contrastes_oficiales() (posproceso) vía relativo_lote(con).
# =============================================================================

.REL_VERSION <- "relativo-v1.2-2026-11-17"
# la huella de lo no plurianual no cambia: solo se recalcula lo afectado por la
# v5
.REL_VERSION_HUELLA <- "relativo-v1.1-2026-11-17"

.rel_fe <- function(x) { # importe en euros -> «6 M€», «4.000 M€», «250.000 €»
    if (length(x) != 1) return(vapply(x, .rel_fe, ""))
    if (is.na(x)) return("n/d")
    if (abs(x) >= 1e6)
        paste0(
            format(
                round(x / 1e6, if (abs(x) < 1e8) 1 else 0), big.mark = ".",
                decimal.mark = ",", trim = TRUE, nsmall = 0, scientific = FALSE
            ),
            " M€"
        )
    else paste0(
        format(
            round(x),
            big.mark = ".", decimal.mark = ",", trim = TRUE, scientific = FALSE
        ),
        " €"
    )
}
.rel_fn <- function(x, d = 0) format(
    round(x, d), big.mark = ".", decimal.mark = ",", trim = TRUE, nsmall = d
)
.rel_fp <- function(x) vapply(x, function(v) {
    if (is.na(v)) return("n/d")
    if (abs(v) < 0.001) return("< 0,001 %")
    d <- if (abs(v) < 0.1) 3 else if (abs(v) < 10) 2 else 1
    paste0(.rel_fn(v, d), " %")
}, "")
.rel_fh <- function(x) vapply(x, function(v) {
    d <- if (abs(v) < 10) 2 else if (abs(v) < 100) 1 else 0
    paste0(.rel_fn(v, d), " €/hab.")
}, "")

# caché de denominadores durante una pasada del lote
.REL_CACHE <- new.env(parent = emptyenv())
.rel_den <- function(con, terr, necesidad = FALSE) {
    k <- paste(terr, necesidad)
    if (is.null(.REL_CACHE[[k]])
    ) .REL_CACHE[[k]] <- tryCatch(relativo_denominadores(con,
        terr, necesidad = necesidad
    ), error = function(e) {
        message("Denominadores ", terr, ": ", conditionMessage(e))
        NULL
    })
    .REL_CACHE[[k]]
}

.rel_fuentes <- function(con, docs) {
    docs <- unique(stats::na.omit(unlist(docs)))
    if (!length(docs))
        return(
            data.frame(
                id = character(0), titulo = character(0), url = character(0),
                sha256 = character(0)
            )
        )
    DBI::dbGetQuery(
        con,
        sprintf(
            paste0(
                "SELECT d.id, d.titulo, d.pagina AS url, f.sha256 FROM ",
                "acervo_documento d JOIN fuente f ON f.id = d.fuente_id ",
                "WHERE d.id IN (%s)"
            ),
            paste(sprintf("'%s'", docs), collapse = ",")
        )
    )
}

# fila de un denominador para el año `y`: la del propio año o, si el dato no
# existe aún, la última publicada (con su año)
.rel_en_anyo <- function(den, col, y) {
    j <- which(!is.na(den[[col]]))
    if (!length(j)) return(list(v = NA_real_, anyo = NA_integer_))
    if (y %in% den$anyo[j])
        return(list(v = den[[col]][den$anyo == y][1], anyo = y))
    if (y > max(den$anyo[j])) {
        k <- j[which.max(den$anyo[j])]
        return(list(v = den[[col]][k], anyo = den$anyo[k]))
    }
    list(v = NA_real_, anyo = NA_integer_)
}

# ------------------------------ nivel 1: contexto -----------------------------
#' Pone en relativo la cifra dicha (nivel 1): euros constantes, por habitante, %
#' del PIB y por persona en necesidad
#' @param ex salida de `relativo_extraer_importe()` (ok = TRUE). Devuelve el
#'   registro a guardar (sin escribir).
#' @keywords internal
.rel_contexto <-
    function(con, id, afi, literal, origen, ex, ambito, regla_abs, emision) {
        terr <- ex$territorio
        nac <- .rel_den(con, "Nacional", necesidad = TRUE)
        pl <- ex$plur
        tot <- ex$euros
        plur_sin <- !is.null(pl) && is.na(pl$anios) # v5: importe de varios años
        if (!is.null(pl) && !plur_sin) ex$euros <- tot / pl$anios
        den <-
            if (is.na(terr)) NULL else if (terr == "España") nac else .rel_den(
                con, terr, FALSE
            )
        if (is.null(nac)) return(NULL)
        base <- max(nac$anyo[nac$ipc_meses >= 12], na.rm = TRUE)
        y <- ex$anyo
        ib <- nac$ipc[nac$anyo == base]
        iy <- nac$ipc[nac$anyo == y]
        # euros constantes (IPC nacional del INE, también para territorios: es
        # el índice general)
        cons <- if (!plur_sin && length(iy) && !is.na(iy) &&
            y <= base) ex$euros * ib / iy else NA_real_
        rel <- list(anio_base = base, euros_constantes = cons)
        dget <- function(dd, k) if (!is.null(names(dd)) &&
            k %in% names(dd)) dd[[k]] else unname(dd)
        docs <- list(dget(attr(nac, "docs"), "ipc"))
        lim <- character(0)
        partes <- character(0)
        txt0 <- sprintf("%s de %d", .rel_fe(ex$euros), y)
        if (plur_sin) {
            txt0 <- sprintf(
                "%s (importe de varios años, periodo no indicado)", .rel_fe(tot)
            )
            lim <- c(
                lim,
                paste0("importe de varios años sin periodo: no se calculan el ",
                        "% del PIB anual ni los euros constantes; por ",
                        "habitante y por persona, sobre el total")
            )
        } else if (!is.null(pl)) {
            txt0 <- sprintf(
                "%s en %s ≈ %s/año", .rel_fe(tot), pl$periodo, .rel_fe(ex$euros)
            )
            if (!is.na(cons))
                txt0 <- sprintf("%s ≈ %s/año de %d", txt0, .rel_fe(cons), base)
            lim <- c(
                lim,
                sprintf(
                    paste0(
                        "importe de varios años (%s): se reparte a partes ",
                        "iguales entre %d años; el año de referencia es %s"
                    ),
                    pl$marca, pl$anios,
                    if (ex$anyo_fuente == "centro del periodo")
                        "el centro del periodo" else "el de la emisión"
                )
            )
        } else if (!is.na(cons)) {
            if (y == base)
                txt0 <- paste0(
                    txt0, " (año base del IPC)"
                ) else txt0 <- sprintf(
                "%s ≈ %s de %d", txt0, .rel_fe(cons), base
            )
        } else if (plur_sin) NULL
        else if (y > base) {
            lim <- c(
                lim,
                sprintf(
                    paste0(
                        "el año %d es posterior al último con IPC anual ",
                        "completo (%d): no se ajusta por inflación"
                    ),
                    y, base
                )
            )
        } else lim <- c(lim, "sin IPC anual para ese año")
        suf_h <-
            if (plur_sin) " en total" else if (!is.null(pl)) " y año" else ""
        if (!is.null(pl) && !plur_sin && is.na(cons))
            lim <- c(
                lim,
                paste0("sin euros constantes: el periodo es posterior al ",
                        "último IPC anual completo o no hay IPC")
            )
        if (!is.null(den)) {
            h <- .rel_en_anyo(den, "habitantes", y)
            p <- .rel_en_anyo(den, "pib_euros", y)
            if (!is.na(h$v)) {
                rel$habitantes <- h$v
                rel$habitantes_anyo <- h$anyo
                rel$por_habitante <- (if (plur_sin) tot else ex$euros) / h$v
                docs <- c(docs, list(dget(attr(den, "docs"), "pob")))
                partes <- c(
                    partes,
                    sub(
                        "/hab\\.$", paste0("/hab.", suf_h),
                        .rel_fh(if (plur_sin) tot / h$v else ex$euros / h$v)
                    )
                )
                if (h$anyo != y)
                    lim <- c(
                        lim,
                        sprintf(
                            "habitantes de %d (último dato publicado)", h$anyo
                        )
                    )
            }
            if (plur_sin) p <- list(v = NA_real_, anyo = NA_integer_)
            # importe desproporcionado para el territorio: la referencia
            # probable es nacional
            if (!is.na(p$v) && !identical(terr, "España") &&
                100 * ex$euros / p$v > 30) {
                lim <- c(
                    lim,
                    sprintf(
                        paste0(
                            "el importe supera el 30 %% del PIB de %s: se ",
                            "descarta como cifra del territorio y no se ",
                            "calculan por habitante ni %% del PIB"
                        ),
                        terr
                    )
                )
                rel$por_habitante <- NULL
                rel$habitantes <- NULL
                rel$habitantes_anyo <- NULL
                partes <- character(0)
                p <- list(v = NA_real_, anyo = NA_integer_)
            }
            if (!is.na(p$v)) {
                rel$pib_euros <- p$v
                rel$pib_anyo <- p$anyo
                rel$pct_pib <- 100 * ex$euros / p$v
                docs <- c(docs, list(dget(attr(den, "docs"), "pib")))
                partes <- c(
                    partes,
                    sprintf(
                        "%s del PIB%s de %s", .rel_fp(rel$pct_pib),
                        if (!is.null(pl)) " anual" else "", terr
                    )
                )
                if (p$anyo != y)
                    lim <- c(
                        lim,
                        sprintf(
                            paste0(
                                "PIB de %d (último publicado; el del año ",
                                "%d no existe aún)"
                            ),
                            p$anyo, y
                        )
                    )
            }
            # por persona en necesidad (solo España; el denominador sale de
            # relativizar.csv)
            A <- .rel_csv("modelo/afirmaciones/relativizar.csv")
            nc <- A$necesidad_col[match(ambito, A$ambito)]
            if (identical(terr, "España") && !is.na(nc) && nc %in% names(den)) {
                v <- if (nc == "dependientes") {
                    j <- which(!is.na(den[[nc]]))
                    if (length(j) && den$anyo[j[1]] == y)
                        den[[nc]][j[1]] else NA_real_
                } else den[[nc]][den$anyo == y]
                if (length(v) == 1 && !is.na(v) && v > 0) {
                    rel$por_necesidad <- list(
                        col = nc, etiqueta = unname(.REL_NEC_COL[nc]),
                        personas = v,
                        euros_por_persona = (
                            if (plur_sin) tot else ex$euros) / v,
                        anyo = y
                    )
                    dn <- attr(den, "docs")
                    dk <- switch(nc,
                        mayores65 = , pob_3_16 = "edad", extranjeros = "ext",
                        dependientes = "saad", pobres_arope = "ecv_arope"
                    )
                    docs <- c(docs, list(dget(dn, dk)))
                    partes <- c(
                        partes,
                        sprintf(
                            "%s por %s%s",
                            .rel_fh(
                                (if (plur_sin) tot else ex$euros) / v
                            ) |> sub(pattern = "/hab\\.", replacement = ""),
                            sub(
                                "^personas ", "persona ",
                                unname(.REL_NEC_COL[nc])
                            ),
                            suf_h
                        )
                    )
                }
            }
        } else lim <- c(
            lim, paste0("sin denominador territorial: ", ex$territorio_fuente)
        )
        linea <- paste(c(txt0, partes), collapse = " · ")
        lim <- c(
            paste0(
                "importe tal como se dijo: no se comprueba que sea lo ",
                "ejecutado ni lo presupuestado"
            ),
            if (ex$anyo_fuente == "emision")
                paste0(
                    "año de referencia: el de la emisión (la frase no lo ",
                    "dice)"
                ) else if (ex$anyo_fuente ==
                "relativo") paste0(
                "año de referencia deducido de «el año pasado / que ", "viene»"
            ),
            if (ex$territorio_fuente == "por defecto")
                "territorio por defecto: España (la frase no lo acota)" else
                    if (!is.na(terr)) "territorio deducido de la frase",
            if (isTRUE(ex$aprox)) "importe aproximado («casi», «más de»…)", lim
        )
        list(
            id = id, afirmacion_id = afi, tipo = "contexto", nivel = 1L,
            estado = "contexto", literal = literal, origen = origen,
            regla_abs = regla_abs, ambito = ambito, territorio = terr,
            territorio_fuente = ex$territorio_fuente, gobierno_aludido = NA,
            autor = "regla:relativo-v1", verificado_por = NA,
            generado = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
            version = .REL_VERSION, linea = linea,
            importe = list(
                euros = tot,
                euros_anual = if (!is.null(pl) && !plur_sin) ex$euros else NULL,
                plurianual = pl, texto = ex$importe_texto, anyo = y,
                anyo_fuente = ex$anyo_fuente, aprox = isTRUE(ex$aprox),
                anual = isTRUE(ex$anual)
            ),
            relativo = rel,
            metodo = sprintf(
                paste0(
                    "IPC general nacional (INE, base %d) · población y ",
                    "PIB del territorio (INE) · sin veredicto: es contexto"
                ),
                base
            ),
            limites = unname(lim[nzchar(lim)]),
            fuentes = .rel_fuentes(con, docs), anio_base = base
        )
    }

# ------------------------------ nivel 2: sujeto y veredictos ------------------
.REL_PRES <- c(
    `José María Aznar` = "aznar", `José Luis Rodríguez Zapatero` = "zapatero",
    `Mariano Rajoy` = "rajoy", `Pedro Sánchez` = "s[aá]nchez|sanchismo"
)

#' Presidente del Gobierno de España al que alude la frase (nombrado o el de la
#' fecha de emisión), o NA
#' @keywords internal
.rel_aludido <- function(texto, emision) {
    t <- tolower(texto)
    if (grepl(paste0("\\bjunta\\b|xunta|generalitat|gobierno ",
        "(regional|auton[oó]mico|vasco|canario|balear|foral)|consejer[ií]a|",
        "ayuntamiento|comunidad ", "de madrid|comunidad aut[oó]noma|",
                                   "\\bregional\\b|gobierno de ",
                                       "ayuso|diputaci[oó]n"), t))
        return(
            list(
                pres = NA_character_,
                fuente = "sujeto regional o local: no es el Gobierno de España"
            )
        )
    n <- names(
        .REL_PRES
    )[vapply(.REL_PRES, function(p) grepl(p, t, perl = TRUE), TRUE)]
    fp <- grepl(
        paste0(
            "(este|nuestro|mi) ",
            "(gobierno|ejecutivo)|\\bhemos\\b|\\bnosotros\\b|\\bnuestro\\b|",
            "ning[uú]n ",
            "(otro )?gobierno|(gobierno|ejecutivo) de espa[ñn]a|el ",
            "gobierno central|moncloa"
        ),
        t
    )
    # el que habla es el gobierno actual; los presidentes nombrados son el
    # término de comparación
    if (fp) {
        G <- .rel_csv("modelo/contraste/gobiernos.csv")
        f <- as.Date(substr(emision, 1, 10))
        k <- which(as.Date(G$inicio) <= f & f <= as.Date(G$fin))[1]
        if (!is.na(k))
            return(
                list(
                    pres = G$presidente[k],
                    fuente = paste0(
                        "el de la fecha de emisión («este gobierno», ",
                        "«hemos»)"
                    ),
                    fp = !grepl(
                        "gobierno de espa[ñn]a|gobierno central|moncloa", t
                    )
                )
            )
    }
    if (length(n) == 1)
        return(list(pres = n, fuente = "nombrado en la frase", fp = FALSE))
    if (length(n) > 1)
        return(
            list(
                pres = NA_character_, fuente = "varios presidentes en la frase"
            )
        )
    list(pres = NA_character_, fuente = "sujeto no determinado")
}

.REL_COFOG <- c(
    sanidad = "GF07", educacion = "GF09", defensa = "GF02", vivienda = "GF0601",
    pensiones = "GF1002"
)
.REL_COFOG_NOM <- c(
    GF07 = "sanidad (COFOG 07)", GF09 = "educación (COFOG 09)",
    GF02 = "defensa (COFOG 02)",
    GF0601 = "desarrollo de la vivienda (COFOG 06.1)",
    GF1002 = "vejez (COFOG 10.2, incluye pensiones y otras prestaciones)",
    GF03 = "orden público y seguridad (COFOG 03)",
    TOTAL = "gasto público total (COFOG)"
)
.rel_cofog_de <- function(literal, ambito) {
    t <- tolower(literal)
    # solo si la frase habla del gasto de TODA la función (no de un programa):
    # «inversión en sanidad», «gasto en pensiones», «presupuesto sanitario»
    ok <- grepl(
        paste0(
            "(gast\\w+|inver\\w+|presupuest\\w+|recursos|esfuerzo|dotaci[oó]n|",
            "financiaci[oó]n|desembols\\w+|dinero)\\W+(\\w+\\W+){0,4}(en|de|",
            "para|a)\\W+(la ",
            "|el |los |las |nuestra |nuestro ",
            ")?(sanidad|educaci[oó]n|defensa|pensiones|vivienda|seguridad|",
            "polic[ií]a|justicia)|presupuesto ",
            "sanitario|gasto sanitario|gasto militar|gasto ",
            "p[uú]blico|gasto en defensa|mayor ",
            "(esfuerzo|inversi[oó]n|gasto)|m[aá]s recursos que ",
            "nunca|recursos (p[uú]blicos )?(en|de|para) (la )?sanidad|que ",
            "m[aá]s dinero (ha )?(gastado|invertido)|el que m[aá]s ha ",
            "gastado"
        ),
        t
    )
    if (!ok) return(NA_character_)
    if (ambito %in% names(.REL_COFOG)) return(.REL_COFOG[[ambito]])
    if (grepl(paste0("polic[ií]a|guardia civil|justicia|jueces|prisiones|",
                     "seguridad ", "ciudadana"), t)) return("GF03")
    if (grepl(paste0(
        "gasto p[uú]blico|gasto de las administraciones|gobierno que ",
        "m[aá]s dinero|que m[aá]s dinero (ha )?(gastado|invertido)|el que ",
        "m[aá]s ha gastado|m[aá]s gasto que"), t)) return("TOTAL")
    NA_character_
}

#' Gasto de las administraciones públicas por función (COFOG), Eurostat
#' gov_10a_exp, España, millones de euros -> euros
#' @keywords internal
.rel_cofog <- function(con) {
    if (!is.null(.REL_CACHE$cofog)) return(.REL_CACHE$cofog)
    x <- .c2_eurostat(
        con, "gov_10a_exp",
        "geo=ES&sector=S13&unit=MIO_EUR&na_item=TE&sinceTimePeriod=1995",
        paste0(
            "Eurostat: gasto de las administraciones públicas por función ",
            "COFOG, millones de euros, España (gov_10a_exp)"
        ),
        "Eurostat COFOG"
    )
    d <- data.frame(
        anyo = as.integer(x$d$time), cofog = x$d$cofog99,
        euros = x$d$valor * 1e6, stringsAsFactors = FALSE
    )
    attr(d, "doc") <- x$doc
    .REL_CACHE$cofog <- d
    d
}

# anyo de referencia de una frase de nivel 2 (explícito, relativo o el de la
# emisión)
.rel_anyo_ref <- function(literal, emision, ex) {
    if (!is.null(ex) && isTRUE(ex$ok))
        return(list(anyo = ex$anyo, fuente = ex$anyo_fuente))
    ea <- as.integer(substr(emision, 1, 4))
    an <- .rel_anyos(literal, ea)
    if (length(an$explicitos) == 1)
        return(list(anyo = an$explicitos, fuente = "explicito"))
    if (an$rel["pasado"]) return(list(anyo = ea - 1L, fuente = "relativo"))
    list(anyo = ea, fuente = "emision")
}

#' Veredicto COFOG de un superlativo de gasto nacional (nivel 2)
#' @keywords internal
.rel_nivel2_cofog <-
    function(con, id, afi, literal, origen, ambito, regla_abs, emision, ex, al,
        cof) {
        nac <- .rel_den(con, "Nacional", necesidad = FALSE)
        cf <- .rel_cofog(con)
        if (is.null(nac)) return(NULL)
        z <- cf[cf$cofog == cof, ]
        if (!nrow(z)) return(NULL)
        num <- data.frame(anyo = z$anyo, euros = z$euros, tipo = "ejecutado")
        num <- num[num$anyo %in% nac$anyo, ]
        base <- max(nac$anyo[nac$ipc_meses >= 12])
        tab <- relativo_tabla(num, nac, base = base)
        ultimo <- max(tab$anyo)
        ref <- .rel_anyo_ref(literal, emision, ex)
        y <- ref$anyo
        imp <- .rel_importes(literal)
        # cualquier importe de la frase (también si hay varios)
        imp <- imp[imp$moneda_ok %in% c("euros", "sin_unidad"), ]
        if (nrow(imp)) {
            vref <- tab$euros[tab$anyo == min(y, ultimo)]
            if (length(vref) &&
                !any(
                    imp$euros / vref >= 0.5 & imp$euros / vref <= 2
                )) return(NULL)
            # ningún importe es del orden de la función completa (programa, mes,
            # comunidad…)
        }
        G <- .rel_csv("modelo/contraste/gobiernos.csv")
        pres_de <- function(g) G$presidente[match(g, G$gobierno)]
        es_gob <- grepl(
            paste0(
                "gobierno\\W+(\\w+\\W+){0,6}el que m[aá]s|gobierno que ",
                "m[aá]s|que ning[uú]n (otro )?gobierno|m[aá]s que ",
                "(cualquier|ning[uú]n|el anterior|los ",
                "anteriores)|ning[uú]n gobierno|que los anteriores|que el ",
                "anterior"
            ),
            tolower(literal)
        ) && !is.na(al$pres)
        nom <- .REL_COFOG_NOM[[cof]]
        reg <- list(
            id = id, afirmacion_id = afi, tipo = "contraste", nivel = 2L,
            literal = literal, origen = origen, regla_abs = regla_abs,
            ambito = ambito, territorio = "España",
            gobierno_aludido = if (es_gob) al$pres else NA,
            autor = "regla:relativo-v1", verificado_por = NA,
            generado = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
            version = .REL_VERSION,
            serie_oficial = list(
                clave = "eurostat_cofog", funcion = cof, nombre = nom,
                tabla = "gov_10a_exp", sector = "S13 administraciones públicas",
                unidad = "millones de euros corrientes"
            ),
            anyo_referencia = y, anio_base = base
        )
        docs <- list(
            attr(cf, "doc"), attr(nac, "docs")[["ipc"]],
            attr(nac, "docs")[["pob"]], attr(nac, "docs")[["pib"]]
        )
        lim <- c(
            sprintf(
                paste0(
                    "serie COFOG de Eurostat para el conjunto de las ",
                    "administraciones públicas (Estado, comunidades, ",
                    "ayuntamientos y Seguridad Social); años %d-%d: no ",
                    "cubre antes de %d ni los años sin publicar"
                ),
                min(tab$anyo), ultimo, min(tab$anyo)
            ),
            if (cof == "GF0601")
                paste0(
                    "COFOG 06.1 mide el desarrollo de vivienda, no toda ",
                    "la política de vivienda"
                ),
            if (cof == "GF1002")
                paste0(
                    "COFOG 10.2 (vejez) incluye pensiones y otras ",
                    "prestaciones: no es solo «pensiones»"
                ),
            paste0(
                "euros constantes del IPC general nacional (INE); % del PIB ",
                "con el PIB nominal del INE (CRE)"
            ),
            if (!is.na(al$pres))
                sprintf("gobierno aludido: %s (%s)", al$pres, al$fuente)
        )
        f2 <- function(x) .rel_fn(x, 2)
        if (es_gob) {
            # por presidente: media anual de euros constantes por habitante y de
            # % del PIB
            tab$pres <- pres_de(tab$gobierno)
            tp <- tab[!is.na(tab$pres), ]
            res <- do.call(
                rbind,
                lapply(
                    split(tp, factor(tp$pres, unique(tp$pres))),
                    function(q) data.frame(
                        presidente = q$pres[1],
                        anyos = paste0(min(q$anyo), "-", max(q$anyo)),
                        n = nrow(q), corrientes_media = mean(q$euros),
                        por_habitante_constante_media = mean(
                            q$por_habitante_constante
                        ),
                        pct_pib_media = mean(q$pct_pib),
                        stringsAsFactors = FALSE
                    )
                )
            )
            rownames(res) <- NULL
            es <- res$presidente == al$pres
            if (!any(es) || all(es)) return(NULL)
            mx <- function(col) res[[col]][es] >= max(res[[col]][!es])
            ok <- c(
                por_habitante = mx("por_habitante_constante_media"),
                pct_pib = mx("pct_pib_media")
            )
            abs_ok <- mx("corrientes_media")
            est <-
                if (all(ok))
                    "coincide" else if (
                    any(ok)) "otra_magnitud" else "no_coincide"
            ya <- tp$anyo[tp$pres == al$pres]
            falt <- setdiff(
                seq(min(ya), max(c(ya, as.integer(substr(emision, 1, 4))))),
                tp$anyo[tp$pres == al$pres]
            )
            firme <- TRUE
            faltan <- NULL
            if (length(falt) && est != "coincide") {
                nn <- length(ya) + length(falt)
                need <- function(col, serie, mejor) (
                    mejor * nn - sum(
                        serie[tp$anyo %in% ya & tp$pres == al$pres]
                    )) / length(falt)
                bh <- max(res$por_habitante_constante_media[!es])
                bp <- max(res$pct_pib_media[!es])
                nh <- need("h", tp$por_habitante_constante, bh)
                np <- need("p", tp$pct_pib, bp)
                firme <- (
                    ok[["por_habitante"]] || nh > max(
                        tab$por_habitante_constante
                    )) && (
                    ok[["pct_pib"]] || np > max(
                        tab$pct_pib
                    )) || est == "otra_magnitud"
                firme <- !(
                    (
                        !ok[["por_habitante"]] && nh <= max(
                            tab$por_habitante_constante
                        )) || (!ok[["pct_pib"]] && np <= max(tab$pct_pib)))
                faltan <- list(
                    anyos = falt, necesario_por_habitante_constante = nh,
                    necesario_pct_pib = np,
                    maximo_observado = list(
                        por_habitante_constante = max(
                            tab$por_habitante_constante
                        ),
                        pct_pib = max(tab$pct_pib)
                    ),
                    firme = firme
                )
            }
            if (est == "no_coincide" && !firme) est <- "sin_dato_oficial"
            cu <- res[res$presidente == al$pres, ]
            ot <- res[!es, ]
            mh <- ot[which.max(ot$por_habitante_constante_media), ]
            mp <- ot[which.max(ot$pct_pib_media), ]
            txt <- function(v, s, n) if (v) s else n
            concl <- sprintf(
                paste0(
                    "%s, %s de las administraciones públicas (Eurostat, ",
                    "%d-%d): por habitante en euros constantes %s; en %% del ",
                    "PIB %s."
                ),
                al$pres, if (cof == "TOTAL") nom else paste("gasto en", nom),
                min(tab$anyo), ultimo,
                txt(
                    ok[["por_habitante"]], "es el mayor", "no es el mayor"
                ), txt(ok[["pct_pib"]], "es el mayor", "no es el mayor")
            )
            porque <- sprintf(
                paste0(
                    " Porque, por presidente (media anual; euros ",
                    "constantes de %d): %s. Absoluto (euros corrientes): ",
                    "%s."
                ),
                base,
                paste(
                    sprintf(
                        "%s %s · %s del PIB (%s)", res$presidente,
                        .rel_fh(res$por_habitante_constante_media),
                        .rel_fp(res$pct_pib_media), res$anyos
                    ),
                    collapse = "; "
                ),
                if (abs_ok) "cierto" else "no es el mayor"
            )
            regla <-
                paste0(" Cada año se asigna al Gobierno en funciones el 1 de ",
                        "julio; deciden dos medidas, euros constantes por ",
                        "habitante y % del PIB (los euros corrientes se ",
                        "muestran, no deciden).")
            lim2 <- c(
                lim, if (length(falt) && est == "coincide")
                    sprintf(
                        paste0(
                            "sin dato oficial de %s: el resultado es solo ",
                            "sobre los años publicados"
                        ),
                        paste(range(falt), collapse = "-")
                    ),
                if (!is.null(faltan))
                    sprintf(
                        paste0(
                            "sin dato oficial de %s: tendría que ",
                            "promediar %s y %s %% del PIB para empatar ",
                            "con el mejor de los demás (máximo observado: ",
                            "%s y %s %%)"
                        ),
                        paste(range(falt), collapse = "-"),
                        .rel_fh(faltan$necesario_por_habitante_constante),
                        f2(faltan$necesario_pct_pib),
                        .rel_fh(
                            faltan$maximo_observado$por_habitante_constante
                        ),
                        f2(faltan$maximo_observado$pct_pib)
                    )
            )
            reg$estado <- est
            reg$serie <- tab[, c(
                "anyo", "euros", "euros_constantes", "habitantes",
                "por_habitante_constante", "pib_euros", "pct_pib", "gobierno",
                "pres"
            )]
            reg$por_presidente <- res
            reg$medidas <- list(
                deciden = c("por_habitante_constante", "pct_pib"),
                secundarias = "corrientes", resultado = as.list(ok),
                absoluto = abs_ok, mixto = est == "otra_magnitud"
            )
            reg$faltan <- faltan
            reg$metodo_tipo <- "gobierno"
            reg$nota <- paste0(
                concl, porque, regla, " Límites: ",
                paste(lim2, collapse = "; "), "."
            )
        } else {
            # récord de un año: ¿fue el máximo de la serie hasta ese año? (euros
            # constantes por habitante y % del PIB)
            if (y > ultimo) {
                u <- tab[tab$anyo == ultimo, ]
                mh <- tab[which.max(tab$por_habitante_constante), ]
                mp <- tab[which.max(tab$pct_pib), ]
                reg$estado <- "sin_dato_oficial"
                reg$serie <- tab[, c(
                    "anyo", "euros", "euros_constantes", "habitantes",
                    "por_habitante_constante", "pib_euros", "pct_pib",
                    "gobierno"
                )]
                reg$nota <- sprintf(
                    paste0(
                        "El año %d aún no tiene dato oficial de COFOG ",
                        "(Eurostat publica hasta %d): no se puede decir si es ",
                        "récord. Último año publicado, %d: %s (euros ",
                        "constantes de %d) y %s del PIB; máximo de la serie ",
                        "por habitante, %d (%s); máximo en %% del PIB, %d ",
                        "(%s). Límites: %s."
                    ),
                    y, ultimo, ultimo, .rel_fh(u$por_habitante_constante), base,
                    .rel_fp(u$pct_pib), mh$anyo,
                    .rel_fh(mh$por_habitante_constante), mp$anyo,
                    .rel_fp(mp$pct_pib), paste(lim, collapse = "; ")
                )
                reg$metodo_tipo <- "record_anyo"
            } else {
                q <- tab[tab$anyo <= y, ]
                vy <- q[q$anyo == y, ]
                if (!nrow(vy)) return(NULL)
                prev <- q[q$anyo < y, ]
                ok <- c(
                    por_habitante = vy$por_habitante_constante >= max(
                        prev$por_habitante_constante
                    ),
                    pct_pib = vy$pct_pib >= max(prev$pct_pib)
                )
                abs_ok <- vy$euros >= max(prev$euros)
                est <-
                    if (all(ok))
                        "coincide" else if (
                        any(ok)) "otra_magnitud" else "no_coincide"
                mh <- prev[which.max(prev$por_habitante_constante), ]
                mp <- prev[which.max(prev$pct_pib), ]
                concl <- sprintf(
                    paste0(
                        "Gasto en %s de las administraciones públicas en ",
                        "%d (Eurostat, serie %d-%d): por habitante en ",
                        "euros constantes %s; en %% del PIB %s; en euros ",
                        "corrientes %s."
                    ),
                    nom, y, min(tab$anyo), y,
                    if (ok[["por_habitante"]]
                    ) "es el mayor de la serie" else "no es el mayor",
                        if (ok[["pct_pib"]]) "es el mayor de la serie" else
                        "no es el mayor", if (abs_ok) "es el mayor" else
                        "no es el mayor"
                )
                porque <- sprintf(
                    paste0(
                        " Porque en %d fue %s (euros constantes de %d) y ",
                        "%s del PIB; antes de %d, el máximo por habitante ",
                        "fue %d (%s) y el máximo en %% del PIB, %d (%s)."
                    ),
                    y, .rel_fh(vy$por_habitante_constante), base,
                    .rel_fp(vy$pct_pib), y, mh$anyo,
                    .rel_fh(mh$por_habitante_constante), mp$anyo,
                    .rel_fp(mp$pct_pib)
                )
                lim2 <- c(
                    lim, if (est == "coincide")
                        sprintf(
                            paste0(
                                "«de la historia» no se puede comprobar: ",
                                "la serie empieza en %d"
                            ),
                            min(tab$anyo)
                        )
                )
                reg$estado <- est
                reg$serie <- tab[, c(
                    "anyo", "euros", "euros_constantes", "habitantes",
                    "por_habitante_constante", "pib_euros", "pct_pib",
                    "gobierno"
                )]
                reg$medidas <- list(
                    deciden = c("por_habitante_constante", "pct_pib"),
                    secundarias = "corrientes", resultado = as.list(ok),
                    absoluto = abs_ok, mixto = est == "otra_magnitud"
                )
                reg$metodo_tipo <- "record_anyo"
                reg$nota <- paste0(
                    concl, porque, " Límites: ", paste(lim2, collapse = "; "),
                    "."
                )
            }
        }
        reg$fuentes <- .rel_fuentes(con, docs)
        reg
    }

#' Veredicto territorial IGAE de un superlativo de inversión en una comunidad o
#' ciudad (nivel 2)
#' @keywords internal
.rel_nivel2_igae <- function(con, id, afi, literal, origen, terr, pres) {
    r <- relativo_contrastar(
        con, id, literal, origen, "igae_inversion_territorial", terr, pres,
        cobertura = "AGE+organismos",
        cobertura_ampliada = if (terr %in%
            c(
                "Ceuta", "Melilla", "Ceuta y Melilla"
            )) "sector público estatal (cobertura ampliada)" else NULL,
        total_estatal = "España territorializada", seco = TRUE
    )
    r$afirmacion_id <- afi
    r$tipo <- "contraste"
    r$nivel <- 2L
    r$version <- .REL_VERSION
    r$serie_oficial <- list(
        clave = "igae_inversion_territorial",
        nombre = paste0(
            "IGAE: inversión real (cap. 6) territorializada, AGE y ",
            "organismos"
        )
    )
    r
}

# ------------------------------ lote ------------------------------------------
.rel_guardar <- function(nuevos, quitar_ids = character(0)) {
    f <- file.path(.raiz(), .REL_DIR, "contrastes.jsonl")
    viejos <- relativo_exportar()
    ids_v <- vapply(viejos, function(z) z$id, "")
    ids_n <- vapply(nuevos, function(z) z$id, "")
    mant <- viejos[!(ids_v %in% c(ids_n, quitar_ids))]
    tmp <- paste0(f, ".tmp")
    con_ <- file(tmp, "w", encoding = "UTF-8")
    for (z in c(mant, nuevos))
        writeLines(
            jsonlite::toJSON(
                z, auto_unbox = TRUE, na = "null", digits = NA, null = "null"
            ),
            con_
        )
    close(con_)
    file.rename(tmp, f)
}

#' Lote del contraste relativo (niveles 1 y 2), incremental
#'
#' Recorre las frases de cifra absoluta de la base (`relativo_detectadas()`),
#' extrae importe, año y territorio (nivel 1) y, si es un
#' superlativo de gasto con serie oficial, calcula el veredicto (nivel 2).
#' Escribe `data/relativo/contrastes.jsonl` (sin repetidos),
#' `sin_extraer.csv`, `indice.csv` y `detectadas.csv`. No cambia `afirmacion`.
#' Solo recalcula lo que cambió (huella: versión de las
#' reglas, mes, literal y fecha de emisión). `forzar = TRUE` recalcula todo;
#' `seco = TRUE` no escribe.
#' @return lista (invisible) con los recuentos.
#' @export
relativo_lote <- function(con, forzar = FALSE, seco = FALSE) {
    a <- relativo_detectadas(con)
    A <- .rel_csv("modelo/afirmaciones/relativizar.csv")
    a$denominadores <- A$denominadores[match(a$ambito, A$ambito)]
    m <- DBI::dbGetQuery(
        con, "SELECT a.id, a.origen_id, a.t_inicio,
                substr(COALESCE(p.publicado_en,
                        a.fecha_dicho, a.creado_en), 1, 10) AS
                emision, p.titulo
            FROM afirmacion a
            LEFT JOIN transcripcion tr ON tr.id = substr(a.origen_id, 1,
                instr(a.origen_id, '#') - 1)
            LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id
            WHERE a.origen_tipo != 'comentario_yt'"
    )
    m <- m[!duplicated(m$id), ]
    a <- merge(a, m, by = "id", all.x = TRUE, sort = FALSE)
    d <- file.path(.raiz(), .REL_DIR)
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
    fi <- file.path(d, "indice.csv")
    cols <- c("id", "huella", "nivel1", "nivel2", "motivo")
    ind <- if (file.exists(fi)) utils::read.csv(
        fi, stringsAsFactors = FALSE, na.strings = ""
    ) else data.frame(
        id = character(0), huella = character(0), nivel1 = character(0),
        nivel2 = character(0), motivo = character(0)
    )
    for (k in setdiff(cols, names(ind))) ind[[k]] <- NA_character_
    ind <- ind[, cols]
    mes <- format(Sys.Date(), "%Y-%m")
    a$plur <- vapply(
        seq_len(nrow(a)),
        function(i) tryCatch(
            .rel_plurianual(
                a$literal[i], as.integer(substr(a$emision[i], 1, 4)),
                {
                    q <- .rel_importes(a$literal[i])$pos[1]
                    if (is.null(q)) NA_integer_ else q
                }
            )$es,
            error = function(e) FALSE
        ), TRUE
    )
    a$huella <- vapply(
        seq_len(nrow(a)),
        function(i) digest::digest(
            paste(
                c(
                    .REL_VERSION_HUELLA, mes, a$literal[i], a$emision[i],
                    if (isTRUE(a$plur[i])) "plur-v5"
                ),
                collapse = "|"
            ),
            algo = "md5"
        ),
        ""
    )
    viva <- a$estado != "descartada"
    h_ <- a$huella[match(ind$id, a$id)]
    al_dia <- ind$id[!is.na(h_) & ind$huella == h_]
    pend <- viva & (forzar | !(a$id %in% al_dia))
    message(
        sprintf(
            paste0(
                "Relativo: %d frases detectadas (%d vivas); %d por ",
                "calcular (el resto, al día)"
            ),
            nrow(a), sum(viva), sum(pend)
        )
    )
    nuevos <- list()
    filas <- list()
    se <- list()
    for (i in which(pend)) {
        r <- a[i, ]
        origen <- sprintf(
            "%s@%d (%s, %s)", sub("#.*$", "", r$origen_id),
            as.integer(floor(r$t_inicio)),
            substr(if (is.na(r$titulo)) "" else r$titulo, 1, 80), r$emision
        )
        ex <- relativo_extraer_importe(r$literal, r$emision)
        n1 <- NA_character_
        n2 <- NA_character_
        mot <- NA_character_
        # el nivel 2 solo usa de ex el año de referencia, no el importe
        ex2 <- ex
        if (ex$ok) {
            c1 <- tryCatch(
                .rel_contexto(
                    con, paste0("ctx_", r$id), r$id, r$literal, origen, ex,
                    r$ambito, r$regla_abs, r$emision
                ),
                error = function(e) {
                    message("ctx ", r$id, ": ", conditionMessage(e))
                    NULL
                }
            )
            if (!is.null(c1)) {
                nuevos[[length(nuevos) + 1L]] <- c1
                n1 <- "contexto"
            } else {
                n1 <- "sin_extraer"
                mot <- "error de cálculo"
            }
        } else {
            n1 <- "sin_extraer"
            mot <- ex$motivo
        }
        if (n1 == "sin_extraer")
            se[[length(se) + 1L]] <- data.frame(
                id = r$id, motivo = mot, literal = r$literal,
                stringsAsFactors = FALSE
            )
        # nivel 2: superlativos de gasto
        if (grepl("sup_", r$regla_abs)) {
            al <- .rel_aludido(r$literal, r$emision)
            tt <- .rel_territorio(r$literal)
            terr <- tt$terr
            igae <- c(
                names(.REL_CCAA_COD), "Ceuta", "Melilla", "Ceuta y Melilla"
            )
            v <- tryCatch(
                {
                    if (!is.na(terr) && terr %in% igae && !is.na(al$pres) &&
                        !(
                            isTRUE(al$fp) && terr %in% names(
                                .REL_CCAA_COD
                            ))) .rel_nivel2_igae(
                        con, paste0("rel_", r$id), r$id, r$literal, origen,
                        terr, al$pres
                    )
                    else if (!(isTRUE(ex$ok) && !isTRUE(ex2$ok)) &&
                        !is.na(
                            cof <- .rel_cofog_de(r$literal, r$ambito)
                        ) && identical(terr, "España") && !(
                        grepl(
                            paste0("regional|auton[oó]mic|\\bjunta\\b|",
                                    "generalitat|xunta"),
                            tolower(r$literal)
                    )))
                        .rel_nivel2_cofog(
                            con, paste0("rel_", r$id), r$id, r$literal, origen,
                            r$ambito, r$regla_abs, r$emision, ex2, al, cof
                        )
                    else NULL
                },
                error = function(e) {
                    message("nivel 2 ", r$id, ": ", conditionMessage(e))
                    NULL
                }
            )
            if (!is.null(v)) {
                v$aludido_fuente <- al$fuente
                nuevos[[length(nuevos) + 1L]] <- v
                n2 <- v$estado
            } else n2 <- "no_aplicable"
        }
        filas[[length(filas) + 1L]] <- data.frame(
            id = r$id, huella = r$huella, nivel1 = n1, nivel2 = n2,
            motivo = mot, stringsAsFactors = FALSE
        )
    }
    nf <- if (length(filas)) do.call(rbind, filas) else ind[0, ]
    ind2 <- rbind(
        ind[!(ind$id %in% nf$id) & ind$id %in% a$id, cols], nf[, cols]
    )
    sef <- file.path(d, "sin_extraer.csv")
    se0 <- if (file.exists(sef)) utils::read.csv(
        sef, stringsAsFactors = FALSE, na.strings = ""
    ) else data.frame(
        id = character(0), motivo = character(0), literal = character(0)
    )
    se2 <- rbind(
        se0[!(se0$id %in% nf$id) & se0$id %in% a$id[viva], ],
        if (length(se)) do.call(rbind, se) else se0[0, ]
    )
    gone <- c(
        paste0("ctx_", setdiff(ind$id, a$id[viva])),
        paste0("rel_", setdiff(ind$id, a$id[viva]))
    )
    # lo que ya no sale
    ids_r <- c(
        paste0("ctx_", nf$id[nf$nivel1 != "contexto"]),
        paste0("rel_", nf$id[is.na(nf$nivel2) | nf$nivel2 == "no_aplicable"])
    )
    if (!seco) {
        if (length(nuevos) || length(c(gone, ids_r)))
            .rel_guardar(nuevos, c(gone, ids_r))
        utils::write.csv(ind2, fi, row.names = FALSE, fileEncoding = "UTF-8")
        utils::write.csv(se2, sef, row.names = FALSE, fileEncoding = "UTF-8")
    }
    ex_ids <- vapply(
        relativo_exportar(), function(z) sub("^(ctx|rel)_", "", z$id), ""
    )
    a$contraste_relativo <- a$id %in% ex_ids
    a$nivel1 <- ind2$nivel1[match(a$id, ind2$id)]
    a$nivel2 <- ind2$nivel2[match(a$id, ind2$id)]
    if (!seco)
        utils::write.csv(
            a[, c(
                "id", "tipo", "estado", "literal", "regla_abs", "ambito",
                "denominadores", "contraste_relativo", "nivel1", "nivel2"
            )],
            file.path(d, "detectadas.csv"),
            row.names = FALSE, fileEncoding = "UTF-8"
        )
    message(sprintf(
        "Relativo: nivel 1 = %d contextos, %d sin extraer; nivel 2 = %s",
        sum(ind2$nivel1 == "contexto", na.rm = TRUE),
        sum(ind2$nivel1 == "sin_extraer", na.rm = TRUE),
        paste(
            names(table(ind2$nivel2)), table(ind2$nivel2),
            sep = ": ", collapse = " · "
        )
    )) # (el NA de nivel 2 son las frases sin superlativo)
    invisible(
        list(detectadas = a, indice = ind2, sin_extraer = se2, nuevos = nuevos)
    )
}
