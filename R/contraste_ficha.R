# =============================================================================
# contraste_ficha.R  —  Comparación determinista a partir de la ficha de la API
#
# La API (procesos/30_analizar/api_fuentes.py) solo EXTRAE una ficha por frase:
# serie_clave,
# periodo, unidad, ámbito y valor_dicho. Aquí contrasta una regla fija y
# pública, sin modelo: toma serie + periodo + valor de la ficha, busca la cifra
# en la serie oficial descargada y archivada, y escribe coincide / no_coincide
# con autor «regla:<serie>-ficha-v1» (la clave de series.csv). Mismos datos,
# mismo resultado. Nunca marca «verificado».
#
# Series con proveedor (todas descargables y archivadas con sha256):
#   ine_ipc (tabla 76134, índice general), ine_epa (65219, 65218, 65109),
#   seg_afiliacion (xlsx de afiliación media), boe_smi
#   (modelo/contraste/smi_boe.csv),
#   ine_compraventas (6150), ine_hipotecas (13896), eurostat_deuda_deficit
#   (deuda trimestral).
#
# Qué se compara: de cada serie salen las cantidades comparables del periodo
# (nivel, variación mensual, trimestral, interanual, acumulada del año o entre
# dos fechas, en valor y en %). El texto de la ficha y de la frase decide el
# tipo si lo dice («interanual», «en el trimestre», «mensual»). Reglas:
#   - cada cifra de valor_dicho (sin años ni «N años») debe casar con una
#     cantidad
#     del tipo elegido: coincide si todas casan;
#   - no coincide solo si el tipo está dicho de forma explícita (o es el único
#     posible) y alguna cifra no casa; si no, la frase sigue como estaba;
#   - tolerancias: % ±0,15 con decimales y ±0,5 si va entero; cantidades ±5 %,
#     o el redondeo de «22,7 millones»; el doble con «casi», «unos», «más de»…;
#     «por debajo / por encima del 100 %» se comprueban como desigualdad;
#   - fuera, sin regla: ámbito que no sea España, subgrupos (extranjeros,
#     mujeres,
#     comunidades…; los grupos ECOICOP del IPC sí: alimentos, restaurantes,
#     transporte…), periodos que no se puedan leer o sin dato publicado.
#
#   contraste_ficha(con, resultados)  una pasada sobre un resultados.jsonl o el
#   caché
#   contraste_ficha_dir(con)          todos los resultados.jsonl de
#   data/api/fuentes_*
# =============================================================================

.fi_pcs <- "(?:%|por ciento)"
.fi_mes <- c(
    enero = 1, febrero = 2, marzo = 3, abril = 4, mayo = 5, junio = 6,
    julio = 7, agosto = 8, septiembre = 9, setiembre = 9, octubre = 10,
    noviembre = 11, diciembre = 12, ene = 1, feb = 2, mar = 3, abr = 4, may = 5,
    jun = 6, jul = 7, ago = 8, sep = 9, oct = 10, nov = 11, dic = 12
)

# --- claves de periodo -------------------------------------------------------
.fi_kM <- function(y, m) sprintf("%dM%02d", y, m)
.fi_kT <- function(y, q) sprintf("%dT%d", y, q)
.fi_ant <- function(k, n = 1L) { # n periodos atrás (mes, trimestre o año)
    if (grepl("M", k)) {
        y <- as.integer(substr(k, 1, 4))
        m <- as.integer(substr(k, 6, 7)) - n
        while (m < 1) {
            m <- m + 12
            y <- y - 1
        }
        .fi_kM(y, m)
    } else if (grepl("T", k)) {
        y <- as.integer(substr(k, 1, 4))
        q <- as.integer(substr(k, 6, 6)) - n
        while (q < 1) {
            q <- q + 4
            y <- y - 1
        }
        .fi_kT(y, q)
    } else as.character(as.integer(k) - n)
}

# --- lectura del periodo de la ficha ------------------------------------------
# Devuelve list(tipo = "punto"/"rango", a, b) con a y b = list(y, m, q) (m o q
# pueden ser NA)
.fi_punto <- function(s) {
    s <- tolower(trimws(s))
    m <- regmatches(s, regexec("^(\\d{4})-(\\d{2})-(\\d{2})$", s))[[1]]
    if (length(m) && as.integer(m[3]) <= 12) return(list(
        y = as.integer(m[2]), m = as.integer(m[3]), q = NA, d = as.Date(s)
    ))
    m <- regmatches(s, regexec("^(\\d{4})[-/ ]?m?(\\d{1,2})$", s))[[1]]
    if (length(m) && as.integer(m[3]) <= 12) return(
        list(y = as.integer(m[2]), m = as.integer(m[3]), q = NA)
    )
    m <- regmatches(s, regexec("^([1-4])\\s*t\\s*(\\d{4})$", s))[[1]]
    if (length(m)) return(
        list(y = as.integer(m[3]), m = NA, q = as.integer(m[2]))
    )
    m <- regmatches(s, regexec("^(\\d{4})[-\\s]?[tq]\\s*([1-4])$", s))[[1]]
    if (length(m)) return(
        list(y = as.integer(m[2]), m = NA, q = as.integer(m[3]))
    )
    m <- regmatches(
        s,
        regexec("^([[:alpha:]]+)\\.?\\s+(?:de\\s+)?(\\d{4})$", s, perl = TRUE)
    )[[1]]
    if (length(m) && !is.na(.fi_mes[m[2]])) return(
        list(y = as.integer(m[3]), m = unname(.fi_mes[m[2]]), q = NA)
    )
    m <- regmatches(s, regexec("^(\\d{4})$", s))[[1]]
    if (length(m)) return(list(y = as.integer(m[2]), m = NA, q = NA))
    NULL
}
.fi_periodo <- function(p) {
    p <- tolower(trimws(p %||% ""))
    if (!nzchar(p)) return(NULL)
    # «enero-septiembre 2026»
    m <- regmatches(
        p,
        regexec(
            "^([[:alpha:]]+)\\s*[-–]\\s*([[:alpha:]]+)\\s+(\\d{4})$",
            p, perl = TRUE
        )
    )[[1]]
    if (length(m) && !is.na(.fi_mes[m[2]]) && !is.na(.fi_mes[m[3]]))
        return(list(
            tipo = "rango",
            a = list(
                y = as.integer(m[4]), m = unname(.fi_mes[m[2]]) - 1L, q = NA
            ),
            b = list(y = as.integer(m[4]), m = unname(.fi_mes[m[3]]), q = NA),
            a_inicio = TRUE
        ))
    # «mes año-año»
    m <- regmatches(
        p,
        regexec(
            "^([[:alpha:]]+\\.?\\s+\\d{4})\\s*[-–]\\s*(\\d{4})$",
            p, perl = TRUE
        )
    )[[1]]
    if (length(m)) {
        a <- .fi_punto(m[2])
        if (!is.null(a)) return(list(
            tipo = "rango", a = a,
            b = list(y = as.integer(m[3]), m = NA, q = NA)
        ))
    }
    partes <- strsplit(
        p,
        "\\s*[-–]\\s*(?=\\d{4}|[1-4]\\s*t|[[:alpha:]]+\\s+\\d{4})",
        perl = TRUE
    )[[1]]
    if (length(partes) == 1) {
        a <- .fi_punto(partes)
        return(if (is.null(a)) NULL else list(tipo = "punto", a = a))
    }
    if (length(partes) == 2) {
        a <- .fi_punto(partes[1])
        b <- .fi_punto(partes[2])
        if (!is.null(a) && !is.null(b)) return(
            list(tipo = "rango", a = a, b = b)
        )
    }
    NULL
}

# --- cifras de valor_dicho ----------------------------------------------------
.fi_cifras <- function(txt) {
    tx <- tolower(txt)
    g <- gregexpr(
        paste0(
            "(\\d{1,3}(?:\\.\\d{3})+|\\d+(?:,\\d+)?)\\s*(millones|mil\\b|%|",
            "por ",
            "ciento)?"
        ),
        tx, perl = TRUE
    )[[1]]
    if (g[1] < 0) return(data.frame())
    s <- regmatches(tx, list(g))[[1]]
    ini <- as.integer(g)
    fin <- ini + attr(g, "match.length") - 1L
    out <- lapply(seq_along(s), function(i) {
        m <- regmatches(
            s[i],
            regexec(
                paste0(
                    "^(\\d{1,3}(?:\\.\\d{3})+|\\d+(?:,\\d+)?)\\s*(millones|",
                    "mil|%|por ",
                    "ciento)?"
                ),
                s[i], perl = TRUE
            )
        )[[1]]
        num <- as.numeric(
            sub(",", ".", gsub("\\.(?=\\d{3})", "", m[2], perl = TRUE))
        )
        u <- m[3]
        pct <- u %in% c("%", "por ciento")
        despues <- substr(tx, fin[i] + 1, fin[i] + 14)
        # años
        if (
            !pct &&
                is.na(match(u, c("millones", "mil"))) &&
                grepl("^(19|20)\\d{2}$", m[2])
        ) return(NULL)
        if (grepl(
            "^\\s*(a[ñn]os?|mes(es)?|d[ií]as?|semanas?|trimestres?)\\b", despues
        )) return(NULL)
        data.frame(
            num = num * switch(if (is.na(u) || !nzchar(u)) "x" else u,
                millones = 1e6, mil = 1e3, 1
            ), pct = pct, dec = grepl(",", m[2]),
            rel = if (grepl(
                paste0(
                    "(por debajo|menos de|inferior|bajo ",
                    "el|por debajo del)\\s*(el |del ", "|de )?$"
                ),
                substr(tx, max(1, ini[i] - 22), ini[i] - 1)
            )) "<" else if (grepl(
                paste0(
                    "(por encima|m[áa]s de|superior|supera|superar|barrera|",
                    "sobre ",
                    "el)\\s*(el |del |de )?$"
                ),
                substr(tx, max(1, ini[i] - 22), ini[i] - 1)
            )) ">" else "=",
            stringsAsFactors = FALSE
        )
    })
    do.call(rbind, out) %||% data.frame()
}

# --- proveedores: series descargadas y archivadas -----------------------------
.fi_cargar <- function(con, quienes) {
    P <- list()
    pag <- function(x) x
    ine <- function(t, titulo, serie) .of_doc(
        con, "INE",
        sprintf("https://www.ine.es/jaxiT3/files/t/es/csv_bdsc/%s.csv", t),
        sprintf("%s (tabla %s)", titulo, t), serie, "csv",
        paste0("https://www.ine.es/jaxiT3/Tabla.htm?t=", t)
    )
    if ("ine_ipc" %in% quienes) {
        d <- ine(
            76134, "IPC: tasa de variación del índice general nacional",
            "IPC general"
        )
        t <- utils::read.csv2(
            .of_ruta(con, d), encoding = "UTF-8", stringsAsFactors = FALSE,
            check.names = FALSE
        )
        names(t) <- c("tipo", "grupo", "periodo", "valor")
        t <- t[t$grupo == "Índice general", ]
        t$valor <- as.numeric(sub(",", ".", t$valor))
        g <- function(tp) {
            x <- t[t$tipo == tp, ]
            x <- stats::setNames(x$valor, x$periodo)
            x[order(names(x))]
        }
        P$ine_ipc <- list(
            doc = d, grano = "M",
            pct = list(
                anual = g("Variación anual"), mensual = g("Variación mensual"),
                ano_corrido = g("Variación en lo que va de año")
            )
        )
        # grupos ECOICOP (tabla 76135): alimentos, restaurantes, transporte…
        d2 <- ine(
            76135, "IPC: variaciones por grupos ECOICOP", "IPC por grupos"
        )
        t2 <- utils::read.csv2(
            .of_ruta(con, d2), encoding = "UTF-8", stringsAsFactors = FALSE,
            check.names = FALSE
        )
        names(t2) <- c("grupo", "tipo", "periodo", "valor")
        t2$valor <- as.numeric(sub(",", ".", t2$valor))
        t2 <- t2[!is.na(t2$valor) & t2$grupo != "Índice general", ]
        P$ine_ipc$grupos <- lapply(split(t2, t2$grupo), function(z) {
            h <- function(tp) {
                x <- z[z$tipo == tp, ]
                x <- stats::setNames(x$valor, x$periodo)
                x[order(names(x))]
            }
            list(
                doc = d2, grano = "M",
                pct = list(
                    anual = h("Variación anual"),
                    mensual = h("Variación mensual"),
                    ano_corrido = h("Variación en lo que va de año")
                )
            )
        })
    }
    if ("ine_epa" %in% quienes) {
        s <- list()
        doc <- NA
        for (k in c(tasa = "65219", parados = "65218", ocupados = "65109")) {
            d <- ine(k, "EPA", "Encuesta de Población Activa")
            doc <- d
            t <- utils::read.csv2(
                .of_ruta(con, d), encoding = "UTF-8", stringsAsFactors = FALSE,
                check.names = FALSE, colClasses = "character"
            )
            names(t)[1:2] <- c("edad", "sexo")
            names(t)[ncol(t) - 1:0] <- c("periodo", "valor")
            t <- t[
                t$edad == "Total" &
                    t$sexo == "Ambos sexos" &
                    (
                        if ("Unidad" %in% names(t)) t$Unidad ==
                            "Valor absoluto" else TRUE
                    ),
            ]
            v <- as.numeric(sub(",", ".", gsub("\\.", "", t$valor)))
            x <- stats::setNames(
                if (
                    names(which(
                        c(
                            tasa = "65219", parados = "65218",
                            ocupados = "65109"
                        ) ==
                            k
                    )) ==
                        "tasa"
                ) v else v * 1000,
                t$periodo
            )
            x <- x[!is.na(x)]
            s[[names(which(
                c(tasa = "65219", parados = "65218", ocupados = "65109") ==
                    k
            ))]] <- x[order(names(x))]
        }
        P$ine_epa <- list(
            doc = doc, grano = "T", tasa = s$tasa,
            niveles = list(parados = s$parados, ocupados = s$ocupados)
        )
    }
    if ("seg_afiliacion" %in% quienes) {
        u <- paste0("https://www.seg-social.es/wps/wcm/connect/wss/5ccf558a-86",
                     "8f-48b3-b832-04fe9f524960/19_Serie+afiliaci%C3%B3n+media",
                     "+por+reg%C3%ADmenes+%28Total+Sistema%29.xlsx?MOD=AJPERES")
        d <- .of_doc(
            con, "Seguridad Social", u,
            "Afiliados medios en alta por regímenes, total del sistema",
            "Afiliación media", "xlsx",
            paste0("https://www.seg-social.es/wps/portal/wss/internet/Estadist",
                    "icasPresupuestosEstudios/Estadisticas/EST8/EST10/EST290/E",
                    "ST291")
        )
        x <- as.data.frame(readxl::read_excel(
            .of_ruta(con, d), col_names = FALSE, .name_repair = "minimal"
        ))
        jt <- which(trimws(unlist(x[2, ])) == "TOTAL SISTEMA")
        f <- grepl(
            paste0("^(", paste(names(.MESES), collapse = "|"), ") \\d{4}$"),
            tolower(trimws(x[[1]]))
        )
        per <- tolower(trimws(x[[1]][f]))
        tot <- stats::setNames(
            as.numeric(x[[jt]][f]), sprintf(
                "%sM%02d", sub(".* ", "", per), .MESES[sub(" .*", "", per)]
            )
        )
        tot <- tot[!is.na(tot)]
        P$seg_afiliacion <- list(
            doc = d, grano = "M",
            niveles = list(afiliados = tot[order(names(tot))])
        )
    }
    if ("boe_smi" %in% quienes) {
        s <- utils::read.csv(
            file.path(.raiz(), "modelo/contraste/smi_boe.csv"),
            stringsAsFactors = FALSE
        )
        doc <- DBI::dbGetQuery(
            con,
            paste0(
                "SELECT id FROM acervo_documento WHERE ",
                "url LIKE '%BOE-A-2026-3815%' LIMIT ", "1"
            )
        )$id
        P$boe_smi <- list(
            doc = if (length(doc)) doc else NA, grano = "A",
            niveles = list(
                smi = stats::setNames(s$euros_mes, as.character(s$anio))
            ),
            mensual14 = TRUE
        )
    }
    viv <- function(t, titulo, serie, filtro) {
        d <- ine(t, titulo, serie)
        tt <- .ine_csv(.of_ruta(con, d))
        tt <- filtro(tt)
        x <- stats::setNames(tt$v, tt$p)
        x <- x[!is.na(x)]
        list(
            doc = d, grano = "M",
            niveles = list(operaciones = x[order(names(x))])
        )
    }
    if ("ine_compraventas" %in% quienes) P$ine_compraventas <- viv(
        6150, "INE, ETDP: compraventas de viviendas",
        "Compraventa de viviendas (ETDP)",
        function(t) {
            t <- t[t[[1]] == "Total Nacional" & t[[4]] == "Viviendas: Total", ]
            data.frame(p = t[[5]], v = t[[6]])
        }
    )
    if ("ine_hipotecas" %in% quienes) P$ine_hipotecas <- viv(
        13896, "INE, hipotecas sobre viviendas", "Hipotecas (INE)",
        function(t) {
            t <- t[t[[1]] == "Total Nacional" & t[[2]] == "Viviendas" & t[[
                3
            ]
            ] == "Número de hipotecas", ]
            data.frame(p = t[[4]], v = t[[5]])
        }
    )
    if ("eurostat_deuda_deficit" %in% quienes) {
        d <- .of_doc(
            con, "Eurostat", sprintf(
                paste0("%s/gov_10q_ggdebt?format=JSON&lang=EN&geo=ES&sector=S1",
                        "3&unit=PC_GDP&na_item=GD&sinceTimePeriod=2015-Q1"),
                .EUROSTAT
            ),
            paste0(
                "Eurostat: deuda bruta de las administraciones ",
                "públicas, % del PIB, trimestral, ", "España (gov_10q_ggdebt)"
            ),
            "Eurostat deuda y déficit", "json",
            paste0("https://ec.europa.eu/eurostat/databrowser/view/gov_10q_ggd",
                    "ebt/default/table")
        )
        q <- .eurostat_leer(.of_ruta(con, d))
        x <- stats::setNames(q$valor, sub("-Q", "T", q$time))
        P$eurostat_deuda_deficit <- list(
            doc = d, grano = "T", pct = list(deuda_pib = x[order(names(x))])
        )
    }
    if ("bce_euribor" %in% quienes) {
        e <- .mk_euribor_series(con)
        P$bce_euribor <- list(
            doc = e$mensual$doc, grano = "M",
            pct = list(euribor_12m = e$mensual$x[order(names(e$mensual$x))])
        )
    }
    if ("ree_electricidad" %in% quienes) {
        r <- .mk_ree_mensual(con)
        P$ree_electricidad <- list(
            doc = r$doc, grano = "M", niveles = list(
                mercado_diario = r$pool, precio_total = r$total
            ),
            dia_fn = function(f) {
                o <- .mk_omie_dia(con, f)
                if (is.null(o)) NULL else list(doc = o$doc, v = o$media)
            }
        )
    }
    if ("ue_carburantes" %in% quienes) {
        o <- .mk_oil_serie(con)
        P$ue_carburantes <- list(
            doc = o$doc, grano = "D", max_dias = 10,
            dia = list(gasolina_95 = o$gasolina, gasoleo = o$diesel)
        )
    }
    if ("ine_extranjeros" %in% quienes) {
        e <- .mk_ecp(con)
        P$ine_extranjeros <- list(
            doc = e$nacimiento$doc, grano = "D", max_dias = 400,
            dia = list(
                extranjeros_nacidos_fuera = e$nacimiento$ext,
                extranjeros_nacionalidad = e$nacionalidad$ext,
                poblacion_total = e$nacimiento$total
            ),
            dia_pct = list(
                pct_nacidos_fuera = e$nacimiento$ext / e$nacimiento$total * 100,
                pct_extranjeros = e$nacionalidad$ext /
                    e$nacionalidad$total *
                    100
            )
        )
    }
    P
}

# --- cantidades comparables de una serie en un periodo ------------------------
.fi_clave <- function(pt, grano) {
    if (is.null(pt)) return(NA_character_)
    if (grano == "M") return(
        if (is.na(pt$m)) NA_character_ else .fi_kM(pt$y, pt$m)
    )
    if (grano == "T") return(
        if (is.na(pt$q)) NA_character_ else .fi_kT(pt$y, pt$q)
    )
    as.character(pt$y)
}
.fi_ultimo <- function(x, y, grano) {
    k <- names(x)[substr(names(x), 1, 4) == as.character(y)]
    if (length(k)) max(k) else NA_character_
}
.fi_cand <- function(S, per, texto) {
    g <- S$grano
    out <- list()
    add <- function(tipo, que, valor, pct, signo = NULL) if (
        length(valor) == 1 &&
            !is.na(valor)
    ) out[[length(out) + 1]] <<- list(
        tipo = tipo, que = que, valor = valor, pct = pct
    )
    ch <- function(x, a, b, nm, pc = TRUE, tipo = "acumulada") {
        if (is.na(a) || is.na(b) || is.na(x[a]) || is.na(x[b])) return(
            invisible()
        )
        add(
            tipo, sprintf("%s, variación absoluta de %s a %s", nm, a, b),
            unname(x[b] - x[a]), FALSE
        )
        if (pc && x[a] != 0) add(
            tipo, sprintf("%s, variación relativa de %s a %s", nm, a, b),
            unname((x[b] / x[a] - 1) * 100), TRUE
        )
    }
    rango <- per$tipo == "rango"
    # una fecha concreta: serie diaria/semanal o archivo de OMIE
    if (!rango && !is.null(per$a$d)) {
        d <- per$a$d
        for (nm in names(S$dia)) {
            u <- .mk_ult(S$dia[[nm]], d, S$max_dias %||% 10)
            if (!is.null(u)) {
                add(
                    "nivel", sprintf("%s el %s", nm, names(u)[1]), unname(u[1]),
                    FALSE
                )
                u0 <- .mk_ult(S$dia[[nm]], as.Date(names(u)[
                    1
                ]) - 364, S$max_dias %||% 10)
                if (!is.null(u0)) add(
                    "anual",
                    sprintf(
                        "%s, variación de %s a %s", nm, names(u0)[1],
                        names(u)[1]
                    ),
                    (unname(u[1]) / unname(u0[1]) - 1) * 100, TRUE
                )
            }
        }
        for (nm in names(S$dia_pct)) {
            u <- .mk_ult(S$dia_pct[[nm]], d, S$max_dias %||% 10)
            if (!is.null(u)) add(
                "nivel", sprintf("%s el %s", nm, names(u)[1]), unname(u[1]),
                TRUE
            )
        }
        if (!is.null(S$dia_fn)) {
            o <- S$dia_fn(d)
            if (!is.null(o)) add(
                "nivel", sprintf("media diaria OMIE el %s", format(d)), o$v,
                FALSE
            )
        }
        return(out)
    }
    # periodo mensual o anual sobre una serie semanal: media del periodo
    if (!rango && identical(g, "D")) {
        for (nm in names(S$dia)) {
            x <- S$dia[[nm]]
            f <- as.Date(names(x))
            sel <- if (!is.na(per$a$m)) format(f, "%Y-%m") == sprintf(
                "%d-%02d", per$a$y, per$a$m
            ) else format(f, "%Y") == as.character(per$a$y)
            if (any(sel)) add(
                "nivel",
                sprintf(
                    "%s, media de %s", nm,
                    if (!is.na(per$a$m)) sprintf(
                        "%d-%02d", per$a$y, per$a$m
                    ) else per$a$y
                ),
                mean(x[sel]), FALSE
            )
        }
        return(out)
    }
    if (!rango) {
        k <- .fi_clave(per$a, g)
        if (is.na(k)) return(list())
        lag <- c(M = 12L, T = 4L, A = 1L)[[g]]
        for (nm in names(S$pct)) {
            x <- S$pct[[nm]]
            if (!is.na(x[k])) add(
                if (nm == "mensual") "mensual" else if (
                    nm ==
                        "anual"
                ) "anual" else if (
                    nm ==
                        "ano_corrido"
                ) "acumulada" else "nivel",
                sprintf("%s (%s)", nm, k), unname(x[k]), TRUE
            )
        }
        for (nm in names(S$niveles)) {
            x <- S$niveles[[nm]]
            if (!is.na(x[k])) add(
                "nivel", sprintf("%s, nivel en %s", nm, k), unname(x[k]), FALSE
            )
            ch(
                x, .fi_ant(k, 1L), k, nm,
                tipo = if (g == "M") "mensual" else if (
                    g ==
                        "T"
                ) "trimestral" else "anual"
            )
            ch(x, .fi_ant(k, lag), k, nm, tipo = "anual")
            if (g == "M") ch(
                x, .fi_kM(per$a$y - 1L, 12L), k, nm, tipo = "acumulada"
            )
        }
        if (!is.null(S$tasa)) {
            x <- S$tasa
            if (!is.na(x[k])) add(
                "nivel", sprintf("tasa de paro en %s", k), unname(x[k]), TRUE
            )
            for (l in list(c(1L, "trimestral"), c(4L, "anual"))) {
                a <- .fi_ant(k, as.integer(l[1]))
                if (!is.na(x[k]) && !is.na(x[a])) add(
                    l[2],
                    sprintf(
                        "tasa de paro: variación de %s a %s (puntos)", a, k
                    ),
                    unname(x[k] - x[a]), FALSE
                )
            }
        }
    } else {
        ya <- per$a$y
        yb <- per$b$y
        if (g == "M") {
            B <- if (!is.na(per$b$m)) .fi_kM(yb, per$b$m) else NA_character_
            if (is.na(B)) {
                src <- if (!is.null(
                    S$pct$mensual
                )) S$pct$mensual else S$niveles[[1]]
                B <- .fi_ultimo(src, yb, g)
            }
            As <- if (!is.na(per$a$m)) .fi_kM(ya, per$a$m) else c(
                .fi_kM(ya - 1L, 12L), .fi_kM(ya, 12L)
            )
            for (A in As) {
                # lectura «desde la media de ese año» (la base de muchos
                # titulares)
                if (
                    !is.null(S$pct$mensual) &&
                        is.na(per$a$m) &&
                        identical(A, As[1])
                ) {
                    mm <- S$pct$mensual
                    mm <- mm[!is.na(mm)]
                    idx <- stats::setNames(cumprod(1 + mm / 100), names(mm))
                    ky <- names(idx)[
                        substr(names(idx), 1, 4) ==
                            as.character(ya)
                    ]
                    if (length(ky) == 12 && !is.na(idx[B])) add(
                        "acumulada",
                        sprintf(
                            paste0(
                                "variación acumulada del ",
                                "índice desde la media de ",
                                "%d hasta %s (encadenando ",
                                "las variaciones mensuales)"
                            ),
                            ya, B
                        ),
                        (unname(idx[B]) / mean(idx[ky]) - 1) * 100, TRUE
                    )
                }
                if (!is.null(S$pct$mensual)) {
                    m <- S$pct$mensual
                    ks <- names(m)[names(m) > A & names(m) <= B]
                    if (
                        length(ks) &&
                            !anyNA(m[ks]) &&
                            .fi_ant(B, length(ks)) == A
                    ) add(
                        "acumulada",
                        sprintf(
                            paste0(
                                "variación acumulada del ",
                                "índice de %s a %s (encadenando ",
                                "las variaciones mensuales)"
                            ),
                            A, B
                        ),
                        (prod(1 + m[ks] / 100) - 1) * 100, TRUE
                    )
                }
                for (nm in names(S$niveles)) ch(S$niveles[[nm]], A, B, nm)
            }
        } else if (g == "T") {
            B <- if (!is.na(per$b$q)) .fi_kT(yb, per$b$q) else .fi_ultimo(
                S$tasa %||%
                    S$pct[[1]], yb, g
            )
            As <- if (!is.na(per$a$q)) .fi_kT(ya, per$a$q) else c(
                .fi_kT(ya - 1L, 4L), .fi_kT(ya, 4L)
            )
            for (A in As) for (nm in names(S$niveles)) ch(
                S$niveles[[nm]], A, B, nm
            )
        } else {
            for (nm in names(S$niveles)) ch(
                S$niveles[[nm]], as.character(ya), as.character(yb), nm
            )
        }
    }
    out
}

# Lectura por niveles dichos («de 600 a 1.221 euros», «23 millones frente a
# 17»): busca en la serie los dos periodos cuyos
# valores casan con las dos cifras; el año de inicio se deduce del valor, no de
# lo que infiera la API.
.fi_niveles_dichos <- function(
    S, cif, filtro = NULL, ap = FALSE, anios_dichos = character()
) {
    c1 <- cif[!cif$pct, ]
    if (nrow(c1) != 2 || is.null(S$niveles)) return(NULL)
    # criterio común
    tol <- function(v) abs(v) * tolerancia_rel(v, if (ap) "casi" else "")
    for (nm in names(S$niveles)) {
        if (!is.null(filtro) && !filtro(nm)) next
        x <- S$niveles[[nm]]
        K <- lapply(c1$num, function(v) {
            h <- !is.na(x) & abs(x - v) <= tol(v)
            if (!length(anios_dichos) && sum(h) > 1) h <- h & abs(x - v) <= min(
                abs(x - v)[h]
            ) + 1e-9
            names(x)[h]
            # con margen ±5 % caben varios periodos: se queda el más cercano
            # (empates, ambiguos)
        })
        # el periodo de inicio sale del valor: si la frase nombra años, el par
        # debe incluir uno; si no, cada cifra debe casar con un solo año
        if (
            !length(anios_dichos) &&
                any(vapply(
                    K, function(k) length(unique(substr(k, 1, 4))) != 1, TRUE
                ))
        ) next
        for (ij in list(c(1, 2), c(2, 1))) for (a in K[[ij[1]]]) for (
            b in rev(sort(K[[ij[2]]]))
        ) if (
            b > a &&
                (
                    !length(anios_dichos) ||
                        substr(a, 1, 4) %in% anios_dichos ||
                        substr(b, 1, 4) %in% anios_dichos
                )
        )
            return(
                sprintf(
                    "%s: nivel %s en %s y %s en %s", nm, format(
                        round(x[[a]], 1), big.mark = ".", decimal.mark = ","
                    ),
                    a,
                    format(round(x[[b]], 1),
                        big.mark = ".", decimal.mark = ","
                    ), b
                )
            )
    }
    NULL
}

.fi_tipo_dicho <- function(t) {
    if (grepl(
        "mensual|mes anterior|respecto al mes|intermensual", t, perl = TRUE
    )) "mensual"
    else if (grepl(
        paste0(
            "interanual|en un a[ñn]o|[úu]ltimo a[ñn]o|hace ",
            "un a[ñn]o|mismo mes|mismo periodo|mismo ", "trimestre|\\banual"
        ),
        t, perl = TRUE
    )) "anual"
    else if (grepl(
        "trimestral|en el trimestre|trimestre anterior|respecto al trimestre",
        t, perl = TRUE
    )) "trimestral"
    else if (grepl(
        "acumulad|en lo que va de|en los primeros|desde el inicio", t,
        perl = TRUE
    )) "acumulada"
    else NA_character_
}

#' Contrastar con la ficha de la API: serie + periodo + valor, sin modelo
#'
#' @param resultados rutas de resultados.jsonl o del caché de api_fuentes.py (la
#' primera ficha de cada frase manda)
#' @param solo_coincide TRUE (por defecto, interruptor de seguridad):
#' nunca escribe «no coincide»; opción `realidad.ficha_solo_coincide`
#' @param aplicar FALSE: solo calcula y devuelve la tabla, sin escribir en
#' `afirmacion`
#' @export
contraste_ficha <- function(
    con, resultados = file.path(.raiz(), "data/api/fuentes_cache.jsonl"),
    aplicar = TRUE,
    solo_coincide = getOption("realidad.ficha_solo_coincide", TRUE)
) {
    resultados <- resultados[file.exists(resultados)]
    if (!length(resultados)) return(invisible(data.frame()))
    # varios ficheros: la primera ficha de cada frase manda (los pilotos más
    # recientes antes que el caché)
    fichas <- unlist(lapply(
        resultados,
        function(rf) lapply(
            readLines(rf, warn = FALSE, encoding = "UTF-8"),
            function(l) {
                x <- tryCatch(
                    jsonlite::fromJSON(l, simplifyVector = FALSE),
                    error = function(e) NULL
                )
                if (is.null(x$res)) NULL else x$res
            }
        )
    ), recursive = FALSE)
    fichas <- Filter(Negate(is.null), fichas)
    fichas <- fichas[!duplicated(vapply(fichas, function(f) f$id, ""))]
    reglas <- contraste_reglas_serie()
    con_prov <- c(
        "ine_ipc", "ine_epa", "seg_afiliacion", "boe_smi", "ine_compraventas",
        "ine_hipotecas", "eurostat_deuda_deficit", "bce_euribor",
        "ree_electricidad", "ue_carburantes", "ine_extranjeros"
    )
    fichas <- Filter(
        function(f) isTRUE(f$contrastable) && f$serie_clave %in% con_prov,
        fichas
    )
    if (!length(fichas)) {
        message("Fichas: ninguna con serie con proveedor")
        return(invisible(data.frame()))
    }
    ids <- vapply(fichas, function(f) f$id, "")
    # idempotente: lo que esta regla contrastó antes vuelve a pendiente y se
    # rehace
    if (aplicar && length(ids))
        DBI::dbExecute(con, sprintf("UPDATE afirmacion
            SET estado = 'pendiente', documento_id = NULL, nota_contraste =
                NULL, contrastado_por = NULL
            WHERE contrastado_por LIKE 'regla:%%-ficha-v_' AND verificado_por
                IS NULL AND id IN (%s)", .lista_sql(ids)))
    L <- DBI::dbGetQuery(
        con,
        sprintf(
            paste0(
                "SELECT a.id, a.literal, a.estado, ",
                "a.contrastado_por, a.verificado_por ",
                "FROM afirmacion a WHERE a.id IN (%s)"
            ),
            .lista_sql(ids)
        )
    )
    P <- .fi_cargar(con, unique(vapply(fichas, function(f) f$serie_clave, "")))
    sub_g <- paste0(
        "alimento|pescado|carne|tomate|pl[áa]tano|verdura|fruta|huevo|aceite|",
        "cesta|extranjer|mujer|j[óo]ven|regi[óo]n|comunidad|sector|provinc|",
        "nacionalidad|agricultura|construcci|servicios|industria|subyacente|",
        "electricidad|combustible|carburante|vivienda ",
        "nueva|autonom|sin ocupar|per c[áa]pita"
    )
    res <- list()
    for (f in fichas) {
        fila <- L[L$id == f$id, ]
        if (!nrow(fila)) next
        if (!is.na(fila$verificado_por) && nzchar(fila$verificado_por)) next
        if (!(
            fila$estado == "pendiente" ||
                (
                    !is.na(fila$contrastado_por) &&
                        fila$contrastado_por == "regla:triaje-v1"
                )
        )) next
        serie <- f$serie_clave
        S <- P[[serie]]
        r <- function(estado, nota = "") res[[length(res) + 1]] <<- data.frame(
            id = f$id, serie = serie, estado = estado, nota = nota,
            literal = fila$literal, stringsAsFactors = FALSE
        )
        amb <- tolower(f$ambito %||% "")
        txt <- tolower(
            paste(f$serie_nombre, f$valor_dicho, f$unidad, fila$literal)
        )
        if (nzchar(amb) && !grepl("espa[ñn]a|nacional|total", amb)) {
            r("sin_regla", "ámbito no nacional")
            next
        }
        nom <- tolower(paste(f$serie_nombre, f$valor_dicho))
        blando <- FALSE
        grupo_ipc <- NULL
        if (serie == "ine_ipc" && !is.null(S$grupos)) {
            gm <- c(
                "alimento|cesta de la compra|comida" = "01 ",
                "restaurante|hosteler" = "11 ", "transporte" = "07 ",
                "vestido|ropa|calzado" = "03 ", "sanidad" = "06 ",
                "ense[ñn]anza|educaci[óo]n" = "10 "
            )
            hit <- names(gm)[vapply(
                names(gm), function(k) grepl(k, txt, perl = TRUE), TRUE
            )]
            if (length(hit) == 1) {
                gi <- grep(paste0("^", gm[[hit]]), names(S$grupos))
                if (length(gi) == 1) {
                    grupo_ipc <- names(S$grupos)[gi]
                    S <- S$grupos[[gi]]
                    blando <- grepl("cesta", txt)
                }
            }
            if (!is.null(grupo_ipc)) nom <- gsub(
                paste0("alimento|cesta de la compra|comida|restaurante|",
                        "hosteler|transporte|vestido|ropa|calzado|sanidad|",
                        "ense[ñn]anza|educaci[óo]n"),
                "", nom, perl = TRUE
            )
        }
        if (
            serie == "ine_ipc" &&
                is.null(grupo_ipc) &&
                !grepl(
                    "\\bipc\\b|inflaci|[íi]ndice de precios|precios al consumo",
                    txt, perl = TRUE
                )
        ) {
            r("sin_regla", "no dice que sea el IPC general")
            next
        }
        if (
            grepl(sub_g, nom, perl = TRUE) ||
                grepl("deuda", serie) && !grepl("deuda", txt)
        ) {
            r("sin_regla", "subgrupo u otra magnitud")
            next
        }
        per <- .fi_periodo(f$periodo)
        if (is.null(per)) {
            r("sin_regla", "periodo ilegible")
            next
        }
        cif <- .fi_cifras(f$valor_dicho %||% "")
        if (!nrow(cif)) {
            r("sin_regla", "sin cifra")
            next
        }
        ap <- grepl(
            paste0(
                "\\b(casi|unos|unas|cerca de|alrededor ",
                "de|en torno a|aproximadamente|rozando|m[áa]s ",
                "de|menos de|ronda)\\b"
            ),
            txt, perl = TRUE
        )
        # variable coherente con el texto (EPA: ocupados o parados)
        es_par <- grepl("parad|\\bparo\\b|desemple", txt, perl = TRUE)
        es_oc <- grepl("ocupad|empleo|trabaj|ocupaci|puestos", txt, perl = TRUE)
        filtro_var <- if (serie == "ine_epa" && es_par != es_oc) function(nm)
            if (es_par) grepl("parad", nm) else grepl("ocupad", nm) else NULL
        niv <- .fi_niveles_dichos(
            S, cif, filtro_var, ap,
            anios_dichos = unique(regmatches(
                paste(fila$literal, f$valor_dicho),
                gregexpr(
                    "\\b(19|20)\\d\\d\\b", paste(fila$literal, f$valor_dicho)
                )
            )[[1]])
        )
        if (
            serie == "ine_ipc" &&
                grepl("salar|sueldo", tolower(f$valor_dicho %||% ""))
        ) {
            r("sin_regla", "mezcla precios y salarios")
            next
        }
        if (!is.null(niv)) {
            r("coincide", paste0("niveles dichos: ", niv))
            next
        }
        cand <- .fi_cand(S, per, txt)
        if (!length(cand)) {
            r("sin_regla", "sin dato publicado del periodo")
            next
        }
        if (!is.null(filtro_var)) cand <- Filter(function(z) {
            b <- grepl("parados|tasa de paro", z$que)
            if (es_par) b else !b
        }, cand)
        if (!length(cand)) {
            r("sin_regla", "sin cantidad de esa variable")
            next
        }
        dicho <- .fi_tipo_dicho(txt)
        explicito <- !is.na(dicho) && any(
            vapply(cand, function(z) z$tipo == dicho, TRUE)
        )
        if (explicito) cand <- cand[
            vapply(cand, function(z) z$tipo == dicho, TRUE)
        ]
        if (per$tipo == "rango") explicito <- TRUE
        ap <- grepl(
            paste0(
                "\\b(casi|unos|unas|cerca de|alrededor ",
                "de|en torno a|aproximadamente|rozando|m[áa]s ",
                "de|menos de|ronda)\\b"
            ),
            txt, perl = TRUE
        )
        ok <- logical(nrow(cif))
        det <- character(nrow(cif))
        for (i in seq_len(nrow(cif))) {
            c1 <- cif[i, ]
            for (z in cand) {
                if (z$pct != c1$pct) next
                # «por debajo del 10 %» solo contra niveles, nunca contra
                # variaciones
                if (c1$rel != "=" && z$tipo != "nivel") next
                o <- abs(z$valor)
                v1 <- c1$num
                if (c1$pct) {
                    tol <- (if (c1$dec) 0.15 else 0.5) * (if (ap) 2 else 1)
                    m <- if (c1$rel == "<") o < v1 else if (
                        c1$rel ==
                            ">"
                    ) o > v1 else abs(o - v1) <= tol + 1e-9
                } else {
                    tol <- if (c1$dec && c1$num >= 1e5) max(
                        5e-2 * 1e6, 0
                    ) else NA
                    rel <- tolerancia_rel(c1$num, if (ap) "casi" else "")
                    m <- abs(o - v1) <= rel * abs(v1)
                    if (c1$rel == "<") m <- o < v1 else if (
                        c1$rel ==
                            ">"
                    ) m <- o > v1
                }
                if (isTRUE(m)) {
                    ok[i] <- TRUE
                    det[i] <- sprintf(
                        "%s = %s", z$que,
                        format(
                            round(z$valor, 2), big.mark = ".",
                            decimal.mark = ","
                        )
                    )
                    break
                }
            }
        }
        cue <- grepl(
            paste0(
                "20[0-3]\\d|enero|febrero|marzo|abril|mayo|junio|julio|agosto|",
                "septiembre|octubre|noviembre|diciembre|trimestre|[úu]ltimo ",
                "a[ñn]o|en un a[ñn]o|hace un a[ñn]o|mismo ",
                "mes|interanual|mensual|[úu]ltimo ", "dato"
            ),
            tolower(paste(fila$literal, f$valor_dicho))
        )
        # la deuda se publica con retraso: el periodo del que habla la frase
        # puede no estar en Eurostat
        unico <- (length(
            cand
        ) == 1 || explicito) && cue && !blando &&
            serie != "eurostat_deuda_deficit"
        if (all(ok)) r(
            "coincide",
            paste0(
                if (!is.null(grupo_ipc)) paste0(
                    "grupo ", grupo_ipc,
                    if (
                        blando
                    ) paste0(
                        " (la «cesta de la compra» se ",
                        "aproxima por alimentos y bebidas ", "no alcohólicas)"
                    ) else "",
                    ": "
                ) else "",
                paste(unique(det), collapse = "; ")
            )
        )
        else if (unico && length(cand)) r(
            "no_coincide",
            paste0(
                "dice ", f$valor_dicho, "; la serie da: ",
                paste(
                    utils::head(
                        vapply(
                            cand,
                            function(z) sprintf(
                                "%s = %s", z$que,
                                format(
                                    round(z$valor, 2), big.mark = ".",
                                    decimal.mark = ","
                                )
                            ),
                            ""
                        ),
                        3
                    ),
                    collapse = "; "
                )
            )
        )
        else r(
            "sin_regla",
            if (
                !cue
            ) "no casa, pero el periodo no está dicho en la frase" else paste0(
                "ninguna cantidad del periodo casa ", "y el tipo no está dicho"
            )
        )
    }
    out <- if (length(res)) do.call(rbind, res) else data.frame()
    if (nrow(out) && aplicar) {
        for (k in seq_len(nrow(out))) if (
            out$estado[k] == "coincide" ||
                (!solo_coincide && out$estado[k] == "no_coincide")
        ) {
            S <- P[[out$serie[k]]]
            afirmacion_contrastar(con, out$id[k], out$estado[k], S$doc,
                sprintf(
                    paste0(
                        "Ficha de la API (solo extrae): ",
                        "%s. Comparación fija con la ",
                        "serie oficial: %s. Tolerancia: ",
                        "±0,15 puntos con decimales, ",
                        "±0,5 si va entero, ±5 %% en ",
                        "cantidades; el doble con «casi», ", "«unos»…"
                    ),
                    fichas[[match(
                        out$id[k], vapply(fichas, function(f) f$id, "")
                    )]]$valor_dicho, out$nota[k]
                ),
                autor = sprintf("regla:%s-ficha-v2", out$serie[k])
            )
        }
    }
    if (nrow(out)) message(sprintf(
        paste0(
            "Fichas: %d con serie con proveedor ",
            "· %d coinciden · %d no coinciden · ", "%d sin regla"
        ),
        nrow(out), sum(out$estado == "coincide"),
        sum(out$estado == "no_coincide"), sum(out$estado == "sin_regla")
    ))
    invisible(out)
}

#' Contrastar con las fichas de todos los resultados.jsonl de data/api/fuentes_*
#' @export
contraste_ficha_dir <- function(con, aplicar = TRUE) {
    fs <- c(
        sort(
            Sys.glob(file.path(
                .raiz(), "data/api/fuentes_piloto_*/resultados.jsonl"
            )),
            decreasing = TRUE
        ),
        sort(
            Sys.glob(
                file.path(.raiz(), "data/api/fuentes_20*/resultados.jsonl")
            ),
            decreasing = TRUE
        ),
        file.path(.raiz(), "data/api/fuentes_cache.jsonl")
    )
    tryCatch(
        contraste_ficha(con, fs, aplicar),
        error = function(e) message("Ficha: ", conditionMessage(e))
    )
    invisible(TRUE)
}
