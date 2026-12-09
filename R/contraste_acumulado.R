# =============================================================================
# contraste_acumulado.R  —  «ha subido un X %» sin fecha: subida acumulada de
# precios (regla:ipc-acumulado-v1)
#
# Regla general y pública: se busca desde cuándo coincide la subida.
#  1. Serie oficial: IPC del INE, grupo 01 «Alimentos y bebidas no alcohólicas»
#   (IPC290755) o índice general (IPC290751),
#     índice mensual nacional, descargado con sha256 (Tempus DATOS_SERIE, tablas
# 24077/76135; robots.txt del INE: 404, sin restricción).
#  2. Hay un periodo en la frase («desde 2019», «en los últimos cinco años»,
#   «desde que gobierna Sánchez»): se acumula entre los meses
#     de inicio posibles de ese periodo y el último mes publicado en la fecha de
# emisión. Coincide si la cifra cae en el rango ±tolerancia.
#  3. No hay periodo («los alimentos han subido un 44 %»): se busca desde qué
#   mes la subida acumulada coincide con la cifra y se
#     comparan los inicios naturales de modelo/contraste/inicios_naturales.csv
# (Gobierno actual, legislatura, crisis de 2021).
#     Coincide si algún inicio natural cae dentro de la tolerancia.
#  4. Siempre en relativo (regla:relativo-v1): la misma subida frente al IPC
#   general y frente al coste salarial por trabajador
#     (INE, ETCL67, suma de cuatro trimestres para quitar la estacionalidad) del
# mismo periodo.
# Tolerancia: ±1 punto si la cifra va entera, ±0,5 con decimales (el doble con
# «casi», «alrededor de»…).
# Solo escribe «coincide» (convención de las reglas de demanda); lo demás queda
# en el registro .CD$log. Modo seco: options(realidad.cd_seco = TRUE).
# =============================================================================

.AC_VERSION <- "ipc-acumulado-v1"

.ac_ym <- function(a, m) a * 12L + (m - 1L) # mes absoluto
.ac_ym_txt <- function(ym) sprintf("%d-%02d", ym %/% 12L, ym %% 12L + 1L)
.ac_mes_es <- function(ym) paste(
    c(
        "enero", "febrero", "marzo", "abril", "mayo", "junio", "julio",
        "agosto", "septiembre", "octubre", "noviembre", "diciembre"
    )[ym %% 12L + 1L],
    ym %/% 12L
)

# Series: índice mensual de alimentos y general, y coste salarial trimestral
.ac_series <- function(con) {
    al <- .rel_ine_serie(
        con, "IPC290755", 400,
        paste0(
            "INE, IPC: alimentos y bebidas no alcohólicas, índice ",
            "nacional (grupo 01; tabla 76135, serie IPC290755)"
        ),
        "IPC alimentos (INE)", 76135
    )
    ge <- .rel_ine_serie(
        con, "IPC290751", 400,
        "INE, IPC: índice general nacional (tabla 24077, serie IPC290751)",
        "IPC (INE)", 24077
    )
    sa <- .rel_ine_serie(
        con, "ETCL67", 80,
        paste0(
            "INE, ETCL: coste salarial total por trabajador y mes (tabla ",
            "6030, serie ETCL67)"
        ),
        "Coste laboral (INE ETCL)", 6030
    )
    f <- function(z) stats::setNames(z$valor, .ac_ym(z$anyo, z$per))
    list(
        alimentos = f(al), general = f(ge),
        # trimestre → su último mes
        salario = stats::setNames(
            sa$valor, .ac_ym(sa$anyo, (sa$per - 19L) * 3L + 3L)
        ),
        docs = c(
            alimentos = attr(al, "doc"), general = attr(ge, "doc"),
            salario = attr(sa, "doc")
        )
    )
}

# Último mes del IPC publicado en la fecha de emisión (datos definitivos a mitad
# del mes siguiente)
.ac_ultimo <- function(emision, idx) {
    y <- as.integer(substr(emision, 1, 4))
    m <- as.integer(substr(emision, 6, 7))
    d <- as.integer(substr(emision, 9, 10))
    ym <- .ac_ym(y, m) - if (d >= 15L) 1L else 2L
    ym <- min(ym, max(as.integer(names(idx))))
    ym
}
.ac_acum <- function(idx, base, fin) {
    a <- idx[as.character(base)]
    b <- idx[as.character(fin)]
    (unname(b) / unname(a) - 1) * 100
}

.ac_inicios <- function(emision, fin) {
    f <- file.path(.raiz(), "modelo/contraste/inicios_naturales.csv")
    z <- utils::read.csv(f, encoding = "UTF-8", stringsAsFactors = FALSE)
    z <- z[as.Date(z$valido_desde) <= as.Date(emision), ]
    z$base <- .ac_ym(
        as.integer(substr(z$mes_base, 1, 4)),
        as.integer(substr(z$mes_base, 6, 7))
    )
    z[z$base < fin, ]
}

# Salario: suma de los cuatro trimestres que acaban en el trimestre que contiene
# el mes; NA si faltan
.ac_sal <- function(sal, ym) {
    q <- as.integer(names(sal))
    ym <- q[q >= ym][1] # trimestre que contiene (o sigue a) el mes
    if (is.na(ym)) return(NA_real_)
    k <- ym - c(0, 3, 6, 9)
    if (!all(as.character(k) %in% names(sal))) return(NA_real_)
    sum(sal[as.character(k)])
}
.ac_sal_ult <- function(sal, fin) {
    q <- as.integer(names(sal))
    max(q[q <= fin + 2L])
}

.ac_es1 <- function(x) trimws(
    format(round(x, 1), decimal.mark = ",", nsmall = 1)
)

# Periodo dicho en la frase → ventana de meses base (lo, hi) o NULL (sin
# periodo) o NA (periodo no interpretable)
.ac_periodo <- function(xl, fin) {
    yy <- function(s) {
        s <- as.integer(s)
        if (s < 100L) s + 2000L else s
    }
    # ¿qué guerra? ambiguo
    if (grepl(paste0("antes de la guerra|desde la guerra|desde el inicio de ",
                     "la ", "guerra|desde que empez[óo] la guerra"), xl))
                         return(NA)
    m <- regmatches(
        xl,
        regexec(
            paste0(
                "desde (?:el )?(?:mes de ",
                ")?(enero|febrero|marzo|abril|mayo|junio|julio|agosto|",
                "septiembre|octubre|noviembre|diciembre) ",
                "(?:de |del )?(?:a[ñn]o )?((?:19|20)\\d\\d)"
            ),
            xl, perl = TRUE
        )
    )[[1]]
    if (length(m)) {
        mm <- unname(.MESES[m[2]])
        b <- .ac_ym(as.integer(m[3]), mm) - 1L
        return(list(lo = b, hi = b, etq = paste("desde", m[2], m[3])))
    }
    m <- regmatches(
        xl,
        regexec(
            "desde (?:el )?(?:a[ñn]o )?((?:19|20)\\d\\d|\\d\\d)\\b(?! ?%)", xl,
            perl = TRUE
        )
    )[[1]]
    if (length(m)) {
        y <- yy(m[2])
        return(
            list(
                lo = .ac_ym(y - 1L, 12L), hi = .ac_ym(y, 12L),
                etq = paste0(
                    "desde ", y, " (cualquier mes de inicio de ese año)"
                )
            )
        )
    }
    m <- regmatches(
        xl,
        regexec(
            paste0(
                "(?:en|durante|a lo largo de|en estos|en los|en los ",
                "[úu]ltimos|en los pasados|en los ",
                "pr[óo]ximos)\\s+(?:estos |los |las )?(?:[úu]ltimos ",
                "|pasados ",
                ")?(\\d+|dos|tres|cuatro|cinco|seis|siete|ocho|nueve|diez) ",
                "a[ñn]os"
            ),
            xl, perl = TRUE
        )
    )[[1]]
    if (length(m)) {
        n <- suppressWarnings(as.integer(m[2]))
        if (is.na(n))
            n <- c(
                dos = 2L, tres = 3L, cuatro = 4L, cinco = 5L, seis = 6L,
                siete = 7L, ocho = 8L, nueve = 9L, diez = 10L
            )[[m[2]]]
        return(
            list(
                lo = fin - 12L * n - 6L, hi = fin - 12L * n + 6L,
                etq = sprintf("en %d años (±6 meses)", n)
            )
        )
    }
    m <- regmatches(
        xl,
        regexec(
            paste0(
                "\\b(\\d+|dos|tres|cuatro|cinco|seis|siete|ocho|nueve|diez) ",
                "a[ñn]os de (?:pedro|s[áa]nchez|este gobierno|el ",
                "gobierno|presidente|gobierno)"
            ),
            xl, perl = TRUE
        )
    )[[1]]
    if (length(m)) {
        n <- suppressWarnings(as.integer(m[2]))
        if (is.na(n))
            n <- c(
                dos = 2L, tres = 3L, cuatro = 4L, cinco = 5L, seis = 6L,
                siete = 7L, ocho = 8L, nueve = 9L, diez = 10L
            )[[m[2]]]
        return(
            list(
                lo = fin - 12L * n - 6L, hi = fin - 12L * n + 6L,
                etq = sprintf("en %d años de gobierno (±6 meses)", n)
            )
        )
    }
    # a qué años se refiere solo lo dice el contexto: sin regla
    if (grepl(paste0("(estos|esos) a[ñn]os|en este tiempo|en todo este tiempo|",
                     "en esa ", "[ée]poca"), xl)) return(NA)
    if (grepl("en (una|esta) d[ée]cada|en diez a[ñn]os|en 10 a[ñn]os", xl))
        return(
            list(
                lo = fin - 126L, hi = fin - 114L, etq = "en 10 años (±6 meses)"
            )
        )
    if (grepl(paste0("desde que (gobierna|lleg[óo]|est[áa]) (s[áa]nchez|este ",
        "gobierno|el gobierno)|desde la moci[óo]n de censura|desde que ",
        "(pedro )?s[áa]nchez"), xl)) return(list(lo = .ac_ym(2018, 5),
        hi = .ac_ym(2018, 5),
        etq = "desde el inicio del Gobierno (junio de 2018)"))
    if (grepl("desde la pandemia|desde el covid|desde el coronavirus", xl))
        return(
            list(
                lo = .ac_ym(2020, 2), hi = .ac_ym(2020, 3),
                etq = "desde la pandemia (feb.-mar. de 2020)"
            )
        )
    if (grepl(paste0("desde (hace|que)|desde ",
        "entonces|\\bdesde\\b|\\bhasta\\b|durante|a lo ",
        "largo|legislatura|mandato|d[ée]cada|a[ñn]os|en (el ",
        ")?(a[ñn]o|mes|semana)"), xl)) return(NA)
    NULL
}

#' Contrastar «ha subido un X %» (subida acumulada de precios, con o sin fecha)
#' con el IPC del INE
#'
#' Alimentos («alimentos», «la comida», «la cesta de la compra») → IPC grupo 01;
#' «los precios», «la inflación» → IPC general.
#' Ver cabecera de `R/contraste_acumulado.R` para la regla. Solo escribe
#' «coincide». Autor `regla:ipc-acumulado-v1`.
#' @export
contraste_ipc_acumulado <- function(con, autor = "regla:ipc-acumulado-v1") {
    S <- .ac_series(con)
    .cd_reset(con, autor)
    a <- DBI::dbGetQuery(con, "
        SELECT a.id, a.literal, substr(COALESCE(p.publicado_en,
                a.fecha_dicho, a.creado_en),
            1, 10) AS emision
        FROM afirmacion a
        LEFT JOIN transcripcion tr ON tr.id = substr(a.origen_id, 1,
            instr(a.origen_id, '#') - 1)
        LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id
        WHERE a.tipo = 'dato' AND a.origen_tipo != 'comentario_yt' AND
            a.verificado_por IS NULL AND ((a.estado = 'pendiente' AND
            a.contrastado_por IS NULL) OR a.contrastado_por IN
            ('regla:triaje-v1', 'regla:contexto-qwen-v1'))")
    a <- a[!duplicated(a$id) & !is.na(a$emision) & nchar(a$literal) <= 400, ]
    t_ali <-
        paste0("\\b(alimentos|la comida|cesta de la compra|alimentaci[óo]n|",
                "carrito de la compra)\\b")
    t_gen <- "\\b(los precios|inflaci[óo]n|coste de la vida|el ipc|precios)\\b"
    prod <-
        paste0("\\b(huevos?|aceite|caf[ée]|legumbres?|carnes?|pescados?|",
                "frut\\w+|hortaliza\\w*|verduras?|leche|pan|arroz|patatas?|",
                "az[úu]car|cebolla|tomates?|c[íi]tricos|vacuno|pollo|",
                "b[áa]sicos|frescos|sin elaborar|no elaborados|bebidas?|",
                "men[úu]|restaur\\w+|hoteles?|menus?|carburantes?|gasolina|",
                "combustibles?|luz|electricidad|gas|alquiler|vivienda)(?!\\p{L})")
    otra <-
        paste0("seg[úu]n (la |el )?(ocu|ocde|banco central|bce|facua|eurostat|",
                "fmi|c[áa]mara|asaja|upa|coag|cesce|funcas|caixabank|bbva|",
                "idealista|fotocasa|instituto|kantar|nielsen|circana|asedas|",
                "oxfam|estudio)|\\b(ocu|facua|ocde|fmi|bce|eurostat)\\b|",
                "eurozona|zona euro|\\bue\\b|europa|mundial|mundo|eeuu|",
                "estados unidos|reino unido|alemania|francia|italia|portugal|",
                "argentin|jap[óo]n|chin|venezuel|cuba|gaza|ucrania|rusia|irán|",
                "isra|m[ée]xic|colombia|ingl|barcelona|madrid|valencia|catalu|",
                "andaluc|galicia|canarias|ayuntamiento|comunidad|salari|",
                "sueldo|pensi|gasto|consumo|impuestos|iva|bonific|rebaja|",
                "ayuda|d[ée]ficit|deuda|sanidad")
    anual <-
        paste0("(en el )?(?:[úu]ltimo|pasado) a[ñn]o|hace (un )?a[ñn]o|",
                "interanual|respecto (a|al) (mes|a[ñn]o)|con respecto|frente ",
                "a|este a[ñn]o|el a[ñn]o pasado|en lo que va de|mensual|el ",
                "mes|semana|\\b(enero|febrero|marzo|abril|mayo|junio|julio|",
                "agosto|septiembre|octubre|noviembre|diciembre)\\b(?! de (19|",
                "20)\\d\\d)")
    n <- c(coincide = 0L, sin_regla = 0L, fuera_rango = 0L)
    for (k in seq_len(nrow(a))) {
        x <- a$literal[k]
        xl <- tolower(x)
        em <- a$emision[k]
        sr <- function() n[["sin_regla"]] <<- n[["sin_regla"]] + 1L
        ali <- grepl(t_ali, xl, perl = TRUE)
        gen <- !ali && grepl(t_gen, xl, perl = TRUE)
        if (!(ali || gen)) next
        xl_lit <- xl # literal entero: da el periodo («los ocho años de Pedro»)
        # varias cifras: la frase del tema (con su respuesta «¿cuánto ha
        # subido…? Un 28 %»)
        if (length(.cd_pcts(xl)) > 1) {
            fr <- strsplit(xl, "(?<=[.?!])\\s+", perl = TRUE)[[1]]
            u <- character()
            for (j in seq_along(fr))
                if (grepl(if (ali) t_ali else t_gen, fr[j], perl = TRUE)) {
                    cand <- fr[j]
                    if (grepl("\\?$", fr[j]) && j < length(fr) &&
                        grepl(
                            "^(un|el)\\s+\\d+(,\\d+)?\\s*(%|por ciento)\\.?$",
                            fr[j + 1]
                        )) cand <- paste(fr[j], fr[j + 1])
                    if (length(.cd_pcts(cand)) == 1) u <- c(u, cand)
                }
            if (length(u) != 1) {
                sr()
                next
            }
            xl <- u
        }
        p <- .cd_pcts(xl)
        tm <- regexpr(if (ali) t_ali else t_gen, xl, perl = TRUE)
        pm <- regexpr("\\d[\\d.,]*\\s*(%|por ciento)", xl, perl = TRUE)
        if (length(p) == 1 && abs(tm[1] - pm[1]) > (if (ali) 90 else 70)) {
            sr()
            next
        } # la cifra debe ir junto al tema
        if (length(p) != 1 || .cd_fut(xl) || grepl(otra, xl, perl = TRUE) ||
            grepl(anual, xl, perl = TRUE) ||
            (
                ali && grepl(
                    prod, sub(t_ali, "", xl, perl = TRUE), perl = TRUE
                ) && !grepl("alimentos (b[áa]sicos|esenciales)", xl)) || grepl(
            "subyacente|armonizad|ipca", xl
        ) ||
            !grepl(
                .CD_POS, xl, perl = TRUE
            ) || grepl(.CD_NEG, xl, perl = TRUE)) {
            sr()
            next
        }
        if (ali && grepl("alimentos (b[áa]sicos|esenciales)|b[áa]sicos", xl)) {
            sr()
            next
        }
        if (gen &&
            (
                !grepl(
                    "desde|a[ñn]os|legislatura|s[áa]nchez|pandemia", xl
                ) || grepl(prod, xl, perl = TRUE) ||
                    grepl(
                        paste0(
                            "precios? (de|del|en) (los |las |la |el ",
                            ")?(?!consumo)\\w+"
                        ),
                        xl, perl = TRUE
                    ))) {
            sr()
            next
        } # «los precios han subido un 3 %» suele ser interanual
        idx <- if (ali) S$alimentos else S$general
        fin <- .ac_ultimo(em, idx)
        p1 <- p[[1]]
        if (is.na(p1$v) || p1$v < 1) {
            sr()
            next
        }
        per <- .ac_periodo(xl, fin)
        if ((is.null(per) || (length(per) == 1 && is.na(per))) &&
            !identical(xl, xl_lit)) {
            pl <- .ac_periodo(xl_lit, fin)
            if (is.list(pl)) per <- pl
        }
        if (is.logical(per) && length(per) == 1 && is.na(per)) {
            sr()
            next
        }
        tol <- (if (p1$dec) 0.5 else 1) * (if (p1$aprox) 2 else 1)
        serie_txt <-
            if (ali)
                "IPC, alimentos y bebidas no alcohólicas" else
                    "IPC, índice general"
        base_s <- if (ali) "alimentos" else "general"
        if (is.null(per)) { # ---- sin fecha: buscar desde cuándo coincide
            if (p1$v < 15 || p1$rel != "=") {
                sr()
                next
            }
            # compatible con una variación anual de los últimos 12 meses: la
            # frase puede hablar de la tasa interanual, no de lo acumulado
            yoy <- vapply(
                (fin - 11L):fin, function(m) .ac_acum(idx, m - 12L, m), 0
            )
            if (any(abs(yoy - p1$v) <= tol + 0.5, na.rm = TRUE)) {
                sr()
                next
                # por debajo, suele ser una variación anual, no una subida
                # acumulada
            }
            bs <- as.integer(names(idx))
            bs <- bs[bs < fin]
            ac <- vapply(bs, function(b) .ac_acum(idx, b, fin), 0)
            ok <- abs(ac - p1$v) <= tol + 1e-9
            if (!any(ok)) {
                n[["fuera_rango"]] <- n[["fuera_rango"]] + 1L
                .cd_w(
                    con, a$id[k], "no_coincide", S$docs[[base_s]],
                    "ningún mes de inicio", autor, "ipc-acum", x
                )
                next
            }
            ini <- .ac_inicios(em, fin)
            ini$acum <- vapply(ini$base, function(b) .ac_acum(idx, b, fin), 0)
            nat <- ini[abs(ini$acum - p1$v) <= tol + 1e-9, ]
            if (!nrow(nat)) {
                .cd_w(
                    con, a$id[k], "no_coincide", S$docs[[base_s]],
                    paste0(
                        "solo en inicios arbitrarios: ",
                        .ac_ym_txt(min(bs[ok])), "..", .ac_ym_txt(max(bs[ok]))
                    ),
                    autor, "ipc-acum", x
                )
                next
            }
            mejor <- bs[ok][which.min(abs(ac[ok] - p1$v))]
            base_ref <- nat$base[which.min(abs(nat$acum - p1$v))]
            etq_ref <- nat$etiqueta[which.min(abs(nat$acum - p1$v))]
            ventana <- sprintf(
                paste0(
                    "la subida acumulada hasta %s coincide con la cifra ",
                    "(±%s) si se cuenta desde cualquier mes entre %s y %s ",
                    "(la más cercana, desde %s: %s %%)"
                ),
                .ac_mes_es(fin), .cd_es(tol, 1), .ac_mes_es(min(bs[ok]) + 1L),
                .ac_mes_es(max(bs[ok]) + 1L), .ac_mes_es(mejor + 1L),
                .ac_es1(.ac_acum(idx, mejor, fin))
            )
            otros <- ini[ini$base != base_ref, ]
            otros_txt <- if (nrow(otros)) paste(
                sprintf("%s: %s %%", otros$etiqueta, .ac_es1(otros$acum)),
                collapse = "; "
            ) else NULL
            titulo <- sprintf(
                "Coincide con la subida de %s desde %s",
                if (ali) "los alimentos" else "los precios", tolower(etq_ref)
            )
            cuerpo <- c(
                sprintf(
                    "Dice %s %% sin dar fecha de inicio. %s.", p1$cif,
                    paste0(
                        toupper(substr(ventana, 1, 1)),
                        substr(ventana, 2, nchar(ventana))
                    )
                ),
                sprintf(
                    "Inicios naturales: %s: %s %% (el que coincide).", etq_ref,
                    .ac_es1(nat$acum[which.min(abs(nat$acum - p1$v))])
                ),
                if (!is.null(otros_txt))
                    paste0("Otros inicios: ", otros_txt, ".")
            )
            base_ev <- base_ref
        } else { # ---- con periodo
            bl <- per$lo:per$hi
            bl <- bl[as.character(bl) %in% names(idx) & bl < fin]
            if (!length(bl)) {
                sr()
                next
            }
            ac <- vapply(bl, function(b) .ac_acum(idx, b, fin), 0)
            lo <- min(ac)
            hi <- max(ac)
            dentro <- switch(p1$rel,
                ">" = hi > p1$v, "<" = lo < p1$v,
                p1$v >= lo - tol - 1e-9 && p1$v <= hi + tol + 1e-9
            )
            if (dentro) {
                base_ev <- bl[which.min(abs(ac - p1$v))]
                nin <- .ac_inicios(em, fin)
                nin <- nin[nin$base %in% bl & abs(
                    vapply(
                        nin$base, function(b) .ac_acum(idx, b, fin), 0
                    ) - p1$v
                ) <= tol + 1e-9, ]
                if (nrow(nin)) base_ev <- nin$base[1]
            } else {
                n[["fuera_rango"]] <- n[["fuera_rango"]] + 1L
                .cd_w(
                    con, a$id[k], "no_coincide", S$docs[[base_s]],
                    sprintf(
                        "periodo %s: %s a %s %%", per$etq, .ac_es1(lo),
                        .ac_es1(hi)
                    ),
                    autor, "ipc-acum", x
                )
                next
            }
            titulo <- sprintf(
                "Coincide con la subida de %s %s",
                if (ali) "los alimentos" else "los precios", per$etq
            )
            cuerpo <- c(sprintf(
                paste0(
                    "Dice %s%s %% %s. %s, subida acumulada hasta %s: ",
                    "entre %s %% y %s %% según el mes de inicio ",
                    "(tolerancia ±%s)."
                ),
                if (p1$rel == ">")
                    "más de " else if (p1$rel == "<") "menos de " else "",
                p1$cif, per$etq, serie_txt, .ac_mes_es(fin), .ac_es1(lo),
                .ac_es1(hi), .cd_es(tol, 1)
            ))
        }
        # ---- relativo (regla:relativo-v1): general y salarios en el mismo
        # periodo
        va <- .ac_acum(idx, base_ev, fin)
        vg <- .ac_acum(S$general, base_ev, fin)
        sb <- .ac_sal(S$salario, base_ev)
        se <- .ac_sal(S$salario, .ac_sal_ult(S$salario, fin))
        sq0 <- as.integer(names(S$salario))
        sq0 <- sq0[sq0 >= base_ev][1]
        vs <- if (!is.na(sb) && !is.na(se)) (se / sb - 1) * 100 else NA_real_
        vp <- (1 + vs / 100) / (1 + va / 100) - 1
        rel <- paste0(
            "En relativo (mismo periodo, de ", .ac_mes_es(base_ev + 1L), " a ",
            .ac_mes_es(fin), "): ", if (ali) "alimentos " else "IPC general ",
            .ac_es1(va), " %", if (ali)
                sprintf(
                    "; IPC general %s %% (los alimentos subieron %s puntos %s)",
                    .ac_es1(vg), .ac_es1(abs(va - vg)),
                    if (va >= vg) "más" else "menos"
                ) else "",
            if (is.na(vs)) "; sin serie salarial comparable para ese inicio"
            else sprintf(
                paste0(
                    "; coste salarial por trabajador (INE, ETCL, suma de ",
                    "cuatro trimestres) %s %%, lo que deja el poder de ",
                    "compra del salario frente a %s en %s %% (%s)"
                ),
                .ac_es1(vs), if (ali) "los alimentos" else "los precios",
                .ac_es1(vp * 100), if (vp < 0) "pierde" else "gana"
            ), "."
        )
        nota <- paste(c(
            paste0(titulo, "."), cuerpo, rel,
            sprintf(
                paste0(
                    "Fuentes (INE, archivadas con sha256 en el acervo): ",
                    "IPC %s (tabla %s, serie %s)%s y coste salarial ",
                    "(tabla 6030, ETCL67). Último dato publicado al ",
                    "emitirse la frase: %s. Límites: el IPC mide el ",
                    "precio medio de la cesta del INE, no lo que paga ",
                    "cada hogar; el coste salarial por trabajador cambia ",
                    "con la composición del empleo, no es el sueldo de un ",
                    "mismo puesto."
                ),
                if (ali)
                    "grupo 01" else "general",
                if (ali) "76135" else "24077",
                if (ali) "IPC290755" else "IPC290751",
                if (ali) ", IPC general (tabla 24077, IPC290751)" else "",
                .ac_mes_es(fin)
            )
        ), collapse = " ")
        .cd_w(
            con, a$id[k], "coincide", S$docs[[base_s]], nota, autor, "ipc-acum",
            x
        )
        n[["coincide"]] <- n[["coincide"]] + 1L
    }
    message(sprintf(
        paste0(
            "IPC acumulado: %d candidatas · %d coinciden · %d con ",
            "periodo/inicio que no coincide (no escritas) · %d sin regla"
        ),
        nrow(a), n[["coincide"]], n[["fuera_rango"]], n[["sin_regla"]]
    ))
    invisible(n)
}

#' Contrastar la variación anual de los precios de los alimentos con el IPC del
#' INE (grupo 01)
#'
#' «Los alimentos suben un 2,4 % en octubre» / «la cesta de la compra sube un
#' 2,3 % respecto a hace un año»: variación anual del
#' grupo «Alimentos y bebidas no alcohólicas» (tabla 76135, serie IPC290754).
#' Mes: el que nombra la frase o el último publicado en
#' la emisión (misma regla que `contraste_ipc`, con el avance del día 27). Una
#' sola cifra, junto a «alimentos» o «cesta de la
#' compra»; fuera los productos concretos (huevos, aceite…), «frescos»,
#' «básicos», la subyacente y otros países.
#' Tolerancia ±0,1 con decimales, ±0,5 entera. Solo escribe «coincide». Autor
#' `regla:ipc-alimentos-v1`.
#' @export
contraste_ipc_alimentos <- function(con, autor = "regla:ipc-alimentos-v1") {
    an <- .rel_ine_serie(
        con, "IPC290754", 400,
        paste0(
            "INE, IPC: alimentos y bebidas no alcohólicas, variación ",
            "anual (tabla 76135, serie IPC290754)"
        ),
        "IPC alimentos (INE)", 76135
    )
    doc <- attr(an, "doc")
    .cd_reset(con, autor)
    ser <- stats::setNames(an$valor, sprintf("%dM%02d", an$anyo, an$per))
    a <- DBI::dbGetQuery(con, "
        SELECT a.id, a.literal, substr(COALESCE(p.publicado_en,
                a.fecha_dicho, a.creado_en),
            1, 10) AS emision
        FROM afirmacion a
        LEFT JOIN transcripcion tr ON tr.id = substr(a.origen_id, 1,
            instr(a.origen_id, '#') - 1)
        LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id
        WHERE a.tipo = 'dato' AND a.origen_tipo != 'comentario_yt' AND
            a.verificado_por IS NULL AND ((a.estado = 'pendiente' AND
            a.contrastado_por IS NULL) OR a.contrastado_por IN
            ('regla:triaje-v1', 'regla:contexto-qwen-v1'))")
    a <- a[!duplicated(a$id) & !is.na(a$emision) & nchar(
        a$literal
    ) <= 300 & grepl("\\b(alimentos|cesta de la compra|alimentaci[óo]n)\\b",
        a$literal, ignore.case = TRUE, perl = TRUE
    ), ]
    prod <-
        paste0("\\b(huevos?|aceite|caf[ée]|legumbres?|carnes?|pescados?|",
                "frut\\w+|hortaliza\\w*|verduras?|leche|pan|arroz|patatas?|",
                "az[úu]car|cebolla|tomates?|c[íi]tricos|vacuno|pollo|",
                "b[áa]sicos|frescos|sin elaborar|no elaborados|elaborados|",
                "men[úu]|restaur\\w+|hoteles?|carburantes?|gasolina|",
                "combustibles?|luz|electricidad|gas|alquiler|vivienda|",
                "subyacente|armonizad|ipca|ocu|facua|ocde|bce|eurostat|",
                "eurozona|zona euro|europa|mundial|mundo|eeuu|estados unidos|",
                "francia|alemania|italia|argentin|catalu|andaluc|galicia|",
                "canarias|madrid|barcelona|valencia|comunidad|gasto|consumo|",
                "salari|precio de los alimentos (en|de) \\w+)\\b")
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    for (k in seq_len(nrow(a))) {
        x <- a$literal[k]
        xl <- tolower(x)
        em <- a$emision[k]
        sr <- function() n[["sin_regla"]] <<- n[["sin_regla"]] + 1L
        p <- .cd_pcts(xl)
        if (length(p) != 1 || .cd_fut(xl) || grepl(prod, xl, perl = TRUE) ||
            !grepl(
                .CD_POS, xl, perl = TRUE
            ) || grepl(.CD_NEG, xl, perl = TRUE) ||
            grepl(
                paste0("desde|a[ñn]os|acumulad|d[ée]cada|2\\d\\d\\d|",
                        "\\bmedia\\b|sema?na|diciembre.*enero|primer|segundo|",
                        "tercer|cuarto|trimestre"),
                xl, perl = TRUE
            ) ||
            lengths(
                regmatches(xl, gregexpr("\\d+(,\\d+)?\\s*(%|por ciento)", xl))
            )[1] != 1) {
            sr()
            next
        }
        tm <- regexpr(
            "\\b(alimentos|cesta de la compra|alimentaci[óo]n)\\b", xl,
            perl = TRUE
        )
        pm <- regexpr("\\d+(,\\d+)?\\s*(%|por ciento)", xl, perl = TRUE)
        if (abs(tm[1] - pm[1]) > 70) {
            sr()
            next
        }
        p1 <- p[[1]]
        if (p1$rel != "=" || p1$v > 20 || p1$v < 0.1) {
            sr()
            next
        }
        mes <- .mes_de(x, em, names(ser))
        if (is.na(mes)) {
            sr()
            next
        }
        o <- unname(ser[mes])
        if (is.na(o)) {
            sr()
            next
        }
        tol <- if (p1$dec) 0.1 else 0.5
        ok <- abs(p1$v - o) <= tol + 1e-9
        nota <- sprintf(
            paste0(
                "Dice %s %% en alimentos (variación anual). INE, IPC, ",
                "grupo «Alimentos y bebidas no alcohólicas» (tabla 76135, ",
                "IPC290754): %s %% en %s. Tolerancia ±%s puntos."
            ),
            p1$cif, .cd_es(o, 1), mes, .cd_es(tol, 1)
        )
        .cd_w(
            con, a$id[k], if (ok) "coincide" else "no_coincide", doc, nota,
            autor, "ipc-alimentos", x
        )
        n[[if (ok) "coincide" else "no_coincide"]] <-
            n[[if (ok) "coincide" else "no_coincide"]] + 1L
    }
    message(sprintf(
        paste0(
            "IPC alimentos (anual): %d frases · %d coinciden · %d no ",
            "coinciden (no escritas) · %d sin regla"
        ),
        nrow(a), n[["coincide"]], n[["no_coincide"]], n[["sin_regla"]]
    ))
    invisible(n)
}
