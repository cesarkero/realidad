# =============================================================================
# contraste_cifras2.R  —  conectores de series oficiales
# (notas/plan_cifras.md)
#
# Series que faltaban para que el verificador por capas resuelva frases de
# entrevistas
# y para medir las metas de las promesas. Reglas fijas y públicas, sin modelo ni
# API.
#
#   contraste_proyecciones()  regla:ine-prop-v2        INE, Proyecciones de
#   Población (tablas 36642, 36666)
#   contraste_origen_extranjero() regla:ine-ecp-origen-v1 INE, ECP (56937): «X %
#   de origen extranjero» en presente
#   contraste_absentismo()    regla:ine-etcl-horas-v1  INE, ETCL: horas no
#   trabajadas por I.T. / horas pactadas (6042, 6045)
#   contraste_cofog()         regla:eurostat-cofog-v1  Eurostat gov_10a_exp (%
#   del PIB por función), gov_10a_taxag (presión fiscal),
#                                                      rd_e_gerdtot (I+D) y
#                                                      env_air_gge (gases de
#                                                      efecto invernadero)
#   contraste_pensiones()     regla:ss-pensiones-v2    Seguridad Social,
#   pensiones en vigor (REG{AAAAMM}.xlsx)
#   contraste_deuda_ccaa()    regla:bde-deuda-ccaa-v2  Banco de España, deuda
#   PDE de las CCAA (be1309, be1310)
#   contraste_recaudacion()   regla:aeat-recaudacion-v2 AEAT, ingresos
#   tributarios (Cuadros_estadisticos_series)
#   contraste_tipos()         regla:boe-tipos-v1       BOE: tipos generales de
#   IVA y de Sociedades (texto consolidado)
#   contrastes_cifras2()      las lanza todas
#
# Cautela común (la de contraste_demanda.R): solo se escribe «coincide». Un «no
# coincide» se
# cuenta y queda en .CD$log, pero no se escribe. Criterio de redondeo común:
#   porcentajes: ±0,1 puntos con decimales, ±0,5 entero (×2 con «casi/unos/cerca
#   de»)
#   magnitudes: ±1 % si es cifra exacta, ±5 % si es redonda, ±10 % con
#   aproximativo; ±media unidad del último decimal dicho
#   «más de / menos de»: desigualdad, sin margen
# Modo seco: options(realidad.cd_seco = TRUE).
# robots.txt: servicios.ine.es (API Tempus, sin robots),
# ec.europa.eu/eurostat/api (solo veta SDMX/diss-web/rest),
# www.bde.es (veta buscador y 4 xlsx de registros; los csv de estadísticas están
# libres), seg-social.es (Allow: /),
# sede.agenciatributaria.gob.es (veta solo NoIx), boe.es (el de
# .boe_robots_excluidos). SEPE: veta xls, xlsx, pdf y «?» -> solo a mano.
# MIVAU (mivau.gob.es): 403 «Página web bloqueada» -> solo a mano, no se sortea.
# =============================================================================

# ------------------------------ utilidades comunes ----------------------------
.C2_TERR <- paste0("euskadi|vasc[ao]|gallega?|galicia|catal[aáu]|andaluc|",
                    "madrile|madrid|valenci|canari|balear|navarr|arag[oó]n|",
                    "murcia|extremadur|castilla|asturias|cantabria|rioja|",
                    "ceuta|melilla|\\bpueblo|municipio|provincia|barrio|ciudad")
.C2_ENCUESTA <- paste0(
    "encuesta|sondeo|bar[oó]metro|ve probable|\\bcree\\b|creen\\b|opina|",
    "prefiere|a ",
    "favor|en contra|de los espa[ñn]oles (ve|cree|piensa)|seg[úu]n ", "el cis"
)
.C2_PROMESA <- paste0(
    "objetivo|\\bmeta\\b|nos comprometemos|vamos ",
    "a|queremos|proponemos|pretende|llegar[áa]|alcanzar[áa]|destinar[áa]|",
    "dedicar[áa]|para ",
    "20[3-5]\\d|hasta 20[3-5]\\d|\\bhaya\\b|deber[íi]a|tendr[íi]a ", "que"
)

# Cantidades con escala o unidad: lista de (v en unidades base, cif, kind
# eur|cnt|bare, aprox, rel)
.c2_qty <- function(xl) {
    rx <- paste0(
        "(\\d{1,3}(?:\\.\\d{3})+|\\d+(?:,\\d+)?)\\s*(miles ",
        "de millones|mil millones|millones|billones|miles|",
        "mil)?\\s*(?:de\\s+)?(euros|€|personas|habitantes|pensiones|",
        "pensionistas|extranjeros|inmigrantes|hogares|viviendas|trabajadores|",
        "horas|toneladas)?"
    )
    m <- gregexpr(rx, xl, perl = TRUE)[[1]]
    if (m[1] == -1) return(NULL)
    L <- attr(m, "match.length")
    out <- list()
    for (i in seq_along(m)) {
        s <- substr(xl, m[i], m[i] + L[i] - 1)
        g <- regmatches(s, regexec(rx, s, perl = TRUE))[[1]]
        sc <- g[3]
        un <- g[4]
        if (!nzchar(sc) && !nzchar(un)) next
        if (substr(xl, m[i] + L[i], m[i] + L[i]) %in% c("%")) next
        if (grepl("^(19|20)\\d\\d$", g[2]) && !nzchar(sc)) next
        mult <- if (nzchar(sc)) unname(c(
            "miles de millones" = 1e9, "mil millones" = 1e9, "millones" = 1e6,
            "billones" = 1e12, "miles" = 1e3, "mil" = 1e3
        )[sc]) else 1
        pre <- substr(xl, max(1, m[i] - 30), m[i] - 1)
        out[[length(out) + 1]] <- list(
            pos = m[i], v = .cd_num(g[2]) * mult, cif = g[
                2
            ], mult = mult, kind = if (un %in% c("euros", "€")) "eur" else if (
                nzchar(un)
            ) "cnt" else "bare", unit = un,
            aprox = grepl(.mk_aprox, pre), rel = if (grepl(
                paste0(
                    "m[áa]s de|por encima|superior|supera|por ",
                    "arriba|sobre|superó|superan"
                ),
                pre
            )) ">" else if (
                grepl("menos de|por debajo|inferior|por abajo|bajo el", pre)
            ) "<" else "="
        )
    }
    out
}
# ¿Encaja la cantidad dicha con el valor oficial `obs` (vector admitido)?
.c2_ok_qty <- function(q, obs, min_rel = 0) {
    redonda <- grepl("0{2,}$", gsub("\\D", "", q$cif)) || (
        (q$v / q$mult) %% 50 == 0 &&
            q$v / q$mult >= 50
    )
    # criterio común: ±5 %, ±10 % con aproximativo
    rel <- tolerancia_rel(q$v, if (q$aprox) "casi" else "")
    dec <- if (grepl(",", q$cif)) nchar(sub("^.*,", "", q$cif)) else NA
    tol <- max(
        q$v * max(rel, min_rel),
        if (!is.na(dec)) 0.5 * 10^(-dec) * q$mult else 0
    )
    ok <- any(switch(q$rel,
        ">" = obs > q$v, "<" = obs < q$v, abs(obs - q$v) <= tol + 1e-6
    ))
    list(ok = ok, tol = tol)
}
.c2_fmt <- function(x, d = 1) format(
    round(x, d), decimal.mark = ",", big.mark = ".", nsmall = d,
    scientific = FALSE
)

# Descarga con cabecera Accept (API del BOE) en la ruta que usa
# .serie_archivar(); luego .of_doc() solo la registra
.c2_prefetch <- function(url, organismo, ext, accept) {
    u <- paste0(url, "#", format(Sys.Date()))
    d <- file.path("fuentes/ACERVO", gsub("[^A-Za-z0-9]+", "_", organismo))
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
    ruta <- file.path(d, paste0(digest::digest(u, algo = "md5"), ".", ext))
    if (file.exists(ruta) && file.size(ruta) < 2000) unlink(ruta)
    if (!file.exists(ruta)) {
        Sys.sleep(3)
        httr2::request(url) |>
            httr2::req_user_agent(.UA_PROYECTO) |>
            httr2::req_headers(Accept = accept) |>
            httr2::req_timeout(300) |>
            httr2::req_retry(max_tries = 3) |>
            httr2::req_perform(path = ruta)
    }
    invisible(ruta)
}
# Bucle común: fn(x, xl, em) devuelve NULL (sin regla) o list(ok, doc, nota)
.c2_run <- function(con, etiqueta, rid, cand, fn, autor) {
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    for (k in seq_len(nrow(cand))) {
        x <- cand$literal[k]
        xl <- tolower(x)
        em <- as.Date(cand$emision[k])
        .CD$tol_txt <- NULL
        .CD$id <- cand$id[k]
        r <- tryCatch(fn(x, xl, em), error = function(e) {
            message("  ", rid, ": ", conditionMessage(e))
            NULL
        })
        if (is.null(r) || is.na(r$ok)) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next
        }
        .cd_w(
            con, cand$id[k], if (r$ok) "coincide" else "no_coincide", r$doc,
            r$nota, autor, rid, x
        )
        n[[if (r$ok) "coincide" else "no_coincide"]] <- n[[
            if (r$ok) "coincide" else "no_coincide"
        ]
        ] + 1L
    }
    message(
        sprintf(
            paste0(
                "%s: %d frases · %d coinciden · %d ",
                "no coinciden (no escritas) · %d sin ", "regla"
            ),
            etiqueta, nrow(cand), n[["coincide"]],
            n[["no_coincide"]], n[["sin_regla"]]
        )
    )
    invisible(n)
}
.c2_num_palabra <- function(xl) { # «veinte por ciento» -> «20 %»
    p <- c(
        cinco = 5, diez = 10, quince = 15, veinte = 20, treinta = 30,
        cuarenta = 40, cincuenta = 50, sesenta = 60, setenta = 70, ochenta = 80,
        noventa = 90
    )
    for (w in names(p)) xl <- gsub(
        sprintf("\\b%s por ciento", w), sprintf("%d %%", p[[w]]), xl
    )
    xl
}

# ------------------------------ INE: Proyecciones de población ----------------
.c2_prop <- function(con) {
    a <- .cd_ine(
        con, 36642, 60,
        paste0(
            "INE, Proyecciones de Población: población ",
            "residente a 1 de enero por lugar de ", "nacimiento (tabla 36642)"
        ),
        "Proyecciones de población (INE)"
    )
    b <- .cd_ine(
        con, 36666, 60,
        paste0(
            "INE, Proyecciones de Población: proporción ",
            "de personas mayores de cierta edad ", "(tabla 36666)"
        ),
        "Proyecciones de población (INE)"
    )
    list(a = a, b = b)
}
#' Contrastar proyecciones de población («40 % de origen extranjero en 50 años»)
#' con el INE
#'
#' Proyecciones de Población del INE (operación 326, última edición publicada:
#' 2026-2076): total
#' de residentes, nacidos en el extranjero (PROP0) y proporción de 65 y más
#' años. La frase debe
#' llevar un horizonte futuro («en 50 años», «dentro de 15 años», «en 2050»), un
#' verbo de
#' proyección y una sola cifra: porcentaje de nacidos en el extranjero
#' («inmigrantes», «de origen
#' extranjero»), millones de habitantes o porcentaje de 65 y más. Se compara con
#' el año del horizonte ±1.
#' Tolerancia: criterio común (en porcentaje ±1 punto si es entero, ×2 con
#' aproximativo; en habitantes ±5 %).
#' Solo «coincide». Autor `regla:ine-prop-v2`.
#' @export
contraste_proyecciones <- function(con, autor = "regla:ine-prop-v2") {
    s <- .c2_prop(con)
    .cd_reset(con, autor)
    g <- function(t, cod) {
        d <- t$s[[cod]]
        stats::setNames(d$valor, d$anyo)
    }
    tot <- g(s$a, "PROP2")
    ext <- g(s$a, "PROP0")
    m65 <- g(s$b, "PROP7463")
    cand <- .cd_cand(
        con,
        paste0(
            "inmigrant|extranjer|poblaci[óo]n|habitantes|mayores ",
            "de 65|65 (o m[aá]s|a[ñn]os)|nacid\\w+ ", "fuera|origen"
        ),
        cifra = "\\d|mitad", ctx = FALSE
    )
    fn <- function(x, xl, em) {
        xl <- .c2_num_palabra(xl)
        ye <- as.integer(format(em, "%Y"))
        if (
            grepl(.C2_ENCUESTA, xl, perl = TRUE) ||
                grepl(.C2_TERR, xl, perl = TRUE) ||
                grepl(.MACRO_OTRO, xl, perl = TRUE) && !grepl("espa[ñn]a", xl)
        ) return(NULL)
        if (!grepl(
            paste0(
                "(ser[áa]n?|habr[áa]n?|tendr[áa]n?|llegar[áa]n?|superar[áa]n?|",
                "alcanzar[áa]n?|supondr[áa]n?|representar[áa]n?|proyecci|se ",
                "estima|previs)"
            ),
            xl, perl = TRUE
        )) return(NULL)
        Y <- NA_integer_
        h <- regmatches(
            xl,
            regexec(
                paste0("(?:en|dentro de|de aqu[ií] a|pr[óo]ximos)\\s+(\\d{1,",
                        "2})\\s+a[ñn]os"),
                xl, perl = TRUE
            )
        )[[1]]
        if (length(h) == 2) Y <- ye + as.integer(h[2])
        yy <- as.integer(regmatches(
            xl, gregexpr("(?<![\\d.,])20[3-7]\\d(?![\\d.,])", xl, perl = TRUE)
        )[[1]])
        yy <- yy[yy > ye]
        if (is.na(Y) && length(yy) == 1) Y <- yy
        if (is.na(Y) || Y > 2076 || Y < ye + 1) return(NULL)
        if (grepl("hogares|euros|%.*%.*%", xl)) return(NULL)
        ys <- as.character((Y - 1):(Y + 1))
        ys <- ys[ys %in% names(tot)]
        if (!length(ys)) return(NULL)
        p <- .cd_pcts(xl)
        mitad <- grepl("(casi )?la mitad", xl) && !length(p)
        pm <- if (mitad) list(list(
            cif = "50", v = 50, dec = FALSE, rel = "=",
            aprox = grepl("casi|cerca", xl)
        )) else p
        q <- Filter(
            function(z) z$kind %in% c("cnt", "bare") && z$mult >= 1e6,
            .c2_qty(xl)
        )
        if (
            grepl(
                paste0(
                    "extranjer|inmigrant|nacid\\w+ ",
                    "(en el extranjero|fuera)|origen ", "extranjero|de fuera"
                ),
                xl
            ) &&
                length(pm) == 1
        ) {
            obs <- 100 * ext[ys] / tot[ys]
            ok <- .cd_ok_pct(pm[[1]], obs, cuota = TRUE)
            nota <- sprintf(
                paste0(
                    "Dice %s %% de la población nacida ",
                    "en el extranjero (o de origen ",
                    "extranjero) en %d. INE, Proyecciones ",
                    "de Población 2026-2076 (escenario ",
                    "principal, tabla 36642): %s. Compara ",
                    "%s. Tolerancia ±%s puntos (×2: ",
                    "es una proyección). Proyección, ",
                    "no dato observado; «extranjero» ", "= lugar de nacimiento."
                ),
                pm[[1]]$cif, Y, paste(
                    sprintf("%s: %s %%", ys, .cd_es(obs, 1)), collapse = "; "
                ), paste(ys, collapse = "-"), if (pm[[1]]$dec) "0,2" else "1"
            )
            return(list(ok = ok, doc = s$a$doc, nota = nota))
        }
        if (
            grepl(
                "mayores de 65|65 o m[aá]s|65 a[ñn]os y m[aá]s|65 y m[aá]s", xl
            ) &&
                length(pm) == 1
        ) {
            obs <- m65[ys]
            ok <- .cd_ok_pct(pm[[1]], obs, cuota = TRUE)
            nota <- sprintf(
                paste0(
                    "Dice %s %% de población de 65 ",
                    "y más años en %d. INE, Proyecciones ",
                    "de Población (tabla 36666): %s. ", "Tolerancia ±%s puntos."
                ),
                pm[[1]]$cif, Y, paste(sprintf("%s: %s %%", ys, .cd_es(obs, 1)),
                    collapse = "; "
                ), if (pm[[1]]$dec) "0,2" else "1"
            )
            return(list(ok = ok, doc = s$b$doc, nota = nota))
        }
        if (
            grepl("habitantes|poblaci[óo]n", xl) && length(q) == 1 && !length(
                pm
            ) && q[[1]]$unit %in% c("habitantes", "personas", "")
        ) {
            o <- .c2_ok_qty(q[[1]], tot[ys], min_rel = 0.02)
            nota <- sprintf(
                paste0(
                    "Dice %s millones de habitantes ",
                    "en %d. INE, Proyecciones de Población ",
                    "(tabla 36642), total: %s. Tolerancia ",
                    "±%s millones (mínimo 2 %%: es ", "una proyección)."
                ),
                .cd_es(q[[1]]$v / 1e6, 1), Y,
                paste(
                    sprintf("%s: %s M", ys, .cd_es(tot[ys] / 1e6, 1)),
                    collapse = "; "
                ), .cd_es(o$tol / 1e6, 2)
            )
            return(list(ok = o$ok, doc = s$a$doc, nota = nota))
        }
        NULL
    }
    .c2_run(con, "Proyecciones de población (INE)", "ine-prop", cand, fn, autor)
}

# ------------------------------ INE ETCL: absentismo (horas no trabajadas por
# I.T.) ---
#' Contrastar la tasa de absentismo con las horas no trabajadas de la ETCL
#'
#' «El absentismo es del 6,5 %»: horas no trabajadas por incapacidad temporal
#' entre horas pactadas
#' (ETCL, tablas 6042 y 6045; total, industria, construcción, servicios y
#' hostelería). Se prueban los 4
#' últimos trimestres publicados al emitirse. Una cifra en %, sin «escolar», sin
#' coste ni variación.
#' Solo «coincide». Autor `regla:ine-etcl-horas-v1`.
#' @export
contraste_absentismo <- function(con, autor = "regla:ine-etcl-horas-v1") {
    s1 <- .cd_ine(
        con, 6042, 14,
        paste0(
            "INE, ETCL: tiempo de trabajo por trabajador ",
            "y mes, sectores de actividad (tabla ", "6042)"
        ),
        "Coste laboral (INE ETCL)"
    )
    s2 <- .cd_ine(
        con, 6045, 14,
        paste0(
            "INE, ETCL: tiempo de trabajo por trabajador ",
            "y mes, secciones CNAE (tabla 6045)"
        ),
        "Coste laboral (INE ETCL)"
    )
    .cd_reset(con, autor)
    sec <- list(
        total = list("ETCL2409", "ETCL2401", s1), industria = list(
            "ETCL2391", "ETCL2383", s1
        ), construccion = list("ETCL2373", "ETCL2365", s1),
        servicios = list("ETCL2355", "ETCL2347", s1), hosteleria = list(
            "ETCL2486", "ETCL2481", s2
        )
    )
    cand <- .cd_cand(con, "absentismo", cifra = "%|por ciento", ctx = FALSE)
    fn <- function(x, xl, em) {
        xl <- .c2_num_palabra(xl)
        p <- .cd_pcts(xl)
        if (
            length(p) != 1 ||
                .cd_fut(xl) ||
                grepl(
                    paste0("escolar|colegio|\\bcole\\b|alumn|escuel|instituto|",
                            "clases|coste|cuesta|aument|crec|subi|dispar|baj|",
                            "reduc|mundial|a[ñn]os|jovenes|j[óo]venes|sanidad|",
                            "funcionari|p[úu]blic"),
                    xl, perl = TRUE
                ) ||
                grepl(.MACRO_OTRO, xl, perl = TRUE) && !grepl(
                    "espa[ñn]a", xl
                )) return(NULL)
        k <- if (grepl("hosteler", xl)) "hosteleria" else if (
            grepl("construcci", xl)
        ) "construccion" else if (grepl("industri", xl)) "industria" else if (
            grepl("servicios", xl)
        ) "servicios" else "total"
        z <- sec[[k]]
        pa <- z[[3]]$s[[z[[1]]]]
        it <- z[[3]]$s[[z[[2]]]]
        d <- merge(pa, it, by = c("anyo", "per"))
        d <- d[d$per %in% 19:22 & !is.na(d$valor.x) & !is.na(d$valor.y), ]
        d$fin <- as.Date(sprintf("%d-%02d-01", d$anyo, (
            d$per -
                19L
        ) * 3L + 1L)) + 100
        d <- d[d$fin <= em & d$fin > em - 500, ]
        d <- d[order(-d$anyo, -d$per), ][seq_len(min(4, nrow(d))), ]
        if (!nrow(d)) return(NULL)
        obs <- 100 * d$valor.y / d$valor.x
        ok <- .cd_ok_pct(p[[1]], obs, cuota = TRUE)
        nota <- sprintf(
            paste0(
                "Dice %s %% de absentismo (%s). INE, ",
                "ETCL: horas no trabajadas por I.T. ",
                "/ horas pactadas por trabajador y ",
                "mes: %s. Definición de la regla (no ",
                "hay una cifra oficial única de «absentismo»). ",
                "Tolerancia ±%s puntos."
            ),
            p[[1]]$cif, k, paste(
                sprintf("%dT%d: %s %%", d$anyo, d$per - 18L, .cd_es(obs, 1)),
                collapse = "; "
            ), if (p[[1]]$dec) "0,1" else "0,5"
        )
        list(ok = ok, doc = z[[3]]$doc, nota = nota)
    }
    .c2_run(con, "Absentismo (INE ETCL)", "ine-etcl-horas", cand, fn, autor)
}

# ------------------------------ Eurostat: COFOG, presión fiscal, I+D, gases
# ------------
.c2_eurostat <- function(con, cod, q, titulo, serie) {
    d <- .of_doc(
        con, "Eurostat",
        sprintf("%s/%s?format=JSON&lang=EN&%s", .EUROSTAT, cod, q), titulo,
        serie, "json",
        paste0(
            "https://ec.europa.eu/eurostat/databrowser/view/", cod,
            "/default/table"
        )
    )
    list(doc = d, d = .eurostat_leer(.of_ruta(con, d)))
}
.C2_COFOG <- c(
    GF09 = "educaci[óo]n|educativ", GF07 = "sanidad|sanitari|salud p[úu]blica",
    GF10 = "protecci[óo]n social|gasto social",
    GF03 = "orden p[úu]blico|seguridad ciudadana|polic[íi]a",
    GF08 = "cultura|cultural",
    GF05 = "medio ambiente|protecci[óo]n ambiental|medioambient"
)
#' Contrastar «X % del PIB» de gasto por función, presión fiscal, I+D y
#' emisiones con Eurostat
#'
#' - Gasto público por función COFOG (gov_10a_exp, España, S13, % del PIB):
#'   educación, sanidad, defensa,
#'   protección social, orden público, cultura, medio ambiente y gasto público
#'   total.
#' - Presión fiscal (gov_10a_taxag: impuestos y cotizaciones, % del PIB).
#' - Gasto en I+D (rd_e_gerdtot, % del PIB).
#' - Emisiones de gases de efecto invernadero (env_air_gge, inventario sin
#'   LULUCF): variación desde 1990 o 2005.
#' Una sola cifra «% del PIB» (o variación de emisiones), un solo tema, España,
#' en presente o un año ya publicado
#' (sin objetivos, promesas, OTAN ni previsiones). Sin año explícito se admiten
#' los dos últimos años publicados al emitirse.
#' Solo «coincide». Autor `regla:eurostat-cofog-v1`.
#' @export
contraste_cofog <- function(con, autor = "regla:eurostat-cofog-v1") {
    cf <- .c2_eurostat(
        con, "gov_10a_exp",
        "geo=ES&sector=S13&unit=PC_GDP&na_item=TE&sinceTimePeriod=1995",
        paste0(
            "Eurostat: gasto de las administraciones ",
            "públicas por función COFOG, % del PIB, ", "España (gov_10a_exp)"
        ),
        "Eurostat COFOG"
    )
    tx <- .c2_eurostat(
        con, "gov_10a_taxag",
        paste0("geo=ES&sector=S13&unit=PC_GDP&na_item=D2_D5_D91_D61_M_D995&sin",
                "ceTimePeriod=1995"),
        paste0(
            "Eurostat: impuestos y cotizaciones ",
            "sociales, % del PIB, España (gov_10a_taxag)"
        ),
        "Eurostat COFOG"
    )
    rd <- .c2_eurostat(
        con, "rd_e_gerdtot",
        "geo=ES&sectperf=TOTAL&unit=PC_GDP&sinceTimePeriod=1995",
        "Eurostat: gasto interno en I+D, % del PIB, España (rd_e_gerdtot)",
        "Eurostat I+D"
    )
    gg <- .c2_eurostat(
        con, "env_air_gge",
        "geo=ES&airpol=GHG&src_crf=TOTX4_MEMO&unit=MIO_T&sinceTimePeriod=1990",
        paste0(
            "Eurostat: emisiones de gases de efecto ",
            "invernadero (sin LULUCF), España (env_air_gge)"
        ),
        "Eurostat emisiones"
    )
    .cd_reset(con, autor)
    ser <- function(d, col = NULL, val = NULL) {
        z <- if (is.null(col)) d else d[d[[col]] == val, ]
        stats::setNames(z$valor, z$time)
    }
    cand <- .cd_cand(
        con, "del pib|por ciento del pib|emisiones|gases de efecto",
        cifra = "%|por ciento", ctx = FALSE
    )
    fn <- function(x, xl, em) {
        xl <- .c2_num_palabra(xl)
        ye <- as.integer(format(em, "%Y"))
        if (
            grepl(.C2_ENCUESTA, xl, perl = TRUE) ||
                grepl(.C2_PROMESA, xl, perl = TRUE) ||
                .cd_fut(xl) ||
                grepl(
                    paste0(
                        "otan|aliad|per c[áa]pita|por ",
                        "habitante|d[ée]ficit|deuda|crec[ei]|sub[ei]|baj[óo]|",
                        "cay[óo]|equival|coste|carga ",
                        "econ|impacto|cuesta|supera|riesgo|defensa|militar|",
                        "ocde|europa|\\bue\\b|euro[zs]ona|media ",
                        "(europea|de la ue)|mundial|reino ",
                        "unido|alemania|franc|ital"
                    ),
                    xl, perl = TRUE
                )
        ) return(NULL)
        if (grepl(.C2_TERR, xl, perl = TRUE)) return(NULL)
        p <- .cd_pcts(xl)
        # emisiones
        if (
            grepl("emisiones", xl) &&
                grepl("gases|co2|invernadero|contaminantes", xl)
        ) {
            yy <- as.integer(regmatches(
                xl,
                gregexpr(
                    "(?<![\\d.,])(?:1990|2005)(?![\\d.,])", xl, perl = TRUE
                )
            )[[1]])
            if (
                length(p) != 1 ||
                    length(unique(yy)) != 1 ||
                    !grepl("desde|respecto|frente|comparad|con relaci", xl) ||
                    grepl("2030|2050|objetivo|neutral", xl)
            ) return(NULL)
            e <- ser(gg$d, "unit", "MIO_T")
            yl <- max(as.integer(names(e))[as.integer(names(e)) <= ye - 1])
            if (!is.finite(yl)) return(NULL)
            ch <- 100 * (e[as.character(yl)] / e[as.character(yy[1])] - 1)
            red <- grepl("reduc|baj|descen|menos|ca[ií]d|recort", xl)
            aum <- grepl("aument|sub|crec|m[áa]s", xl)
            if (red == aum) return(NULL)
            pv <- p[[1]]
            if (red) pv$rel <- "="
            obs <- if (red) -ch else ch
            ok <- .cd_ok_pct(pv, obs, mult = 2)
            return(list(ok = ok, doc = gg$doc, nota = sprintf(
                paste0(
                    "Dice %s %% de %s de emisiones ",
                    "desde %d. Eurostat, env_air_gge ",
                    "(GEI sin LULUCF, España): %s Mt ",
                    "en %d frente a %s Mt en %d, variación ",
                    "%s %%. Tolerancia ±%s puntos (×2: ",
                    "serie de inventario revisada)."
                ),
                p[[1]]$cif, if (red) "reducción" else "aumento", yy[1], .cd_es(
                    e[as.character(yl)], 1
                ), yl, .cd_es(e[as.character(yy[1])], 1), yy[1], .cd_es(
                    ch, 1
                ), if (p[[1]]$dec) "0,2" else "1"
            )))
        }
        if (
            length(p) != 1 || !grepl(
                paste0(
                    gsub("([.,])", "\\\\\\1", p[[1]]$cif),
                    paste0(
                        "\\s*(%|por ciento)\\s*(del|de|sobre ",
                        "el)\\s*(pib|producto interior)"
                    )
                ),
                xl, perl = TRUE
            )
        ) return(NULL)
        yy <- .cd_anios(xl, em)
        if (length(yy) > 1) return(NULL)
        # tema: el más próximo a la cifra
        pp <- regexpr(
            paste0(
                gsub("([.,])", "\\\\\\1", p[[1]]$cif), "\\s*(%|por ciento)"
            ), xl,
            perl = TRUE
        )[[1]]
        temas <- c(
            .C2_COFOG,
            ID = paste0(
                "i\\+d|investigaci[óo]n y desarrollo|investigaci[óo]n ",
                "e innovaci[óo]n|investigaci[óo]n ", "cient"
            ),
            PF = paste0(
                "presi[óo]n fiscal|carga fiscal|ingresos ",
                "p[úu]blicos|ingresos de las administraciones"
            ),
            TOT = paste0(
                "gasto p[úu]blico (total)?|gasto de ",
                "las administraciones p[úu]blicas"
            )
        )
        dist <- vapply(temas, function(z) {
            m <- gregexpr(z, xl, perl = TRUE)[[1]]
            if (m[1] == -1) Inf else min(abs(m - pp))
        }, 0)
        if (min(dist) > 90) return(NULL)
        t <- names(which.min(dist))
        if (sum(dist <= 90) > 1 && !t %in% c("ID", "PF")) {
            if (sum(dist[names(dist) != "TOT"] <= 90) > 1) return(NULL)
        }
        if (
            t != "TOT" &&
                !grepl(
                    paste0("gasto|gasta|inversi[óo]n|invert|invier|dedic|",
                            "destin|presupuesto|ingresos|presi[óo]n|carga|",
                            "recaud"),
                    xl
                )
        ) return(NULL)
        if (t == "ID") {
            s0 <- ser(rd$d)
            doc <- rd$doc
            et <- "gasto en I+D (rd_e_gerdtot)"
        } else if (t == "PF") {
            s0 <- ser(tx$d)
            doc <- tx$doc
            et <- "impuestos y cotizaciones (gov_10a_taxag)"
        } else {
            cd <- if (t == "TOT") "TOTAL" else t
            s0 <- ser(cf$d, "cofog99", cd)
            doc <- cf$doc
            et <- sprintf("gasto público COFOG %s (gov_10a_exp)", cd)
        }
        yrs <- if (length(yy) == 1) as.character(yy) else as.character(
            (ye - 2):(ye - 1)
        )
        yrs <- yrs[yrs %in% names(s0)]
        if (!length(yrs)) return(NULL)
        ok <- .cd_ok_pct(p[[1]], s0[yrs], cuota = TRUE)
        list(ok = ok, doc = doc, nota = sprintf(
            paste0(
                "Dice %s %% del PIB. Eurostat, %s, ",
                "España: %s. Tolerancia ±%s puntos ", "(%s)."
            ),
            p[[1]]$cif, et, paste(sprintf("%s: %s %%", yrs, .cd_es(s0[yrs], 1)),
                collapse = "; "
            ),
            if (p[[1]]$dec) "0,1" else "0,5", if (length(
                yy
            ) == 1) "año dicho" else "dos últimos años publicados al emitirse"
        ))
    }
    .c2_run(
        con, "COFOG / presión fiscal / I+D / emisiones (Eurostat)",
        "eurostat-cofog", cand, fn, autor
    )
}

# ------------------------------ Seguridad Social: pensiones en vigor ----------
.c2_pens_pagina <- paste0("https://www.seg-social.es/wps/portal/wss/internet/E",
                           "stadisticasPresupuestosEstudios/Estadisticas/EST23",
                           "/EST24")
.c2_pens_cargar <- function(con) {
    # 1) página de estadísticas → enlace del REG{AAAAMM}.xlsx más reciente; 2)
    #    archivar; 3) leer todos los REG archivados
    if (!identical(.CD$pens_dia, Sys.Date())) try(
        { # una consulta a la página por día y proceso
            .CD$pens_dia <- Sys.Date()
            r <- httr2::request(.c2_pens_pagina) |>
                httr2::req_user_agent(.UA_PROYECTO) |>
                httr2::req_timeout(60) |>
                httr2::req_perform()
            h <- httr2::resp_body_string(r)
            m <- regmatches(
                h,
                gregexpr(
                    "/wps/wcm/connect/wss/[^\"']*?/REG\\d{6}\\.xlsx",
                    h, perl = TRUE
                )
            )[[1]]
            if (length(m)) {
                u <- m[which.max(
                    as.integer(sub(".*REG(\\d{6})\\.xlsx", "\\1", m))
                )]
                ym <- sub(".*REG(\\d{6})\\.xlsx", "\\1", u)
                full <- paste0("https://www.seg-social.es", u, "?MOD=AJPERES")
                .serie_archivar(
                    con, "Seguridad Social",
                    paste0(
                        "https://www.seg-social.es/pensiones-en-vigor/REG", ym,
                        ".xlsx"
                    ),
                    sprintf(
                        paste0(
                            "Seguridad Social, pensiones ",
                            "contributivas en vigor a 1 ",
                            "de %s de %s: por régimen y ", "clase (REG%s.xlsx)"
                        ),
                        c(
                            "enero", "febrero", "marzo", "abril", "mayo",
                            "junio", "julio", "agosto", "septiembre", "octubre",
                            "noviembre", "diciembre"
                        )[as.integer(substr(ym, 5, 6))],
                        substr(ym, 1, 4), ym
                    ),
                    "Pensiones en vigor (Seguridad Social)", "xlsx",
                    .c2_pens_pagina, descarga = full, pausa = 3
                )
            }
        },
        silent = FALSE
    )
    d <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT d.id, d.url, d.titulo FROM acervo_documento ",
            "d WHERE d.serie = 'Pensiones en vigor ",
            "(Seguridad Social)' AND d.url LIKE ", "'%/REG______.xlsx'"
        )
    )
    out <- list()
    for (i in seq_len(nrow(d))) {
        ym <- sub(".*REG(\\d{6})\\.xlsx.*", "\\1", d$url[i])
        ruta <- .of_ruta(con, d$id[i])
        if (is.na(ruta) || !file.exists(ruta)) next
        x <- tryCatch(
            suppressMessages(as.data.frame(readxl::read_excel(
                ruta, sheet = "Régimen_clase", col_names = FALSE,
                col_types = "text"
            ))),
            error = function(e) NULL
        )
        if (is.null(x)) next
        x <- x[rowSums(!is.na(x)) > 0, colSums(!is.na(x)) > 0]
        f <- which(x[[1]] == "Total sistema")
        if (length(f) < 2) next
        v <- function(r, j) as.numeric(x[r, j])
        cl <- c(
            "total", "incapacidad", "jubilacion", "viudedad", "orfandad",
            "favor_familiares"
        )
        a <- f[1]
        b <- f[2]
        res <- data.frame(
            clase = cl,
            n = c(v(a, 2), v(a, 5), v(a, 8), v(b, 2), v(b, 5), v(b, 8)),
            media = c(v(a, 4), v(a, 7), v(a, 10), v(b, 4), v(b, 7), v(b, 10))
        )
        out[[ym]] <- list(
            doc = d$id[i], res = res,
            fecha = as.Date(
                paste0(substr(ym, 1, 4), "-", substr(ym, 5, 6), "-01")
            )
        )
    }
    out
}
#' Contrastar la pensión media y el número de pensiones con la Seguridad Social
#'
#' «Un jubilado cobra de media 1.576 euros», «hay 10,5 millones de pensiones»:
#' tabla «Pensiones en vigor» de la
#' Seguridad Social (REG{AAAAMM}.xlsx, total sistema, por clase). Solo hay
#' descarga abierta del mes más reciente: cada pasada archiva el
#' del mes y la regla usa el archivado cuyo mes es el más próximo al de la
#' emisión (como mucho 2 meses de diferencia; el histórico se
#' acumula desde hoy). «Pensión media» sin clase se compara con el total y con
#' jubilación. «Pensionistas» NO se contrasta con
#' «pensiones» (un pensionista puede cobrar varias). Solo «coincide». Autor
#' `regla:ss-pensiones-v2`.
#' @export
contraste_pensiones <- function(con, autor = "regla:ss-pensiones-v2") {
    S <- .c2_pens_cargar(con)
    .cd_reset(con, autor)
    if (!length(S)) return(invisible(NULL))
    cand <- .cd_cand(
        con, "pensi[óo]n|jubilad|jubilaci", cifra = "\\d", ctx = FALSE
    )
    fn <- function(x, xl, em) {
        if (
            grepl(.C2_ENCUESTA, xl, perl = TRUE) ||
                grepl(.C2_PROMESA, xl, perl = TRUE) ||
                .cd_fut(xl) ||
                grepl(.C2_TERR, xl, perl = TRUE) ||
                grepl(.MACRO_OTRO, xl, perl = TRUE) && !grepl(
                    "espa[ñn]a", xl
                ) ||
                grepl(
                    paste0(
                        "planes? de pensiones|fondos? ",
                        "de pensiones|m[íi]nima|no contributiva|viudedad ",
                        "y|gasto|hucha|fondo de reserva|nuevas? ",
                        "(pensi|jubil|altas)|recién|reci[eé]n|altas|bajas|per ",
                        "c[áa]pita|cotiza|a[ñn]os de|edad|desde|hace|ipc|",
                        "revalori|subida|sub[ei]|aument|incremento|crec[ei]"
                    ),
                    xl, perl = TRUE
                )) return(NULL)
        q <- Filter(function(z) z$kind %in% c("eur", "cnt"), .c2_qty(xl))
        if (length(q) != 1) return(NULL)
        q <- q[[1]]
        if (grepl("millones y medio|y medio", xl)) return(NULL)
        d <- vapply(
            S,
            function(z) as.numeric(abs(difftime(em, z$fecha, units = "days"))),
            0
        )
        if (min(d) > 75) return(NULL)
        z <- S[[which.min(d)]]
        r <- z$res
        cls <- if (grepl("jubilad|jubilaci", xl)) "jubilacion" else if (
            grepl("viud", xl)
        ) "viudedad" else if (grepl("orfandad", xl)) "orfandad" else if (
            grepl("incapacidad|invalidez", xl)
        ) "incapacidad" else NA
        mes <- format(z$fecha, "%m/%Y")
        if (
            grepl("media", xl) &&
                q$kind == "eur" &&
                q$mult == 1 &&
                q$v < 1e5 &&
                q$v >= 100
        ) {
            cl <- if (is.na(cls)) c("total", "jubilacion") else cls
            obs <- r$media[r$clase %in% cl]
            o <- .c2_ok_qty(q, obs)
            return(list(ok = o$ok, doc = z$doc, nota = sprintf(
                paste0(
                    "Dice %s euros de pensión media%s. ",
                    "Seguridad Social, pensiones en ",
                    "vigor a 1/%s (total sistema): ",
                    "%s. Tolerancia ±%s euros (criterio ", "común)."
                ),
                .c2_fmt(q$v, 0), if (is.na(cls)) "" else paste(
                    " de", cls
                ), mes, paste(
                    sprintf(
                        "%s: %s €/mes", r$clase[r$clase %in% cl], .cd_es(obs, 2)
                    ),
                    collapse = "; "
                ), .cd_es(o$tol, 2)
            )))
        }
        if (q$unit == "pensiones" && q$v >= 1e5) {
            cl <- if (is.na(cls)) "total" else cls
            obs <- r$n[r$clase == cl]
            o <- .c2_ok_qty(q, obs)
            return(list(
                ok = o$ok, doc = z$doc,
                nota = sprintf(
                    paste0(
                        "Dice %s pensiones%s. Seguridad ",
                        "Social, pensiones contributivas ",
                        "en vigor a 1/%s: %s. Tolerancia ",
                        "±%s (criterio común)."
                    ),
                    .c2_fmt(q$v, 0), if (is.na(cls)) "" else paste(" de", cls),
                    mes, .c2_fmt(obs, 0), .c2_fmt(o$tol, 0)
                )
            ))
        }
        NULL
    }
    .c2_run(
        con, "Pensiones (Seguridad Social)", "ss-pensiones", cand, fn, autor
    )
}

# ------------------------------ Banco de España: deuda de las CCAA ------------
.c2_bde_csv <- function(con, cod) {
    u <- sprintf(
        "https://www.bde.es/webbe/es/estadisticas/compartido/datos/csv/%s.csv",
        cod
    )
    d <- .of_doc(
        con, "Banco de España", u,
        sprintf(
            paste0(
                "Banco de España, Boletín Estadístico, ",
                "capítulo 13 (%s.csv): deuda PDE de ",
                "las comunidades autónomas"
            ),
            cod
        ),
        "Deuda de las CCAA (BdE)", "csv",
        paste0("https://www.bde.es/webbe/es/estadisticas/temas/administracione",
                "s-publicas.html")
    )
    x <- utils::read.csv(
        .of_ruta(con, d), header = FALSE, stringsAsFactors = FALSE,
        encoding = "latin1", check.names = FALSE
    )
    desc <- unlist(
        x[
            x[[1]] == "DESCRIPCIÓN DE LA SERIE" | grepl(
                "^DESCRIPCI", x[[1]]
            ) & grepl("SERIE", x[[1]]), -1
        ][1, ]
    )
    f <- x[grepl("^(MAR|JUN|SEP|DIC) \\d{4}$", x[[1]]), ]
    mes <- c(MAR = "03-31", JUN = "06-30", SEP = "09-30", DIC = "12-31")
    fe <- as.Date(paste0(substr(f[[1]], 5, 8), "-", mes[substr(f[[1]], 1, 3)]))
    reg <- sub(
        "^PDE \\(SEC 2010\\)\\. CCAA\\. (?:(.*?)\\. )?Deuda PDE.*$", "\\1",
        desc, perl = TRUE
    )
    reg[!nzchar(reg)] <- "Total"
    list(
        doc = d, fecha = fe, reg = reg,
        v = apply(f[, -1, drop = FALSE], 2, as.numeric)
    )
}
.C2_CCAA <- c(
    Andalucía = "andaluc", Aragón = "arag[óo]n",
    "Principado de Asturias" = "asturias", "Illes Balears" = "baleares",
    Canarias = "canarias", Cantabria = "cantabria",
    "Castilla y León" = "castilla y le[óo]n",
    "Castilla-La Mancha" = "castilla[- ]la mancha",
    Cataluña = "catalu[ñn]a|catalana",
    "Comunitat Valenciana" = "valencia|valenciana", Extremadura = "extremadura",
    Galicia = "galicia|gallega",
    "Comunidad de Madrid" = "comunidad de madrid|madrile",
    "Región de Murcia" = "murcia", "Comunidad Foral de Navarra" = "navarra",
    "La Rioja" = "rioja"
)
#' Contrastar la deuda de las comunidades autónomas con el Banco de España
#'
#' «La deuda de las comunidades autónomas es de 355.000 millones», «la deuda de
#' Cataluña supone el 20 % del PIB»:
#' deuda según el Protocolo de Déficit Excesivo (PDE, SEC 2010) del Banco de
#' España, Boletín Estadístico, cap. 13
#' (be1309, miles de euros; be1310, % del PIB regional). Total CCAA o una
#' comunidad nombrada. Un solo importe o un
#' solo porcentaje «del PIB». Año explícito (cierre de diciembre) o los dos
#' últimos trimestres publicados al emitirse
#' (con 60 días de retraso). Quedan fuera quitas, condonaciones, mutualización,
#' FLA y la deuda por habitante. Solo «coincide».
#' Autor `regla:bde-deuda-ccaa-v2`.
#' @export
contraste_deuda_ccaa <- function(con, autor = "regla:bde-deuda-ccaa-v2") {
    a <- .c2_bde_csv(con, "be1309")
    b <- .c2_bde_csv(con, "be1310")
    .cd_reset(con, autor)
    cand <- .cd_cand(con, "deuda", cifra = "\\d", ctx = FALSE)
    fn <- function(x, xl, em) {
        xl <- .c2_num_palabra(xl)
        if (
            grepl(.C2_ENCUESTA, xl, perl = TRUE) ||
                grepl(.C2_PROMESA, xl, perl = TRUE) ||
                .cd_fut(xl) ||
                grepl(
                    paste0(
                        "condon|quita|perdon|mutualiz|asum|\\bfla\\b|fondo ",
                        "de liquidez|por habitante|per ",
                        "c[áa]pita|dependencia|real madrid|hipoteca|estadio|",
                        "autonom[íi]as? ",
                        "(que|con)|d[ée]ficit|intereses|sube|baja|aument|crec|",
                        "redu|desde"
                    ),
                    xl, perl = TRUE
                )
        ) return(NULL)
        todas <- grepl(
            paste0(
                "comunidades aut[óo]nomas|autonom[íi]as|ccaa|deuda ",
                "auton[óo]mica|las comunidades|conjunto ", "de las comunidades"
            ),
            xl
        )
        nom <- names(.C2_CCAA)[vapply(.C2_CCAA, function(z) grepl(z, xl), TRUE)]
        if (
            !grepl(
                paste0("deuda (p[úu]blica )?(de|del|de la|de las|de los|",
                        "auton[óo]mica)"),
                xl
            ) ||
                (!todas && length(nom) != 1) ||
                (todas && length(nom) > 0) ||
                grepl(
                    "espa[ñn]a|estado|administraci[óo]n central|ayuntamientos",
                    xl
                ) && !todas && !length(nom)
        ) return(NULL)
        reg <- if (todas) "Total" else nom
        ye <- as.integer(format(em, "%Y"))
        yy <- .cd_anios(xl, em)
        if (length(yy) > 1) return(NULL)
        elegir <- function(z) {
            j <- which(z$reg == reg)[1]
            if (is.na(j)) return(NULL)
            fe <- z$fecha
            ok <- if (length(yy) == 1) format(fe, "%Y") == yy & format(
                fe, "%m"
            ) == "12" else fe <= em - 60
            ii <- which(ok & !is.na(z$v[, j]))
            if (!length(ii)) return(NULL)
            ii <- if (length(yy) == 1) ii else tail(ii, 2)
            data.frame(f = fe[ii], v = z$v[ii, j])
        }
        p <- .cd_pcts(xl)
        q <- Filter(
            function(z) z$kind %in% c("eur", "bare") && z$mult >= 1e6,
            .c2_qty(xl)
        )
        if (length(p) == 1 && !length(q) && grepl("del pib", xl)) {
            r <- elegir(b)
            if (is.null(r)) return(NULL)
            ok <- .cd_ok_pct(p[[1]], r$v, cuota = TRUE)
            return(list(ok = ok, doc = b$doc, nota = sprintf(
                paste0(
                    "Dice %s %% del PIB de deuda (%s). ",
                    "Banco de España, deuda PDE de ",
                    "las CCAA en %% del PIB (be1310): ",
                    "%s. Tolerancia ±%s puntos."
                ),
                p[[1]]$cif, reg,
                paste(
                    sprintf("%s: %s %%", format(r$f, "%m/%Y"), .cd_es(r$v, 1)),
                    collapse = "; "
                ), if (p[[1]]$dec) "0,1" else "0,5"
            )))
        }
        tp <- regexpr("deuda", xl)[[1]]
        q <- Filter(function(z) z$pos > tp, q)
        if (length(q) > 1) q <- q[1]
        if (length(q) == 1 && length(p) == 0) {
            r <- elegir(a)
            if (is.null(r)) return(NULL)
            o <- .c2_ok_qty(q[[1]], r$v * 1e3)
            return(list(ok = o$ok, doc = a$doc, nota = sprintf(
                paste0(
                    "Dice %s millones de euros de deuda ",
                    "(%s). Banco de España, deuda PDE ",
                    "de las CCAA (be1309): %s. Tolerancia ",
                    "±%s millones (criterio común)."
                ),
                .c2_fmt(q[[1]]$v / 1e6, 0), reg,
                paste(
                    sprintf(
                        "%s: %s M€", format(r$f, "%m/%Y"), .c2_fmt(r$v / 1e3, 0)
                    ),
                    collapse = "; "
                ), .c2_fmt(o$tol / 1e6, 0)
            )))
        }
        NULL
    }
    .c2_run(con, "Deuda de las CCAA (BdE)", "bde-deuda-ccaa", cand, fn, autor)
}

# ------------------------------ AEAT: recaudación tributaria ------------------
.c2_aeat <- function(con) {
    u <- paste0("https://sede.agenciatributaria.gob.es/static_files/Sede/Tema/",
                 "Estadisticas/Recaudacion_Tributaria/Informes_mensuales/Cuadr",
                 "os_estadisticos_series_es_es.xlsx")
    d <- .of_doc(
        con, "Agencia Tributaria", u,
        paste0(
            "AEAT, Informe mensual de recaudación ",
            "tributaria: cuadros estadísticos y ",
            "series (ingresos tributarios netos, ", "1995 en adelante)"
        ),
        "Recaudación tributaria (AEAT)", "xlsx",
        paste0("https://sede.agenciatributaria.gob.es/Sede/datosabiertos/catal",
                "ogo/hacienda/Informe_mensual_de_Recaudacion_Tributaria.shtml")
    )
    x <- suppressMessages(as.data.frame(readxl::read_excel(
        .of_ruta(con, d), sheet = "Ingresos tributarios", col_names = FALSE,
        col_types = "text"
    )))
    f <- x[grepl("^(19|20)\\d\\d$", x[[1]]) & grepl("^\\d+$", x[[2]]), ]
    n <- function(j) suppressWarnings(as.numeric(f[[j]]))
    m <- data.frame(anyo = as.integer(f[[1]]), mes = as.integer(f[[
        2
    ]
    ]), total = n(7), irpf = n(30), sociedades = n(66), iva = n(109))
    list(doc = d, m = m)
}
#' Contrastar la recaudación tributaria con la AEAT
#'
#' «La recaudación del IRPF superó los 140.000 millones el año pasado», «en 2019
#' la recaudación tributaria fue de 212.800
#' millones»: ingresos tributarios netos (Estado, CCAA y entes locales) de la
#' AEAT, Informe mensual de recaudación, serie
#' mensual desde 1995 (miles de euros): total, IRPF, Sociedades e IVA; suma de
#' los 12 meses de un año cerrado. Hace falta un
#' impuesto o «recaudación», un año explícito o «el año pasado» y un solo
#' importe en euros (o una subida porcentual
#' «desde AAAA» / «respecto a AAAA» entre años cerrados). Se excluyen los usos
#' no tributarios («ha recaudado la película»).
#' Solo «coincide». Autor `regla:aeat-recaudacion-v2`.
#' @export
contraste_recaudacion <- function(con, autor = "regla:aeat-recaudacion-v2") {
    s <- .c2_aeat(con)
    .cd_reset(con, autor)
    anual <- stats::aggregate(
        cbind(total, irpf, sociedades, iva) ~ anyo, data = s$m, FUN = sum
    )
    cnt <- table(s$m$anyo)
    anual <- anual[anual$anyo %in% as.integer(names(cnt)[cnt == 12]), ]
    rownames(anual) <- anual$anyo
    cand <- .cd_cand(
        con, "recaud|ingresos tributarios|ingresos fiscales", cifra = "\\d",
        ctx = FALSE
    )
    fn <- function(x, xl, em) {
        xl <- .c2_num_palabra(xl)
        ye <- as.integer(format(em, "%Y"))
        if (
            !grepl(
                paste0(
                    "hacienda|impuesto|fiscal|tributari|irpf|\\biva\\b|",
                    "sociedades|agencia ",
                    "tributaria|estado|gobierno|erario|recaudaci[óo]n"
                ),
                xl
            ) ||
                grepl(
                    paste0(
                        "pel[íi]cula|cine|taquilla|fondos|artista|concierto|",
                        "donativ|solidari|evento|multas|ayuntamiento|municip|",
                        "comunidad|autonom|tasa ",
                        "|tasas|peajes|loter|\\bcom[úu]n"
                    ),
                    xl, perl = TRUE
                )
        ) return(NULL)
        if (
            grepl(.C2_ENCUESTA, xl, perl = TRUE) ||
                grepl(.C2_PROMESA, xl, perl = TRUE) ||
                .cd_fut(xl) ||
                grepl(.C2_TERR, xl, perl = TRUE) ||
                grepl(.MACRO_OTRO, xl, perl = TRUE) && !grepl("espa[ñn]a", xl)
        ) return(NULL)
        nimp <- sum(c(
            grepl("irpf|renta de las personas|impuesto sobre la renta", xl),
            grepl("sociedades", xl), grepl("\\biva\\b|valor a[ñn]adido", xl)
        ))
        if (nimp > 1) return(NULL)
        if (grepl(
            paste0(
                "administraci[óo]n general|millones ",
                "(de euros )?(m[áa]s|menos|extra)|m[áa]s ",
                "que|primeros meses|en lo que llevamos|lo ",
                "que va de|mismo (periodo|per[ií]odo|tiempo)|siete ",
                "primeros|\\bhasta\\b"
            ),
            xl, perl = TRUE
        )) return(NULL)
        col <- if (
            grepl("irpf|renta de las personas|impuesto sobre la renta", xl)
        ) "irpf" else if (grepl("sociedades", xl)) "sociedades" else if (
            grepl("\\biva\\b|valor a[ñn]adido", xl)
        ) "iva" else if (grepl(
            "recaudaci[óo]n|ingresos (tributarios|fiscales)|recaud", xl
        )) "total" else return(NULL)
        if (
            col == "total" &&
                grepl(
                    paste0("irpf|iva|sociedades|especiales|patrimonio|",
                            "sucesiones|tabaco|alcohol|hidrocarb|carburant|",
                            "electricidad|cotizaciones"),
                    xl
                )
        ) return(NULL)
        yy <- .cd_anios(xl, em)
        if (length(yy) > 2 || !length(yy)) return(NULL)
        q <- Filter(
            function(z) z$kind %in% c("eur", "bare") && z$mult >= 1e6,
            .c2_qty(xl)
        )
        p <- .cd_pcts(xl)
        if (
            length(q) == 1 &&
                !length(p) &&
                length(yy) == 1 &&
                as.character(yy) %in% rownames(anual)
        ) {
            obs <- anual[as.character(yy), col] * 1e3
            o <- .c2_ok_qty(q[[1]], obs)
            # «más de X» solo vale si la medida está a ±35 % de X
            if (!identical(q[[1]]$rel, "=") && abs(obs / q[[
                1
            ]
            ]$v - 1) > .35) return(NULL)
            # el contexto nombra un territorio: no es la cifra nacional
            if (
                grepl(.C2_TERR, tolower(.cd_contexto(con, .CD$id, 2L)[[1]]),
                    perl = TRUE
                )
            ) return(NULL)
            return(list(ok = o$ok, doc = s$doc, nota = sprintf(
                paste0(
                    "Dice %s millones de euros de recaudación%s ",
                    "en %d. AEAT, ingresos tributarios ",
                    "netos (Estado + CCAA + CCLL, suma ",
                    "de los 12 meses): %s millones. ",
                    "Tolerancia ±%s millones (criterio ", "común)."
                ),
                .c2_fmt(q[[1]]$v / 1e6, 0), if (col == "total") "" else paste0(
                    " de ", col
                ), yy, .c2_fmt(obs / 1e6, 0), .c2_fmt(o$tol / 1e6, 0)
            )))
        }
        if (
            length(p) == 1 &&
                !length(q) &&
                length(yy) == 2 &&
                all(as.character(yy) %in% rownames(anual)) &&
                grepl("desde|respecto|frente|comparad|que en", xl) &&
                grepl("sub|aument|crec|m[áa]s|incre|disparad", xl)
        ) {
            y0 <- min(yy)
            y1 <- max(yy)
            obs <- 100 * (
                anual[as.character(y1), col] /
                    anual[as.character(y0), col] -
                    1
            )
            ok <- .cd_ok_pct(p[[1]], obs, mult = 2)
            return(list(ok = ok, doc = s$doc, nota = sprintf(
                paste0(
                    "Dice una subida del %s %% de la ",
                    "recaudación%s entre %d y %d. AEAT, ",
                    "ingresos tributarios netos anuales: ",
                    "%s millones (%d) y %s millones ",
                    "(%d), variación %s %%. Tolerancia ", "±%s puntos (×2)."
                ),
                p[[1]]$cif, if (col == "total") "" else paste0(
                    " de ", col
                ), y0, y1, .c2_fmt(anual[as.character(
                    y0
                ), col] / 1e3, 0), y0, .c2_fmt(
                    anual[as.character(y1), col] / 1e3, 0
                ), y1, .cd_es(obs, 1), if (p[[1]]$dec) "0,2" else "1"
            )))
        }
        NULL
    }
    .c2_run(
        con, "Recaudación tributaria (AEAT)", "aeat-recaudacion", cand, fn,
        autor
    )
}

# ------------------------------ BOE: tipos vigentes (IVA y Sociedades) --------
# Texto consolidado por la API de datos abiertos del BOE (un XML con todas las
# versiones; vale la ÚLTIMA). Cada tipo
# se da por bueno solo si su fragmento literal aparece en la última versión del
# artículo; si la ley cambia, la regla calla.
.c2_boe_consolidado <- function(con, id, titulo) {
    u <- sprintf(
        paste0("https://www.boe.es/datosabiertos/api/legislacion-consolidada/i",
                "d/%s/texto"),
        id
    )
    .c2_prefetch(u, "BOE", "xml", "application/xml")
    d <- .of_doc(
        con, "BOE", u, titulo, "Tipos impositivos vigentes (BOE)", "xml",
        sprintf("https://www.boe.es/buscar/act.php?id=%s", id), pausa = 3
    )
    x <- paste(
        readLines(.of_ruta(con, d), warn = FALSE, encoding = "UTF-8"),
        collapse = " "
    )
    list(doc = d, x = x)
}
# texto plano desde la última aparición de «Artículo N.»
.c2_ultimo_art <- function(x, art, n = 30000) {
    m <- gregexpr(
        sprintf("<p class=\"articulo\">Art[íi]culo %s\\.", art), x, perl = TRUE
    )[[1]]
    if (m[1] == -1) return("")
    t <- substr(x, m[length(m)], m[length(m)] + n)
    gsub("\\s+", " ", gsub("<[^>]+>", " ", t))
}
#' Contrastar los tipos generales del IVA y de Sociedades con el BOE consolidado
#'
#' «El IVA general es del 21 %», «el tipo reducido es del 10 %», «el
#' superreducido es del 4 %», «Sociedades tributa al 25 %»:
#' Ley 37/1992 (arts. 90 y 91) y Ley 27/2014 (art. 29), texto consolidado del
#' BOE, última versión. Frase en presente (sin
#' «bajar», «subir», «rebajar»), un solo porcentaje, sin productos concretos
#' (alimentos, luz, libros…) ni territorios forales o
#' Canarias. Solo «coincide». Autor `regla:boe-tipos-v1`.
#' @export
contraste_tipos <- function(con, autor = "regla:boe-tipos-v1") {
    iva <- .c2_boe_consolidado(
        con, "BOE-A-1992-28740",
        paste0(
            "BOE, Ley 37/1992 del Impuesto sobre ",
            "el Valor Añadido, texto consolidado ",
            "(API de legislación consolidada)"
        )
    )
    sc <- .c2_boe_consolidado(
        con, "BOE-A-2014-12328",
        paste0(
            "BOE, Ley 27/2014 del Impuesto sobre ",
            "Sociedades, texto consolidado (API ", "de legislación consolidada)"
        )
    )
    a90 <- .c2_ultimo_art(iva$x, 90, 1500)
    a91 <- .c2_ultimo_art(iva$x, 91, 40000)
    a29 <- .c2_ultimo_art(sc$x, 29, 2500)
    T <- data.frame(
        concepto = c(
            "tipo general del IVA", "tipo reducido del IVA",
            "tipo superreducido del IVA",
            "tipo general del Impuesto sobre Sociedades"
        ), tipo = c(21, 10, 4, 25),
        patron = c(
            "\\biva\\b", "tipo reducido|tipo del iva reducido",
            "tipo superreducido|iva superreducido|tipo super", "sociedades"
        ),
        excluye = c(
            paste0("vuelv|vuelto|volvi|vuelta|recuper|original|retorn|gasolin|",
                    "combustible|carburant|hidrocarb|depósito|deposito|",
                    "factura|pisos|alquiler|reducid|super|alimento|pan\\b|",
                    "leche|huevo|fruta|verdura|luz|electric|gas\\b|libro|",
                    "vivienda|farmac|medic|hosteler|restaur|transporte|cultur|",
                    "entrada|cine|teatro|m[áa]scarilla|energ|peluquer|bares|",
                    "belleza|veh[íi]culo|coche|tabaco|bebida|internet|",
                    "tel[ée]f|gimnas|deport"),
            paste0("vuelv|vuelto|volvi|vuelta|recuper|gasolin|combustible|",
                    "carburant|hidrocarb|super|alimento|pan\\b|leche|huevo|",
                    "libro|vivienda|farmac|medic|luz|electric|gas\\b|hosteler|",
                    "restaur|cultur|pisos|alquiler"),
            paste0("vuelv|vuelto|volvi|vuelta|recuper|alimento|pan\\b|leche|",
                    "huevo|fruta|verdura|libro|farmac|medic|vivienda|prensa|",
                    "dependencia"),
            paste0(
                "pymes|peque|aut[óo]nom|emprendedor|start|cooperativ|nueva ",
                "creaci|banca|bancos|petrol|energ[ée]tic|gravamen ",
                "temporal|m[íi]nimo|multinacional|bonific|socimi|deduc|renta|",
                "consejo|euros|sociedades ",
                "(mercantil|an[óo]nim|limitad|vinculad|pantalla|instrumental)"
            )
        ),
        norma = c(
            "Ley 37/1992, art. 90", "Ley 37/1992, art. 91.Uno",
            "Ley 37/1992, art. 91.Dos", "Ley 27/2014, art. 29"
        ),
        texto = c(
            "al tipo del 21 por ciento",
            "Se aplicará el tipo del 10 por ciento",
            "Se aplicará el tipo del 4 por ciento", "será el 25 por ciento"
        ),
        art = c("a90", "a91", "a91", "a29"), doc = c(
            iva$doc, iva$doc, iva$doc, sc$doc
        ), stringsAsFactors = FALSE
    )
    texto_art <- list(a90 = a90, a91 = a91, a29 = a29)
    T$ok <- vapply(
        seq_len(nrow(T)),
        function(i) grepl(T$texto[i], texto_art[[T$art[i]]], fixed = TRUE), TRUE
    )
    message(sprintf(
        paste0(
            "Tipos vigentes (BOE): %d de %d tipos ",
            "verificados en la última versión del ", "artículo"
        ),
        sum(T$ok), nrow(T)
    ))
    T <- T[T$ok, ]
    .cd_reset(con, autor)
    if (!nrow(T)) return(invisible(NULL))
    cand <- .cd_cand(
        con, "\\biva\\b|sociedades", cifra = "%|por ciento", ctx = FALSE
    )
    fn <- function(x, xl, em) {
        xl <- .c2_num_palabra(xl)
        p <- .cd_pcts(xl)
        if (
            length(p) != 1 ||
                grepl(.C2_ENCUESTA, xl, perl = TRUE) ||
                grepl(.C2_PROMESA, xl, perl = TRUE) ||
                .cd_fut(xl) ||
                grepl(
                    paste0(
                        "baj|sub[ei]|rebaj|reduc[ei]r|reducci|aument|elev|",
                        "crec|desde|hasta|antes|pasar|temporal|prorrog|europe|",
                        "\\bue\\b|media|ocde|franc|alemania|ital|portug|",
                        "canarias|ceuta|melilla|igic|pa[ií]s ",
                        "vasco|navarra|d[ée]ficit|ingres|recaud"
                    ),
                    xl, perl = TRUE
                ) ||
                grepl(.MACRO_OTRO, xl, perl = TRUE) && !grepl(
                    "espa[ñn]a", xl
                )) return(NULL)
        # con un año dicho no es «el tipo vigente»
        if (as.integer(format(em, "%Y")) < 2012 || length(.cd_anios(
            xl, em
        ))) return(NULL)
        hit <- T[vapply(
            seq_len(nrow(T)),
            function(i) grepl(T$patron[i], xl, perl = TRUE) && !grepl(
                T$excluye[i], xl, perl = TRUE
            ),
            TRUE
        ), ]
        if (nrow(hit) != 1) return(NULL)
        if (
            hit$tipo == 21 &&
                !grepl("general|tipo|21|iva del|iva es|iva de", xl)
        ) return(NULL)
        if (hit$tipo == 25 && !grepl(
            "tipo|tributa|gravamen|paga[nr]? ", xl
        )) return(NULL)
        ok <- .cd_ok_pct(p[[1]], hit$tipo, mult = 0.2)
        list(
            ok = ok, doc = hit$doc,
            nota = sprintf(
                paste0(
                    "Dice %s %% (%s). BOE, %s, texto ",
                    "consolidado (última versión): ",
                    "%s %%. Tolerancia exacta (±0,1)."
                ),
                p[[1]]$cif, hit$concepto, hit$norma, .cd_es(hit$tipo, 0)
            )
        )
    }
    .c2_run(con, "Tipos vigentes (BOE)", "boe-tipos", cand, fn, autor)
}


# ------------------------------ INE ECP: «X % de origen extranjero» (presente)
# ---------
#' Contrastar «el X % de la población es de origen extranjero / ha nacido fuera»
#' con la ECP del INE
#'
#' Complementa a `contraste_extranjeros()` (que exige la cifra DESPUÉS de
#' «extranjeros»): aquí la cifra puede ir antes o
#' después, con «de origen extranjero», «nacidos en el extranjero» o «han nacido
#' fuera». Compara con la Estadística Continua de
#' Población, tabla 56937 (país de nacimiento extranjero / total, España). Mismo
#' margen que la otra regla: ±0,5 puntos (×2 con
#' aproximativo) y hasta 1,2 puntos por año transcurrido desde la última cifra
#' publicada. Solo presente, España, un porcentaje; sin
#' territorios, empleo, delitos, ni cifras del pasado o del futuro. Solo
#' «coincide». Autor `regla:ine-ecp-origen-v1`.
#' @export
contraste_origen_extranjero <- function(
    con, autor = "regla:ine-ecp-origen-v1"
) {
    s <- .mk_ecp(con)$nacimiento
    .cd_reset(con, autor)
    cand <- .cd_cand(
        con,
        "origen extranjero|nacid\\w+ (en el extranjero|fuera)|han nacido fuera",
        cifra = "%|por ciento", ctx = FALSE
    )
    fn <- function(x, xl, em) {
        xl <- .c2_num_palabra(xl)
        if (
            grepl(.C2_TERR, xl, perl = TRUE) ||
                grepl(.C2_ENCUESTA, xl, perl = TRUE) ||
                .cd_fut(xl) ||
                grepl(
                    paste0(
                        "hace \\d+|m[ée]dic|afiliad|parad|ocupad|empleo|",
                        "trabaj|cotiz|delit|preso|reclus|detenid|alumn|aula|",
                        "colegio|menores|nacionaliz|ya ",
                        "est[áa]n|desde|a[ñn]os|2076|203\\d|204\\d|205\\d|vot|",
                        "escaño|diputad|sanidad|pensi"
                    ),
                    xl, perl = TRUE
                )
        ) return(NULL)
        if (
            grepl(.MACRO_OTRO, xl, perl = TRUE) &&
                !grepl("espa[ñn]a|espa[ñn]ol", xl)
        ) return(NULL)
        p <- .cd_pcts(xl)
        if (length(p) != 1 || p[[1]]$v < 3 || p[[1]]$v > 40) return(NULL)
        disp <- names(s$total)[as.Date(names(s$total)) + 90 <= em]
        if (!length(disp)) return(NULL)
        pe <- max(disp)
        anos <- as.numeric(em - as.Date(pe)) / 365.25
        o <- s$ext[[pe]] / s$total[[pe]] * 100
        tol <- if (o >= 20) 5 * (if (p[[1]]$aprox) 2 else 1) else 0.05 * o * (
            if (p[[1]]$aprox) 2 else 1
        )
        cre <- max(0, anos - 0.4) * 1.2
        ok <- switch(p[[1]]$rel,
            ">" = o > p[[1]]$v, "<" = o < p[[1]]$v,
            p[[1]]$v >= o - tol && p[[1]]$v <= o + cre + tol
        )
        list(ok = ok, doc = s$doc, nota = sprintf(
            paste0(
                "Dice %s %% de la población de origen ",
                "extranjero (nacida fuera). INE, ECP ",
                "(tabla 56937, 1/%s): %s %%. Margen: ",
                "±%s puntos de redondeo y hasta %s ",
                "de crecimiento desde la última cifra ", "publicada."
            ),
            p[[1]]$cif, format(as.Date(pe), "%m/%Y"), .cd_es(o, 1), .cd_es(
                tol, 1
            ), .cd_es(cre, 1)
        ))
    }
    .c2_run(
        con, "Origen extranjero (INE ECP)", "ine-ecp-origen", cand, fn, autor
    )
}

#' Lanzar los conectores de contraste_cifras2.R
#' @export
contrastes_cifras2 <- function(con) {
    for (f in list(
        contraste_proyecciones, contraste_origen_extranjero,
        contraste_absentismo, contraste_cofog, contraste_pensiones,
        contraste_deuda_ccaa, contraste_recaudacion,
        contraste_recaudacion_total, contraste_tipos, contraste_vut,
        contraste_transparencia, contraste_irregulares
    ))
        tryCatch(
            f(con),
            error = function(e) message("Contraste: ", conditionMessage(e))
        )
    invisible(TRUE)
}
