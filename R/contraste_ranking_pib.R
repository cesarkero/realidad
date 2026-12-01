# =============================================================================
# contraste_ranking_pib.R  —  «España es la economía que más crece de la UE»
# (sin verificar)
#
# regla:eurostat-ranking-pib-v2: ranking del crecimiento real del PIB de España
# entre los 27 países de la UE, con Eurostat (namq_10_gdp, variación sobre el
# mismo trimestre del año anterior, desestacionalizada, y nama_10_gdp, variación
# anual), archivadas con sha256 (clave eurostat_crecimiento_pib). Una descarga
# por día (pausa de 3 s, User-Agent del proyecto).
# Solo frases con España como sujeto, «la/el … que más crece» (o «crece más
# que el resto/los demás») y ámbito explícito: UE, Europa, eurozona, zona
# euro. Fuera: «gran economía», OCDE, G7, «economías avanzadas», comunidades,
# futuro, otro país. Periodo: el año que diga la frase, o sin año el último año
# cerrado y el último trimestre (coincide si es la primera en ambos; no
# coincide si en ninguno; si solo en uno, no_comprobable con los dos rankings).
# En relativo: crecimiento real (volumen encadenado, ya sin inflación) y, como
# referencia, la mediana de la UE y el puesto de España; sin ruptura en 2008 o
# 2020 en la ventana (se avisa si el año es 2020 o 2021: rebote).
# Modo seco: options(realidad.cd_seco = TRUE).
# =============================================================================

.RK_UE <- c("AT", "BE", "BG", "HR", "CY", "CZ", "DK", "EE", "FI", "FR", "DE",
    "EL", "HU", "IE", "IT", "LV", "LT", "LU", "MT", "NL", "PL", "PT", "RO",
    "SK", "SI", "ES", "SE")

.rk_datos <- function(con) {
    g <- paste0("geo=", .RK_UE, collapse = "&")
    a <- .c2_eurostat(con, "nama_10_gdp", paste0(
        "unit=CLV_PCH_PRE&na_item=B1GQ&sinceTimePeriod=2018&", g),
        paste0("Eurostat, PIB a precios constantes: variación anual (nama_10_",
            "gdp), UE27"), "Eurostat crecimiento PIB UE27")
    q <- .c2_eurostat(con, "namq_10_gdp", paste0(
        "unit=CLV_PCH_SM&s_adj=SCA&na_item=B1GQ&sinceTimePeriod=2024-Q1&", g),
        paste0("Eurostat, PIB trimestral: variación sobre el mismo trimestre ",
            "del año anterior (namq_10_gdp), UE27"),
        "Eurostat crecimiento PIB UE27")
    list(a = a, q = q)
}

.rk_rank <- function(d, per) {
    x <- d[d$time == per & !is.na(d$valor), c("geo", "valor")]
    x <- x[order(-x$valor), ]
    y <- x[!x$geo %in% c("IE", "MT", "LU"), ]
    list(n = nrow(x), top = x$geo[1], vtop = x$valor[1],
        sin3 = which(y$geo == "ES"),
        es = x$valor[x$geo == "ES"], puesto = which(x$geo == "ES"),
        med = stats::median(x$valor))
}

#' España «la que más crece» de la UE, frente a Eurostat
#' @export
contraste_ranking_pib <- function(con, autor = "regla:eurostat-ranking-pib-v2") {
    .mk_reset(con, autor)
    a <- DBI::dbGetQuery(con, "SELECT a.id, a.literal,
            substr(COALESCE(p.publicado_en,
                    a.fecha_dicho, a.creado_en), 1, 10) emision
        FROM afirmacion a
        LEFT JOIN transcripcion tr ON tr.id = substr(a.origen_id, 1,
            instr(a.origen_id, '#') - 1)
        LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id
        WHERE a.tipo IN ('dato', 'hecho') AND a.origen_tipo != 'comentario_yt'
            AND a.verificado_por IS NULL AND (a.estado = 'pendiente' OR
            a.contrastado_por IS NULL OR a.contrastado_por LIKE
            'regla:triaje%' OR a.contrastado_por LIKE 'regla:sin-%')")
    pat <- paste0("(econom[íi]a|pa[íi]s|Espa[ñn]a|crecimiento)[^.]{0,60}",
        "(que m[áa]s crec|crece m[áa]s que|m[áa]s crece|crece m[áa]s)")
    a <- a[grepl(pat, a$literal, ignore.case = TRUE, perl = TRUE) &
        grepl("Espa[ñn]a|somos|nuestra econom|nuestro pa[ií]s|la econom[íi]a que",
            a$literal, ignore.case = TRUE, perl = TRUE) &
        grepl("Uni[óo]n Europea|\\bUE\\b|Europa|eurozona|zona euro",
            a$literal, ignore.case = TRUE, perl = TRUE) &
        !grepl(paste0("gran econom|OCDE|\\bG-?7\\b|avanzadas|mundo|comunidad|",
            "regi[óo]n|provincia|veces m[áa]s|acabaremos|vamos a|ser[áa]|",
            "entre las grandes|grandes econom|revis|anualidad|",
            "pr[óo]ximo|mitad de la tabla|no,|Murcia|Madrid|Andaluc|entorno"),
            a$literal, ignore.case = TRUE, perl = TRUE) &
        nchar(a$literal) <= 400, ]
    if (!nrow(a)) return(invisible(0L))
    D <- .rk_datos(con)
    qa <- D$q$d; aa <- D$a$d
    ult_q <- max(qa$time[!is.na(qa$valor)]); ult_a <- max(aa$time)
    # último año con los 27 países
    ok_a <- vapply(sort(unique(aa$time)), function(t) sum(aa$time == t) >= 25,
        NA)
    ult_a <- max(names(ok_a)[ok_a])
    ok_q <- vapply(sort(unique(qa$time)), function(t) sum(qa$time == t) >= 25,
        NA)
    ult_q <- max(names(ok_q)[ok_q])
    # v2 (2026-12-01): periodo = el que cita la frase («en 2023, 2024 y
    # 2025», «el año pasado») o, si no, el último año y trimestre YA
    # publicados el día que se dijo; nunca un dato posterior; sin ese dato,
    # sin veredicto. Un año tras «desde» o «de» («desde 2018», «reforma de
    # 2021») no es el periodo del ranking.
    a$literal <- .norm_miles(a$literal)
    n <- 0L
    for (k in seq_len(nrow(a))) {
        x <- a$literal[k]
        em <- as.Date(a$emision[k])
        ye <- as.integer(format(em, "%Y"))
        # último año anual publicado (Eurostat: abril del año siguiente) y
        # último trimestre publicado (unos 75 días tras su cierre)
        pub_a <- as.character(if (as.integer(format(em, "%m")) >= 4) ye - 1L
            else ye - 2L)
        qs <- sort(unique(qa$time[!is.na(qa$valor)]))
        fin_q <- vapply(qs, function(t) as.character(seq(as.Date(sprintf(
            "%s-%02d-01", substr(t, 1, 4), 3 * as.integer(substr(t, 7, 7)))),
            by = "month", length.out = 2)[2] - 1), "")
        qs_ok <- qs[as.Date(fin_q) + 75 <= em]
        yl <- regmatches(x, gregexpr(paste0("(?<!desde )(?<!desde el )(?<!de )",
            "(?<!del )(?<!\\d)20[12]\\d(?!\\d)"), x, perl = TRUE))[[1]]
        yl <- unique(yl)
        if (grepl("el a[ñn]o pasado|el pasado a[ñn]o|el a[ñn]o anterior",
                x, ignore.case = TRUE)) yl <- unique(c(yl, as.character(ye - 1L)))
        pers <- if (length(yl)) {
            if (any(!yl %in% unique(aa$time)) || any(yl > pub_a)) next
            lapply(yl, function(y) list(tipo = "a", per = y))
        } else {
            pa <- if (pub_a %in% unique(aa$time)) pub_a else next
            c(list(list(tipo = "a", per = pa)), if (length(qs_ok))
                list(list(tipo = "q", per = max(qs_ok))))
        }
        res <- lapply(pers, function(p) c(p, .rk_rank(
            if (p$tipo == "a") aa else qa, p$per)))
        top <- vapply(res, function(r) identical(r$top, "ES"), NA)
        est <- if (all(top)) "coincide" else if (!any(top)) "no_coincide" else
            "no_comprobable"
        det <- paste(vapply(res, function(r) sprintf(paste0(
            "%s %s: España %s %% (puesto %d de %d; puesto %d sin Irlanda, ",
            "Malta ni Luxemburgo, cuyo PIB distorsionan las multinacionales); ",
            "primero %s (%s %%); mediana de la UE %s %%"),
            if (r$tipo == "a") "año" else "trimestre (sobre el mismo del año ",
            r$per, format(round(r$es, 1), decimal.mark = ","), r$puesto, r$n,
            r$sin3, r$top, format(round(r$vtop, 1), decimal.mark = ","),
            format(round(r$med, 1), decimal.mark = ",")), ""), collapse = " | ")
        det <- gsub("trimestre \\(sobre el mismo del año ", "trimestre (interanual) ",
            det)
        rebote <- if (any(vapply(res, function(r) r$per %in% c("2020", "2021"),
            NA))) " Aviso: 2020-2021 es rebote tras la pandemia." else ""
        nota <- sprintf(paste0(
            "Porque en Eurostat (crecimiento real del PIB, volumen encadenado, ",
            "UE27; namq_10_gdp y nama_10_gdp; documentos %s y %s) %s.%s %s ",
            "Regla eurostat-ranking-pib-v2, sin verificar por una persona."),
            D$a$doc, D$q$doc, det, rebote, switch(est,
                coincide = "España es la primera de la UE en todos los periodos.",
                no_coincide = "España no es la primera de la UE en ninguno.",
                paste0("España es la primera solo en uno de los dos periodos: ",
                    "la frase no dice cuál y no se resuelve.")))
        .d4_w(con, a$id[k], est, D$a$doc, nota, autor, list(list(
            cifra_dicha = "la que más crece", unidad = "puesto",
            magnitud = "crecimiento real del PIB, ranking UE27",
            serie = "eurostat_crecimiento_pib", periodo = paste(vapply(res,
                function(r) r$per, ""), collapse = "; "),
            valor_oficial = res[[1]]$puesto, veredicto = if (est ==
                "coincide") "coincide" else if (est == "no_coincide")
                "no_coincide" else "sin_dato", seguridad = "media",
            porque = "Puesto 1 de 27 = «la que más crece»")), x)
        n <- n + 1L
    }
    message("Ranking PIB UE: ", n, " frases")
    invisible(n)
}
