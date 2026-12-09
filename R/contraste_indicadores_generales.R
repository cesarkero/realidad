# =============================================================================
# contraste_indicadores_generales.R  —  reglas por INDICADOR (no por debate)
# para cifras de políticos y medios; se aplican a cualquier frase con la misma
# magnitud.
# Reglas fijas y públicas, sin modelo de lenguaje: con los mismos datos, el
# mismo resultado. Solo series oficiales archivadas con sha256.
#
#   regla:cis-clase-v1          «se consideraba de clase baja o pobre» (CIS,
#                               pregunta espontánea de clase social).
#   regla:eurostat-presion-v1   presión fiscal de España frente a la UE
#                               (gov_10a_taxag; ventanas desde 2017-2019).
#   regla:eurostat-defensa-v1   «N millones más en defensa» (COFOG GF02); sin
#                               dato del año dicho: sin_dato_oficial + relativo.
#   regla:eurostat-recorte-v1   peso de un recorte anunciado (112.000 M) en el
#                               gasto de las AAPP, PIB y por habitante.
#   regla:epa-ocupados-paro-v1  ocupados frente al 4T de 2019 y tasa de paro
#                               frente a la UE (EPA, Eurostat).
#   regla:ine-ipc-guerra-v1     «inflación antes / después de un suceso» (IPC).
#   regla:interior-subida-v1    «la inmigración irregular ha subido un X %».
#   regla:ine-ecp-extranjeros-v2  «N millones de extranjeros» (ECP 56942).
#   regla:ss-hucha-v1           hucha de las pensiones y pensión media de 2018
#                               (Seguridad Social, solo a mano).
#   regla:recaudacion-2018-v1   «hemos recaudado un X % más que en 20XX».
#
# Cada patrón es de una FORMA de frase (p. ej. «recaudado un X % más de
# impuestos que en AAAA»), no de un directo; lo que no encaja queda pendiente
# y lo recoge contraste_triaje_tramos.R. Cada nota empieza por «Porque…», cita
# el documento con su sha256 y pone la cifra en relativo y en el tiempo
# (regla:relativo-v1), con marca de 2008 y 2020. Modo seco:
# options(realidad.cd_seco = TRUE) no escribe nada (atributo «log»).
# =============================================================================

.D4 <- new.env()
.D4$log <- NULL

.d4_es <- function(x, d = 1) format(
    round(x, d), decimal.mark = ",", big.mark = ".", nsmall = d, trim = TRUE
)
.d4_cand <- function(con, patron) {
    a <- .mk_cand(con, patron)
    a[nchar(a$literal) <= 700, ]
}
.d4_pcts <- function(x) {
    m <- regmatches(x, gregexpr("(?<![\\d.,])\\d+(?:,\\d+)?(?=\\s?%)", x,
        perl = TRUE))[[1]]
    as.numeric(sub(",", ".", m))
}
.d4_sha <- function(con, doc) .ee_sha(con, doc)

.d4_w <- function(con, id, estado, doc, nota, autor, cifras, literal = NA) {
    .D4$log <- rbind(.D4$log, data.frame(
        id = id, estado = estado, autor = autor, literal = literal,
        nota = nota, stringsAsFactors = FALSE
    ))
    if (isTRUE(getOption("realidad.cd_seco", FALSE))) return(invisible(FALSE))
    afirmacion_contrastar(con, id, estado, doc, nota, autor = autor,
        cifras = cifras)
    invisible(TRUE)
}

.d4_eur <- function(con, cod, q, titulo)
    .c2_eurostat(con, cod, q, titulo, "Eurostat COFOG")

# ---------------------------------------------------------------- CIS: clase
#' Clase social subjetiva (CIS, pregunta espontánea): % «clase baja», «clase
#' pobre» y «clase trabajadora/obrera» en cada barómetro archivado
#' @export
cis_clase_social <- function(con) {
    L <- .cis_lista()
    out <- list()
    for (i in seq_len(nrow(L))) {
        d <- DBI::dbGetQuery(con, paste0(
            "SELECT d.id, f.ruta_archivo FROM acervo_documento d JOIN fuente ",
            "f ON f.id = d.fuente_id WHERE d.url = ?"
        ), params = list(L$marginales[i]))
        if (!nrow(d) || is.na(d$ruta_archivo[1]) ||
                !file.exists(d$ruta_archivo[1])) next
        tx <- system2("pdftotext", c("-layout", "-enc", "UTF-8",
            shQuote(d$ruta_archivo[1]), "-"), stdout = TRUE, stderr = FALSE)
        j <- grep("clase social dir[íi]a Ud\\. que pertenece", tx)
        if (!length(j)) {
            out[[length(out) + 1]] <- data.frame(
                estudio = L$estudio[i], mes = L$mes[i], baja = NA_real_,
                pobre = NA_real_, obrera = NA_real_, doc = d$id[1]
            )
            next
        }
        b <- tx[j[1]:min(length(tx), j[1] + 20)]
        v <- function(et) {
            l <- grep(paste0("^\\s+", et, "\\s+\\d"), b, value = TRUE)[1]
            if (is.na(l)) return(NA_real_)
            .cis_num(sub("^.*\\s(\\d+,\\d+)\\s*$", "\\1", l))
        }
        out[[length(out) + 1]] <- data.frame(
            estudio = L$estudio[i], mes = L$mes[i],
            baja = v("Clase baja"), pobre = v("Clase pobre"),
            obrera = v("Clase trabajadora/obrera"), doc = d$id[1]
        )
    }
    do.call(rbind, out)
}

# Dos frases seguidas del mismo directo: «…el 3 % se consideraba de clase baja
# o pobre.» y «¿Sabe cuántos hay ahora? El 20 % de los españoles.» (la
# segunda solo vale si la anterior habla de clase baja o pobre).
contraste_cis_clase <- function(con, autor = "regla:cis-clase-v1") {
    .mk_reset(con, autor)
    a <- .d4_cand(con, paste0("clase baja o pobre|cu[áa]ntos hay ahora\\?",
        ".{0,12}\\d+ ?% de los espa[ñn]oles"))
    if (!nrow(a)) return(invisible(0L))
    S <- cis_clase_social(con)
    con_p <- S[!is.na(S$baja), ]
    con_p$bp <- con_p$baja + con_p$pobre
    con_p <- con_p[order(con_p$mes), ]
    ult <- con_p[nrow(con_p), ]
    sin <- S[is.na(S$baja) & grepl("^2018", S$mes), ]
    tend <- lapply(seq_len(nrow(con_p)), function(i)
        list(con_p$mes[i], round(con_p$bp[i], 1)))
    serie <- sprintf(paste0(
        "En el tiempo, en los %d barómetros archivados de %s a %s, clase ",
        "baja + clase pobre está entre el %s y el %s %% (hoy «clase pobre» ",
        "sola: %s %%), sin la subida de 3 a 20 que describe la frase; sin ",
        "base de 2018 no hay ruptura de 2008 ni de 2020 que marcar."),
        nrow(con_p), con_p$mes[1], ult$mes, .d4_es(min(con_p$bp)),
        .d4_es(max(con_p$bp)), .d4_es(ult$pobre))
    for (k in seq_len(nrow(a))) {
        x <- a$literal[k]
        p <- .d4_pcts(x)
        if (length(p) != 1) next
        if (grepl("cu[áa]ntos hay ahora", x, ignore.case = TRUE)) {
            ant <- DBI::dbGetQuery(con, paste0(
                "SELECT literal FROM afirmacion WHERE fuente_id = (SELECT ",
                paste0("fuente_id FROM afirmacion WHERE id = ?) AND ",
                    "t_inicio < (SELECT "),
                "t_inicio FROM afirmacion WHERE id = ?) AND t_inicio > ",
                "(SELECT ",
                "",
                "t_inicio FROM afirmacion WHERE id = ?) - 15 ORDER BY ",
                "t_inicio DESC"), params = list(a$id[k], a$id[k], a$id[k]))
            if (!any(grepl("clase baja o pobre", ant$literal))) next
            tol <- tolerancia_cuota(p, ult$bp)
            est <- if (tol$ok) "coincide" else "no_coincide"
            nota <- sprintf(paste0(
                "Porque en el barómetro del CIS de %s (estudio %s; %s), ",
                "pregunta espontánea «¿A qué clase social diría Ud. que ",
                "pertenece?», el %s %% se define como clase baja (%s %%) o ",
                "clase pobre (%s %%); la frase anterior habla de «clase ",
                "baja o ",
                "",
                "pobre» y esta dice %s %%: %s %s Regla cis-clase-v1, sin ",
                "verificar por una persona."), ult$mes, ult$estudio,
                .d4_sha(con, ult$doc), .d4_es(ult$bp), .d4_es(ult$baja),
                .d4_es(ult$pobre), .d4_es(p, 0), tol$texto, serie)
            .d4_w(con, a$id[k], est, ult$doc, nota, autor, list(
                list(cifra_dicha = paste0(p, " %"), valor_dicho = p,
                    unidad = "%", magnitud = "se considera clase baja o pobre",
                    periodo = ult$mes, serie = "cis_barometro",
                    medida = "CIS, pregunta de clase social: baja + pobre",
                    valor_oficial = round(ult$bp, 1), veredicto = est,
                    seguridad = "media", porque = tol$texto,
                    documento_id = ult$doc, tendencia = tend)), x)
        } else {
            nota <- sprintf(paste0(
                "Porque no hay un barómetro del CIS de 2018 con la pregunta ",
                "de ",
                "",
                "clase social subjetiva: los %d barómetros de 2018 archivados ",
                "(%s) solo traen el estatus socioeconómico asignado por el ",
                "entrevistador, y la pregunta empieza a archivarse en %s. Hoy ",
                "(%s) clase baja + pobre suma el %s %% (clase pobre sola, el ",
                "%s %%; %s), así que el 3 %% de partida solo se parece al ",
                "dato actual de «clase pobre». %s Regla cis-clase-v1, sin ",
                "verificar por una persona."), nrow(sin),
                paste(sin$mes, collapse = ", "), con_p$mes[1], ult$mes,
                .d4_es(ult$bp), .d4_es(ult$pobre), .d4_sha(con, ult$doc),
                serie)
            .d4_w(con, a$id[k], "sin_dato_oficial", ult$doc, nota, autor, list(
                list(cifra_dicha = paste0(p, " %"), valor_dicho = p,
                    unidad = "%",
                    magnitud = "se consideraba clase baja o pobre (2018)",
                    serie = "cis_barometro",
                    medida = paste0("CIS: pregunta no incluida en los ",
                        "barómetros de 2018"),
                    veredicto = "sin_dato", seguridad = "baja",
                    porque = "Los barómetros de 2018 archivados no la traen.",
                    documento_id = sin$doc[1])), x)
        }
    }
    invisible(nrow(a))
}

# ----------------------------------------------------------- presión fiscal
contraste_presion_fiscal <- function(con, autor = "regla:eurostat-presion-v1") {
    .mk_reset(con, autor)
    a <- .d4_cand(con,
    "presi[óo]n fiscal.{0,80}(sub|aument).{0,100}(uni[óo]n|\\bue\\b)")
    if (!nrow(a)) return(invisible(0L))
    tx <- .d4_eur(con, "gov_10a_taxag", paste0(
        "geo=ES&geo=EU27_2020&sector=S13&unit=PC_GDP&na_item=D2_D5_D91_D61_M_",
        "D995&sinceTimePeriod=2015"),
        paste0("Eurostat: impuestos y cotizaciones sociales, % del PIB, ",
            "España y UE27 (gov_10a_taxag)"))
    es <- stats::setNames(tx$d$valor[tx$d$geo == "ES"],
        tx$d$time[tx$d$geo == "ES"])
    ue <- stats::setNames(tx$d$valor[tx$d$geo == "EU27_2020"],
        tx$d$time[tx$d$geo == "EU27_2020"])
    fin <- max(names(es))
    for (k in seq_len(nrow(a))) {
        p <- .d4_pcts(a$literal[k])
        if (length(p) != 2) next
        vent <- expand.grid(ini = c("2017", "2018", "2019"),
            fin = c(as.character(as.integer(fin) - 1L), fin),
            stringsAsFactors = FALSE)
        res <- do.call(rbind, lapply(seq_len(nrow(vent)), function(i) {
            i0 <- vent$ini[i]; i1 <- vent$fin[i]
            data.frame(ini = i0, fin = i1,
                es_pp = es[[i1]] - es[[i0]], ue_pp = ue[[i1]] - ue[[i0]],
                es_rel = 100 * (es[[i1]] / es[[i0]] - 1),
                ue_rel = 100 * (ue[[i1]] / ue[[i0]] - 1))
        }))
        cuadra <- function(v, o) abs(abs(o) - v) / abs(o) <= .05 + 1e-9
        res$ok <- (cuadra(p[1], res$es_pp) & cuadra(p[2], res$ue_pp)) |
            (cuadra(p[1], res$es_rel) & cuadra(p[2], res$ue_rel))
        estado <- if (any(res$ok)) "coincide" else "no_coincide"
        tab <- paste(sprintf("%s-%s: España %s pp (%s %%), UE27 %s pp (%s %%)",
            res$ini, res$fin, .d4_es(res$es_pp), .d4_es(res$es_rel),
            .d4_es(res$ue_pp), .d4_es(res$ue_rel)), collapse = "; ")
        nota <- sprintf(paste0(
            "Porque Eurostat (gov_10a_taxag, impuestos y cotizaciones ",
            "sociales de todas las administraciones, %% del PIB; %s) da para ",
            "España %s %% en 2018 y %s %% en %s, y para la UE27 %s %% y %s %% ",
            "(%s): España sube %s puntos y la UE27 %s. La frase dice que ",
            "España sube %s y la UE baja %s; probadas las ventanas desde ",
            "2017, 2018 y 2019 hasta %s y %s, en puntos o en variación ",
            "relativa (margen ±5 %% de la cifra oficial), %s. Ventanas: %s. ",
            "La UE27 casi no se mueve (cuota casi constante); España parte de ",
            "una base menor, así que su subida en puntos incluye el ",
            "crecimiento del PIB nominal y el ciclo (2020 marca una ruptura ",
            "por el covid, con la presión en máximos relativos). Regla ",
            "eurostat-presion-v1, sin verificar por una persona."
        ), .d4_sha(con, tx$doc), .d4_es(es[["2018"]]), .d4_es(es[[fin]]), fin,
        .d4_es(ue[["2018"]]), .d4_es(ue[[fin]]), "2018 a último año",
        .d4_es(es[[fin]] - es[["2018"]]), .d4_es(ue[[fin]] - ue[["2018"]]),
        .d4_es(p[1]), .d4_es(p[2]), as.character(as.integer(fin) - 1L), fin,
        if (any(res$ok)) "alguna ventana encaja con las dos cifras" else
            "ninguna encaja con las dos cifras a la vez", tab)
        .d4_w(con, a$id[k], estado, tx$doc, nota, autor, list(
            list(cifra_dicha = paste0(p[1], " %"), valor_dicho = p[1],
                unidad = "puntos de PIB",
                magnitud = "presión fiscal de España (subida)",
                periodo = paste0("2018-", fin), serie = "recaudacion_total",
                medida = "Eurostat gov_10a_taxag, ES, % del PIB",
                valor_oficial = round(es[[fin]] - es[["2018"]], 1),
                valor_inicio = es[["2018"]], valor_fin = es[[fin]],
                veredicto = estado, seguridad = "media",
                porque = "Ninguna ventana encaja con las dos cifras.",
                documento_id = tx$doc,
                tendencia = lapply(names(es), function(y)
                    list(y, es[[y]]))),
            list(cifra_dicha = paste0("-", p[2], " %"), valor_dicho = -p[2],
                unidad = "puntos de PIB",
                magnitud = "presión fiscal de la UE27",
                periodo = paste0("2018-", fin), serie = "recaudacion_total",
                medida = "Eurostat gov_10a_taxag, UE27, % del PIB",
                valor_oficial = round(ue[[fin]] - ue[["2018"]], 1),
                valor_inicio = ue[["2018"]], valor_fin = ue[[fin]],
                veredicto = estado, seguridad = "media", porque = tab,
                documento_id = tx$doc)), a$literal[k])
    }
    invisible(nrow(a))
}

# ----------------------------------------------------------------- defensa
.d4_cofog <- function(con) {
    m <- .d4_eur(con, "gov_10a_exp", paste0(
        "geo=ES&sector=S13&unit=MIO_EUR&na_item=TE&cofog99=GF02&cofog99=GF07&",
        "cofog99=GF09&cofog99=TOTAL&sinceTimePeriod=2007"),
        paste0("Eurostat: gasto de las AAPP por función COFOG, millones de ",
            "euros, España (gov_10a_exp)"))
    g <- m$d
    list(doc = m$doc, v = function(f, y) g$valor[g$cofog99 == f &
        g$time == y], anios = sort(unique(g$time[g$cofog99 == "TOTAL"])))
}

contraste_defensa <- function(con, autor = "regla:eurostat-defensa-v1") {
    .mk_reset(con, autor)
    a <- .d4_cand(con, paste0("\\d\\.\\d{3} millones (de euros )?m[áa]s.{0,60}",
        "defensa|defensa.{0,60}\\d\\.\\d{3} millones (de euros )?m[áa]s"))
    a <- a[!grepl("5 ?%", a$literal) & grepl("20[12]\\d", a$literal), ]
    if (!nrow(a)) return(invisible(0L))
    C <- .d4_cofog(con)
    den <- relativo_denominadores(con, "Nacional", desde = 2002)
    ult <- max(C$anios)
    d18 <- C$v("GF02", "2018"); d24 <- C$v("GF02", ult)
    t24 <- C$v("TOTAL", ult)
    pib <- den$pib_euros[den$anyo == as.integer(ult)] / 1e6
    ipc <- stats::setNames(den$ipc, den$anyo)
    d18c <- d18 * ipc[[ult]] / ipc[["2018"]]
    for (k in seq_len(nrow(a))) {
        x <- a$literal[k]
        v <- .mk_num(regmatches(x, regexpr("\\d+\\.\\d{3}(?= millones)", x,
            perl = TRUE)))
        anio <- regmatches(x, regexpr("20\\d\\d", x))
        nota <- sprintf(paste0(
            "Porque la serie oficial del gasto en defensa (Eurostat, COFOG ",
            "GF02, administraciones públicas; %s) llega hasta %s y no tiene ",
            "el año de la frase%s: no se puede comprobar. Lo publicado, en ",
            "relativo y en el tiempo: %s M€ en 2018, %s M€ en %s (+%s M€, ",
            "+%s %% nominal; +%s %% en euros constantes de %s), el %s %% del ",
            "PIB y el %s %% del gasto público total de ese año; el salto de ",
            "2022 (%s M€) es la mayor subida anual de la serie (no hay ",
            "ruptura de 2008 ni de 2020 en esta partida). La cifra dicha, ",
            "%s M€ «más», equivale a %s veces el aumento acumulado de 2018 a ",
            "%s y al %s %% del PIB de %s; la cifra de la OTAN (criterio ",
            "distinto del COFOG: incluye pensiones militares, clases pasivas ",
            "y gasto fuera de la función defensa) no está archivada y no es ",
            "comparable. Regla eurostat-defensa-v1, sin verificar por una ",
            "persona."
        ), .d4_sha(con, C$doc), ult, if (length(anio)) paste0(" (", anio, ")")
        else "", .d4_es(d18, 0), .d4_es(d24, 0), ult, .d4_es(d24 - d18, 0),
        .d4_es(100 * (d24 / d18 - 1)),
        .d4_es(100 * (d24 / d18c - 1)), "2025 (precios de ese año)",
        .d4_es(100 * d24 / pib), .d4_es(100 * d24 / t24),
        .d4_es(C$v("GF02", "2022"), 0), .d4_es(v, 0),
        .d4_es(v / (d24 - d18)), ult, .d4_es(100 * v / pib), ult)
        .d4_w(con, a$id[k], "sin_dato_oficial", C$doc, nota, autor, list(
            list(cifra_dicha = paste0(.d4_es(v, 0), " millones"),
                valor_dicho = v * 1e6, unidad = "euros",
                magnitud = "gasto en defensa (aumento)", periodo_dicho = anio,
                periodo = ult, serie = "eurostat_cofog",
                medida = "Eurostat COFOG GF02: aumento 2018 al último año",
                valor_oficial = (d24 - d18) * 1e6, valor_inicio = d18 * 1e6,
                valor_fin = d24 * 1e6, veredicto = "sin_dato",
                seguridad = "media",
                porque = "El año dicho no está publicado (COFOG llega a 2024).",
                documento_id = C$doc,
                tendencia = lapply(C$anios[C$anios >= "2007"], function(y)
                    list(y, C$v("GF02", y))))), x)
    }
    invisible(nrow(a))
}

# ---------------------------------------------------- recorte de 112.000 M
contraste_recorte <- function(con, autor = "regla:eurostat-recorte-v1") {
    .mk_reset(con, autor)
    a <- .d4_cand(con, paste0(
        "11[25]\\.000 millones|prácticamente un 10 ?% del gasto|no es el 10",
        " ?%.{0,25}ronda el 50 ?%"))
    a <- a[!grepl("bruto|consolidad", a$literal) &
               !grepl("^¿|\\?\\s*$", a$literal) &
               !vapply(tolower(a$literal), .cd_fut, NA), ]
    if (!nrow(a)) return(invisible(0L))
    C <- .d4_cofog(con)
    den <- relativo_denominadores(con, "Nacional", desde = 2002)
    ult <- max(C$anios); yy <- as.integer(ult)
    tot <- C$v("TOTAL", ult)
    pib <- den$pib_euros[den$anyo == yy] / 1e6
    hab <- den$habitantes[den$anyo == yy]
    san <- C$v("GF07", ult); edu <- C$v("GF09", ult)
    R <- 112000
    rel <- sprintf(paste0(
        "Relativo (regla:relativo-v1; COFOG %s, último año publicado, %s): ",
        "112.000 M€ son el %s %% del gasto de las administraciones públicas ",
        "(%s M€), el %s %% del PIB (%s M€), %s € por habitante, y %s veces el ",
        "gasto público en sanidad (%s M€) más educación (%s M€) juntos. ",
        "Con el gasto de 2025 aún sin publicar (sube unos 5-6 %% al año) la ",
        "cuota sería algo menor, de en torno al %s %%. En el tiempo: el gasto ",
        "público total pasó de %s M€ en 2018 a %s M€ en %s; el aumento de ",
        "todo el gasto desde 2018 es de %s M€ (el recorte equivale a la mitad ",
        "de ese aumento). ",
        "Ruptura de 2020: el gasto salta ese año por el covid (%s M€ en ",
        "2019, %s en 2020)."
    ), ult, .d4_sha(con, C$doc), .d4_es(100 * R / tot), .d4_es(tot, 0),
    .d4_es(100 * R / pib), .d4_es(pib, 0), .d4_es(R * 1e6 / hab, 0),
    .d4_es(R / (san + edu)), .d4_es(san, 0), .d4_es(edu, 0),
    .d4_es(100 * R / (tot * 1.055)),
    .d4_es(C$v("TOTAL", "2018"), 0), .d4_es(tot, 0), ult,
    .d4_es(tot - C$v("TOTAL", "2018"), 0),
    .d4_es(C$v("TOTAL", "2019"), 0), .d4_es(C$v("TOTAL", "2020"), 0))
    fila <- function(txt, vd, oficial, ver, unidad = "% del gasto público")
        list(cifra_dicha = txt, valor_dicho = vd, unidad = unidad,
            magnitud = "recorte propuesto frente al gasto público",
            periodo = ult, serie = "eurostat_cofog",
            medida = "Eurostat COFOG, total gasto de las AAPP",
            valor_oficial = round(oficial, 1), veredicto = ver,
            seguridad = "media", porque = rel, documento_id = C$doc,
            por_habitante = round(R * 1e6 / hab),
            pct_pib_fin = round(100 * R / pib, 2))
    for (k in seq_len(nrow(a))) {
        x <- a$literal[k]
        cuota <- 100 * R / tot
        if (grepl("pr[áa]cticamente un 10 ?% del gasto", x)) {
            tol <- tolerancia_cuota(10, cuota)
            est <- if (tol$ok) "coincide" else "no_coincide"
            nota <- sprintf(paste0(
                "Porque, con el gasto de las administraciones públicas de %s ",
                "(Eurostat COFOG, %s M€), 112.000 M€ son el %s %% del gasto, ",
                "y la frase dice «prácticamente un 10 %%»: %s Si la base ",
                "fuese el PIB (%s %%) tampoco sería el 10 %%. %s Regla ",
                "eurostat-recorte-v1, sin verificar por una persona."
            ), ult, .d4_es(tot, 0), .d4_es(cuota), tol$texto,
            .d4_es(100 * R / pib), rel)
            .d4_w(con, a$id[k], est, C$doc, nota, autor,
                list(fila("10 %", 10, cuota, est)), x)
        } else if (grepl("ronda el 50", x)) {
            nota <- sprintf(paste0(
                "Porque el 50 %% no es del gasto total: 112.000 M€ son el ",
                "50 %% de los 224.000 M€ que Vox dice poner en cuestión ",
                "(cifra de la entrevista citada, no oficial: 180.000 M€ de ",
                "transferencias a las comunidades y 44.000 de otras ",
                "partidas), y frente al gasto de las administraciones ",
                "públicas son el %s %%. %s Regla eurostat-recorte-v1, sin ",
                "verificar por una persona."), .d4_es(cuota), rel)
            .d4_w(con, a$id[k], "otra_magnitud", C$doc, nota, autor,
                list(fila("50 %", 50, cuota, "otra_magnitud")), x)
        } else {
            nota <- sprintf(paste0(
                "Porque la cifra es el recorte que anunció un portavoz de ",
                "Vox en una entrevista: no hay serie oficial que mida una ",
                "propuesta, y su base (224.000 M€ «en cuestión») tampoco ",
                "figura en una fuente oficial archivada. Lo que sí se puede ",
                "medir es su peso. %s%s Regla eurostat-recorte-v1, sin ",
                "verificar por una persona."), rel,
                if (grepl("11 veces", x)) paste0(" «11 veces los recortes de ",
                "Rajoy» exigiría unos 10.000 M€ de recorte en 2012-13, ",
                "cifra que no se ha podido archivar con fuente oficial en ",
                "esta tanda.") else "")
            .d4_w(con, a$id[k], "sin_dato_oficial", C$doc, nota, autor,
                list(fila("112.000 millones", R * 1e6, tot, "sin_dato",
                    "M€")), x)
        }
    }
    invisible(nrow(a))
}

# --------------------------------------------------------------------- EPA
contraste_epa_ocupados_paro <- function(con,
autor = "regla:epa-ocupados-paro-v1") {
    .mk_reset(con, autor)
    a <- .d4_cand(con, paste0(
        "\\d millones de personas (empleadas|ocupadas) m[áa]s que antes de la",
        " pandemia|tasa de paro en Espa[ñn]a es el \\d+,\\d+"))
    if (!nrow(a)) return(invisible(0L))
    oc <- .ee_tabla(con, 65109, "EPA: ocupados por sexo y grupo de edad")
    tp <- .ee_tabla(con, 65219, "EPA: tasas de paro por sexo y grupo de edad")
    ot <- oc$t[oc$t$edad == "Total", ]
    O <- stats::setNames(ot$v * 1000, ot$periodo)
    tt <- tp$t[tp$t$edad == "Total", ]
    T <- stats::setNames(as.numeric(sub(",", ".", tt$valor)), tt$periodo)
    tri <- max(names(O))
    eu <- NULL
    for (k in seq_len(nrow(a))) {
        x <- a$literal[k]
        if (grepl("empleadas|ocupadas", x)) {
            v <- as.numeric(sub(",", ".",
            sub("^.*?(\\d+(?:,\\d+)?) millones.*$",
                "\\1", x, perl = TRUE))) * 1e6
            o <- unname(O[tri] - O["2019T4"])
            cmp <- tolerancia_comparar(v, o, x, tolerancia_pos(x, v))
            est <- if (cmp$ok) "coincide" else "no_coincide"
            rel <- 100 * (unname(O[tri]) / unname(O["2019T4"]) - 1)
            nota <- sprintf(paste0(
                "Porque la EPA (INE, tabla 65109: %s) da %s millones de ",
                "ocupados en el %s y %s millones en el 4T de 2019 (último ",
                "trimestre antes del covid): %s millones más (+%s %%), y la ",
                "frase dice %s. Margen %s. En relativo y en el tiempo: +%s %% ",
                "sobre 2019 en %s años (la base no cae en el valle de 2020 ni ",
                "en el pico de 2008; en 2008-2013 se destruyeron unos 3,7 ",
                paste0("millones de empleos). Regla epa-ocupados-paro-v1, ",
                    "sin verificar por "),
                "una persona."), .d4_sha(con, oc$doc),
                .d4_es(unname(O[tri]) / 1e6, 2), .ee_trim(tri),
                .d4_es(unname(O["2019T4"]) / 1e6, 2), .d4_es(o / 1e6, 2),
                .d4_es(rel), .d4_es(v / 1e6, 0), cmp$motivo, .d4_es(rel),
                .d4_es((as.integer(substr(tri, 1, 4)) * 4 +
                    as.integer(substr(tri, 6, 6)) - 8080) / 4, 1))
            .d4_w(con, a$id[k], est, oc$doc, nota, autor, list(
                list(cifra_dicha = "3 millones", valor_dicho = v,
                    unidad = "personas",
                    magnitud = "ocupados más que en el 4T de 2019",
                    periodo = tri, serie = "ine_epa",
                    medida = "INE, EPA: ocupados, total nacional",
                    valor_oficial = round(o),
                    valor_inicio = unname(O["2019T4"]),
                    valor_fin = unname(O[tri]), veredicto = est,
                    seguridad = "media", porque = cmp$motivo,
                    documento_id = oc$doc)), x)
        } else {
            v <- as.numeric(sub(",", ".", sub("^.*es el (\\d+,\\d+).*$", "\\1",
                x)))
            if (is.null(eu)) eu <- .d4_eur(con, "une_rt_m", paste0(
                "geo=ES&geo=EU27_2020&s_adj=SA&age=TOTAL&sex=T&unit=PC_ACT&",
                "sinceTimePeriod=2026-01"),
                "Eurostat: tasa de paro mensual, España y UE27 (une_rt_m)")
            ue <- eu$d[eu$d$geo == "EU27_2020", ]
            ue <- ue[order(ue$time), ]
            u_ult <- ue[nrow(ue), ]
            e_ult <- unname(T[tri])
            ant <- unname(T[names(T) == paste0(as.integer(substr(tri, 1, 4)) -
                1L, substr(tri, 5, 6))])
            q1 <- unname(T[paste0(substr(tri, 1, 4), "T1")])
            tol <- tolerancia_cuota(v, e_ult)
            razon <- e_ult / u_ult$valor
            est <- if (tol$ok && razon >= 1.9) "coincide" else "no_coincide"
            nota <- sprintf(paste0(
                "Porque la EPA (INE, tabla 65219: %s) da una tasa de paro del ",
                "%s %% en el %s (último publicado antes del debate; la del ",
                "1T de 2026 fue del %s %%, que es la cifra dicha), y la frase ",
                "dice %s %%: %s Segunda cifra, «el doble de la media de la ",
                "UE»: Eurostat (une_rt_m, desestacionalizada; %s) da %s %% ",
                "para la UE27 en %s y %s %% para España, es decir %s veces, ",
                "no ",
                "",
                "dos. En relativo y en el tiempo: mismo trimestre del año ",
                "anterior, %s %%; la tasa lleva bajando desde el máximo del ",
                "26 %% (2013, tras la crisis de 2008) y está en mínimos desde ",
                "2008; el covid (2020) subió poco la tasa por los ERTE. Regla ",
                "epa-ocupados-paro-v1, sin verificar por una persona."),
                .d4_sha(con, tp$doc), .d4_es(e_ult, 2), .ee_trim(tri),
                .d4_es(q1, 2), .d4_es(v), tol$texto, .d4_sha(con, eu$doc),
                .d4_es(u_ult$valor), u_ult$time,
                .d4_es(eu$d$valor[eu$d$geo == "ES" & eu$d$time == u_ult$time]),
                .d4_es(razon, 2), .d4_es(ant, 2))
            .d4_w(con, a$id[k], est, tp$doc, nota, autor, list(
                list(cifra_dicha = paste0(.d4_es(v), " %"), valor_dicho = v,
                    unidad = "%", magnitud = "tasa de paro de España",
                    periodo = tri, serie = "ine_epa",
                    medida = "INE, EPA: tasa de paro, total nacional",
                    valor_oficial = e_ult, veredicto = if (tol$ok)
                        "coincide" else "no_coincide", seguridad = "media",
                    porque = tol$texto, documento_id = tp$doc),
                list(cifra_dicha = "el doble de la media de la UE",
                    valor_dicho = 2, unidad = "veces",
                    magnitud = "paro de España / paro de la UE27",
                    periodo = u_ult$time, serie = "eurostat_pib_empleo_ue",
                    medida = "Eurostat une_rt_m", valor_oficial = round(razon,
                    2),
                    veredicto = "no_coincide", seguridad = "media",
                    porque = sprintf("%s frente a %s", .d4_es(e_ult),
                        .d4_es(u_ult$valor)), documento_id = eu$doc)), x)
        }
    }
    invisible(nrow(a))
}

# --------------------------------------------------------------------- IPC
.d4_ipc <- function(con) {
    d <- .of_doc(con, "INE",
        "https://www.ine.es/jaxiT3/files/t/es/csv_bdsc/76134.csv",
        "IPC: tasa de variación (tabla 76134)", "IPC", "csv",
        "https://www.ine.es/jaxiT3/Tabla.htm?t=76134")
    tb <- utils::read.csv2(.of_ruta(con, d), encoding = "UTF-8",
        colClasses = "character", check.names = FALSE)
    s <- tb[tb[[1]] == "Variación anual" & tb[[2]] == "Índice general", ]
    list(doc = d, s = stats::setNames(
        as.numeric(sub(",", ".", s[[4]])), sub("M", "-", s[[3]])))
}

contraste_ipc_guerra <- function(con, autor = "regla:ine-ipc-guerra-v1") {
    .mk_reset(con, autor)
    a <- .d4_cand(con, paste0("inflaci[óo]n.{0,40}antes de la guerra.{0,60}",
        "por debajo del \\d.{0,60}despu[ée]s de la guerra.{0,40}por encima ",
        "del"))
    if (!nrow(a)) return(invisible(0L))
    I <- .d4_ipc(con)
    for (k in seq_len(nrow(a))) {
        x <- a$literal[k]
        em <- substr(a$emision[k], 1, 7)
        s <- I$s[names(I$s) <= em]
        s <- s[order(names(s))]
        antes <- s[names(s) >= "2026-01" & names(s) <= "2026-02"]
        desp <- s[names(s) >= "2026-03"]
        nums <- as.numeric(sub(",", ".", regmatches(x, gregexpr(
            "(?<=por (debajo|encima) del )\\d+(?:,\\d+)?", x,
            perl = TRUE))[[1]]))
        ok <- max(antes) < nums[1] && max(desp) > nums[2]
        est <- if (ok) "coincide" else "no_coincide"
        serie <- paste(sprintf("%s %s %%", names(s[names(s) >= "2025-10"]),
            .d4_es(s[names(s) >= "2025-10"])), collapse = "; ")
        nota <- sprintf(paste0(
            "Porque el IPC general (INE, tabla 76134, variación anual; %s) ",
            "estaba en %s %% en enero y febrero de 2026 (menos de %s %%), ",
            "subió al %s %% en marzo y alcanzó %s %% en %s (más de %s %%). ",
            "Supuesto: el INE no fecha la guerra de Irán; se toma como corte ",
            "el salto de febrero a marzo de 2026 (de %s a %s %%), y la frase ",
            "se cumple con cualquier corte entre febrero y agosto. Serie: %s. ",
            "En relativo y en el tiempo: la tasa del último mes publicado al ",
            "emitirse es %s %% (%s), frente a %s %% un año antes; sin ",
            "ruptura de 2008 ni de 2020 en el periodo (la inflación de 2022, ",
            "con máximo del 10,8 %%, es el precedente). Regla ",
            "ine-ipc-guerra-v1, sin verificar por una persona."),
            .d4_sha(con, I$doc), .d4_es(max(antes)), .d4_es(nums[1], 0),
            .d4_es(s[["2026-03"]]), .d4_es(max(desp)),
            names(desp)[which.max(desp)], .d4_es(nums[2]),
            .d4_es(s[["2026-02"]]), .d4_es(s[["2026-03"]]), serie,
            .d4_es(s[[length(s)]]), names(s)[length(s)],
            .d4_es(I$s[[paste0(as.integer(substr(names(s)[length(s)], 1, 4)) -
                1L, substr(names(s)[length(s)], 5, 7))]]))
        .d4_w(con, a$id[k], est, I$doc, nota, autor, list(
            list(cifra_dicha = "por debajo del 3 %", valor_dicho = nums[1],
                unidad = "%", magnitud = "inflación antes de la guerra",
                periodo = "2026-01/02", serie = "ine_ipc",
                medida = "INE, IPC general, variación anual",
                valor_oficial = max(antes), veredicto = est,
                seguridad = "media", porque = "Enero y febrero de 2026",
                documento_id = I$doc),
            list(cifra_dicha = "por encima del 4,5 %", valor_dicho = nums[2],
                unidad = "%", magnitud = "inflación después de la guerra",
                periodo = names(desp)[which.max(desp)], serie = "ine_ipc",
                medida = "INE, IPC general, variación anual",
                valor_oficial = max(desp), veredicto = est,
                seguridad = "media", porque = serie, documento_id = I$doc,
                tendencia = lapply(names(s[names(s) >= "2025-10"]),
                    function(y) list(y, s[[y]])))), x)
    }
    invisible(nrow(a))
}

# ---------------------------------------------------------------- Interior
contraste_interior_subida <- function(con,
                                      autor = "regla:interior-subida-v1") {
    .mk_reset(con, autor)
    a <- .d4_cand(con, paste0("inmigraci[óo]n irregular ha subido (un |el )?",
        "\\d+ ?%"))
    if (!nrow(a)) return(invisible(0L))
    D <- interior_irregulares_datos(con)
    D <- D[D$clave == "total", ]
    for (k in seq_len(nrow(a))) {
        x <- a$literal[k]
        v <- .d4_pcts(x)[1]
        R <- irregulares_frente_pico(D, 2023, "total",
            hasta = substr(a$emision[k], 1, 10))
        c1 <- max(D$corte[D$corte <= a$emision[k]])
        r <- D[D$corte == c1, ][1, ]
        ytd <- 100 * (r$actual / r$anterior - 1)
        cierre25 <- D$actual[D$corte == "2025-12-31"]
        tol <- tolerancia_comparar(v, ytd, x, tolerancia_pos(x, v))
        est <- if (tol$ok) "coincide" else "no_coincide"
        pico <- D$actual[D$corte == "2023-12-31"]
        pico24 <- D$actual[D$corte == "2024-12-31"]
        nota <- sprintf(paste0(
            "Porque el informe quincenal de Interior (corte %s; %s) da %s ",
            "llegadas irregulares en lo que va de 2026 frente a %s en el ",
            "mismo ",
            "",
            "periodo de 2025: %s %%, y la frase dice %s %%. Margen %s. Sin ",
            "periodo en la frase, es la comparación que se usa para «ha ",
            "subido»; no hay informes archivados de 2018-2021 (Wayback no los ",
            "devolvió), así que no se puede comprobar una subida «desde ",
            "2018». ",
            "",
            "En relativo y en el tiempo: el total de 2025 fue %s (%s %% sobre ",
            "el año anterior del propio informe) y el máximo archivado es el ",
            "de %s (%s, 2023 ó 2024); 2026 sigue un %s %% por debajo de ese ",
            "pico en acumulado. Regla interior-subida-v1, sin verificar por ",
            "una persona."), c1, .d4_sha(con, r$doc), .d4_es(r$actual, 0),
            .d4_es(r$anterior, 0), .d4_es(ytd), .d4_es(v, 0), tol$motivo,
            .d4_es(cierre25, 0),
            .d4_es(D$pct[D$corte == "2025-12-31"]),
            if (pico24 > pico) "2024" else "2023", .d4_es(max(pico, pico24), 0),
            .d4_es(abs(R$v_ytd)))
        .d4_w(con, a$id[k], est, r$doc, nota, autor, list(
            list(cifra_dicha = paste0(v, " %"), valor_dicho = v, unidad = "%",
                magnitud = paste0("llegadas irregulares: variación del ",
                    "acumulado anual"),
                periodo = c1, serie = "interior_irregulares",
                medida = "Interior, informe quincenal: acumulado frente a 2025",
                valor_oficial = round(ytd, 1), valor_inicio = r$anterior,
                valor_fin = r$actual, veredicto = est, seguridad = "media",
                porque = tol$motivo, documento_id = r$doc)), x)
    }
    invisible(nrow(a))
}

# ---------------------------------------------------------- extranjeros ECP
contraste_extranjeros_ecp <- function(con,
                                         autor =
                                         "regla:ine-ecp-extranjeros-v2") {
    .mk_reset(con, autor)
    a <- .d4_cand(con, paste0("extranjer\\w+,? que son \\d+ millones|^\\d+ ",
        "millones de migrantes que aportan"))
    if (!nrow(a)) return(invisible(0L))
    z <- .rel_ine_serie(con, "ECP701", 60,
        "INE, ECP: población extranjera, total nacional (tabla 56942)",
        "Población extranjera (ECP)", 56942)
    p <- .rel_ine_serie(con, "ECP320", 60,
        "INE, ECP: población total, total nacional (tabla 56940)",
        "Población (ECP)", 56940)
    dz <- attr(z, "doc")
    z <- z[order(z$fecha), ]
    for (k in seq_len(nrow(a))) {
        x <- a$literal[k]
        v <- as.numeric(sub("^.*?(\\d+) millones.*$", "\\1", x)) * 1e6
        ult <- z[z$fecha <= as.Date(a$emision[k]), ]
        ult <- ult[nrow(ult), ]
        ene <- z[format(z$fecha, "%m-%d") == "12-31" &
                     z$fecha <= as.Date(a$emision[k]), ]
        ene <- ene[nrow(ene), ]
        cmp <- tolerancia_comparar(v, ult$valor, x, tolerancia_pos(x, v))
        cmp2 <- tolerancia_comparar(v, ene$valor, x, tolerancia_pos(x, v))
        ok <- cmp$ok || cmp2$ok
        est <- if (ok) "coincide" else "no_coincide"
        pt <- p$valor[match(ult$fecha, p$fecha)]
        j18 <- which.min(abs(z$fecha - as.Date("2018-03-31")))
        z18 <- z$valor[j18]
        p18 <- p$valor[match(z$fecha[j18], p$fecha)]
        nota <- sprintf(paste0(
            "Porque la Estadística Continua de Población del INE (tabla ",
            "56942; %s) da %s extranjeros residentes a %s (%s al cierre ",
            "de 2025, 1 de enero de 2026) y la frase dice %s: margen %s; ",
            "%s. En relativo y en el tiempo: son el %s %% de la población ",
            "(%s millones), frente al %s %% de %s (%s millones de ",
            "extranjeros), es decir +%s %% en el periodo mientras la ",
            "población total sube %s %%; no incluye ruptura de 2008 ni de ",
            "2020. Regla ine-ecp-extranjeros-v2, sin verificar por una ",
            "persona."),
            .d4_sha(con, dz), .d4_es(ult$valor, 0), format(ult$fecha),
            .d4_es(ene$valor, 0), .d4_es(v, 0), cmp$motivo,
            if (ok) "dentro del margen" else "fuera del margen",
            .d4_es(100 * ult$valor / pt), .d4_es(pt / 1e6, 2),
            .d4_es(100 * z18 / p18), format(z$fecha[j18]),
            .d4_es(z18 / 1e6, 2),
            .d4_es(100 * (ult$valor / z18 - 1)),
            .d4_es(100 * (pt / p18 - 1)))
        .d4_w(con, a$id[k], est, dz, nota, autor, list(
            list(cifra_dicha = .d4_es(v / 1e6, 0), valor_dicho = v,
                unidad = "personas",
                magnitud = "población extranjera residente",
                periodo = format(ult$fecha), serie = "ine_extranjeros",
                medida = "INE, ECP tabla 56942", valor_oficial = ult$valor,
                veredicto = est, seguridad = "media", porque = cmp$motivo,
                documento_id = dz)), x)
    }
    invisible(nrow(a))
}

# ------------------------------------------- hucha de las pensiones (SS)
# «la hucha la dejaron en 5 millones, hoy en 20.000 millones» y «6.000 euros
# más de media al año cobran los pensionistas»: Fondo de Reserva y pensión
# media de 2018 (Seguridad Social) solo a mano. La transcripción dice «5
# millones»: es incoherente con «multiplicado por tres» y con el orden de
# magnitud del fondo; se anota que lo plausible es «5.000 millones» y no se
# contrasta la cifra tal cual.
contraste_hucha <- function(con, autor = "regla:ss-hucha-v1") {
    .mk_reset(con, autor)
    a <- .d4_cand(con, "hucha de las pensiones.{0,140}\\b5 millones")
    if (!nrow(a)) return(invisible(0L))
    S <- utils::read.csv(file.path(.raiz(), "modelo/fuentes/series.csv"),
        stringsAsFactors = FALSE, encoding = "UTF-8")
    s <- S[S$clave == "seg_fondo_reserva", ][1, ]
    for (k in seq_len(nrow(a))) {
        nota <- paste0(
            "Porque la serie oficial existe pero no se puede traer sola: ",
            s$organismo, ", ", s$serie, " (", s$url, "; ", s$nota, ") Dos ",
            "reservas. (1) La transcripción dice «5 millones», incoherente ",
            "con «multiplicado por tres» hasta 20.000 millones (el factor ",
            "sería 4.000): lo plausible es «5.000 millones» (factor cuatro, ",
            "no ",
            "",
            "tres); no se contrasta la cifra tal cual ni se da por corregida ",
            "la transcripción. (2) «6.000 euros más de media al año» exige la ",
            "pensión media de 2018, de la que no hay histórico archivado ",
            "(solo ",
            "",
            "el mes más reciente). En relativo: el Fondo de Reserva llegó a ",
            "superar los 66.000 M€ en 2011 (máximo, antes de la ruptura de ",
            "2008-2012) según la propia Seguridad Social; el saldo hoy debe ",
            "compararse en euros constantes y en % del gasto anual en ",
            "pensiones. Regla ss-hucha-v1, sin verificar por una persona.")
        .d4_w(con, a$id[k], "sin_dato_oficial", NA, nota, autor, list(
            list(cifra_dicha = "5 millones (¿5.000?) y 20.000 millones",
                unidad = "M€", magnitud = "saldo del Fondo de Reserva",
                serie = "seg_fondo_reserva",
                medida = paste0(s$organismo, ": ", s$serie),
                veredicto = "sin_dato", seguridad = "baja",
                porque = paste0("Solo a mano: ", s$url))), a$literal[k])
    }
    invisible(nrow(a))
}

# ------------------------------------- «recaudado un 57 % más que en 2018»
contraste_recaudado_2018 <- function(con, autor = "regla:recaudacion-2018-v1") {
    .mk_reset(con, autor)
    a <- .d4_cand(con, paste0("recaudado un \\d+ ?% m[áa]s de impuestos que ",
        "en 20\\d\\d"))
    if (!nrow(a)) return(invisible(0L))
    R <- recaudacion_total_serie(con)
    A <- .rt_aeat(con)
    for (k in seq_len(nrow(a))) {
        x <- a$literal[k]
        v <- .d4_pcts(x)[1]
        y0 <- sub("^.*que en (20\\d\\d).*$", "\\1", x)
        yf <- max(names(R$total))
        yfa <- max(names(A$serie)[names(A$serie) <= yf])
        var_t <- 100 * (R$total[[yf]] / R$total[[y0]] - 1)
        var_a <- 100 * (A$serie[[yfa]] / A$serie[[y0]] - 1)
        con_t <- 100 * ((R$total[[yf]] / R$ipc[[yf]]) /
            (R$total[[y0]] / R$ipc[[y0]]) - 1)
        ct <- tolerancia_comparar(v, var_t, "")
        ca <- tolerancia_comparar(v, var_a, "")
        est <- if (ct$ok || ca$ok) "coincide" else "no_coincide"
        nota <- sprintf(paste0(
            "Porque, sumando impuestos y cotizaciones de todas las ",
            "administraciones (Eurostat gov_10a_taxag, presión fiscal; %s, ",
            "por el PIB del INE; %s), se recaudó %s M€ en %s y %s M€ en %s: ",
            "+%s %%; los ingresos tributarios netos de la Agencia Tributaria ",
            "(%s) pasan de %s a %s M€ (%s-%s): +%s %%. La frase dice %s %%: ",
            "%s (total: %s; AEAT: %s). En euros constantes el total sube %s %%",
            " y la presión fiscal pasa de %s %% a %s %% del PIB (ruptura de ",
            "2020: el covid hunde el PIB y sube la cuota). Regla ",
            "recaudacion-2018-v1, sin verificar por una persona."),
            .d4_sha(con, R$doc_pf), .d4_sha(con, R$doc_pib),
            .d4_es(R$total[[y0]], 0), y0, .d4_es(R$total[[yf]], 0), yf,
            .d4_es(var_t), .d4_sha(con, A$doc), .d4_es(A$serie[[y0]], 0),
            .d4_es(A$serie[[yfa]], 0), y0, yfa, .d4_es(var_a), .d4_es(v, 0),
            if (est == "coincide") "coincide con alguna medida" else
                "no coincide con ninguna", ct$motivo, ca$motivo,
            .d4_es(con_t), .d4_es(R$pf[[y0]]), .d4_es(R$pf[[yf]]))
        .d4_w(con, a$id[k], est, R$doc_pf, nota, autor, list(
            list(cifra_dicha = paste0(v, " %"), valor_dicho = v, unidad = "%",
                magnitud = paste0("recaudación total frente a ", y0),
                periodo = paste0(y0, "-", yf), serie = "recaudacion_total",
                medida = "Eurostat presión fiscal x PIB INE",
                valor_oficial = round(var_t, 1),
                valor_inicio = R$total[[y0]], valor_fin = R$total[[yf]],
                constantes_pct = round(con_t, 1), veredicto = est,
                seguridad = "media", porque = ct$motivo,
                documento_id = R$doc_pf),
            list(cifra_dicha = paste0(v, " %"), valor_dicho = v, unidad = "%",
                magnitud = paste0("ingresos tributarios netos frente a ", y0),
                periodo = paste0(y0, "-", yfa), serie = "aeat_recaudacion",
                medida = "AEAT, ingresos tributarios netos",
                valor_oficial = round(var_a, 1), veredicto = est,
                seguridad = "media", porque = ca$motivo,
                documento_id = A$doc)), x)
    }
    invisible(nrow(a))
}

#' Lanza las reglas del debate a cuatro
#' @export
contrastes_indicadores_generales <- function(con) {
    .D4$log <- NULL
    .tt_liberar(con)
    for (f in list(contraste_cis_clase, contraste_presion_fiscal,
            contraste_defensa, contraste_recorte, contraste_epa_ocupados_paro,
            contraste_ipc_guerra, contraste_interior_subida,
            contraste_extranjeros_ecp, contraste_hucha,
            contraste_recaudado_2018))
        tryCatch(f(con), error = function(e)
            message("Contraste debate4: ", conditionMessage(e)))
    message(sprintf("Indicadores generales: %d contrastes (%s)", NROW(.D4$log),
        paste(names(table(.D4$log$estado)), table(.D4$log$estado), sep = "=",
            collapse = ", ")))
    invisible(structure(TRUE, log = .D4$log))
}
