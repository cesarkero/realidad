# =============================================================================
# contraste_comercio.R — comercio exterior (regla:comercio-exterior-v1)
#
# Fuentes (API de difusión de Eurostat, permitida por el robots.txt de
# ec.europa.eu; User-Agent del proyecto, pausa de 3 s, sha256 en el acervo):
#   - ext_lt_intratrd: comercio de España con el mundo, la UE-27 y fuera de la
#     UE, por grupo de producto (CUCI), millones de euros, anual desde 1999.
#   - ext_st_eu27_2020sitc: comercio de la UE-27 con China, EE. UU., Reino
#     Unido, Rusia, India, Japón, Suiza, Turquía, Brasil, Marruecos y Argelia,
#     mensual (se suma el año completo).
#   - nama_10_gdp: PIB de España a precios corrientes, para el relativo.
# Licencia: reutilización libre de Eurostat con cita (Decisión 2011/833/UE).
# No cubre: socios concretos de España (Datacomex, sin conexión), productos
# finos («prendas de vestir», «aceite»), años en curso ni ventanas de 12 meses.
#
# Qué compara: «España exportó 356 millones de euros en 2023» frente a la
# serie. Coincide con ±2 % (±5 % con «casi/unos/alrededor»; «más de» cuenta
# si la serie lo supera sin pasar del 15 %); no coincide si difiere más de
# 10 %; con una diferencia intermedia queda pendiente. Siempre en relativo
# (regla:relativo-v1): variación frente al año anterior y a 2019, peso sobre el
# PIB (España) y sobre el comercio total; 2008 y 2020 se marcan. Euros
# corrientes (sin deflactar). Modo seco: `escribir = FALSE`.
# =============================================================================

.CX <- "regla:comercio-exterior-v1"

.CX_SOCIOS <- c(
    "china" = "CN", "estados unidos" = "US", "eeuu" = "US",
    "ee\\.? ?uu" = "US", "reino unido" = "GB", "rusia" = "RU",
    "india" = "IN", "jap[óo]n" = "JP", "suiza" = "CH", "turqu[íi]a" = "TR",
    "brasil" = "BR", "marruecos" = "MA", "argelia" = "DZ"
)

.cx_series <- function(con) {
    es <- .c2_eurostat(con, "ext_lt_intratrd", paste0(
        "geo=ES&freq=A&partner=WORLD&partner=EU27_2020&partner=EXT_EU27_2020",
        "&indic_et=MIO_EXP_VAL&indic_et=MIO_IMP_VAL&sinceTimePeriod=1999"),
        "Eurostat, comercio exterior de España (ext_lt_intratrd)",
        "Comercio exterior")
    soc <- paste0("&partner=", c(unname(.CX_SOCIOS), "WORLD", "EXT_EU27_2020"),
        collapse = "")
    ue <- .c2_eurostat(con, "ext_st_eu27_2020sitc", paste0(
        "geo=EU27_2020&sitc06=TOTAL&indic_et=TRD_VAL&stk_flow=IMP&stk_flow=EXP",
        soc, "&sinceTimePeriod=2002-01"),
        paste0("Eurostat, comercio exterior de la UE-27 por socio ",
            "(ext_st_eu27_2020sitc)"),
        "Comercio exterior")
    pib <- .c2_eurostat(con, "nama_10_gdp",
        "unit=CP_MEUR&na_item=B1GQ&geo=ES&sinceTimePeriod=1999",
        "Eurostat, PIB de España a precios corrientes (nama_10_gdp)",
        "Comercio exterior")
    d <- es$d
    d$rep <- "ES"
    d$flujo <- ifelse(d$indic_et == "MIO_EXP_VAL", "EXP", "IMP")
    d$prod <- d$sitc06
    d$anio <- d$time
    a <- d[, c("rep", "flujo", "partner", "prod", "anio", "valor")]
    u <- ue$d
    u$anio <- substr(u$time, 1, 4)
    u$mes <- u$time
    cuenta <- stats::aggregate(mes ~ stk_flow + partner + anio, u,
        function(x) length(unique(x)))
    suma <- stats::aggregate(valor ~ stk_flow + partner + anio, u, sum)
    suma <- merge(suma, cuenta)
    suma <- suma[suma$mes == 12, ]
    b <- data.frame(rep = "UE", flujo = suma$stk_flow, partner = suma$partner,
        prod = "TOTAL", anio = suma$anio, valor = suma$valor)
    list(t = rbind(a, b), pib = .eurostat_anual(pib$d),
        docs = c(es$doc, ue$doc, pib$doc))
}

.cx_valor <- function(S, rep, flujo, partner, prod, anio) {
    x <- S$t[S$t$rep == rep & S$t$flujo == flujo & S$t$partner == partner &
        S$t$prod == prod & S$t$anio == anio, "valor"]
    if (length(x) == 1 && !is.na(x)) x else NA_real_
}

# «N millones», «N mil millones»: en millones de euros
.cx_cifras <- function(xl) {
    re <- paste0("(\\d{1,3}(?:\\.\\d{3})+|\\d+(?:,\\d+)?)\\s*(mil millones|",
        "millones|m\\.?€)")
    m <- regmatches(xl, gregexpr(re, xl, perl = TRUE))[[1]]
    vapply(m, function(z) {
        v <- .smi4_num(sub("\\s*(mil millones|millones|m\\.?€).*", "", z))
        if (grepl("mil millones", z)) v * 1000 else v
    }, 0, USE.NAMES = FALSE)
}

.cx_juzgar <- function(x, emision, S, ficha = NULL) {
    xl <- tolower(.norm_miles(x))
    sin <- function(m) list(estado = NA_character_, motivo = m, nota = "")
    if (!is.null(ficha)) {  # indicador, cifra, unidad y año: de la ficha
        if (!ficha$ok) return(sin(ficha$motivo))
        if (!grepl("^comercio exterior", ficha$indicador))
            return(sin("la ficha no es de comercio exterior"))
        if (!ficha$unidad %in%
            c("millones_euros", "millones de euros", "euros"))
            return(sin("unidad incompatible (no son euros)"))
        if (ficha$subtipo != "total") return(sin("la ficha no es un total"))
        if (ficha$ambito %in% c("otro_pais", "otro"))
            return(sin("ámbito distinto de España y la UE"))
    }
    exp_ <- grepl("exporta|export[óo]|vend[ií]|ventas al exterior", xl)
    imp_ <- grepl("importa|import[óo]|compras al exterior", xl)
    if (!exp_ && !imp_)
        return(sin("no habla de exportaciones o importaciones"))
    if (exp_ && imp_) return(sin("habla de exportaciones e importaciones"))
    flujo <- if (exp_) "EXP" else "IMP"
    if (grepl("d[óo]lares|\\$|usd", xl)) return(sin("cifra en dólares"))
    if (grepl(paste0("prev[ée]|previsi|se prev|espera|objetivo|vamos a|",
        "podr[íi]a|propone|propuesta"), xl, perl = TRUE))
        return(sin("previsión o propuesta"))
    prod <- grepl(paste0("prendas|ropa|textil|agr[íi]col|agroalim|alimentos|",
        "vino|aceite|autom[óo]vil|coches|armas|defensa|energ|gas natural|",
        "petr[óo]leo|farmac|tecnolog|semiconduct|bienes de equipo|f[áa]rmacos|",
        "frutas|hortalizas|cerdo|porcino|calzado|juguetes|cosm[ée]tic|deporte",
        "|metal|acero|cer[áa]mic|maquinaria|material|veh[íi]culos|miel|",
        "servicios|turismo|contrat|vivienda"), xl, perl = TRUE)
    if (prod) return(sin("producto sin serie comparable en Eurostat (CUCI)"))
    ue <- grepl("uni[óo]n europea|\\bue\\b|europa", xl)
    es <- grepl("espa[ñn]|nuestro pa[íi]s|espa[ñn]olas?", xl)
    if (ue && es && !grepl("a la uni[óo]n europea|a la ue|con la ue", xl))
        return(sin("territorio ambiguo"))
    rep <- if (es) "ES" else if (ue) "UE" else NA
    if (is.na(rep)) return(sin("sin territorio (ni España ni la UE)"))
    partner <- "WORLD"
    soc <- names(.CX_SOCIOS)[vapply(names(.CX_SOCIOS),
        function(p) grepl(p, xl, perl = TRUE), NA)]
    if (grepl("extracomunit|fuera de la (ue|uni[óo]n)|terceros pa[íi]ses", xl))
        partner <- "EXT_EU27_2020"
    else if (grepl("intracomunit|a (la )?(ue|uni[óo]n europea)|comunitari",
        xl) && rep == "ES") partner <- "EU27_2020"
    if (length(soc)) {
        if (rep == "ES")
            return(sin("socio concreto de España: Datacomex, sin conexión"))
        if (length(soc) > 1) return(sin("varios socios"))
        partner <- .CX_SOCIOS[[soc]]
    }
    cif <- if (is.null(ficha)) .cx_cifras(xl) else
        ficha$valor / if (ficha$unidad == "euros") 1e6 else 1
    if (length(cif) != 1) return(sin("no hay una sola cifra en millones"))
    if (is.na(emision) || nchar(emision) < 10)
        return(sin("sin fecha de emisión"))
    anios <- if (is.null(ficha)) unique(regmatches(xl, gregexpr(
        "\\b20[0-2]\\d\\b", xl))[[1]]) else as.character(ficha$anio)
    if (!is.null(ficha) && is.na(ficha$anio)) anios <- character()
    if (length(anios) != 1) {
        if (grepl("a[ñn]o pasado|el pasado a[ñn]o", xl) && !length(anios))
            anios <- as.character(as.integer(substr(emision, 1, 4)) - 1L)
        else return(sin("sin un único año"))
    }
    ref <- .cx_valor(S, rep, flujo, partner, "TOTAL", anios)
    if (is.na(ref)) return(sin("el año no está en la serie"))
    # una cifra de otra escala (una miel, un sector, un contrato) no es el
    # total: sin veredicto
    if (cif / ref < 0.5 || cif / ref > 2)
        return(sin("cifra de otra escala que el total del flujo"))
    aprox <- grepl("casi|unos|alrededor|cerca de|aproximadamente", xl)
    mas <- grepl("m[áa]s de|superior|superando|por encima|supera", xl)
    r <- cif / ref
    ok <- if (mas) r <= 1.0 + 0.02 && r >= 0.85 else abs(r - 1) <= if (aprox)
        0.05 else 0.02
    quien <- if (rep == "ES") "España" else "la UE-27"
    qpar <- switch(partner, WORLD = "con el mundo", EU27_2020 = "con la UE-27",
        EXT_EU27_2020 = "con países de fuera de la UE", paste("con", partner))
    ant <- .cx_valor(S, rep, flujo, partner, "TOTAL",
        as.character(as.integer(anios) - 1L))
    a19 <- .cx_valor(S, rep, flujo, partner, "TOTAL", "2019")
    tot <- .cx_valor(S, rep, if (flujo == "EXP") "IMP" else "EXP", partner,
        "TOTAL", anios)
    pib <- S$pib[anios]
    rel <- paste0(
        if (!is.na(ant)) sprintf(" Frente a %d: %s %%.", as.integer(anios) - 1L,
            .of_es(100 * (ref / ant - 1))) else "",
        if (!is.na(a19) && anios != "2019") sprintf(" Frente a 2019: %s %%.",
            .of_es(100 * (ref / a19 - 1))) else "",
        if (rep == "ES" && !is.na(pib)) sprintf(" Pesa el %s %% del PIB.",
            .of_es(100 * ref / pib)) else "",
        if (!is.na(tot)) sprintf(" El flujo contrario fue de %s millones.",
            .of_es(tot, 0)) else "",
        if (anios %in% c("2008", "2009", "2020"))
            " Ojo: año de crisis o covid, base atípica." else "",
        " En euros corrientes, sin deflactar.")
    nota <- sprintf(paste0("Porque Eurostat (%s) da %s millones de euros de ",
        "%s de %s %s en %s; la frase dice %s.%s"),
        if (rep == "ES") "ext_lt_intratrd" else "ext_st_eu27_2020sitc",
        .of_es(ref, 0),
        if (flujo == "EXP") "exportaciones" else "importaciones",
        quien, qpar, anios, .of_es(cif, 0), rel)
    if (ok) return(list(estado = "coincide", motivo = "", nota = nota))
    if (!mas && abs(r - 1) > 0.10)
        return(list(estado = "no_coincide", motivo = "", nota = nota))
    sin("diferencia intermedia con la serie")
}

#' Comercio exterior con Eurostat (regla:comercio-exterior-v1)
#' @export
contraste_comercio <- function(con, autor = .CX, escribir = TRUE,
    fichas = NULL) {
    S <- .cx_series(con)
    if (escribir) .of_reiniciar(con, autor)
    a <- .of_candidatas(con)
    a <- a[grepl("export|import|vend[ií]", tolower(a$literal)) &
        grepl("millones|m\\.?€", tolower(.norm_miles(a$literal)),
            perl = TRUE), ]
    r <- lapply(seq_len(nrow(a)), function(k)
        .cx_juzgar(a$literal[k], a$emision[k], S,
            .ficha_de(fichas, a$id[k])))
    a$estado <- vapply(r, function(z) z$estado, "")
    a$motivo <- vapply(r, function(z) z$motivo, "")
    a$nota <- vapply(r, function(z) z$nota, "")
    if (escribir) {
        doc <- S$docs[1]
        for (k in which(!is.na(a$estado)))
            afirmacion_contrastar(con, a$id[k], a$estado[k], doc, a$nota[k],
                autor = autor)
        no <- a[is.na(a$estado) & nzchar(a$motivo), ]
        if (nrow(no)) contraste_descarte_escribir(con, autor, no$id, no$motivo)
    }
    invisible(a)
}
