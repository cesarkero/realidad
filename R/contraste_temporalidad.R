# =============================================================================
# contraste_temporalidad.R — tasa de temporalidad (regla:epa-temporalidad-v1)
#
# Fuente: INE, Encuesta de Población Activa, medias anuales de asalariados por
# tipo de contrato. Tablas 65977 (total, por sexo), 65979 (sector privado) y
# 65980 (sector público), por la API Tempus del INE (servicios.ine.es, sin
# robots.txt restrictivo; User-Agent del proyecto, pausa de 3 s, sha256 en el
# acervo). Reutilización libre del INE con cita. Tasa = asalariados temporales
# entre asalariados, total nacional, ambos sexos.
# No cubre: sectores económicos (sanidad, industria…), comunidades, edades ni
# trimestres (la serie archivada es anual).
#
# Compara: «la temporalidad es del 15,3 % en 2025» frente a la tasa del año
# que nombra la frase (o el último año publicado si dice «hoy», «ahora»):
# ±0,15 puntos con decimales, ±0,6 enteros, ±1,5 con «casi/alrededor»;
# no coincide si difiere más de 2 puntos. Relativo y tendencia
# (regla:relativo-v1): la tasa del otro sector, la de 2019 y la del año
# anterior; 2008 y 2020 se marcan. Modo seco: `escribir = FALSE`.
# =============================================================================

.TP <- "regla:epa-temporalidad-v1"

.tp_series <- function(con) {
    out <- list()
    docs <- character()
    for (t in c(65977, 65979, 65980, 65194, 65195, 65196)) {
        u <- sprintf(paste0("https://servicios.ine.es/wstempus/js/ES/",
            "DATOS_TABLA/%s?nult=40&tip=AM"), t)
        d <- .of_doc(con, "INE", u, sprintf(paste0("EPA, asalariados por ",
            "tipo de contrato (tabla %s, API Tempus)"), t),
            "Encuesta de Población Activa", "json",
            paste0("https://www.ine.es/jaxiT3/Tabla.htm?t=", t))
        docs[as.character(t)] <- d
        j <- jsonlite::fromJSON(.of_ruta(con, d), simplifyVector = FALSE)
        for (s in j) out[[s$COD]] <- stats::setNames(
            vapply(s$Data, function(z) if (is.null(z$Valor)) NA_real_ else
                as.numeric(z$Valor), 0),
            vapply(s$Data, function(z) paste0(z$Anyo,
                if (z$T3_Periodo == "A") "" else z$T3_Periodo), ""))
    }
    tasa <- function(tem, tot) {
        k <- intersect(names(out[[tem]]), names(out[[tot]]))
        stats::setNames(100 * out[[tem]][k] / out[[tot]][k], k)
    }
    # trimestrales: nombre «2026T3»
    trim <- function(tem, tot) {
        f <- function(cod) {
            x <- out[[cod]]
            stats::setNames(x, names(x))
        }
        k <- intersect(names(f(tem)), names(f(tot)))
        stats::setNames(100 * f(tem)[k] / f(tot)[k], k)
    }
    list(total = tasa("EPA641594", "EPA641586"),
        privado = tasa("EPA642191", "EPA642187"),
        publico = tasa("EPA642430", "EPA642426"),
        q_total = trim("EPA416255", "EPA416247"),
        q_privado = trim("EPA416339", "EPA416331"),
        q_publico = trim("EPA416423", "EPA416415"), docs = docs)
}

# último trimestre publicado a la fecha de emisión (la EPA sale a final de
# mes: T1 hacia el 28-4, T2 el 25-7, T3 el 27-10, T4 el 28-1)
.tp_ultimo_trim <- function(emision) {
    y <- as.integer(substr(emision, 1, 4))
    md <- substr(emision, 6, 10)
    if (md >= "10-28") sprintf("%dT3", y)
    else if (md >= "07-26") sprintf("%dT2", y)
    else if (md >= "04-29") sprintf("%dT1", y)
    else if (md >= "01-29") sprintf("%dT4", y - 1L)
    else sprintf("%dT3", y - 1L)
}

.tp_juzgar <- function(x, emision, S, ficha = NULL) {
    xl <- tolower(.norm_miles(x))
    sin <- function(m) list(estado = NA_character_, motivo = m, nota = "")
    if (!is.null(ficha)) {  # indicador, cifra, unidad y periodo: de la ficha
        if (!ficha$ok) return(sin(ficha$motivo))
        if (!grepl("^temporalidad", ficha$indicador))
            return(sin("la ficha no es de temporalidad"))
        if (ficha$unidad != "porcentaje")
            return(sin("unidad incompatible (no es un porcentaje)"))
        if (ficha$ambito != "espana") return(sin("ámbito distinto de España"))
    } else if (!grepl("temporalidad|temporales", xl))
        return(sin("no habla de temporalidad"))
    if (grepl(paste0("prev[ée]|vamos a|objetivo|reducir|bajar|meta|",
        "propone|propuesta"), xl, perl = TRUE))
        return(sin("previsión, objetivo o propuesta"))
    if (grepl(paste0("sanidad|sanitari|educaci[óo]n|ense[ñn]anza|industria|",
        "construcci[óo]n|hosteler|turis|agricultur|servicios|comunidad|catalu|",
        "andaluc|madrid|galicia|valencia|canarias|pa[íi]s vasco|ayuntamiento|",
        "universidad|j[óo]venes|mujeres|menores de|mayores de|extranjer|",
        "inmigrant|europ|ocde|francia|alemania|portugal|administraci[óo]n ",
        "general|estatal|funcionari|interin|plazas|estabilizaci"), xl,
        perl = TRUE))
        return(sin("sector, territorio o colectivo sin serie archivada"))
    if (grepl(paste0("cuando|como |frente|respecto|por debajo|por encima|",
        "doble|triplic|puntos|media|mitad|d[ée]cimas|baj[óo]|sub[ií]o|",
        "joven|hablan|dicen|desde |hist[óo]ric|mayor|menor|r[ée]cord"),
        xl, perl = TRUE))
        return(sin("comparación con otra cosa"))
    pc <- if (is.null(ficha)) regmatches(xl, gregexpr(paste0("\\d+(?:,\\d+)?",
        "\\s*(?:%|por ciento)"), xl, perl = TRUE))[[1]] else ficha$literal
    if (length(pc) != 1) return(sin("no hay un solo porcentaje"))
    if (is.null(ficha)) {
        pos_t <- gregexpr("temporalidad|temporales", xl)[[1]]
        pos_p <- regexpr(pc, xl, fixed = TRUE)[1]
        if (!any(abs(pos_t - pos_p) <= 60))
            return(sin("el porcentaje no está pegado a «temporalidad»"))
    }
    v <- if (is.null(ficha)) .smi4_num(sub("\\s*(%|por ciento)", "", pc)) else
        ficha$valor
    nd <- if (grepl(",", pc)) nchar(sub(".*,(\\d+)\\D*$", "\\1", pc)) else 0L
    if (is.na(emision) || nchar(emision) < 10)
        return(sin("sin fecha de emisión"))
    anios <- if (is.null(ficha)) unique(regmatches(xl, gregexpr(
        "\\b20[0-2]\\d\\b", xl))[[1]]) else if (!is.na(ficha$anio))
        as.character(ficha$anio) else character()
    if (!is.null(ficha) && !is.na(ficha$mes))
        return(sin("periodo mensual: la EPA es anual o trimestral"))
    ordn <- c(primer = 1, segundo = 2, tercer = 3, cuarto = 4)
    m <- regmatches(xl, regexec(paste0("(primer|segundo|tercer|cuarto)\\w*",
        "\\s+trimestre"), xl))[[1]]
    if (!is.null(ficha) && !is.na(ficha$trim)) {
        per <- ficha$trim
        tipo <- "q"
    } else if (length(m) && length(anios) == 1) {
        per <- sprintf("%sT%d", anios, ordn[[m[2]]])
        tipo <- "q"
    } else if (length(m)) {
        return(sin("trimestre sin un único año"))
    } else if (length(anios) == 1) {
        per <- anios
        tipo <- "a"
    } else if (!length(anios) && grepl(paste0("\\b(hoy|actualmente|ahora|",
        "actual|en estos momentos|en la actualidad|ahora mismo)\\b"), xl,
        perl = TRUE)) {
        per <- .tp_ultimo_trim(emision)
        tipo <- "q"
    } else return(sin("sin un único año ni «hoy»"))
    pre <- if (tipo == "q") "q_" else ""
    if (!per %in% names(S[[paste0(pre, "total")]]))
        return(sin("el periodo no está en la serie"))
    clave <- if (grepl("sector p[úu]blico|empleo p[úu]blico|administraciones",
        xl)) "publico" else if (grepl("sector privado|empresa privada|privad",
        xl)) "privado" else "total"
    dicho <- clave != "total" || grepl("asalariad|trabajadores|ocupados", xl)
    ref <- S[[paste0(pre, clave)]][per]
    aprox <- grepl("casi|alrededor|cerca de|en torno|aproximadamente|unos",
        xl)
    tol <- if (aprox) 1.5 else if (nd >= 2) 0.06 else if (nd == 1) 0.15 else 0.6
    nombre <- c(total = "de los asalariados", publico = "del sector público",
        privado = "del sector privado")[[clave]]
    otros <- vapply(c("total", "publico", "privado"),
        function(k) S[[paste0(pre, k)]][per], 0)
    ant_p <- if (tipo == "a") as.character(as.integer(per) - 1L) else
        sub("^(\\d{4})", as.character(as.integer(substr(per, 1, 4)) - 1L), per)
    ant <- S[[paste0(pre, clave)]][ant_p]
    a19 <- S[[paste0(pre, clave)]][if (tipo == "a") "2019" else
        sub("^\\d{4}", "2019", per)]
    rel <- paste0(
        if (!is.na(ant)) sprintf(" Un año antes (%s): %s %%.", ant_p,
            .of_es(ant)) else "",
        if (!is.na(a19) && !grepl("^2019", per)) sprintf(" En 2019: %s %%.",
            .of_es(a19)) else "",
        sprintf(" Total %s %%, público %s %%, privado %s %%.",
            .of_es(otros[["total"]]), .of_es(otros[["publico"]]),
            .of_es(otros[["privado"]])),
        if (substr(per, 1, 4) %in% c("2008", "2009", "2020"))
            " Ojo: año de crisis o covid, base atípica." else "")
    nota <- sprintf(paste0("Porque la EPA del INE (tablas 65194-65196 ",
        "trimestrales y 65977-65980 anuales) da una tasa de temporalidad %s ",
        "del %s %% en %s; la frase dice %s.%s"), nombre, .of_es(ref), per,
        .of_es(v), rel)
    if (!dicho) {
        # sin decir el sector: «coincide» solo con la tasa de todos los
        # asalariados; si cuadra con otro sector, no se juzga
        if (abs(v - otros[["total"]]) <= tol)
            return(list(estado = "coincide", motivo = "", nota = nota))
        if (any(abs(v - otros) <= tol))
            return(sin("no dice el sector y cuadra con otro"))
        if (all(abs(v - otros) > 2))
            return(list(estado = "no_coincide", motivo = "", nota = nota))
        return(sin("diferencia intermedia con la serie"))
    }
    if (abs(v - ref) <= tol)
        return(list(estado = "coincide", motivo = "", nota = nota))
    if (abs(v - ref) > 2)
        return(list(estado = "no_coincide", motivo = "", nota = nota))
    sin("diferencia intermedia con la serie")
}

#' Tasa de temporalidad con la EPA (regla:epa-temporalidad-v1)
#' @export
contraste_temporalidad <- function(con, autor = .TP, escribir = TRUE,
    fichas = NULL) {
    S <- .tp_series(con)
    if (escribir) .of_reiniciar(con, autor)
    a <- .of_candidatas(con)
    a <- a[grepl("temporal", tolower(a$literal)) &
        !grepl("temporada", tolower(a$literal)), ]
    r <- lapply(seq_len(nrow(a)), function(k)
        .tp_juzgar(a$literal[k], a$emision[k], S,
            .ficha_de(fichas, a$id[k])))
    a$estado <- vapply(r, function(z) z$estado, "")
    a$motivo <- vapply(r, function(z) z$motivo, "")
    a$nota <- vapply(r, function(z) z$nota, "")
    if (escribir) {
        for (k in which(!is.na(a$estado)))
            afirmacion_contrastar(con, a$id[k], a$estado[k], S$docs[[1]],
                a$nota[k], autor = autor)
        no <- a[is.na(a$estado) & nzchar(a$motivo), ]
        if (nrow(no)) contraste_descarte_escribir(con, autor, no$id, no$motivo)
    }
    invisible(a)
}
