# =============================================================================
# Ratios de enseñanza pública / concertada / privada por etapa, grupo y
# legislatura
# (VERDAD; asistente:claude, sin verificar). Lo lee RATIOS
# (web/ratios.qmd).
# =============================================================================
#
# Qué mide: de los diputados de cada legislatura, la parte que estudió en centro
# público,
# concertado o privado, por etapa (escolar = primaria, secundaria, bachillerato
# o colegio sin
# etapa; universidad; posgrado). Cada celda dice sobre cuántos se calcula
# (`cob`) y
# cuántos hay (`n`): quien no tiene dato no cuenta como «privada» ni como
# «pública».
# Clase de la persona en una etapa, según los centros con titularidad conocida:
#   publica     todos públicos
#   concertada  alguno concertado y ninguno privado
#   privada     alguno privado (incluye privada religiosa)
#   mixta       públicos y privados/concertados a la vez (no se reparte)
# Intervalo: Wilson al 95 % sobre la proporción de públicos entre quienes tienen
# dato.
# Límites que se publican: (1) los centros escolares casi nunca constan en las
# biografías
# oficiales, así que `cob` escolar es muy baja y sesgada hacia quien tiene ficha
# en Wikidata;
# (2) el concierto solo se conoce si el texto lo dice o el centro está en el
# catálogo
# autonómico, así que «privada» incluye concertados no identificados; (3) la
# titularidad es la
# actual o la del registro, no la de la época (los conciertos son de 1985 en
# adelante).

.er_wilson <- function(k, n, z = 1.96) {
    if (n == 0) return(c(NA_real_, NA_real_))
    p <- k / n
    d <- 1 + z^2 / n
    c((p + z^2 / (2 * n) - z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / d,
        (p + z^2 / (2 * n) + z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / d)
}

.er_clase <- function(t) {
    t <- t[t != "no_consta"]
    if (!length(t)) return(NA_character_)
    pub <- t == "publica"
    con <- t == "concertada"
    pri <- t %in% c("privada", "privada_religiosa")
    if (all(pub)) "publica" else if (!any(pub) &&
            !any(pri)) "concertada" else if (!any(pub)) "privada" else "mixta"
}

#' Ratios de enseñanza pública, concertada y privada por etapa, grupo y
#' legislatura
#'
#' @param con conexión a la base (basta lectura).
#' @param dir carpeta de salida (`ratios_ensenanza.json`); NULL para no
#' escribir.
#' @return lista con filas, cobertura y notas (también escrita como JSON).
#' @export
estudios_ratios <- function(con, dir = "web/datos",
        familias = "modelo/metapolitica/familias.csv") {
    fam <- utils::read.csv(familias, colClasses = "character",
        encoding = "UTF-8")
    fam <- fam[order(as.integer(fam$orden)), ]
    cal <- legislaturas_calendario(con)
    mb <- DBI::dbGetQuery(con,
        "SELECT v.ente_a AS ente_id, v.detalle, v.desde, e.nombre AS formacion
            FROM ente_vinculo v
            JOIN ente e ON e.id = v.ente_b
            WHERE v.tipo = 'electo_por'")
    mb$leg <- sub("^Leg\\. ([^ ]+).*$", "\\1", mb$detalle)
    mb <- mb[mb$leg %in% cal$leg, ]
    dl <- DBI::dbGetQuery(con,
        paste0("SELECT ente_a AS ente_id, detalle FROM ente_vinculo WHERE ",
            "tipo = 'diputado'"))
    dl$leg <- sub("^Leg\\. ([^ ]+).*$", "\\1", dl$detalle)
    mb <- mb[paste(mb$ente_id, mb$leg) %in% paste(dl$ente_id, dl$leg), ]
    mb <- mb[order(mb$desde), ]
    mb <- mb[!duplicated(mb[, c("ente_id", "leg")]), ]
    mb$familia <- .familia_cortes(.familia_de(mb$formacion, fam), mb$ente_id,
        mb$leg, con)

    est <- DBI::dbGetQuery(con,
        paste0("SELECT ente_id, etapa, titularidad, capa, creado_por FROM ",
            "persona_estudio"))
    est$grupo_etapa <- c(primaria = "escolar", secundaria = "escolar",
        bachillerato = "escolar", escolar = "escolar",
        universidad = "universidad", posgrado = "posgrado")[est$etapa]
    est <- est[!is.na(est$grupo_etapa), ]
    tr <- DBI::dbGetQuery(con,
        "SELECT DISTINCT ente_id
            FROM trayectoria
            WHERE ambito = 'formacion' AND (texto_literal LIKE '%icenciad%' OR
                texto_literal LIKE '%iplomad%' OR texto_literal LIKE '%raduad%'
                OR texto_literal LIKE '%ngenier%' OR texto_literal LIKE
                '%rquitect%' OR texto_literal LIKE '%octor%' OR texto_literal
                LIKE '%áster%' OR texto_literal LIKE '%aster%')")
    con_titulo <- unique(tr$ente_id)

    pe <- split(est, est$ente_id)
    cl <- function(e, g) {
        d <- pe[[e]]
        if (is.null(d)) return(c("0", NA))
        d <- d[d$grupo_etapa == g, ]
        if (!nrow(d)) return(c("0", NA))
        c("1", .er_clase(d$titularidad))
    }
    gr <- c("escolar", "universidad", "posgrado")
    base <- do.call(rbind, lapply(gr, function(g) {
        r <- t(vapply(mb$ente_id, function(e) cl(e, g), c("", "")))
        data.frame(mb[c("ente_id", "leg", "familia")], etapa = g,
            centro = r[, 1] == "1", clase = r[, 2],
            titulo = mb$ente_id %in% con_titulo, stringsAsFactors = FALSE)
    }))
    celda <- function(d, leg, familia, etapa) {
        n <- nrow(d)
        cob <- sum(!is.na(d$clase))
        k <- function(x) sum(d$clase %in% x, na.rm = TRUE)
        ic <- .er_wilson(k("publica"), cob)
        list(leg = leg, familia = familia, etapa = etapa, n = n,
            con_centro = sum(d$centro), cob = cob,
            publica = k("publica"), concertada = k("concertada"),
            privada = k("privada"), mixta = k("mixta"),
            centro_sin_titularidad = sum(d$centro & is.na(d$clase)),
            con_titulo_declarado = sum(d$titulo),
            p_publica = if (cob > 0) round(k("publica") / cob, 4) else NULL,
            ic95 = if (cob > 0) round(ic, 4) else NULL)
    }
    filas <- list()
    for (leg in c(cal$leg, "Todas")) for (g in gr) {
        b <- base[base$etapa == g & (leg == "Todas" | base$leg == leg), ]
        if (leg == "Todas") b <- b[!duplicated(b$ente_id), ]
        filas[[length(filas) + 1]] <- celda(b, leg, "Cámara", g)
        for (f in unique(b$familia)) filas[[length(filas) +
            1]] <- celda(b[b$familia == f, ], leg, f, g)
    }
    tot <- base[!duplicated(paste(base$ente_id, base$etapa)), ]
    glob <- lapply(gr, function(g) { d <- tot[tot$etapa == g, ]
        list(etapa = g, diputados = nrow(d), con_centro = sum(d$centro),
            con_titularidad = sum(!is.na(d$clase)),
            publica = sum(d$clase %in% "publica"),
            concertada = sum(d$clase %in% "concertada"),
            privada = sum(d$clase %in% "privada"),
            mixta = sum(d$clase %in% "mixta")) })
    fuentes <- as.list(table(est$creado_por))
    out <- list(generado = format(Sys.time(), "%Y-%m-%dT%H:%M:%S"),
        autoria = "asistente:claude (regla:estudios-ratios-v1), sin verificar",
        legislaturas = cal$leg, familias = c("Cámara", fam$familia, "Otros"),
        global = glob, fuentes_filas = fuentes, filas = filas,
        notas = list(
            clase = paste0("Clase por persona y etapa: pública (todos los ",
                "centros públicos), concertada (alguno concertado y ninguno ",
                "privado), privada (alguno privado o privado religioso), ",
                "mixta (públicos y privados). Quien no tiene centro con ",
                "titularidad conocida no entra en el cálculo (no es «sin ",
                "estudios»)."),
            limites = paste0("Las biografías oficiales casi nunca nombran el ",
                "colegio: la cobertura escolar es muy baja y sesgada hacia ",
                "quien tiene ficha en Wikidata. El concierto solo se conoce ",
                "si el texto lo dice o el centro está en el catálogo ",
                "autonómico: «privada» incluye concertados no identificados. ",
                "La titularidad es la del registro o la de Wikidata, no ",
                "necesariamente la de la época."),
            intervalo = paste0("Wilson al 95 % sobre la proporción de ",
                "públicos entre quienes tienen dato; con menos de 10 personas ",
                "con dato no debe leerse como tendencia.")))
    if (!is.null(dir)) {
        if (!requireNamespace("jsonlite",
            quietly = TRUE)) stop("falta jsonlite")
        ruta <- file.path(dir, "ratios_ensenanza.json")
        tmp <- paste0(ruta, ".tmp")
        writeLines(jsonlite::toJSON(out, auto_unbox = TRUE, na = "null",
            digits = 4, pretty = FALSE), tmp, useBytes = TRUE)
        file.rename(tmp, ruta)
    }
    invisible(out)
}
