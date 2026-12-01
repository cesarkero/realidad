# =============================================================================
# infoelectoral_muni.R  —  Electos de Infoelectoral 1977-2024 y su enlace con
# los candidatos de las listas
#
# Tipos (carpeta de fuentes/INFOELECTORAL/, fichero «tipo de elección»):
#   municipales (04), congreso (02), senado (03), cabildos (06) y
#   parlamento_europeo (07). Cada zip va descomprimido en <carpeta>/<año>/
#   (municipales) o <carpeta>/<AAAAMM>/ (los demás). Formatos MUNI y TOTA:
#   el 04 es el fichero de candidatos con nombre y el último carácter de la
#   línea dice si salió elegido.
#
#   muni_electos_leer(anio)  municipales (03, 04, 05, 11 y 12 de FICHEROS.doc)
#   info_electos_leer(fila)  congreso, senado, cabildos y parlamento europeo
#   muni_electos_enlazar()   cruza todo con web/datos/candidatos.json y escribe
#                            fuentes/FUENTES/electos/hallazgos_infoelectoral.csv
#   muni_electos_cargar()    vuelca 'regla' y 'posible' en persona_fuente
#                            (creado_por regla:infoelectoral-muni-v2);
#                            fuentes_candidatos() publica solo los 'regla'.
#
# Qué trae cada fichero (medido; notas/plan_listas.md): municipales, 04 vacío en
# 1979-1983 y ~70 municipios en 1987-1999; cabildos, 04 vacío en 1979 y 1999;
# congreso 1977 y 1979, solo los 350 electos (no las listas completas).
# Lo que no trae nombres no se inventa. No se leen DNI ni fecha de nacimiento.
#
# Regla (regla:infoelectoral-muni-v2; la v1 solo cruzaba candidatos de 2026):
# nombre completo idéntico (sin tildes ni
# mayúsculas) a un candidato de 2026. Desde 2023: con 3 o más palabras basta
# misma provincia o misma familia (con 2 palabras, las dos). Antes de 2023 pesan
# más: provincia y familia, o provincia sin familia conocida en el partido de
# entonces; lo demás es «posible». Nombre frecuente: solo con las dos cosas.
# Parlamento Europeo no tiene provincia: familia y 3 o más palabras, y un
# nombre frecuente es «posible». Si el nombre sale en varios sitios, solo vale
# el que coincide en provincia y familia; si no queda uno solo, «ambiguo».
# Solo nombre, cargo, territorio y partido (datos públicos, LOREG).
# v2: el cruce también incluye todas las fichas `ent_` de HACEN (provincias y
# grupos de sus vínculos de diputado y senador) y descarta un mandato anterior
# a los 18 años; a más de 12 años de sus otros cargos es «posible».
# Sin red; la base solo se toca en muni_electos_cargar(). Alcaldías: no vienen.
# =============================================================================

.MUNI_BASE <- "fuentes/INFOELECTORAL/municipales"
.INFO_BASE <- "fuentes/INFOELECTORAL"
.INFO_URL <- "https://infoelectoral.interior.gob.es/estaticos/docxl/apliextr/"
.MUNI_URL <- .INFO_URL

# convocatorias: tipo, AAAAMM del zip, fecha de las elecciones y fin del
# mandato (la siguiente convocatoria; vacío si sigue)
.info_conv <- function() {
    f <- function(tipo, carpeta, cod, sufijo, voto, legis = NULL) {
        n <- length(voto)
        anio <- as.integer(substr(voto, 1, 4))
        fin <- c(voto[-1], "")
        if (is.null(legis)) {
            sig <- ifelse(fin == "", "", substr(fin, 1, 4))
            legis <- ifelse(sig == "", paste0(anio, "-"),
                paste0(anio, "-", sig))
            mism <- sig == as.character(anio)
            legis[mism] <- paste0("abr.-nov. ", anio[mism])
        }
        data.frame(
            tipo = tipo, carpeta = carpeta, anio = anio,
            zip = paste0(cod, substr(voto, 1, 4), substr(voto, 6, 7), "_",
                sufijo, ".zip"),
            dir = substr(gsub("-", "", voto), 1, 6),
            voto = voto, fin = fin, legis = legis, stringsAsFactors = FALSE
        )
    }
    muni_voto <- c(
        "1979-04-03", "1983-05-08", "1987-06-10", "1991-05-26", "1995-05-28",
        "1999-06-13", "2003-05-25", "2007-05-27", "2011-05-22", "2015-05-24",
        "2019-05-26", "2023-05-28"
    )
    m <- f("municipales", "municipales", "04", "MUNI", muni_voto)
    m$legis <- paste0(m$anio, "-", m$anio + 4)
    m$fin <- c(muni_voto[-1], "")
    m$dir <- as.character(m$anio)
    m$zip[m$anio == 2011] <- "04201105_MESA.zip"
    cab_voto <- muni_voto[muni_voto != "1983-05-08"]
    cab <- f("cabildos", "cabildos", "06", "MUNI", cab_voto)
    cab$legis <- paste0(cab$anio, "-", cab$anio + 4)
    cab$fin <- c(cab_voto[-1], "")
    cab$fin[1] <- "1983-05-08"
    cab$zip[cab$anio == 1979] <- "06197904_TOTA.zip"
    sen_voto <- c(
        "1977-06-15", "1979-03-01", "1982-10-28", "1986-06-22", "1989-10-29",
        "1993-06-06", "1996-03-03", "2000-03-12", "2004-03-14", "2008-03-09",
        "2011-11-20", "2015-12-20", "2016-06-26", "2019-04-28", "2019-11-10",
        "2023-07-23"
    )
    sen <- f("senado", "senado", "03", "MUNI", sen_voto)
    sen$zip[sen$anio <= 1982] <- sub("MUNI", "TOTA", sen$zip[sen$anio <= 1982])
    con <- f(
        "congreso", "congreso", "02", "MUNI", c("1977-06-15", "1979-03-01")
    )
    con$legis <- c("1977-1979", "1979-1982")
    con$fin <- c("1979-03-01", "1982-10-28")
    pe <- f(
        "parlamento_europeo", "parlamento_europeo", "07", "MUNI",
        c("1987-06-10", "1989-06-15", "1994-06-12", "1999-06-13",
            "2004-06-13", "2009-06-07", "2014-05-25", "2019-05-26",
            "2024-06-09")
    )
    rbind(m, con, sen, cab, pe)
}
.INFO_CONV <- .info_conv()
# compatibilidad con la versión de municipales
.MUNI_ANIOS <- .INFO_CONV[.INFO_CONV$tipo == "municipales", ]

.MUNI_PROV <- c(
    "Álava", "Albacete", "Alicante", "Almería", "Ávila", "Badajoz",
    "Illes Balears", "Barcelona", "Burgos", "Cáceres", "Cádiz", "Castellón",
    "Ciudad Real", "Córdoba", "A Coruña", "Cuenca", "Girona", "Granada",
    "Guadalajara", "Gipuzkoa", "Huelva", "Huesca", "Jaén", "León", "Lleida",
    "La Rioja", "Lugo", "Madrid", "Málaga", "Murcia", "Navarra", "Ourense",
    "Asturias", "Palencia", "Las Palmas", "Pontevedra", "Salamanca",
    "Santa Cruz de Tenerife", "Cantabria", "Segovia", "Sevilla", "Soria",
    "Tarragona", "Teruel", "Toledo", "Valencia", "Valladolid", "Bizkaia",
    "Zamora", "Zaragoza", "Ceuta", "Melilla"
)

# familia de la lista (nombres de familias.json) a partir de siglas y nombre;
# incluye las predecesoras de modelo/metapolitica/familias.csv (AP, CP, CD)
.muni_familia <- function(txt) {
    t <- .fp_norm(txt)
    reg <- c(
        "Podemos" = "podemos",
        "Vox" = "(^| )vox( |$)",
        "PP" = paste0(
            "^pp( |$)|partido popular|alianza popular|coalicion popular|",
            "^(ap|cp|cd)( |$)"
        ),
        "PSOE" = "psoe|(^| )(psc|pse ee|psdeg|psn|pspv)( |$)",
        "Espacio Podemos-Sumar" = "sumar|mas madrid|compromis|comuns",
        "PCE e IU" = paste0(
            "(^| )iu( |$)|izquierda unida|(^| )(pce|psuc|ic|icv|eupv)( |$)"
        ),
        "ERC" = "(^| )erc( |$)|esquerra republicana",
        "CiU y Junts" = "junts|(^| )ciu( |$)",
        "PNV" = "(^| )(eaj|pnv)( |$)",
        "Coalición Canaria" = "coalicion canaria|(^| )cc( |$)",
        "Izquierda abertzale" = "bildu|herri batasuna",
        "UCD y CDS" = "(^| )(ucd|cds)( |$)|union de centro democratico"
    )
    for (f in names(reg)) if (grepl(reg[[f]], t)) return(f)
    NA_character_
}

.muni_campos <- function(x, ini, fin) trimws(substr(x, ini, fin))

# nombre completo: nombre + apellidos (en los años con un solo campo, todo va
# en el primero); se quita el sufijo «(IND)» de algunos años
.muni_nombre <- function(l, ini = 26) {
    n <- paste(
        .muni_campos(l, ini, ini + 24), .muni_campos(l, ini + 25, ini + 49),
        .muni_campos(l, ini + 50, ini + 74)
    )
    n <- gsub("\\s*\\([A-Za-z.]{1,8}\\)", "", n)
    gsub("\\s+", " ", trimws(n))
}

# último carácter no blanco de la línea: elegido (S/N); su columna cambia
# entre años (120, 122 o 123)
.muni_elegido <- function(l) {
    t <- sub("\\s+$", "", l)
    substr(t, nchar(t), nchar(t))
}

#' Concejales electos con nombre de las municipales de un año (Infoelectoral)
#' @param anio año de las elecciones (1979-2023).
muni_electos_leer <- function(anio = 2023, base = .MUNI_BASE) {
    dir <- file.path(base, anio)
    ruta <- function(n) Sys.glob(file.path(dir, paste0(n, "04*.DAT")))[1]
    leer <- function(n) {
        con <- file(ruta(n), encoding = "latin1")
        on.exit(close(con))
        readLines(con, warn = FALSE)
    }
    l3 <- leer("03")
    cands <- data.frame(
        cod = substr(l3, 9, 14),
        siglas = .muni_campos(l3, 15, 64),
        denom = .muni_campos(l3, 65, 214)
    )
    cands$familia <- vapply(
        paste(cands$siglas, cands$denom), .muni_familia, ""
    )
    l5 <- leer("05")
    l5 <- l5[substr(l5, 17, 18) == "99"]
    l11 <- leer("11")
    muni <- rbind(
        data.frame(
            prov = substr(l5, 12, 13), mun = substr(l5, 14, 16),
            nombre = .muni_campos(l5, 19, 118)
        ),
        data.frame(
            prov = substr(l11, 12, 13), mun = substr(l11, 14, 16),
            nombre = .muni_campos(l11, 17, 116)
        )
    )
    l4 <- leer("04")
    l4 <- l4[.muni_elegido(l4) == "S"]
    l12 <- leer("12")
    l12 <- l12[.muni_elegido(l12) == "S"]
    e <- rbind(
        data.frame(
            prov = substr(l4, 10, 11), mun = substr(l4, 13, 15),
            cod = substr(l4, 16, 21), nombre = .muni_nombre(l4),
            stringsAsFactors = FALSE
        ),
        data.frame(
            prov = substr(l12, 10, 11), mun = substr(l12, 12, 14),
            cod = substr(l12, 15, 20), nombre = .muni_nombre(l12),
            stringsAsFactors = FALSE
        )
    )
    e$anio <- anio
    k <- match(paste(e$prov, e$mun), paste(muni$prov, muni$mun))
    e$municipio <- muni$nombre[k]
    e$provincia <- .MUNI_PROV[as.integer(e$prov)]
    k <- match(e$cod, cands$cod)
    e$siglas <- cands$siglas[k]
    e$familia <- cands$familia[k]
    e$nn <- .fp_norm(e$nombre)
    e$fuente_12 <- rep(c(FALSE, TRUE), c(length(l4), length(l12)))
    e$terr <- e$municipio
    e$cod_terr <- paste0(e$prov, e$mun)
    e
}

#' Electos con nombre de congreso, senado, cabildos o parlamento europeo
#' @param fila una fila de `.INFO_CONV`.
info_electos_leer <- function(fila, base = .INFO_BASE) {
    dir <- file.path(base, fila$carpeta, fila$dir)
    ruta <- function(n) Sys.glob(file.path(dir, paste0(n, "*.DAT")))[1]
    leer <- function(n) {
        con <- file(ruta(n), encoding = "latin1")
        on.exit(close(con))
        readLines(con, warn = FALSE)
    }
    l3 <- leer("03")
    cands <- data.frame(
        cod = substr(l3, 9, 14), siglas = .muni_campos(l3, 15, 64),
        denom = .muni_campos(l3, 65, 214)
    )
    cands$familia <- vapply(
        paste(cands$siglas, cands$denom), .muni_familia, ""
    )
    l4 <- leer("04")
    l4 <- l4[.muni_elegido(l4) == "S"]
    if (!length(l4)) return(NULL) # fichero 04 vacío: sin nombres
    e <- data.frame(
        prov = substr(l4, 10, 11), dist = substr(l4, 12, 12),
        cod = substr(l4, 16, 21), nombre = .muni_nombre(l4),
        stringsAsFactors = FALSE
    )
    e$anio <- fila$anio
    e$provincia <- if (fila$tipo == "parlamento_europeo") {
        NA_character_
    } else {
        .MUNI_PROV[as.integer(e$prov)]
    }
    e$terr <- switch(fila$tipo,
        parlamento_europeo = "España",
        cabildos = {
            l7 <- leer("07")
            isla <- data.frame(
                k = substr(l7, 12, 14), nombre = .muni_campos(l7, 15, 64)
            )
            isla <- isla[substr(isla$k, 3, 3) != "9", ]
            isla$nombre[match(paste0(e$prov, e$dist), isla$k)]
        },
        e$provincia
    )
    e$cod_terr <- paste0(e$prov, e$dist)
    k <- match(e$cod, cands$cod)
    e$siglas <- cands$siglas[k]
    e$familia <- cands$familia[k]
    e$nn <- .fp_norm(e$nombre)
    e
}

# estado de un cruce nombre-electo: "regla", "posible" o NA
.muni_estado <- function(anio, nw, mp, mf, fam_e, fam_c, frecuente) {
    both <- mp & mf
    ok <- if (anio >= 2023) {
        if (nw >= 3) mp | mf else both
    } else if (nw >= 3) {
        both | (mp & (is.na(fam_e) | !length(fam_c)))
    } else {
        both
    }
    flojo <- mp | mf
    est <- ifelse(ok, "regla", ifelse(flojo, "posible", NA_character_))
    est[!is.na(est) & est == "regla" & frecuente & !both] <- "posible"
    est
}


# cargo e institución de una fila de electos según el tipo
.info_cargo <- function(fila, terr, provincia) {
    switch(fila$tipo,
        municipales = list(
            cargo = sprintf("Concejal/a electo/a (%s)", fila$legis),
            institucion = paste("Ayuntamiento de", terr)
        ),
        congreso = list(
            cargo = sprintf("Diputado/a electo/a (%s)", fila$legis),
            institucion = paste("Congreso de los Diputados", provincia,
                sep = " · ")
        ),
        senado = list(
            cargo = sprintf("Senador/a electo/a (%s)", fila$legis),
            institucion = paste("Senado", provincia, sep = " · ")
        ),
        cabildos = list(
            cargo = sprintf(
                "Consejero/a insular electo/a (%s, %s)", terr, fila$legis
            ),
            institucion = paste("Cabildo Insular de", terr)
        ),
        parlamento_europeo = list(
            cargo = sprintf("Eurodiputado/a electo/a (%s)", fila$legis),
            institucion = "Parlamento Europeo"
        )
    )
}

# familia a partir del nombre de un grupo parlamentario (Congreso o Senado)
.muni_familia_grupo <- function(txt) {
    t <- .fp_norm(txt)
    reg <- c(
        "Podemos" = "podemos",
        "Vox" = "(^| )vox( |$)",
        "Espacio Podemos-Sumar" = "sumar",
        "PSOE" = "socialist",
        "PP" = "popular|alianza popular",
        "PCE e IU" = "izquierda unida|comunista|(^| )iu( |$)",
        "ERC" = "republicano|esquerra republicana",
        "CiU y Junts" = "catala|convergencia|junts",
        "PNV" = "vasco|(^| )pnv( |$)",
        "Coalición Canaria" = "coalicion canaria",
        "UCD y CDS" = "centrista|(^| )(ucd|cds)( |$)|centro democratico"
    )
    for (f in names(reg)) if (grepl(reg[[f]], t)) return(f)
    NA_character_
}

# nombre de provincia canónico (de .MUNI_PROV) para un texto libre
.muni_prov_canon <- function(x) {
    nx <- .fp_norm(x)
    tab <- stats::setNames(.MUNI_PROV, .fp_norm(.MUNI_PROV))
    for (p in names(.FP_PROV_ALIAS)) {
        tab[.FP_PROV_ALIAS[[p]]] <- p
    }
    unname(tab[nx])
}

#' Personas a cruzar: candidatos de 2026 y fichas `ent_` de HACEN
#'
#' Cada persona lleva provincias y familias (candidaturas de 2026, y para las
#' fichas: circunscripciones y grupos de sus vínculos de diputado y senador),
#' el año de nacimiento (si hay) y el periodo de sus otros cargos.
.info_universo <- function(web = "web", db = "data/realidad.sqlite") {
    P <- jsonlite::fromJSON(
        file.path(web, "datos", "candidatos.json"), simplifyVector = FALSE
    )$personas
    con <- db_conectar(db)
    on.exit(DBI::dbDisconnect(con))
    q <- function(s) DBI::dbGetQuery(con, s)
    ent <- q(paste(
        "SELECT id, nombre FROM ente WHERE tipo = 'persona' AND",
        "id LIKE 'ent_%'"
    ))
    vin <- q(paste(
        "SELECT v.ente_a AS id, v.tipo, v.desde, v.hasta, v.detalle,",
        "b.nombre AS otro FROM ente_vinculo v JOIN ente b ON b.id = v.ente_b",
        "WHERE v.tipo IN ('diputado', 'senador', 'electo_por',",
        "'miembro_grupo', 'cargo')"
    ))
    nac <- q("SELECT ente_id AS id, MIN(fecha) AS fecha FROM persona_nacimiento
        GROUP BY ente_id")
    hoy <- format(Sys.Date())
    # provincia de cada vínculo: «Leg. X · Provincia» o «Electo: Provincia»
    vin$prov <- NA_character_
    es_prov <- vin$tipo %in% c("diputado", "electo_por", "senador")
    txt <- sub("^.*(·|:) ", "", vin$detalle)
    vin$prov[es_prov] <- .muni_prov_canon(txt[es_prov])
    vin$fam <- NA_character_
    g <- vin$tipo == "miembro_grupo"
    vin$fam[g] <- vapply(vin$otro[g], .muni_familia_grupo, "")
    cargos <- vin[vin$tipo %in% c("diputado", "senador", "cargo") &
        !is.na(vin$desde), ]
    cargos$hasta[is.na(cargos$hasta)] <- hoy
    ref <- unique(c(
        ent$id, vapply(P, function(p) p$verdad_id %||% p$id, "")
    ))
    uni <- data.frame(ref = ref, stringsAsFactors = FALSE)
    nom <- c(
        stats::setNames(ent$nombre, ent$id),
        stats::setNames(
            vapply(P, function(p) p$nombre, ""),
            vapply(P, function(p) p$verdad_id %||% p$id, "")
        )
    )
    uni$nombre <- nom[uni$ref]
    uni$cand <- uni$ref %in% vapply(P, function(p) p$verdad_id %||% p$id, "")
    pc <- lapply(P, function(p) {
        c26 <- Filter(function(c) identical(c$eleccion, "2026"),
            p$candidaturas)
        list(
            provs = vapply(c26, function(c) c$provincia, ""),
            fams = stats::na.omit(
                vapply(c26, function(c) c$familia %||% NA_character_, "")
            )
        )
    })
    names(pc) <- vapply(P, function(p) p$verdad_id %||% p$id, "")
    pv <- split(vin$prov[!is.na(vin$prov)], vin$id[!is.na(vin$prov)])
    fv <- split(vin$fam[!is.na(vin$fam)], vin$id[!is.na(vin$fam)])
    cg <- split(cargos[, c("desde", "hasta")], cargos$id)
    uni$provs <- lapply(uni$ref, function(r) {
        unique(c(pc[[r]]$provs, pv[[r]]))
    })
    uni$fams <- lapply(uni$ref, function(r) unique(c(pc[[r]]$fams, fv[[r]])))
    uni$nac <- as.integer(substr(nac$fecha[match(uni$ref, nac$id)], 1, 4))
    uni$smin <- vapply(uni$ref, function(r) {
        x <- cg[[r]]
        y <- if (!is.null(pc[[r]])) "2026" else character()
        v <- c(substr(x$desde, 1, 4), y)
        if (length(v)) as.integer(min(v)) else NA_integer_
    }, 0L)
    uni$smax <- vapply(uni$ref, function(r) {
        x <- cg[[r]]
        y <- if (!is.null(pc[[r]])) "2026" else character()
        v <- c(substr(x$hasta, 1, 4), y)
        if (length(v)) as.integer(max(v)) else NA_integer_
    }, 0L)
    uni
}

# ¿es plausible el mandato (año de inicio, año de fin) de esa persona?
# FALSE: antes de los 18 años; "lejos": a más de 12 años de sus otros cargos
.info_plausible <- function(nac, smin, smax, ini, fin, margen = 12L) {
    if (!is.na(nac) && ini - nac < 18L) return("menor")
    if (is.na(smin) || is.na(smax)) return("ok")
    hueco <- max(0L, smin - fin, ini - smax)
    if (hueco > margen) "lejos" else "ok"
}

#' Cruza los electos de todos los tipos y años con candidatos y fichas
#'
#' Universo: candidatos de 2026 y fichas `ent_` de HACEN
#' (regla:infoelectoral-muni-v2: añade las fichas sin candidatura de 2026, las
#' provincias y grupos de sus vínculos y la plausibilidad del periodo).
#' @param tipos tipos a cruzar (por defecto todos).
muni_electos_enlazar <- function(
    tipos = unique(.INFO_CONV$tipo),
    web = "web", base = .INFO_BASE, db = "data/realidad.sqlite",
    salida = "fuentes/FUENTES/electos/hallazgos_infoelectoral.csv") {
    U <- .info_universo(web, db)
    nn <- .fp_norm(U$nombre)
    # el mismo nombre en dos personas distintas: ambiguo
    dup <- nn %in% nn[duplicated(nn)]
    ap <- unlist(lapply(nn, function(x) {
        w <- strsplit(x, " ")[[1]]
        if (length(w) >= 3) utils::tail(w, 2)
    }))
    frec <- names(sort(table(ap), decreasing = TRUE))[1:60]
    fila <- list()
    resumen <- list()
    conv <- .INFO_CONV[.INFO_CONV$tipo %in% tipos, ]
    for (r in seq_len(nrow(conv))) {
        cfg <- conv[r, ]
        anio <- cfg$anio
        zip <- file.path(base, cfg$carpeta, cfg$zip)
        sha <- digest::digest(zip, algo = "sha256", file = TRUE)
        electos <- if (cfg$tipo == "municipales") {
            muni_electos_leer(anio, file.path(base, "municipales"))
        } else {
            info_electos_leer(cfg, base)
        }
        if (is.null(electos)) {
            resumen[[length(resumen) + 1L]] <- data.frame(
                tipo = cfg$tipo, anio = anio, voto = cfg$voto, electos = 0L,
                regla = 0L, posible = 0L, ambiguo = 0L, descartado = 0L
            )
            next
        }
        pe <- cfg$tipo == "parlamento_europeo"
        ini <- as.integer(substr(cfg$voto, 1, 4))
        fin <- if (nzchar(cfg$fin)) as.integer(substr(cfg$fin, 1, 4)) else
            as.integer(format(Sys.Date(), "%Y"))
        por <- split(seq_len(nrow(electos)), electos$nn)
        cuenta <- c(regla = 0L, posible = 0L, ambiguo = 0L, ninguno = 0L,
            descartado = 0L)
        for (i in seq_len(nrow(U))) {
            h <- por[[nn[i]]]
            if (is.null(h)) next
            provs <- U$provs[[i]]
            fams <- U$fams[[i]]
            if (!length(provs) && !length(fams)) next
            w <- strsplit(nn[i], " ")[[1]]
            frecuente <- length(w) >= 3 && all(utils::tail(w, 2) %in% frec)
            mf <- electos$familia[h] %in% fams
            mp <- if (pe) mf else electos$provincia[h] %in% provs
            est <- .muni_estado(
                anio, length(w), mp, mf, electos$familia[h], fams, frecuente
            )
            if (pe) est[!is.na(est) & frecuente] <- "posible"
            if (all(is.na(est))) {
                cuenta["ninguno"] <- cuenta["ninguno"] + 1L
                next
            }
            u <- est == "regla"
            if (!any(u, na.rm = TRUE)) u <- !is.na(est)
            u[is.na(u)] <- FALSE
            if (sum(u) > 1L) {
                u <- u & mp & mf
                if (sum(u) != 1L) u[] <- FALSE
            }
            if (dup[i] || sum(u) != 1L) {
                cuenta["ambiguo"] <- cuenta["ambiguo"] + 1L
                next
            }
            pl <- .info_plausible(U$nac[i], U$smin[i], U$smax[i], ini, fin)
            if (pl == "menor") {
                cuenta["descartado"] <- cuenta["descartado"] + 1L
                next
            }
            j <- h[u]
            motivo <- if (pe) "familia" else paste(
                c("provincia", "familia")[c(mp[u], mf[u])], collapse = "+"
            )
            e1 <- est[u]
            if (frecuente && !(mp[u] && mf[u] && !pe)) {
                motivo <- "nombre frecuente"
            }
            if (pl == "lejos") {
                est0 <- e1
                e1 <- "posible"
                motivo <- paste0(motivo, "; lejos de sus otros cargos")
            } else {
                est0 <- e1
            }
            cuenta[e1] <- cuenta[e1] + 1L
            cg <- .info_cargo(cfg, electos$terr[j], electos$provincia[j])
            fila[[length(fila) + 1L]] <- data.frame(
                modo = paste0(cfg$tipo, anio), persona_ref = U$ref[i],
                nombre = U$nombre[i], nombre_fuente = electos$nombre[j],
                tipo = "boletin", url = paste0(.INFO_URL, cfg$zip),
                origen = paste0(
                    "infoelectoral:", cfg$tipo, anio, ":", electos$cod_terr[j]
                ),
                cargo = cg$cargo, institucion = cg$institucion,
                desde = cfg$voto, hasta = cfg$fin, estado = e1,
                motivo = motivo, captura = "2026-11-24",
                archivo = zip, sha256 = sha,
                partido = electos$siglas[j], base = est0,
                stringsAsFactors = FALSE
            )
        }
        resumen[[length(resumen) + 1L]] <- data.frame(
            tipo = cfg$tipo, anio = anio, voto = cfg$voto,
            electos = nrow(electos),
            regla = cuenta[["regla"]], posible = cuenta[["posible"]],
            ambiguo = cuenta[["ambiguo"]], descartado = cuenta[["descartado"]]
        )
    }
    d <- .info_encadenar(do.call(rbind, fila))
    d <- d[, setdiff(names(d), "base")]
    dir.create(dirname(salida), showWarnings = FALSE, recursive = TRUE)
    utils::write.csv(d, salida, row.names = FALSE, na = "")
    res <- do.call(rbind, resumen)
    modo <- paste0(res$tipo, res$anio)
    res$regla <- vapply(
        modo, function(m) sum(d$modo == m & d$estado == "regla"), 0L
    )
    res$posible <- vapply(
        modo, function(m) sum(d$modo == m & d$estado == "posible"), 0L
    )
    attr(d, "resumen") <- res
    d
}

# Un mandato «lejos de sus otros cargos» vuelve a su estado si está a menos de
# 12 años de otro mandato ya aceptado de la misma persona (los mandatos
# municipales se encadenan: la carrera no acaba con el último cargo conocido).
.info_encadenar <- function(d, margen = 12L) {
    d$ini <- as.integer(substr(d$desde, 1, 4))
    d$fin <- ifelse(nzchar(d$hasta) & !is.na(d$hasta),
        as.integer(substr(d$hasta, 1, 4)),
        as.integer(format(Sys.Date(), "%Y")))
    for (pasada in 1:6) {
        cambio <- FALSE
        lejos <- which(grepl("lejos de sus otros cargos", d$motivo) &
            d$estado == "posible" & d$base == "regla")
        for (k in lejos) {
            o <- d$persona_ref == d$persona_ref[k] & d$estado == "regla"
            if (!any(o)) next
            hueco <- pmax(0L, d$ini[o] - d$fin[k], d$ini[k] - d$fin[o])
            if (any(hueco <= margen)) {
                d$estado[k] <- "regla"
                d$motivo[k] <- sub("; lejos de sus otros cargos", "",
                    d$motivo[k])
                cambio <- TRUE
            }
        }
        if (!cambio) break
    }
    d[, setdiff(names(d), c("ini", "fin"))]
}

#' Vuelca hallazgos_infoelectoral.csv en persona_fuente (reaplicable)
#'
#' Deshacer: DELETE FROM persona_fuente
#' WHERE creado_por IN ('regla:infoelectoral-muni-v1',
#' 'regla:infoelectoral-muni-v2')
muni_electos_cargar <- function(
    csv = "fuentes/FUENTES/electos/hallazgos_infoelectoral.csv",
    db = "data/realidad.sqlite", regla = "regla:infoelectoral-muni-v2") {
    d <- utils::read.csv(csv, stringsAsFactors = FALSE, na.strings = "")
    con <- db_conectar(db)
    on.exit(DBI::dbDisconnect(con))
    DBI::dbExecute(con, "PRAGMA busy_timeout = 300000")
    DBI::dbWithTransaction(con, {
        DBI::dbExecute(
            con, paste(
                "DELETE FROM persona_fuente WHERE creado_por IN",
                "('regla:infoelectoral-muni-v1', ?)"
            ),
            params = list(regla)
        )
        sql <- paste(
            "INSERT OR IGNORE INTO persona_fuente (persona_ref, nombre,",
            "tipo, url, origen, regla, estado, cargo, institucion, desde,",
            "hasta, captura, archivo, sha256, creado_por)",
            "VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)"
        )
        for (i in seq_len(nrow(d))) {
            r <- d[i, ]
            DBI::dbExecute(con, sql, params = list(
                r$persona_ref, r$nombre, r$tipo, r$url, r$origen, regla,
                r$estado, r$cargo, r$institucion, r$desde, r$hasta, r$captura,
                r$archivo, r$sha256, regla
            ))
        }
    })
    DBI::dbGetQuery(
        con, paste(
            "SELECT estado, count(*) n, count(DISTINCT persona_ref) personas",
            "FROM persona_fuente WHERE creado_por = ? GROUP BY estado"
        ),
        params = list(regla)
    )
}
