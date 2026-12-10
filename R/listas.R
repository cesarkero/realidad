# =============================================================================
# listas.R  —  Listas electorales proclamadas (BOE) y su enlace con las fichas
#              de VERDAD («ver las listas de cada provincia
#              completas, con enlace a la ficha de cada persona en VERDAD»)
#
# Fuente: «Candidaturas proclamadas para las elecciones al Congreso de los
# Diputados y al Senado» (una por convocatoria, todas las Juntas Electorales
# Provinciales) y sus correcciones de errores. Se archivan con sha256
# (fuentes/VINCULOS/BOE/txt/AAAA/<id>.html + tabla `fuente`).
#   - El robots.txt del BOE prohíbe xml.php; se usa txt.php (permitido), pausa
#     de 2 s y User-Agent del proyecto.
#   - Las de 2026 se leen con un lector propio (por clase de párrafo: la
#     cabecera de candidatura es «centro_redonda»): el lector de
#     `vinculos_candidaturas_boe()` pierde las candidaturas con nombre en
#     minúsculas (Madrid sale sin VOX ni Sumar). Las convocatorias anteriores
#     se leen de lo que ya hay en `fuentes/VINCULOS/BOE/candidaturas.rds`.
#   - Las correcciones («Donde dice / Debe decir») se aplican por reglas fijas
#     (`.listas_corregir()`): sustituir el nombre, o el bloque de nombres, de
#     una candidatura de una Junta y cámara.
#
# Enlace con las fichas (regla:listas-ficha-v1). Solo hay enlace si es seguro:
#   1. el nombre del BOE y el de la persona de VERDAD son idénticos (sin tildes
#      ni mayúsculas) y llevan nombre y dos apellidos (3 palabras o más);
#   2. ninguna otra persona de VERDAD se llama igual y el nombre no se repite
#      en otra lista de la misma convocatoria;
#   3. y, además, o bien el nombre es raro (INE: menos de 1 persona en España
#      con ese nombre y apellidos, `.vin_homonimos()`), o bien lo confirma el
#      partido (la persona tiene o tuvo una sigla de la familia de la
#      candidatura), una candidatura anterior en esa misma provincia y
#      partido, o el escaño actual en esa circunscripción.
# Si falla alguna, sin enlace. «Posible» (solo tooltip, sin enlace, marcado
# asistente:claude, sin verificar): mismo primer nombre y mismos dos últimos
# apellidos que una persona de VERDAD, sin cumplir la regla anterior.
#
# regla:listas-ficha-v2. Añade enlaces
# seguros
# que la v1 perdía: nombres abreviados o ampliados («Margarita Robles Fernández»
# /
# «María Margarita Robles Fernández»), el mismo nombre con el cargo fuera de los
# ±5
# años y el conector catalán «i» entre apellidos (se quita solo entre apellidos,
# a
# partir de la tercera palabra: «Oriol Junqueras i Vies» = «Oriol Junqueras
# Vies»).
# Hay enlace solo si se cumple TODO: los dos apellidos finales iguales; un
# nombre
# contenido en el otro en orden (`subsec`); al menos tres palabras en común; una
# única persona de VERDAD que lo cumpla, que ninguna otra candidatura de la
# misma
# convocatoria apunte a ella ni esté ya enlazada por la v1; y la misma familia
# de
# partido y escaño por esa provincia (en cualquier año), o una de las dos cosas
# si el nombre
# es poco frecuente (INE < 3 personas esperadas: salvaguarda añadida tras la
# revisión a mano,
# porque «José Manuel Rodríguez González» + PP no es prueba). Si falla
# algo, queda «posible» (tooltip, asistente:claude, sin verificar), sin enlace.
#
# Autonómicas 2026: Aragón (BOA, Juntas
# Electorales Provinciales de Huesca, Teruel y Zaragoza;
# `listas_cargar_aragon()`).
#   - robots.txt de cada boletín, mirado antes de pedir nada: el BOA solo veda
#     objetos sueltos (no estos) y se puede; el BOCYL veda /boletines/, /html/ y
#     /mhtml/ (todo el texto de sus boletines): Castilla y León queda «solo a
#     mano»; el BOJA permite /boja/AAAA/N/ pero no su buscador
#     (/boja/buscador/),
#     y sus sumarios del 8 al 24 de abril de 2026 (nº 66 a 83) no traen las
#     candidaturas proclamadas (las publican los boletines de cada provincia):
#     Andalucía queda «solo a mano».
#   - El BOA no numera titulares ni suplentes: van por orden, los titulares
#     primero y tras «Suplentes» los suplentes. Se quita lo que va entre
#     paréntesis (adscripción «Independiente», «F.I.A.», apodos): solo nombres.
#
# API: listas_cargar_2026(), listas_cargar_aragon(), listas_exportar()
# =============================================================================

# --- Provincias ---------------------------------------------------------------

.LISTAS_PROV <- c(
    "A Coruña", "Álava", "Albacete", "Alicante", "Almería", "Asturias", "Ávila",
    "Badajoz", "Barcelona", "Bizkaia", "Burgos", "Cáceres", "Cádiz",
    "Cantabria", "Castellón", "Ceuta", "Ciudad Real", "Córdoba", "Cuenca",
    "Gipuzkoa", "Girona", "Granada", "Guadalajara", "Huelva", "Huesca",
    "Illes Balears", "Jaén", "La Rioja", "Las Palmas", "León", "Lleida", "Lugo",
    "Madrid", "Málaga", "Melilla", "Murcia", "Navarra", "Ourense", "Palencia",
    "Pontevedra", "Salamanca", "Santa Cruz de Tenerife", "Segovia", "Sevilla",
    "Soria", "Tarragona", "Teruel", "Toledo", "Valencia", "Valladolid",
    "Zamora", "Zaragoza"
)

.listas_sin <- function(x) {
    x <- tolower(iconv(x, "UTF-8", "ASCII//TRANSLIT"))
    trimws(gsub("[^a-z ]", " ", x))
}

# «JUNTA ELECTORAL (PROVINCIAL) DE VIZCAYA» → «Bizkaia»
.listas_provincia <- function(junta) {
    k <- gsub(
        "\\s*[/(].*$", "",
        gsub(
            "(?i)^junta electoral( provincial)?( de)?( las| la)?\\s*", "",
            junta, perl = TRUE
        )
    )
    k <- .listas_sin(k)
    alias <- c(
        "alava" = "Álava", "araba" = "Álava", "alicante" = "Alicante",
        "alacant" = "Alicante", "baleares" = "Illes Balears",
        "illes balears" = "Illes Balears", "castellon" = "Castellón",
        "castello" = "Castellón", "coruna" = "A Coruña",
        "a coruna" = "A Coruña", "guipuzcoa" = "Gipuzkoa",
        "vizcaya" = "Bizkaia", "orense" = "Ourense", "rioja" = "La Rioja",
        "palmas" = "Las Palmas", "santa cruz" = "Santa Cruz de Tenerife",
        "valencia" = "Valencia"
    )
    canon <- stats::setNames(.LISTAS_PROV, .listas_sin(.LISTAS_PROV))
    r <- ifelse(k %in% names(alias), alias[k], canon[k])
    unname(r)
}

# --- Lector de las candidaturas de 2026 ---------------------------------------

.listas_limpia <- function(x) trimws(gsub("[\\s\\p{Z}]+", " ", x, perl = TRUE))

.listas_persona <- function(t) {
    n <- trimws(sub("[»«]+", "", t))
    # «(SDP (PSOE-IU-MS))», «(Txitxo)», «[SDP (PSOE-IU-MS)]»: fuera, con
    # paréntesis anidados y en cualquier sitio (el apodo no se guarda;
    # regla:listas-parentesis-v1). Un «(» sin cierre corta como antes.
    n <- gsub("\\s*(\\((?:[^()]++|(?1))*\\))", "", n, perl = TRUE)
    n <- sub("\\s*\\[.*$", "", n)
    n <- sub("\\s*\\(.*$", "", n)
    n <- gsub("\\s+", " ", trimws(n))
    # «–el Empecinado–»
    n <- trimws(sub("\\.$", "", trimws(sub("\\s+–[^–]*–\\.?$", "", n))))
    n <- sub("^(Don|Doña|D\\.ª|D\\.|Dña\\.)\\s+", "", n)
    list(nombre = n)
}

# Párrafos de un documento del BOE (txt.php archivado) → text y clase
.listas_parrafos <- function(ruta) {
    h <- xml2::read_html(ruta)
    p <- xml2::xml_find_all(h, "//div[@id='textoxslt']//p")
    list(
        t = .listas_limpia(xml2::xml_text(p)), cl = xml2::xml_attr(p, "class"),
        sg = xml2::xml_attr(p, "data-sangria")
    )
}

# Párrafos de un PDF del BOE en tres columnas (candidaturas proclamadas
# 1982-2004), uno por elemento. Necesita pdftotext
# y pdfinfo (poppler). regla:listas-pdf-v1. Las expresiones llevan (*UCP) para
# que \s y \w sean Unicode, como en el Python original.
# nombres de provincia como salen en los PDF del BOE (no es .LISTAS_PROV)
.LISTAS_PROV_PDF <- c(
    "Álava", "Albacete", "Alicante/Alacant", "Almería", "Asturias", "Ávila",
    "Badajoz", "Illes Balears", "Barcelona", "Burgos", "Cáceres", "Cádiz",
    "Cantabria", "Castellón/Castelló", "Ciudad Real", "Córdoba", "A Coruña",
    "Cuenca", "Girona", "Granada", "Guadalajara", "Guipúzcoa", "Huelva",
    "Huesca", "Jaén", "León", "Lleida", "La Rioja", "Lugo", "Madrid", "Málaga",
    "Murcia", "Navarra", "Ourense", "Palencia", "Las Palmas", "Pontevedra",
    "Salamanca", "Santa Cruz de Tenerife", "Segovia", "Sevilla", "Soria",
    "Tarragona", "Teruel", "Toledo", "Valencia/València", "Valladolid",
    "Vizcaya", "Zamora", "Zaragoza", "Ceuta", "Melilla"
)
.listas_pdf_parrafos <- function(pdf) {
    re <- function(p, x) grepl(paste0("(*UCP)", p), x, perl = TRUE)
    antes_de <- function(x, p) {
        m <- regexpr(paste0("(*UCP)", p), x, perl = TRUE)
        ifelse(m > 0, substr(x, 1, m - 1), x)
    } # re.split(p, x)[0]
    limpia <- function(x) trimws(x, whitespace = "[\\h\\v]")
    nz <- function(x) gsub(
        "[^a-z]", "", chartr("áéíóúñü", "aeiounu", tolower(x))
    )
    np <- nz(.LISTAS_PROV_PDF)
    junta <- function(txt) {
        t <- nz(antes_de(limpia(txt), "\\s{2,}|Esta |La Junta"))
        if (nchar(t) < 2) return(NULL)
        c <- .LISTAS_PROV_PDF[
            startsWith(np, t) |
            (nchar(np) >= 4 & startsWith(t, np))
        ]
        if (length(c) > 1) {
            e <- c[nz(c) == t]
            c <- if (length(e)) e else c[1]
        }
        if (length(c)) c[1]
    }
    contiene7 <- function(resto) .LISTAS_PROV_PDF[
        vapply(substr(np, 1, 7), grepl, NA, nz(resto), fixed = TRUE)
    ][1]
    info <- system2("pdfinfo", shQuote(pdf), stdout = TRUE)
    n <- as.integer(sub(
        ".*Pages:\\s+(\\d+).*", "\\1", grep("Pages:", info, value = TRUE)[1]
    ))
    lineas <- character()
    for (p in seq_len(n)) for (x0 in c(0, 200, 400)) {
        t <- system2(
            "pdftotext",
            c(
                "-f", p, "-l", p, "-x", x0, "-y", 0, "-W",
                if (x0 == 400) 195 else 200, "-H", 842, "-layout", shQuote(pdf),
                "-"
            ),
            stdout = TRUE
        )
        # como splitlines()
        t <- unlist(strsplit(
            enc2utf8(t),
            "(*UTF)\\r\\n|[\\n\\r\\f\\x0b\\x1c-\\x1e\\x{85}\\x{2028}\\x{2029}]",
            perl = TRUE
        ))
        # varias columnas fundidas en una línea («… (PSdeG-PSOE) A      1.
        # Carme…»)
        trozos <- unlist(lapply(
            limpia(t),
            function(l) strsplit(
                l,
                "(*UCP)\\s{3,}(?=\\d{1,2}\\.\\s+\\S)",
                perl = TRUE
            )[[1]]
        ))
        for (l in limpia(trozos)) {
            if (
                    !nzchar(l) ||
                    re("^(BOE núm\\.|\\w+ \\d+ \\w+ \\d{4}$)", l) ||
                    re("^\\d{4,5}$", l) ||
                    re(
                        paste0(
                            "^(Martes|Miércoles|Jueves|Viernes|Sábado|Domingo|",
                            "Lunes) ",
                            "\\d"
                        ),
                        l
                    )) next
            m <- regexpr(
                paste0(
                    "(*UCP)(?<![Ll]a )(?<!Esta )Junta ",
                    "Electoral\\s+(?!Provincial)(.{0,70})"
                ),
                l, perl = TRUE
            )
            if (m > 0 && !startsWith(l, "Junta Electoral de")) {
                cs <- attr(m, "capture.start")[1]
                j <- contiene7(antes_de(
                    substr(l, cs, cs + attr(m, "capture.length")[1] - 1),
                    "La Junta|Esta Junta"
                ))
                if (!is.na(j)) {
                    previo <- limpia(substr(l, 1, m - 1))
                    if (nzchar(previo)) lineas <- c(lineas, previo)
                    l <- paste0("Junta Electoral de ", j)
                }
            }
            if (startsWith(l, "Junta Electoral de")) {
                j <- junta(substring(l, nchar("Junta Electoral de") + 1))
                lineas <- c(
                    lineas,
                    if (length(j)) paste0("Junta Electoral de ", j) else l
                )
            } else lineas <- c(lineas, l)
        }
    }
    par <- character()
    for (l in lineas) {
        if (
                re(
                    paste0(
                        "^(\\d{1,3}\\.\\s|Suplentes?\\b|Junta ",
                        "Electoral|JUNTA ELECTORAL|CONGRESO ",
                        "DE|SENADO|Titulares)"
                    ),
                    l
                ) ||
                !length(par)
        ) par <- c(par, l)
        else if (endsWith(par[length(par)], "-") && re("^[a-záéíóúñ]", l)) par[
            length(par)
        ] <- paste0(substr(par[length(par)], 1, nchar(par[length(par)]) - 1), l)
        else par[length(par)] <- paste(par[length(par)], l)
    }
    vapply(par, function(x) {
        if (startsWith(x, "Junta Electoral")) {
            resto <- antes_de(
                substring(x, nchar("Junta Electoral") + 1),
                "La Junta|Esta Junta"
            )
            j <- junta(sub("(*UCP)^\\s*de\\b", "", limpia(
                resto
            ), perl = TRUE)) %||% contiene7(resto)
            x <- paste0(
                "Junta Electoral de ", if (is.na(j)) limpia(resto) else j
            )
        }
        if (startsWith(x, "CONGRESO DE LOS DIPUTADOS")) return(
            "CONGRESO DE LOS DIPUTADOS"
        )
        if (startsWith(x, "SENADO") && nchar(x) < 90) {
            m <- regmatches(
                x,
                regexec(
                    "(*UCP)Circunscripci[oó]n Electoral:\\s*([A-Za-zÁ-úñ -]+)",
                    x, perl = TRUE
                )
            )[[1]]
            if (!length(m)) m <- regmatches(
                x, regexec("(*UCP)^SENADO\\s*(\\([^)]*\\))", x, perl = TRUE)
            )[[1]]
            if (length(m) && startsWith(m[2], "(")) return(
                paste0("SENADO ", m[2])
            )
            return(if (length(m)) paste0("SENADO (", toupper(limpia(m[
                2
            ])), ")") else "SENADO")
        }
        x
    }, "", USE.NAMES = FALSE)
}

# Una fila por candidato: junta, camara, n_cand (nº de la candidatura en el
# BOE),
# candidatura, orden, suplente, nombre. Para el Senado, `orden` de un suplente
# es su
# número («Suplente 1») y `titular_de` el orden de su titular.
.listas_parsear <- function(pp, id, fecha) {
    junta <- NA_character_
    camara <- NA_character_
    ncand <- NA_integer_
    cand <- NA_character_
    sup <- FALSE
    f <- vector("list", length(pp$t))
    k <- 0
    for (i in seq_along(pp$t)) {
        x <- pp$t[i]
        cl <- pp$cl[i]
        if (!nzchar(x)) next
        if (identical(cl, "centro_negrita") && grepl("^JUNTA ELECTORAL", x)) {
            junta <- x
            camara <- NA
            cand <- NA
            next
        }
        if (identical(cl, "centro_cursiva")) {
            camara <- if (grepl("SENADO", x)) "SENADO" else "CONGRESO"
            cand <- NA
            next
        }
        m <- regmatches(x, regexec("^([0-9]+)\\.\\s*(.+)$", x))[[1]]
        if (identical(cl, "centro_redonda") && length(m)) {
            ncand <- as.integer(m[2])
            cand <- m[3]
            sup <- FALSE
            next
        }
        if (is.na(cand) || is.na(camara)) next
        # candidatura presentada y no proclamada: sin nombres
        if (grepl("^No proclamada\\.?$", x)) {
            k <- k + 1
            f[[k]] <- list(
                junta = junta, camara = camara, n_cand = ncand,
                candidatura = cand, orden = NA_integer_,
                suplente = FALSE, nombre = NA_character_
            )
            next
        }
        if (grepl("^Suplentes?:?$", x)) {
            sup <- TRUE
            next
        }
        if (grepl("^Titulares?:?$", x)) {
            sup <- FALSE
            next
        }
        m2 <- regmatches(x, regexec("^Suplente\\s*([0-9]+)\\s*:\\s*(.+)$", x))[[
            1
        ]
        ]
        # Senado con «Suplente:» sin número (Ceuta, Melilla): los suplentes van
        # con sangría 2; un titular nuevo, no
        if (
                !length(m2) &&
                sup &&
                camara == "SENADO" &&
                !identical(pp$sg[i], "2")
        ) sup <- FALSE
        if (length(m2)) {
            k <- k + 1
            f[[k]] <- list(
                junta = junta, camara = camara, n_cand = ncand,
                candidatura = cand, orden = as.integer(m2[2]),
                suplente = TRUE, nombre = .listas_persona(m2[3])$nombre
            )
            next
        }
        if (
                !length(m) &&
                !length(m2) &&
                camara == "SENADO" &&
                grepl("^[[:upper:]][^0-9:]*\\.$", x) &&
                nchar(x) < 120 &&
                grepl(" ", x)
        ) {
            # titular sin número (Valladolid, Toledo): se numera después;
            # «–alias–» fuera
            k <- k + 1
            f[[k]] <- list(
                junta = junta, camara = camara, n_cand = ncand,
                candidatura = cand, orden = NA_integer_,
                suplente = FALSE, nombre = .listas_persona(
                    sub("\\s+[–-].*[–-]\\.?$", "", x)
                )$nombre
            )
            next
        }
        if (length(m)) {
            k <- k + 1
            f[[k]] <- list(
                junta = junta, camara = camara, n_cand = ncand,
                candidatura = cand, orden = as.integer(m[2]),
                suplente = sup, nombre = .listas_persona(m[3])$nombre
            )
        }
    }
    d <- do.call(
        rbind, lapply(f[seq_len(k)], as.data.frame, stringsAsFactors = FALSE)
    )
    d$junta <- sub("^JUNTA ELECTORAL PROVINCIAL", "JUNTA ELECTORAL", d$junta)
    cbind(id = id, fecha = fecha, d)
}

# Correcciones de errores: lista de {junta, camara, cand, dice, debe}
.listas_leer_correccion <- function(pp) {
    items <- list()
    junta <- NA
    camara <- NA
    cn <- NA
    cand <- NA
    modo <- ""
    cur <- NULL
    cierra <- function() {
        if (!is.null(cur) && length(cur$dice) + length(cur$debe)) items[[
            length(items) +
            1
        ]
        ] <<- cur
        cur <<- NULL
    }
    nuevo <- function() list(
        junta = junta, camara = camara, n = cn, cand = cand, dice = character(),
        debe = character()
    )
    for (i in seq_along(pp$t)) {
        x <- pp$t[i]
        cl <- pp$cl[i]
        if (!nzchar(x)) next
        if (identical(cl, "centro_negrita") && grepl("^JUNTA ELECTORAL", x)) {
            cierra()
            junta <- x
            camara <- NA
            cn <- NA
            cand <- NA
            modo <- ""
            next
        }
        if (identical(cl, "centro_cursiva")) {
            cierra()
            camara <- if (grepl("SENADO", x)) "SENADO" else "CONGRESO"
            cn <- NA
            cand <- NA
            modo <- ""
            next
        }
        if (grepl("^En la candidatura", x)) {
            cierra()
            cn <- NA
            cand <- NA
            modo <- "cand"
            next
        }
        if (identical(modo, "cand") && grepl("^[0-9]+\\.", x)) {
            m <- regmatches(x, regexec("^([0-9]+)\\.\\s*(.+)$", x))[[1]]
            cn <- as.integer(m[2])
            cand <- m[3]
            modo <- ""
            next
        }
        if (grepl("^Donde dice:?$", x)) {
            cierra()
            cur <- nuevo()
            modo <- "dice"
            next
        }
        if (grepl("^Debe decir:?$", x)) {
            modo <- "debe"
            next
        }
        if (is.null(cur)) next
        if (modo == "dice") cur$dice <- c(cur$dice, x) else if (
                modo ==
                "debe"
        ) cur$debe <- c(cur$debe, x)
    }
    cierra()
    items
}

# Un bloque «Donde dice»/«Debe decir» → cabecera (si la hay) y personas
.listas_bloque <- function(lineas, hay_cand) {
    lineas <- gsub("[«»]", "", lineas)
    lineas <- trimws(lineas)
    cab <- NULL
    pers <- list()
    sup <- FALSE
    for (x in lineas) {
        if (grepl("^Suplentes:?$", x)) {
            sup <- TRUE
            next
        }
        m2 <- regmatches(
            x, regexec("^Suplente\\s*([0-9]+)\\s*:\\s*(.+?)\\.?$", x)
        )[[1]]
        if (length(m2)) {
            pers[[length(pers) + 1]] <- list(
                orden = as.integer(m2[2]), suplente = TRUE,
                nombre = .listas_persona(m2[3])$nombre
            )
            next
        }
        m <- regmatches(x, regexec("^([0-9]+)\\.\\s*(.+)$", x))[[1]]
        if (length(m)) {
            if (!hay_cand && !grepl("\\.$", m[3])) {
                cab <- list(n = as.integer(m[2]), nombre = m[3])
                next
            }
            pers[[length(pers) + 1]] <- list(
                orden = as.integer(m[2]), suplente = sup,
                nombre = .listas_persona(m[3])$nombre
            )
        }
    }
    list(cab = cab, pers = pers)
}

# Aplica las correcciones a la tabla; devuelve la tabla y un registro de lo
# hecho
.listas_corregir <- function(d, items, id_corr, fecha_corr) {
    reg <- character()
    nn <- function(x) .listas_sin(x)
    quita_par <- function(x) trimws(gsub("\\s*\\([^)]*\\)\\s*$", "", x))
    for (it in items) {
        hay_cand <- !is.na(it$cand)
        bd <- .listas_bloque(it$dice, hay_cand)
        bh <- .listas_bloque(it$debe, hay_cand)
        j <- d$junta == it$junta & d$camara == it$camara
        # renombre de candidatura
        if (!hay_cand && !is.null(bd$cab) && !is.null(bh$cab)) {
            sel <- j & nn(d$candidatura) == nn(bd$cab$nombre)
            if (!any(sel)) sel <- j & nn(quita_par(d$candidatura)) == nn(
                quita_par(bd$cab$nombre)
            )
            if (!any(sel)) sel <- j & d$n_cand == bd$cab$n & nn(
                d$nombre
            ) %in% vapply(bd$pers, function(p) nn(p$nombre), "")
            if (any(sel)) sel <- j & d$candidatura %in% unique(
                d$candidatura[sel]
            ) & d$n_cand %in% unique(d$n_cand[sel])
            if (any(sel)) {
                d$candidatura[sel] <- bh$cab$nombre
                d$n_cand[sel] <- bh$cab$n
                reg <- c(
                    reg,
                    sprintf(
                        "%s %s: candidatura «%s» → «%s» (%d filas)", it$junta,
                        it$camara, bd$cab$nombre, bh$cab$nombre, sum(sel)
                    )
                )
            } else reg <- c(
                reg,
                sprintf(
                    "SIN APLICAR %s %s: candidatura «%s» no encontrada",
                    it$junta, it$camara, bd$cab$nombre
                )
            )
            if (!length(bd$pers) && !length(bh$pers)) next
            j <- d$junta == it$junta & d$camara == it$camara
            it$cand <- bh$cab$nombre
        }
        if (!length(bd$pers) && !length(bh$pers)) next
        ambito <- if (!is.na(it$cand)) j & (
            nn(d$candidatura) == nn(it$cand) |
            nn(quita_par(d$candidatura)) == nn(quita_par(it$cand))
        ) else j
        nd <- vapply(bd$pers, function(p) nn(p$nombre), "")
        nh <- vapply(bh$pers, function(p) nn(p$nombre), "")
        if (identical(sort(nd), sort(nh))) {
            reg <- c(
                reg,
                sprintf(
                    "%s %s: sin cambio de nombres (solo se quita la sigla)",
                    it$junta, it$camara
                )
            )
            next
        }
        idx <- which(ambito & nn(d$nombre) %in% c(nd, nh))
        if (!length(idx)) {
            reg <- c(
                reg,
                sprintf(
                    "SIN APLICAR %s %s: no están %s", it$junta, it$camara,
                    paste(nd, collapse = ", ")
                )
            )
            next
        }
        base <- d[
            idx[1], c("id", "fecha", "junta", "camara", "n_cand", "candidatura")
        ]
        nuevas <- do.call(rbind, lapply(bh$pers, function(p) cbind(base,
            orden = p$orden, suplente = p$suplente, nombre = p$nombre,
            stringsAsFactors = FALSE
        )))
        nuevas$id <- base$id
        cols <- names(nuevas)
        pre <- seq_len(idx[1] - 1)
        post <- setdiff(seq_len(nrow(d))[seq_len(nrow(d)) >= idx[1]], idx)
        d <- rbind(
            d[pre, cols, drop = FALSE], nuevas[, cols],
            d[post, cols, drop = FALSE]
        )
        reg <- c(reg, sprintf(
            "%s %s: %d nombres sustituidos por %d (%s → %s)", it$junta,
            it$camara, length(idx), length(nuevas$nombre),
            paste(nd, collapse = "; "), paste(nh, collapse = "; ")
        ))
    }
    rownames(d) <- NULL
    list(d = d, registro = reg)
}

# Numeración: titulares 1..n por candidatura; suplentes 1..m; en el Senado, cada
# suplente
# lleva el orden de su titular (`titular_de`)
.listas_numerar <- function(d) {
    d$titular_de <- NA_integer_
    g <- paste(d$junta, d$camara, d$candidatura)
    for (k in unique(g)) {
        i <- which(g == k & !is.na(d$nombre))
        if (!length(i)) next
        tit <- !d$suplente[i]
        d$orden[i[tit]] <- seq_len(sum(tit))
        if (d$camara[i[1]] == "SENADO") {
            ult <- 0L
            ns <- 0L
            for (r in i) {
                if (!d$suplente[r]) {
                    ult <- d$orden[r]
                    ns <- 0L
                } else {
                    ns <- ns + 1L
                    d$orden[r] <- ns
                    d$titular_de[r] <- ult
                }
            }
        } else d$orden[i[!tit]] <- seq_len(sum(!tit))
    }
    d
}

#' Candidaturas proclamadas de las elecciones generales de 2026
#'
#' Localiza en los sumarios del BOE (los de `fuentes/BOE/sumarios`; los días
#' que falten, por la API de sumarios) las «Candidaturas proclamadas» de la
#' convocatoria (Real Decreto 806/2026) y sus correcciones; archiva cada
#' documento (txt.php, sha256, tabla `fuente`) y lo convierte en tabla.
#' Guarda `fuentes/VINCULOS/BOE/candidaturas_2026.rds` y el registro de
#' correcciones aplicadas (`attr(, "registro")`).
#'
#' @param registrar Si `TRUE`, da de alta cada documento en la tabla `fuente`.
#' @param bajar Si `TRUE`, descarga los documentos que no estén archivados.
#' @return data.frame id, fecha, junta, camara, n_cand, candidatura, orden,
#'   suplente, nombre, titular_de.
#' @export
listas_cargar_2026 <- function(
        dir = "fuentes/VINCULOS", sumarios = "fuentes/BOE/sumarios",
        registrar = TRUE, bajar = TRUE, patron = "806/2026"
) {
    ua <- .UA_PROYECTO
    # 1. localizar en los sumarios locales
    docs <- do.call(
        rbind,
        lapply(
            list.files(sumarios, "^2026[0-9]{4}\\.json$", full.names = TRUE),
            function(f) {
                j <- jsonlite::fromJSON(f, simplifyVector = FALSE)
                r <- list()
                rec <- function(o) {
                    if (is.list(o)) {
                        if (
                                !is.null(o$identificador) &&
                                !is.null(o$titulo) &&
                                grepl("andidaturas proclamadas", o$titulo) &&
                                grepl(patron, o$titulo, fixed = TRUE)
                        )
                            r[[length(r) + 1]] <<- data.frame(
                                id = o$identificador, titulo = o$titulo,
                                fecha = as.character(as.Date(
                                    sub("\\.json$", "", basename(f)), "%Y%m%d"
                                ))
                            )
                        for (x in o) rec(x)
                    }
                }
                rec(j)
                if (length(r)) do.call(rbind, r)
            }
        )
    )
    docs <- docs[!duplicated(docs$id), ]
    docs <- docs[order(docs$fecha, docs$id), ]
    message(sprintf(
        "LISTAS 2026: %d documentos en los sumarios: %s", nrow(docs),
        paste(docs$id, collapse = ", ")
    ))
    # 2. archivar
    ruts <- file.path(dir, "BOE", "txt", "2026", paste0(docs$id, ".html"))
    for (i in seq_len(nrow(docs))) {
        if (file.exists(ruts[i]) && file.size(ruts[i]) > 1e4) next
        if (!bajar) stop("falta ", ruts[i])
        Sys.sleep(2)
        dir.create(dirname(ruts[i]), showWarnings = FALSE, recursive = TRUE)
        httr2::request(
            paste0("https://www.boe.es/diario_boe/txt.php?id=", docs$id[i])
        ) |>
            httr2::req_user_agent(ua) |>
            httr2::req_timeout(300) |>
            httr2::req_retry(max_tries = 4, backoff = function(k) 20 * k) |>
            httr2::req_perform(path = ruts[i])
    }
    docs$sha256 <- vapply(
        ruts, function(r) digest::digest(file = r, algo = "sha256"), ""
    )
    if (registrar) {
        con <- db_conectar()
        on.exit(DBI::dbDisconnect(con), add = TRUE)
        for (i in seq_len(nrow(docs))) {
            u <- paste0("https://www.boe.es/diario_boe/txt.php?id=", docs$id[i])
            if (is.na(fuente_por_url(con, u)))
                alta_fuente(con, "documento_oficial", u,
                    descubierto_via = "listas_cargar_2026",
                    titulo = docs$titulo[i],
                    fecha_publicacion = docs$fecha[
                        i
                    ], fecha_captura = .ahora(), sha256 = docs$sha256[
                        i
                    ], ruta_archivo = ruts[i],
                    origen_id = "boe",
                    licencia = paste0("BOE (reutilización libre con cita de ",
                                       "la fuente)"),
                    notas = paste0(
                        docs$id[i],
                        paste0(
                            " · candidaturas proclamadas ",
                            "(txt.php; el robots.txt prohíbe ", "xml.php)"
                        )
                    )
                )
        }
    }
    # 3. leer: primero el original, luego las correcciones por fecha
    d <- NULL
    reg <- character()
    for (i in seq_len(nrow(docs))) {
        pp <- .listas_parrafos(ruts[i])
        if (grepl("^Correcci", docs$titulo[i])) {
            r <- .listas_corregir(
                d, .listas_leer_correccion(pp), docs$id[i], docs$fecha[i]
            )
            d <- r$d
            reg <- c(reg, paste0("[", docs$id[i], "] ", r$registro))
        } else d <- rbind(d, .listas_parsear(pp, docs$id[i], docs$fecha[i]))
    }
    d <- .listas_numerar(d)
    attr(d, "registro") <- reg
    attr(d, "documentos") <- docs
    saveRDS(d, file.path(dir, "BOE", "candidaturas_2026.rds"))
    d
}

# --- Aragón 2026 (BOA) --------------------------------------------------------

# Candidaturas proclamadas de las Cortes de Aragón de 2026: una certificación
# por Junta Electoral Provincial,
# publicadas en el BOA nº 7 del 13-01-2026 (no hay corrección de errores en el
# BOA entre el 1-01 y el 1-03).
.LISTAS_BOA <- data.frame(
    archivo = c(
        "BOA-2026-007-huesca.html", "BOA-2026-007-teruel.html",
        "BOA-2026-007-zaragoza.html"
    ),
    prov = c("Huesca", "Teruel", "Zaragoza"), docr = 1:3, mlkob = c(
        "1430263550404", "1430265570404", "1430267590404"
    ),
    stringsAsFactors = FALSE
)

# «MARIA DEL MAR RODRIGO PLA» → «Maria del Mar Rodrigo Pla» (el BOA va en
# mayúsculas y sin tildes: no se inventan)
.listas_titulo <- function(x) {
    part <- c(
        "de", "del", "la", "las", "los", "y", "e", "i", "da", "do", "das",
        "dos", "van", "von", "el"
    )
    vapply(strsplit(tolower(x), " ", fixed = TRUE), function(w) {
        cap <- function(z) gsub(
            "(^|[-'])([[:alpha:]])", "\\1\\U\\2", z, perl = TRUE
        )
        paste(
            ifelse(w %in% part & seq_along(w) > 1, w, vapply(w, cap, "")),
            collapse = " "
        )
    }, "", USE.NAMES = FALSE)
}

# Un documento del BOA (una Junta) → filas: camara «CORTES», n_cand,
# candidatura, orden, suplente, nombre.
# Solo nombres: se quita todo lo que va entre paréntesis (adscripción
# «Independiente», «F.I.A.», apodos).
.listas_parsear_boa <- function(ruta, prov, id, fecha) {
    h <- xml2::read_html(ruta, encoding = "ISO-8859-1")
    t <- .listas_limpia(xml2::xml_text(xml2::xml_find_all(
        h, "//div[span[contains(., 'Texto completo')]]/p"
    )))
    t <- t[nzchar(t)]
    ncand <- NA_integer_
    cand <- NA_character_
    sup <- FALSE
    f <- list()
    for (x in t) {
        if (grepl("^Y para que", x)) break
        m <- regmatches(
            x, regexec("^Candidatura n[úu]m\\.:\\s*([0-9]+)\\.\\s*(.+)$", x)
        )[[1]]
        if (length(m)) {
            ncand <- as.integer(m[2])
            cand <- m[3]
            sup <- FALSE
            next
        }
        if (is.na(cand)) next
        if (grepl("^Suplentes:?$", x)) {
            sup <- TRUE
            next
        }
        nom <- .listas_titulo(gsub(
            "\\s+-\\s*", "-", .listas_limpia(gsub("\\s*\\([^()]*\\)", "", x))
        ))
        f[[length(f) + 1]] <- data.frame(
            id = id, fecha = fecha, junta = paste(
                "JUNTA ELECTORAL", toupper(prov)
            ), camara = "CORTES",
            n_cand = ncand, candidatura = cand, orden = NA_integer_,
            suplente = sup, nombre = nom, stringsAsFactors = FALSE
        )
    }
    d <- do.call(rbind, f)
    # candidaturas proclamadas sin ninguna persona (no deberían salir): se avisa
    sin <- setdiff(seq_len(max(d$n_cand)), unique(d$n_cand))
    if (length(sin)) message(
        "LISTAS ARAGÓN ", prov, ": candidaturas sin nombres: ",
        paste(sin, collapse = ", ")
    )
    d
}

#' Candidaturas proclamadas de las elecciones a las Cortes de Aragón de 2026
#'
#' Lee los tres documentos del BOA archivados en `fuentes/VINCULOS/BOA/2026/`
#' (sha256 en `indice.tsv`) y los convierte en tabla. Con `bajar = TRUE`
#' descarga los
#' que falten (User-Agent del proyecto, 2 s de pausa; el robots.txt del BOA no
#' veda
#' estas rutas). Guarda `fuentes/VINCULOS/BOA/candidaturas_2026.rds`.
#' @param registrar Si `TRUE`, da de alta cada documento en la tabla `fuente`.
#' @return data.frame id, fecha, junta, camara, n_cand, candidatura, orden,
#' suplente, nombre, titular_de.
#' @export
listas_cargar_aragon <- function(
        dir = "fuentes/VINCULOS", registrar = TRUE, bajar = FALSE
) {
    ua <- .UA_PROYECTO
    ruts <- file.path(dir, "BOA", "2026", .LISTAS_BOA$archivo)
    for (i in which(!file.exists(ruts))) {
        if (!bajar) stop("falta ", ruts[i])
        Sys.sleep(2)
        httr2::request(paste0(
            "https://www.boa.aragon.es/cgi-bin/EBOA/BRSCGI?CMD=VERDOC&BASE=BOL",
            "E&PIECE=BOLE&DOCR=",
            .LISTAS_BOA$docr[i],
            "&SEC=BUSQUEDA_AVANZADA&RNG=10&SORT=-PUBL&SEPARADOR=&&TITU-C=CANDI",
            "DATURAS+PROCLAMADAS&@PUBL-GE=20260101&@PUBL-LE=20260131"
        )) |>
            httr2::req_user_agent(ua) |>
            httr2::req_timeout(120) |>
            httr2::req_perform(path = ruts[i])
    }
    sha <- vapply(
        ruts, function(r) digest::digest(file = r, algo = "sha256"), ""
    )
    ids <- sub("\\.html$", "", .LISTAS_BOA$archivo)
    if (registrar) {
        con <- db_conectar()
        on.exit(DBI::dbDisconnect(con), add = TRUE)
        for (i in seq_along(ruts)) {
            u <- paste0(
                "https://www.boa.aragon.es/cgi-bin/EBOA/BRSCGI?CMD=VEROBJ&MLKO",
                "B=",
                .LISTAS_BOA$mlkob[i]
            )
            if (is.na(fuente_por_url(con, u)))
                alta_fuente(con, "documento_oficial", u,
                    descubierto_via = "listas_cargar_aragon",
                    titulo = paste0(
                        paste0(
                            "Candidaturas proclamadas para ",
                            "las elecciones a las Cortes ",
                            "de Aragón de 2026, Junta Electoral ",
                            "Provincial de "
                        ),
                        .LISTAS_BOA$prov[i]
                    ),
                    fecha_publicacion = "2026-01-13", fecha_captura = .ahora(),
                    sha256 = sha[i], ruta_archivo = ruts[i],
                    licencia = "BOA (reutilización con cita de la fuente)",
                    notas = paste0(
                        ids[i],
                        paste0(
                            " · BOA nº 7 · html del BOA ",
                            "(robots.txt: sin veto para ", "estas rutas)"
                        )
                    )
                )
        }
    }
    d <- do.call(
        rbind,
        lapply(
            seq_along(ruts),
            function(i) .listas_parsear_boa(
                ruts[i], .LISTAS_BOA$prov[i], ids[i], "2026-01-13"
            )
        )
    )
    d$titular_de <- NA_integer_
    g <- paste(d$junta, d$candidatura)
    for (k in unique(g)) {
        i <- which(g == k)
        tit <- !d$suplente[i]
        d$orden[i[tit]] <- seq_len(sum(tit))
        d$orden[i[!tit]] <- seq_len(sum(!tit))
    }
    attr(d, "documentos") <- data.frame(
        id = ids, fecha = "2026-01-13", titulo = paste(
            "BOA nº 7 · Junta Electoral Provincial de", .LISTAS_BOA$prov
        ),
        sha256 = unname(sha), url = paste0(
            "https://www.boa.aragon.es/cgi-bin/EBOA/BRSCGI?CMD=VEROBJ&MLKOB=",
            .LISTAS_BOA$mlkob
        ), stringsAsFactors = FALSE
    )
    saveRDS(d, file.path(dir, "BOA", "candidaturas_2026.rds"))
    d
}


# --- Convocatorias históricas del BOE que no salen del buscador
# (regla:listas-historico-v1) ---------------
# 2000: página txt.php del BOE (HTML con las mismas clases que el XML).
# 1982-1993 y 2004: solo PDF (texto en tres columnas;
# .listas_pdf_parrafos()). El PDF de /boe/dias/… y la página txt.php no están
# vedados por el robots.txt del BOE (sí lo están
# /diario_boe/xml.php y /datos/pdfs/). Pausa de 3 s, User-Agent del proyecto.
# Añade las filas a candidaturas.rds
# (copia previa en el scratchpad) sin tocar las que ya hay.
.LISTAS_HIST <- data.frame(
    id = c("BOE-A-2000-3083", "BOE-A-2004-2970"),
    fecha = c("2000-02-15", "2004-02-17"), formato = c("html", "pdf"),
    pdf = c(NA, "2004/02/17/pdfs/A07478-07566.pdf"),
    titulo = c(
        paste0(
            "Candidaturas proclamadas para las elecciones ",
            "al Congreso de los Diputados y al Senado, ",
            "convocadas por Real Decreto 64/2000, ", "de 17 de enero."
        ),
        paste0(
            "Candidaturas proclamadas para las elecciones ",
            "al Congreso de los Diputados y al Senado, ",
            "convocadas por Real Decreto 100/2004, ", "de 19 de enero."
        )
    ),
    stringsAsFactors = FALSE
)

listas_cargar_historicas <- function(
        dir = "fuentes/VINCULOS", ids = .LISTAS_HIST$id, registrar = TRUE
) {
    cache <- file.path(dir, "BOE", "candidaturas.rds")
    d0 <- readRDS(cache)
    nuevos <- list()
    docs <- list()
    for (id in intersect(ids, .LISTAS_HIST$id)) {
        h <- .LISTAS_HIST[.LISTAS_HIST$id == id, ]
        a <- substr(id, 7, 10)
        if (h$formato == "html") {
            ruta <- .vin_boe_txt(id, dir)
            x <- xml2::read_html(ruta)
            pp <- xml2::xml_find_all(x, "//p")
            doc <- list(
                id = id, titulo = h$titulo, fecha = h$fecha,
                parrafos = xml2::xml_text(pp),
                clases = xml2::xml_attr(pp, "class")
            )
        } else {
            ruta <- file.path(dir, "BOE", "pdf", paste0(id, ".pdf"))
            if (!file.exists(ruta)) {
                Sys.sleep(3)
                dir.create(
                    dirname(ruta), showWarnings = FALSE, recursive = TRUE
                )
                httr2::request(paste0("https://www.boe.es/boe/dias/", h$pdf)) |>
                    httr2::req_user_agent(.UA_PROYECTO) |>
                    httr2::req_timeout(300) |>
                    httr2::req_perform(path = ruta)
            }
            pp <- .listas_pdf_parrafos(ruta)
            doc <- list(
                # cabecera de candidatura = línea numerada que acaba en «)» o
                # «]» sin punto (los nombres de persona acaban en punto)
                id = id, titulo = h$titulo, fecha = h$fecha, parrafos = pp,
                clases = ifelse(
                    grepl("^[0-9]{1,3}\\.\\s+.+[\\)\\]]\\s*$", pp),
                    "centro_redonda", ""
                )
            )
        }
        nuevos[[id]] <- .vin_parsear_candidaturas(doc)
        nuevos[[id]]$junta <- sub(
            "^JUNTA ELECTORAL DE DE ", "JUNTA ELECTORAL DE ", nuevos[[id]]$junta
        )
        docs[[id]] <- data.frame(
            id = id, fecha = h$fecha, titulo = h$titulo, ruta = ruta,
            sha256 = digest::digest(file = ruta, algo = "sha256"),
            url = if (h$formato == "html") sprintf(
                "https://www.boe.es/diario_boe/txt.php?id=%s", id
            ) else paste0("https://www.boe.es/boe/dias/", h$pdf)
        )
        message(sprintf("HISTÓRICAS %s: %d filas", id, nrow(nuevos[[id]])))
    }
    if (registrar && length(docs)) {
        con <- db_conectar()
        on.exit(DBI::dbDisconnect(con), add = TRUE)
        for (z in docs) if (is.na(fuente_por_url(con, z$url)))
            alta_fuente(con, "documento_oficial", z$url,
                descubierto_via = "listas_cargar_historicas", titulo = z$titulo,
                fecha_publicacion = z$fecha, fecha_captura = .ahora(),
                sha256 = z$sha256, ruta_archivo = z$ruta,
                licencia = "BOE (reutilización con cita de la fuente)",
                notas = paste0(z$id, " · regla:listas-historico-v1")
            )
    }
    d1 <- do.call(rbind, nuevos)
    d1 <- d1[!d1$id %in% d0$id, , drop = FALSE]
    if (nrow(d1)) saveRDS(rbind(d0, d1[, names(d0)]), cache)
    invisible(d1)
}

# --- Exportación a la web -----------------------------------------------------

# Elecciones del archivo: clave, fecha de la votación (la del Real Decreto de
# convocatoria) y qué ids del BOE
.LISTAS_ELECCIONES <- data.frame(
    clave = c(
        "2026", "2023", "2019-11", "2019-04", "2016", "2015", "2011", "2008",
        "2004", "2000", "1996", "1993", "1989", "1986", "1982", "aragon-2026"
    ),
    voto = c(
        "2026-11-29", "2023-07-23", "2019-11-10", "2019-04-28", "2016-06-26",
        "2015-12-20", "2011-11-20", "2008-03-09", "2004-03-14", "2000-03-12",
        "1996-03-03",
        "1993-06-06", "1989-10-29", "1986-06-22", "1982-10-28", "2026-02-08"
    ),
    rd = c(
        "806/2026", "400/2023", "551/2019", "129/2019", "184/2016", "977/2015",
        "1329/2011", "33/2008", "100/2004", "64/2000", "1/1996",
        "534/1993", "1047/1989", "794/1986", "2057/1982", NA
    ),
    tipo = c(rep("generales", 15), "autonomicas"), ambito = c(
        rep("España", 15), "Aragón"
    ),
    camara = c(rep("CONGRESO", 15), "CORTES"), camara_nombre = c(
        rep("Congreso de los Diputados", 15), "Cortes de Aragón"
    ),
    esp_escanos = c(rep(350L, 15), 67L), esp_juntas = c(rep(52L, 15), 3L),
    stringsAsFactors = FALSE
)

.listas_sigla <- function(x) {
    m <- regmatches(
        x, regexec("\\(((?:[^()]|\\([^()]*\\))*)\\)\\s*$", x, perl = TRUE)
    )
    vapply(m, function(v) if (length(v) > 1) v[2] else NA_character_, "")
}
.listas_nombre_cand <- function(x) {
    n <- trimws(
        sub("\\s*\\(((?:[^()]|\\([^()]*\\))*)\\)\\s*$", "", x, perl = TRUE)
    )
    part <- c(
        "de", "del", "la", "las", "los", "el", "y", "e", "i", "per", "amb",
        "en", "con", "para", "por", "a", "al", "dels", "d"
    )
    vapply(n, function(s) {
        if (s != toupper(s)) return(s)
        w <- strsplit(tolower(s), " ", fixed = TRUE)[[1]]
        w <- ifelse(
            w %in% part & seq_along(w) > 1, w,
            paste0(toupper(substring(w, 1, 1)), substring(w, 2))
        )
        paste(w, collapse = " ")
    }, "", USE.NAMES = FALSE)
}

# Familias de partido (web/datos/familias.json) que casan con una candidatura
.listas_familias <- function(cand, fam) {
    sg <- .listas_sigla(cand)
    vapply(seq_along(cand), function(i) {
        piezas <- unique(c(
            cand[i], sg[i],
            strsplit(ifelse(is.na(sg[i]), "", sg[i]), "[-/,+ ()]+")[[1]]
        ))
        piezas <- piezas[nzchar(piezas) & !is.na(piezas)]
        h <- vapply(
            fam$patron, function(p) any(grepl(p, piezas, perl = TRUE)), NA
        )
        paste(fam$familia[h], collapse = "|")
    }, "")
}

# Clave de comparación: sin tildes ni signos y sin el conector catalán «i» entre
# apellidos
# (solo desde la tercera palabra: no se toca en los nombres de pila).
# Quita el conector catalán « i » entre apellidos (desde la tercera palabra)
# conservando el resto del texto
.listas_sin_conector <- function(x) {
    vapply(strsplit(x, " ", fixed = TRUE), function(w) {
        if (anyNA(w)) return(NA_character_)
        i <- which(
            tolower(w) == "i" &
            seq_along(w) >= 3 &
            seq_along(w) < length(w)
        )
        paste(if (length(i)) w[-i] else w, collapse = " ")
    }, "", USE.NAMES = FALSE)
}
.listas_clave <- function(x) {
    k <- .vin_norm(x)
    vapply(strsplit(k, " ", fixed = TRUE), function(w) {
        if (anyNA(w)) return(NA_character_)
        i <- which(w == "i" & seq_along(w) >= 3 & seq_along(w) < length(w))
        paste(if (length(i)) w[-i] else w, collapse = " ")
    }, "", USE.NAMES = FALSE)
}

#' Exporta las listas electorales a la web
#'
#' Une las convocatorias archivadas del BOE (las anteriores de
#' `fuentes/VINCULOS/BOE/candidaturas.rds`, la de 2026 de
#' `candidaturas_2026.rds`) y las enlaza con las fichas de VERDAD (regla en la
#' cabecera). Escribe `web/datos/listas/indice.json`, `<clave>.json` por
#' convocatoria y `personas_2026.json` (persona → su puesto en 2026).
#' @export
listas_exportar <- function(dir = "fuentes/VINCULOS", web = "web") {
    sal <- file.path(web, "datos", "listas")
    dir.create(sal, showWarnings = FALSE, recursive = TRUE)
    ine <- .vin_ine(dir)
    fam <- jsonlite::fromJSON(file.path(web, "datos", "familias.json"))
    pers <- jsonlite::fromJSON(file.path(web, "datos", "personas.json"))
    # --- unir convocatorias ---------------------------------------------------
    ant <- readRDS(file.path(dir, "BOE", "candidaturas.rds"))
    ant <- ant[grepl("Congreso de los Diputados y al Senado", ant$titulo), ]
    gen <- .LISTAS_ELECCIONES[!is.na(.LISTAS_ELECCIONES$rd), ]
    ant$clave <- vapply(
        ant$titulo,
        function(t) gen$clave[match(
            TRUE, vapply(gen$rd, function(r) grepl(r, t, fixed = TRUE), NA)
        )],
        ""
    )
    ant <- ant[nzchar(ant$clave) & !is.na(ant$clave), ]
    ant$camara <- ifelse(grepl("SENADO", ant$camara), "SENADO", "CONGRESO")
    ant$n_cand <- NA_integer_
    ant$titular_de <- NA_integer_
    ant$prov <- .listas_provincia(ant$junta)
    # número de la candidatura por orden de aparición en su Junta y cámara;
    # titular de cada suplente del Senado
    for (k in unique(paste(ant$clave, ant$prov, ant$camara))) {
        i <- which(paste(ant$clave, ant$prov, ant$camara) == k)
        ant$n_cand[i] <- match(ant$candidatura[i], unique(ant$candidatura[i]))
        if (ant$camara[i[1]] == "SENADO") {
            ult <- NA_integer_
            for (r in i) {
                if (!ant$suplente[r]) ult <- ant$orden[r] else ant$titular_de[
                    r
                ] <- ult
            }
        }
    }
    n26 <- readRDS(file.path(dir, "BOE", "candidaturas_2026.rds"))
    n26$clave <- "2026"
    n26$prov <- .listas_provincia(n26$junta)
    cols <- c(
        "clave", "id", "prov", "camara", "n_cand", "candidatura", "orden",
        "suplente", "nombre", "titular_de"
    )
    # autonómicas (BOA): lo que haya archivado; sin el rds, solo generales
    fa <- file.path(dir, "BOA", "candidaturas_2026.rds")
    ara <- if (file.exists(fa)) readRDS(fa) else NULL
    if (!is.null(ara)) {
        ara$clave <- "aragon-2026"
        ara$prov <- .listas_provincia(ara$junta)
    }
    d <- rbind(ant[, cols], n26[, cols], if (!is.null(ara)) ara[, cols])
    stopifnot(!anyNA(d$prov))
    d$fecha_clave <- .LISTAS_ELECCIONES$voto[
        match(d$clave, .LISTAS_ELECCIONES$clave)
    ]
    d$tipo <- .LISTAS_ELECCIONES$tipo[match(d$clave, .LISTAS_ELECCIONES$clave)]
    d$fam <- NA_character_
    uc <- unique(d$candidatura)
    mk <- .lm_marca(uc, fam)
    ix <- match(d$candidatura, uc)
    # familias de familias.csv (compatibilidad de los enlaces)
    d$fam <- mk$familias_modelo[ix]
    d$marca <- mk$marca[ix]
    d$fl <- mk$familia_listas[ix] # regla:listas-marcas-v1 (modelo/listas/)
    col_fl <- stats::setNames(fam$color, fam$familia)
    col_fl[["Frente Amplio"]] <- "#c9348a"
    d$key <- .listas_clave(d$nombre)
    # --- personas de VERDAD: partidos y cargos --------------------------------
    message("LISTAS: leyendo ", nrow(pers), " fichas")
    info <- lapply(pers$id, function(id) {
        f <- tryCatch(
            jsonlite::fromJSON(
                file.path(web, "datos", "p", paste0(id, ".json"))
            ),
            error = function(e) NULL
        )
        if (is.null(f)) return(NULL)
        cg <- f$cargos
        cg <- if (is.data.frame(cg) && nrow(cg)) cg[
            cg$tipo %in% c(
                "diputado", "senador", "gobierno", "ministro", "alto_cargo"
            ), ,
            drop = FALSE
        ] else NULL
        list(
            fams = if (is.data.frame(f$partidos)) unique(
                stats::na.omit(f$partidos$familia)
            ) else character(),
            desde = if (!is.null(cg) && nrow(cg)) as.Date(
                cg$desde
            ) else as.Date(character()),
            hasta = if (!is.null(cg) && nrow(cg)) as.Date(
                ifelse(is.na(cg$hasta), format(Sys.Date()), cg$hasta)
            ) else as.Date(character()),
            prov = if (!is.null(cg) && nrow(cg)) .listas_provincia(sub(
                "^.*·\\s*", "", ifelse(is.na(cg$detalle), "", cg$detalle)
            )) else character()
        )
    })
    names(info) <- pers$id
    pers$key <- .listas_clave(pers$nombre)
    ntok <- function(x) lengths(strsplit(x, " ", fixed = TRUE))
    # --- candidaturas anteriores: (clave nombre, provincia, familia) por
    # convocatoria ---
    # (solo las generales sirven de prueba: las autonómicas no alteran los
    # enlaces de las generales)
    previo <- unique(d[
        !is.na(d$nombre) & d$tipo == "generales",
        c("key", "prov", "fam", "clave")
    ])
    en_otra <- function(key, prov, fam, clave) {
        p <- previo[
            previo$key == key & previo$prov == prov & previo$clave != clave &
            nzchar(previo$fam), , drop = FALSE
        ]
        if (!nrow(p) || !nzchar(fam)) return(FALSE)
        any(
            vapply(
                strsplit(p$fam, "|", fixed = TRUE), function(f) any(
                    f %in%
                    strsplit(fam, "|", fixed = TRUE)[[1]]
                ),
                NA
            )
        )
    }
    # índices de coincidencia
    cuenta_pers <- table(pers$key)
    cuenta_conv <- table(paste(d$clave, d$key)[!is.na(d$nombre)])
    d$p <- NA_character_
    d$pid <- NA_character_
    d$q <- NA_character_
    d$motivo <- NA_character_
    d$regla <- NA_character_
    primer_ult2 <- function(k) {
        w <- strsplit(k, " ", fixed = TRUE)
        vapply(
            w,
            function(v) if (length(v) >= 3) paste(
                v[1], v[length(v) - 1], v[length(v)]
            ) else NA_character_,
            ""
        )
    }
    pers$k3 <- primer_ult2(pers$key)
    d$k3 <- primer_ult2(d$key)
    cand_idx <- which(!is.na(d$nombre) & ntok(d$key) >= 3 & d$key %in% pers$key)
    for (r in cand_idx) {
        j <- which(pers$key == d$key[r])
        # dos fichas que solo se distinguen por la «i» («Pere Macias Arau» y
        # «Pere Macias i Arau»): vale la que se escribe igual
        if (length(j) > 1) {
            j0 <- which(.vin_norm(pers$nombre) == .vin_norm(d$nombre[r]))
            if (length(j0) == 1) j <- j0
        }
        if (length(j) != 1 || cuenta_conv[paste(d$clave[r], d$key[r])] > 1) {
            if (length(j) >= 1) d$q[r] <- pers$nombre[j[1]]
            next
        }
        inf <- info[[pers$id[j]]]
        fc <- strsplit(d$fam[r], "|", fixed = TRUE)[[1]]
        fecha <- as.Date(d$fecha_clave[r])
        cerca <- if (length(
            inf$desde
        )) inf$desde <= fecha + 365 * 5 & inf$hasta >= fecha - 365 *
            5 else logical()
        rar <- .vin_homonimos(.listas_sin_conector(d$nombre[r]), ine) < 1
        mot <- if (rar) "nombre poco frecuente (INE &lt; 1)"
        else if (any(cerca) && length(fc) && any(
            fc %in%
            inf$fams
        )) "mismo partido y escaño en esos años"
        else if (any(cerca & inf$prov == d$prov[
            r
        ], na.rm = TRUE)) "escaño por esta provincia en esos años"
        else if (
                length(fc) &&
                any(fc %in% inf$fams) &&
                en_otra(d$key[r], d$prov[r], d$fam[r], d$clave[r])
        ) "candidatura anterior en la misma provincia y partido"
        else NA_character_
        if (!is.na(mot)) {
            d$p[r] <- pers$nombre[j]
            d$pid[r] <- pers$id[j]
            d$motivo[r] <- sub("&lt;", "<", mot, fixed = TRUE)
            d$regla[r] <- "listas-ficha-v1"
        } else d$q[r] <- pers$nombre[j]
    }
    # --- regla:listas-ficha-v2 (cabecera): nombre abreviado o ampliado, mismo
    # nombre fuera de la ventana de años ---
    subsec <- function(a, b) {
        i <- 1
        for (w in b) if (i <= length(a) && w == a[i]) i <- i + 1
        i > length(a)
    } # a ⊂ b en orden
    tk_p <- strsplit(pers$key, " ", fixed = TRUE)
    tk_d <- strsplit(ifelse(is.na(d$key), "", d$key), " ", fixed = TRUE)
    ap2 <- function(tk) vapply(
        tk,
        function(v) if (length(v) >= 3) paste(v[length(v) - 1], v[length(
            v
        )]) else NA_character_,
        ""
    )
    pers$ap2 <- ap2(tk_p)
    d$ap2 <- ap2(tk_d)
    por_ap2 <- split(seq_len(nrow(pers)), pers$ap2)
    # personas de VERDAD con los dos apellidos finales iguales y un nombre
    # contenido en el otro (≥ 3 palabras)
    estructura <- function(r) {
        j <- por_ap2[[d$ap2[r]]]
        if (is.null(j)) return(integer())
        a <- tk_d[[r]]
        j[vapply(j, function(z) {
            b <- tk_p[[z]]
            min(length(a), length(b)) >= 3 && (subsec(a, b) || subsec(b, a))
        }, NA)]
    }
    v2_r <- which(!is.na(d$nombre) & !is.na(d$ap2) & d$ap2 %in% pers$ap2)
    est <- lapply(v2_r, estructura)
    names(est) <- v2_r
    # cuántas candidaturas de cada convocatoria apuntan a cada persona
    # (incluidas las ya enlazadas por la v1)
    apunta <- table(unlist(lapply(
        seq_along(v2_r), function(i) paste(d$clave[v2_r[i]], est[[i]])
    )))
    for (i in seq_along(v2_r)) {
        r <- v2_r[i]
        j <- est[[i]]
        if (!is.na(d$p[r]) || length(j) == 0) next
        if (length(j) != 1) next # varias fichas posibles: ambiguo
        # otra candidatura de la convocatoria apunta a la misma ficha
        if (apunta[paste(d$clave[r], j)] != 1) next
        inf <- info[[pers$id[j]]]
        fc <- strsplit(d$fam[r], "|", fixed = TRUE)[[1]]
        part_ok <- length(fc) > 0 && any(fc %in% inf$fams)
        prov_ok <- d$prov[r] %in% stats::na.omit(inf$prov)
        # salvaguarda (añadida a la v2): el partido solo, o la provincia sin el
        # partido, no bastan para un nombre corriente
        # («José Manuel Rodríguez González»): ahí se exige además que el nombre
        # sea poco frecuente (INE < 3 personas esperadas)
        poco <- (part_ok || prov_ok) && .vin_homonimos(
            .listas_sin_conector(d$nombre[r]), ine
        ) < 3
        mot <- if (
                prov_ok &&
                part_ok
        ) "escaño por esta provincia y mismo partido (en cualquier año)"
        else if (
                prov_ok &&
                poco
        ) paste0(
            "escaño por esta provincia (en cualquier ",
            "año) y nombre poco frecuente (INE < ", "3)"
        )
        else if (
                part_ok &&
                poco
        )
            paste0("mismo partido (en cualquier año) y nombre poco frecuente ",
                    "(INE < 3)") else NA_character_
        if (is.na(mot)) {
            d$q[r] <- pers$nombre[j]
            next
        } # estructura segura pero sin partido ni provincia: posible
        exacto <- identical(tk_d[[r]], tk_p[[j]])
        d$p[r] <- pers$nombre[j]
        d$pid[r] <- pers$id[j]
        d$regla[r] <- "listas-ficha-v2"
        d$motivo[r] <- if (exacto) paste0("mismo nombre y apellidos; ", mot)
        else paste0(
            "nombre más corto o más largo que el de la ficha («",
            pers$nombre[j], "»), mismos apellidos finales; ", mot
        )
    }
    # estructura segura pero con varias candidaturas o fichas: «posible», sin
    # enlace
    for (i in seq_along(v2_r)) {
        r <- v2_r[i]
        j <- est[[i]]
        if (is.na(d$p[r]) && is.na(d$q[r]) && length(j) == 1) d$q[
            r
        ] <- pers$nombre[j]
    }
    # «posible»: primer nombre y dos últimos apellidos iguales, sin enlace
    sin_ligar <- which(
        is.na(d$p) &
        is.na(d$q) &
        !is.na(d$k3) &
        d$k3 %in% pers$k3
    )
    for (r in sin_ligar) {
        j <- which(pers$k3 == d$k3[r])
        a <- strsplit(d$key[r], " ")[[1]]
        j <- j[vapply(j, function(z) {
            b <- strsplit(pers$key[z], " ")[[1]]
            subsec(a, b) || subsec(b, a)
        }, NA)]
        if (length(j) == 1) d$q[r] <- pers$nombre[j]
    }
    # --- regla:listas-ficha-v3: electos y cargos dados de alta por
    # verdad (regla:altas-electos-v1) con el
    # identificador `candidato_2026` (= id de candidatos.json). Se enlaza por
    # ese id + provincia + cámara + nombre, no solo por el nombre.
    fc <- file.path(web, "datos", "candidatos.json")
    if (file.exists(fc)) {
        con <- db_conectar()
        on.exit(DBI::dbDisconnect(con), add = TRUE)
        ids <- DBI::dbGetQuery(
            con,
            paste0(
                "SELECT i.valor AS cid, e.id AS ente_id, ",
                "e.nombre FROM ente_identificador ",
                "i JOIN ente e ON e.id = i.ente_id ",
                "WHERE i.sistema = 'candidato_2026'"
            )
        )
        cj <- jsonlite::fromJSON(fc, simplifyVector = FALSE)$personas
        cj_id <- vapply(cj, function(z) z$id, "")
        for (i in seq_len(nrow(ids))) {
            z <- cj[[match(ids$cid[i], cj_id)]]
            if (is.null(z)) next
            for (a in Filter(
                function(a) identical(a$eleccion, "2026"), z$candidaturas
            )) {
                r <- which(
                    d$clave == "2026" &
                    d$prov == a$provincia &
                    tolower(d$camara) == a$camara &
                    !is.na(d$nombre) &
                    d$key == .listas_clave(z$nombre) & is.na(d$p)
                )
                if (length(r) > 1) r <- r[
                    d$orden[r] %in% a$orden &
                    d$suplente[r] %in% a$suplente
                ]
                if (length(r) != 1) next
                d$p[r] <- ids$nombre[i]
                d$pid[r] <- ids$ente_id[i]
                d$regla[r] <- "listas-ficha-v3"
                d$q[r] <- NA_character_
                d$motivo[
                    r
                ] <- paste0(
                    "identificador candidato_2026 del ",
                    "alta de electos (regla:altas-electos-v1), ",
                    "misma provincia, cámara y nombre"
                )
            }
        }
    }
    # --- regla:listas-ficha-v4:
    # identificador oficial de cargo (pe_mep, congreso_diputado,
    # senado_senador) + nombre EXACTO con la lista (nombre y dos apellidos),
    # aunque el nombre sea frecuente. Sigue exigiendo una sola ficha
    # con ese nombre y que el nombre no se repita en otra lista de la
    # convocatoria (cuenta_conv). Antes, la v1 pedía nombre raro (INE) o
    # partido/provincia.
    {
        con4 <- db_conectar()
        on.exit(DBI::dbDisconnect(con4), add = TRUE)
        of <- unique(DBI::dbGetQuery(
            con4,
            paste0(
                "SELECT DISTINCT ente_id FROM ente_identificador ",
                "WHERE sistema IN ",
                "('pe_mep','congreso_diputado','senado_senador')"
            )
        )$ente_id)
        r4 <- which(
            is.na(d$p) &
            !is.na(d$nombre) &
            ntok(d$key) >= 3 &
            d$key %in% pers$key
        )
        for (r in r4) {
            j <- which(pers$key == d$key[r])
            if (length(j) != 1 || !(pers$id[j] %in% of)) next
            if (cuenta_conv[paste(d$clave[r], d$key[r])] > 1) next
            # ya enlazada desde otra candidatura de la convocatoria
            if (any(d$pid[!is.na(d$pid) & d$clave == d$clave[r]] == pers$id[
                j
            ])) next
            d$p[r] <- pers$nombre[j]
            d$pid[r] <- pers$id[j]
            d$q[r] <- NA_character_
            d$regla[r] <- "listas-ficha-v4"
            d$motivo[
                r
            ] <- paste0(
                "identificador oficial de cargo (PE/Congreso/Senado) ",
                "y nombre exacto con la lista (regla:listas-ficha-v4)"
            )
        }
    }
    # --- una convocatoria por archivo -----------------------------------------
    cand_json <- function(x) {
        x <- x[order(x$n_cand), ]
        lapply(split(x, x$n_cand), function(g) {
            tit <- g[!g$suplente & !is.na(g$nombre), ]
            sup <- g[g$suplente & !is.na(g$nombre), ]
            per <- function(z) lapply(seq_len(nrow(z)), function(i)
                c(
                    list(o = z$orden[i], n = z$nombre[i]), if (!is.na(z$p[
                        i
                    ])) list(p = z$p[i]), if (is.na(z$p[i]) && !is.na(z$q[
                        i
                    ])) list(q = z$q[i]),
                    if (!is.na(z$titular_de[i])) list(t = z$titular_de[i])
                ))
            f <- strsplit(g$fam[1], "|", fixed = TRUE)[[1]]
            c <- list(
                n = g$n_cand[1], c = .lm_titulo(g$candidatura[
                    1
                ]), s = .listas_sigla(g$candidatura[1]),
                col = if (
                        !is.na(g$marca[1]) ||
                        g$clave[1] %in% c("2026", "aragon-2026")
                ) {
                    z <- unname(col_fl[g$fl[1]])
                    if (is.na(z)) NULL else z
                } else if (length(f)) fam$color[match(f[
                    1
                ], fam$familia)] else NULL,
                f = if (length(f)) f[1] else NULL,
                m = if (
                        g$clave[1] %in% c("2026", "aragon-2026") &&
                        !is.na(g$marca[1])
                ) g$marca[1] else NULL,
                fl = if (
                        g$clave[1] %in% c("2026", "aragon-2026") &&
                        nzchar(g$fl[1])
                ) g$fl[1] else NULL,
                t = per(tit), u = per(sup)
            )
            if (!nrow(tit) && !nrow(sup)) c$np <- TRUE
            c[!vapply(c, is.null, NA)]
        }) |> unname()
    }
    # medida frente a opendata del Congreso (listas_calidad(),
    # R/listas_calidad.R)
    fq <- "modelo/fuentes/listas_ocr_calidad.csv"
    q_ocr <- if (file.exists(fq)) utils::read.csv(
        fq, stringsAsFactors = FALSE, colClasses = c(clave = "character")
    ) else NULL
    fl <- "modelo/legislaturas/elecciones_generales.csv"
    lg <- if (file.exists(fl)) utils::read.csv(
        fl, stringsAsFactors = FALSE
    ) else NULL
    ind <- list()
    personas26 <- list()
    personas_aut <- list()
    for (e in .LISTAS_ELECCIONES$clave) {
        x <- d[d$clave == e, ]
        if (!nrow(x)) next
        el <- .LISTAS_ELECCIONES[.LISTAS_ELECCIONES$clave == e, ]
        cam_pri <- el$camara # CONGRESO (generales) o CORTES (autonómicas)
        provs <- .LISTAS_PROV[.LISTAS_PROV %in% x$prov]
        pj <- lapply(provs, function(pr) {
            xc <- x[x$prov == pr & x$camara == cam_pri, ]
            xs <- x[x$prov == pr & x$camara == "SENADO", ]
            it <- list(
                p = pr,
                escanos = if (nrow(xc)) max(tapply(
                    !xc$suplente & !is.na(xc$nombre), xc$candidatura, sum
                )) else NULL
            )
            it[[tolower(cam_pri)]] <- if (nrow(xc)) cand_json(xc)
            it$senado <- if (nrow(xs)) cand_json(xs)
            it[!vapply(it, is.null, NA)]
        })
        doc <- list(
            clave = e, voto = x$fecha_clave[1], boe = unique(x$id),
            provincias = pj
        )
        jsonlite::write_json(
            doc, file.path(sal, paste0(e, ".json")), auto_unbox = TRUE,
            null = "null", na = "null", digits = NA
        )
        n <- !is.na(x$nombre)
        xc <- x[x$camara == cam_pri & !x$suplente & n, ]
        tc <- stats::aggregate(nombre ~ prov + candidatura, xc, length)
        moda <- tapply(
            tc$nombre, tc$prov,
            function(v) as.numeric(names(sort(table(v), TRUE))[1])
        )
        ind[[length(ind) + 1]] <- list(
            clave = e, voto = x$fecha_clave[1], boe = unique(x$id),
            candidaturas = nrow(unique(x[, c(
                "prov", "camara", "candidatura"
            )])), personas = sum(n), titulares = sum(n & !x$suplente),
            suplentes = sum(n & x$suplente), escanos = sum(
                moda
            ), juntas = length(unique(x$prov)), listas_completas = mean(
                tc$nombre ==
                moda[tc$prov]
            ),
            nombres_distintos = length(unique(x$key[n])), enlazadas = sum(
                !is.na(x$p)
            ), posibles = sum(is.na(x$p) & !is.na(x$q)),
            enlazadas_v2 = sum(x$regla %in% "listas-ficha-v2"), tipo = el$tipo,
            ambito = el$ambito, camara = el$camara_nombre,
            esp_escanos = el$esp_escanos, esp_juntas = el$esp_juntas,
            leg = if (!is.null(lg)) lg$leg[match(el$voto, lg$voto)] else NULL,
            ocr = if (
                    any(x$id %in% .LISTAS_OCR$id) &&
                    !is.null(q_ocr) &&
                    e %in% q_ocr$clave
            )
            as.list(q_ocr[
                q_ocr$clave == e,
                c(
                    "acierto", "cobertura", "ok", "mal", "no_localizados",
                    "diputados", "medido"
                )
            ]) else NULL,
            fuentes = if (el$tipo == "autonomicas") lapply(
                unique(x$id),
                function(i) {
                    f <- attr(ara, "documentos")
                    k <- match(i, f$id)
                    list(id = i, url = if (!is.na(k)) f$url[k])
                }
            )
        )
        if (e == "2026") {
            y <- x[!is.na(x$pid), ]
            personas26 <- lapply(seq_len(nrow(y)), function(i) list(
                prov = y$prov[i], cam = tolower(substr(y$camara[i], 1, 3)) |> (
                    \(z) if (z == "con") "congreso" else "senado"
                )(),
                orden = y$orden[i], suplente = y$suplente[
                    i
                ], c = .listas_nombre_cand(y$candidatura[i]), s = .listas_sigla(
                    y$candidatura[i]
                ),
                nombre = y$nombre[i], motivo = y$motivo[i], regla = y$regla[
                    i
                ], t = if (!is.na(y$titular_de[i])) y$titular_de[i]
            ))
            names(personas26) <- y$pid
        }
        # persona → su puesto en cada convocatoria autonómica (chapa o línea de
        # trayectoria)
        if (el$tipo == "autonomicas") {
            y <- x[!is.na(x$pid), ]
            for (i in seq_len(nrow(y)))
                personas_aut[[y$pid[i]]] <- c(personas_aut[[y$pid[
                    i
                ]]], list(list(
                    e = e, voto = el$voto, ambito = el$ambito, cam = tolower(
                        el$camara
                    ),
                    prov = y$prov[i], orden = y$orden[i], suplente = y$suplente[
                        i
                    ], c = .listas_nombre_cand(y$candidatura[
                        i
                    ]), s = .listas_sigla(y$candidatura[i]),
                    nombre = y$nombre[i], motivo = y$motivo[i], regla = y$regla[
                        i
                    ]
                )))
        }
    }
    docs <- attr(n26, "documentos")
    out <- list(
        generado = format(
            Sys.time(), "%Y-%m-%d %H:%M"
        ), elecciones = ind, provincias = .LISTAS_PROV,
        fuente_2026 = if (!is.null(docs)) lapply(
            seq_len(nrow(docs)),
            function(i) list(
                id = docs$id[i], fecha = docs$fecha[i], titulo = docs$titulo[i],
                sha256 = docs$sha256[i]
            )
        ),
        correcciones_2026 = attr(n26, "registro")
    )
    jsonlite::write_json(
        out, file.path(sal, "indice.json"), auto_unbox = TRUE, null = "null",
        na = "null", digits = NA, pretty = TRUE
    )
    jsonlite::write_json(
        personas26, file.path(sal, "personas_2026.json"), auto_unbox = TRUE,
        null = "null", na = "null"
    )
    jsonlite::write_json(
        personas_aut, file.path(sal, "personas_autonomicas.json"),
        auto_unbox = TRUE, null = "null", na = "null"
    )
    # legislatura de cada convocatoria
    # (modelo/legislaturas/elecciones_generales.csv), para el selector
    if (!is.null(lg)) jsonlite::write_json(
        lg[, c("voto", "leg", "tipo")], file.path(sal, "legislaturas.json")
    )
    # historial entre convocatorias, electos (regla:listas-electo-v1) y ficha
    # mínima (regla:listas-historial-v1):
    # reescribe las marcas e/h/pr de estos mismos JSON y escribe
    # datos/listas/h/*.json (idempotente; solo lee la base;
    # R/listas_historial.R)
    tryCatch(
        listas_historial(web),
        error = function(e) warning("listas_historial(): ", conditionMessage(e))
    )
    # senadores electos provisionales del 29-N (e = 3; R/senado_prensa.R)
    tryCatch(
        senado_prensa_listas(web),
        error = function(e) warning("senado_prensa_listas(): ", conditionMessage(e))
    )
    invisible(list(d = d, ind = ind))
}
