# =============================================================================
# trayectoria.R  —  Trayectoria a partir de la biografía oficial del Congreso
#
# La biografía es texto libre de la fuente primaria. Aquí solo se trocea en
# fragmentos literales, se leen los años que el propio texto cita y se asigna
# un ámbito con reglas fijas y editables (modelo/trayectoria/reglas.csv):
# la primera regla, por `orden`, cuyo patrón casa decide. Sin modelos de
# lenguaje: el mismo texto y las mismas reglas dan siempre el mismo resultado.
#
# API pública:
#   trayectoria_reglas(), trayectoria_clasificar(), trayectoria_anios()
#   congreso_cargar_trayectoria(), senado_cargar_trayectoria(),
#   trayectoria_reclasificar()
#   trayectoria_resumen()
# =============================================================================

#' Leer las reglas de clasificación de la trayectoria
#' @param ruta Ruta de `reglas.csv` (`orden`, `ambito`, `patron`, `nota`).
#' @export
trayectoria_reglas <- function(ruta) {
    r <- utils::read.csv(ruta, encoding = "UTF-8", stringsAsFactors = FALSE)
    stopifnot(all(c("orden", "ambito", "patron") %in% names(r)),
        !anyDuplicated(r$orden))
    r[order(r$orden), ]
}

# Biografía → fragmentos. El Congreso separa las entradas con punto y varios
# espacios, saltos de línea, punto seguido de mayúscula o, sin punto, tras el
# paréntesis de los años: "Asesor (1992-1999) Concejal (1999-2009)".
# No corta tras un tratamiento abreviado («Excma. Diputación»).
.bio_fragmentos <- function(x) {
    if (is.na(x) || !nzchar(trimws(x))) return(character())
    s <- trimws(unlist(strsplit(gsub("\r", "", x),
        paste0("\\.\\s{2,}|\\n+|\\s{3,}|(?<!\\bExcm[oa])(?<!\\bIlm[oa])(?<!\\b",
                "Sra)(?<!\\bSr)(?<!\\bDra)(?<!\\bDr)(?<!\\bAyto)(?<!\\bDña)(?<",
                "!\\bAvda)\\.\\s+(?=[A-ZÁÉÍÓÚÑ¿¡\"«])|",
                "(?<=\\))\\s+(?=[A-ZÁÉÍÓÚÑ])"), perl = TRUE)))
    s <- gsub("\\s+", " ", sub("\\.$", "", s))
    s <- unlist(lapply(s, .bio_cortar_cabeceras))
    # dos hechos en una frase: «Es Licenciado en Derecho … y aprobó las
    # oposiciones para registrador…» → formación y profesión por separado
    s <- trimws(unlist(strsplit(s, .BIO_Y_VERBO, perl = TRUE)))
    s[nchar(s) > 2]
}
.BIO_Y_VERBO <-
    paste0(",?\\s+y\\s+(?=(aprob[óo]|obtuvo|ingres[óo]|ejerci[óo]|trabaj[óo]|",
            "ha ejercido|ha trabajado|trabaja|ejerce)(?!\\p{L}))")

# «Es Licenciado…», «Fue Profesor…», «Actualmente cursando…»: el verbo o el
# adverbio de arranque no cuentan para las reglas, que miran el comienzo de la
# entrada
.bio_sin_copula <- function(x) {
    x <- sub("^(?i:actualmente|en la actualidad|hoy),?\\s+", "", x, perl = TRUE)
    # primera persona (biografías del Senado, que redacta cada senador):
    # «Soy licenciada…», «He sido Gerente…», «FUI directora…»
    x <-
        sub(paste0("^(?i:soy|fui|he sido|he trabajado como|trabaj[óoé] ",
            "como|ejerzo como|ejerc[íi] como)\\s+"), "", x, perl = TRUE)
    sub("^(?i:es|fue|era)\\s+(?=\\p{Lu})", "", x, perl = TRUE)
}

# Entradas pegadas sin separador: «Funcionaria Ex Alcaldesa de Bande»,
# «Arquitecta Concejala del Ayuntamiento de Marbella». Se corta antes de una
# cabecera de cargo o profesión con mayúscula, salvo tras artículos,
# preposiciones, verbos («fue», «nombrado») o nombres que la llevan dentro
# («Grupo Parlamentario», «Comité Asesor»), y no si el trozo empieza por un
# verbo o adverbio («Ha sido Presidente…», «Desde 1992 es…»).
.BIO_CABECERA <-
    paste0("^(Ex|Alcalde|Alcaldesa|Concejal|Concejala|Diputad[oa]|Senador|",
           "Senadora|Secretari[oa]|Portavoz|",
        "Presidente|Presidenta|Vicepresident[ea]|Consejer[oa]|Autor|Autora|",
        "Jugador|Jugadora|Profesor|Profesora|",
        "Funcionari[oa]|Licenciad[oa]|Graduad[oa]|Miembro|Abogad[oa]|",
        "Periodista|Delegad[oa]|Director|Directora|",
        "Coordinador|Coordinadora|Militante|Afiliad[oa]|Teniente|",
        "Eurodiputad[oa]|Ministr[oa]|Asesor|Asesora|",
        "Doctor|Doctora|Diplomad[oa]|Empresari[oa]|Jef[ea])$")
.BIO_NO_CORTE <- c("de", "del", "la", "el", "los", "las", "y", "e", "en",
    "como", "al", "a", "por", "para", "ex", "su", "sus",
    "cuyo", "cuya", "primer", "primera", "segundo", "segunda", "tercer",
    "tercera", "cuarto", "cuarta", "quinto",
    "general", "adjunto", "adjunta", "vice", "asimismo", "es", "fue", "sido",
    "ha", "era", "siendo", "elegido",
    "elegida", "reelegido", "reelegida", "nombrado", "nombrada", "designado",
    "designada", "actualmente",
    "ejerció", "ejerce", "resultó", "cesó", "legislatura", "legislaturas",
    "vocal", "centro", "grupo", "comité",
    "comite", "escuela", "asamblea", "consejo", "junta", "comisión", "comision",
    "colegio", "cámara", "camara",
    "ingeniero", "ingeniera", "doctor", "doctora")
.BIO_INICIO_VERBO <-
    paste0("^(Ha|Han|Es|Fue|Era|Ejerció|Desde|En|Entre|Actualmente|",
            "Reelegid[oa]|Elegid[oa]|Nombrad[oa]|Designad[oa])\\b")
.bio_cortar_cabeceras <- function(x) {
    if (grepl(.BIO_INICIO_VERBO, x, perl = TRUE)) return(x)
    w <- strsplit(x, " ", fixed = TRUE)[[1]]
    if (length(w) < 3) return(x)
    corte <- vapply(seq_along(w)[-1], function(i)
        grepl(.BIO_CABECERA, sub("[,;:]$", "", w[i]), perl = TRUE) &&
        grepl("^\\p{L}+$", w[i - 1], perl = TRUE) &&
        (w[i] == "Ex" || !grepl(.BIO_CABECERA, w[i - 1], perl = TRUE)) &&
        !tolower(w[i - 1]) %in% .BIO_NO_CORTE, NA)
    b <- which(corte) + 1
    if (!length(b)) return(x)
    ini <- c(1, b)
    fin <- c(b - 1, length(w))
    vapply(seq_along(ini), function(k) paste(w[ini[k]:fin[k]], collapse = " "),
        "")
}

#' Clasificar fragmentos por ámbito
#' @return data.frame `ambito`, `regla_orden` (NA si ninguna regla casa).
#' @export
trayectoria_clasificar <- function(textos, reglas) {
    ambito <- rep("sin_clasificar", length(textos))
    regla <- rep(NA_integer_, length(textos))
    # al revés: la de menor orden sobrescribe
    for (i in rev(seq_len(nrow(reglas)))) {
        m <- grepl(reglas$patron[i], .bio_sin_copula(textos), perl = TRUE,
            ignore.case = TRUE)
        ambito[m] <- reglas$ambito[i]
        regla[m] <- reglas$orden[i]
    }
    data.frame(ambito = ambito, regla_orden = regla, stringsAsFactors = FALSE)
}

#' Años citados en un fragmento
#'
#' Rangos "1983-1987", "2016-19", "entre 2004 y 2009", "de 2004 a 2009",
#' "desde 2000" / "2000-actualidad" / "1992 a actualidad" / "2019- en la
#' actualidad" (abierto hasta `fin`), décadas («los años noventa», aproximado) y
#' años sueltos "(1999)" o "2019". Devuelve "a-b;c-d" o NA.
#' @param fin Año con que se cierran los rangos abiertos.
#' @export
trayectoria_anios <- function(texto, fin) {
    a <- "((?:19|20)\\d\\d)"
    out <- character()
    resto <- texto
    # «entre 2004 y 2009», «de 2004 a 2009», «desde junio de 2004 hasta 2009»
    # y sin preposición delante si el nexo es «a», «al» o «hasta» («Consejero
    # comarcal 2011 a 2015»)
    rango <-
        paste0("(?i)(?:\\b(?:entre|de|desde)\\s+(?:(?:el\\s+)?\\w+\\s+de\\s+)?",
            a, "\\s+(?:y|a|al|hasta)\\s+(?:(?:el\\s+)?\\w+\\s+de\\s+)?", a,
            "\\b|\\b",
            a, "\\s+(?:a|al|hasta)\\s+", a, "\\b)")
    m <- regmatches(resto, gregexpr(rango, resto, perl = TRUE))[[1]]
    for (x in m) {
        p <- as.integer(regmatches(x, gregexpr("(19|20)\\d\\d", x))[[1]])
        if (p[2] >= p[1] && p[2] - p[1] < 60)
            out <- c(out, paste0(p[1], "-", p[2]))
    }
    resto <- gsub(rango, " ", resto, perl = TRUE)
    # «1983-1987», «2016-19», «2023-marzo 2026»
    guion <- paste0(a, "\\s*[-–/]\\s*(?:\\p{L}+\\s+(?:de\\s+)?)?(\\d{2,4})\\b")
    m <- regmatches(resto, gregexpr(guion, resto, perl = TRUE))[[1]]
    for (x in m) {
        p <- as.integer(regmatches(x, gregexpr("\\d+", x))[[1]])
        h <- if (p[2] < 100) p[1] %/% 100 * 100 + p[2] else p[2]
        if (h >= p[1] && h - p[1] < 60) out <- c(out, paste0(p[1], "-", h))
    }
    resto <- gsub(guion, " ", resto, perl = TRUE)
    # abiertos hasta `fin`: «desde 2000», «2000-actualidad», «1992 a
    # actualidad»,
    # «2019- EN LA ACTUALIDAD», «2011 hasta la actualidad»
    abierto <- paste0("(?i)(?:desde (?:el |\\w+ )*?)", a, "|", a,
        "(?:\\s*[-–]\\s*|\\s+(?:a|al|hasta)\\s+)(?:(?:en|a)\\s+)?(?:(?:la|",
        "el)\\s+)?",
        "(?:actualidad|actualmente|actual|hoy|presente)(?!\\p{L})")
    m <- regmatches(resto, gregexpr(abierto, resto, perl = TRUE))[[1]]
    for (x in m)
        out <- c(out,
            paste0(regmatches(x, regexpr("(19|20)\\d\\d", x)), "-", fin))
    resto <- gsub(abierto, " ", resto, perl = TRUE)
    # décadas (regla:anios-decada-v1; aproximado): «en los años
    # noventa» → 1990-1999
    dec <- c(cincuenta = 1950, sesenta = 1960, setenta = 1970, ochenta = 1980,
        noventa = 1990)
    m <- regmatches(resto,
        gregexpr(paste0("(?i)\\b(?:los a[ñn]os|la d[ée]cada de los) ",
            "(cincuenta|sesenta|setenta|ochenta|noventa)\\b"), resto,
            perl = TRUE))[[1]]
    for (x in m) { d0 <- dec[[tolower(sub("(?i)^.* ", "", x, perl = TRUE))]]
        out <- c(out, paste0(d0, "-", d0 + 9)) }
    m <- regmatches(resto,
        gregexpr(paste0("\\b", a, "\\b"), resto, perl = TRUE))[[1]]
    out <- c(out, if (length(m)) paste0(m, "-", m))
    if (!length(out)) NA_character_ else paste(unique(out), collapse = ";")
}

# "1983-1987;1990-1990" → años enteros
.anios_vector <- function(x) {
    x <- x[!is.na(x)]
    if (!length(x)) return(integer())
    r <- strsplit(unlist(strsplit(x, ";", fixed = TRUE)), "-", fixed = TRUE)
    # un tramo incompleto («1983-» o «-1990») no se cuenta
    r <- Filter(function(p) {
        length(p) == 2 && !anyNA(suppressWarnings(as.integer(p)))
    }, r)
    unique(unlist(lapply(r, function(p) {
        seq(as.integer(p[1]), as.integer(p[2]))
    })))
}

# Encabezados de fecha: la biografía pone a veces el periodo en una línea
# propia («1982-1987») y debajo lo que hizo en él. Esa línea no se publica
# como entrada: sus años pasan a las entradas siguientes que no citan años
# propios, hasta la primera que sí los cita o el siguiente encabezado.
.TRA_ENCABEZADO <-
    paste0("^\\(?((desde|de) ",
        ")?[0-9]{4}(\\s*[-\u2013/]\\s*([0-9]{2,4}|actualidad|hoy))?\\)?[.:]?$")
.tra_encabezados <- function(textos, anios) {
    cab <- grepl(.TRA_ENCABEZADO, trimws(textos), perl = TRUE,
        ignore.case = TRUE)
    act <- NA_character_
    for (i in seq_along(textos)) {
        if (cab[i]) act <- anios[i]
        else if (!is.na(anios[i])) act <- NA_character_
        else if (!is.na(act)) anios[i] <- act
    }
    list(quedan = !cab, anios = anios)
}

#' Aplicar la regla de encabezados de fecha a la trayectoria ya cargada
#' @export
trayectoria_encabezados <- function(con) {
    t <- DBI::dbGetQuery(con, "SELECT t.id, t.ente_id, t.fuente_id, t.orden,
            t.texto_literal, t.anios
        FROM trayectoria t
        JOIN fuente f ON f.id = t.fuente_id
        WHERE f.origen_id = 'congreso_opendata'
        ORDER BY t.ente_id, t.fuente_id, t.orden")
    fuera <- character()
    cambia <- 0L
    .transaccion(con, for (g in split(t, paste(t$ente_id, t$fuente_id))) {
        e <- .tra_encabezados(g$texto_literal, g$anios)
        fuera <- c(fuera, g$id[!e$quedan])
        k <- which(e$quedan & is.na(g$anios) & !is.na(e$anios))
        for (i in k)
            DBI::dbExecute(con, "UPDATE trayectoria SET anios = ? WHERE id = ?",
                params = list(e$anios[i], g$id[i]))
        cambia <- cambia + length(k)
    })
    if (length(fuera))
        DBI::dbExecute(con,
            sprintf("DELETE FROM trayectoria WHERE id IN (%s)",
                .lista_sql(fuera)))
    .historial(con, "trayectoria", "*", "encabezados",
        list(quitados = length(fuera), con_anios = cambia))
    message(sprintf(paste0("Trayectoria: %d encabezados de fecha quitados · ",
        "%d entradas reciben sus años"), length(fuera), cambia))
    invisible(cambia)
}

#' Cargar la trayectoria desde la biografía oficial
#'
#' Por cada persona toma la biografía del fichero más reciente en
#' `descargas` (el orden de las filas manda: la última gana) y sustituye su
#' trayectoria. Un apunte en historial por persona.
#' @param descargas Salida de [congreso_descargar_diputados()].
#' @param reglas Salida de [trayectoria_reglas()].
#' @export
congreso_cargar_trayectoria <- function(con, descargas, reglas) {
    previo <- .como_conector("congreso_opendata")
    on.exit(.restaurar_usuario(previo), add = TRUE)

    bios <- list()
    for (i in seq_len(nrow(descargas))) {
        d <- descargas[i, ]
        dip <- jsonlite::fromJSON(d$ruta, simplifyVector = TRUE)
        if (is.null(dip$BIOGRAFIA)) next
        fuente <- fuente_por_url(con, d$url)
        if (is.na(fuente))
            stop("Fuente no registrada (cargar antes los diputados): ", d$url)
        baja <- substr(vapply(dip$FECHABAJA %||% rep(NA, nrow(dip)),
            .congreso_iso, ""), 1, 4)
        for (j in which(!is.na(dip$BIOGRAFIA) & nzchar(trimws(dip$BIOGRAFIA))))
            bios[[dip$NOMBRE[j]]] <- list(texto = dip$BIOGRAFIA[j],
                fuente = fuente,
                fin = if (is.na(baja[j])) format(Sys.Date(), "%Y") else baja[j])
    }

    ids <- DBI::dbGetQuery(con,
        paste0("SELECT valor, ente_id FROM ente_identificador WHERE sistema = ",
            "'congreso_diputado'"))
    ente <- setNames(ids$ente_id, ids$valor)
    n <- 0L
    .transaccion(con, for (nom in names(bios)) {
        if (is.na(ente[nom])) next
        b <- bios[[nom]]
        f <- .bio_fragmentos(b$texto)
        if (!length(f)) next
        an <- vapply(f, trayectoria_anios, "", fin = b$fin, USE.NAMES = FALSE)
        e <- .tra_encabezados(f, an)
        f <- f[e$quedan]
        an <- e$anios[e$quedan]
        if (!length(f)) next
        cl <- trayectoria_clasificar(f, reglas)
        # solo lo que vino del Congreso: otras biografías oficiales (La Moncloa)
        # se quedan
        DBI::dbExecute(con, "DELETE
            FROM trayectoria
            WHERE ente_id = ? AND fuente_id IN (SELECT id FROM fuente WHERE
                origen_id = 'congreso_opendata')", params = list(ente[[nom]]))
        filas <- data.frame(id = replicate(length(f), nuevo_id("tra")),
            ente_id = ente[[nom]],
            fuente_id = b$fuente, orden = seq_along(f), texto_literal = f,
            anios = an, ambito = cl$ambito, regla_orden = cl$regla_orden,
            creado_en = .ahora())
        DBI::dbAppendTable(con, "trayectoria", filas)
        .historial(con, "trayectoria", ente[[nom]], "reemplazo",
            list(fuente_id = b$fuente, fragmentos = length(f)))
        n <- n + 1L
    })
    message("Trayectoria: ", n, " personas")
    invisible(n)
}

#' Reaplicar las reglas a la trayectoria ya cargada (tras editar reglas.csv)
#' @export
trayectoria_reclasificar <- function(con, reglas) {
    t  <- DBI::dbGetQuery(con,
        "SELECT id, texto_literal, ambito, regla_orden FROM trayectoria")
    cl <- trayectoria_clasificar(t$texto_literal, reglas)
    cambia <- which(cl$ambito != t$ambito |
        xor(is.na(cl$regla_orden), is.na(t$regla_orden)) |
        (!is.na(cl$regla_orden) & !is.na(t$regla_orden) & cl$regla_orden !=
            t$regla_orden))
    .transaccion(con, for (i in cambia) {
        DBI::dbExecute(con,
            "UPDATE trayectoria SET ambito = ?, regla_orden = ? WHERE id = ?",
            params = list(cl$ambito[i], cl$regla_orden[i], t$id[i]))
    })
    if (length(cambia)) .historial(con, "trayectoria", "*", "reclasificacion",
        list(filas = length(cambia)))
    message("Reclasificadas: ", length(cambia), " de ", nrow(t))
    invisible(length(cambia))
}

# --- Biografía oficial del Senado ---------------------------------------------

# Restos de la ficha XML del Senado: viñetas al principio de línea («-.»,
# «- », «•») y el carácter que el Senado no codifica bien y sale como «¿»:
# entre letras era un apóstrofo («l¿Ajuntament»), entre años un guion
# («1990 ¿ 2018») y suelto, una viñeta o un espacio. Si la línea trae «?», el
# «¿» es una pregunta de verdad y se deja.
.senado_bio_limpiar <- function(x) {
    if (is.na(x) || !nzchar(trimws(x))) return(NA_character_)
    l <- trimws(strsplit(gsub("\r", "", x), "\n")[[1]])
    l <- gsub("(?<=\\p{L})\u00bf(?=\\p{L})", "'", l, perl = TRUE)
    l <- gsub("(?<=\\d)\\s*\u00bf\\s*(?=\\d)", "-", l, perl = TRUE)
    l <- gsub("(?<=\\p{L})\\s+\u00bf\\s+(?=\\p{L})", " - ", l, perl = TRUE)
    l <- ifelse(grepl("?", l, fixed = TRUE), l, trimws(gsub("\u00bf", " ", l)))
    l <- sub("^([-\u2013\u2014\u2022\u00b7*]+\\.?\\s*)+", "", l, perl = TRUE)
    l <- sub("\\s*[-\u2013]+$", "", l, perl = TRUE)
    l <- gsub("\\s{2,}", " ", l)
    # rótulos de apartado sin contenido («EDUCACIÓN:», «NACIMIENTO Y
    # RESIDENCIA:»)
    l <- l[nzchar(l) & !(grepl(":$", l) & lengths(strsplit(l, " ")) <= 8)]
    if (!length(l)) NA_character_ else paste(l, collapse = "\n")
}

#' Cargar la trayectoria desde la biografía oficial del Senado
#'
#' Lee la biografía (`datosPersonales/biografia`) de las fichas XML ya
#' archivadas (sin peticiones nuevas), quita viñetas y el «¿» mal codificado
#' (`.senado_bio_limpiar()`), la trocea como la del Congreso, lee los años y la
#' clasifica con las mismas reglas. La primera persona («Soy licenciada…») no
#' se reescribe: el texto queda literal y las reglas no miran el verbo
#' (`.bio_sin_copula()`). Sustituye solo lo que venía de la ficha del Senado de
#' cada persona; la biografía del Congreso o de La Moncloa se queda. El orden
#' empieza en 2001 (es único por persona; La Moncloa usa 1001…).
#' Los rangos abiertos se cierran en el año de baja de la legislatura o, si
#' sigue, en el año en curso.
#' @param descargas Fichas archivadas (salida de [senado_descargar_senadores()]
#'   o el `lista_L*.tsv` de la pasada).
#' @param reglas Salida de [trayectoria_reglas()].
#' @param seco Si `TRUE`, no escribe: devuelve las filas que cargaría.
#' @export
senado_cargar_trayectoria <- function(con, descargas, reglas,
        legislatura = "XV", seco = FALSE) {
    previo <- .como_conector("senado_diarios")
    on.exit(.restaurar_usuario(previo), add = TRUE)
    n_leg <- .senado_num_leg(legislatura)
    ids <- DBI::dbGetQuery(con,
        paste0("SELECT valor, ente_id FROM ente_identificador WHERE sistema = ",
            "'senado_senador'"))
    d <- descargas[descargas$formato == "xml" & file.exists(descargas$ruta), ]
    filas <- list()
    for (i in seq_len(nrow(d))) {
        ente <- ids$ente_id[match(d$idweb[i], ids$valor)]
        if (is.na(ente)) next
        x <- xml2::read_xml(d$ruta[i])
        b <- .senado_bio_limpiar(xml2::xml_text(xml2::xml_find_first(x,
            "//datosPersonales/biografia")))
        f <- .bio_fragmentos(b)
        if (!length(f)) next
        cr <- .senado_ficha_xml(d$ruta[i], n_leg)$credenciales
        fin <- if (is.null(cr) || !nrow(cr) || anyNA(cr$hasta))
            format(Sys.Date(), "%Y") else max(substr(cr$hasta, 1, 4))
        an <- vapply(f, trayectoria_anios, "", fin = fin, USE.NAMES = FALSE)
        e <- .tra_encabezados(f, an)
        f <- f[e$quedan]
        an <- e$anios[e$quedan]
        if (!length(f)) next
        cl <- trayectoria_clasificar(f, reglas)
        filas[[length(filas) + 1]] <- data.frame(ente_id = ente,
            idweb = d$idweb[i], url = d$url[i], ruta = d$ruta[i],
            literal = d$literal[i], fecha_captura = d$fecha_captura[i],
            orden = seq_along(f), texto_literal = f, anios = an,
            ambito = cl$ambito, regla_orden = cl$regla_orden,
            stringsAsFactors = FALSE)
    }
    out <- do.call(rbind, filas)
    if (seco || is.null(out)) return(invisible(out))
    n <- 0L
    .transaccion(con, for (g in split(out, out$ente_id)) {
        # la ficha ya es fuente (senado_cargar_senadores); si no, se registra
        # con su sha256
        fuente <- .senado_fuente(con, g$url[1], g$ruta[1],
            sprintf("Senado, ficha de senador: %s (Leg. %s)", g$literal[1],
                legislatura),
            fecha_captura = g$fecha_captura[1])
        DBI::dbExecute(con, "DELETE
            FROM trayectoria
            WHERE ente_id = ? AND fuente_id IN (SELECT id FROM fuente WHERE
                url_original LIKE '%senado.es/web/ficopendataservlet%')",
            params = list(g$ente_id[1]))
        DBI::dbAppendTable(con, "trayectoria", data.frame(
            id = replicate(nrow(g), nuevo_id("tra")), ente_id = g$ente_id,
            fuente_id = fuente, orden = 2000L + g$orden,
            texto_literal = g$texto_literal, anios = g$anios, ambito = g$ambito,
            regla_orden = g$regla_orden,
            creado_en = .ahora()))
        .historial(con, "trayectoria", g$ente_id[1], "reemplazo",
            list(fuente_id = fuente, fragmentos = nrow(g)))
        n <- n + 1L
    })
    message("Trayectoria del Senado: ", n, " personas, ", nrow(out),
        " entradas")
    invisible(out)
}

#' Leer las reglas de nivel de formación
#' @param ruta Ruta de `formacion.csv` (`peldano`, `nivel`, `solo_formacion`,
#' `patron`, `nota`).
#' @export
trayectoria_reglas_formacion <- function(ruta) {
    r <- utils::read.csv(ruta, encoding = "UTF-8", stringsAsFactors = FALSE)
    stopifnot(all(c("peldano", "nivel", "solo_formacion", "patron") %in%
        names(r)))
    r
}

# «Estudió Ingeniería Industrial» dice que estudió, no que terminó: sin una
# palabra de título, la entrada no cuenta para la carrera ni el doctorado
.SIN_TITULO <-
    paste0("^(estudi[óo]|estudios ",
        "(de|en|universitarios)|curs[óo]|cursa(ndo)?|inici[óo] (los |sus ",
        ")?estudios|estudiante de|alumn[oa] de|realiz[óo] estudios|hizo ",
        "estudios)(?!\\p{L})")
.CON_TITULO <-
    paste0("\\b(licenciad[oa]|graduad[oa]|diplomad[oa]|titulad[oa]|t[íi]tulo|",
           "doctor[a]?|ingenier[oa]|arquitect[oa]|",
        "se licenci[óo]|se gradu[óo]|se ",
        "diplom[óo]|termin[óo]|finaliz[óo]|obtuvo|concluy[óo])(?!\\p{L})")
# Qué dice el texto de cada estudio sobre si se obtuvo el título. La
# biografía oficial la redacta la propia persona: es lo que declara, no una
# acreditación. «Licenciada en…», «Doctor por…» dicen que lo obtuvo; «Doble
# grado en…», «Estudios de…» nombran el programa pero no dicen que lo terminara.
.TIENE_TITULO <-
    paste0("^(ex )?(licenciad[oa]|graduad[oa]|diplomad[oa]|titulad[oa]|",
           "doctor[a]?|ingenier[oa]|arquitect[oa]|",
        "perito|maestr[oa]|bachiller\\b|t[íi]tulo ",
        "(de|en|oficial|superior)|t[ée]cnic[oa] (superior|especialista|de ",
        "grado))|", "\\b(se licenci[óo]|se gradu[óo]|se ",
        "diplom[óo]|termin[óo]|finaliz[óo]|obtuvo|concluy[óo]|se ",
        "doctor[óo])(?!\\p{L})")
# Solo los estudios universitarios: en la escuela y el bachillerato no se
# distingue
.UNIVERSITARIO <-
    paste0("\\b(grado|doble ",
        "grado|licenciatura|diplomatura|m[áa]ster|m[áa]ster|doctorado|",
        "ingenier[íi]a|arquitectura|",
        "carrera|universidad|universitat|facultad|escuela t[ée]cnica ",
        "superior|posgrado|postgrado|mba)\\b")
trayectoria_prueba <- function(tra) {
    if (is.null(tra) || !nrow(tra)) return(character(0))
    uni <- grepl(.UNIVERSITARIO, tra$texto_literal, perl = TRUE,
        ignore.case = TRUE)
    ifelse(tra$ambito != "formacion", NA_character_,
        ifelse(uni &
            !grepl(.TIENE_TITULO, tra$texto_literal, perl = TRUE,
                ignore.case = TRUE), "no_dice_titulo", "declara_titulo"))
}

#' Nivel de formación más alto que cita la biografía
#'
#' Reglas fijas y editables (modelo/trayectoria/formacion.csv), sin modelo de
#' lenguaje. Se miran las entradas de formación; de las demás, solo las
#' reglas con `solo_formacion = 0` (títulos universitarios explícitos, como
#' «Ingeniero de Caminos», o plazas que los exigen). «Técnico superior en…»
#' en una entrada profesional es un puesto, no un título de FP. Gana el peldaño
#' más alto; a igual peldaño, la regla
#' que va después en el fichero (un título pesa más que «estudios de»).
#' Si la biografía no dice nada, devuelve `NULL`: no consta, no «sin estudios».
#'
#' @param tra Filas de trayectoria de la persona (`texto_literal`, `ambito`).
#' @return Lista `peldano`, `nivel`, `nota`, `textos` (titulación de base,
#' entradas literales),
#'   `otros` (másteres y doctorado, para el desplegable) o `NULL`.
#' @export
trayectoria_formacion <- function(tra, reglas) {
    if (is.null(tra) || !nrow(tra)) return(NULL)
    mejor <- NULL
    puntos <- -1
    base <- NULL
    pbase <- -1
    otros <- character(0)
    sin_titulo <- grepl(.SIN_TITULO, .bio_sin_copula(tra$texto_literal),
        perl = TRUE, ignore.case = TRUE) &
        !grepl(.CON_TITULO, tra$texto_literal, perl = TRUE, ignore.case = TRUE)
    for (i in seq_len(nrow(reglas))) {
        ok <- tra$ambito == "formacion" |
            (reglas$solo_formacion[i] == 0 & tra$ambito != "personal")
        if (reglas$peldano[i] >= 3.5) ok <- ok & !sin_titulo
        # estudios en curso («Segundo año de doctorado», «doctoranda», «cursando
        # el
        # doctorado»): no dicen que se obtuviera el título (caso
        # Ione Belarra)
        if (reglas$peldano[i] >= 5) ok <- ok &
            !grepl(.RE_CURSOS, tra$texto_literal, perl = TRUE)
        m <- ok & grepl(reglas$patron[i], .bio_sin_copula(tra$texto_literal),
            perl = TRUE, ignore.case = TRUE)
        if (!any(m)) next
        pt <- reglas$peldano[i] * 100 + i
        if (pt > puntos) {
            puntos <- pt
            mejor <- list(peldano = reglas$peldano[i], nivel = reglas$nivel[i],
                nota = reglas$nota[i],
                textos = unique(tra$texto_literal[m]))
        }
        # titulación de base (formacion-v2): la
        # licenciatura, grado o
        # ingeniería más alta, que define la profesión. Los másteres y el
        # doctorado no la sustituyen
        if (reglas$nivel[i] == "Máster" || reglas$peldano[i] >= 5)
            otros <- c(otros, tra$texto_literal[m])
        else if (reglas$peldano[i] >= 3.5 && pt > pbase) {
            pbase <- pt
            base <- list(peldano = reglas$peldano[i], nivel = reglas$nivel[i],
                nota = reglas$nota[i],
                textos = unique(tra$texto_literal[m]))
        }
    }
    if (is.null(mejor)) return(NULL)
    if (!is.null(base) && (mejor$nivel == "Máster" || mejor$peldano >= 5)) {
        # el nivel (peldaño) puede ser el del doctorado; el máster no se refleja
        # como nivel
        niv <- if (mejor$peldano >= 5) mejor else base
        mejor <- list(peldano = niv$peldano, nivel = niv$nivel, nota = niv$nota,
            textos = base$textos)
    }
    otros <- setdiff(unique(otros), mejor$textos)
    mejor$textos <- I(mejor$textos)
    if (length(otros)) mejor$otros <- I(otros)
    mejor
}

#' Reglas de idiomas (modelo/trayectoria/idiomas.csv)
#' @export
trayectoria_reglas_idiomas <-
    function(ruta = "modelo/trayectoria/idiomas.csv") {
        r <- utils::read.csv(ruta, colClasses = "character", encoding = "UTF-8")
        stopifnot(all(c("tipo", "valor", "idioma", "patron") %in% names(r)),
            sum(r$tipo == "contexto") == 1)
        r
    }

#' Idiomas que cita la biografía oficial, con nivel solo si consta
#'
#' Una frase cuenta si habla de saber, estudiar o certificar idiomas (regla
#' `contexto`). De ella salen los idiomas nombrados y, si figura un título o un
#' nivel reconocible, el nivel (tabla fija). Sin título no se pone nivel:
#' «habla bastante inglés» queda como inglés, sin nivel.
#' @return Lista de `idioma`, `nivel` (o NA) y `textos`, o `NULL`.
#' @export
trayectoria_idiomas <- function(tra, reglas) {
    if (is.null(tra) || !nrow(tra)) return(NULL)
    ctx <- reglas$patron[reglas$tipo == "contexto"]
    fr <- tra$texto_literal[tra$ambito != "personal" &
        grepl(ctx, tra$texto_literal, perl = TRUE, ignore.case = TRUE)]
    if (!length(fr)) return(NULL)
    id <- reglas[reglas$tipo == "idioma", ]
    nv <- reglas[reglas$tipo == "nivel", ]
    out <- list()
    for (k in seq_len(nrow(id))) {
        m <- fr[grepl(id$patron[k], fr, perl = TRUE, ignore.case = TRUE)]
        if (!length(m)) next
        # el nivel más alto que se lea en sus frases; un título propio de un
        # idioma (Cambridge, DELF/DALF) solo cuenta para ese idioma
        vale <- (nv$idioma == "" | nv$idioma == id$valor[k]) &
            vapply(nv$patron, function(p)
                any(grepl(p, m, perl = TRUE, ignore.case = TRUE)), NA)
        n <- nv$valor[vale]
        out[[length(out) + 1]] <- list(idioma = id$valor[k],
            nivel = if (length(n)) n[1] else NA_character_,
            textos = I(unique(m)))
    }
    if (length(out)) out else NULL
}

# Años de una actividad de la Declaración de Intereses (leída por OCR):
# «2015-2019», «2018/2023»,
# «2015-ACTUALIDAD» (hasta la fecha de la declaración), «2018». Sin años, nada
.die_anios <- function(periodo, fecha = NA) {
    y <- as.integer(regmatches(periodo,
        gregexpr("(19|20)\\d\\d", periodo))[[1]])
    y <- y[y >= 1950 & y <= as.integer(format(Sys.Date(), "%Y"))]
    if (!length(y)) return(integer())
    fin <- if (grepl("(?i)actual", gsub("\\s+", "", periodo), perl = TRUE) &&
            !is.na(fecha)) as.integer(substr(fecha, 1, 4)) else max(y)
    if (min(y) > fin || fin - min(y) > 40) return(integer())
    seq(min(y), fin)
}

# Años en parlamentos autonómicos: biografía oficial (entrada de
# cargo público que nombra un parlamento de modelo/autonomias/parlamentos.csv)
# y Wikidata P39 (cargos de modelo/ratios/parlamentos_autonomicos.csv).
.AUT_CACHE <- new.env()
.aut_reglas <- function() {
    if (is.null(.AUT_CACHE$r)) .AUT_CACHE$r <- tryCatch({
        pa <- utils::read.csv("modelo/autonomias/parlamentos.csv",
            colClasses = "character", encoding = "UTF-8")
        pq <- utils::read.csv("modelo/ratios/parlamentos_autonomicos.csv",
            colClasses = "character", encoding = "UTF-8")
        list(patron = paste(pa$patron, collapse = "|"), qid = pq$qid,
            comunidad = pq$comunidad)
    }, error = function(e) list(patron = "(?!)", qid = character(),
        comunidad = character()))
    .AUT_CACHE$r
}
# Escaño autonómico de Wikidata sin fecha de fin (regla:aut-cierre-v1). Se
# cierra con el primero de:
#  1. el fin de un cargo de presidente de esa misma autonomía, empezado
#     después del escaño (el presidente sale de entre los diputados);
#  2. el inicio de un escaño posterior incompatible: Congreso, Senado,
#     Parlamento Europeo u otro parlamento autonómico.
# Sin cierre posible no se inventa: cuenta solo el año de inicio y la ficha
# lo marca con el atributo "incompleto".
.INCOMPATIBLE <- "Congreso de los Diputados|Senado|Parlamento Europeo"
# cargos que salen de Infoelectoral (R/trayectoria_mandatos.R), no de la
# biografía: «Concejal/a electo/a (2019-2023) · Ayuntamiento de…»
.ELECTO_INFO <- "electo/a \\([0-9]{4}"
.anios_autonomico <- function(tra, wd, diputado = NULL) {
    r <- .aut_reglas()
    tb <- tra[tra$ambito == "publico" &
        grepl(r$patron, tra$texto_literal, ignore.case = TRUE, perl = TRUE) &
        !grepl(.RT_NO_ESCANO, tra$texto_literal, perl = TRUE) &
        !grepl(.ELECTO_INFO, tra$texto_literal), ]
    anio <- function(x) suppressWarnings(as.integer(substr(x, 1, 4)))
    p39 <- if (!is.null(wd) && nrow(wd))
        wd[wd$propiedad %in% "P39" & !is.na(wd$desde), ] else NULL
    wa <- character()
    incompleto <- FALSE
    if (!is.null(p39) && nrow(p39)) {
        esc <- p39[p39$item_qid %in% r$qid, ]
        otros <- c(anio(diputado$desde),
            anio(p39$desde[grepl(.INCOMPATIBLE, p39$etiqueta)]))
        pres <- p39[grepl("president[ea]", p39$etiqueta, ignore.case = TRUE) &
            grepl("Junta|Generalitat|Xunta|Gobierno|Consell|Comunidad",
                p39$etiqueta) &
            !grepl("Partido|Instituto|Sociedad|Servicio|Congreso|Espa",
                p39$etiqueta) & !is.na(p39$hasta), ]
        hoy <- as.integer(format(Sys.Date(), "%Y"))
        for (k in seq_len(nrow(esc))) {
            d <- anio(esc$desde[k])
            h <- anio(esc$hasta[k])
            if (is.na(h)) {
                com <- r$comunidad[match(esc$item_qid[k], r$qid)]
                mismo <- pres[grepl(com, pres$etiqueta, fixed = TRUE) &
                    anio(pres$desde) >= d, ]
                otro_esc <- anio(p39$desde[p39$item_qid %in% r$qid &
                    p39$item_qid != esc$item_qid[k]])
                cierres <- c(anio(mismo$hasta), otros[otros > d],
                    otro_esc[otro_esc > d])
                if (length(cierres)) {
                    h <- min(cierres, hoy)
                } else {
                    h <- d
                    incompleto <- TRUE
                }
            }
            wa <- c(wa, paste0(d, "-", h))
        }
    }
    out <- .anios_vector(as.character(c(tb$anios, wa)))
    attr(out, "incompleto") <- incompleto
    out
}

# Años como eurodiputado/a (biografía oficial y Wikidata P39). Solo tramos con
# principio y fin: un escaño sin fin no se cierra (no hay regla de cierre).
.anios_europeo <- function(tra, wd) {
    tb <- tra[tra$ambito == "publico" &
        grepl("eurodiputad|Parlamento Europeo", tra$texto_literal,
            ignore.case = TRUE) & !grepl(.ELECTO_INFO, tra$texto_literal), ]
    w <- if (!is.null(wd) && nrow(wd))
        wd[wd$propiedad %in% "P39" & !is.na(wd$desde) & !is.na(wd$hasta) &
            grepl("Parlamento Europeo", wd$etiqueta), ]
    wa <- if (!is.null(w) && nrow(w)) paste0(w$desde, "-", w$hasta)
    .anios_vector(as.character(c(tb$anios, wa)))
}

# Días (enteros) de una serie de intervalos de fechas, sin repetir ninguno
.dias_de <- function(d, h) {
    ok <- !is.na(d) & !is.na(h) & h >= d
    unique(unlist(Map(seq, d[ok], h[ok], by = "day")))
}

.DIE_POLITICA <-
    paste0("(?i)\\b(parlament\\w*|congreso de los ",
        "diputados|senado|senador[a]?|cortes ",
        "(de|generales|valencianas)|diputad[oa]s?|concejal[a]?|alcald\\w*|",
        "ayuntamiento|diputaci[óo]n|cabildo|consell|grupo ",
        "parlamentario|partido|psoe|pp|vox|sumar|podemos|ministr[oa]|",
        "secretari[oa] de estado|delegad[oa] del gobierno|gobierno de|junta ",
        "de|xunta|generalitat|eurodiputad[oa])\\b")
#' Resumen de años por ámbito para una persona
#'
#' Cargo público y partido se suman como **política** (unión de años); el
#' cargo como independiente se cuenta aparte.
#'
#' @param tra Filas de `v_publico_trayectoria` de la persona.
#' @param diputado Vínculos `diputado` (desde/hasta ISO) de la persona.
#' @param wd Filas de `v_publico_wd_trayectoria` (referencia): suman años
#'   las afirmaciones con fecha de inicio.
#' @param nacimiento,defuncion Fechas ISO (Wikidata P569, P570) o NA.
#' @return Lista: años del Congreso (exactos, por días); años con política,
#'   cargo independiente y actividad profesional (años naturales citados en
#'   la biografía o en Wikidata; en política, unidos a los del escaño);
#'   primer y último año documentados; vida adulta (desde los 18 años hasta
#'   la defunción o el año en curso); entradas sin fechas y entradas por ámbito.
#' @export
trayectoria_resumen <- function(tra, diputado, wd = NULL, nacimiento = NA,
        defuncion = NA, die = NULL, senador = NULL) {
    hoy <- Sys.Date()
    dias <- if (nrow(diputado)) {
        d <- as.Date(diputado$desde)
        h <- as.Date(ifelse(is.na(diputado$hasta), format(hoy), diputado$hasta))
        ok <- !is.na(d)
        length(unique(unlist(Map(seq, d[ok], h[ok], by = "day"))))
    } else 0
    anio_dip <- if (nrow(diputado))
        .anios_vector(paste0(substr(diputado$desde, 1, 4), "-",
            substr(ifelse(is.na(diputado$hasta), format(hoy), diputado$hasta),
                1,
                4))) else integer()
    wd_anios <- if (!is.null(wd) && nrow(wd)) ifelse(is.na(wd$desde), NA,
        paste0(wd$desde, "-",
            ifelse(is.na(wd$hasta), wd$desde, wd$hasta))) else character()
    por <- function(a) .anios_vector(c(tra$anios[tra$ambito %in% a],
        if (length(wd_anios)) wd_anios[wd$ambito %in% a]))
    pol <- union(por(c("publico", "partido")), anio_dip)
    ind <- por("independiente")
    pro <- por("profesional")
    # actividades anteriores al mandato de la Declaración de Intereses (leídas
    # por OCR) suman a lo profesional
    # (no las que son cargo político: escaño, concejalía, Gobierno, partido…)
    if (!is.null(die) && NROW(die))
        die <- die[!grepl(.DIE_POLITICA, paste(die$empleador, die$descripcion),
            perl = TRUE), , drop = FALSE]
    die_a <- if (!is.null(die) && NROW(die))
        unique(unlist(Map(.die_anios,
            ifelse(is.na(die$periodo), "", die$periodo),
            die$fecha))) else integer()
    pro <- union(pro, die_a)
    todos <- c(pol, ind, pro, por("sindical"))
    aut <- .anios_autonomico(tra, wd, diputado)
    eur <- .anios_europeo(tra, wd)
    # Años como parlamentario: unión, por días, del Congreso y
    # el Senado (exactos, de los datos oficiales) y de los parlamentos
    # autonómicos y el Europeo (de biografía y Wikidata, años enteros). Un día
    # con dos escaños cuenta una vez.
    fin_de <- function(h) as.Date(ifelse(is.na(h), format(hoy), h))
    d_con <- if (nrow(diputado))
        .dias_de(as.Date(diputado$desde), fin_de(diputado$hasta))
    d_sen <- if (!is.null(senador) && nrow(senador))
        .dias_de(as.Date(senador$desde), fin_de(senador$hasta))
    dias_anio <- function(y) .dias_de(as.Date(sprintf("%d-01-01", y)),
        pmin(as.Date(sprintf("%d-12-31", y)), hoy))
    parl <- length(unique(c(d_con, d_sen, dias_anio(aut), dias_anio(eur))))
    # mandatos de Infoelectoral (R/trayectoria_mandatos.R): años de concejal
    mun <- .anios_vector(as.character(tra$anios[
        grepl("^Concejal", tra$texto_literal) &
        grepl(.ELECTO_INFO, tra$texto_literal)]))
    n <- table(factor(tra$ambito,
        c("publico", "partido", "independiente", "profesional",
            "sindical", "formacion", "distincion", "sin_clasificar")))
    list(anios_congreso = round(dias / 365.25, 1),
        con_wikidata = any(!is.na(wd_anios)),   # Wikidata aportó algún año
        # la Declaración de Intereses aportó años
        con_die = length(setdiff(die_a, por("profesional"))) > 0,
        anios_senado = round(length(d_sen) / 365.25, 1),
        anios_autonomico = length(aut),
        anios_europeo = length(eur),
        anios_parlamentario = round(parl / 365.25, 1),
        anios_parlamentario_incompleto = isTRUE(attr(aut, "incompleto")),
        anios_municipal = length(mun),
        anios_autonomico_incompleto = isTRUE(attr(aut, "incompleto")),
        anios_politica = length(pol), anios_independiente = length(ind),
        anios_profesional = length(pro),
        desde = if (length(todos)) min(todos) else NA,
        hasta = if (length(todos)) max(todos) else NA,
        adulto_desde = if (is.na(nacimiento))
        NA else as.integer(substr(nacimiento, 1, 4)) + 18L,
        adulto_hasta = if (is.na(nacimiento)) NA
        else if (is.na(defuncion)) as.integer(format(hoy, "%Y"))
        else as.integer(substr(defuncion, 1, 4)),
        # Años concretos, para que la web reparta una barra apilada sin solapes
        # I(): lista aunque sea un solo año
        anios = list(politica = I(sort(pol)), independiente = I(sort(ind)),
            profesional = I(sort(pro))),
        fragmentos = nrow(tra),
        sin_fecha = sum(is.na(tra$anios) & tra$ambito %in%
            c("publico", "partido", "independiente",
                "profesional", "sindical") &
            !grepl(.ELECTO_INFO, tra$texto_literal)),
        n_ambito = c(list(politica = n[["publico"]] + n[["partido"]]),
            as.list(n)))
}

# --- Historial de la biografía oficial ----------------------------------------

#' Versiones de la biografía oficial por legislatura
#'
#' Lee los ficheros de datos abiertos de diputados ya descargados (uno por
#' legislatura; de cada conjunto, la descarga más reciente) y devuelve, por
#' nombre de catálogo, el texto de cada legislatura en orden.
#' @return data.frame `nombre`, `legislatura`, `orden`, `texto`, `fichero`.
#' @export
biografia_versiones <- function(dir = "fuentes/CONGRESO/diputados") {
    fs <- list.files(dir, pattern = "\\.json$", full.names = TRUE)
    cj <- sub("__\\d+\\.json$", "", basename(fs))
    fs <- tapply(fs, cj, function(x) sort(x, decreasing = TRUE)[1])
    out <- lapply(names(fs), function(k) {
        d <- jsonlite::fromJSON(fs[[k]], simplifyVector = TRUE)
        if (is.null(d$BIOGRAFIA)) return(NULL)
        leg <- if (grepl("^odsDiputados", k))
            .LEGISLATURAS[as.integer(sub("odsDiputados", "", k)) + 1] else "XV"
        ok <- !is.na(d$BIOGRAFIA) & nzchar(trimws(d$BIOGRAFIA))
        data.frame(nombre = d$NOMBRE[ok], legislatura = leg,
            orden = match(leg, .LEGISLATURAS),
            texto = d$BIOGRAFIA[ok], fichero = basename(fs[[k]]))
    })
    v <- do.call(rbind, out)
    v <- v[order(v$nombre, v$orden), ]
    v[!duplicated(v[, c("nombre", "legislatura")]), ]
}

# palabras con contenido de un fragmento (para emparejar redacciones)
.bio_palabras <- function(x) {
    w <- strsplit(gsub("[^a-z0-9ñ ]", " ", .sin_tildes(x)), "\\s+")[[1]]
    unique(w[nchar(w) > 2 & !w %in%
        c("por", "del", "las", "los", "una", "con", "para", "desde", "entre",
            "sus")])
}

#' Cambios entre versiones de la biografía oficial
#'
#' Trocea cada versión en entradas (como la trayectoria) y empareja las de una
#' legislatura con las de la anterior cuando empiezan por la misma palabra y
#' comparten al menos un 20 % de sus palabras con contenido, o comparten un
#' 60 % aunque empiecen distinto (reglas fijas, sin interpretación). Cada
#' entrada
#' queda como `igual`, `cambia` (otra redacción), `aparece` (desde una
#' legislatura) o `desaparece` (deja de figurar). Las versiones idénticas se
#' cuentan pero no generan entradas.
#' @param v Filas de [biografia_versiones()] de una persona.
#' @return Lista: `legislaturas` y `entradas` (texto por legislatura, estado,
#'   ámbito), o `NULL` si hay una sola versión distinta.
#' @export
biografia_historial <- function(v, reglas, umbral = 0.6) {
    if (is.null(v) || nrow(v) < 2) return(NULL)
    norm <- vapply(v$texto, function(x) paste(.bio_palabras(x), collapse = " "),
        "")
    if (length(unique(norm)) < 2) return(NULL)
    # cada entrada: palabras de su última redacción y texto por legislatura
    ent <- list()
    for (i in seq_len(nrow(v))) {
        fr <- .bio_fragmentos(v$texto[i])
        usadas <- integer(0)
        for (f in fr) {
            w <- .bio_palabras(f)
            if (!length(w)) next
            # misma entrada: empieza igual («máster…», «concejal…») y comparte
            # palabras, o se parece mucho en conjunto (índice de Jaccard)
            sim <- vapply(seq_along(ent), function(k) {
                if (k %in% usadas) return(0)
                j <- length(intersect(w, ent[[k]]$w)) /
                    length(union(w, ent[[k]]$w))
                if (w[1] == ent[[k]]$w[1] && j >= umbral / 3) 1 +
                    j else if (j >= umbral) j else 0
            }, 0)
            k <- if (length(sim) && max(sim) > 0) which.max(sim) else {
                ent[[length(ent) + 1]] <- list(w = w, t = list())
                length(ent) }
            ent[[k]]$w <- w
            ent[[k]]$t[[v$legislatura[i]]] <- f
            usadas <- c(usadas, k)
        }
    }
    legs <- v$legislatura
    entradas <- lapply(ent, function(e) {
        en <- legs %in% names(e$t)
        tx <- unlist(e$t[legs[en]])
        estado <- if (!en[length(en)]) "desaparece" else if (!en[1]) "aparece"
        else if (length(unique(vapply(tx, function(x)
            paste(.bio_palabras(x), collapse = " "), ""))) > 1)
            "cambia" else "igual"
        list(estado = estado, desde = legs[which(en)[1]],
            hasta = legs[max(which(en))],
            ambito = trayectoria_clasificar(tx[length(tx)], reglas)$ambito,
            textos = as.list(e$t))
    })
    entradas <- Filter(function(e) e$estado != "igual" && e$ambito !=
        "personal", entradas)
    if (!length(entradas)) return(NULL)
    # regla:bio-cambios-v3: señales en la formación (ver .bio_senal_formacion)
    entradas <- lapply(entradas, function(e) {
        # «Actualmente realiza su tesis doctoral» llega sin clasificar: un
        # estudio en curso cuenta como formación
        if (e$ambito == "formacion" ||
                (e$ambito == "sin_clasificar" &&
                    .bio_nivel(utils::tail(unlist(e$textos), 1)) ==
                    "en_curso")) {
            s <- .bio_senal_formacion(e, v)
            if (!is.null(s)) e$senal <- s }
        e
    })
    sn <- vapply(entradas, function(e) e$senal$tipo %||% "", "")
    list(legislaturas = I(legs), entradas = entradas,
        formacion = list(retirada = sum(sn == "retirada"),
            rebaja = sum(sn == "rebaja"),
            incompatible = sum(sn == "incompatible"),
            no_terminado = sum(sn == "no_terminado")))
}

#' Enlaces a las versiones archivadas de la biografía
#'
#' Añade a cada entrada de [biografia_historial()] `versiones`: las dos
#' versiones
#' que se comparan (`antes` y `despues`: legislatura, URL del Congreso y
#' sha256).
#' Señal: la de `de` y `a` (o la siguiente si ya no figura); cambia: primera y
#' última en que figura; deja de figurar: la última y la siguiente; aparece: la
#' anterior y la primera.
#' @param h Resultado de [biografia_historial()] (o `NULL`).
#' @param v Filas de [biografia_versiones()] de la persona.
#' @param fu data.frame `url_original`, `sha256` de las fuentes de los datos
#' abiertos de diputados.
#' @export
biografia_enlazar <- function(h, v, fu) {
    if (is.null(h) || is.null(fu) || !nrow(fu)) return(h)
    fu$fichero <- basename(fu$url_original)
    ver <- function(leg) {
        if (is.na(leg) || !leg %in% v$legislatura) return(NULL)
        k <- match(v$fichero[match(leg, v$legislatura)], fu$fichero)
        if (is.na(k)) return(list(legislatura = leg))
        list(legislatura = leg, url = fu$url_original[k], sha256 = fu$sha256[k])
    }
    sig <- function(leg, d) { i <- match(leg, v$legislatura) + d
        if (i >= 1 && i <= nrow(v)) v$legislatura[i] else NA_character_ }
    h$entradas <- lapply(h$entradas, function(e) {
        s <- e$senal
        par <- if (!is.null(s))
            c(s$de, if (!is.null(s$a) && !is.na(s$a)) s$a else s$sig_leg)
        else if (e$estado == "desaparece") c(e$hasta, sig(e$hasta, 1))
        else if (e$estado == "aparece") c(sig(e$desde, -1), e$desde)
        else c(e$desde, e$hasta)
        par <- c(par, NA_character_, NA_character_)[1:2]
        e$versiones <- list(antes = ver(par[1]), despues = ver(par[2]))
        e
    })
    h
}

# --- Señales en la formación (regla:bio-cambios-v3) ----
# «retirada» solo si el título falta en TODAS las versiones posteriores (no
# solo en la siguiente), la versión siguiente no es un resumen mucho más corto
# (menos de la mitad de caracteres), y no queda la profesión o el título
# equivalente (Derecho -> abogado, Medicina -> médico, Periodismo -> Ciencias
# de la Información…). Los diplomas de escuelas de negocio (IESE, ESADE, IE),
# de defensa (CESEDEN) o de sanidad (ENS) y los «curso de…» no son títulos
# universitarios oficiales: su omisión no genera señal (la comparación entre
# redacciones sigue igual).
# Objetivo: no medir cuánto cambia la biografía, sino detectar cuando alguien
# figuraba con una formación que luego quita o rebaja. Reglas fijas y públicas:
#   retirada      un título terminado (licenciatura, grado, diplomatura,
#                 ingeniería, máster/MBA, doctorado) deja de figurar y la
#                 versión
#                 siguiente no tiene otra entrada equivalente (misma materia,
#                 mismo
#                 nivel o superior)
#   rebaja        el nivel baja (licenciado → estudios/cursó/en curso, doctor →
#                 doctorando, máster → curso o experto, licenciado → diplomado)
#   incompatible  mismo nivel pero otra materia (Derecho → Económicas) u otro
#                 centro (una universidad por otra)
#   no_terminado  nota neutra: un estudio en curso (tesis, «cursa») que deja de
#                 figurar sin que la versión siguiente lo tenga terminado
# Sin señal: precisión (centro, año, especialidad añadidos o quitados),
# redacción,
# títulos que se añaden y estudios en curso que luego aparecen terminados.
.BIO_RANGO <- c(doctor = 6, licenciatura = 5, master = 5, diplomatura = 4,
    curso = 3,
    en_curso = 2.5, estudios = 2, basico = 1)
.BIO_TERMINADOS <- c("doctor", "licenciatura", "master", "diplomatura")

.bio_norm <- function(x)
    trimws(gsub("\\s+", " ", gsub("[^a-z0-9 ]", " ", .sin_tildes(x))))

# nivel de una entrada de formación: en curso y estudios van primero; si no, el
# título terminado de mayor rango que nombre («Licenciado y Doctor» → doctor)
.bio_nivel <- function(x) {
    t <- .bio_norm(sub("^(?i:actualmente|en la actualidad|hoy),?\\s+", "", x,
        perl = TRUE))
    if (grepl(paste0("^(cursando|cursa|esta ",
        "(cursando|realizando|finalizando)|realizando|realiza|estudiando|",
        "estudia)\\b|\\b(tesis|doctorando|doctoranda|en curso|cursando|cursos ",
        "doctorales|estudios de doctorado|programa de doctorado|periodo de ",
        "docencia|periodo docente|suficiencia investigadora|diploma de ",
        "estudios avanzados|ultimo curso|\\d+ ?o? curso)\\b"), t))
        return("en_curso")
    if (grepl("honoris", t)) return("otro")
    if (grepl("^(?i:curs\u00f3)\\b", .bio_sin_copula(x), perl = TRUE))
        return("estudios")
    t <- .bio_norm(.bio_sin_copula(x))
    if (grepl(paste0("^(estudios|estudio|estudiante|alumn[oa]|realizo ",
        "estudios|inicio (los |sus )?estudios|facultad)\\b"), t))
        return("estudios")
    tec <-
        grepl("\\b(ingenier[oa]|ingenieria|arquitect[oa]|arquitectura) tecnic",
            t)
    if (grepl(paste0("^doctor\\b|^doctora\\b|^doctorad[oa]\\b|\\by ",
        "doctorad[oa]\\b|\\by doctor(a)?\\b|\\bdoctor(a)? ",
        "(en|por|cum|ingenier|arquitect)|\\bph ?d\\b"), t)) return("doctor")
    if (!tec &&
            grepl(paste0("\\b(licenciad[oa]|licenciatura|graduad[oa] ",
                "(en|por)|grado ",
                "(en|universitario)|ingenier[oa]|ingenieria|arquitect[oa])\\b"),
                t))
        return("licenciatura")
    if (grepl(paste0("\\b(master|mba|posgrado|postgrado|executive)\\b|",
                      "\\bmaestria\\b(?! industrial)"), t, perl = TRUE))
                          return("master")
    if (tec ||
            grepl(paste0("\\b(diplomad[oa]|diplomatura|perito|magisterio|",
                          "graduad[oa] social|titulad[oa])\\b|^maestr[oa] (de|",
                          "en)\\b"), t)) return("diplomatura")
    if (grepl(paste0("^(curso|cursos|experto|especialista|diploma|programa|",
                      "seminario|titulo propio|formacion)\\b"), t))
                          return("curso")
    if (grepl(paste0("\\b(bachiller|bachillerato|preuniversitario|formacion ",
        "profesional|primaria|secundaria|egb|eso)\\b"), t)) return("basico")
    "otro"
}

.BIO_GENERICAS <- c("licen", "gradu", "grado", "docto", "maste", "mba", "diplo",
    "cienc", "estud", "titul", "exper",
    "espec", "unive", "super", "escue", "facul", "curso", "cum", "laude",
    "perit", "en", "de", "del",
    "la", "las", "el", "los", "y", "e", "o", "por", "con", "a", "al", "u",
    "sus", "su", "ph", "d", "tecni")
.BIO_SINONIMOS <- c(jurid = "derec", leyes = "derec", busin = "empre",
    admin = "empre", direc = "empre", gesti = "empre")

# materia de una entrada: raíces (5 letras) de las palabras con contenido, sin
# el centro (lo que sigue a «por …» o a «en la Universidad…»); el paréntesis
# cuenta
# si es una especialidad y no si es un centro, una sigla o un año
.bio_materia <- function(x) {
    x <- .bio_sin_copula(x)
    x <-
        gsub(paste0("\\(\\s*(?i:universidad|universitat|universidade|escuela|",
                     "escola|facultad|instituto|centro|colegio|",
                     "university)[^)]*\\)|\\(\\s*[A-Z][A-Za-z0-9/ -]{1,",
                     "12}\\s*\\)|\\([^)]*\\d{4}[^)]*\\)"), " ", x, perl = TRUE)
    x <- gsub("[()]", " ", x)
    x <-
        sub(paste0("(?i)\\b(por|en|de|del) (la |el |los |las ",
            ")?(universidad|universitat|universidade|escuela|escola|facultad|",
            "instituto|centro|colegio|iese|icade|esade|uned|ucm|uam)\\b.*$"),
                "", x, perl = TRUE)
    x <- sub("(?i)\\bpor\\b.*$", "", x, perl = TRUE)
    x <- gsub("\\b[A-Z]{3,}\\b", " ", x)
    w <- strsplit(.bio_norm(x), " ")[[1]]
    w <- w[nzchar(w) & !grepl("^[0-9]+$", w)]
    r <- substr(w, 1, 5)
    r <- r[!(r %in% .BIO_GENERICAS) & !(w %in% .BIO_GENERICAS) & nchar(w) > 2]
    r <- ifelse(r %in% names(.BIO_SINONIMOS), .BIO_SINONIMOS[r], r)
    unique(unname(r))
}

# centro: solo universidades (nombre o sigla conocida). Palabras por raíces de 5
# letras, para absorber «Cataluña/Catalunya» o «Complutente/Complutense».
.BIO_SIGLAS_UNI <- c("uam", "ucm", "ub", "uab", "upf", "upc", "upv", "uned",
    "usc", "uc3m", "upm", "ugr", "uv", "unav",
    "unizar", "uib", "uoc", "uclm", "uma", "ull", "ulpgc", "uva", "upo", "unex",
    "udc", "udl", "upna", "usal", "uah", "uco")
.bio_centro <- function(x) {
    m <- regmatches(x,
        gregexpr(paste0("(?i)(?:\\(|\\b(?:por|en|de|del) (?:la |el ",
            ")?|\\s-\\s|^)((?:universidad|universitat|universidade|",
            "university)[^).;,]*|[A-Za-z][A-Za-z0-9]{1,5}\\b)"), x,
                perl = TRUE))[[1]]
    if (!length(m)) return(NULL)
    m <- trimws(sub("^(?i:\\(|(?:por|en|de|del) (?:la |el )?|\\s-\\s)", "", m,
        perl = TRUE))
    sig <- tolower(m[m == toupper(m) & tolower(m) %in% .BIO_SIGLAS_UNI])
    cen <- m[grepl("(?i)^(universidad|universitat|universidade|university)", m,
        perl = TRUE)]
    if (!length(sig) && !length(cen)) return(NULL)
    stop_c <- c("de", "del", "la", "las", "el", "los", "y", "a", "en",
        "universidad", "universitat", "universidade", "university", "of")
    pal <- unique(unlist(lapply(cen, function(z) {
        w <- strsplit(.bio_norm(z), " ")[[1]]
        substr(w[!w %in% stop_c & nchar(w) > 1], 1, 5) })))
    ini <- unique(vapply(cen, function(z) {
        w <- strsplit(.bio_norm(z), " ")[[1]]
        w <- w[!w %in% stop_c[1:9]]
        paste(substr(w, 1, 1), collapse = "") }, ""))
    list(pal = pal, sig = unique(sig), ini = ini)
}
.bio_centros_compatibles <- function(a, b) {
    if (is.null(a) || is.null(b)) return(TRUE)
    if (length(a$pal) && length(b$pal)) {
        i <- length(intersect(a$pal, b$pal))
        return(i == length(a$pal) || i == length(b$pal) || i /
            length(union(a$pal, b$pal)) >= 0.5)
    }
    if (length(a$sig) && length(b$sig))
        return(length(intersect(a$sig, b$sig)) > 0)
    sg <- function(s, ini)
        any(vapply(s, function(z) any(startsWith(z, ini) | startsWith(ini, z)),
            TRUE))
    if (length(a$sig) && length(b$ini)) return(sg(a$sig, b$ini))
    if (length(b$sig) && length(a$ini)) return(sg(b$sig, a$ini))
    TRUE
}
.BIO_HUMANIDADES <- c("histo", "filol", "geogr", "pedag", "psico", "filos",
    "letra", "lingu", "arte", "hispa", "roman", "clasi", "arque", "antro",
    "socio", "perio", "inglesa", "catal", "germa", "franc", "trad")
.bio_materias_compatibles <- function(a, b) {
    if (!length(a) || !length(b)) return(TRUE)
    # «Filosofía y Letras» era el tronco de las humanidades: Historia,
    # Filología, Geografía… salieron de ahí
    if (all(c("filos", "letra") %in% a) && any(b %in% .BIO_HUMANIDADES))
        return(TRUE)
    if (all(c("filos", "letra") %in% b) && any(a %in% .BIO_HUMANIDADES))
        return(TRUE)
    # raíces iguales o a una letra de distancia (erratas: «Econçomicas»)
    d <- utils::adist(a, b)
    any(d <= 1) ||
        (any(c("matem") %in% c(a, b)) && any(c("exact") %in% c(a, b))) ||
        (any(c("pedag") %in% c(a, b)) && any(c("educa") %in% c(a, b))) ||
        (any(c("socia") %in% c(a, b)) && any(c("relac", "labor") %in% c(a, b)))
}

# ¿tiene la versión siguiente una entrada equivalente a la que deja de figurar?
# devuelve "equivalente", "rebaja" (misma materia pero de menor nivel) o "no"
.bio_equivalente <- function(texto_sig, nivel, materia) {
    fr <- .bio_fragmentos(texto_sig)
    res <- list(r = "no", frag = NA_character_, con_formacion = FALSE)
    for (f in fr) {
        nf <- .bio_nivel(f)
        if (nf %in% names(.BIO_RANGO)) res$con_formacion <- TRUE
        if (!nf %in% c(.BIO_TERMINADOS, "en_curso", "estudios", "curso")) next
        mf <- .bio_materia(f)
        if (length(materia) && length(mf) && !length(intersect(materia, mf)))
            next
        if (!length(materia) && !nf %in% .BIO_TERMINADOS) next
        if (.BIO_RANGO[[nf]] >= .BIO_RANGO[[nivel]] && nf %in% .BIO_TERMINADOS)
            return(list(r = "equivalente", frag = f, con_formacion = TRUE))
        if (res$r == "no")
            res <- list(r = "rebaja", frag = f, con_formacion = TRUE)
    }
    res
}


# ¿queda en estas versiones la profesión o el título equivalente al que deja
# de figurar?
# (la biografía a veces sustituye «Licenciado en Derecho» por «Abogado»: no es
# una retirada)
.BIO_PROF_EQUIV <- list(
    c("\\b(derecho|juridic|leyes)\\b",
        paste0("\\b(abogad|letrad|jurist|fiscal|juez|jueza|magistrad|notari|",
                "registrador|procurador|derecho)")),
    c("\\b(medicina|cirugia)\\b", "\\b(medic[oa]|cirujan|facultativ|fea)\\b"),
    c("\\benfermeria\\b", "\\benfermer"),
    c(paste0("\\b(economicas|economia|empresariales|administracion y ",
        "direccion de empresas)\\b"),
        "\\b(economista|empresari|economicas|economia)"),
    c("\\b(periodismo|ciencias de la informacion|comunicacion audiovisual)\\b",
        "\\b(periodista|periodismo|ciencias de la informacion|comunicacion)"),
    c("\\barquitect", "\\barquitect"), c("\\bingenier", "\\bingenier"),
    c("\\bfarmacia\\b", "\\bfarmac"), c("\\bveterinari", "\\bveterinari"),
    c("\\bhistoria\\b", "\\b(historiador|historia)\\b"),
    c("\\bfilologia\\b", "\\b(filolog|profesor)"),
    c("\\bperito mercantil\\b",
        "\\b(perito|titular|profesor) mercantil\\b|\\beconomista\\b"),
    c("\\bdoctor\\b", "\\b(catedratic|doctor)"))
.bio_no_oficial <- function(x) {
    t <- .bio_norm(.bio_sin_copula(x))
    grepl("^(curso|cursos|siguio el curso|seminario)\\b", t) ||
        (grepl("\\b(diplomad[oa]|diplomatura|diploma|certificad[oa])\\b", t) &&
            grepl(paste0("\\b(iese|esade|instituto de empresa|ceseden|escuela ",
                "nacional de sanidad|centro de estudios|business school)\\b"),
                t))
}
.bio_profesion_equivalente <- function(perdido, textos) {
    p <- .bio_norm(perdido)
    t <- .bio_norm(paste(textos, collapse = " . "))
    for (r in .BIO_PROF_EQUIV)
        if (grepl(r[1], p, perl = TRUE) && grepl(r[2], t, perl = TRUE))
        return(TRUE)
    FALSE
}

# señal de una entrada de formación: lista(tipo, de, a, antes, despues) o NULL.
# `textos`: texto por legislatura (en orden); `v`: versiones de la persona.
.bio_senal_formacion <- function(e, v) {
    tx <- unlist(e$textos)
    legs <- names(tx)
    niv <- vapply(tx, .bio_nivel, "")
    mat <- lapply(tx, .bio_materia)
    cen <- lapply(tx, .bio_centro)
    mk <- function(tipo, i, j, extra = NULL)
        c(list(tipo = tipo, de = legs[i], a = if (is.na(j))
            NA_character_ else legs[j],
            antes = unname(tx[i]), despues = if (is.na(j))
            NA_character_ else unname(tx[j])), extra)
    # la retirada se descartó (figura después, resumen corto o título
    # equivalente)
    sen <- NULL
    neutra <- FALSE
    # 1. retirada / no terminado: la entrada deja de figurar
    if (e$estado == "desaparece") {
        i <- length(tx)
        ult <- e$hasta
        sig <- v$texto[match(ult, v$legislatura) + 1]
        if (!is.na(sig)) {
            ni <- niv[[i]]
            if (ni %in% .BIO_TERMINADOS && !.bio_no_oficial(tx[[i]])) {
                k0 <- match(ult, v$legislatura) + 1
                sl <- v$legislatura[k0]
                r <- .bio_equivalente(sig, ni, mat[[i]])
                # la versión siguiente y todas las posteriores
                posteriores <- v$texto[seq(k0, nrow(v))]
                # figura después (como título o con menos nivel): sin señal
                if (r$r == "no") for (tp in posteriores[-1]) {
                    rp <- .bio_equivalente(tp, ni, mat[[i]])
                    if (rp$r != "no") { r$r <- "equivalente"
                        break } }
                # resumen mucho más corto que la versión anterior, o
                # profesión/título equivalente que sigue figurando
                corto <- nchar(sig) < 0.5 * nchar(v$texto[k0 - 1])
                if (r$r == "no" &&
                        (corto || .bio_profesion_equivalente(tx[[i]],
                            posteriores))) r$r <- "equivalente"
                if (r$r == "equivalente") neutra <- TRUE
                if (r$r == "no")
                    sen <- mk("retirada", i, NA,
                        list(sig_leg = sl, sig_con_formacion = r$con_formacion,
                            ultima_leg = v$legislatura[nrow(v)]))
                else if (r$r == "rebaja")
                    sen <- mk("rebaja", i, NA,
                        list(sig_leg = sl, sig_texto = r$frag))
            } else if (ni == "en_curso") {
                doc <- grepl("tesis|doctor", .bio_norm(tx[[i]]))
                fr <- .bio_fragmentos(sig)
                nf <- vapply(fr, .bio_nivel, "")
                ok <- if (doc)
                    any(nf == "doctor") else any(nf %in% .BIO_TERMINADOS &
                        vapply(fr, function(f) { m <- .bio_materia(f)
                            !length(mat[[i]]) || !length(m) ||
                                length(intersect(m, mat[[i]])) > 0 }, TRUE))
                if (!ok) sen <- mk("no_terminado", i, NA,
                    list(sig_leg = v$legislatura[match(ult, v$legislatura) +
                        1]))
            }
        }
    }
    # 2. cambios entre redacciones consecutivas distintas
    if (is.null(sen) && !neutra && length(tx) > 1)
        for (i in seq_len(length(tx) - 1)) {
            j <- i + 1
            if (.bio_norm(tx[[i]]) == .bio_norm(tx[[j]])) next
            na <- niv[[i]]
            nb <- niv[[j]]
            if (!na %in% .BIO_TERMINADOS || !nb %in% names(.BIO_RANGO)) next
            if (.BIO_RANGO[[nb]] < .BIO_RANGO[[na]]) { sen <- mk("rebaja", i, j)
                break }
            if (nb %in% .BIO_TERMINADOS) {
                ma <- mat[[i]]
                mb <- mat[[j]]
                mba <- grepl("\\b(mba|master executive)\\b",
                    .bio_norm(tx[[i]])) &&
                    grepl("\\b(mba|master executive)\\b", .bio_norm(tx[[j]]))
                if (!mba && !.bio_materias_compatibles(ma, mb)) {
                    sen <- mk("incompatible", i, j, list(motivo = "materia"))
                    break }
                if (!.bio_centros_compatibles(cen[[i]], cen[[j]])) {
                    sen <- mk("incompatible", i, j, list(motivo = "centro"))
                    break }
                # un segundo título del mismo texto que se pierde («Derecho y en
                # Económicas» → «Derecho»)
                perdidas <- setdiff(ma, mb)
                if (length(perdidas) &&
                        grepl(paste0("\\by (en ",
                            "|licenciad|doctor|graduad|diplomad|master)"),
                            .bio_norm(tx[[i]]))) {
                    resto <- substr(strsplit(.bio_norm(v$texto[match(legs[j],
                        v$legislatura)]), " ")[[1]], 1, 5)
                    if (!all(perdidas %in% resto)) {
                        sen <- mk("retirada", i, j, list(parcial = TRUE))
                        break } }
            }
        }
    sen
}

# --- Sector de la experiencia profesional -------------------------------------

#' Reglas de sector y universidades
#' @export
trayectoria_reglas_sector <- function(reglas = "modelo/trayectoria/sector.csv",
        universidades = "modelo/trayectoria/universidades.csv") {
    r <- utils::read.csv(reglas, stringsAsFactors = FALSE, encoding = "UTF-8")
    u <- utils::read.csv(universidades, stringsAsFactors = FALSE,
        encoding = "UTF-8")
    list(reglas = r[order(r$orden), ], universidades = u)
}

#' Sector de cada entrada profesional de la trayectoria
#'
#' Reglas fijas (`modelo/trayectoria/sector.csv`), en este orden:
#'   situación en excedencia o servicios especiales (no suma años);
#'   vínculo    interino, personal laboral, juez o fiscal, funcionario,
#'              docente universitario, docente no universitario, empresa
#'              pública;
#'   sector     público si el vínculo es de la función pública o una empresa
#'              pública; si se nombra una universidad, su tipo
#'              (`modelo/trayectoria/universidades.csv`, de Wikidata, a falta
#'              del
#'              RUCT); si se nombra una administración u organismo, público; si
#'              dice expresamente privado o una forma de sociedad, privado; si
#'              no, no consta. Un docente universitario o no universitario sin
#'              centro nombrado queda «no consta».
#' @return data.frame sector, vinculo, situacion, organismo (lo que lo decide)
#' @export
trayectoria_sector <- function(texto, reglas = trayectoria_reglas_sector()) {
    r <- reglas$reglas
    u <- reglas$universidades
    casa <- function(p, x) grepl(paste0("(?i)", p), x, perl = TRUE)
    t <- ifelse(is.na(texto), "", texto)
    uno <- function(campo) {
        rr <- r[r$campo == campo, ]
        out <- rep(NA_character_, length(t))
        for (k in seq_len(nrow(rr))) { h <- is.na(out) & casa(rr$patron[k], t)
            out[h] <- rr$valor[k] }
        out
    }
    situacion <- uno("situacion")
    vinculo <- uno("vinculo")
    # universidad nombrada: la de nombre más largo que aparezca. Se compara sin
    # tildes, mayúsculas ni partículas («Universidad Politécnica Valencia» =
    # «Universitat Politècnica de València»); las siglas, con mayúsculas
    # exactas.
    # «… por la Universidad X» es el título obtenido, no un empleo: no decide.
    norm <- function(x)
        paste0(" ", gsub("\\s+", " ",
            gsub("\\b(de|del|la|las|los|el|da|do|d|i|y|e|a)\\b", " ",
                gsub("\\b(universidade|universitat)\\b", "universidad",
                    gsub("[^a-z0-9 ]", " ", tolower(.sin_tildes(x)))))), " ")
    tn <- norm(t)
    titulo <-
        grepl(paste0("(?i)\\bpor (la|el) ",
            "(universidad|universitat|universidade|escuela|escola|instituto)"),
            t,
            perl = TRUE) &
        !vinculo %in% "docente_universitario"
    un <- norm(u$nombre)
    uni <- rep(NA_character_, length(t))
    uni_tipo <- uni
    for (k in seq_len(nrow(u))) {
        sig <- grepl("^[A-Z]{4,6}$", u$nombre[k])
        h <- is.na(uni) & !titulo & if (sig)
            grepl(paste0("\\b", u$nombre[k], "\\b"), t, perl = TRUE)
        else grepl(un[k], tn, fixed = TRUE)
        uni[h] <- u$nombre[k]
        uni_tipo[h] <- u$tipo[k]
    }
    org <- !is.na(uno("organismo"))
    priv <- !is.na(uno("privado"))
    sector <- ifelse(vinculo %in%
        c("interino", "personal_laboral", "juez_fiscal", "funcionario",
            "empresa_publica"), "publico",
        ifelse(!is.na(uni_tipo), uni_tipo,
            ifelse(org, "publico", ifelse(priv, "privado", "no_consta"))))
    sector[sector == "publica"] <- "publico"
    sector[sector == "privada"] <- "privado"
    organismo <- ifelse(!is.na(uni), uni, NA_character_)
    data.frame(sector = sector, vinculo = vinculo, situacion = situacion,
        organismo = organismo, stringsAsFactors = FALSE)
}

# --- Biografía oficial de otra institución (sin verificar) ----------------

#' Cargar como trayectoria las frases de una biografía oficial publicada en una
#' página web
#'
#' Para quien tiene una etapa autonómica o de otra administración que ni el
#' Congreso,
#' ni el Senado ni La Moncloa recogen (p. ej. la biografía de un expresidente en
#' la web
#' de su gobierno autonómico). La página debe estar ya archivada (`ruta`, con
#' sha256 que
#' se calcula aquí). Cada fila es una frase literal de la página; el ámbito y
#' los años
#' los pone quien llama (revisables) y no se infieren de un texto en otra
#' lengua.
#' Solo sustituye lo que antes cargó esta función para esa misma URL.
#' @param filas data.frame `texto`, `ambito`, `anios` (`"1991-1996"` o
#' `"2003;2004"`, NA si no hay).
#' @param url,ruta,titulo Dirección original, copia local archivada y título de
#' la fuente.
#' @param orden0 Primer número de orden (los del Congreso van de 1; La Moncloa
#' 1000; Senado 2000).
#' @export
trayectoria_cargar_pagina <- function(con, ente_id, url, ruta, titulo, filas,
        orden0 = 3000L,
        licencia = NA_character_) {
    stopifnot(all(c("texto", "ambito", "anios") %in% names(filas)),
        file.exists(ruta))
    sha <- digest::digest(file = ruta, algo = "sha256")
    fu <- fuente_por_url(con, url)
    .transaccion(con, {
        if (is.na(fu))
            fu <- alta_fuente(con, "documento_oficial", url,
                descubierto_via = "asistente:claude",
                titulo = titulo, fecha_captura = .ahora(), sha256 = sha,
                ruta_archivo = normalizePath(ruta),
                licencia = if (is.na(licencia)) NULL else licencia)
        DBI::dbExecute(con,
            "DELETE FROM trayectoria WHERE ente_id = ? AND fuente_id = ?",
            params = list(ente_id, fu))
        DBI::dbAppendTable(con, "trayectoria", data.frame(
            id = replicate(nrow(filas), nuevo_id("tra")), ente_id = ente_id,
            fuente_id = fu,
            orden = orden0 + seq_len(nrow(filas)), texto_literal = filas$texto,
            anios = filas$anios,
            ambito = filas$ambito, regla_orden = NA_integer_,
            creado_en = .ahora()))
        .historial(con, "trayectoria", ente_id, "biografia_pagina",
            list(fuente_id = fu, entradas = nrow(filas), sha256 = sha,
                autoria = paste0("asistente:claude, sin verificar (ámbito y ",
                    "años asignados a mano)")))
    })
    invisible(fu)
}

# --- Cargos de Wikidata (P39) en la trayectoria de referencia (sin verificar) -

#' Cargar los cargos de Wikidata (P39) como trayectoria de referencia
#'
#' `wikidata_ficha_cargar()` solo trae empleador (P108), ocupación (P106) y
#' estudios
#' (P69): los cargos (presidente autonómico, consejero, diputado de un
#' parlamento
#' autonómico, eurodiputado, concejal, alcalde…) quedaban fuera. Regla
#' `regla:wd-p39-v1`, desde el extracto local (`personas_decl.tsv.gz`,
#' `personas.jsonl.gz`):
#'   - excluye diputado y senador de España (ya salen de las fichas del Congreso
#'     y el Senado);
#'   - un cargo genérico («presidente», «secretario general»…) solo se carga si
#'     Wikidata dice
#'     de qué organismo (P2389, P642 o P1001) y se publica como «presidente ·
#'     organismo»;
#'   - fuera los que no son cargo político (académico, catedrático, rector,
#'     profesor);
#'   - ámbito `partido` si es del partido, `publico` si no; años = año de inicio
#'     y de fin (el fin
#'     abierto de Wikidata cuenta solo el año de inicio al sumar años, nunca
#'     hasta hoy).
#' Es referencia, no prueba. Sustituye solo lo de `propiedad = 'P39'`. Deshacer:
#' `DELETE FROM wd_trayectoria WHERE propiedad = 'P39'`.
#' @param org Ruta de un TSV `qid, cargo, organismo` ya extraído de
#' `personas.jsonl.gz` (jq).
#' @param aplicar `FALSE` (por defecto): solo devuelve las filas.
#' @export
wd_p39_cargar <- function(con, org, aplicar = FALSE) {
    en <- DBI::dbGetQuery(con,
        paste0("SELECT DISTINCT wikidata_qid AS qid FROM ente WHERE tipo = ",
            "'persona' AND wikidata_qid IS NOT NULL"))
    d <- .wd_tsv("personas_decl.tsv.gz", en$qid)
    d <- d[d$prop == "P39" & !d$valor %in% c("Q18171345", "Q19323171"), ]
    o <- utils::read.delim(org, header = FALSE,
        col.names = c("qid", "valor", "org"), colClasses = "character",
        quote = "", na.strings = "")
    # el mismo cargo puede repetirse con organismos distintos: se empareja por
    # orden de aparición
    # (el TSV de jq y personas_decl salen de las mismas declaraciones, en el
    # mismo orden)
    k <- function(x)
        paste(x$qid, x$valor,
            stats::ave(seq_len(nrow(x)), x$qid, x$valor, FUN = seq_along))
    stopifnot(all(table(paste(o$qid,
        o$valor)) [unique(paste(d$qid, d$valor))] ==
        table(paste(d$qid, d$valor))[unique(paste(d$qid, d$valor))]))
    d$org <- o$org[match(k(d), k(o))]
    et <- .wd_etiquetas(unique(c(d$valor, d$org[!is.na(d$org)])))
    d$cargo <- unname(et[d$valor])
    d$organismo <- unname(et[d$org])
    GENERICO <-
        paste0("^(presidente|presidenta|vicepresidente|vicepresidenta|",
                "secretario general|secretaria general|secretario|director|",
                "directora|portavoz|miembro|diputado|alcalde|alcaldesa|",
                "concejal|ministro|ministra|consejero|consejera|consejero ",
                "autonómico)$")
    NO_POLITICO <- "acad[eé]mic|catedr[aá]tic|rector|profesor"
    d <- d[!is.na(d$cargo) & !grepl(NO_POLITICO, d$cargo, ignore.case = TRUE), ]
    gen <- grepl(GENERICO, d$cargo, ignore.case = TRUE)
    d <- d[!(gen & is.na(d$organismo)), ]
    gen <- grepl(GENERICO, d$cargo, ignore.case = TRUE)
    d$etiqueta <- ifelse(gen, paste0(d$cargo, " · ", d$organismo), d$cargo)
    anio <- function(x)
        ifelse(is.na(x), NA_character_, substr(sub("^\\+", "", x), 1, 4))
    out <- data.frame(qid = d$qid, propiedad = "P39", item_qid = d$valor,
        etiqueta = d$etiqueta, desde = anio(d$inicio), hasta = anio(d$fin),
        ambito = ifelse(grepl("partido|comit[eé]|ejecutiva|junta directiva",
            paste(d$etiqueta, d$organismo), ignore.case = TRUE),
            "partido", "publico"),
        regla_orden = NA_integer_, referencias = 0L, stringsAsFactors = FALSE)
    out$desde[!is.na(out$desde) & out$desde %in% c("", "0000")] <- NA
    out <- out[!duplicated(out[,
        c("qid", "propiedad", "item_qid", "desde", "etiqueta")]), ]
    # clave primaria (qid, propiedad, item_qid, desde): si coincide con otra
    # fila, se queda la primera
    out <- out[!duplicated(out[, c("qid", "propiedad", "item_qid", "desde")]) |
        is.na(out$desde), ]
    out <- out[!(is.na(out$desde) &
        duplicated(out[, c("qid", "item_qid", "etiqueta")])), ]
    if (!aplicar) return(out)
    previo <- .como_conector("asistente:claude")
    on.exit(.restaurar_usuario(previo), add = TRUE)
    .transaccion(con, {
        DBI::dbExecute(con,
            "DELETE FROM wd_trayectoria WHERE propiedad = 'P39'")
        DBI::dbAppendTable(con, "wd_trayectoria", out)
        .historial(con, "wd_trayectoria", "*", "wd_p39",
            list(filas = nrow(out), personas = length(unique(out$qid)),
                regla = "regla:wd-p39-v1"))
    })
    message(sprintf("Wikidata P39: %d cargos de %d personas", nrow(out),
        length(unique(out$qid))))
    invisible(out)
}
