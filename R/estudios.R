# =============================================================================
# Estudios: dónde estudió cada persona (VERDAD; lo usa también RATIOS)
# =============================================================================
#
# Historia de estudios documentada: centro, etapa, años si constan, título y
# titularidad del centro (pública, concertada, privada, privada religiosa).
# Cada fila guarda el texto literal y su fuente. Nada lo decide un modelo.
#
# Capas
#   primaria    frases de las biografías oficiales (tabla `trayectoria`:
#               Congreso, Senado, La Moncloa) que nombran un centro. El texto
#               literal no se reescribe; si la biografía se partió en una
#               abreviatura («Colegio de los PP. Escolapios»), se une con la
#               fila siguiente tal y como estaba en el original.
#               Autoría: regla:estudios-bio-v1.
#   referencia  Wikidata P69 (educado en) del extracto local del volcado,
#               solo para QID verificados (ente.wikidata_qid), con P580/P582
#               (desde/hasta) y P512 (título).
#               estudios_wikidata() (R/estudios_wikidata.R) lo deja
#               en fuentes/ESTUDIOS/ con sha256. Autoría:
#               regla:estudios-wikidata-v1.
#
# Titularidad del centro, por orden (la primera que decide gana):
#   1. modelo/ratios/centros.csv con `verificado_por` relleno (persona).
#   2. Clase P31 del centro en Wikidata (modelo/verdad/estudios_clases_wd.csv).
#   3. modelo/trayectoria/universidades.csv (Wikidata P31, por nombre).
#   4. Patrones del nombre (modelo/verdad/estudios_titularidad.csv).
#   5. centros.csv sin verificar (asistente:claude): se usa, marcada.
# Etapa: palabras del tramo de la frase (modelo/verdad/estudios_etapa.csv) y,
# si no las hay, el tipo de centro (colegio/instituto → escolar,
# universidad → universidad, escuela de negocios → posgrado).
#
# API
#   estudios_cargar(con, seco = TRUE) → filas de persona_estudio (y las graba si
#   seco = FALSE)
#   estudios_centros(est, escribir)    → modelo/ratios/centros.csv regenerado
#   estudios_cobertura(con, est) → personas con etapa, por etapa y legislatura
# =============================================================================

.EST_DIR_WD <- "fuentes/ESTUDIOS"
.EST_CENTROS <- "modelo/ratios/centros.csv"
.EST_PART <- c("de", "del", "la", "las", "los", "el", "y", "i", "e", "d", "l",
    "en", "the", "of")

# Palabra que abre el nombre de un centro
.EST_RE_CENTRO <- paste0(
    "(?i)(?<![\\p{L}])(",
    "real colegio|colegio mayor|colegio|col\\.|instituto|institut|",
    "i\\.\\s?e\\.\\s?s\\.?|ies(?=\\s)|i\\.\\s?n\\.\\s?b\\.?|inb(?=\\s)|",
    "liceo|lyc[ée]e|gymnasium|ikastola|escuelas?|escola|seminario|",
    "conservatorio|academia|",
    "universidad|universitat|universidade|unibertsitatea|university|",
    "universit[ée]|universit[àa]|universit[äa]t|",
    "facultad|college|school|business school|",
    "uned|icade|icai|esade|iese|cunef|esic|eoi|inap|ceu|deusto|comillas|ucm|",
    "uam|upm|uc3m|urjc|uab|upf|upv|ehu|uoc|unir|udima|",
    # Colegios nombrados por la orden («en los Salesianos de Salamanca»)
    "(?:(?<=los )|(?<=las )|(?<=en ))(?:salesian[oa]s|escolapi[oa]s|jesuitas|",
    "maristas|agustin[oa]s|dominic[oa]s|marianistas|teresianas|",
    "ursulinas|carmelitas|claretianos|corazonistas|capuchinos|",
    "franciscan[oa]s|escuelas p[ií]as|hermanos de la salle|la salle)",
    ")(?![\\p{L}])"
)

# Fin del nombre del centro
.EST_RE_FIN <- paste0(
    "(?i)[,;:()\\[\\]\"«»]|\\.\\s|\\s-\\s|\\s(desde|entre|donde|durante|",
    "hasta|con|como|y (en|por|el|la|los|las|se|posteriormente|despu[ée]s)|",
    "en (el (a[ñn]o|curso) )?(19|20)\\d\\d|en el a[ñn]o|(19|20)\\d\\d|e (en|",
    "por)|adscrit[oa]|dependiente|tambi[ée]n|as[íi] como|obteniendo|siendo|",
    "para)\\b|\\sy\\s+(licenci|diplom|doctor|m[áa]ster|master|grad|posgrado|",
    "postgrado|curso|estudi|program)"
)

# Colegios profesionales y otras cosas con nombre de centro que no son de
# estudios
.EST_RE_NO <- paste0(
    "(?i)^((ilustre |real )?colegio[^,]*\\b(abogad|abogac|economist|ingenier|",
    "m[ée]dic|arquitect|farmac|gestor|notari|procurador|doctores y ",
    "licenciados|graduados sociales|secretari)|colegios? (oficial|",
    "profesional|notarial)|ilustres? colegio|colegio (oficial )?de (abogad|",
    "ingenier|economist|m[ée]dic|arquitect|graduad|procurador|notari|",
    "registrador|secretari|polit[óo]log|periodist|farmac|veterinari|enfermer|",
    "agentes|gestores|administrador|titulad|doctores|licenciad|aparejador|",
    "perit|odont|psic[óo]log|soci[óo]log|educador|trabajo social|diplomad|",
    "fisioterap|qu[íi]mic|f[íi]sic|ge[óo]log|bi[óo]log|dentist|ópticos|",
    "opticos|corredores|mediadores|habilitad)|",
    "colegios? de (huesca|zaragoza|madrid|barcelona)|escuela de pr[áa]ctica ",
    "jur[íi]dica del colegio|instituto nacional de (estad|empleo|la ",
    "seguridad|industria|previsi[óo]n|hidrocarburos|reforma)|instituto de (",
    "la mujer|la juventud|cr[ée]dito oficial)|universidad (popular|de verano|",
    "internacional men[ée]ndez pelayo de verano))"
)

# Fila de biografía que habla de estudios (para las no clasificadas como
# formación)
.EST_RE_ESTUDIO <- paste0("(?i)\\b(estudi|alumn|curs[óo]|cursa|bachiller|",
    "licenci|diplomad|doctor|m[áa]ster|master|graduad|se form[óo]|",
    "formaci[óo]n|ense[ñn]anza|egb|bup|cou|promoci[óo]n|titulad|carrera)")
.EST_RE_CARGO <- paste0("(?i)\\b(president|secretari|vicepresident|consejer|",
    "conseller|director|decan|rector|profesor|catedr[áa]tic|agregad|tutor|",
    "investigador|miembro|vocal|coordinador|responsable|jefe|delegad|",
    "represent|patron|socio|asesor|colaborador|ponente|docente|maestr[oa] en|",
    "trabaj)")

# Abreviaturas tras las que la biografía se partió por error
.EST_RE_ABREV <- paste0("(?i)(\\b(pp|mm|hh|rr|ss|ntra|nra|ntro|sra|sta|sto|",
    "stma|sdo|inmac|ss\\.cc|cc|dña|d|s|dr|stmo|n|i\\.e|e\\.g\\.b|b\\.u|c\\.o|",
    "i\\.n\\.b))$")

.est_plano <- function(x) {
    x <- tolower(iconv(x, "UTF-8", "ASCII//TRANSLIT", sub = ""))
    gsub("\\s+", " ", trimws(gsub("[^a-z0-9 ]", " ", x)))
}
.est_clave <- function(x) vapply(strsplit(.est_plano(x), " ", fixed = TRUE),
    function(w)
    paste(w[nzchar(w) & !w %in% .EST_PART], collapse = " "), "")

.est_leer <- function(ruta) utils::read.csv(ruta,
    stringsAsFactors = FALSE, encoding = "UTF-8",
    colClasses = "character", na.strings = character()
)

# --- Capa primaria: biografías oficiales -------------------------------------

# Filas de trayectoria con la continuación de las abreviaturas unida
.est_frases <- function(con) {
    t <- DBI::dbGetQuery(con, "SELECT t.id, t.ente_id, t.fuente_id, t.orden,
            t.texto_literal, t.anios, t.ambito, f.url_original AS url
        FROM trayectoria t
        JOIN fuente f ON f.id = t.fuente_id
        JOIN ente e ON e.id = t.ente_id AND e.tipo = 'persona'
        ORDER BY t.ente_id, t.orden")
    t$literal <- t$texto_literal
    t$ids <- t$id
    t$quitar <- FALSE
    sig <- c(t$ente_id[-1] == t$ente_id[-nrow(t)] & t$orden[-1] ==
        t$orden[-nrow(t)] + 1L, FALSE)
    for (i in which(sig &
        grepl(.EST_RE_ABREV, trimws(t$texto_literal), perl = TRUE))) {
        j <- i + 1L
        if (t$quitar[i]) next
        t$literal[i] <- paste0(t$literal[i], ". ", t$texto_literal[j])
        t$ids[i] <- paste(t$id[i], t$id[j], sep = "|")
        t$anios[i] <- ifelse(is.na(t$anios[i]), t$anios[j], t$anios[i])
        t$quitar[j] <- TRUE
    }
    t <- t[!t$quitar, ]
    ok <- t$ambito == "formacion" |
        (t$ambito %in% c("personal", "sin_clasificar") &
            grepl(.EST_RE_ESTUDIO, t$literal, perl = TRUE) &
            !grepl(paste0("^\\W*", substring(.EST_RE_CARGO, 5)), t$literal,
                perl = TRUE, ignore.case = TRUE))
    t[ok & grepl(.EST_RE_CENTRO, t$literal, perl = TRUE), ]
}

# Años de un tramo de texto (o del campo anios de la trayectoria)
.est_anios <- function(x, anios = NA) {
    a <- as.integer(regmatches(x,
        gregexpr("(?<!\\d)(19[2-9]\\d|20[0-2]\\d)(?!\\d)", x,
            perl = TRUE))[[1]])
    if (!length(a) &&
        !is.na(anios)) a <- as.integer(strsplit(anios, "[-;]")[[1]])
    a <- a[!is.na(a)]
    if (!length(a)) return(c(NA_integer_, NA_integer_))
    if (length(a) == 1) return(c(NA_integer_, a))
    c(min(a), max(a))
}

.est_etapa_texto <- function(x, reglas) {
    for (k in seq_len(nrow(reglas)))
        if (grepl(paste0("(?i)", reglas$patron[k]), x,
            perl = TRUE)) return(reglas$etapa[k])
    NA_character_
}

.est_etapa_centro <- function(centro) {
    p <- .est_plano(centro)
    if (grepl(paste0("^(colegio mayor|colegio universitario|real colegio ",
        "universitario|instituto universitario)"), p)) return("universidad")
    if (grepl(paste0("^(colegio|col|real colegio|i e s|ies|i n b|inb|liceo|",
        "lycee|gymnasium|ikastola|instituto (de )?(ensenanza|bachillerato|",
        "educacion secundaria))\\b"), p)) return("escolar")
    if (grepl(paste0("^(universi|facultad|uned|icai|ucm|uam|upm|uc3m|urjc|",
        "uab|upf|upv|ehu|uoc|unir|udima|deusto|comillas|college|ceu)"),
        p)) return("universidad")
    if (grepl(paste0("(business school|escuela de negocios|^iese|^esade|",
        "^cunef|^esic|^eoi|^icade|instituto de empresa|escuela de ",
        "organizacion industrial|^inap|escuela de alta direccion)"),
        p)) return("posgrado")
    if (grepl(paste0("^escuela (tecnica superior|universitaria|de ingenier|",
        "normal|de magisterio|de arquitectura)"), p)) return("universidad")
    "otra"
}

# Centros nombrados en una frase: nombre, posición y tramo de contexto
.EST_RE_ABREV_NOMBRE <- paste0("(?i)(?<!\\p{L})(pp|mm|hh|rr|ss|ntra|nra|ntro|",
    "sra|sto|sta|soc|inst|univ|sdo|cc|dña|esc|tec|sup|nac|pol|fac|dr|sr|st|",
    "ste|i|e|s|n|p|m|c|b|u|o)\\.(?=\\s?\\p{L})")
.est_centros_frase <- function(x) {
    x0 <- x
    # mismo largo: las posiciones no cambian
    x <- gsub(.EST_RE_ABREV_NOMBRE, "\\1\u00a7", x, perl = TRUE)
    m <- gregexpr(.EST_RE_CENTRO, x, perl = TRUE)[[1]]
    if (m[1] < 0) return(NULL)
    ini <- as.integer(m)
    out <- list()
    for (k in seq_along(ini)) {
        resto <- substring(x, ini[k])
        f <- regexpr(.EST_RE_FIN, substring(resto, 2), perl = TRUE)
        nom <- trimws(if (f > 0) substr(resto, 1, f) else resto)
        nom <- sub("[\\s.\u00a7]+$", "", nom, perl = TRUE)
        i0 <- ini[k]
        # Nombres en inglés con la palabra al final («Cornell University», «ENAE
        # Business School»)
        if (grepl(paste0("(?i)^(university|college|school|business school)(",
            "\\s+(of|for|in)\\b|$)"), nom, perl = TRUE) || nchar(nom) <= 16 &&
            grepl("(?i)^(university|college|business school|school)", nom,
                perl = TRUE)) {
            pre <- regmatches(substr(x, 1, i0 - 1L),
                regexpr("(?:\\p{Lu}[\\p{L}'&\u00a7-]*\\s+){1,4}$",
                    substr(x, 1, i0 - 1L), perl = TRUE))
            if (length(pre) && nzchar(pre)) {
                i0 <- i0 - nchar(pre)
                nom <- paste0(pre, nom)
            }
        }
        out[[k]] <- data.frame(centro = nom, ini = i0, fin = i0 + nchar(nom) -
            1L)
    }
    d <- do.call(rbind, out)
    # Un centro dentro del nombre de otro («Escuela … de la Universidad de X» se
    # queda en los dos;
    # «Instituto Ramiro» tras «el instituto» no se repite)
    d <- d[!vapply(seq_len(nrow(d)),
        function(i) any(d$ini < d$ini[i] & d$fin >= d$fin[i]), TRUE), ,
        drop = FALSE]
    d <- d[!grepl(.EST_RE_NO, d$centro, perl = TRUE), , drop = FALSE]
    d <- d[nchar(d$centro) >= 3 &
        !grepl(paste0("(?i)^(escuelas?|colegio|instituto|universidad|",
            "facultad|academia|school|college)$"), d$centro, perl = TRUE), ,
        drop = FALSE]
    # Facultad sin universidad cuando la frase ya nombra la universidad
    if (nrow(d) > 1 && any(grepl("(?i)^univ", d$centro, perl = TRUE)))
        d <- d[!grepl("(?i)^facultad", d$centro, perl = TRUE), , drop = FALSE]
    if (!nrow(d)) return(NULL)
    d$centro <- substring(x0, d$ini, d$fin)
    x <- x0
    d$antes <- substring(x, c(1L, head(d$fin, -1) + 1L), d$ini - 1L)
    d$despues <- substring(x, d$fin + 1L, c(d$ini[-1] - 1L, nchar(x)))
    # El contexto de cada centro no cruza un punto y seguido
    d$antes <- sub("^.*\\.\\s+(?=\\p{Lu})", "", d$antes, perl = TRUE)
    d$despues <- sub("\\.\\s+\\p{Lu}.*$", "", d$despues, perl = TRUE)
    d
}

.est_titulo <- function(antes) {
    s <- trimws(sub(paste0("(?i)\\s*(,|\\(|:|-)?\\s*((obtenido |cursad[oa] |",
        "realizad[oa] |expedido )?(por|en|de|del) (la|el|los|las)?|en|por|",
        "del|de la|de|,|\\(|:|-)?\\s*$"), "", antes, perl = TRUE))
    s <- sub(paste0("(?i)^.*\\b(y|e|tambi[ée]n|adem[áa]s)\\s+(?=(licenci|",
        "diplom|doctor|m[áa]ster|grad|ingen))"), "", s, perl = TRUE)
    if (!grepl(paste0("(?i)(licenci|diplom|doctor|m[áa]ster|master|mba|grad|",
        "ingenier|arquitect|t[íi]tulo|programa|curso|posgrado|postgrado|",
        "especialista|experto|bachiller|magisterio|maestr)"), s,
        perl = TRUE)) return(NA_character_)
    substr(s, 1, 160)
}

.est_bio <- function(con, reg_etapa) {
    t <- .est_frases(con)
    filas <- lapply(seq_len(nrow(t)), function(i) {
        d <- .est_centros_frase(t$literal[i])
        if (is.null(d)) return(NULL)
        et <- vapply(seq_len(nrow(d)), function(k) {
            e <- .est_etapa_texto(paste(d$antes[k], d$centro[k]), reg_etapa)
            if (is.na(e) && nrow(d) == 1) e <- .est_etapa_texto(t$literal[i],
                reg_etapa)
            if (is.na(e)) e <- .est_etapa_centro(d$centro[k])
            e
        }, "")
        an <- t(vapply(seq_len(nrow(d)), function(k) .est_anios(
            paste(d$despues[k], d$antes[k]),
            if (nrow(d) == 1) t$anios[i] else NA
        ), integer(2)))
        data.frame(
            ente_id = t$ente_id[i], centro = d$centro, etapa = et,
            desde = an[, 1], hasta = an[, 2],
            titulo = ifelse(et %in% c("universidad", "posgrado", "fp"),
                vapply(d$antes, .est_titulo, ""), NA_character_),
            literal = t$literal[i], capa = "primaria",
            fuente_id = t$fuente_id[i],
            trayectoria_id = t$ids[i], url = t$url[i],
            creado_por = "regla:estudios-bio-v1", stringsAsFactors = FALSE
        )
    })
    do.call(rbind, filas)
}

# --- Capa de referencia: Wikidata P69 ----------------------------------------

.est_wd_leer <- function(dir = .EST_DIR_WD) {
    man <- jsonlite::read_json(file.path(dir, "manifiesto.json"))
    for (n in names(man$sha256))
        if (digest::digest(file = file.path(dir, n), algo = "sha256") !=
            man$sha256[[n]])
            stop("sha256 distinto en ", n,
                ": vuelve a correr estudios_wikidata() (R/estudios_wikidata.R)")
    rd <- function(n) utils::read.delim(file.path(dir, n),
        colClasses = "character", quote = "",
        na.strings = character(), encoding = "UTF-8"
    )
    edu <- if (file.exists(file.path(dir,
        "educacion_wd.tsv"))) rd("educacion_wd.tsv") else NULL
    # Ficha de todos los centros conocidos (los de P69 primero) para reconocer
    # por nombre y subir a la institución madre
    list(estudios = rd("estudios_wd.tsv"), centros = rd("centros_wd.tsv"),
        etiquetas = rd("etiquetas_wd.tsv"), educacion = edu)
}

.est_wd <- function(con, wd, clases) {
    e <- DBI::dbGetQuery(con, "SELECT id AS ente_id, wikidata_qid AS qid
        FROM ente
        WHERE tipo = 'persona' AND wikidata_qid IS NOT NULL")
    x <- merge(wd$estudios, e, by = "qid")
    x <- x[x$rango != "d", ] # rango «deprecated» fuera
    # Fuera los valores que son una clase genérica («escuela secundaria») o no
    # son un centro de estudios
    x <- x[!x$centro %in% clases$clase, ]
    if (!nrow(x)) return(NULL)
    et <- stats::setNames(wd$etiquetas$etiqueta, wd$etiquetas$qid)
    c31 <- stats::setNames(wd$centros$p31, wd$centros$centro)
    etapa <- vapply(seq_len(nrow(x)), function(i) {
        g <- paste(et[strsplit(x$grado[i], "|", fixed = TRUE)[[1]]],
            collapse = " ")
        if (grepl(paste0("(?i)(m[áa]ster|master|doctor|mba|posgrado|",
            "postgrado|ph\\.?d|llm)"), g, perl = TRUE)) return("posgrado")
        if (grepl(paste0("(?i)(licenciatura|grado|bachelor|diplomatura|",
            "ingenier|arquitect)"), g, perl = TRUE)) return("universidad")
        if (grepl("(?i)bachiller", g, perl = TRUE)) return("bachillerato")
        cl <- strsplit(c31[[x$centro[i]]] %||% "", "|", fixed = TRUE)[[1]]
        e2 <- clases$etapa[match(cl, clases$clase)]
        e2 <- e2[!is.na(e2) & nzchar(e2)]
        if (length(e2)) return(e2[1])
        .est_etapa_centro(et[[x$centro[i]]] %||% "")
    }, "")
    lab <- unname(et[x$centro])
    edu <- etapa != "otra" | grepl(.EST_RE_CENTRO, lab, perl = TRUE) |
        grepl(paste0("(?i)(escuela|school|instituto|institut|academia|centro ",
            "de estudios|conservatorio|seminario)"), lab, perl = TRUE)
    edu <- edu & !grepl(.EST_RE_NO, lab, perl = TRUE)
    x <- x[edu, ]
    etapa <- etapa[edu]
    tit <- vapply(x$grado, function(g) if (!nzchar(g)) NA_character_ else
        paste(et[strsplit(g, "|", fixed = TRUE)[[1]]], collapse = "; "), "")
    data.frame(
        ente_id = x$ente_id, centro = unname(et[x$centro]),
        centro_qid = x$centro, etapa = etapa,
        desde = suppressWarnings(as.integer(x$desde)),
        hasta = suppressWarnings(as.integer(x$hasta)), titulo = unname(tit),
        literal = paste0(
            "Wikidata P69 (educado en): ", unname(et[x$centro]), " [", x$centro,
            "]", ifelse(nzchar(x$desde), paste0("; P580 ", x$desde), ""),
            ifelse(nzchar(x$hasta), paste0("; P582 ", x$hasta), ""),
            ifelse(nzchar(x$grado), paste0("; P512 ", unname(tit)), "")
        ),
        capa = "referencia", fuente_id = NA_character_,
        trayectoria_id = NA_character_,
        url = paste0("https://www.wikidata.org/wiki/", x$qid, "#P69"),
        creado_por = "regla:estudios-wikidata-v1", stringsAsFactors = FALSE
    )
}

# --- Titularidad
# ---------------------------------------------------------------

# Índice nombre → QID: centros.csv, universidades.csv y etiquetas de los centros
# de Wikidata
.est_indice <- function(wd, cen, univ, alias = NULL) {
    n <- rbind(
        if (!is.null(alias) &&
            nrow(alias)) data.frame(clave = .est_clave(alias$nombre),
                qid = alias$qid),
        data.frame(clave = .est_clave(cen$nombre), qid = cen$qid),
        if (nrow(cen)) do.call(rbind, lapply(seq_len(nrow(cen)), function(i) {
            a <- strsplit(cen$alias[i], "|", fixed = TRUE)[[1]]
            if (length(a)) data.frame(clave = .est_clave(a), qid = cen$qid[i])
        })),
        data.frame(clave = .est_clave(univ$nombre), qid = univ$qid),
        data.frame(clave = .est_clave(wd$centros$es), qid = wd$centros$centro),
        data.frame(clave = .est_clave(wd$centros$en), qid = wd$centros$centro),
        data.frame(clave = .est_clave(wd$centros$ca), qid = wd$centros$centro),
        .est_indice_edu(wd$educacion)
    )
    # Si un nombre da varios QID, gana el de la fuente de más prioridad (orden
    # de arriba)
    n <- n[nzchar(n$clave) & nzchar(n$qid), ]
    n[!duplicated(n$clave), ]
}

# Nombres exactos de la lista de instituciones educativas de Wikidata (solo los
# que no son ambiguos: un nombre = un QID,
# y solo clase «motivo = clase», no los padres). Prioridad más baja que
# centros.csv y que los centros de P69.
.est_indice_edu <- function(edu) {
    if (is.null(edu)) return(NULL)
    edu <- edu[edu$motivo == "clase", ]
    x <- rbind(
        data.frame(clave = .est_clave(edu$es), qid = edu$centro),
        data.frame(clave = .est_clave(edu$en), qid = edu$centro),
        data.frame(clave = .est_clave(edu$ca), qid = edu$centro),
        data.frame(clave = .est_clave(edu$mul), qid = edu$centro)
    )
    x <- unique(x[nzchar(x$clave) & lengths(strsplit(x$clave, " ")) >= 2, ])
    x[!(x$clave %in% x$clave[duplicated(x$clave)]), ]
}

# «Facultad de Derecho de la Universidad de Sevilla» → «Universidad de Sevilla»
# (solo si el nombre exacto está en el índice)
.est_universidad_de <- function(centro) {
    m <- regmatches(centro,
        regexec(paste0("(?i)\\b(?:facultad|escuela|escola|facultade|",
            "instituto|colegio mayor|centro)\\b.*?\\b(universidad|",
            "universitat|universidade|university)\\s+(?:de la |de |del |d')?(",
            ".+)$"), centro, perl = TRUE))
    vapply(m,
        function(x) if (length(x) == 3) paste0(x[2], " de ",
            sub("\\s+(en|con|y|-|·).*$", "", x[3])) else NA_character_, "")
}

.est_qid_nombre <- function(centro, idx) {
    k <- .est_clave(centro)
    q <- idx$qid[match(k, idx$clave)]
    # «Facultad de X de la Universidad de Y»: el centro es la universidad Y
    # (nombre exacto en el índice)
    for (i in which(is.na(q))) {
        u <- .est_universidad_de(centro[i])
        if (!is.na(u)) {
            uq <- idx$qid[match(.est_clave(u), idx$clave)]
            if (!is.na(uq)) q[i] <- uq
        }
    }
    # Nombre con cola («Universidad de Oviedo Ingeniero Civil»): el prefijo más
    # largo (2 palabras o más) que es un nombre exacto del índice
    for (i in which(is.na(q))) {
        w <- strsplit(k[i], " ")[[1]]
        if (length(w) > 2 && w[1] %in%
            c("universidad", "universitat", "universidade", "university",
                "universite", "universita")) {
            for (n in min(length(w) - 1, 6):2) {
                uq <- idx$qid[match(paste(w[1:n], collapse = " "), idx$clave)]
                if (!is.na(uq)) {
                    q[i] <- uq
                    break
                }
            }
        }
    }
    # Prefijo único: «Universidad Complutense» → «Universidad Complutense de
    # Madrid» (3 palabras o más)
    for (i in which(is.na(q) & lengths(strsplit(k, " ")) >= 2)) {
        c2 <- unique(idx$qid[startsWith(idx$clave, paste0(k[i], " "))])
        if (length(c2) == 1) q[i] <- c2
    }
    q
}

.est_titularidad <- function(est, wd, cen, univ, clases, reg_tit) {
    est$titularidad <- "no_consta"
    est$titularidad_via <- NA_character_
    alias <- if (file.exists("modelo/verdad/estudios_alias.csv")) .est_leer(
        "modelo/verdad/estudios_alias.csv") else NULL
    idx <- .est_indice(wd, cen, univ, alias)
    sin <- is.na(est$centro_qid)
    est$centro_qid[sin] <- .est_qid_nombre(est$centro[sin], idx)
    pon <- function(i, t, via) {
        i <- i & est$titularidad == "no_consta" & !is.na(t) & nzchar(t) & t !=
            "no_consta"
        est$titularidad[i] <<- t[i]
        est$titularidad_via[i] <<- via
    }
    # 0. El texto literal dice «concertado»
    pon(
        est$capa == "primaria" &
        grepl("(?i)\\bconcertad[oa]\\b", est$literal, perl = TRUE),
        rep("concertada", nrow(est)), "regla:estudios-titularidad-v1 (literal)"
    )
    # 1. centros.csv verificado
    ver <- cen[nzchar(cen$verificado_por) & nzchar(cen$qid), ]
    pon(TRUE, ver$titularidad[match(est$centro_qid, ver$qid)],
        "modelo/ratios/centros.csv (verificado)")
    # 2. Clase P31 del centro
    fi <- rbind(
        wd$centros[c("centro", "p31", "p749", "p127", "p361")],
        if (!is.null(wd$educacion)) wd$educacion[c("centro", "p31", "p749",
            "p127", "p361")]
    )
    fi <- fi[!duplicated(fi$centro), ]
    c31 <- stats::setNames(fi$p31, fi$centro)
    padres <- stats::setNames(paste(fi$p749, fi$p361, fi$p127, sep = "|"),
        fi$centro)
    tit_q <- function(q) { # titularidad por la clase P31 de q
        if (is.na(q) || is.na(c31[q])) return(NA_character_)
        cl <- strsplit(c31[[q]], "|", fixed = TRUE)[[1]]
        t <- unique(clases$titularidad[match(cl, clases$clase)])
        t <- t[!is.na(t) & nzchar(t)]
        if ("privada_religiosa" %in% t) return("privada_religiosa")
        if (length(t) == 1) t else NA_character_
    }
    t31 <- vapply(est$centro_qid, tit_q, "")
    pon(TRUE, t31, "regla:centros-wikidata-v1 (P31)")
    # 2b. Sin clase con titularidad: la de la institución madre en Wikidata
    # (P749 organización matriz, P361 parte de, P127 propietario), hasta 2
    # niveles
    tpad <- vapply(est$centro_qid, function(q) {
        nivel <- q
        for (k in 1:2) {
            p <- unique(unlist(strsplit(padres[nivel[!is.na(nivel)]], "|",
                fixed = TRUE)))
            p <- p[nzchar(p) & !is.na(p)]
            t <- unique(stats::na.omit(vapply(p, tit_q, "")))
            t <- t[nzchar(t)]
            if (length(t) == 1) return(t)
            if (length(t) > 1 || !length(p)) return(NA_character_)
            nivel <- p
        }
        NA_character_
    }, "")
    pon(TRUE, tpad, "regla:centros-wikidata-v1 (P31 de la institución madre)")
    # 3b. Catálogo de centros de las comunidades con directorio abierto (nombre
    # + municipio en el literal)
    cat_t <- .est_catalogo_tit(est$centro, est$literal, .est_catalogo_leer())
    pon(TRUE, cat_t, "regla:estudios-catalogo-v1 (directorio autonómico)")
    # 3. universidades.csv
    pon(TRUE, univ$tipo[match(est$centro_qid, univ$qid)],
        "modelo/trayectoria/universidades.csv")
    # 4. Patrones del nombre (solo centros españoles o sin QID extranjero)
    nom <- ifelse(is.na(est$centro), "", est$centro)
    for (k in seq_len(nrow(reg_tit)))
        pon(
            grepl(paste0("(?i)", reg_tit$patron[k]), nom, perl = TRUE) &
                (!nzchar(reg_tit$etapas[k]) | est$etapa %in%
                    strsplit(reg_tit$etapas[k], "|", fixed = TRUE)[[1]]) &
                (reg_tit$capa[k] == "" | est$capa == reg_tit$capa[k]),
            rep(reg_tit$titularidad[k], nrow(est)),
            paste0("regla:estudios-titularidad-v1 (", reg_tit$orden[k], ")")
        )
    # 5. centros.csv sin verificar (propuesta del asistente)
    nov <- cen[!nzchar(cen$verificado_por) & nzchar(cen$qid), ]
    pon(TRUE, nov$titularidad[match(est$centro_qid, nov$qid)],
        "modelo/ratios/centros.csv (asistente:claude, sin verificar)")
    nn <- cen[!nzchar(cen$qid), ]
    pon(TRUE,
        nn$titularidad[match(.est_clave(est$centro), .est_clave(nn$nombre))],
        "modelo/ratios/centros.csv (por nombre)")
    est
}

# --- Capa primaria: TESEO (tesis doctorales)
# -----------------------------------------
# titulo_tesis (R/titulos.R): ficha oficial de TESEO archivada con sha256. Solo
# coincidencias por nombre completo
# y leídas a los 22 años o más; la universidad de la tesis es el centro y la
# etapa es «posgrado». Es un candidato:
# la coincidencia es por nombre (puede haber homónimos).
# regla:estudios-teseo-v1.
.est_teseo <- function(con) {
    if (!DBI::dbExistsTable(con, "titulo_tesis")) return(NULL)
    x <- DBI::dbGetQuery(con, "SELECT t.ente_id, t.universidad, t.titulo,
            t.anio, t.url, t.fuente_id, t.edad_lectura
        FROM titulo_tesis t
        JOIN ente e ON e.id = t.ente_id AND e.tipo = 'persona'
        WHERE t.coincidencia = 'nombre_completo' AND t.universidad IS NOT NULL")
    x <- x[is.na(x$edad_lectura) | x$edad_lectura >= 22, ]
    if (!nrow(x)) return(NULL)
    uni <- trimws(sub("\\s*\\(.*$", "", x$universidad))
    data.frame(
        ente_id = x$ente_id, centro = uni, centro_qid = NA_character_,
        etapa = "posgrado", desde = NA_integer_, hasta = as.integer(x$anio),
        titulo = "Doctorado (tesis en TESEO)",
        literal = paste0(
            "TESEO: tesis doctoral «", substr(x$titulo, 1, 160), "» (", uni,
            ", ", x$anio, "); coincidencia por nombre completo, sin verificar"
        ),
        capa = "primaria", fuente_id = x$fuente_id,
        trayectoria_id = NA_character_, url = x$url,
        creado_por = "regla:estudios-teseo-v1", stringsAsFactors = FALSE
    )
}

# Etapa corregida por el nombre del centro
# (modelo/verdad/estudios_etapa_centro.csv): un «colegio» o «escuela» de
# posgrado
# no es etapa escolar. Solo toca filas que salieron con etapa escolar, primaria,
# secundaria o bachillerato.
.est_etapa_override <- function(est,
    ruta = "modelo/verdad/estudios_etapa_centro.csv") {
    if (!file.exists(ruta)) return(est)
    r <- .est_leer(ruta)
    esc <- est$etapa %in% c("escolar", "primaria", "secundaria", "bachillerato")
    for (k in seq_len(nrow(r))) {
        i <- esc & grepl(r$patron[k], est$centro, perl = TRUE)
        est$etapa[i] <- r$etapa[k]
        esc <- esc & !i
    }
    est
}

# --- Catálogo de centros (estudios_catalogo(), R/estudios_catalogo.R)
# ------------------------------------------
# Un nombre suelto casa con decenas de centros de otras ciudades («Colegio de
# Europa» → 5 colegios andaluces):
# solo vale si el municipio del catálogo aparece en el literal o en el nombre y
# hay una única titularidad posible.
.est_catalogo_leer <- function(ruta = "modelo/verdad/centros_catalogo.csv") {
    if (!file.exists(ruta)) return(NULL)
    x <- .est_leer(ruta)
    x$mun <- .est_plano(sub("\\s*/.*$", "", x$municipio))
    x
}
.est_catalogo_tit <- function(centro, literal, cat) {
    out <- rep(NA_character_, length(centro))
    if (is.null(cat)) return(out)
    nn <- function(n) {
        n <- .est_plano(n)
        n <- sub(paste0("^((ceip|cp|cpr|ies|ieso|ins|cei|cra|cepa|ceo|eoi|",
            "colegio publico|colegio|col legi|escola|escuela|instituto|",
            "institut|centro) )+"), "", n)
        gsub("\\s+", " ",
            trimws(gsub("\\b(de|del|la|las|los|el|dels|d|l|i|y|e|en|a)\\b", " ",
                n)))
    }
    k <- vapply(centro, nn, "")
    idx <- split(seq_len(nrow(cat)), cat$nombre_norm)
    for (i in seq_along(centro)) {
        if (is.na(k[i]) || !nzchar(k[i]) || lengths(strsplit(k[i], " ")) <
            1) next
        ii <- idx[[k[i]]]
        if (is.null(ii)) next
        txt <- paste0(" ", .est_plano(paste(centro[i], literal[i])), " ")
        ok <- ii[vapply(cat$mun[ii], function(m) nzchar(m) &&
            grepl(paste0(" ", m, " "), txt, fixed = TRUE), NA)]
        t <- unique(cat$titularidad[ok])
        if (length(t) == 1) out[i] <- t
    }
    out
}

.est_centros_leer <- function(ruta = .EST_CENTROS) {
    cols <- c("qid", "nombre", "alias", "etapa", "titularidad", "fuente_url",
        "autoria", "verificado_por", "nota")
    if (!file.exists(ruta)) return(
        stats::setNames(as.data.frame(matrix(character(), 0, length(cols))),
            cols))
    x <- .est_leer(ruta)
    for (c in setdiff(cols, names(x))) x[[c]] <- ""
    x[cols]
}

# --- API
# -----------------------------------------------------------------------

#' Historia de estudios de cada persona (biografías oficiales + Wikidata P69)
#'
#' @param con conexión a la base.
#' @param seco si TRUE (por defecto) solo devuelve las filas; si FALSE las
#'   graba en `persona_estudio` (borra antes las de las mismas reglas).
#' @return data.frame con las columnas de `persona_estudio`.
#' @export
estudios_cargar <- function(con, seco = TRUE) {
    reg_etapa <- .est_leer("modelo/verdad/estudios_etapa.csv")
    reg_tit <- .est_leer("modelo/verdad/estudios_titularidad.csv")
    clases <- .est_leer("modelo/verdad/estudios_clases_wd.csv")
    univ <- .est_leer("modelo/trayectoria/universidades.csv")
    cen <- .est_centros_leer()
    wd <- .est_wd_leer()
    bio <- .est_bio(con, reg_etapa)
    bio$centro_qid <- NA_character_
    ref <- .est_wd(con, wd, clases)
    tes <- .est_teseo(con)
    est <- rbind(bio[names(ref)], ref, if (!is.null(tes)) tes[names(ref)])
    est <- .est_etapa_override(est)
    est <- .est_titularidad(est, wd, cen, univ, clases, reg_tit)
    # La referencia no repite un centro que ya da la biografía oficial
    ya <- paste(est$ente_id, est$centro_qid)[est$capa == "primaria" &
        !is.na(est$centro_qid)]
    est <- est[!(est$capa == "referencia" &
        paste(est$ente_id, est$centro_qid) %in% ya), ]
    est$creado_en <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S")
    est$id <- paste0("est_",
        substr(vapply(paste(est$ente_id, est$capa, est$literal, est$centro),
            digest::digest,
        "", algo = "sha1", serialize = FALSE
    ), 1, 16))
    est <- est[!duplicated(est$id), ]
    cols <- c(
        "id", "ente_id", "centro", "centro_qid", "etapa", "desde", "hasta",
        "titulo", "titularidad",
        "titularidad_via", "literal", "capa", "fuente_id", "trayectoria_id",
        "url", "creado_por", "creado_en"
    )
    est <- est[cols]
    rownames(est) <- NULL
    if (!seco) {
        if (!DBI::dbExistsTable(con,
            "persona_estudio")) stop(paste0("Falta la tabla persona_estudio (",
                "migración 052)"))
        DBI::dbWithTransaction(con, {
            # Lo revisado por una persona no se toca
            DBI::dbExecute(con, "DELETE
                FROM persona_estudio
                WHERE verificado_por IS NULL AND creado_por IN
                    ('regla:estudios-bio-v1', 'regla:estudios-wikidata-v1',
                    'regla:estudios-teseo-v1')")
            ya <- DBI::dbGetQuery(con, "SELECT id FROM persona_estudio")$id
            DBI::dbAppendTable(con, "persona_estudio", est[!est$id %in% ya, ])
        })
    }
    est
}

#' Regenera modelo/ratios/centros.csv con los centros de `est`
#'
#' Conserva las filas con `verificado_por` o autoría distinta de `regla:` (a
#' mano
#' o asistente:claude). Las demás salen de las reglas: el QID y la titularidad
#' que dio `estudios_cargar()`.
#' @export
estudios_centros <- function(est, escribir = FALSE, ruta = .EST_CENTROS) {
    cen <- .est_centros_leer(ruta)
    fijas <- cen[nzchar(cen$verificado_por) |
        !startsWith(cen$autoria, "regla:"), ]
    x <- est[!is.na(est$centro), ]
    x$k <- ifelse(is.na(x$centro_qid), paste0("n:", .est_clave(x$centro)),
        x$centro_qid)
    x <- x[order(x$capa == "referencia", -nchar(x$centro) * 0), ]
    g <- split(x, x$k)
    nuevo <- do.call(rbind, lapply(g, function(d) {
        noms <- unique(d$centro)
        data.frame(
            qid = ifelse(is.na(d$centro_qid[1]), "", d$centro_qid[1]),
            nombre = noms[1],
            alias = paste(utils::head(noms[-1], 5), collapse = "|"),
            etapa = names(sort(table(d$etapa), decreasing = TRUE))[1],
            titularidad = d$titularidad[1],
            fuente_url = ifelse(is.na(d$centro_qid[1]), "",
                paste0("https://www.wikidata.org/wiki/", d$centro_qid[1])),
            autoria = ifelse(is.na(d$titularidad_via[1]),
                "regla:estudios-v1 (sin titularidad)",
                ifelse(grepl("^modelo/ratios", d$titularidad_via[1]),
                    "regla:estudios-v1", sub(" \\(.*", "", d$titularidad_via[1])
                )
            ),
            verificado_por = "",
            nota = paste0(nrow(d), " menciones; vía: ",
                d$titularidad_via[1] %||% "ninguna"),
            stringsAsFactors = FALSE
        )
    }))
    nuevo$autoria[startsWith(nuevo$autoria, "modelo/")] <- "regla:estudios-v1"
    nuevo <- nuevo[!(nzchar(nuevo$qid) & nuevo$qid %in% fijas$qid) &
        !(.est_clave(nuevo$nombre) %in% .est_clave(fijas$nombre)), ]
    out <- rbind(fijas, nuevo)
    out <- out[order(out$titularidad == "no_consta", out$nombre), ]
    if (escribir) utils::write.csv(out, ruta, row.names = FALSE, na = "",
        fileEncoding = "UTF-8")
    out
}

#' Cobertura de la historia de estudios
#' @export
estudios_cobertura <- function(con, est) {
    per <- DBI::dbGetQuery(con, "SELECT DISTINCT ente_id, 'Congreso ' ||
            legislatura AS grupo
        FROM congreso_ficha
        WHERE ente_id IS NOT NULL
        UNION SELECT DISTINCT ente_id, 'Senado'
        FROM ente_identificador
        WHERE sistema = 'senado_senador'
        UNION SELECT DISTINCT t.ente_id, 'Gobierno (La Moncloa)'
        FROM trayectoria t
        JOIN fuente f ON f.id = t.fuente_id
        WHERE f.url_original LIKE '%lamoncloa.gob.es%'")
    pe <- unique(est[, c("ente_id", "etapa")])
    escolar <- c("primaria", "secundaria", "bachillerato", "escolar", "fp")
    res <- do.call(rbind, lapply(split(per, per$grupo), function(p) {
        e <- pe[pe$ente_id %in% p$ente_id, ]
        data.frame(
            grupo = p$grupo[1], personas = length(unique(p$ente_id)),
            con_estudios = length(unique(e$ente_id)),
            escolar = length(unique(e$ente_id[e$etapa %in% escolar])),
            universidad = length(unique(e$ente_id[e$etapa == "universidad"])),
            posgrado = length(unique(e$ente_id[e$etapa == "posgrado"]))
        )
    }))
    res$pct <- round(100 * res$con_estudios / res$personas)
    list(
        por_grupo = res, por_etapa = table(est$etapa, est$capa),
        titularidad = table(est$titularidad, est$capa),
        centros = c(
            distintos = length(unique(ifelse(is.na(est$centro_qid),
                .est_clave(est$centro), est$centro_qid))),
            con_titularidad = length(unique(ifelse(is.na(est$centro_qid),
                .est_clave(est$centro), est$centro_qid)[est$titularidad !=
                    "no_consta"]))
        ),
        personas = length(unique(est$ente_id))
    )
}
