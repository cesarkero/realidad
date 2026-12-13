# =============================================================================
# contraste_local.R — microdatos locales: padrón ampliado, afiliación por
# provincia y lugar del acto
#
# Solo fuentes abiertas (INE: servicios.ine.es y csv_bdsc, robots
# 404/permitido; Seguridad Social: seg-social.es `Allow: /`), pausa de 3 s y
# User-Agent del proyecto, archivadas con sha256. Reglas fijas, sin modelo.
#
#   .lo_padron() padrón municipal 1996-2025 (INE, tabla 29005), con provincia,
#   comunidad e islas
#   .lo_lugares() lugar del acto de cada mitin (modelo de campaña:
#   web/datos/hechos/campana.json; título «en X (Provincia)» de respaldo)
#   contraste_padron_ampliado() «N habitantes»: islas, frases con dos cifras,
#   municipios homónimos (por provincia o lugar del acto), provincias,
#                                 comunidades, España, pares «de X a Y
#                                 habitantes» y el lugar del acto como
#                                 territorio por defecto → `regla:padron-v5`
#   contraste_afiliacion_provincia() «N afiliados / empleos en <provincia>» con
#   la Seguridad Social → `regla:afiliacion-provincia-v1`
# Solo escriben «coincide» salvo el nombre explícito de municipio con una sola
# cifra (que también escribe «no coincide», como `regla:padron-v4`).
# Lugar del acto como territorio: solo si la frase lo señala («aquí», «este
# pueblo», «nuestra ciudad», «somos N habitantes», «esta provincia»).
# =============================================================================

.LO_PROV <- data.frame(
    cod = sprintf("%02d", 1:52), stringsAsFactors = FALSE,
    nombre = c("Araba/Álava", "Albacete", "Alicante/Alacant", "Almería",
        "Ávila", "Badajoz", "Balears, Illes", "Barcelona", "Burgos", "Cáceres",
        "Cádiz", "Castellón/Castelló", "Ciudad Real", "Córdoba", "Coruña, A",
        "Cuenca", "Girona", "Granada", "Guadalajara", "Gipuzkoa", "Huelva",
        "Huesca", "Jaén", "León", "Lleida", "Rioja, La", "Lugo", "Madrid",
        "Málaga", "Murcia", "Navarra", "Ourense", "Asturias", "Palencia",
        "Palmas, Las", "Pontevedra", "Salamanca", "Santa Cruz de Tenerife",
        "Cantabria", "Segovia", "Sevilla", "Soria", "Tarragona", "Teruel",
        "Toledo", "Valencia/València", "Valladolid", "Bizkaia", "Zamora",
        "Zaragoza", "Ceuta", "Melilla"),
    rx = c("[áa]lava|araba", "albacete", "alicante|alacant", "almer[íi]a",
        "[áa]vila", "badajoz", "baleares|illes balears", "barcelona", "burgos",
        "c[áa]ceres", "c[áa]diz", "castell[óo]n|castell[óo]", "ciudad real",
        "c[óo]rdoba", "coru[ñn]a", "cuenca", "girona|gerona", "granada",
        "guadalajara", "gipuzkoa|guip[úu]zcoa", "huelva", "huesca", "ja[ée]n",
        "le[óo]n", "lleida|l[ée]rida", "la rioja", "lugo", "madrid",
        "m[áa]laga", "murcia", "navarra", "ourense|orense", "asturias",
        "palencia", "las palmas|gran canaria", "pontevedra", "salamanca",
        "santa cruz de tenerife|tenerife", "cantabria", "segovia", "sevilla",
        "soria", "tarragona", "teruel", "toledo", "valencia|val[èe]ncia",
        "valladolid", "bizkaia|vizcaya", "zamora", "zaragoza", "ceuta",
        "melilla")
)
.LO_CCAA <- list(
    `Andalucía` = c("04", "11", "14", "18", "21", "23", "29", "41"),
    `Aragón` = c("22", "44", "50"), `Asturias` = "33", `Baleares` = "07",
    `Canarias` = c("35", "38"), `Cantabria` = "39",
    `Castilla y León` = c("05", "09", "24", "34", "37", "40", "42", "47", "49"),
    `Castilla-La Mancha` = c("02", "13", "16", "19", "45"),
    `Cataluña` = c("08", "17", "25", "43"),
    `Comunidad Valenciana` = c("03", "12", "46"), `Extremadura` = c("06", "10"),
    `Galicia` = c("15", "27", "32", "36"), `Comunidad de Madrid` = "28",
    `Región de Murcia` = "30",
    `Navarra` = "31", `País Vasco` = c("01", "20", "48"), `La Rioja` = "26"
)
.LO_CCAA_RX <- c(
    `Andalucía` = "andaluc[íi]a", `Aragón` = "arag[óo]n",
    `Asturias` = "principado de asturias",
    `Baleares` = "islas baleares|illes balears", `Canarias` = "canarias",
    `Cantabria` = "cantabria", `Castilla y León` = "castilla y le[óo]n",
    `Castilla-La Mancha` = "castilla[- ]la mancha", `Cataluña` = "catalu[ñn]a",
    `Comunidad Valenciana` = "comunidad valenciana|comunitat valenciana",
    `Extremadura` = "extremadura", `Galicia` = "galicia",
    `Comunidad de Madrid` = "comunidad de madrid",
    `Región de Murcia` = "regi[óo]n de murcia",
    `Navarra` = "comunidad foral de navarra",
    `País Vasco` = "pa[íi]s vasco|euskadi", `La Rioja` = "comunidad de la rioja"
)
# Islas con varios municipios: nombre (en minúsculas, sin acentos) y los
# municipios que las forman (nombre del padrón)
.LO_ISLAS <- list(
    "el hierro" = c("Frontera", "Pinar de El Hierro, El", "Valverde"),
    "la gomera" = c("Agulo", "Alajeró", "Hermigua",
        "San Sebastián de la Gomera", "Valle Gran Rey", "Vallehermoso"),
    "la palma" = c("Barlovento", "Breña Alta", "Breña Baja",
        "Fuencaliente de la Palma", "Garafía", "Llanos de Aridane, Los",
        "Paso, El", "Puntagorda", "Puntallana", "San Andrés y Sauces",
        "Santa Cruz de la Palma", "Tazacorte", "Tijarafe", "Villa de Mazo"),
    "lanzarote" = c("Arrecife", "Haría", "San Bartolomé", "Teguise", "Tías",
        "Tinajo", "Yaiza"),
    "fuerteventura" = c("Antigua", "Betancuria", "Oliva, La", "Pájara",
        "Puerto del Rosario", "Tuineje"),
    "menorca" = c("Alaior", "Castell, Es", "Ciutadella de Menorca", "Ferreries",
        "Maó-Mahón", "Mercadal, Es", "Migjorn Gran, Es", "Sant Lluís"),
    "ibiza" = c("Eivissa", "Sant Antoni de Portmany", "Sant Joan de Labritja",
        "Sant Josep de sa Talaia", "Santa Eulària des Riu"),
    "formentera" = "Formentera"
)

.lo_norm <- function(x) tolower(iconv(x, to = "ASCII//TRANSLIT"))
.lo_num <- function(cif, esc = "") {
    v <- suppressWarnings(as.numeric(sub(",", ".",
        gsub("\\.(?=\\d{3})", "", cif, perl = TRUE))))
    v * switch(if (is.na(esc) || !nzchar(esc)) "" else esc,
        millones = 1e6, mil = 1e3, 1
    )
}

# Padrón municipal 1996-2025 (INE tabla 29005, csv_bdsc, todos los años, ambos
# sexos)
.lo_padron <- function(con) {
    url <- "https://www.ine.es/jaxiT3/files/t/es/csv_bdsc/29005.csv"
    doc <- acervo_registrar(con, "INE", paste0(url, "#", format(Sys.Date())),
        sprintf(paste0("Cifras oficiales del padrón por municipio (tabla ",
            "29005, descargada el %s)"), format(Sys.Date())),
        serie = "Padrón municipal", ext = "csv",
        pagina = "https://www.ine.es/jaxiT3/Tabla.htm?t=29005"
    )
    ruta <- DBI::dbGetQuery(con,
        paste0("SELECT f.ruta_archivo FROM acervo_documento d JOIN fuente f ",
            "ON f.id = d.fuente_id WHERE d.id = ?"),
        params = list(doc))$ruta_archivo
    t <- utils::read.csv2(ruta, encoding = "UTF-8", stringsAsFactors = FALSE,
        check.names = FALSE, colClasses = "character")
    names(t) <- c("municipio", "sexo", "periodo", "valor")
    t <- t[t$sexo == "Total", ]
    t$valor <- as.numeric(gsub("\\.", "", t$valor))
    anios <- sort(unique(t$periodo))
    cod <- unique(t$municipio)
    V <- matrix(NA_real_, length(cod), length(anios),
        dimnames = list(cod, anios))
    V[cbind(match(t$municipio, cod), match(t$periodo, anios))] <- t$valor
    nom <- sub("^\\d+ ", "", cod)
    nom <- sub("^(.*), (El|La|Los|Las|L'|Les|Es|Sa|Ses|O|A|Os|As)$", "\\2 \\1",
        nom)
    list(doc = doc, anio = max(anios), cod = substr(cod, 1, 5),
        prov = substr(cod, 1, 2), raw = sub("^\\d+ ", "", cod), nombre = nom,
        V = V)
}

# Lugar de cada pieza de mitin: municipio y provincia (campana.json y, si falta,
# «en X (Provincia)» del título)
.lo_lugares <- function(con, P) {
    out <- list()
    f <- file.path(.raiz(), "web/datos/hechos/campana.json")
    if (file.exists(f)) {
        j <- jsonlite::fromJSON(f, simplifyVector = FALSE)
        for (m in j$mitines) out[[m$id]] <- list(
            municipio = m$coord$municipio %||% m$lugar %||% NA_character_,
            provincia = m$provincia %||% NA_character_, fuente = "campana.json")
    }
    p <- DBI::dbGetQuery(con,
        "SELECT id, titulo FROM pieza WHERE tipo_pieza = 'mitin'")
    for (i in seq_len(nrow(p))) {
        g <- regmatches(p$titulo[i],
            regexec(paste0("\\ben ([\\p{Lu}][\\p{L} .'-]+?)(?: \\(([\\p{L} ",
                "]+)\\))?(?:\\s*[|:,-]|$)"), p$titulo[i], perl = TRUE))[[1]]
        if (length(g) &&
            is.null(out[[p$id[i]]])) out[[p$id[i]]] <- list(municipio = g[2],
                provincia = if (nzchar(g[3])) g[3] else NA_character_,
                fuente = "título")
        else if (length(g) && is.na(out[[p$id[i]]]$provincia) &&
            nzchar(g[3])) out[[p$id[i]]]$provincia <- g[3]
    }
    # resolver al padrón: código del municipio (por nombre y, si hay homónimos,
    # por provincia).
    # los nombres del padrón se normalizan una sola vez, no por cada mitin
    n_prov <- .lo_norm(.LO_PROV$nombre)
    rx_prov <- paste0("^(", .lo_norm(.LO_PROV$rx), ")$")
    nP <- .lo_norm(P$nombre)
    alt <- strsplit(.lo_norm(P$raw), "/")
    alt_i <- rep(seq_along(alt), lengths(alt))
    alt_n <- trimws(unlist(alt))
    res <- lapply(out, function(z) {
        mu <- z$municipio
        if (is.na(mu)) return(NULL)
        pn <- if (!is.na(z$provincia)) .lo_norm(z$provincia)
        pr <- if (!is.na(z$provincia)) .LO_PROV$cod[
            vapply(seq_len(nrow(.LO_PROV)), function(k) grepl(rx_prov[k], pn) ||
                pn == n_prov[k], NA)][1] else NA_character_
        mn <- .lo_norm(mu)
        i <- sort(unique(c(which(nP == mn), alt_i[alt_n == mn])))
        if (length(i) > 1 && !is.na(pr)) i <- i[P$prov[i] == pr]
        if (length(i) != 1) return(NULL)
        list(cod = P$cod[i], prov = P$prov[i], municipio = P$nombre[i],
            fuente = z$fuente)
    })
    res[!vapply(res, is.null, NA)]
}

.LO_DEICTICO <- paste0("\\b(aqu[íi]|este (pueblo|municipio|ayuntamiento|",
    "ciudad|lugar)|esta (ciudad|localidad|villa|provincia)|nuestro (pueblo|",
    "municipio)|nuestra (ciudad|localidad|villa|provincia)|mi (pueblo|ciudad|",
    "municipio)|somos \\d)")
.LO_NO <- paste0("por (cada )?(\\d[\\d.]* ?(mil )?)?habitantes?|por ",
    "habitante|casos|incidencia|per c[áa]pita|ten[íi]a|ten[íi]an|hab[íi]a|",
    "hubo|tuvo|hace (\\d+|un|dos|tres|cuatro|cinco|diez|veinte|cien|",
    "cincuenta) a[ñn]os|siglo|en (19\\d\\d|200\\d|201\\d)|dentro de|",
    "ser[áa]n?\\b|llegar[áa]|alcanzar[áa]|crecer[áa]|previsi|se espera|",
    "prev[ée]|\\b(m[ií]nimo|m[áa]ximo) de|quiero|vamos a|prometo|cada a[ñn]o|",
    "al a[ñn]o|pierde|gana\\b|perd(i|í)do|sin habitantes|ni habitantes")

.LO_EXTRANJERO <- paste0("francia|alemania|italia|portugal|suiza|japon|tokio|",
    "iran|mexico|china|india|estados unidos|eeuu|reino unido|argentina|",
    "camboya|jordania|nueva espana|europa|mundo|marruecos|venezuela|cuba|",
    "colombia|rusia|ucrania|israel|gaza|turquia|brasil|chile|peru|canada|",
    "australia|egipto|nigeria|senegal|mali|mauritania|argelia|libia|siria|",
    "lebanon|libano|pakistan|bangladesh|indonesia|filipinas|corea|vietnam|",
    "tailandia|paises|ciudades del mundo|planeta|union europea|ocde|onu")

# Territorio del padrón a partir del ámbito que `contraste_contexto()` dejó
# heredado («Melilla», «Andalucía», «España»). Devuelve NULL si no se
# reconoce. 2026-12-07: lo heredado no lo dice la frase, así que solo puede
# confirmar un «coincide» (ver notas/plan_contraste.md).
.lo_ter_heredado <- function(amb, P) {
    if (is.null(amb) || is.na(amb) || !nzchar(amb)) return(NULL)
    if (amb == "España")
        return(list(tipo = "pais", nombre = "España",
            i = seq_along(P$prov), heredado = TRUE))
    if (amb %in% names(.LO_CCAA))
        return(list(tipo = "ccaa", nombre = amb,
            i = which(P$prov %in% .LO_CCAA[[amb]]), heredado = TRUE))
    q <- match(amb, .LO_PROV$nombre)
    if (!is.na(q))
        return(list(tipo = "provincia",
            nombre = paste("provincia de", .LO_PROV$nombre[q]),
            i = which(P$prov == .LO_PROV$cod[q]), heredado = TRUE))
    NULL
}

#' Contrastar «N habitantes» con el padrón del INE (islas, dos cifras,
#' homónimos, provincias, comunidades, España y lugar del acto)
#' @export
contraste_padron_ampliado <- function(con, autor = "regla:padron-v5") {
    a <- DBI::dbGetQuery(con, sprintf("
        SELECT a.id, a.literal, a.fuente_id, a.contrastado_por,
            substr(COALESCE(p.publicado_en,
                    a.fecha_dicho, a.creado_en), 1, 10) AS emision,
            p.id AS pieza
        FROM afirmacion a
        LEFT JOIN transcripcion tr ON tr.id = substr(a.origen_id, 1,
            instr(a.origen_id, '#') - 1)
        LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id
        WHERE a.tipo = 'dato' AND a.origen_tipo != 'comentario_yt' AND
            a.verificado_por IS NULL AND a.literal LIKE '%%habitantes%%' AND
            ((a.estado = 'pendiente' AND a.contrastado_por IS NULL) OR
            a.contrastado_por IN ('regla:triaje-v1', 'regla:contexto-qwen-v1',
            '%s'))", autor))
    a <- a[!duplicated(a$id) & !is.na(a$emision) & nchar(a$literal) <= 420, ]
    # incremental: solo lo nuevo o cambiado; ver
    # R/contraste_incremental.R
    p <- .ci_plan(con, a, autor, "padron-ampliado", contraste_padron_ampliado,
        "padron-v5", .ci_lugares_clave(con))
    P <- NULL
    a <- .ci_empezar(con, autor, p, function() {
        P <<- .lo_padron(con)
        .ci_sha(con, P$doc)
    })
    if (is.null(a)) return(invisible(NULL))
    sh <- attr(a, "serie")
    L <- .lo_lugares(con, P)
    ult <- as.character(P$anio)
    cif_hab <- paste0("(\\d{1,3}(?:\\.\\d{3})+|\\d+(?:,\\d+)?)\\s*(millones|",
        "mil)?\\s*(?:de\\s+)?habitantes")
    sumar <- function(i, y) sum(P$V[i, y], na.rm = TRUE)
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    motivo <- list()
    # ámbito heredado del contexto (R/contraste_contexto.R): solo el que no
    # dice la propia frase, que esa ya la lee el código de abajo
    CTX <- tryCatch({
        z <- DBI::dbGetQuery(con, paste0(
            "SELECT afirmacion_id, ambito FROM afirmacion_resolucion ",
            "WHERE ambito IS NOT NULL AND ambito_origen IN ",
            "('vecina', 'pieza')"))
        stats::setNames(z$ambito, z$afirmacion_id)
    }, error = function(e) character(0))
    for (k in seq_len(nrow(a))) {
        x <- a$literal[k]
        xl <- tolower(x)
        xn <- .lo_norm(x)
        sr <- function(m = "") {
            n[["sin_regla"]] <<- n[["sin_regla"]] + 1L
            motivo[[length(motivo) + 1]] <<- c(a$id[k], m)
        }
        if (grepl(.LO_NO, xl, perl = TRUE) || .cd_fut(xl) ||
            grepl(.LO_EXTRANJERO, xn, perl = TRUE)) {
            sr("excluida")
            next
        }
        g <- gregexpr(cif_hab, xl, perl = TRUE)[[1]]
        if (g[1] < 0) {
            sr("sin cifra")
            next
        }
        cs <- attr(g, "capture.start")
        cl <- attr(g, "capture.length")
        figs <- lapply(seq_along(g), function(j) list(
            v = .lo_num(substr(xl, cs[j, 1], cs[j, 1] + cl[j, 1] - 1),
                if (cl[j, 2] > 0) substr(xl, cs[j, 2], cs[j, 2] + cl[j, 2] -
                    1) else ""),
            pos = g[j],
            txt = substr(xl, g[j], g[j] + attr(g, "match.length")[j] - 1)
        ))
        par <- length(figs) == 2 &&
            grepl(paste0("(de|desde)\\s+(un|unos)?\\s*[\\d.,]+\\s*(mil\\s+)?(",
                "habitantes\\s+)?(a|hasta|al)\\s+(los\\s+)?(\\d|casi|m[áa]s)"),
                xl, perl = TRUE)
        if (length(figs) > 2 || (length(figs) == 2 && !par)) {
            sr("varias cifras")
            next
        }
        # ---- territorio ----
        ter <- NULL
        inf <- FALSE
        pre <- substr(xn, 1, figs[[length(figs)]]$pos)
        for (is in names(.LO_ISLAS)) if (grepl(paste0(paste0("(?<![[:alpha:",
            "]])(isla de |la isla de |isla )?"), .lo_norm(is),
            "(?![[:alpha:]])"), xn, perl = TRUE) &&
            grepl("isla|cabildo|herrenos|gomeros|palmeros", xn)) {
            ii <- match(.LO_ISLAS[[is]], P$raw)
            if (!anyNA(ii)) {
                ter <- list(tipo = "isla",
                    nombre = paste("isla de", tools::toTitleCase(is)), i = ii)
                break
            }
        }
        if (is.null(ter) &&
            grepl("\\b(espa[ñn]a|nuestro pa[íi]s|todo el pa[íi]s)\\b", xl) &&
            !grepl("\\b(pueblo|ciudad|municipio|provincia|comunidad)\\b",
                xl)) ter <- list(tipo = "pais", nombre = "España",
                    i = seq_along(P$cod))
        if (is.null(ter)) for (cc in names(.LO_CCAA_RX)) if (
            grepl(.LO_CCAA_RX[[cc]], xn, perl = TRUE) ||
            (cc %in%
                c("Andalucía", "Aragón", "Canarias", "Cantabria", "Extremadura",
                    "Galicia", "Cataluña", "Navarra") &&
                grepl(paste0("(?<![[:alpha:]])",
                    .lo_norm(sub("^.*de ", "", cc)), "(?![[:alpha:]])"), xn,
                    perl = TRUE) &&
                !grepl("provincia|ciudad|pueblo|municipio", xn))) {
            if (grepl("\\b(de|en|con)\\s+(pueblos?|municipios?)\\b", xl) &&
                FALSE) next
            ter <- list(tipo = "ccaa", nombre = cc,
                i = which(P$prov %in% .LO_CCAA[[cc]]))
            break
        }
        if (is.null(ter)) {
            hit <- vapply(seq_len(nrow(.LO_PROV)),
                function(q) grepl(paste0("(?<![[:alpha:]])(",
                    .lo_norm(.LO_PROV$rx[q]), ")(?![[:alpha:]])"), xn,
                    perl = TRUE), NA)
            if (sum(hit) == 1) {
                q <- which(hit)
                pv <- .LO_PROV$cod[q]
                if (grepl(paste0("provincia (de |del )?(",
                    .lo_norm(.LO_PROV$rx[q]), ")|(", .lo_norm(.LO_PROV$rx[q]),
                    ").{0,15}provincia"), xn, perl = TRUE))
                    ter <- list(tipo = "provincia",
                        nombre = paste("provincia de", .LO_PROV$nombre[q]),
                        i = which(P$prov == pv))
            }
        }
        lug <- L[[a$pieza[k] %||% ""]]
        if (is.null(ter) && grepl(.LO_DEICTICO, xl, perl = TRUE) &&
            !is.null(lug)) {
            if (grepl("esta provincia|nuestra provincia",
                xl)) ter <- list(tipo = "provincia",
                    nombre = paste("provincia de",
                        .LO_PROV$nombre[match(lug$prov, .LO_PROV$cod)]),
                    i = which(P$prov == lug$prov), lugar = TRUE)
            else ter <- list(tipo = "municipio", nombre = lug$municipio,
                i = match(lug$cod, P$cod), lugar = TRUE)
            inf <- TRUE
        }
        # municipio con nombre en la frase; homónimos por provincia o por lugar
        # del acto
        if (is.null(ter)) {
            nm <- .lo_norm(P$nombre)
            un <- !duplicated(nm)
            cand <- which(vapply(which(un), function(i) nchar(nm[i]) >= 4 &&
                grepl(paste0("(?<![\\p{L}])",
                    gsub("([.()])", "\\\\\\1", P$nombre[i]), "(?![\\p{L}])"),
                    substr(x, 1, figs[[length(figs)]]$pos), perl = TRUE), NA))
            nz <- nm[un][cand]
            nz <- nz[!vapply(nz,
                function(z) any(nz != z & grepl(z, nz, fixed = TRUE)), NA)]
            nz <- setdiff(nz,
                c("rioja", "andorra", "cristina", "mira", "madrid", "murcia",
                    "valencia", "sevilla", "barcelona", "zaragoza", "malaga",
                    "bilbao", "granada", "toledo", "leon", "burgos", "soria",
                    "avila", "lugo", "caceres", "cadiz", "cuenca", "huelva",
                    "huesca", "jaen", "teruel", "zamora", "segovia", "palencia",
                    "salamanca", "valladolid", "albacete", "alicante",
                    "almeria", "badajoz", "ceuta", "melilla", "castellon",
                    "girona", "lleida", "tarragona", "pontevedra", "ourense",
                    "guadalajara", "cordoba", "oviedo"))
            if (length(nz) == 1) {
                ii <- which(nm == nz)
                if (length(ii) > 1) {
                    pv <- NULL
                    h <- vapply(seq_len(nrow(.LO_PROV)),
                        function(q) grepl(paste0("(?<![[:alpha:]])(",
                            .lo_norm(.LO_PROV$rx[q]), ")(?![[:alpha:]])"), xn,
                            perl = TRUE), NA)
                    if (sum(h) ==
                        1) pv <- .LO_PROV$cod[h] else if (
                        !is.null(lug)) pv <- lug$prov
                    if (!is.null(pv)) ii <- ii[P$prov[ii] == pv]
                    inf <- TRUE
                }
                if (length(ii) == 1 &&
                    !grepl(paste0("\\b(isla|comarca|zona|regi[óo]n|barrio|",
                        "distrito|urbanizaci|pedan[íi]a|complejo|bloque)\\b"),
                        xl) &&
                    !grepl(paste0("(?<![[:alpha:]])",
                        gsub("([.()])", "\\\\\\1", nz),
                        "\\s+(de|del|de la|de los|de las)\\s+\\p{Lu}"), x,
                        perl = TRUE, ignore.case = TRUE) && {
                    nmx <- P$nombre[ii]
                    pn <- regexpr(gsub("([.()])", "\\\\\\1", nmx), x,
                        perl = TRUE)
                    fp <- figs[[1]]$pos
                    entre <- if (pn[1] > 0) substr(x, pn[1] + nchar(nmx), fp -
                        1) else "ZZZ"
                    pn[1] > 0 && fp - pn[1] < 80 && !grepl("[.?!]", entre) &&
                        !grepl(paste0("(?<![.?!]\\s)(?<=[a-záéíóúñ,] )",
                            "\\p{Lu}\\p{Ll}{2,}"), entre, perl = TRUE)
                })
                    ter <- list(tipo = "municipio", nombre = P$nombre[ii],
                        i = ii)
            }
        }
        if (is.null(ter) && !is.na(CTX[a$id[k]]))
            ter <- .lo_ter_heredado(unname(CTX[a$id[k]]), P)
        if (is.null(ter)) {
            sr("sin territorio")
            next
        }
        heredado <- isTRUE(ter$heredado)
        if (heredado) inf <- TRUE
        # territorio grande: el nombre, justo antes de la cifra y en la misma
        # frase, y sin umbral («menos de», «apenas»)
        # con el territorio heredado no se puede pedir que el nombre esté
        # pegado a la cifra (la frase no lo dice), pero sí todo lo demás: la
        # frase tiene que afirmar una igualdad, no un umbral. Sin esto,
        # «más de 9.000 personas han llegado a la islita, que apenas tiene
        # 12.000 habitantes» se daba por buena contra la población de
        # Canarias entera (2026-12-07).
        if (heredado && (tolerancia_relacion(xl) != "=" ||
                grepl(paste0("\\b(apenas|no llega|menos|hasta|dos de cada|",
                    "municipios?|pueblos?|islita|isla|comarca|barrio|",
                    "distrito|pedan[íi]a)\\b"), xl, perl = TRUE))) {
            sr("territorio del contexto y la frase no afirma una igualdad")
            next
        }
        if (!heredado && ter$tipo %in% c("pais", "ccaa", "provincia")) {
            rxn <- switch(ter$tipo,
                pais = "espana|pais",
                ccaa = paste0(.lo_norm(ter$nombre), "|",
                    .LO_CCAA_RX[[ter$nombre]] %||% ""),
                provincia = .lo_norm(sub("^provincia de ", "", ter$nombre))
            )
            pn <- regexpr(paste0("(", rxn, ")"), pre, perl = TRUE)
            fp <- figs[[1]]$pos
            if (pn[1] < 0 || fp - pn[1] > 60 ||
                grepl("[.?!]", substr(xn, pn[1], fp)) ||
                tolerancia_relacion(xl) != "=" ||
                grepl(paste0("\\b(apenas|no llega|menos|hasta|dos de cada|",
                    "municipios?|pueblos?)\\b"), substr(xl, pn[1], fp + 40),
                    perl = TRUE)) {
                sr("territorio no pegado a la cifra")
                next
            }
        }
        # ---- comparación ----
        if (par) {
            va <- figs[[1]]$v
            vb <- figs[[2]]$v
            ob <- sumar(ter$i, ult)
            yrs <- colnames(P$V)
            oa <- vapply(yrs, function(y) sumar(ter$i, y), 0)
            okb <- tolerancia_comparar(vb, ob,
                substr(xl, figs[[2]]$pos - 25, figs[[2]]$pos + 5))$ok
            oka <- which(vapply(oa, function(o) o > 0 &&
                tolerancia_comparar(va, o,
                    substr(xl, max(1, figs[[1]]$pos - 25), figs[[1]]$pos +
                        5))$ok, NA))
            if (okb && length(oka) && va < vb) {
                ya <- yrs[oka]
                nota <- sprintf(
                    paste0("Dice que %s pasó de %s a %s habitantes. Padrón (",
                        "INE, 1 de enero de %s): %s habitantes; y %s en %s. ",
                        "%s"),
                    ter$nombre,
                    format(va, big.mark = ".", decimal.mark = ",",
                        scientific = FALSE),
                    format(vb, big.mark = ".", decimal.mark = ",",
                        scientific = FALSE), ult,
                    format(ob, big.mark = ".", decimal.mark = ",",
                        scientific = FALSE),
                    format(oa[oka[1]], big.mark = ".", decimal.mark = ",",
                        scientific = FALSE), paste(range(ya), collapse = "-"),
                    paste0("Criterio común de redondeo; no se comprueba el ",
                        "periodo exacto (la frase no lo da).")
                )
                .cd_w(con, a$id[k], "coincide", P$doc, nota, autor, "padron-v5",
                    x)
                n[["coincide"]] <- n[["coincide"]] + 1L
            } else sr("par no coincide")
            next
        }
        v <- figs[[1]]$v
        o <- sumar(ter$i, ult)
        if (!is.finite(v) || o <= 0) {
            sr("valor")
            next
        }
        cmp <- tolerancia_comparar(v, o, x, figs[[1]]$pos)
        ok <- cmp$ok
        if (!ok && heredado) {
            sr("territorio del contexto y la cifra no cuadra")
            next
        }
        if (!ok) {
            n[["no_coincide"]] <- n[["no_coincide"]] + 1L
            .CD$log <- rbind(.CD$log,
                data.frame(regla = "padron-v5", id = a$id[k],
                    estado = "no_coincide", literal = x, nota = ter$nombre,
                    ctx = FALSE, doc = NA_character_))
            next
        }
        nota <- sprintf(
            paste0("Dice %s habitantes en %s%s; el padrón (INE, 1 de enero ",
                "de %s) da %s (%s). Criterio: %s."),
            format(v, big.mark = ".", decimal.mark = ",", scientific = FALSE),
            ter$nombre,
            if (isTRUE(ter$lugar)) " (lugar del acto, por defecto)"
            else if (heredado) " (según el contexto; la frase no lo dice)"
            else "",
            ult,
            format(o, big.mark = ".", decimal.mark = ",", scientific = FALSE),
            if (ter$tipo ==
                "isla") "suma de los municipios de la isla" else if (ter$tipo ==
                    "municipio") "municipio" else "suma de sus municipios",
            cmp$motivo
        )
        .cd_w(con, a$id[k], if (ok) "coincide" else "no_coincide", P$doc, nota,
            autor, "padron-v5", x)
        n[[if (ok) "coincide" else "no_coincide"]] <- n[[if (
            ok) "coincide" else "no_coincide"]] + 1L
    }
    .CD$sin <- do.call(rbind, motivo)
    # por qué queda pendiente cada frase, a `contraste_descarte`
    # (2026-12-05; R/contraste_guardas.R). En modo seco no se escribe.
    if (length(motivo) && !isTRUE(getOption("realidad.cd_seco", FALSE)))
        tryCatch(contraste_descarte_escribir(con, autor, .CD$sin[, 1],
            .CD$sin[, 2]), error = function(e)
            message("Descartes del padrón: ", conditionMessage(e)))
    .ci_cerrar(con, autor, "padron-ampliado", p, a, sh)
    message(sprintf(paste0("Padrón ampliado: %d frases con «habitantes» · %d ",
        "coinciden · %d no coinciden · %d sin regla"), nrow(a), n[["coincide"]],
        n[["no_coincide"]], n[["sin_regla"]]))
    invisible(n)
}

# Territorio geográfico de una frase (provincia, comunidad, España) o, si la
# frase señala «aquí/esta provincia/nuestra ciudad», el lugar del acto.
# Devuelve list(tipo, nombre, provs (códigos de provincia), lugar) o NULL.
.lo_ter_geo <- function(xl, lug, deictico = TRUE) {
    xn <- .lo_norm(xl)
    if (grepl("\\b(espa[ñn]a|todo el pa[íi]s|nuestro pa[íi]s)\\b", xl) &&
        !grepl("\\b(pueblo|ciudad|municipio|provincia|comunidad)\\b",
            xl)) return(list(tipo = "pais", nombre = "España",
                provs = .LO_PROV$cod, lugar = FALSE))
    for (cc in names(.LO_CCAA_RX)) if (grepl(.LO_CCAA_RX[[cc]], xn,
        perl = TRUE) ||
        (cc %in%
            c("Andalucía", "Aragón", "Canarias", "Cantabria", "Extremadura",
                "Galicia", "Cataluña", "Navarra", "Castilla y León",
                "País Vasco") &&
            grepl(paste0("(?<![[:alpha:]])", .lo_norm(cc), "(?![[:alpha:]])"),
                xn, perl = TRUE) &&
            !grepl("provincia|ciudad|pueblo|municipio", xn)))
        return(list(tipo = "ccaa", nombre = cc, provs = .LO_CCAA[[cc]],
            lugar = FALSE))
    hit <- vapply(seq_len(nrow(.LO_PROV)),
        function(q) grepl(paste0("(?<![[:alpha:]])(", .lo_norm(.LO_PROV$rx[q]),
            ")(?![[:alpha:]])"), xn, perl = TRUE), NA)
    if (sum(hit) == 1) {
        q <- which(hit)
        if (grepl(paste0("provincia (de |del )?(", .lo_norm(.LO_PROV$rx[q]),
            ")|(", .lo_norm(.LO_PROV$rx[q]), ").{0,15}provincia|en (",
            .lo_norm(.LO_PROV$rx[q]), ")"), xn, perl = TRUE) &&
            !grepl("\\b(ciudad|municipio|pueblo|capital|ayuntamiento)\\b", xl))
            return(list(tipo = "provincia",
                nombre = paste("provincia de", .LO_PROV$nombre[q]),
                provs = .LO_PROV$cod[q], lugar = FALSE))
    }
    if (sum(hit) > 1) return(NULL)
    if (deictico && !is.null(lug) &&
        grepl(paste0("\\b(aqu[íi]|esta provincia|nuestra provincia|en la ",
            "provincia)\\b"), xl))
        return(list(tipo = "provincia",
            nombre = paste("provincia de",
                .LO_PROV$nombre[match(lug$prov, .LO_PROV$cod)]),
            provs = lug$prov, lugar = TRUE))
    NULL
}

# ------------------------------ AFILIACIÓN POR PROVINCIA (Seguridad Social)
# ---------------------------------
# Ficheros anuales «Afiliación AAAA.xlsx» de la página de estadísticas de
# afiliados medios (EST291), hoja «Tabla_3_6»: PERIODO (AAAAMM), PROVINCIA,
# SALDOS por régimen y sexo; el total del sistema es la suma de todas las filas
# del mes y la provincia (comprobado con la hoja «3. CC.AA. PROV.REG»).
.lo_afi_series <- function(con, anios, pausa = 3) {
    pag <- paste0("https:",
        "//www.seg-social.es/wps/portal/wss/internet/EstadisticasPresupuestosE",
        "studios/Estadisticas/EST8/EST10/EST290/EST291")
    h <- tryCatch(
        {
            Sys.sleep(pausa)
            httr2::request(pag) |>
                httr2::req_user_agent(.UA_PROYECTO) |>
                httr2::req_timeout(120) |>
                httr2::req_perform() |>
                httr2::resp_body_string()
        },
        error = function(e) NULL
    )
    if (is.null(h)) return(NULL)
    ln <- unique(regmatches(h,
        gregexpr(paste0("/wps/wcm/connect/wss/[0-9a-f-]+/Afiliaci(?:%C3%B3|ó)",
            "n\\+\\d{4}[^\"'?]*\\.xlsx"), h, perl = TRUE))[[1]])
    ln <- ln[!grepl("Medios|Extranjeros|UD|Ultimo", ln)]
    S <- list()
    docs <- character()
    for (y in anios) {
        u <- ln[grepl(paste0("Afiliaci(%C3%B3|ó)n\\+", y), ln)][1]
        if (is.na(u)) next
        url <- paste0("https://www.seg-social.es", u, "?MOD=AJPERES")
        d <- .serie_archivar(con, "Seguridad Social",
            paste0(url, "#", format(Sys.Date())),
            sprintf(paste0("Afiliados medios por provincia y régimen, %s (",
                "Tabla_3_6; descargada el %s)"), y, format(Sys.Date())),
            "Afiliación por provincia", "xlsx", pag,
            descarga = url, pausa = pausa
        )
        t <- tryCatch(
            as.data.frame(suppressMessages(readxl::read_excel(.of_ruta(con, d),
                sheet = "Tabla_3_6", .name_repair = "minimal"))),
            error = function(e) NULL)
        if (is.null(t)) next
        t$SALDOS <- as.numeric(t$SALDOS)
        t <- t[!is.na(t$SALDOS) & !is.na(t$PROVINCIA), ]
        ag <- stats::aggregate(SALDOS ~ PERIODO + PROVINCIA, t, sum)
        S[[as.character(y)]] <- ag
        docs[as.character(y)] <- d
    }
    list(S = S, docs = docs, pagina = pag)
}

#' Contrastar «N afiliados» / «N empleos más» en una provincia o comunidad con
#' la Seguridad Social
#'
#' Afiliados medios por provincia (ficheros anuales de seg-social.es, hoja
#' Tabla_3_6). Territorio: la provincia o comunidad que nombra la frase o, si
#' dice «aquí» / «esta provincia», la del lugar del acto. Mes: el que nombra la
#' frase o el último publicado en la emisión (los datos salen a primeros del mes
#' siguiente).
#' Total («120.000 afiliados») o variación interanual («8.000 afiliados más en
#' el último año», «se han creado N empleos en un año»). En relativo (nota):
#' afiliados por cada
#' 100 habitantes (padrón del INE), el mismo mes del año anterior y la variación
#' comparada con la de España. Solo escribe «coincide». Autor
#' `regla:afiliacion-provincia-v1`.
#' @export
contraste_afiliacion_provincia <- function(con,
    autor = "regla:afiliacion-provincia-v1") {
    a <- DBI::dbGetQuery(con, sprintf("
        SELECT a.id, a.literal, a.contrastado_por,
            substr(COALESCE(p.publicado_en,
                    a.fecha_dicho, a.creado_en), 1, 10) AS emision,
            p.id AS pieza
        FROM afirmacion a
        LEFT JOIN transcripcion tr ON tr.id = substr(a.origen_id, 1,
            instr(a.origen_id, '#') - 1)
        LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id
        WHERE a.tipo = 'dato' AND a.origen_tipo != 'comentario_yt' AND
            a.verificado_por IS NULL AND ((a.estado = 'pendiente' AND
            a.contrastado_por IS NULL) OR a.contrastado_por IN
            ('regla:triaje-v1', 'regla:contexto-qwen-v1', '%s'))", autor))
    tema <- paste0("\\b(afiliad[oa]s|cotizantes|empleos|puestos de trabajo|",
        "ocupados|trabajadores en alta)\\b")
    a <- a[!duplicated(a$id) & !is.na(a$emision) & nchar(a$literal) <= 400 &
        grepl(tema, a$literal, ignore.case = TRUE, perl = TRUE) &
        grepl("\\d", a$literal), ]
    # incremental: solo lo nuevo o cambiado; ver
    # R/contraste_incremental.R
    p <- .ci_plan(con, a, autor, "afiliacion-provincia",
        contraste_afiliacion_provincia, "afiliacion-provincia-v1",
        .ci_lugares_clave(con))
    A <- NULL
    P <- NULL
    a <- .ci_empezar(con, autor, p, function() {
        P <<- .lo_padron(con)
        yy <- as.integer(substr(p$h$emision, 1, 4))
        yy <- sort(unique(c(yy, yy - 1L)))
        A <<- .lo_afi_series(con, yy[yy >= 2024])
        if (is.null(A) || !length(A$S)) return(NULL)
        .ci_sha(con, c(P$doc, A$docs))
    })
    if (is.null(a)) return(invisible(NULL))
    sh <- attr(a, "serie")
    if (is.null(A) || !length(A$S)) {
        message("Afiliación por provincia: sin ficheros")
        return(invisible(NULL))
    }
    L <- .lo_lugares(con, P)
    a$anio <- as.integer(substr(a$emision, 1, 4))
    tot <- function(y, per, provs) {
        s <- A$S[[as.character(y)]]
        if (is.null(s)) return(NA_real_)
        r <- s$SALDOS[s$PERIODO == per & sprintf("%02d", s$PROVINCIA) %in%
            provs]
        if (!length(r)) NA_real_ else sum(r)
    }
    fuera <- paste0("partido|sindicat|militante|extranjer|inmigrant|mujeres|",
        "hombres|j[óo]venes|aut[óo]nomos|sector|industria|construcci[óo]n|",
        "agr|hosteler|turismo|p[úu]blic|funcionari|discapacid|contratos|",
        "mayores|euros|a tiempo|fijos|indefinid|temporal|ser[áa]n?\\b|",
        "prev[ée]|objetivo|vamos a|prometo|hasta 20|para 20|en 20(0|1)\\d")
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    for (k in seq_len(nrow(a))) {
        x <- a$literal[k]
        xl <- tolower(x)
        em <- a$emision[k]
        sr <- function() n[["sin_regla"]] <<- n[["sin_regla"]] + 1L
        if (grepl(fuera, xl, perl = TRUE) || .cd_fut(xl)) {
            sr()
            next
        }
        ter <- .lo_ter_geo(xl, L[[a$pieza[k] %||% ""]])
        if (is.null(ter)) {
            sr()
            next
        }
        m <- regmatches(xl,
            regexec(paste0("(\\d{1,3}(?:\\.\\d{3})+|\\d+(?:,\\d+)?)\\s*(",
                "millones|mil)?\\s*(?:de\\s+)?(?:nuevos\\s+)?(?:afiliad[oa]s|",
                "cotizantes|empleos|puestos de trabajo|ocupados|trabajadores ",
                "en alta)(\\s+m[áa]s)?"), xl, perl = TRUE))[[1]]
        if (!length(m)) {
            sr()
            next
        }
        if (length(regmatches(xl,
            gregexpr(paste0("\\d{1,3}(?:\\.\\d{3})+|\\d+(?:,\\d+)?\\s*(?:",
                "millones|mil)\\b"), xl, perl = TRUE))[[1]]) > 1) {
            sr()
            next
        }
        v <- .lo_num(m[2], m[3])
        if (!is.finite(v) || v < 100) {
            sr()
            next
        }
        if (tolerancia_relacion(xl) != "=" ||
            grepl(paste0("perd|destru|pierd|sin cubrir|directos|indirectos|",
                "van a|va a|necesit|prometi|ofreci|cumplid|generan?|empresa|",
                "inversi|proyecto|cualificad|extranjer|procedentes"), xl)) {
            sr()
            next
        }
        inter <- grepl(paste0("[úu]ltimo a[ñn]o|en un a[ñn]o|interanual|hace ",
            "un a[ñn]o|en el a[ñn]o|en los [úu]ltimos 12 meses|este a[ñn]o|",
            "desde hace un a[ñn]o"), xl) || nzchar(m[4]) ||
            grepl("se han creado|se crearon|ha creado|creado", xl)
        # mes: el nombrado o el último publicado (datos a primeros del mes
        # siguiente)
        ym <- as.integer(substr(em, 1, 4)) * 12L +
            as.integer(substr(em, 6, 7)) - 1L -
            if (as.integer(substr(em, 9, 10)) >= 5L) 1L else 2L
        mes <- .meses_en(xl, substr(em, 1, 4))
        mes <- mes[!mes$ref, ]
        if (nrow(mes)) {
            yy <- as.integer(substr(em, 1, 4))
            mm <- mes$mes[1]
            if (mm > as.integer(substr(em, 6, 7))) yy <- yy - 1L
            ym <- yy * 12L + mm - 1L
        }
        y <- ym %/% 12L
        per <- sprintf("%d%02d", y, ym %% 12L + 1L)
        per0 <- sprintf("%d%02d", y - 1L, ym %% 12L + 1L)
        cur <- tot(y, per, ter$provs)
        ant <- tot(y - 1L, per0, ter$provs)
        esp <- tot(y, per, .LO_PROV$cod)
        esp0 <- tot(y - 1L, per0, .LO_PROV$cod)
        if (is.na(cur)) {
            sr()
            next
        }
        if (!inter &&
            !grepl("afiliad|cotizantes|ocupados", m[1], perl = TRUE) &&
            !grepl("afiliad|cotizantes|ocupados", xl)) {
            sr()
            next
        } # «empleos» o «puestos» sueltos solo valen como variación interanual
        if (inter && !grepl("(m[áa]s|crea|nuevo)", xl)) {
            sr()
            next
        }
        # una cifra de ese tamaño es el total, no la variación de un año
        if (inter && v > 0.2 * cur) inter <- FALSE
        o <- if (inter) cur - ant else cur
        if (is.na(o)) {
            sr()
            next
        }
        cmp <- tolerancia_comparar(v, o, x,
            regexpr(m[1], xl, fixed = TRUE))
        hab <- sum(P$V[P$prov %in% ter$provs, as.character(P$anio)],
            na.rm = TRUE)
        nota <- sprintf(
            paste0("Dice %s %s en %s%s. Seguridad Social, afiliados medios ",
                "en %s: %s%s. Criterio: %s. En relativo: %s afiliados por ",
                "cada 100 habitantes (padrón de %s)%s."),
            format(v, big.mark = ".", decimal.mark = ",", scientific = FALSE),
            if (inter) "afiliados/empleos más en un año" else "afiliados",
            ter$nombre, if (ter$lugar) " (lugar del acto, por defecto)" else "",
            paste0(y, "-", sprintf("%02d", ym %% 12L + 1L)),
            if (inter) paste0("variación interanual ",
                format(round(o), big.mark = ".",
                    decimal.mark = ",")) else format(round(o), big.mark = ".",
                        decimal.mark = ","),
            "", cmp$motivo, .cd_es(100 * cur / hab, 1), P$anio,
            if (!is.na(ant)) sprintf("; un año antes %s (%s %%, España %s %%)",
                format(round(ant), big.mark = ".", decimal.mark = ","),
                .cd_es(100 * (cur / ant - 1), 1),
                .cd_es(100 * (esp / esp0 - 1), 1)) else ""
        )
        .cd_w(con, a$id[k], if (cmp$ok) "coincide" else "no_coincide",
            A$docs[[as.character(y)]], nota, autor, "afiliacion-provincia", x)
        n[[if (cmp$ok) "coincide" else "no_coincide"]] <- n[[if (
            cmp$ok) "coincide" else "no_coincide"]] + 1L
    }
    .ci_cerrar(con, autor, "afiliacion-provincia", p, a, sh)
    message(sprintf(paste0("Afiliación por provincia: %d frases · %d ",
        "coinciden · %d no coinciden (no escritas) · %d sin regla"), nrow(a),
        n[["coincide"]], n[["no_coincide"]], n[["sin_regla"]]))
    invisible(n)
}
