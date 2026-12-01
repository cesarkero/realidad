# =============================================================================
# hoy.R  —  Datos de la pestaña HOY: quién está en las noticias y por qué
#
# Una serie de `dias` fotos diarias (la última, la publicación más reciente
# archivada); cada foto cubre las `horas` anteriores (por defecto 72):
#   - personas: las más nombradas en titulares de medios (canales activos,
#     no propios), por número de medios distintos;
#   - por persona, primero lo PRIMARIO de esas horas: declaraciones
#     verificadas, intervenciones oficiales y publicaciones en su propia
#     cuenta; después los titulares literales que la nombran, por medio;
#   - ideas fuerza: términos que más destacan en los titulares (y su
#     entradilla, nunca el cuerpo) de esas horas
#     frente a los `base_dias` anteriores (tf · idf), sin modelos: estadística
#     reproducible con las listas públicas modelo/hoy/palabras_vacias.txt y
#     modelo/hoy/familias.csv (dimite, dimitir y dimisión cuentan como una).
# Y para la barra de tiempo:
#   - marcas automáticas: el término que más irrumpe cada día en los
#     titulares que nombran a algún político, frente a los 30 días anteriores;
#   - hitos: acontecimientos anotados a mano con su fuente
#     (modelo/hoy/hitos.csv).
#
# Nada se resume ni se interpreta: los titulares van literales y enlazados,
# y quien lee juzga el tono comparándolos. Que un titular nombre a alguien
# no quiere decir que cite una declaración suya: la web lo dice así.
#
# Escribe <dir>/hoy.json.
#
# API pública:
#   hoy_exportar()
# =============================================================================

# Fecha ISO (con o sin milisegundos y zona) a POSIXct UTC
.hoy_fecha <- function(x) as.POSIXct(substr(x, 1, 19),
    format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
.hoy_iso <- function(t) format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

# Últimas entrevistas detectadas y ya analizadas en DICEN
# (regla:entrevistado-v3 lo decide hechos_exportar()):
# se lee el índice ya publicado (sin retirados ni ocultos; «solo_citas»
# incluidas), solo con ficha escrita y afirmaciones;
# una fila por persona entrevistada, de la emisión más reciente a la más
# antigua. `perfil` = tiene ficha en la base (enlace a HACEN).
.hoy_entrevistas <- function(dir, personas, max = 10) {
    ix <- tryCatch(jsonlite::fromJSON(file.path(dir, "hechos", "indice.json"),
        simplifyVector = FALSE)$fichas, error = function(e) NULL)
    if (!length(ix)) return(list())
    ahora <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    ok <- Filter(function(f) !is.null(f$entrevista) &&
        length(f$entrevista$invitados) && (f$afirmaciones %||% 0) > 0 &&
        !is.null(f$publicado) && f$publicado <= ahora &&
        file.exists(file.path(dir, "hechos", paste0(f$id, ".json"))), ix)
    if (!length(ok)) return(list())
    ok <- ok[order(vapply(ok, function(f) f$publicado, ""), decreasing = TRUE)]
    out <- list()
    vistos <- character()
    for (f in ok) for (iv in f$entrevista$invitados) {
        if (length(out) >= max) break
        nm <- iv$nombre
        if (is.null(nm) || !nzchar(nm) || nm %in% vistos) next
        vistos <- c(vistos, nm)
        out[[length(out) + 1]] <- list(nombre = nm, perfil = nm %in% personas,
            medio = f$canal, fecha = f$publicado, url = f$url,
            afirmaciones = f$afirmaciones,
            en_programa = isTRUE(f$entrevista$en_programa))
    }
    out
}

# Anuncio corto -> grabación completa (modelo/hoy/pieza_completa.csv). Solo
# cuenta si la completa ya tiene ficha en DICEN (índice y json). Devuelve una
# lista con nombre = id del anuncio y valor = url de la completa.
.hoy_completas <- function(con, dir, ruta = "modelo/hoy/pieza_completa.csv") {
    if (!file.exists(ruta)) return(list())
    t <- utils::read.csv(ruta, stringsAsFactors = FALSE)
    if (!nrow(t)) return(list())
    ix <- tryCatch(jsonlite::fromJSON(file.path(dir, "hechos", "indice.json"),
        simplifyVector = FALSE)$fichas, error = function(e) list())
    out <- list()
    for (i in seq_len(nrow(t))) {
        u <- DBI::dbGetQuery(con, "SELECT url FROM pieza WHERE id = ?",
            params = list(t$completa_id[i]))$url
        if (length(u) != 1) next
        ok <- Filter(function(f) identical(f$url, u) && file.exists(
            file.path(dir, "hechos", paste0(f$id, ".json"))), ix)
        if (length(ok)) out[[t$anuncio_id[i]]] <- u
    }
    out
}

# Debates detectados (pieza.tipo_pieza = 'debate', regla de
# modelo/medios/tipo_pieza.csv) de los últimos 60 días, con las personas
# que su título o descripción nombran (pieza_ente). `analizado` = ya tiene ficha
# en DICEN; si no, el enlace va a la fuente original.
# Retirados y ocultos (tdm.csv) no salen (ni contenido ni enlace).
.hoy_debates <- function(con, dir, ids_personas, dias = 60,
    completas = list()) {
    d <- DBI::dbGetQuery(con,
        "SELECT p.id, p.url, p.titulo, p.publicado_en AS fecha, p.canal_id,
                c.nombre AS medio
            FROM pieza p
            JOIN canal c ON c.id = p.canal_id
            WHERE p.tipo_pieza = 'debate' AND p.publicado_en >= ?
            ORDER BY p.publicado_en DESC",
        params = list(format(Sys.time() - dias * 86400, "%Y-%m-%d",
            tz = "UTC")))
    if (!nrow(d)) return(list())
    d <- d[!.medio_decision(d$canal_id) %in% c("retirar", "oculto"), ,
        drop = FALSE]
    if (!nrow(d)) return(list())
    pe <- DBI::dbGetQuery(con,
        sprintf(
            paste0("SELECT DISTINCT pieza_id, ente_id FROM pieza_ente WHERE ",
                "pieza_id IN (%s)"), .lista_sql(d$id)))
    ix <- tryCatch(jsonlite::fromJSON(file.path(dir, "hechos", "indice.json"),
        simplifyVector = FALSE)$fichas, error = function(e) list())
    ana <- vapply(ix, function(f) f$url %||% "", "")
    lapply(seq_len(nrow(d)), function(i) list(
        titulo = .hx_texto(d$titulo[i]), medio = d$medio[i], fecha = d$fecha[i],
        url = d$url[i],
        url_ficha = completas[[d$id[i]]],
        entes = as.list(intersect(pe$ente_id[pe$pieza_id == d$id[i]],
            ids_personas)),
        analizado = d$url[i] %in% ana &&
        file.exists(file.path(dir, "hechos",
            paste0(ix[[match(d$url[i], ana)]]$id, ".json")))))
}

# Familia de cada palabra: la primera regla de `familias` que coincide
# (derivaciones que la raíz no junta: dimitir/dimisión) y, si ninguna, la raíz
# de Snowball (singular/plural, formas del verbo). Las familias llevan "=".
.hoy_familia <- function(w, familias) {
    llano <- stringi::stri_trans_general(w, "Latin-ASCII")
    # Plural → singular si el singular también aparece (la raíz de Snowball no
    # junta «líder» y «líderes» ni «popular» y «populares»)
    sing <- llano
    es <- grepl("[^aeiou]es$", llano) & substr(llano, 1, nchar(llano) - 2) %in%
        llano & nchar(llano) >= 5
    sing[es] <- substr(llano[es], 1, nchar(llano[es]) - 2)
    s1 <- !es & grepl("s$", llano) & substr(llano, 1, nchar(llano) - 1) %in%
        llano & nchar(llano) >= 4
    sing[s1] <- substr(llano[s1], 1, nchar(llano[s1]) - 1)
    clave <- SnowballC::wordStem(sing, "spanish")
    hecho <- rep(FALSE, length(w))
    for (i in seq_len(nrow(familias))) {
        k <- rep(FALSE, length(w))
        lib <- which(!hecho)   # solo se prueba lo que aún no tiene familia
        if (length(lib)) k[lib] <- grepl(familias$patron[i], llano[lib],
            perl = TRUE)
        clave[k] <- paste0("=", familias$forma[i])
        hecho <- hecho | k
    }
    clave
}

# Nombres seguidos de su sigla, con iniciales que la forman (las palabras de
# enlace en minúscula no cuentan): nombre → list(sigla, token de una palabra)
.hoy_siglas <- function(texto) {
    re <- paste0("((?:\\p{Lu}[\\p{L}]+\\s+(?:(?:de|del|la|las|los|y|e|of|the|",
        "and|for|in|on)\\s+)?){1,6}\\p{Lu}[\\p{L}]+)\\s*\\((\\p{Lu}{2,8})\\)")
    m <- do.call(rbind,
        stringi::stri_match_all_regex(texto, re, omit_no_match = TRUE))
    if (is.null(m) || !nrow(m)) return(list())
    m <- unique(m[!is.na(m[, 2]), , drop = FALSE])
    out <- list()
    for (i in seq_len(nrow(m))) {
        w <- strsplit(m[i, 2], "\\s+")[[1]]
        sig <- m[i, 3]
        # la sigla puede no cubrir las primeras palabras («Pide el Fondo
        # Monetario Internacional (FMI)»)
        for (ini in seq_along(w)) {
            ww <- w[ini:length(w)]
            if (!grepl("^\\p{Lu}", ww[1], perl = TRUE)) next
            if (paste(substr(ww[grepl("^\\p{Lu}", ww, perl = TRUE)], 1, 1),
                collapse = "") == sig) {
                nom <- paste(ww, collapse = " ")
                if (is.null(out[[nom]])) out[[nom]] <- list(sigla = sig,
                    token = paste0("siglax", tolower(sig), "x"))
                break
            }
        }
    }
    out
}

# Términos de un texto: familias de palabras de ≥ 4 letras y parejas de
# familias seguidas, sin vacías ni partes de nombres. Devuelve una lista de
# vectores de claves; el atributo "etiqueta" da, para cada clave, la forma de
# la familia o la palabra más frecuente en los titulares.
.hoy_terminos <- function(texto, vacias, familias, locuciones = character(0)) {
    if (length(locuciones)) {   # relleno: se quita antes
        texto <- stringi::stri_replace_all_regex(texto,
            paste0("(?i)\\b(", paste(locuciones, collapse = "|"), ")\\b"), " ")
    }
    texto <- gsub(
        "https?://\\S+|\\S+\\.(com|es|cat|eus|gal|net|org)/\\S*|@\\S+|#", " ",
        texto)
    # Nombres con sigla: «World In Progress (WIP)» es una sola idea, no
    # «world» y «progress». Vale el nombre cuyas iniciales dan la sigla que lo
    # sigue entre paréntesis; se junta en todos los textos, la lleven o no.
    sg <- .hoy_siglas(texto)
    for (k in seq_along(sg)) {
        texto <- stringi::stri_replace_all_regex(texto,
            paste0("(?i)\\b", gsub("([.\\-])", "\\\\$1", names(sg)[k]),
                "\\b(\\s*\\(", sg[[k]]$sigla, "\\))?"), sg[[k]]$token)
    }
    tk <- stringi::stri_extract_all_regex(tolower(texto),
        "[\\p{L}]+(?:[-'’][\\p{L}]+)*")
    voc <- unique(unlist(tk))
    voc <- voc[!is.na(voc)]
    fam <- setNames(.hoy_familia(voc, familias), voc)
    sin_contenido <- paste0("=", familias$forma[familias$vacia == "1"])
    vale <- setNames(nchar(voc) >= 4 & !voc %in% vacias & !fam %in%
        sin_contenido, voc)
    # Todo de una vez sobre los tokens de todos los textos (antes, un match()
    # contra
    # el vocabulario entero por texto: ~5 min). Por texto: palabras con valor en
    # su
    # orden y luego las parejas de palabras seguidas, sin repetir.
    g <- rep(seq_along(tk), lengths(tk))
    w <- unlist(tk)
    sel <- !is.na(w)
    g <- g[sel]
    w <- w[sel]
    mw <- match(w, voc)
    ok <- unname(vale[mw])
    k <- unname(fam[mw])
    # parejas dentro del mismo texto
    i <- which(g[-length(g)] == g[-1])
    i <- i[ok[i] & ok[i + 1]]
    par <- data.frame(g = c(g[ok], g[i]), t = c(k[ok], paste(k[i], k[i + 1])),
        # o: unigramas primero, luego parejas, cada uno en su orden
        o = c(which(ok), length(g) + i))
    par <- par[order(par$g, par$o), ]
    par <- par[!duplicated(par[, c("g", "t")]), ]
    out <- unname(split(par$t, factor(par$g, levels = seq_along(tk))))
    out <- lapply(out, as.character)
    # Etiqueta de cada familia: su forma, o la palabra que más usan los
    # titulares
    w <- unlist(tk)
    w <- w[!is.na(w) & vale[w]]
    n <- sort(table(w), decreasing = TRUE)
    mas <- names(n)[!duplicated(fam[names(n)])]
    et <- setNames(mas, fam[mas])
    et[startsWith(names(et),
        "=")] <- substring(names(et)[startsWith(names(et), "=")], 2)
    for (k in seq_along(sg)) et[fam[sg[[k]]$token]] <- names(sg)[k]
    claves <- unique(unlist(out))
    # (et[p] por clave reconstruía el índice de nombres cada vez: se hace en
    # bloque)
    partes <- strsplit(claves, " ", fixed = TRUE)
    lab <- unname(et[match(unlist(partes), names(et))])
    attr(out, "etiqueta") <- setNames(vapply(split(lab,
            factor(rep(seq_along(partes), lengths(partes)),
                levels = seq_along(partes))),
            paste, "", collapse = " "), claves)
    out
}

# Nombres propios: palabras que, fuera del comienzo de frase, van con
# mayúscula inicial (o enteras en mayúsculas) en el 75 % de sus apariciones o
# más, con al menos 3 apariciones. Lugares, partidos, marcas y siglas.
.hoy_propios <- function(texto, umbral = 0.75, min_n = 3) {
    trozos <- unlist(stringi::stri_split_regex(texto,
        "[.!?:;¿¡«»\"“”|()\\[\\]–—]+|\\s-\\s|\n"))
    tk <- stringi::stri_extract_all_regex(trozos, "\\p{L}+")
    tk <- unlist(lapply(tk,
        function(w) if (length(w) > 1 &&
                !all(is.na(w))) w[-1] else character(0)))
    lw <- tolower(tk)
    cap <- tapply(grepl("^\\p{Lu}", tk, perl = TRUE), lw, mean)
    n <- table(lw)[names(cap)]
    names(cap)[cap >= umbral & n >= min_n]
}

# La frase de un texto que contiene `clave` (hasta 320 caracteres alrededor)
.hoy_frase <- function(texto, clave, largo = 320) {
    if (is.na(texto) || !nzchar(texto)) return(NULL)
    t <- gsub("<[^>]+>", " ", texto)
    t <- gsub("&[a-z]+;|&#[0-9]+;", " ", t)
    t <- gsub("\\s+", " ", t)
    fr <- unlist(strsplit(t, "(?<=[.!?…])\\s+|\\n", perl = TRUE))
    f <- fr[grepl(clave, fr, fixed = TRUE)][1]
    if (is.na(f)) return(NULL)
    if (nchar(f) > largo) {
        i <- regexpr(clave, f, fixed = TRUE)
        a <- max(1, i - largo %/% 2)
        f <- paste0(if (a > 1) "…", substr(f, a, a + largo),
            if (a + largo < nchar(f)) "…")
    }
    trimws(f)
}

# Entradilla de cada pieza: primer párrafo de la descripción del feed, sin
# etiquetas ni entidades HTML, hasta 300 caracteres. Fuera la descripción fija
# del canal (la misma en 3 piezas o más: «Los servicios informativos de...»).
.hoy_entradilla <- function(desc, canal, max_car = 300) {
    x <- gsub("<[^>]+>", " ", ifelse(is.na(desc), "", desc))
    ent <- unique(x[grepl("&[#a-zA-Z0-9]+;", x)])
    if (length(ent)) {
        txt <- vapply(ent,
            function(e) xml2::xml_text(xml2::read_html(paste0("<p>", e,
                "</p>"))), "")
        k <- match(x, ent)
        x[!is.na(k)] <- txt[k[!is.na(k)]]
    }
    x <- trimws(gsub("[\\s\u00a0]+", " ",
        sub("\\s*\\n\\s*\\n.*$", "", x, perl = TRUE), perl = TRUE))
    corta <- nchar(x) > max_car
    x[corta] <- sub("\\s+\\S*$", "", substr(x[corta], 1, max_car))
    fija <- stats::ave(x, canal, x, FUN = length) >= 3
    x[fija | nchar(x) < 20] <- NA_character_
    x
}

# Elige ideas por puntuación: una palabra suelta sobra si ya va dentro de una
# pareja elegida (y al revés)
.hoy_elegir <- function(sc, max) {
    ideas <- character(0)
    for (w in names(sc)) {
        if (length(ideas) >= max) break
        dentro <- any(vapply(ideas, function(i) w %in% strsplit(i, " ")[[1]] ||
            i %in% strsplit(w, " ")[[1]], NA))
        if (!dentro) ideas <- c(ideas, w)
    }
    ideas
}

#' Exportar los datos de la pestaña HOY
#'
#' @param horas Ventana de cada foto (múltiplo de 24).
#' @param dias Fotos diarias de la serie (la barra de tiempo).
#' @param base_dias Días anteriores con los que se compara para las ideas
#' fuerza.
#' @param max_personas,max_ideas Tamaño del diagrama.
#' @param titulares_por_medio Titulares por medio en la ficha de cada persona.
#' @param max_marcas Marcas automáticas como mucho en la barra de tiempo.
#' @return Invisible: ruta escrita.
#' @export
hoy_exportar <- function(con, dir = "web/datos", horas = 72, dias = 30,
        base_dias = 60,
        max_personas = 24, max_ideas = 18, titulares_por_medio = 4,
        max_marcas = 10, vacias = "modelo/hoy/palabras_vacias.txt",
        familias = "modelo/hoy/familias.csv", alias = "modelo/medios/alias.csv",
        hitos = "modelo/hoy/hitos.csv",
        locuciones = "modelo/hoy/locuciones.txt",
        parametros = "modelo/hoy/parametros.csv") {
    # sin hablantes excluidos (regla:hablantes-excluidos-v1,
    # R/publicar_filtros.R): al salir, solo reescribe los JSON que
    # los citen
    t_excl <- Sys.time() - 1
    on.exit(.excluir_en_salida(con, c(file.path(dir, "hoy.json"),
        file.path(dir, "hoy")), t_excl), add = TRUE)
    stopifnot(horas %% 24 == 0)
    q <- function(sql, ...) if (...length()) DBI::dbGetQuery(con, sql,
        params = list(...)) else DBI::dbGetQuery(con, sql)
    vac <- readLines(vacias, warn = FALSE, encoding = "UTF-8")
    vac <- unique(trimws(vac[!grepl("^\\s*(#|$)", vac)]))
    hv <- horas / 24
    loc <- character(0)
    if (file.exists(locuciones)) {
        loc <- readLines(locuciones, warn = FALSE, encoding = "UTF-8")
        loc <- trimws(loc[!grepl("^\\s*(#|$)", loc)])
    }
    par <- NULL
    if (file.exists(parametros)) {
        par <- utils::read.csv(parametros, colClasses = "character")
    }
    df_max <- suppressWarnings(as.numeric(par$valor[par$clave %in% "df_max"]))
    if (!length(df_max) || is.na(df_max)) df_max <- 1

    # Titulares de medios (canales activos, no propios): Bluesky y feeds
    desde_todo <- format(Sys.time() - (dias + hv + base_dias + 3) * 86400,
        "%Y-%m-%d", tz = "UTC")
    tit <- rbind(
        q(
            "SELECT p.id, c.nombre AS medio, p.texto AS titular, NULL AS
                    descripcion, p.url, p.publicado_en, p.enlace AS sitio,
                    c.comprobado_via AS web, c.url AS canal, c.ente_id AS ente,
                    p.canal_id
                FROM publicacion p
                JOIN canal c ON c.id = p.canal_id
                WHERE c.estado <> 'baja' AND c.comprobado_via IS NOT NULL AND
                    c.propio = 0 AND p.tipo IN ('original', 'cita') AND p.texto
                    IS NOT NULL AND p.publicado_en >= ?", desde_todo),
        q(
            "SELECT p.id, c.nombre AS medio, p.titulo AS titular,
                    p.descripcion, p.url, p.publicado_en, p.url AS sitio,
                    c.comprobado_via AS web, c.url AS canal, c.ente_id AS ente,
                    p.canal_id
                FROM pieza p
                JOIN canal c ON c.id = p.canal_id
                WHERE c.estado <> 'baja' AND c.comprobado_via IS NOT NULL AND
                    c.propio = 0 AND p.titulo IS NOT NULL AND p.publicado_en >=
                    ?", desde_todo))
    # Retirados de la web (decisión jurídica 8): reserva TDM; ni
    # titular, ni cita, ni cómputo
    # y ocultos (tdm.csv)
    tit <- tit[!.medio_decision(tit$canal_id) %in% c("retirar", "oculto"), ]
    tit$t <- .hoy_fecha(tit$publicado_en)
    tit$entradilla <- .hoy_entradilla(tit$descripcion, tit$medio)
    tit <- tit[!is.na(tit$t) & tit$t <= Sys.time() + 3600, ]
    fin <- max(tit$t)
    # tramo de 24 h de cada titular, contando hacia atrás desde el más reciente
    # (1 = últimas 24 h)
    tit$tramo <- pmax(1L,
        as.integer(ceiling(as.numeric(difftime(fin, tit$t, units = "days")))))

    # Quién aparece en cada titular
    men <- rbind(
        q(
            "SELECT pe.publicacion_id AS id, pe.ente_id, pe.clave, 'texto' AS
                    campo
                FROM publicacion_ente pe
                JOIN publicacion p ON p.id = pe.publicacion_id
                WHERE p.publicado_en >= ?", desde_todo),
        q(
            "SELECT pe.pieza_id AS id, pe.ente_id, pe.clave, pe.campo
                FROM pieza_ente pe
                JOIN pieza p ON p.id = pe.pieza_id
                WHERE p.publicado_en >= ?", desde_todo))
    personas_ok <- q(
        "SELECT id, nombre FROM ente WHERE tipo = 'persona' AND es_ejemplo = 0")
    men <- men[men$ente_id %in% personas_ok$id, ]
    k <- match(men$id, tit$id)
    men <- men[!is.na(k), ]
    k <- k[!is.na(k)]
    men$medio <- tit$medio[k]
    men$tramo <- tit$tramo[k]
    men$dia <- substr(tit$publicado_en[k], 1, 10)
    men <- men[!duplicated(men[, c("id", "ente_id")]), ]
    # Menciones guardadas con reglas anteriores: se revisan con las claves de
    # hoy (medios_claves). Fuera la clave que ya no vale para esa persona
    # (apellidos que comparte con otra persona conocida) y, si es de solo
    # apellidos, la que va detrás de otro nombre («Heliodoro Rodríguez López»)
    cl_hoy <- medios_claves(con, alias = alias)
    k_cl <- match(paste(men$clave, men$ente_id),
        paste(cl_hoy$clave, cl_hoy$ente_id))
    ok <- !is.na(k_cl)
    ia <- which(ok & cl_hoy$via[k_cl] %in% "apellidos")
    if (length(ia)) {
        kt <- match(men$id[ia], tit$id)
        tx <- ifelse(men$campo[ia] == "descripcion", tit$descripcion[kt],
            tit$titular[kt])
        ok[ia] <- mapply(function(t, i) .apellidos_propios(t, cl_hoy$clave[i],
            cl_hoy$pila[i]),
            ifelse(is.na(tx), "", tx), k_cl[ia])
    }
    if (
            any(!ok)) message(
                sprintf("HOY: %d menciones fuera por la regla de homónimos",
                    sum(!ok)))
    men <- men[ok, ]
    # Contertulios habituales: quien sale en la lista de invitados de la
    # descripción («Con X, Y y Z») de 3 días distintos o más del mismo programa
    # (reglas de tertulias.R) participa, no es noticia. Esas menciones no
    # cuentan; un titular sobre esa persona, sí.
    md <- which(men$campo == "descripcion")
    if (length(md)) {
        li <- .lista_invitados(.texto_plano(tit$descripcion[match(men$id[md],
            tit$id)]))
        en_lista <- mapply(function(n, k) any(grepl(k, n, fixed = TRUE)), li,
            men$clave[md])
        l <- men[md[en_lista], ]
        if (nrow(l)) {
            n_dias <- tapply(l$dia, paste(l$ente_id, l$medio),
                function(x) length(unique(x)))
            hab <- names(n_dias)[n_dias >= 3]
            # (con índices lógicos: men[-integer(0), ] vaciaría la tabla si no
            # hay habituales)
            fuera <- md[en_lista & paste(men$ente_id[md], men$medio[md]) %in%
                hab]
            men <- men[!seq_len(nrow(men)) %in% fuera, ]
        }
    }

    # Términos de todos los titulares, una vez: matriz término × tramo con el
    # número de titulares que contienen cada término
    al <- utils::read.csv(alias, colClasses = "character", encoding = "UTF-8")
    nombres <- unique(
        unlist(strsplit(tolower(c(personas_ok$nombre[personas_ok$id %in%
            men$ente_id], al$alias,
            unique(tit$medio))), "[^\\p{L}]+", perl = TRUE)))
    vac_t <- c(vac, nombres[nchar(nombres) >= 3])
    fa <- utils::read.csv(familias, colClasses = "character",
        encoding = "UTF-8", comment.char = "#")
    # titular y entradilla cuentan como un solo texto: un término, una vez por
    # titular
    tk <- .hoy_terminos(paste(tit$titular,
        ifelse(is.na(tit$entradilla), "", tit$entradilla)), vac_t, fa, loc)
    terminos <- unique(unlist(tk))
    etiqueta <- attr(tk, "etiqueta")
    tid <- split(match(unlist(tk), terminos),
        factor(rep(seq_along(tk), lengths(tk)), levels = seq_along(tk)))
    n_tramos <- max(tit$tramo)
    doc_tramo <- rep(tit$tramo, lengths(tid))
    M <- Matrix::sparseMatrix(i = unlist(tid), j = doc_tramo, x = 1,
        dims = c(length(terminos), n_tramos))
    docs_tramo <- tabulate(tit$tramo, n_tramos)
    con_ente <- tit$id %in% men$id
    Mm <- Matrix::sparseMatrix(i = unlist(tid[con_ente]),
        j = rep(tit$tramo[con_ente], lengths(tid[con_ente])),
        x = 1, dims = c(length(terminos), n_tramos))
    docs_ente <- tabulate(tit$tramo[con_ente], n_tramos)

    # Lo primario de todo el periodo (se filtra por foto)
    d0 <- format(fin - (dias + hv) * 86400, "%Y-%m-%d", tz = "UTC")
    # fuente: la página oficial donde se ve el texto; el archivo descargable
    # solo si no hay página
    dec <- q(
        "SELECT v.hablante_id, v.texto_literal, v.nivel, v.fuente_titulo,
                COALESCE(i.url_texto, v.url_original) AS url_original,
                v.fecha_publicacion
            FROM v_publico_declaracion v
            LEFT JOIN declaracion d ON d.id = v.id
            LEFT JOIN intervencion i ON i.id = d.intervencion_id
            WHERE v.fecha_publicacion >= ?", d0)
    # Turnos de las ruedas de prensa de La Moncloa atribuidos a su persona
    # (regla:moncloa-hablante-v1, R/moncloa_hablante.R): declaración propia
    # sin verificar, con enlace a la página oficial
    dec$origen <- rep(NA_character_, nrow(dec))
    dec <- rbind(dec, tryCatch(.hoy_moncloa(con, d0), error = function(e) {
        message("HOY: sin turnos de La Moncloa: ", conditionMessage(e))
        dec[0, ]
    }))
    int <- q(
        "SELECT hablante_id, sesion, organo, asunto, url_video, url_pdf
            FROM v_publico_intervencion
            WHERE sesion >= ?", d0)
    pro <- q(
        "SELECT c.ente_id, p.texto, p.url, p.publicado_en, c.plataforma
            FROM publicacion p
            JOIN canal c ON c.id = p.canal_id
            WHERE c.propio = 1 AND c.estado <> 'baja' AND c.comprobado_via IS
                NOT NULL AND p.tipo IN ('original', 'respuesta', 'cita') AND
                c.ente_id IS NOT NULL AND p.publicado_en >= ?", d0)
    a_mediodia <- function(x) .hoy_fecha(sprintf("%sT12:00:00",
        substr(x, 1, 10)))
    dec$t <- a_mediodia(dec$fecha_publicacion)
    int$t <- a_mediodia(int$sesion)
    pro$t <- .hoy_fecha(pro$publicado_en)

    # Mapa de palabras del día: términos de los titulares y de los argumentarios
    # (lo que publican los canales propios de partidos e instituciones), sin
    # palabras vacías ni nombres propios
    tk_arg <- .hoy_terminos(pro$texto, vac_t, fa)
    et_arg <- attr(tk_arg, "etiqueta")
    propios <- .hoy_propios(c(tit$titular,
        tit$entradilla[!is.na(tit$entradilla)], pro$texto))
    # en bloque: un solo %in% contra la lista de propios
    es_propio <- function(et) {
        p <- strsplit(et, " ", fixed = TRUE)
        r <- logical(length(p))
        r[unique(rep(seq_along(p), lengths(p))[unlist(p) %in% propios])] <- TRUE
        r
    }

    usados <- character(0)     # titulares citados en alguna ficha
    foto_de <- function(j) {   # j: la foto termina j días antes del final
        hasta <- fin - j * 86400
        desde <- hasta - horas * 3600
        tramos <- (j + 1):(j + hv)
        ven <- tit[tit$tramo %in% tramos, ]
        mv <- men[men$tramo %in% tramos, ]
        if (!nrow(mv)) return(NULL)
        rk <- aggregate(cbind(titulares = id) ~ ente_id, mv, length)
        rk$medios <- as.integer(tapply(mv$medio, mv$ente_id,
            function(x) length(unique(x)))[rk$ente_id])
        rk <- rk[order(-rk$medios, -rk$titulares), ]
        rk <- utils::head(rk[rk$titulares >= 2, ], max_personas)
        mv <- mv[mv$ente_id %in% rk$ente_id, ]

        # ideas: tf en los titulares de estas personas · idf de los días
        # anteriores
        dv <- match(unique(mv$id), tit$id)
        d_l <- rep(dv, lengths(tid[dv]))
        w_l <- unlist(tid[dv])     # pares titular–término
        tf <- table(w_l)
        medios_t <- tapply(tit$medio[d_l], w_l,
            function(x) length(unique(x)))[names(tf)]
        tf <- tf[tf >= 3 & medios_t >= 2]
        # contexto: en más de df_max de los titulares del periodo (foto +
        # base) no distingue a nadie; modelo/hoy/parametros.csv
        if (length(tf)) {
            per <- c(tramos, (j + hv + 1):min(n_tramos, j + hv + base_dias))
            fr <- Matrix::rowSums(M[as.integer(names(tf)), per, drop = FALSE]) /
                max(1, sum(docs_tramo[per]))
            tf <- tf[fr <= df_max]
        }
        base <- (j + hv + 1):min(n_tramos, j + hv + base_dias)
        ideas <- character(0)
        enl <- NULL
        if (length(tf)) {
            ti <- as.integer(names(tf))
            df <- Matrix::rowSums(M[ti, base, drop = FALSE])
            sc <- sort(setNames(as.numeric(tf) *
                log((sum(docs_tramo[base]) + 1) / (df + 1)), terminos[ti]),
                decreasing = TRUE)
            ideas <- .hoy_elegir(sc, max_ideas)
            ii <- match(ideas, terminos)
            enl <- do.call(rbind, lapply(rk$ente_id, function(e) {
                d <- match(mv$id[mv$ente_id == e], tit$id)
                n <- tabulate(match(w_l[d_l %in% d], ii), length(ii))
                if (!any(n >= 2)) return(NULL)
                data.frame(persona = e, idea = unname(etiqueta[ideas[n >= 2]]),
                    n = n[n >= 2])
            }))
            ideas <- ideas[etiqueta[ideas] %in% enl$idea]
        }
        n_idea <- setNames(as.integer(tf[as.character(match(ideas, terminos))]),
            ideas)
        en <- function(df, e, col) {
            x <- df[df[[col]] == e & df$t > desde & df$t <= hasta, ]
            x[, setdiff(names(x), c(col, "t")), drop = FALSE] }
        personas <- lapply(rk$ente_id, function(e) {
            tt <- tit[tit$id %in% mv$id[mv$ente_id == e], ]
            tt <- tt[order(tt$t, decreasing = TRUE), ]
            por_medio <- lapply(split(tt,
                factor(tt$medio, levels = unique(tt$medio))), function(x) {
                    x <- utils::head(x, titulares_por_medio)
                    usados <<- c(usados, x$id)
                    list(medio = x$medio[1], t = x$id)
                })
            list(id = e, titulares = nrow(tt), medios = length(por_medio),
                primario = list(declaraciones = en(dec, e, "hablante_id"),
                    intervenciones = en(int, e, "hablante_id"),
                    publicaciones = en(pro, e, "ente_id")),
                en_medios = unname(por_medio))
        })
        # palabras: titulares de las últimas 24 h de la foto + argumentarios de
        # esas 24 h
        n_tit <- M[, j + 1]
        n_tit <- setNames(n_tit[n_tit > 0], terminos[n_tit > 0])
        en_arg <- pro$t > hasta - 86400 & pro$t <= hasta
        n_arg <- table(unlist(tk_arg[en_arg]))
        claves <- union(names(n_tit), names(n_arg))
        tot <- setNames(as.numeric(c(n_tit, numeric(0))[claves]), claves)
        tot[is.na(tot)] <- 0
        na <- setNames(as.integer(n_arg[claves]), claves)
        na[is.na(na)] <- 0L
        tot <- tot + na
        et_w <- setNames(ifelse(claves %in% names(etiqueta), etiqueta[claves],
            et_arg[claves]), claves)
        im <- match(claves, terminos)
        fr_w <- numeric(length(claves))
        per <- c(j + 1, (j + hv + 1):min(n_tramos, j + hv + base_dias))
        ii_w <- im[!is.na(im)]
        fr_w[!is.na(im)] <- Matrix::rowSums(M[ii_w, per, drop = FALSE]) /
            max(1, sum(docs_tramo[per]))
        ok <- tot >= 3 & !es_propio(et_w) & fr_w <= df_max
        pal <- if (any(ok)) .hoy_elegir(sort(tot[ok], decreasing = TRUE),
            20) else character(0)
        palabras <- lapply(pal,
            function(w) list(id = unname(et_w[w]), n = as.integer(tot[[w]]),
                arg = unname(na[[w]])))

        list(desde = .hoy_iso(desde), hasta = .hoy_iso(hasta),
            titulares = nrow(ven), palabras = palabras,
            medios = length(unique(ven$medio)), personas = personas,
            ideas = lapply(ideas,
                function(w) list(id = unname(etiqueta[w]), n = n_idea[[w]])),
            enlaces = enl)
    }
    serie <- Filter(Negate(is.null), lapply((dias - 1):0, foto_de))

    # Marcas automáticas: por día, el término que más irrumpe en los titulares
    # que nombran a algún político, frente a los 30 días anteriores
    marcas <- do.call(rbind, lapply((dias - 1):0, function(j) {
        b <- j + 1
        base <- (b + 1):min(n_tramos, b + 30)
        tf <- Mm[, b]
        ok <- which(tf >= 8)
        if (!length(ok)) return(NULL)
        df <- Matrix::rowSums(Mm[ok, base, drop = FALSE])
        sc <- tf[ok] * log((sum(docs_ente[base]) + 1) / (df + 1))
        w <- which.max(sc)
        data.frame(fecha = format(fin - j * 86400, "%Y-%m-%d", tz = "UTC"),
            etiqueta = unname(etiqueta[terminos[ok][w]]),
            n = as.integer(tf[ok][w]), puntuacion = sc[w])
    }))
    if (!is.null(marcas)) {
        # sin repetir el mismo término en 5 días; las de más peso, hasta
        # max_marcas
        marcas <- marcas[order(marcas$fecha), ]
        rep5 <- vapply(seq_len(nrow(marcas)), function(i) {
            prev <- marcas[seq_len(i - 1), ]
            any(prev$etiqueta == marcas$etiqueta[i] & as.Date(marcas$fecha[i]) -
                as.Date(prev$fecha) <= 5)
        }, NA)
        marcas <- marcas[!rep5 & marcas$puntuacion >=
            stats::quantile(marcas$puntuacion, 0.5), ]
        marcas <- utils::head(marcas[order(-marcas$puntuacion), ], max_marcas)
        marcas <- marcas[order(marcas$fecha), c("fecha", "etiqueta", "n")]
    }
    hi <- if (file.exists(hitos)) utils::read.csv(hitos,
        colClasses = "character", encoding = "UTF-8",
        comment.char = "#") else data.frame()
    if (nrow(hi)) hi <- hi[hi$fecha >=
        format(fin - dias * 86400, "%Y-%m-%d", tz = "UTC"), ]

    # Fichas de las personas (nombre corto: alias, o la forma que más usan los
    # titulares)
    ids <- unique(unlist(lapply(serie,
        function(s) vapply(s$personas, `[[`, "", "id"))))
    corto <- setNames(al$alias, al$ente)
    img <- q(
        sprintf(
            "SELECT ente_id, url_miniatura, url_pagina, autor, licencia
                FROM v_publico_imagen
                WHERE ente_id IN (%s)", .lista_sql(ids)))
    img <- img[!duplicated(img$ente_id), ]
    img$url_miniatura <- .foto_local(img$url_miniatura, img$autor, img$licencia,
        img$url_pagina)  # copia propia, sin cookies (R/fotos_commons.R)
    # Sin foto de Commons: la oficial (Congreso, Senado o La Moncloa,
    # reutilización
    # permitida) que exportar_publico() ya copia sin alterar a
    # datos/fotos/<ente>.<ext>
    fo <- if (DBI::dbExistsTable(con, "persona_foto"))
        q(
            sprintf(
                "SELECT ente_id, sistema, url_pagina, autor, condiciones_url,
                        ruta_local
                    FROM v_publico_foto_oficial
                    WHERE ente_id IN (%s)", .lista_sql(ids))) else data.frame()
    if (nrow(fo)) {
        fo$src <- sprintf("fotos/%s.%s", fo$ente_id,
            tools::file_ext(fo$ruta_local))
        fo <- fo[!duplicated(fo$ente_id) &
            file.exists(file.path(dir, fo$src)), ]
    }
    # regla:hoy-foto-v1: fuera la foto apaisada (casi siempre con atril,
    # escenario o logos detrás: el recorte redondo enseña el logo, no la cara)
    # y la de nombre con logo, escudo, emblem o flag; entonces vale la oficial
    # y, si no hay, iniciales
    foto_ok <- function(ruta, pagina = "") {
        nombre_ok <- !grepl("logo|escudo|emblem|flag", tolower(pagina))
        forma_ok <- vapply(file.path(dir, ruta), function(f) {
            if (!file.exists(f)) return(TRUE)
            i <- magick::image_info(magick::image_read(f))
            i$width / i$height <= 1
        }, NA, USE.NAMES = FALSE)
        nombre_ok & forma_ok
    }
    if (nrow(img)) {
        quitar <- !foto_ok(sub("^datos/", "", img$url_miniatura),
            img$url_pagina)
        if (any(quitar)) message("HOY: fotos de Commons fuera por ",
            "regla:hoy-foto-v1: ", paste(img$ente_id[quitar],
                collapse = " "))
        img <- img[!quitar, ]
    }
    if (nrow(fo)) fo <- fo[foto_ok(fo$src), ]
    fuente_oficial <- c(congreso = "Congreso de los Diputados",
        senado = "Senado", moncloa = "La Moncloa")
    fichas <- setNames(lapply(ids, function(e) {
        nm <- personas_ok$nombre[personas_ok$id == e]
        cl <- sort(table(men$clave[men$ente_id == e]), decreasing = TRUE)
        im <- img[img$ente_id == e, ]
        of <- if (nrow(fo)) fo[fo$ente_id == e, ] else fo
        foto <- if (nrow(im)) as.list(im[, -1]) else if (nrow(of))
            list(url_miniatura = paste0("datos/", of$src[1]),
                url_pagina = of$url_pagina[1],
                autor = if (
                        !is.na(of$autor[1])) of$autor[
                            1] else unname(fuente_oficial[of$sistema[1]]),
                licencia = "reutilización permitida",
                licencia_url = of$condiciones_url[1], oficial = TRUE)
        list(nombre = nm,
            corto = if (!is.na(corto[nm])) unname(corto[nm]) else names(cl)[1],
            foto = foto)
    }), ids)

    tu <- tit[tit$id %in% unique(usados), ]
    citas <- .hoy_citas(con, men[men$id %in% tu$id, c("id", "ente_id")], cl_hoy)
    # Por qué sale cada persona en el titular: dónde se la nombra y la frase
    # exacta
    # (la descripción del vídeo o del audio suele nombrar a quien no sale en el
    # título)
    hechos_ix <- tryCatch(jsonlite::fromJSON(file.path(dir, "hechos",
        "indice.json"))$fichas, error = function(e) NULL)
    completas <- .hoy_completas(con, dir)
    titulares <- setNames(lapply(seq_len(nrow(tu)), function(i) {
        x <- list(medio = tu$medio[i], texto = tu$titular[i], url = tu$url[i],
            fecha = .hoy_iso(tu$t[i]))
        mm <- men[men$id == tu$id[i], ]
        if (nrow(mm)) x$por_que <- lapply(seq_len(nrow(mm)), function(k) {
            campo <- if (mm$campo[k] ==
                    "descripcion") "descripcion" else "titulo"
            list(ente = mm$ente_id[k], campo = campo, clave = mm$clave[k],
                frase = if (campo ==
                        "descripcion") .hoy_frase(tu$descripcion[i],
                            mm$clave[k]))
        })
        if (!is.null(hechos_ix) && tu$url[i] %in%
                hechos_ix$url) x$hechos <- TRUE
        if (!is.null(completas[[tu$id[i]]])) {
            x$hechos <- TRUE
            x$url_ficha <- completas[[tu$id[i]]]
        }
        ci <- citas[[tu$id[i]]]
        if (!is.null(ci)) { x$transcrita <- TRUE
            x$citas <- ci }
        x
    }), tu$id)

    medios <- .hoy_iconos(tit[tit$medio %in% tu$medio,
        c("medio", "sitio", "web", "canal", "ente")],
        q(
            paste0("SELECT ente_id AS ente, comprobado_via AS web, url AS ",
                "canal FROM canal WHERE ente_id IS NOT NULL")),
        file.path(dir, "favicon"))

    # Titulares fuera de hoy.json (2026-11-30): un archivo por persona, que se
    # pide al abrir su panel, y un índice ligero para el buscador.
    .hoy_titulares_aparte(titulares, serie, file.path(dir, "hoy"))

    out <- list(generado = .ahora(), horas = horas, dias = dias,
        base_dias = base_dias,
        serie = serie, fichas = fichas, medios = medios,
        marcas = marcas %||% list(), hitos = hi,
        entrevistas = .hoy_entrevistas(dir, personas_ok$nombre),
        debates = .hoy_debates(con, dir, personas_ok$id,
            completas = completas))
    ruta <- file.path(dir, "hoy.json")
    jsonlite::write_json(out, ruta, auto_unbox = TRUE, na = "null",
        null = "null", dataframe = "rows", digits = NA)
    ult <- serie[[length(serie)]]
    message(
        sprintf(
            paste0("HOY: %d fotos (%s → %s); última: %d personas, %d ideas · ",
                "%d marcas, %d hitos · %.1f MB"),
            length(serie), substr(serie[[1]]$hasta, 1, 10),
            substr(ult$hasta, 1, 10),
            length(ult$personas), length(ult$ideas), NROW(marcas), NROW(hi),
            file.size(ruta) / 2^20))
    invisible(ruta)
}

# Reparte los titulares: hoy/titulares/<ente_id>.json con los que citan las
# fichas de esa persona en toda la serie, y hoy/titulares_busqueda.json con lo
# justo para buscar (texto, medio, fecha, enlaces).
.hoy_titulares_aparte <- function(titulares, serie, dir_hoy) {
    dt <- file.path(dir_hoy, "titulares")
    dir.create(dt, recursive = TRUE, showWarnings = FALSE)
    unlink(list.files(dt, pattern = "[.]json$", full.names = TRUE))
    claves <- list()
    for (foto in serie) for (p in foto$personas) {
        k <- unlist(lapply(p$en_medios, function(m) m$t))
        claves[[p$id]] <- union(claves[[p$id]], k)
    }
    esc <- function(x, f) jsonlite::write_json(x, f, auto_unbox = TRUE,
        na = "null", null = "null", digits = NA)
    solo <- function(x, id) {   # el panel solo usa lo de esa persona
        for (n in c("por_que", "citas")) if (!is.null(x[[n]]))
            x[[n]] <- Filter(function(z) identical(z$ente, id), x[[n]])
        x
    }
    for (id in names(claves))
        esc(lapply(titulares[intersect(claves[[id]], names(titulares))],
            solo, id), file.path(dt, paste0(id, ".json")))
    esc(lapply(titulares, function(x) x[intersect(names(x), c("medio", "texto",
        "url", "fecha",
        "hechos", "url_ficha"))]), file.path(dir_hoy,
        "titulares_busqueda.json"))
    invisible(length(claves))
}

# Icono de cada medio: su web en el catálogo (comprobado_via o la del canal) y,
# si no hay,
# la de otro canal del mismo ente (programas de una emisora) y, por último,
# el dominio que más enlaza, sin plataformas. El favicon se descarga una vez a
# web/datos/favicon/: la web no pide nada fuera.
.hoy_iconos <- function(x, hermanos, dir) {
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    host <- function(u) ifelse(grepl("^https?://", u %||% ""),
        sub("^www\\.", "",
            tolower(sub("^https?://([^/:?#[:space:]]+).*$", "\\1", u))), NA)
    plataforma <- paste0("(^|\\.)(youtube\\.com|youtu\\.be|bsky\\.app|",
        "x\\.com|twitter\\.com|t\\.co|bit\\.ly|prisasd\\.com|",
        "tritondigital\\.com|ivoox\\.com)$")
    lapply(split(x, x$medio), function(m) {
        web <- stats::na.omit(host(m$web))
        web <- web[!grepl(plataforma, web)]
        web <- c(web, setdiff(stats::na.omit(host(m$canal)), web))
        web <- web[!grepl(plataforma, web)]
        if (!length(web)) {
            h <- hermanos[hermanos$ente %in% m$ente, ]
            web <- stats::na.omit(c(host(h$web), host(h$canal)))
            web <- web[!grepl(plataforma, web)]
        }
        sit <- stats::na.omit(host(m$sitio))
        cand <- sit[!grepl(plataforma, sit)]
        dom <- if (length(web)) names(sort(table(web), decreasing = TRUE))[1]
        else if (length(cand)) names(sort(table(cand), decreasing = TRUE))[1]
        else if (length(sit)) names(sort(table(sit), decreasing = TRUE))[1]
        if (is.null(dom)) return(NULL)
        f <- file.path(dir, paste0(dom, ".png"))
        if (!file.exists(f)) tryCatch({
            httr2::request("https://www.google.com/s2/favicons") |>
                httr2::req_url_query(domain = dom, sz = 32) |>
                httr2::req_user_agent(.UA_PROYECTO) |>
                httr2::req_timeout(20) |>
                httr2::req_perform(path = f)
            Sys.sleep(1)
        }, error = function(e) unlink(f))
        list(dominio = dom,
            icono = if (file.exists(f)) paste0("datos/favicon/",
                basename(f)) else NULL)
    })
}

# Dónde se nombra a cada persona dentro de un programa transcrito: el
# segmento de la transcripción automática (Whisper, sin verificar) con el
# anterior y el siguiente como contexto, y el enlace al audio unos segundos
# antes. Solo coincidencias literales de sus nombres (las mismas claves que
# detectan las menciones en los titulares).
# Derecho de cita (revisión jurídica 7): solo la frase con algo de
# contexto (≤ ~400 caracteres en total) y el enlace al minuto; sin fragmentos
# largos.
# → lista por pieza: citas (ente, segundo, desde, antes, texto, despues, clave,
# url)
.hoy_citas <- function(con, men, claves, max_citas = 3, antes_s = 15,
        junto_s = 60) {
    if (!nrow(men)) return(list())
    pz <- DBI::dbGetQuery(con, sprintf(
        "SELECT p.id, p.url, p.url_media, c.plataforma, MAX(t.id) AS
                transcripcion
            FROM pieza p
            JOIN canal c ON c.id = p.canal_id
            JOIN transcripcion t ON t.fuente_id = p.fuente_id
            WHERE p.id IN (%s)
            GROUP BY p.id", .lista_sql(unique(men$id))))
    if (!nrow(pz)) return(list())
    out <- list()
    for (i in seq_len(nrow(pz))) {
        sg <- DBI::dbGetQuery(con,
            "SELECT t_inicio, texto
                FROM transcripcion_segmento
                WHERE transcripcion_id = ?
                ORDER BY n", params = list(pz$transcripcion[i]))
        yt <- pz$plataforma[i] == "youtube"
        base <- if (yt || is.na(pz$url_media[i])) pz$url[i] else pz$url_media[i]
        enlace <- function(s) if (yt) sprintf("%s%st=%d", base,
            if (grepl("\\?", base)) "&" else "?", s)
        else sprintf("%s#t=%d", sub("#.*$", "", base), s)
        ci <- list()
        for (e in unique(men$ente_id[men$id == pz$id[i]])) {
            cl <- unique(claves$clave[claves$ente_id == e])
            hit <- integer(0)
            cual <- character(0)
            for (k in cl) {
                h <- which(grepl(k, sg$texto, fixed = TRUE))
                hit <- c(hit, h)
                cual <- c(cual, rep(k, length(h)))
            }
            o <- order(hit)
            hit <- hit[o]
            cual <- cual[o]
            keep <- !duplicated(hit)
            hit <- hit[keep]
            cual <- cual[keep]
            # menciones a menos de `junto_s` segundos de la anterior van en la
            # misma cita
            if (length(hit) > 1) {
                nuevo <- c(TRUE, diff(sg$t_inicio[hit]) > junto_s)
                hit <- hit[nuevo]
                cual <- cual[nuevo]
            }
            for (j in utils::head(seq_along(hit), max_citas)) {
                h <- hit[j]
                seg <- floor(sg$t_inicio[h])
                desde <- max(0, seg - antes_s)
                # recorta a n caracteres por el lado lejano a la frase
                rec <- function(x, n, fin) {
                    x <- trimws(x)
                    if (nchar(x) <= n) return(x)
                    if (fin) paste0("…",
                        substr(x, nchar(x) - n + 1,
                            nchar(x))) else paste0(substr(x, 1, n), "…")
                }
                tx <- sg$texto[h]
                if (nchar(tx) > 200) tx <- rec(tx, 200, FALSE)
                ci[[length(ci) + 1]] <- list(ente = e, segundo = seg,
                    desde = desde, clave = cual[j],
                    antes = if (h > 1) rec(sg$texto[h - 1], 100, TRUE) else "",
                    texto = tx,
                    despues = if (h < nrow(sg)) rec(sg$texto[h + 1], 100,
                        FALSE) else "", url = enlace(desde),
                    total = length(hit))
            }
            if (!length(hit)) ci[[length(ci) + 1]] <- list(ente = e,
                segundo = NULL, total = 0L)
        }
        out[[pz$id[i]]] <- ci
    }
    out
}
