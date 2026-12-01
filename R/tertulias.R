# =============================================================================
# tertulias.R  —  Contertulios habituales de cada medio y quiénes fueron
#                 diputados o senadores
#
# Los programas publican en la descripción de cada episodio quién participa:
# «Con Anabel Díez, Joan Coscubiela y José Antonio Zarzalejos», «nos acompañan
# X, Y y Z». Con reglas fijas:
#   1. lista de invitados: tras «con» al principio de una frase o tras
#      «tertulia», «mesa», «debate», «análisis»; o tras «nos acompañan»,
#      «participan», «tertulianos», «colaboradores». Tiene que tener al menos
#      dos nombres (una entrevista tiene uno y no cuenta);
#   2. nombre: de dos a cuatro palabras con mayúscula inicial («de», «del»…
#      en medio);
#   3. habitual: el mismo nombre en la lista de 3 días distintos o más del
#      mismo programa;
#   4. no es tertulia una lista con dos personas o más que ese día tenían
#      escaño: es un debate entre cargos (candidatos, portavoces).
# Después se cruza cada nombre con las personas de la base (firmas de
# obra_prensa.R): nombre completo, o nombre y primer apellido si nadie más en
# la base se llama así (se avisa: podría ser un homónimo).
#
# Solo se ve lo que cada medio publica: un programa que no lista a sus
# contertulios en la descripción no aporta nada.
#
# Los vínculos con partidos y gobiernos de quien nunca tuvo escaño (listas
# electorales, nombramientos en el BOE) están en R/vinculos.R.
#
# API pública:
#   tertulias_habituales(), tertulias_exportar()
# =============================================================================

# Texto de las descripciones: sin etiquetas ni entidades HTML
.texto_plano <- function(x) {
    x <- gsub("<[^>]+>", " ", ifelse(is.na(x), "", x))
    ent <- unique(x[grepl("&[#a-zA-Z0-9]+;", x)])
    if (length(ent)) {
        txt <- vapply(
            ent, function(e)
                xml2::xml_text(xml2::read_html(paste0("<p>", e, "</p>"))),
            ""
        )
        k <- match(x, ent)
        x[!is.na(k)] <- txt[k[!is.na(k)]]
    }
    trimws(gsub("[\\s ]+", " ", x, perl = TRUE))
}

# «comenta(mos) … con»: «Federico comenta la actualidad con A, B y
# C» (esRadio), «Comentamos la actualidad del momento con A y B» (La Ventana)
.RE_LISTA <- paste0(
    "(?i)(?:(?:^\\s*|[.:]\\s+|\\bhoy\\s+|\\btertulia\\s+|\\bmesa\\s+|",
    "\\bdebate\\s+|\\ban[aá]lisis\\s+|",
    "\\banaliza(?:n|mos)?\\s+|\\bcomenta(?:n|mos)?\\s[^.;:¿?!()]{0,",
    "90}?\\s)con|\\b(?:nos\\s+)?acompañan|\\bparticipan|\\btertulianos?|",
    "\\bcolaboradores)",
    "\\s*:?\\s+([^.;¿?!()]{3,250})"
)
# Lista delante del verbo: «A, B y C comparten hoy nuestra
# tertulia» (Onda Regional de Murcia), «Carmen Calvo, Pablo Iglesias y
# García-Margallo analizan…» (El Ágora de Hora 25), al principio de la frase.
.RE_LISTA_ANTES <- paste0(
    "(?:^|[.:!?]\\s+|@\\w+\\s+)(?:(?i)participan\\s+)?([^.;:¿?!()@]{3,",
    "250}?)\\s+",
    "(?i:comparten|participan|analizan|debaten|comentan|repasan|conversan|",
    "charlan|opinan|hablan)\\b"
)
# «Luis Herrero analiza las últimas noticias junto a A, B y C» (esRadio).
# Solo Activos (antes = TRUE): en HOY, «junto a» lista a políticos
# que no son una mesa. También «Hoy contamos en la Tertulia en Libertad con A y
# B para hablar…» (Radio Libertad).
.RE_LISTA_JUNTO <- paste0(
    "(?i)(?:\\bjunto\\s+(?:a|con)|\\bcontamos\\s[^.;:¿?!()]{0,60}?\\scon)\\s+",
    "((?:(?!\\spara\\s)[^.;¿?!()]){3,250})"
)
# Cada palabra admite un apellido compuesto con guion y mayúscula
# («Hernández-Quereda», «García-Margallo»)
.RE_NOMBRE <- paste0(
    "^(?:[A-ZÁÉÍÓÚÑ][\\p{Ll}áéíóúñü'’-]+(?:-[A-ZÁÉÍÓÚÑ][\\p{Ll}áéíóúñü'’]+)?)",
    "(?:\\s+(?:de|del|de la|de los|",
    "i)?\\s*[A-ZÁÉÍÓÚÑ][\\p{Ll}áéíóúñü'’-]+(?:-[A-ZÁÉÍÓÚÑ][\\p{Ll}áéíóúñü'’]+)",
    "?){1,3}$"
)

# Nombres de las listas de invitados de cada texto: lista de vectores
# `antes`: también la lista delante del verbo (solo Activos, donde el filtro de
# escaños quita los debates entre cargos; HOY no la usa).
.lista_invitados <- function(texto, antes = FALSE) {
    seg <- regmatches(texto, gregexpr(.RE_LISTA, texto, perl = TRUE))
    seg <- lapply(seg, function(s) sub(.RE_LISTA, "\\1", s, perl = TRUE))
    if (antes) {
        an <- regmatches(texto, gregexpr(.RE_LISTA_ANTES, texto, perl = TRUE))
        seg <- Map(
            function(a, b) c(a, sub(.RE_LISTA_ANTES, "\\1", b, perl = TRUE)),
            seg, an
        )
        jt <- regmatches(texto, gregexpr(.RE_LISTA_JUNTO, texto, perl = TRUE))
        seg <- Map(
            function(a, b) c(a, sub(.RE_LISTA_JUNTO, "\\1", b, perl = TRUE)),
            seg, jt
        )
    }
    out <- lapply(seg, function(ss) unique(unlist(lapply(ss, function(s) {
        if (!grepl(",|\\sy\\s|\\se\\s", s)) return(character(0))
        it <- trimws(unlist(strsplit(s, ",|\\s+y\\s+|\\s+e\\s+")))
        it <- it[grepl(.RE_NOMBRE, it, perl = TRUE)]
        if (length(it) >= 2) it else character(0)
    }))))
    if (antes)
        out <- Map(function(a, b) unique(c(a, b)), out, .lista_catala(texto))
    out
}

# Listas en catalán (regla:mesa-catala-v1): disparadores públicos
# de modelo/tertulias/mesa_catala.csv («Anàlisi amb A, B, C i D», «Ho
# analitzem amb…», «Tot plegat, amb…»), sin las descripciones de deportes. La
# «i»
# separa dos nombres solo si a cada lado hay nombre y apellido («Pau Llonch i
# Aitor Arriaga»), para no partir «Xavier Sala i Martín». Fuera los artículos
# personales («el Jofre Llombart», «l'Assumpta…»). Solo Activos.
.lista_catala <- function(texto, ruta = "modelo/tertulias/mesa_catala.csv") {
    if (!file.exists(ruta)) return(rep(list(character(0)), length(texto)))
    r <- utils::read.csv(ruta, colClasses = "character", encoding = "UTF-8")
    dis <- r$patron[r$tipo == "descripcion"]
    exc <- r$patron[r$tipo == "excluir"]
    if (!length(dis)) return(rep(list(character(0)), length(texto)))
    re <- paste0(
        "(?i)(?:", paste(dis, collapse = "|"),
        ")\\s*:?\\s+([^.;¿?!()]{3,250})"
    )
    fuera <- if (length(exc))
        grepl(paste0("(?i)", paste(exc, collapse = "|")), texto, perl = TRUE)
    else rep(FALSE, length(texto))
    frases <- strsplit(ifelse(fuera, "", texto), "(?<=[.!?])\\s+", perl = TRUE)
    lapply(frases, function(fr) {
        m <- unlist(regmatches(fr, gregexpr(re, fr, perl = TRUE)))
        if (!length(m)) return(character(0))
        unique(unlist(lapply(sub(re, "\\1", m, perl = TRUE), function(s) {
            # la lista acaba en la coma que sigue una palabra en minúscula
            # («…i Marc Bataller, després de l'entrevista amb…»), salvo artículo
            # y nombre
            s <- sub(
                ",\\s+(?!(?:el|la|en|na|l['’])\\s*\\p{Lu})\\p{Ll}.*$",
                "", s, perl = TRUE
            )
            it <- trimws(unlist(strsplit(s, ",|\\s+y\\s+|\\s+e\\s+")))
            it <- unlist(lapply(it, function(x) {
                p <- strsplit(x, "\\s+i\\s+")[[1]]
                o <- character(0)
                nw <- function(z)
                    length(
                        strsplit(
                            trimws(
                                sub(
                                    "^(?:el|la|en|na|l['’])\\s*", "", z,
                                    perl = TRUE
                                )
                            ),
                            "\\s+"
                        )[[1]]
                    )
                for (z in p)
                    if (length(o) && (nw(z) < 2 || nw(o[length(o)]) < 2))
                        o[length(o)] <- paste(o[length(o)], "i", z) else
                        o <- c(o, z)
                o
            }))
            it <- trimws(
                sub(
                    "^(?:i\\s+)?(?:el|la|en|na|l['’])\\s*(?=\\p{Lu})",
                    "", trimws(it), perl = TRUE
                )
            )
            it <- it[grepl(.RE_NOMBRE, it, perl = TRUE)]
            if (length(it) >= 2) it else character(0)
        })))
    })
}

# Grafías de un mismo nombre en las transcripciones («Carmen Lumbieres» y
# «Carmen Lumbierres», «José Ignacio Bert» y «José Ignacio Wert»): dentro de un
# mismo medio, dos nombres con el mismo número de palabras que coinciden en la
# primera o en la última y distan como mucho 1 letra (2 si el nombre pasa de 14
# letras), sin tildes ni mayúsculas, son el mismo; vale la forma más frecuente.
.unir_grafias <- function(nombre, grupo) {
    out <- nombre
    for (g in unique(grupo)) {
        k <- which(grupo == g)
        fr <- sort(table(nombre[k]), decreasing = TRUE)
        # el guion cuenta como espacio («Hernández-Quereda» = «Hernández
        # Quereda»)
        nn <- names(fr)
        base <- gsub("-", " ", .sin_tildes(nn), fixed = TRUE)
        tk <- strsplit(base, "\\s+")
        canon <- setNames(nn, nn)
        for (i in seq_along(nn)[-1]) for (j in seq_len(i - 1)) {
            if (canon[[nn[j]]] != nn[j] || length(tk[[i]]) != length(tk[[j]]))
                next
            if (
                tk[[i]][1] != tk[[j]][1] && utils::tail(tk[[i]], 1) !=
                    utils::tail(tk[[j]], 1)) next
            if (
                utils::adist(base[i], base[j])[1, 1] <= if (nchar(base[i]) > 14)
                    2 else 1) {
                canon[[nn[i]]] <- nn[j]
                break
            }
        }
        out[k] <- unname(canon[nombre[k]])
    }
    out
}

# Máximo de días distintos de `dia` (AAAA-MM-DD) que caben en una ventana de 365
# días
.dias_en_ano <- function(dia) {
    dd <- sort(unique(as.Date(dia)))
    if (length(dd) < 2) return(length(dd))
    max(findInterval(dd + 364, dd) - seq_along(dd) + 1L)
}

# (programa, nombre) que salen en la lista de `min_dias` días distintos o más
# (`min_dias_radio` en los programas de `radio`, cuya única fuente son las
# transcripciones, con muchas menos listas que la televisión).
# `d`: data.frame con texto, dia, programa (y lo que se quiera arrastrar:
# medio).
# `filtro(nombres, dia)`, si se da, decide si una lista vale.
.habituales <- function(
  d, min_dias = 3, filtro = NULL, min_dias_radio = min_dias,
  radio = character(0), todo = FALSE
) {
    li <- .lista_invitados(d$texto, antes = TRUE)
    if (!is.null(filtro))
        li <- Map(
            function(n, dia)
                if (length(n) && filtro(n, dia)) n else character(0),
            li, d$dia
        )
    k <- rep(seq_len(nrow(d)), lengths(li))
    if (!length(k)) return(NULL)
    f <- data.frame(
        d[k, setdiff(names(d), "texto"), drop = FALSE], nombre = unlist(li)
    )
    f$nombre <- sub("^Con\\s+", "", f$nombre)
    # palabras del título del programa pegadas delante («Vivo Antonio García
    # Ferreras», de «Al Rojo Vivo»)
    f$nombre <- mapply(function(n, p) {
        t <- strsplit(n, "\\s+")[[1]]
        tp <- tolower(.sin_tildes(strsplit(p, "[^[:alnum:]]+")[[1]]))
        while (length(t) > 2 && tolower(.sin_tildes(t[1])) %in% tp) t <- t[-1]
        paste(t, collapse = " ")
    }, f$nombre, f$programa, USE.NAMES = FALSE)
    f$nombre <- .unir_grafias(
        f$nombre, if ("medio" %in% names(f)) f$medio else rep("", nrow(f))
    )
    f$nombre <- .unir_cola(f$nombre, f$programa)
    f <- .sin_presentadores(unique(f))
    if (!"origen" %in% names(f)) f$origen <- "lista"
    g <- split(f, paste(f$programa, f$nombre, sep = "\r"))
    # días y fechas solo con apariciones válidas (no «clip_cargo»); el origen
    # de cada día queda en dias_mesa, dias_clip y dias_cargo
    a <- do.call(
        rbind,
        lapply(
            g,
            function(x) {
                v <- x[x$origen != "clip_cargo", , drop = FALSE]
                dd <- function(o) length(unique(x$dia[x$origen %in% o]))
                cbind(
                    x[1, setdiff(names(x), c("dia", "origen")), drop = FALSE],
                    dias = length(unique(v$dia)),
                    desde = if (nrow(v)) min(v$dia) else min(x$dia),
                    hasta = if (nrow(v)) max(v$dia) else max(x$dia),
                    dias_ano = if (nrow(v)) .dias_en_ano(v$dia) else 0L,
                    dias_mesa = dd(c("lista", "transcripcion")),
                    dias_clip = dd("clip"), dias_cargo = dd("clip_cargo")
                )
            }
        )
    )
    rownames(a) <- NULL
    if (todo) return(a)
    # «Habitual» = `min_dias` días distintos dentro de un mismo año (365 días).
    # Con los archivos largos (laSexta desde 2013, Catalunya Ràdio desde 2014)
    # tres apariciones en 13 años no son una mesa fija. `dias` sigue
    # siendo el total.
    a[a$dias_ano >= ifelse(a$programa %in% radio, min_dias_radio, min_dias), ]
}

# Canales de noticias (modelo/tertulias/canales_no_mesa.txt, una línea por
# canal; # comenta): sus descripciones no son listas de mesa
.canales_no_mesa <- function() {
    r <- file.path(.raiz(), "modelo", "tertulias", "canales_no_mesa.txt")
    if (!file.exists(r)) return(character(0))
    x <- trimws(readLines(r, encoding = "UTF-8", warn = FALSE))
    x[nzchar(x) & !startsWith(x, "#")]
}

# «Eugenia Rodríguez Palop» → «María Eugenia Rodríguez Palop»: un nombre de
# tres palabras o más que es la cola de otro del mismo programa es el mismo, si
# lo que sobra delante son nombres de pila (INE)
.unir_cola <- function(nombre, grupo) {
    out <- nombre
    pila <- names(.vin_ine("fuentes/VINCULOS")$nombre)
    for (g in unique(grupo)) {
        k <- which(grupo == g)
        nn <- unique(nombre[k])
        tk <- strsplit(.sin_tildes(nn), "\\s+")
        for (i in seq_along(nn)) {
            if (length(tk[[i]]) < 3) next
            largo <- which(vapply(
                tk, function(t) length(t) > length(tk[[i]]) &&
                    identical(utils::tail(t, length(tk[[i]])), tk[[i]]) &&
                    all(
                        .vin_norm(
                            utils::head(t, length(t) - length(tk[[i]]))
                        ) %in% pila
                    ),
                NA
            ))
            if (length(largo) == 1) out[k][nombre[k] == nn[i]] <- nn[largo]
        }
    }
    out
}

# Fuera los presentadores de su propio programa
# (modelo/tertulias/presentadores.csv), las expresiones que no son nombres
# (no_nombres.txt) y los nombres que son el del propio programa («Más de Uno»)
.sin_presentadores <- function(f, dir = "modelo/tertulias") {
    pr <- utils::read.csv(
        file.path(dir, "presentadores.csv"), colClasses = "character",
        encoding = "UTF-8"
    )
    no <- readLines(file.path(dir, "no_nombres.txt"), encoding = "UTF-8")
    no <- .sin_tildes(trimws(no[!grepl("^#", no) & nzchar(trimws(no))]))
    es_pres <- paste(f$programa, .sin_tildes(f$nombre), sep = "\r") %in%
        paste(pr$programa, .sin_tildes(pr$nombre), sep = "\r")
    del_programa <- mapply(
        function(n, p) grepl(.sin_tildes(n), .sin_tildes(p), fixed = TRUE),
        tolower(f$nombre), tolower(f$programa)
    )
    # cargos y organizaciones que pasan por nombre en las descripciones
    # («Director de La Vanguardia», «Catedrático de Historia…»)
    org <- grepl(.RE_ORGANIZACION, f$nombre, perl = TRUE) |
        grepl("^Catedr[aá]tic[oa]\\b", f$nombre, perl = TRUE)
    f[
        !es_pres & !.sin_tildes(f$nombre) %in% no & !del_programa & !org, ,
        drop = FALSE
    ]
}

# Cesiones de palabra en las transcripciones de radio: .turnos_voz() en
# R/tertulias_turnos.R.

# Disparadores de la presentación de la mesa en las transcripciones
.RE_MESA_AUDIO <- paste0(
    "(?i)\\b(?:en la mesa(?: de [^,.]{0,25})?(?: de hoy| de este \\w+(?:, ",
    "\\d+ de \\w+)?)?|",
    "nos acompaña(?:n|rán)?(?: hoy)?(?: en (?:la mesa|la tertulia|el ",
    "análisis))?|",
    "en la tertulia(?: de hoy)?|tertulia con|están con nosotros|saludamos a|",
    "(?:quiero |quería |vamos a )?saludar(?: también)? a|",
    # catalán (Catalunya Ràdio)
    "a la taula(?: d'avui)?|ens acompanyen(?: avui)?|tert[uú]lia amb|",
    "saludem a)\\s*[,:]?\\s*([^.?!]{3,300})"
)

# Nombres de una ventana de texto: trozos entre comas o «y» que, quitadas las
# palabras en minúscula del principio («hoy Raquel Ejerique»), son un nombre
.nombres_ventana <- function(s) {
    it <- trimws(unlist(strsplit(s, ",|\\s+y\\s+|\\s+e\\s+|\\s+i\\s+")))
    it <- trimws(sub("^(?:[\\p{Ll}]+\\s+)+", "", it, perl = TRUE))
    # lo que sigue al nombre («Nazar Zalejos que nos acompañan esta tarde»):
    # fuera desde la primera palabra en minúscula que no sea partícula
    it <- trimws(
        sub("\\s+(?!(?:de|del|la|los|i)\\s)\\p{Ll}.*$", "", it, perl = TRUE)
    )
    it <- it[
        grepl(.RE_NOMBRE, it, perl = TRUE) &
            !grepl(.RE_ORGANIZACION, it, perl = TRUE)
    ]
    unique(it)
}

# Lo que parece un nombre pero es una organización o un cargo
.RE_ORGANIZACION <- paste0(
    "^(Generalitat|Partido|Instituto|Ministerio|Gobierno|Universidad|",
    "Fundación|Asociación|Consejo|",
    "Comisión|Tribunal|Junta|Ayuntamiento|Diputación|Cadena|Radio|Grupo|",
    "Federación|Confederación|",
    "Banco|Sindicato|Colegio|Real|Comunidad|Unión|Agencia|Servicio|",
    "Oficina|Cámara|Congreso|Senado|",
    "Presidente|Presidenta|Ministro|Ministra|Secretario|Secretaria|",
    "Portavoz|Director|Directora)\\b"
)

# Saludos uno a uno a la mesa: «Pablo Pombo, buenos días», «Hola, Carmen
# Morodo.», solo en los `ventana` caracteres (~1,5 min) que siguen a un
# anuncio de la tertulia. Fuera de esa ventana se saluda también a
# corresponsales y entrevistados, que no son la mesa.
.RE_ANUNCIO_MESA <-
    paste0(
        "(?i)\\b(?:tert[uú]lia|tertulian[oa]s|tertulians|la mesa|la taula|",
        "nuestr[oa]s analistas|nos acompañan|ens acompanyen)"
    )
.N_SALUDO <-
    paste0(
        "((?:\\p{Lu}[\\p{Ll}\\p{Lu}'’-]+)(?:\\s+(?:de\\s+(?:la\\s+|los\\s+)?|",
        "del\\s+)?\\p{Lu}[\\p{Ll}'’-]+){1,3})"
    )
.RE_SALUDO <- c(
    paste0(
        paste0(
            "(?i:buen[oa]s (?:noches|tardes|días)|hola|qué tal(?:, cómo ",
            "estás)?|bienvenid[oa]s?|muy buen[oa]s|cómo estás)[,.]?\\s+"
        ),
        .N_SALUDO, "\\s*[.,?!]"
    ),
    paste0(
        .N_SALUDO,
        paste0(
            "[,.]?\\s+(?i:buen[oa]s (?:noches|tardes|días)|muy buen[oa]s|qué ",
            "tal|hola|bienvenid[oa])"
        )
    )
)
.saludados_mesa <- function(txt, ine, ventana = 1500) {
    tp <- gregexpr(.RE_ANUNCIO_MESA, txt, perl = TRUE)[[1]]
    if (tp[1] < 0) return(character(0))
    n <- unlist(lapply(.RE_SALUDO, function(re) {
        m <- gregexpr(re, txt, perl = TRUE)[[1]]
        if (m[1] < 0) return(NULL)
        k <- vapply(m, function(p) any(p >= tp & p - tp <= ventana), NA)
        sub(re, "\\1", regmatches(txt, list(m))[[1]][k], perl = TRUE)
    }))
    n <- unique(
        n[
            grepl(.RE_NOMBRE, n, perl = TRUE) &
                !grepl(.RE_ORGANIZACION, n, perl = TRUE) &
                !grepl("^(?i:hola|buen|qué|bienvenid|muy)\\b", n, perl = TRUE)
        ]
    )
    # un nombre de pila solo («José Luis») no identifica a nadie
    n[
        !vapply(
            .vin_tokens(n),
            function(t) paste(t, collapse = " ") %in% names(ine$nombre), NA
        )
    ]
}

# Saludos seguidos sin anuncio de la tertulia (COPE): «Hola Paloma
# Esteban, buenos días. Hola, muy buenos días. Alberto García Reyes, director
# de ABC de Sevilla, buenos días. Buenos días, ¿qué tal? Carlos Dávila, buenos
# días.» Tres saludos o más, cada uno a menos de `hueco` caracteres del
# anterior, son la mesa. Los saludos sueltos del día (deportes, tráfico,
# secciones) quedan separados por su información y no forman racha.
.RE_SALUDO_SEGUIDO <- paste0(
    .N_SALUDO,
    paste0(
        "(?:,\\s+[^,.?!]{3,60})?,?\\s+(?i:muy\\s+)?(?i:buen[oa]s (?:noches|",
        "tardes|días))"
    )
)
.saludos_seguidos <- function(txt, ine, hueco = 150, minimo = 3) {
    m <- gregexpr(.RE_SALUDO_SEGUIDO, txt, perl = TRUE)[[1]]
    if (m[1] < 0) return(character(0))
    ini <- as.integer(m)
    fin <- ini + attr(m, "match.length")
    nom <- sub(
        .RE_SALUDO_SEGUIDO, "\\1", regmatches(txt, list(m))[[1]], perl = TRUE
    )
    nom <- sub("^(?i:hola|bienvenid[oa]s?)\\s+", "", nom, perl = TRUE)
    ok <- grepl(.RE_NOMBRE, nom, perl = TRUE) &
        !grepl(.RE_ORGANIZACION, nom, perl = TRUE) &
        !vapply(
            .vin_tokens(nom),
            function(t) paste(t, collapse = " ") %in% names(ine$nombre), NA
        )
    ini <- ini[ok]
    fin <- fin[ok]
    nom <- nom[ok]
    if (length(nom) < minimo) return(character(0))
    racha <- cumsum(c(TRUE, ini[-1] - fin[-length(fin)] > hueco))
    out <- unlist(
        lapply(
            split(nom, racha),
            function(x) if (length(unique(x)) >= minimo) unique(x)
        )
    )
    unique(out %||% character(0))
}

# Listas de la mesa en las transcripciones (Whisper, candidatas): cada
# transcripción se une en un texto y se mira lo que sigue al disparador y a
# quién se saluda al abrir la tertulia (.saludados_mesa).
# Devuelve filas texto («Con A, B.»), dia, programa, medio.
.invitados_transcripciones <- function(con, dir_ine = "fuentes/VINCULOS") {
    s <- DBI::dbGetQuery(con, paste0("SELECT s.transcripcion_id AS t, s.n,
            s.texto, substr(p.publicado_en, 1, 10) AS dia, c.nombre AS
            programa, COALESCE(m.nombre, c.nombre) AS medio
        FROM transcripcion_segmento s
        JOIN transcripcion tr ON tr.id = s.transcripcion_id
        JOIN pieza p ON p.fuente_id = tr.fuente_id
        JOIN canal c ON c.id = p.canal_id
        LEFT JOIN ente m ON m.id = c.ente_id
        WHERE c.propio = 0",
        .sql_mostrable(con, "c.id"), " ORDER BY s.transcripcion_id, s.n"))
    if (!nrow(s)) return(NULL)
    ine <- .vin_ine(dir_ine)
    g <- split(s, s$t)
    filas <- lapply(g, function(x) {
        txt <- paste(x$texto, collapse = " ")
        v <- regmatches(txt, gregexpr(.RE_MESA_AUDIO, txt, perl = TRUE))[[1]]
        n <- unique(
            unlist(
                lapply(sub(.RE_MESA_AUDIO, "\\1", v, perl = TRUE), function(w) {
                    k <- .nombres_ventana(w)
                    if (length(k) >= 2) k else character(0)
                })
            )
        )
        sa <- .saludados_mesa(txt, ine)
        n <- unique(c(n, if (length(sa) >= 2) sa))
        n <- unique(c(n, .saludos_seguidos(txt, ine)))
        if (!length(n)) return(NULL)
        data.frame(
            texto = paste0("Con ", paste(n, collapse = ", "), "."),
            dia = x$dia[1], programa = x$programa[1], medio = x$medio[1]
        )
    })
    do.call(rbind, filas)
}

# Segmentos de las descripciones de televisión (separados por «|» o saltos
# de línea): «Nombre Apellido: …», «Nombre Apellido, sobre X: …», «Nombre
# Apellido (PP), sobre X: …», «Nombre Apellido analiza…». La sigla entre
# paréntesis la pone el propio programa: .etiquetas_segmentos() la guarda.
# Quien tenía escaño o cargo de gobierno ese día es un entrevistado, no un
# contertulio: se quita.
.RE_SEGMENTO <-
    paste0(
        "^\\s*(\\p{Lu}[^:,(|]{3,55}?)\\s*(?:\\(([^)]{2,25})\\))?\\s*(?::|,",
        "\\s+sobre\\b|\\s+(?:analiza|explica|opina|advierte|denuncia|",
        "responde)\\b)"
    )
.segmentos <- function(texto_crudo) {
    seg <- lapply(
        strsplit(texto_crudo, "\\||\\n|<br\\s*/?>|</p>", perl = TRUE),
        .texto_plano
    )
    lapply(seg, function(ss) {
        m <- regmatches(ss, regexec(.RE_SEGMENTO, ss, perl = TRUE))
        m <- m[lengths(m) == 3]
        if (!length(m))
            return(data.frame(nombre = character(0), sigla = character(0)))
        x <- data.frame(
            nombre = trimws(vapply(m, `[`, "", 2)),
            sigla = trimws(vapply(m, `[`, "", 3))
        )
        x[
            grepl(.RE_NOMBRE, x$nombre, perl = TRUE) &
                !grepl(.RE_ORGANIZACION, x$nombre, perl = TRUE) &
                !duplicated(x$nombre),
        ]
    })
}
.invitados_segmentos <- function(d, fi, cargo) {
    sg <- .segmentos(d$texto_crudo)
    filas <- Map(function(x, dia, programa, medio) {
        n <- x$nombre
        e <- fi$ente_id[match(.sin_tildes(n), fi$firma)]
        n <- n[
            is.na(e) |
                !vapply(
                    e, function(x)
                        !is.na(x) &&
                            any(
                                cargo$ente_a == x & cargo$desde <= dia &
                                    cargo$hasta >= dia
                            ),
                    NA
                )
        ]
        # una entrevista tiene un nombre: no cuenta
        if (length(n) < 2) return(NULL)
        data.frame(
            texto = paste0("Con ", paste(n, collapse = ", "), "."),
            dia = dia, programa = programa, medio = medio
        )
    }, sg, d$dia, d$programa, d$medio)
    do.call(rbind, filas)
}

# Periodistas de otros medios presentados en aposición en la descripción del
# episodio (El Cascabel, El debate de La 1, El Objetivo, 24 horas):
# «con Arturo Criado, subdirector de El Español, … Isaac Blasco, subdirector de
# Vozpópuli». Dos o más en la misma descripción son la mesa. Fuera los
# corresponsales y la plantilla del propio medio («Fran Sevilla, … de RNE»).
.RE_APOSICION <- paste0(
    "(\\p{Lu}[\\p{L}'’-]+(?:\\s+(?:de\\s+|del\\s+|",
    "de\\s+la\\s+)?\\p{Lu}[\\p{L}'’-]+){1,3}),\\s+",
    "(?:(?:sub|ex)?director[a]?(?:\\s+adjunt[oa])?|adjunt[oa] al director|",
    "jef[ea] de [\\p{Ll} ]{3,30}|redactor[a]? jef[ea]|",
    "periodista|columnista|analista|colaborador[a]?|editor[a]?)\\s+(?:de|",
    "del|en)\\s+(?:la\\s+|el\\s+)?['«\"]?\\p{Lu}"
)
.MEDIO_PROPIO <- c(
    RTVE = "RNE|RTVE|Radio Nacional|TVE|La 1|Radio 5|Canal 24|24 horas",
    `Cadena SER` = "SER|Cadena SER", COPE = "COPE|TRECE",
    `Onda Cero` = "Onda Cero", laSexta = "laSexta|La Sexta",
    `Antena 3` = "Antena 3"
)
.invitados_aposicion <- function(d) {
    m <- regmatches(d$texto, gregexpr(.RE_APOSICION, d$texto, perl = TRUE))
    filas <- Map(function(z, dia, programa, medio) {
        pr <- .MEDIO_PROPIO[medio]
        if (!is.na(pr))
            z <- z[
                !grepl(
                    paste0(
                        "(?:de|del|en)\\s+(?:la\\s+|el\\s+)?['«\"]?(?:", pr,
                        ")\\b"
                    ),
                    z, perl = TRUE
                )
            ]
        n <- unique(sub(.RE_APOSICION, "\\1", z, perl = TRUE))
        n <- n[!grepl(.RE_ORGANIZACION, n, perl = TRUE)]
        if (length(n) < 2) return(NULL)
        data.frame(
            texto = paste0("Con ", paste(n, collapse = ", "), "."), dia = dia,
            programa = programa, medio = medio
        )
    }, m, d$dia, d$programa, d$medio)
    do.call(rbind, filas)
}

# Clips de las webs de los programas (laSexta, Antena 3 y
# Telemadrid: medios_sitemaps_video):
# cada clip es una intervención y su título empieza por quien habla
# («Morodo, sobre…», «Maestre analiza…», «Juanma Marqués: …»). Con solo el
# apellido, el nombre completo sale de la descripción («El periodista Antonio
# Maestre analiza…») o de otro clip del mismo programa en que ese apellido es
# único. La mesa de un día son los clips de ese día.
.VERBOS_CLIP <- paste0(
    "analiza|explica|opina|advierte|denuncia|responde|señala|carga|",
    "critica|asegura|defiende|destaca|",
    "insiste|reacciona|pide|cree|considera|avisa|alerta|reflexiona|",
    "lamenta|recuerda|apunta|valora|",
    "desvela|revela|cuenta|responsabiliza|sentencia|estalla|ironiza|dice|",
    "afirma|sostiene|tras|ante|contra"
)
.RE_CLIP <- paste0(
    paste0(
        "^(?:(?:El|La)\\s+(?:[\\p{Ll}]+\\s+){1,",
        "3})?(\\p{Lu}[\\p{L}'’-]+(?:\\s+(?:de\\s+(?:la\\s+|los\\s+)?|del\\s+)?"
    ),
    "\\p{Lu}[\\p{L}'’-]+){0,3})\\s*(?:\\(([^)]{2,25})\\))?\\s*(?::|,\\s|",
    "\\s+(?:",
    .VERBOS_CLIP, ")\\b)"
)
.clips_nombres <- function(con) {
    p <- DBI::dbGetQuery(con, "SELECT p.url, p.titulo, p.descripcion,
            substr(p.publicado_en, 1, 10) AS dia, c.nombre AS programa,
            COALESCE(m.nombre, c.nombre) AS medio
        FROM pieza p
        JOIN canal c ON c.id = p.canal_id
        LEFT JOIN ente m ON m.id = c.ente_id
        WHERE c.plataforma = 'web' AND c.estado <> 'baja' AND c.comprobado_via
            IS NOT NULL AND (c.url LIKE 'https://www.lasexta.com/programas/%'
            OR c.url LIKE 'https://www.antena3.com/programas/%' OR c.url LIKE
            'https://www.telemadrid.es/programas/%')")
    if (!nrow(p)) return(NULL)
    p$programa <- sub(" · web$", "", p$programa)
    m <- regmatches(p$titulo, regexec(.RE_CLIP, p$titulo, perl = TRUE))
    p$cab <- vapply(
        m, function(x) if (length(x) >= 2) trimws(x[2]) else NA_character_, ""
    )
    p$sigla <- vapply(
        m, function(x)
            if (length(x) >= 3 && nzchar(x[3])) trimws(x[3]) else NA_character_,
        ""
    )
    p <- p[!is.na(p$cab) & !grepl(.RE_ORGANIZACION, p$cab, perl = TRUE), ]
    # nombre completo de un apellido suelto: en la descripción del mismo clip…
    completo <- function(ap, desc) {
        r <- regmatches(
            desc,
            regexpr(
                paste0(
                    paste0(
                        "\\p{Lu}[\\p{L}'’-]+(?:\\s+(?:de\\s+|",
                        "del\\s+)?\\p{Lu}[\\p{L}'’-]+){0,2}\\s+"
                    ),
                    ap, "\\b"
                ),
                desc, perl = TRUE
            )
        )
        if (length(r)) r else NA_character_
    }
    una <- !grepl("\\s", p$cab)
    p$nombre <- p$cab
    p$nombre[una] <- unlist(
        Map(
            completo, p$cab[una],
            ifelse(is.na(p$descripcion[una]), "", p$descripcion[una])
        )
    )
    # …o en otro clip del programa, si solo un nombre completo acaba así
    for (i in which(una & is.na(p$nombre))) {
        cand <- unique(
            p$nombre[
                p$programa == p$programa[i] & !is.na(p$nombre) &
                    grepl("\\s", p$nombre) &
                    endsWith(p$nombre, paste0(" ", p$cab[i]))
            ]
        )
        if (length(cand) == 1) p$nombre[i] <- cand
    }
    p <- p[!is.na(p$nombre) & grepl(.RE_NOMBRE, p$nombre, perl = TRUE), ]
    # regla:activo-participacion-v1: un clip cuya descripción
    # presenta a la persona por su cargo o candidatura («Isabel Díaz Ayuso,
    # candidata del PP…», «la presidenta de la Comunidad, Isabel…») es una
    # entrevista a un político, no una intervención de tertuliano. Se marca
    # (`cargo`) sin quitar filas: otros usos de los clips no cambian
    p$cargo <- .es_presentado_con_cargo(p$nombre, p$descripcion)
    p
}
# Cargos y candidaturas con los que una descripción presenta a un político.
# Sin «ex» delante (el exdiputado que tertulia no es un político en activo).
.RE_CARGO_POLITICO <- paste0(
    "(?<![\\p{L}])(?<!ex )(?<!ex-)(?:president[ea]|vicepresident[ea]|",
    "candidat[oa]|alcalde(?:sa)?|ministr[oa]|consejer[oa]|conseller[a]?|",
    "portavoz|líder|lider|lehendakari|secretari[oa] general|diputad[oa]|",
    "senador[a]?)(?![\\p{L}])"
)
# TRUE si `desc` junta el nombre y un cargo político: «Nombre, candidata…» o
# «…presidenta de la Comunidad de Madrid, Nombre» (la coma, tras el cargo)
.es_presentado_con_cargo <- function(nombre, desc) {
    desc <- ifelse(is.na(desc), "", desc)
    # la descripción abre con el cargo («La candidata del PP a…») o dice que
    # es una entrevista: quien habla es el entrevistado
    abre <- grepl(paste0("^(?:El|La)\\s+", .RE_CARGO_POLITICO), desc,
                  perl = TRUE) |
        grepl("(?i)\\bentrevista\\b", desc, perl = TRUE)
    vapply(seq_along(nombre), function(i) {
        if (abre[i]) return(TRUE)
        n <- gsub("([.()\\[\\]{}+*?^$|\\\\])", "\\\\\\1", nombre[i],
                  perl = TRUE)
        grepl(paste0(n, ",?\\s+(?:[\\p{Ll}]+\\s+){0,2}", .RE_CARGO_POLITICO),
              desc[i], perl = TRUE) ||
            grepl(
                paste0(
                    .RE_CARGO_POLITICO, "[^.,]{0,70},\\s+(?:\\p{Ll}+\\s+)?",
                    n, "\\b"
                ),
                desc[i], perl = TRUE
            )
    }, NA)
}
.invitados_clips <- function(con, fi, cargo) {
    p <- .clips_nombres(con)
    if (is.null(p) || !nrow(p)) return(NULL)
    # quien tenía escaño o cargo de gobierno ese día es un entrevistado
    e <- fi$ente_id[match(.sin_tildes(p$nombre), fi$firma)]
    activo <- vapply(
        seq_along(e), function(i) !is.na(e[i]) &&
            any(
                cargo$ente_a == e[i] & cargo$desde <= p$dia[i] & cargo$hasta >=
                    p$dia[i]
            ),
        NA
    )
    p <- p[!activo, ]
    p$origen <- ifelse(p$cargo, "clip_cargo", "clip")
    g <- split(p, paste(p$programa, p$dia, p$origen))
    do.call(rbind, lapply(g, function(x) data.frame(
        texto = paste0("Con ", paste(unique(x$nombre), collapse = ", "), "."),
        dia = x$dia[1], programa = x$programa[1], medio = x$medio[1],
        origen = x$origen[1]
    )))
}

# Firmas de las personas con escaño más el nombre con que las conoce Wikidata
# (regla:firma-wikidata-v1, asistente:claude, sin verificar).
# `.firmas_personas()` solo lleva el nombre de pila completo y el primer
# apellido del Congreso o el Senado: «Irene Montero» (Irene María Montero Gil),
# «Ana Pastor» o «Francisco Camps» quedaban fuera. Se añade, como tipo
# «nombre_wikidata», la etiqueta o el alias español de su QID cuando tiene dos
# palabras o más; solo si la firma no existe ya y no vale para dos personas.
# Pasa por las mismas comprobaciones que «nombre_corto» (`.rechazo_cruce()`:
# muerte antes de la aparición y profesión del programa).
.firmas_activos <- function(con) {
    f <- .firmas_personas(con)
    q <- DBI::dbGetQuery(con, "
        SELECT DISTINCT i.ente_id, e.wikidata_qid AS qid
        FROM ente_identificador i JOIN ente e ON e.id = i.ente_id
        WHERE i.sistema IN ('congreso_diputado', 'senado_senador')
          AND e.wikidata_qid IS NOT NULL")
    pn <- tryCatch(.wd_personas_nombres(), error = function(e) NULL)
    if (is.null(pn) || !nrow(q)) return(f)
    pn <- pn[pn$qid %in% q$qid, ]
    nombres <- lapply(seq_len(nrow(pn)), function(i) {
        al <- strsplit(pn$alias[i] %||% "", "\\|")[[1]]
        unique(c(pn$etiqueta_es[i], pn$etiqueta_mul[i], al))
    })
    g <- data.frame(
        qid = rep(pn$qid, lengths(nombres)),
        nombre = unlist(nombres), stringsAsFactors = FALSE
    )
    g <- g[!is.na(g$nombre) & grepl("\\S+\\s+\\S+", g$nombre), ]
    g$firma <- .sin_tildes(trimws(g$nombre))
    g$ente_id <- q$ente_id[match(g$qid, q$qid)]
    g <- g[!duplicated(g[, c("firma", "ente_id")]), ]
    g <- g[!g$firma %in% f$firma, ]
    n <- tapply(g$ente_id, g$firma, function(x) length(unique(x)))
    g <- g[n[g$firma] == 1, ]
    # una firma de una sola persona de la base no vale si la comparte con
    # otra de las que tienen ficha pero no escaño (p. ej. un homónimo)
    rbind(
        f,
        data.frame(
            firma = g$firma, ente_id = g$ente_id, tipo = "nombre_wikidata"
        )
    )
}

#' Contertulios habituales de cada programa
#'
#' @return data.frame medio, programa, nombre, dias, desde, hasta y, si es una
#'   persona de la base, ente_id, coincidencia (nombre_completo o
#'   nombre_corto), partido (formación por la que salió elegida la última
#'   vez), ultima_leg y activo (escaño o cargo de gobierno abierto).
#' @export
tertulias_habituales <- function(
    con, min_dias = 3, min_dias_radio = 2, min_span = 28, exigir_mesa = TRUE,
    max_cargo = 0.3, min_mesa = 3, min_voz = 15
) {
    # Canales comprobados aunque la captura esté en pausa («pendiente», p. ej.
    # la SER por robots.txt): pausar para la captura, no esconde lo
    # archivado. Fuera las bajas y los canales del rastreo sin comprobar.
    d <- DBI::dbGetQuery(con, paste0("SELECT p.descripcion AS texto,
            substr(p.publicado_en, 1, 10) AS dia, c.nombre AS programa,
            COALESCE(m.nombre, c.nombre) AS medio
        FROM pieza p
        JOIN canal c ON c.id = p.canal_id
        LEFT JOIN ente m ON m.id = c.ente_id
        WHERE c.propio = 0 AND c.estado <> 'baja' AND c.comprobado_via IS NOT
            NULL AND length(p.descripcion) > 20", .sql_mostrable(con, "c.id")))
    d$programa <- sub(" · web$", "", d$programa)
    # regla:activo-participacion-v1: canales de noticias, cuyas descripciones
    # nombran a quien sale en la noticia, no a una mesa
    d <- d[!d$programa %in% .canales_no_mesa(), ]
    d$texto_crudo <- d$texto
    d$texto <- .texto_plano(d$texto)
    fi <- .firmas_activos(con)
    cargo <- DBI::dbGetQuery(con, "SELECT ente_a, desde, COALESCE(hasta,
            '9999') AS hasta
        FROM ente_vinculo
        WHERE tipo IN ('diputado', 'senador', 'miembro_gobierno') AND desde IS
            NOT NULL")
    # Más fuentes de la misma lista: segmentos «Nombre:» de la televisión y la
    # presentación de la mesa en las transcripciones (cuentan igual: 3 días)
    tr <- .invitados_transcripciones(con)
    # radio: los programas con listas sacadas de las transcripciones (2 días)
    radio <- unique(tr$programa)
    # origen de cada aparición (regla:activo-participacion-v2): «lista» (la
    # mesa que da el programa), «transcripcion» (la presentan en antena),
    # «clip» (título de un clip) y «clip_cargo» (clip de un político con
    # cargo: entrevista)
    con_origen <- function(x, o) {
        if (is.null(x) || !nrow(x)) return(NULL)
        if (!"origen" %in% names(x)) x$origen <- o
        x[, c("texto", "dia", "programa", "medio", "origen")]
    }
    d <- rbind(
        con_origen(d, "lista"),
        con_origen(.invitados_segmentos(d, fi, cargo), "lista"),
        con_origen(tr, "transcripcion"),
        con_origen(.invitados_clips(con, fi, cargo), "clip"),
        con_origen(.invitados_aposicion(d), "lista")
    )
    # Un debate entre cargos no es una tertulia: fuera las listas con dos
    # personas o más que ese día tenían escaño
    esc <- DBI::dbGetQuery(con, "SELECT ente_a, desde, COALESCE(hasta, '9999')
            AS hasta
        FROM ente_vinculo
        WHERE tipo IN ('diputado', 'senador') AND desde IS NOT NULL")
    filtro <- function(n, dia) {
        e <- fi$ente_id[match(.sin_tildes(n), fi$firma)]
        e <- unique(e[!is.na(e)])
        sum(
            vapply(
                e, function(x)
                    any(esc$ente_a == x & esc$desde <= dia & esc$hasta >= dia),
                NA
            )
        ) < 2
    }
    # Se calcula con 1 día para guardar también las apariciones sueltas (1 o 2
    # días, por debajo del umbral): no cuentan como contertulios, pero Activos
    # las pasa al censo (R/activos.R). El umbral se aplica al final.
    a <- .habituales(d, 1, filtro, 1, radio, todo = TRUE)
    if (is.null(a)) return(NULL)
    # corroboración por turnos de voz: días en que el presentador le cedió la
    # palabra por su nombre completo en ese programa
    tv <- .turnos_voz()
    a$voz_dias <- 0L
    if (!is.null(tv) && nrow(tv)) {
        tv <- tv[!is.na(tv$completo) & tv$es_presentador != "1", ]
        cl <- paste(tv$programa, .sin_tildes(tolower(tv$completo)), sep = "\r")
        dias <- tapply(tv$dia, cl, function(x) length(unique(x)))
        k <- paste(a$programa, .sin_tildes(tolower(a$nombre)), sep = "\r")
        a$voz_dias <- as.integer(ifelse(k %in% names(dias), dias[k], 0L))
    }
    k <- match(.sin_tildes(a$nombre), fi$firma)
    # hipocorísticos («Paco Vázquez» → «Francisco Vázquez»,
    # modelo/tertulias/hipocoristicos.csv): solo si una única variante casa
    for (i in which(is.na(k))) {
        vv <- setdiff(.variantes_nombre(a$nombre[i])[[1]], a$nombre[i])
        j <- unique(stats::na.omit(match(.sin_tildes(vv), fi$firma)))
        if (length(unique(fi$ente_id[j])) == 1) k[i] <- j[1]
    }
    a$ente_id <- fi$ente_id[k]
    a$coincidencia <- fi$tipo[k]
    # Homónimo seguro: la persona de la base murió antes de la primera
    # aparición (Wikidata, con el QID verificado o la única propuesta)
    def <- DBI::dbGetQuery(con, "
        SELECT x.ente_id, substr(MIN(d.valor), 1, 4) anio
        FROM ( SELECT id ente_id, wikidata_qid qid FROM ente WHERE wikidata_qid
            IS NOT NULL UNION ALL SELECT ente_id, MIN(valor) FROM
            identificador_propuesta WHERE sistema = 'wikidata' AND estado =
            'candidata' GROUP BY ente_id HAVING COUNT(*) = 1) x
        JOIN wd_dato d ON d.qid = x.qid AND d.propiedad = 'P570'
        GROUP BY x.ente_id")
    muerto <- suppressWarnings(
        as.integer(def$anio[match(a$ente_id, def$ente_id)])
    ) < as.integer(substr(a$desde, 1, 4))
    a$ente_id[which(muerto)] <- NA
    a$coincidencia[which(muerto)] <- NA
    # homónimos revisados a mano (modelo/tertulias/identidad.csv, decisión
    # «no»):
    # el cruce por nombre no vale para esa persona («Gema López»,
    # «Miguel González»… eran periodistas, no los diputados del mismo nombre)
    rv_ruta <- file.path(.raiz(), "modelo", "tertulias", "identidad.csv")
    if (file.exists(rv_ruta)) {
        rv <- utils::read.csv(
            rv_ruta, colClasses = "character", encoding = "UTF-8"
        )
        no <- paste(a$nombre, a$ente_id) %in%
            paste(rv$nombre, rv$ente_id)[
                rv$decision == "no" & nzchar(rv$ente_id)
            ]
        a$ente_id[no] <- NA
        a$coincidencia[no] <- NA
    }
    # muerte antes de la aparición (Wikidata P570) y profesión no política que
    # da el propio programa sin que la persona de la base la tenga
    r <- .rechazo_cruce(
        con, a$nombre, a$ente_id, a$desde, a$coincidencia, a$medio
    )
    if (any(r)) message(sprintf(
        "TERTULIAS: %d cruces rechazados (muerte o profesión): %s", sum(r),
        paste(unique(a$nombre[r]), collapse = ", ")
    ))
    a$ente_id[r] <- NA
    a$coincidencia[r] <- NA
    el <- DBI::dbGetQuery(con, "SELECT v.ente_a, e.nombre AS partido, v.desde,
            v.detalle
        FROM ente_vinculo v
        JOIN ente e ON e.id = v.ente_b
        WHERE v.tipo = 'electo_por'
        ORDER BY v.desde DESC")
    el <- el[!duplicated(el$ente_a), ]
    j <- match(a$ente_id, el$ente_a)
    a$partido <- el$partido[j]
    a$ultima_leg <- sub("^Leg\\. ([^ ]+).*$", "\\1", el$detalle[j])
    act <- DBI::dbGetQuery(con, "SELECT DISTINCT ente_a
        FROM ente_vinculo
        WHERE tipo IN ('diputado', 'senador', 'miembro_gobierno') AND hasta IS
            NULL")$ente_a
    a$activo <- !is.na(a$ente_id) & a$ente_id %in% act
    a <- a[order(a$medio, a$programa, -a$dias), ]
    # todo lo contado, también lo descartado, para medir y revisar
    completo <- a
    a <- a[a$dias > 0, ]
    ok <- a$dias_ano >= ifelse(a$programa %in% radio, min_dias_radio, min_dias)
    # participación repartida en el tiempo (regla:activo-participacion-v1):
    # una racha de pocos días por una noticia o una campaña no es
    # ser contertulio; primera y última aparición, al menos `min_span` días
    # (o la mitad del archivo del programa si este es más corto: los feeds
    # recientes de la radio solo cubren unas semanas)
    span <- as.numeric(as.Date(a$hasta) - as.Date(a$desde))
    arch <- stats::ave(as.numeric(as.Date(a$hasta)), a$programa, FUN = max) -
        stats::ave(as.numeric(as.Date(a$desde)), a$programa, FUN = min)
    cond <- span >= pmin(min_span, arch / 2)
    ok <- ok & (is.na(cond) | cond)
    # turnos de voz (el presentador le cede la palabra por su nombre) en
    # `min_voz` días o más: participa de forma habitual aunque la lista de la
    # mesa solo conste unos pocos días (regla:activo-participacion-v2)
    ok <- ok | a$voz_dias >= min_voz
    # regla:activo-participacion-v2: quien solo viene de clips,
    # sin mesa ni turno de voz, y casi siempre como político con cargo es un
    # entrevistado, no contertulio; `exigir_mesa = FALSE` la desactiva
    # Los clips son la única fuente de laSexta y Antena 3 y mezclan a
    # tertulianos y entrevistados: se descarta solo a quien viene de clips
    # y en `max_cargo` o más de ellos lo presentan por su cargo; una mesa
    # suelta (< `min_mesa` días) no basta. Medido el 2026-11-24: deja fuera
    # a Ayuso, Colau, Rivera… (45 filas, el 2,4 %)
    cargo_pc <- a$dias_cargo / (a$dias + a$dias_cargo)
    mesa <- !exigir_mesa | a$dias_mesa >= min_mesa | a$voz_dias > 0 |
        cargo_pc < max_cargo
    out <- a[ok & mesa, ]
    attr(out, "completo") <- completo
    attr(out, "v1v2") <- a[ok & !mesa, ]
    # apariciones sueltas: por debajo del umbral y sin persona de la base (los
    # políticos que van de invitados no son perfiles de medios)
    attr(out, "sueltos") <- a[!ok & is.na(a$ente_id), ]
    out
}

#' Exportar los contertulios habituales para METAPOLÍTICA
#'
#' Escribe <dir>/tertulias.json: por medio, cuántos contertulios habituales se
#' identifican y cuántos fueron diputados o senadores, con su familia política;
#' y, de `contertulio_vinculo` (vinculos_contertulios()), cuántos tienen un
#' vínculo documentado con un partido o un gobierno y la lista de vínculos de
#' cada persona, con su fuente.
# Alias de nombre (modelo/tertulias/alias_nombre.csv, regla:alias-nombre-v1):
# el programa nombra a la misma persona sin segundo apellido; se unifica al
# nombre completo para no contarla dos veces (el padre y el hijo homónimos no se
# tocan: solo lo listado).
.alias_nombre <- function(x) {
    ru <- file.path(.raiz(), "modelo", "tertulias", "alias_nombre.csv")
    if (!file.exists(ru) || !length(x)) return(x)
    al <- utils::read.csv(ru, colClasses = "character", encoding = "UTF-8")
    k <- match(x, al$alias)
    x[!is.na(k)] <- al$nombre_completo[k[!is.na(k)]]
    x
}

#' @export
tertulias_exportar <- function(
  con, dir = "web/datos", familias = "modelo/metapolitica/familias.csv",
  min_dias = 3
) {
    # sin hablantes excluidos (regla:hablantes-excluidos-v1,
    # R/publicar_filtros.R): al salir, solo reescribe los JSON que
    # los citen
    t_excl <- Sys.time() - 1
    on.exit(.excluir_en_salida(con, dir, t_excl, recursivo = FALSE), add = TRUE)
    a <- tertulias_habituales(con, min_dias)
    sueltos <- attr(a, "sueltos")
    a$nombre <- .alias_nombre(a$nombre)
    fam <- utils::read.csv(
        familias, colClasses = "character", encoding = "UTF-8"
    )
    a$familia <- ifelse(
        is.na(a$partido), NA_character_, .familia_de(a$partido, fam)
    )
    a$familia <- .familia_cortes(a$familia, a$ente_id, a$ultima_leg, con)
    e <- DBI::dbGetQuery(
        con, "SELECT id, nombre FROM ente WHERE tipo = 'persona'"
    )
    a$persona <- e$nombre[match(a$ente_id, e$id)]
    # una fila por medio y persona (la misma persona en varios programas del
    # medio cuenta una vez)
    pm <- do.call(
        rbind,
        lapply(split(a, paste(a$medio, a$nombre)), function(x) {
            x <- x[order(-x$dias), ]
            data.frame(
                x[
                    1,
                    c(
                        "medio", "nombre", "ente_id", "persona", "coincidencia",
                        "partido", "familia", "ultima_leg", "activo"
                    )
                ],
                dias = sum(x$dias), voz_dias = sum(x$voz_dias %||% 0L),
                desde = min(x$desde), hasta = max(x$hasta),
                programas = paste(unique(x$programa), collapse = " · ")
            )
        })
    )
    medios <- do.call(rbind, lapply(split(pm, pm$medio), function(x)
        data.frame(
            medio = x$medio[1], contertulios = nrow(x),
            parlamentarios = sum(!is.na(x$ente_id)),
            programas = length(unique(a$programa[a$medio == x$medio[1]]))
        )))
    # Vínculos documentados con partidos y gobiernos (R/vinculos.R): por
    # medio, cuántos contertulios tienen alguno; por persona, la lista
    v <- vinculos_resumen(con)
    # un nombre de pila solo («Mari Carmen») no identifica a nadie: sus
    # vínculos guardados no se publican (.vin_solo_pila en
    # vinculos.R)
    if (!is.null(v)) {
        v <- v[!.vin_solo_pila(v$nombre, .vin_ine("fuentes/VINCULOS")), ]
        if (!nrow(v)) v <- NULL
    }
    # erratas de OCR en las listas antiguas (generales 1982-1993): si el nombre
    # o la candidatura leídos llevan cifras o signos sueltos, el vínculo baja a
    # «ambiguo»
    # (regla:ocr-baja-confianza-v1, asistente:claude)
    if (!is.null(v) && nrow(v)) {
        malo <- v$tipo %in% "candidato" & v$estado %in% "documentado" &
            (
                grepl("[0-9:;]", v$nombre_en_fuente %||% "") |
                    grepl(
                        "[:;]|[a-zñ][A-ZÁÉÍÓÚ]{3}",
                        v$organizacion %||% "", perl = TRUE
                    ))
        # nombre frecuente (>= 10 homónimos) cuya única confirmación es lo que
        # dice el programa, en listas de 1982-1993 (p. ej. «Nicolás Redondo
        # Urbieta» ≠ Terreros)
        hom <- DBI::dbGetQuery(con, "SELECT nombre, tipo, fecha,
                nombre_en_fuente, MAX(homonimos_ine) AS h
            FROM contertulio_vinculo
            GROUP BY nombre, tipo, fecha, nombre_en_fuente")
        h <- hom$h[
            match(
                paste(v$nombre, v$tipo, v$fecha, v$nombre_en_fuente),
                paste(hom$nombre, hom$tipo, hom$fecha, hom$nombre_en_fuente)
            )
        ]
        h[is.na(h)] <- 0
        malo <- malo | (v$tipo %in% "candidato" & v$estado %in% "documentado" &
            as.character(substr(v$fecha, 1, 4)) < "1994" & h >= 10 &
            grepl("el propio programa", v$motivo %||% "", fixed = TRUE))
        malo[is.na(malo)] <- FALSE
        if (any(malo)) {
            v$estado[malo] <- "ambiguo"
            v$motivo[malo] <- paste0(
                v$motivo[malo],
                paste0(
                    " | posible errata de OCR en el nombre o la candidatura: ",
                    "sin verificar"
                )
            )
        }
    }
    # quien no casó por nombre pero sí por Wikidata (R/vinculos.R) también es
    # parlamentario
    if (!is.null(v) && "ente_id" %in% names(v)) {
        ve <- v[
            v$tipo == "parlamentario" & !is.na(v$ente_id),
            c("nombre", "ente_id", "organizacion", "fecha")
        ]
        ve <- ve[order(ve$fecha, decreasing = TRUE), ]
        rv_ruta <- file.path(.raiz(), "modelo", "tertulias", "identidad.csv")
        # los «no» revisados tampoco valen por Wikidata
        if (file.exists(rv_ruta)) {
            rv <- utils::read.csv(
                rv_ruta, colClasses = "character", encoding = "UTF-8"
            )
            ve <- ve[
                !paste(ve$nombre, ve$ente_id) %in%
                    paste(rv$nombre, rv$ente_id)[rv$decision == "no"],
            ]
        }
        k <- is.na(pm$ente_id) & pm$nombre %in% ve$nombre
        j <- match(pm$nombre, ve$nombre)
        # el vínculo es del nombre, no de la fila: se comprueba para cada medio
        # (Manuel Marín de RTVE en 2014 no es el de COPE en 2026)
        k[k] <- !.rechazo_cruce(
            con, pm$nombre[k], ve$ente_id[j[k]], pm$desde[k],
            rep("vinculo", sum(k)), pm$medio[k]
        )
        j <- match(pm$nombre[k], ve$nombre)
        pm$ente_id[k] <- ve$ente_id[j]
        pm$partido[k] <- ve$organizacion[j]
        pm$familia[k] <- ifelse(
            is.na(pm$partido[k]), NA_character_, .familia_de(pm$partido[k], fam)
        )
        medios$parlamentarios <- vapply(
            medios$medio, function(m) sum(!is.na(pm$ente_id[pm$medio == m])), 0L
        )
    }
    # tipos que cuentan como vínculo documentado (+ representante de
    # partido, cargo sindical, cargo de confianza y candidatura local, migración
    # 050)
    cuenta <- c(
        "parlamentario", "gobierno", "candidato", "alto_cargo",
        "designado_cortes", "representante_partido", "sindicato_cargo",
        "cargo_confianza", "candidato_local"
    )
    con_v <- if (is.null(v))
        character(0) else
        unique(
            v$nombre[
                v$capa == "primaria" & v$estado == "documentado" & v$tipo %in%
                    cuenta
            ]
        )
    # filas cuyo vínculo depende de una persona de la base rechazada para ese
    # medio (muerte antes de la aparición, profesión): sin ese vínculo
    pm$rechazo <- NA_character_
    if (!is.null(v) && "ente_id" %in% names(v)) {
        ve2 <- v[!is.na(v$ente_id), c("nombre", "ente_id")]
        ve2 <- ve2[!duplicated(ve2), ]
        fi2 <- which(pm$nombre %in% ve2$nombre & is.na(pm$ente_id))
        pr <- do.call(
            rbind,
            lapply(
                fi2, function(i)
                    data.frame(
                        i = i, e = ve2$ente_id[ve2$nombre == pm$nombre[i]]
                    )
            )
        )
        if (!is.null(pr) && nrow(pr)) { # una sola llamada para todas las filas
            r <- .rechazo_cruce(
                con, pm$nombre[pr$i], pr$e, pm$desde[pr$i],
                rep("vinculo", nrow(pr)), pm$medio[pr$i]
            )
            for (i in unique(pr$i[r]))
                pm$rechazo[i] <- paste(pr$e[pr$i == i & r], collapse = "|")
        }
    }
    vale <- function(i) { # vínculos que valen para la fila i de pm
        # solo vínculos documentados: los «ambiguo» (homónimos, erratas de OCR)
        # no se publican (revisión jurídica 7; RGPD 5.1.c y 5.1.d;
        # regla:solo-documentados-v1)
        x <- v[v$nombre == pm$nombre[i] & v$estado %in% "documentado", ]
        if (is.na(pm$rechazo[i])) return(x)
        x[
            is.na(x$ente_id) | !x$ente_id %in%
                strsplit(pm$rechazo[i], "|", fixed = TRUE)[[1]],
        ]
    }
    fila_v <- vapply(seq_len(nrow(pm)), function(i) {
        if (is.null(v)) return(FALSE)
        x <- vale(i)
        any(
            x$capa == "primaria" & x$estado == "documentado" & x$tipo %in%
                cuenta
        )
    }, NA)
    con_amb <- if (is.null(v))
        character(0) else
        setdiff(
            unique(
                v$nombre[
                    v$capa == "primaria" & v$estado == "ambiguo" & v$tipo %in%
                        cuenta
                ]
            ),
            con_v
        )
    con_ref <- if (is.null(v))
        character(0) else unique(v$nombre[v$capa == "referencia"])
    medios$vinculados <- vapply(
        medios$medio, function(m) sum(fila_v[pm$medio == m]), 0L
    )
    medios$vinculados_ambiguos <- vapply(
        medios$medio, function(m) sum(pm$nombre[pm$medio == m] %in% con_amb), 0L
    )
    medios$vinculados_referencia <- vapply(
        medios$medio,
        function(m) sum(pm$nombre[pm$medio == m] %in% setdiff(con_ref, con_v)),
        0L
    )
    # lo que dice el propio programa (descrito_medio), sin registro oficial
    con_med <- if (is.null(v))
        character(0) else
        setdiff(
            unique(
                v$nombre[v$tipo == "descrito_medio" & v$estado == "documentado"]
            ),
            con_v
        )
    medios$vinculados_medio <- vapply(
        medios$medio, function(m) sum(pm$nombre[pm$medio == m] %in% con_med), 0L
    )
    # lo que dice la propia persona en antena (capa «autodeclarado»): aparte, no
    # cuenta
    con_auto <- if (is.null(v))
        character(0) else
        setdiff(
            unique(
                v$nombre[v$tipo == "autodeclarado" & v$estado == "documentado"]
            ),
            con_v
        )
    medios$vinculados_autodeclarado <- vapply(
        medios$medio, function(m) sum(pm$nombre[pm$medio == m] %in% con_auto),
        0L
    )
    medios$vinculos_tipos <- lapply(medios$medio, function(m) {
        if (is.null(v)) return(stats::setNames(list(), character(0)))
        x <- v[
            v$nombre %in% pm$nombre[pm$medio == m] & v$capa == "primaria" &
                v$estado == "documentado" & v$tipo %in% cuenta,
        ]
        as.list(tapply(x$nombre, x$tipo, function(z) length(unique(z))))
    })
    vin <- if (is.null(v)) list() else {
        pm$fila <- seq_len(nrow(pm))
        pv <- pm[
            vapply(
                pm$fila, function(i) any(vale(i)$tipo != "otro_nombramiento"),
                NA
            ),
        ]
        pv <- pv[order(!fila_v[pv$fila], -pv$dias), ]
        # persona de la base por el nombre (solo para la foto) y, si no, foto de
        # Wikidata
        ve_id <- if ("ente_id" %in% names(v))
            unique(v$nombre[!is.na(v$ente_id)]) else character(0)
        falta <- is.na(pv$ente_id) & !pv$nombre %in% ve_id
        pn <- rep(NA_character_, nrow(pv))
        pn[falta] <- .contertulio_persona(
            con, pv$nombre[falta], pv$desde[falta]
        )
        wd <- .contertulios_wikidata()
        # crédito de la foto oficial (fuente y fecha de consulta; Ley 37/2007)
        fo <- if (DBI::dbExistsTable(con, "persona_foto"))
            DBI::dbGetQuery(
                con,
                paste0(
                    "SELECT ente_id, sistema, capturado_en FROM ",
                    "v_publico_foto_oficial"
                )
            )
        else NULL
        lapply(seq_len(nrow(pv)), function(k) {
            x <- vale(pv$fila[k])
            x <- x[x$tipo != "otro_nombramiento", ]
            # ente de la base (para la foto oficial): el del cruce, el del
            # vínculo o el del nombre
            ent <- c(pv$ente_id[k], if ("ente_id" %in% names(x)) x$ente_id)
            ent <- ent[!is.na(ent)][1]
            por_nombre <- is.na(ent) && !is.na(pn[k])
            if (por_nombre) ent <- pn[k]
            w <- if (is.na(ent) && !is.null(wd))
                match(pv$nombre[k], wd$nombre) else NA_integer_
            c(
                list(
                    medio = pv$medio[k], nombre = pv$nombre[k], ente_id = ent,
                    ente_por_nombre = por_nombre,
                    foto_fuente = if (
                        !is.null(fo) && !is.na(ent) && ent %in% fo$ente_id)
                        fo$sistema[match(ent, fo$ente_id)]
                    else NULL,
                    foto_fecha = if (
                        !is.null(fo) && !is.na(ent) && ent %in% fo$ente_id)
                        substr(fo$capturado_en[match(ent, fo$ente_id)], 1, 10)
                    else NULL, programas = pv$programas[k], dias = pv$dias[k],
                    voz_dias = pv$voz_dias[k], desde = pv$desde[k],
                    hasta = pv$hasta[k], parlamentario = !is.na(pv$ente_id[k]),
                    vinculado = fila_v[pv$fila[k]],
                    descrito_medio = pv$nombre[k] %in% con_med,
                    autodeclarado = pv$nombre[k] %in% con_auto,
                    vinculos = data.frame(
                        tipo = x$tipo, organizacion = x$organizacion,
                        cargo = x$cargo, fecha = x$fecha, hasta = x$hasta,
                        nombre_en_fuente = x$nombre_en_fuente,
                        fuente_url = x$url, fuente_tipo = x$capa,
                        estado = x$estado, motivo = x$motivo
                    )
                ),
                if (!is.na(w))
                    as.list(
                        wd[
                            w,
                            c(
                                "wd_qid", "wd_descripcion", "foto_wd",
                                "foto_wd_pagina"
                            )
                        ]
                    )
            )
        })
    }
    # logo de cada medio (modelo/medios/logos.csv: P154 de Wikidata, archivo de
    # Commons)
    lg_ruta <- file.path(.raiz(), "modelo", "medios", "logos.csv")
    if (file.exists(lg_ruta)) {
        lg <- utils::read.csv(
            lg_ruta, encoding = "UTF-8", stringsAsFactors = FALSE
        )
        # copia propia (R/fotos_commons.R)
        medios$logo_url <- .foto_local(lg$logo_url, pagina = lg$logo_pagina)[
            match(medios$medio, lg$medio)
        ]
        medios$logo_pagina <- lg$logo_pagina[match(medios$medio, lg$medio)]
    }
    # medios retirados por reserva de minería de textos y datos
    # (modelo/medios/tdm.csv): no se transcriben y por eso faltan sus tertulias;
    # la página los lista desde aquí
    tdm <- .tdm()
    tdm <- tdm[tdm$nivel == "retirar", ]
    reservas <- data.frame(
        medio = tdm$medio, url = tdm$url_aviso_legal, stringsAsFactors = FALSE
    )
    out <- list(
        generado = .ahora(), min_dias = min_dias, reservas = reservas,
        medios = medios[order(-medios$contertulios), ],
        parlamentarios = pm[!is.na(pm$ente_id), ][
            order(-pm$dias[!is.na(pm$ente_id)]),
        ],
        programas = sort(unique(a$programa)), vinculos_tipos_cuentan = cuenta,
        vinculos = vin
    )
    ruta <- file.path(dir, "tertulias.json")
    jsonlite::write_json(
        out, ruta, auto_unbox = TRUE, na = "null", null = "null",
        dataframe = "rows"
    )
    message(sprintf(
        paste0(
            "TERTULIAS: %d medios, %d contertulios habituales, %d fueron ",
            "diputados o senadores, %d con vínculo documentado, %d más ",
            "descritos por el medio, %d con afiliación dicha por la propia ",
            "persona, %d corroborados por turnos de voz"
        ),
        nrow(medios), nrow(pm), sum(!is.na(pm$ente_id)), sum(fila_v),
        sum(pm$nombre %in% con_med), sum(pm$nombre %in% con_auto),
        sum(pm$voz_dias > 0)
    ))
    # censo de perfiles mediáticos (R/activos.R): con los mismos
    # habituales
    tryCatch(
        {
            attr(a, "sueltos") <- sueltos
            perfil_mediatico_exportar(con, dir, habituales = a)
        },
        error = function(e)
            message("CENSO: no se pudo exportar: ", conditionMessage(e))
    )
    invisible(ruta)
}

# Persona de la base para la foto de un contertulio cuyo vínculo no trae
# ente_id: nombre completo o «Nombre
# Apellido1» que solo valga para una persona con cargo (diputados, oradores
# del Congreso, senadores), descartando a quien murió antes de la primera
# aparición. Los homónimos se revisan a mano en modelo/tertulias/identidad.csv
# (decision si/no, asistente:claude); un «no» deja fuera esa persona. Solo da
# la foto: no cambia quién cuenta como parlamentario.
.contertulio_persona <- function(con, nombre, desde) {
    id <- DBI::dbGetQuery(con, "SELECT DISTINCT i.ente_id, i.valor
        FROM ente_identificador i
        JOIN ente e ON e.id = i.ente_id
        WHERE e.tipo = 'persona' AND e.es_ejemplo = 0 AND i.valor LIKE '%,%'
            AND i.sistema IN ('congreso_diputado', 'congreso_orador')")
    p <- strsplit(id$valor, ",\\s*")
    ok <- lengths(p) == 2
    id <- id[ok, ]
    p <- p[ok]
    nom <- trimws(vapply(p, `[`, "", 2))
    ape <- trimws(vapply(p, `[`, "", 1))
    ape1 <- vapply(strsplit(ape, "\\s+"), function(w) {
        k <- 1
        while (
            k < length(w) && tolower(w[k]) %in%
                c("de", "del", "la", "las", "los", "y", "i")) k <- k + 1
        paste(w[seq_len(k)], collapse = " ")
    }, "")
    nn <- strsplit(nom, "\\s+")
    dos <- lengths(nn) == 2
    # senadores sin «Apellidos, Nombre» en sus identificadores: el nombre de la
    # base
    sen <- DBI::dbGetQuery(con, "SELECT id ente_id, nombre
        FROM ente
        WHERE tipo = 'persona' AND es_ejemplo = 0 AND id IN (SELECT ente_id
            FROM ente_identificador WHERE sistema = 'senado_senador') AND id
            NOT IN (SELECT ente_id FROM ente_identificador WHERE valor LIKE
            '%,%')")
    f <- rbind(
        data.frame(firma = .sin_tildes(paste(nom, ape)), ente_id = id$ente_id),
        data.frame(firma = .sin_tildes(sen$nombre), ente_id = sen$ente_id),
        data.frame(
            firma = .sin_tildes(paste(vapply(nn, `[`, "", 1), ape1)),
            ente_id = id$ente_id
        ),
        data.frame(
            firma = .sin_tildes(
                paste(vapply(nn, function(w) w[length(w)], ""), ape1)
            )[dos],
            ente_id = id$ente_id[dos]
        )
    )
    f <- unique(f)
    muerte <- DBI::dbGetQuery(con, "
        SELECT x.ente_id, substr(MIN(d.valor), 1, 4) anio
        FROM ( SELECT id ente_id, wikidata_qid qid FROM ente WHERE wikidata_qid
            IS NOT NULL UNION SELECT ente_id, valor FROM ente_identificador
            WHERE sistema = 'wikidata') x
        JOIN wd_dato d ON d.qid = x.qid AND d.propiedad = 'P570'
        GROUP BY x.ente_id")
    rv_ruta <- file.path(.raiz(), "modelo", "tertulias", "identidad.csv")
    rv <- if (file.exists(rv_ruta))
        utils::read.csv(rv_ruta, colClasses = "character", encoding = "UTF-8")
    else
        data.frame(
            nombre = character(0), ente_id = character(0),
            decision = character(0)
        )
    rv <- rv[nzchar(rv$ente_id), ]
    vapply(seq_along(nombre), function(i) {
        si <- rv$ente_id[rv$nombre == nombre[i] & rv$decision == "si"]
        if (length(si) == 1) return(si)
        e <- unique(f$ente_id[f$firma == .sin_tildes(nombre[i])])
        anio <- suppressWarnings(
            as.integer(muerte$anio[match(e, muerte$ente_id)])
        )
        e <- e[is.na(anio) | anio >= as.integer(substr(desde[i], 1, 4))]
        e <- setdiff(
            e, rv$ente_id[rv$nombre == nombre[i] & rv$decision == "no"]
        )
        if (length(e) == 1) {
            message(
                sprintf(
                    paste0(
                        "TERTULIAS: «%s» enlazado por nombre con %s sin ",
                        "revisar (anótalo en modelo/tertulias/identidad.csv)"
                    ),
                    nombre[i], e
                )
            )
            e
        } else NA_character_
    }, "")
}

# Foto de Wikidata de los contertulios que no están en la base: el mismo cruce
# por nombre que las firmas de OPINIÓN (firmas_wikidata(), R/firmas_wikidata.R,
# sobre el extracto local, asistente:claude, sin verificar), guardado en
# fuentes/TERTULIAS/contertulios_wikidata.tsv. Los «no» con qid de
# modelo/tertulias/identidad.csv quedan fuera.
.contertulios_wikidata <- function() {
    ruta <- file.path(
        .raiz(), "fuentes", "TERTULIAS", "contertulios_wikidata.tsv"
    )
    if (!file.exists(ruta)) return(NULL)
    fw <- utils::read.delim(
        ruta, colClasses = "character", encoding = "UTF-8", quote = ""
    )
    fw <- fw[grepl("\\.(jpe?g|png)$", fw$archivo, ignore.case = TRUE), ]
    rv_ruta <- file.path(.raiz(), "modelo", "tertulias", "identidad.csv")
    if (file.exists(rv_ruta)) {
        rv <- utils::read.csv(
            rv_ruta, colClasses = "character", encoding = "UTF-8"
        )
        fw <- fw[
            !paste(fw$firma, fw$qid) %in%
                paste(rv$nombre, rv$qid)[rv$decision == "no" & nzchar(rv$qid)],
        ]
    }
    f <- gsub(" ", "_", fw$archivo)
    h <- vapply(f, digest::digest, "", algo = "md5", serialize = FALSE)
    enc <- utils::URLencode(f, reserved = TRUE)
    pag <- paste0("https://commons.wikimedia.org/wiki/File:", enc)
    data.frame(
        nombre = fw$firma, wd_qid = fw$qid, wd_descripcion = fw$descripcion,
        # copia propia de la miniatura, sin cookies de terceros
        # (R/fotos_commons.R)
        foto_wd = .foto_local(
            sprintf(
                paste0(
                    "https://upload.wikimedia.org/wikipedia/commons/thumb/%s/",
                    "%s/%s/120px-%s"
                ),
                substr(h, 1, 1), substr(h, 1, 2), enc, enc
            ),
            pagina = pag
        ),
        foto_wd_pagina = pag
    )
}

# Variantes de un nombre por su hipocorístico: «Paco Vázquez» → «Paco
# Vázquez», «Francisco Vázquez». La tabla es
# pública y editable (modelo/tertulias/hipocoristicos.csv, asistente:claude).
# Solo cambia la primera palabra. Devuelve una lista de vectores, el primero
# siempre el nombre tal cual.
.variantes_nombre <- function(nombre) {
    ruta <- file.path(.raiz(), "modelo", "tertulias", "hipocoristicos.csv")
    h <- if (file.exists(ruta))
        utils::read.csv(ruta, colClasses = "character", encoding = "UTF-8") else
        data.frame(hipocoristico = character(0), nombre = character(0))
    lapply(nombre, function(n) {
        w <- strsplit(trimws(n), "\\s+")[[1]]
        if (length(w) < 2) return(n)
        full <- h$nombre[.sin_tildes(h$hipocoristico) == .sin_tildes(w[1])]
        if (!length(full)) return(n)
        unique(c(n, paste(full, paste(w[-1], collapse = " "))))
    })
}

# ¿Se rechaza el cruce de cada contertulio con la persona de la base `ente_id`?
# Dos reglas:
#   1. la persona de la base murió antes de la aparición `desde` (Wikidata
#      P570: wd_dato de la base y, si no está, el extracto local);
#   2. el cruce es por «Nombre Apellido1» (`coincidencia` nombre_corto o por un
#      vínculo del mismo nombre), el nombre es frecuente (INE ≥ 1), y el propio
#      programa, en ese medio, lo presenta con una profesión no política («el
#      periodista…», «…, abogado») y nunca con un papel político («la
#      ministra…»), y la persona de la base no tiene esa profesión en Wikidata
#      (P106).
.PROF_NO_POLITICA <- c(
    periodista = "periodista", abogad = "abogad[oa]",
    sociolog = "soci[oó]log[oa]", economista = "economista",
    politolog = "polit[oó]log[oa]", analista = "analista",
    escritor = "escritor[a]?", juez = "(?:ex)?jue(?:z|za)",
    magistrad = "magistrad[oa]", catedratic = "catedr[aá]tic[oa]",
    profesor = "profesor[a]?", investigador = "investigador[a]?",
    activista = "activista", presentador = "presentador[a]?",
    columnista = "columnista", corresponsal = "corresponsal",
    medic = "m[eé]dic[oa]", psicolog = "psic[oó]log[oa]",
    historiador = "historiador[a]?", filosof = "fil[oó]sof[oa]",
    humorista = "humorista", consultor = "consultor[a]?",
    empresari = "empresari[oa]", actor = "actor|actriz",
    director_medio = "director[a]? de (?:'|«|\\p{Lu})"
)
.rechazo_cruce <- function(con, nombre, ente_id, desde, coincidencia, medio) {
    out <- rep(FALSE, length(nombre))
    k <- which(!is.na(ente_id))
    if (!length(k)) return(out)
    ids <- unique(ente_id[k])
    q <- DBI::dbGetQuery(con, sprintf(
        "SELECT id ente_id, wikidata_qid qid
            FROM ente
            WHERE id IN (%1$s) AND wikidata_qid IS NOT NULL
            UNION SELECT ente_id, valor
            FROM ente_identificador
            WHERE sistema = 'wikidata' AND ente_id IN (%1$s)",
        .lista_sql(ids)
    ))
    muerte <- if (nrow(q)) DBI::dbGetQuery(con, sprintf(
        paste0(
            "SELECT qid, MIN(valor) valor FROM wd_dato WHERE propiedad = ",
            "'P570' AND qid IN (%s) GROUP BY qid"
        ),
        .lista_sql(unique(q$qid))
    )) else data.frame(qid = character(0), valor = character(0))
    k2 <- k[coincidencia[k] %in% c("nombre_corto", "nombre_wikidata",
        "vinculo")]
    falta <- setdiff(q$qid, muerte$qid)
    decl <- if (length(falta) || length(k2))
        tryCatch(.wd_personas_decl(), error = function(e) NULL) else NULL
    if (!is.null(decl) && length(falta)) {
        x <- decl[decl$qid %in% falta & decl$prop == "P570", c("qid", "valor")]
        if (nrow(x))
            muerte <- rbind(muerte, stats::aggregate(valor ~ qid, x, min))
    }
    q$muerte <- substr(muerte$valor[match(q$qid, muerte$qid)], 1, 10)
    for (i in k) {
        m <- q$muerte[q$ente_id == ente_id[i] & !is.na(q$muerte)]
        if (length(m) && !is.na(desde[i]) && min(m) < desde[i]) out[i] <- TRUE
    }
    k2 <- k2[!out[k2]]
    if (!length(k2)) return(out)
    # profesión que da el programa en ese medio; si también le da un papel
    # político («la ministra…», «el exdiputado…»), no se rechaza
    pp <- .profesion_programa(con, unique(nombre[k2]))
    ine <- .vin_ine(file.path(.raiz(), "fuentes", "VINCULOS"))
    oc <- if (!is.null(decl))
        decl[decl$qid %in% q$qid & decl$prop == "P106", c("qid", "valor")] else
        data.frame(qid = character(0), valor = character(0))
    et <- if (nrow(oc)) .wd_etiquetas(unique(oc$valor)) else character(0)
    oc$etq <- .sin_tildes(unname(et[oc$valor]))
    for (i in k2) {
        x <- pp[pp$nombre == nombre[i] & pp$medio == medio[i], ]
        if (!nrow(x) || any(x$politico)) next
        # un nombre poco frecuente (INE < 1) ya identifica: Marcos de Quinto
        # «empresario» es el exdiputado aunque Wikidata no lo diga
        if (.vin_homonimos(nombre[i], ine) < 1) next
        pr <- unique(x$prof)
        e <- oc$etq[oc$qid %in% q$qid[q$ente_id == ente_id[i]]]
        tiene <- vapply(
            pr, function(p)
                any(
                    grepl(
                        paste0("^(?:", .PROF_NO_POLITICA[[p]], ")"), e,
                        perl = TRUE
                    )
                ),
            NA
        )
        if (!any(tiene)) out[i] <- TRUE
    }
    out
}
# Profesiones no políticas con que los programas presentan a cada nombre en
# títulos y descripciones («El sociólogo Rafa López…», «Manuel Marín, director
# de 'Voz Pópuli'…»). Devuelve una lista con nombre: claves de
# .PROF_NO_POLITICA.
.profesion_programa <- function(con, nombres) {
    alt <- paste(.PROF_NO_POLITICA, collapse = "|")
    raices <- c(
        "periodista", "abogad", "sociólog", "sociolog", "economista",
        "politólog", "politolog", "analista", "escritor", "juez", "magistrad",
        "catedrátic", "profesor", "investigador", "activista", "presentador",
        "columnista", "corresponsal", "médic", "psicólog", "historiador",
        "filósof", "humorista", "consultor", "empresari", "actor",
        "actriz", "director"
    )
    w <- paste(
        sprintf(
            "p.titulo LIKE '%%%1$s%%' OR p.descripcion LIKE '%%%1$s%%'", raices
        ),
        collapse = " OR "
    )
    if (is.null(.tt_cache$prof)) .tt_cache$prof <- DBI::dbGetQuery(con, paste0(
        "SELECT p.titulo, p.descripcion, COALESCE(m.nombre, c.nombre) AS medio
            FROM pieza p
            JOIN canal c ON c.id = p.canal_id
            LEFT JOIN ente m ON m.id = c.ente_id
            WHERE c.propio = 0 AND (", w, ")", .sql_mostrable(con, "c.id")
    ))
    p <- .tt_cache$prof
    txt <- paste(
        p$titulo, ifelse(is.na(p$descripcion), "", p$descripcion), sep = " · "
    )
    pol <- paste0("(?i)\\b(?:el|la)\\s+(?:", .VIN_ROLES, ")\\b")
    filas <- lapply(nombres, function(n) {
        k <- which(grepl(n, txt, fixed = TRUE))
        if (!length(k)) return(NULL)
        t <- .texto_plano(txt[k])
        nq <- gsub("([.()\\[\\]{}+*?^$|\\\\])", "\\\\\\1", n, perl = TRUE)
        # profesión justo delante («el sociólogo Rafa López», «el periodista de
        # 'El País' Miguel González») o justo detrás en aposición
        re <- paste0(
            "(?i)\\b(?:el|la)\\s+(", alt,
            ")(?:\\s+de\\s+[^,.;:]{1,30}?)?,?\\s+(?-i)",
            nq, "\\b|\\b", nq, ",\\s+(?i)(?:el\\s+|la\\s+)?(", alt, ")"
        )
        do.call(rbind, lapply(seq_along(k), function(z) {
            m <- regmatches(t[z], gregexpr(re, t[z], perl = TRUE))[[1]]
            po <- grepl(paste0(pol, "[^.;:]{0,60}?", nq), t[z], perl = TRUE) ||
                grepl(
                    paste0(
                        nq, ",\\s+(?i)(?:el\\s+|la\\s+)?(?:", .VIN_ROLES, ")\\b"
                    ),
                    t[z], perl = TRUE
                )
            pr <- if (length(m))
                names(.PROF_NO_POLITICA)[
                    vapply(
                        .PROF_NO_POLITICA, function(r)
                            any(
                                grepl(
                                    paste0("(?i)\\b(?:", r, ")"), m, perl = TRUE
                                )
                            ),
                        NA
                    )
                ]
            else character(0)
            if (!length(pr) && !po) return(NULL)
            data.frame(
                nombre = n, medio = p$medio[k[z]],
                prof = if (length(pr)) pr else NA_character_, politico = po
            )
        }))
    })
    d <- do.call(rbind, filas)
    if (is.null(d))
        data.frame(
            nombre = character(0), medio = character(0), prof = character(0),
            politico = logical(0)
        )
    else {
        d$politico <- stats::ave(d$politico, d$nombre, d$medio, FUN = any)
        d[!is.na(d$prof) | d$politico, ]
    }
}
.tt_cache <- new.env()
