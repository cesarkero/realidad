# Mítines de campaña (regla:mitin-v1)
#
# Para cada pieza de tipo «mitin» con transcripción y voces separadas:
#  - cabecera: «Mitin de X · partido · lugar · fecha». X es la primera persona
#    del título (o de la descripción) que casa con la base o con
#    modelo/hechos/mitin_personas.csv; el partido, del canal
#    (mitin_partidos.csv); el lugar, del título, la descripción o, si no, de
#    lo que se oye en el acto (mitin_lugar.csv).
#  - oradores: voces que hablan 60 s o más. Cada una se identifica por su
#    presentación («tiene la palabra X», «os dejo con X»:
#    mitin_presentacion.csv)
#    si el nombre casa con la base o con un nombre escrito (título, descripción,
#    mitin_personas.csv). La voz del protagonista es la presentada con su nombre
#    o, si no, la que más habla (y no se presentó con otro nombre). Las demás,
#    con su nombre si se identifica y, si no, «otro orador»: nunca se atribuyen
#    al protagonista.
#  - propuestas (regla:propuesta-v3, ya en la tabla afirmacion), datos
#    comprobables (los de siempre, con su contraste), adversarios y partidos
#    nombrados (mitin_partidos.csv, mitin_personas.csv), tiempo por bloque CAP
#    (modelo/presencia/temas_cap.csv) y frases de argumentario (las que se
#    repiten casi iguales en mítines distintos del mismo partido).
#  Parámetros en modelo/hechos/mitin_reglas.csv. Todo por reglas fijas, sin IA;
#  lo marca asistente:claude, sin verificar.
#
#  mitines_exportar(con, dir) → <dir>/campana.json (vista de campaña) y
#  <dir>/m/<pieza>.json (análisis de cada mitin). Archivos aparte de las fichas:
#  una exportación con código antiguo no los pisa.

.MITIN_REGLA <- "regla:mitin-v1"

.mitin_leer <- function(f) utils::read.csv(file.path("modelo/hechos", f),
    encoding = "UTF-8", stringsAsFactors = FALSE,
    colClasses = "character", na.strings = character(0))

mitin_reglas <- function() {
    p <- .mitin_leer("mitin_reglas.csv")
    list(par = stats::setNames(suppressWarnings(as.numeric(p$valor)), p$clave),
        txt = stats::setNames(p$valor, p$clave),
        partidos = .mitin_leer("mitin_partidos.csv"),
        personas = .mitin_leer("mitin_personas.csv"),
        lugar = .mitin_leer("mitin_lugar.csv"),
        presenta = .mitin_leer("mitin_presentacion.csv"),
        mensajes = tryCatch(.mitin_leer("mitin_mensajes.csv"),
            error = function(e) NULL),
        temas = utils::read.csv("modelo/presencia/temas_cap.csv",
            encoding = "UTF-8", stringsAsFactors = FALSE))
}

# Texto plano para cotejar personas, lugares, palabras y propuestas: minúsculas
# sin tildes, conserva el apóstrofo («l'acte»)
.mitin_norm <- function(x) trimws(gsub("[^a-z0-9' ]+", " ",
    tolower(iconv(x, to = "ASCII//TRANSLIT"))))

# persona de la base o de mitin_personas.csv para un nombre (oído o escrito);
# NULL si no casa
.mitin_nombre <- function(nom, k, escritos, pila, R) {
    if (is.na(nom) || !nzchar(nom)) return(NULL)
    db <- .ent_cotejar(nom, k)
    if (!is.null(db)) return(list(nombre = db$nombre, ente_id = db$ente_id,
        como = "base"))
    e <- .ent_casar(nom, dia = escritos, pila = pila)
    if (is.na(e)) return(NULL)
    db <- .ent_cotejar(e, k)
    if (!is.null(db)) return(list(nombre = db$nombre, ente_id = db$ente_id,
        como = "escrito"))
    j <- match(e, R$personas$nombre)
    ent <- if (!is.na(j) &&
        nzchar(R$personas$ente[j])) .ent_cotejar(R$personas$ente[j],
        k) else NULL
    list(nombre = if (!is.null(ent)) ent$nombre else e, ente_id = ent$ente_id,
        como = "escrito")
}

# personas que nombra un texto escrito (título, descripción): base (claves de
# HOY y nombres completos) y mitin_personas.csv, con su posición, para elegir la
# primera
.mitin_personas_texto <- function(txt, k, R) {
    if (is.na(txt) || !nzchar(txt)) return(NULL)
    out <- list()
    for (j in seq_len(nrow(R$personas))) {
        m <- regexpr(R$personas$patron[j], txt, perl = TRUE)
        if (m > 0) {
            ent <- if (nzchar(R$personas$ente[j]))
                .ent_cotejar(R$personas$ente[j], k) else NULL
            out[[length(out) + 1]] <- data.frame(pos = as.integer(m),
                nombre = if (!is.null(ent)) ent$nombre else
                    R$personas$nombre[j],
                ente_id = if (!is.null(ent)) ent$ente_id else NA_character_,
                partido = R$personas$partido[j])
        }
    }
    N <- paste0("(?<n>", substr(.ENT_N, 2, nchar(.ENT_N) - 1), ")")
    m <- gregexpr(N, txt, perl = TRUE)[[1]]
    if (m[1] > 0) for (r in seq_along(m)) {
        nom <- substr(txt, m[r], m[r] + attr(m, "match.length")[r] - 1)
        db <- .ent_cotejar(nom, k)
        if (!is.null(db)) {
            jp <- match(db$nombre, R$personas$ente)
            out[[length(out) + 1]] <- data.frame(pos = m[r], nombre = db$nombre,
                ente_id = db$ente_id,
                partido = if (is.na(jp)) NA_character_ else
                    R$personas$partido[jp])
        }
    }
    if (!length(out)) return(NULL)
    x <- do.call(rbind, out)
    x <- x[order(x$pos), ]
    x[!duplicated(x$nombre), ]
}

# nombres escritos de un texto (para casar lo oído): tramos de 2 a 4 palabras
# con mayúscula
.mitin_escritos <- function(txt) {
    txt <- txt[!is.na(txt)]
    if (!length(txt)) return(character(0))
    N <- substr(.ENT_N, 2, nchar(.ENT_N) - 1)
    unique(unlist(regmatches(txt, gregexpr(N, txt, perl = TRUE))))
}

# lugar del mitin: título, descripción o lo que se oye (2 veces o más)
# topónimo oficial a mostrar (modelo/hechos/mitin_lugar_nombre.csv); las
# coordenadas siguen buscándose por el alias oficial→etiqueta del extracto
.mitin_lugar <- function(titulo, descripcion, textos, R) {
    l <- .mitin_lugar0(titulo, descripcion, textos, R)
    if (is.null(l)) return(l)
    nb <- tryCatch(.mitin_leer("mitin_lugar_nombre.csv"),
        error = function(e) NULL)
    if (!is.null(nb)) { base <- trimws(sub("\\s*\\([^)]*\\)\\s*$", "",
        l$nombre))
    j <- match(base, nb$lugar)
    if (!is.na(j)) l$nombre <- sub(base, nb$oficial[j], l$nombre,
        fixed = TRUE) }
    l
}
# un nombre de persona no es un lugar: coincide con una persona de
# la base (2 palabras o más, contenido en su nombre completo) o con
# modelo/hechos/mitin_lugar_excluir.csv (patrones de lo que no es un lugar)
.mitin_es_persona <- function(l, R) {
    n <- .mitin_norm(sub("\\s*\\([^)]*\\)\\s*$", "", l))
    if (!nzchar(n)) return(FALSE)
    ex <- R$lugar_excluir
    if (!is.null(ex) && nrow(ex) &&
        any(vapply(ex$patron, function(p) grepl(p, l, perl = TRUE),
            TRUE))) return(TRUE)
    pn <- R$personas_db
    if (is.null(pn) || !grepl(" ", n)) return(FALSE)
    any(startsWith(pn, paste0(n, " ")) | pn == n |
        grepl(paste0(" ", n, " "), pn, fixed = TRUE) |
        endsWith(pn, paste0(" ", n)))
}
.mitin_lugar0 <- function(titulo, descripcion, textos, R) {
    no_lugar <-
        paste0("(?i)^(Espa[ñn]a|Europa|Castilla|Arag[óo]n|Andaluc[íi]a|",
                "Galicia|Galiza|Catalu[ñn]a|Comunidad|Partido|Popular|PP|PSOE|",
                "Vox|BNG|Sumar|Presidente|Presidenta|Alberto|Feij[óo]o|",
                "Moncloa|Gobierno|Muchas|Gracias|Todos|Todas)\\b")
    for (j in order(as.integer(R$lugar$orden))) {
        donde <- R$lugar$donde[j]
        if (donde == "antena") {
            l <- character(0)
            for (q in seq_along(textos)) {
                m <- gregexpr(R$lugar$patron[j], textos[q], perl = TRUE)[[1]]
                if (m[1] < 0) next
                cs <- attr(m, "capture.start")[, "l"]
                cl <- attr(m, "capture.length")[, "l"]
                l <- c(l, substring(textos[q], cs, cs + cl - 1))
            }
            l <- l[!grepl(no_lugar, l, perl = TRUE) &
                !vapply(l, .mitin_es_persona, TRUE, R = R)]
            if (!length(l)) next
            tb <- sort(table(l), decreasing = TRUE)
            if (tb[1] >= 2) return(list(nombre = names(tb)[1],
                origen = "antena"))
            next
        }
        txt <- if (donde == "titulo") titulo else descripcion
        if (is.na(txt) || !nzchar(txt)) next
        r <- regexpr(R$lugar$patron[j], txt, perl = TRUE)
        if (r < 0) next
        cs <- attr(r, "capture.start")[1, "l"]
        l <- trimws(substr(txt, cs, cs + attr(r, "capture.length")[1, "l"] - 1))
        if (grepl(no_lugar, l, perl = TRUE) || .mitin_es_persona(l, R)) next
        return(list(nombre = l, origen = donde))
    }
    NULL
}

# palabras del habla de los oradores, con su minuto y su voz (para buscar las
# frases que se repiten entre mítines)
.mitin_tokens <- function(s, quien_de) {
    if (!nrow(s)) return(data.frame(raw = character(0), w = character(0),
        t = numeric(0), quien = character(0)))
    raw <- strsplit(gsub("\\s+", " ", trimws(gsub("\\.{2,}|…", " ", s$texto))),
        " ")
    x <- data.frame(raw = unlist(raw), t = rep(s$t_inicio, lengths(raw)),
        quien = rep(quien_de, lengths(raw)))
    x$w <- .mitin_norm(x$raw)
    x[nzchar(x$w), ]
}

# Mensajes de mitin (regla:mitin-mensaje-v1, sin
# verificar): frases de los oradores con ataque, compromiso o lema, por las
# reglas de modelo/hechos/mitin_mensajes.csv (castellano, catalán, gallego y
# euskera). Entran las frases con una marca de ataque o de compromiso, o con dos
# clases distintas; puntuación = clases distintas. Sin IA.
.mitin_mensajes <- function(tok, R, idioma) {
    M <- R$mensajes
    if (is.null(M) || !nrow(tok) || is.na(idioma)) return(list())
    # las piezas en euskera mezclan frases en castellano: reglas de `eu` y de
    # `es`
    M <- M[M$idioma %in% c(idioma, if (idioma == "eu") "es"), ]
    if (!nrow(M)) return(list())
    fin <- grepl("[.?!]$", tok$raw)
    g <- cumsum(c(TRUE, fin[-length(fin)]))
    fr <- lapply(split(seq_len(nrow(tok)), g),
        function(i) list(t = tok$t[i[1]], quien = tok$quien[i[1]],
            texto = paste(tok$raw[i], collapse = " "), nw = length(i)))
    tx <- vapply(fr, `[[`, "", "texto")
    nw <- vapply(fr, `[[`, 0L, "nw")
    ok <- nw >= 5 & !grepl("^\\.\\.\\.|^…", tx) &
        !grepl(R$txt[["frase_fuera"]] %||% "(?!)", tx, perl = TRUE) &
        !grepl(R$txt[["mensaje_fuera_otras"]] %||% "(?!)", tx, perl = TRUE) &
        !duplicated(tx)
    if (!any(ok)) return(list())
    H <- vapply(seq_len(nrow(M)),
        function(j) grepl(M$patron[j], tx, perl = TRUE), logical(length(tx)))
    if (!is.matrix(H)) H <- matrix(H, nrow = length(tx))
    cl <- unique(M$clase)
    K <- vapply(cl, function(k) rowSums(H[, M$clase == k, drop = FALSE]) > 0,
        logical(length(tx)))
    if (!is.matrix(K)) K <- matrix(K, nrow = length(tx),
        dimnames = list(NULL, cl))
    sc <- rowSums(K)
    sel <- which(ok & sc > 0 & (K[, "ataque"] | K[, "compromiso"] | sc >= 2))
    unname(lapply(sel,
        function(i) list(t = fr[[i]]$t, texto = fr[[i]]$texto,
            quien = fr[[i]]$quien, clases = unname(cl[K[i, ]]),
            score = unname(sc[i]))))
}

# análisis de un mitin (sin las frases repetidas, que se calculan entre mítines)
.mitin_analizar <- function(con, x, k, pila, R) {
    P <- R$par
    s <- DBI::dbGetQuery(con,
        paste0("SELECT t_inicio, t_fin, hablante_local h, texto, excluido ",
            "FROM transcripcion_segmento
                               WHERE transcripcion_id = ? ORDER BY n"),
        params = list(x$transcripcion_id))
    if (!nrow(s)) return(NULL)
    s$texto <- .hx_correcciones(s$texto)
    # «voz N» como en las afirmaciones (orden de primera aparición;
    # hechos_procesar_nuevas)
    orden <- unique(s$h[!is.na(s$h)][order(s$t_inicio[!is.na(s$h)])])
    s <- s[is.na(s$excluido), ]
    s$dur <- pmax(0, s$t_fin - s$t_inicio)
    hv <- sort(tapply(s$dur[!is.na(s$h)], s$h[!is.na(s$h)], sum),
        decreasing = TRUE)
    if (!length(hv) || sum(hv) < P[["minimo_habla_s"]]) return(NULL)
    or <- names(hv)[hv >= P[["orador_min_s"]]]
    # turnos
    h <- ifelse(is.na(s$h), "?", s$h)
    tu_id <- cumsum(c(TRUE, h[-1] != h[-length(h)]))
    tu <- do.call(rbind,
        lapply(split(seq_len(nrow(s)), tu_id),
            function(kk) data.frame(h = h[kk[1]], t0 = s$t_inicio[kk[1]],
                t1 = max(s$t_fin[kk]))))
    # nombres escritos (respaldo para lo oído): título, descripción y
    # mitin_personas.csv; y las personas del título
    desc <- .ent_html(x$descripcion)
    pt <- .mitin_personas_texto(x$titulo, k, R)
    pd <- .mitin_personas_texto(desc, k, R)
    escritos <- unique(c(.mitin_escritos(c(x$titulo, desc)), pt$nombre,
        pd$nombre, R$personas$nombre))
    partido <- R$partidos[vapply(strsplit(R$partidos$canales, "\\s*;\\s*"),
        function(cc) x$canal_id %in% cc, NA), ][1, ]
    sigla <- partido$sigla %||% NA_character_
    propias <- R$personas[R$personas$partido %in% sigla, ]
    # nombres de un tramo, por orden: tramos con mayúscula y formas cortas de
    # las personas del propio partido («presidente Azcón»)
    cands <- function(tramo) {
        N <- substr(.ENT_N, 2, nchar(.ENT_N) - 1)
        m <- gregexpr(N, tramo, perl = TRUE)[[1]]
        out <- if (m[1] > 0) data.frame(pos = as.integer(m),
            nom = regmatches(tramo, list(m))[[1]],
            fija = NA_character_) else NULL
        for (j in seq_len(nrow(propias))) { r <- regexpr(propias$patron[j],
            tramo, perl = TRUE)
        if (r > 0) out <- rbind(out,
            data.frame(pos = as.integer(r), nom = propias$nombre[j],
                fija = propias$nombre[j])) }
        if (is.null(out)) return(out)
        out$nom <- sub("^(?:Querid[oa]|Queridísim[oa]|Nuestr[oa]|Don|Doña)\\s+",
            "", out$nom, perl = TRUE)
        out[order(out$pos), ]
    }
    resolver <- function(cc) {
        if (is.null(cc)) return(NULL)
        for (q in rev(seq_len(nrow(cc)))) {
            hit <- if (!is.na(cc$fija[q])) { j <- match(cc$fija[q],
                R$personas$nombre)
            ent <- if (nzchar(R$personas$ente[j]))
                .ent_cotejar(R$personas$ente[j], k) else NULL
            list(nombre = if (!is.null(ent)) ent$nombre else cc$fija[q],
                ente_id = ent$ente_id,
                como = "escrito") } else .mitin_nombre(cc$nom[q], k, escritos,
                pila, R)
            if (!is.null(hit)) { hit$oido <- cc$nom[q]
                return(hit) }
        }
        NULL
    }
    # oradores: presentación antes de su primer turno largo
    ors <- lapply(or, function(v) {
        largo <- tu[tu$h == v & tu$t1 - tu$t0 >= P[["turno_largo_s"]], ]
        t_ini <- if (nrow(largo)) largo$t0[1] else min(s$t_inicio[s$h %in% v])
        ctx_i <- which(s$t_inicio >= t_ini - P[["presenta_antes_s"]] &
            s$t_inicio < t_ini + P[["presenta_despues_s"]])
        piezas <- gsub("\\.{2,}|…", " ", s$texto[ctx_i])
        ctx <- paste(piezas, collapse = " ")
        # posición en ctx donde empieza la voz (lo de antes es de quien
        # presenta)
        antes_n <- sum(nchar(piezas[s$t_inicio[ctx_i] < t_ini]) + 1)
        cand <- NULL
        for (j in order(as.integer(R$presenta$orden))) {
            lado <- R$presenta$lado[j]
            if (lado == "final") {
                # el nombre cierra lo que se dice justo antes de que hable
                # («…nuestro presidente regional Juanfran Pérez Llorca»)
                tramo <- sub("[\\s,.!¡]+$", "",
                    substr(ctx, max(1, antes_n - 120), antes_n), perl = TRUE)
                tramo <- sub("^.*[.!?]", "", tramo)
                cc <- cands(tramo)
                if (!is.null(cc)) cc <- cc[cc$pos +
                    nchar(cc$nom) >= nchar(tramo) - 1, ]
                hit <- if (!is.null(cc) && nrow(cc)) resolver(cc) else NULL
                if (!is.null(hit)) { cand <- c(hit, list(pos = antes_n))
                    break }
                next
            }
            m <- gregexpr(R$presenta$patron[j], ctx, perl = TRUE)[[1]]
            if (m[1] < 0) next
            for (r in rev(seq_along(m))) {
                # la presentación va antes de que hable (o justo al empezar)
                if (m[r] > antes_n + 5) next
                if (lado == "despues") {
                    ini <- m[r] + attr(m, "match.length")[r]
                    tramo <- sub("^([^.!?]{0,160}).*$", "\\1",
                        substr(ctx, ini, ini + 200))
                } else {
                    tramo <- substr(ctx, max(1, m[r] - 80), m[r] - 1)
                    tramo <- sub("^.*[.!?]", "", tramo)
                }
                cc <- cands(tramo)
                hit <- resolver(cc)
                if (!is.null(hit)) { cand <- c(hit, list(pos = m[r]))
                    break }
                if (is.null(cand) &&
                    !is.null(cc)) cand <- list(nombre = NA_character_,
                    oido = utils::tail(cc$nom, 1), pos = m[r])
            }
            if (!is.null(cand) && !is.na(cand$nombre)) break
        }
        list(h = v, s = unname(hv[v]), t = t_ini,
            voz = paste("voz", match(v, orden)), id = cand)
    })
    names(ors) <- or
    # protagonista: la primera persona del título (o de la descripción)
    prot <- if (!is.null(pt)) pt[1, ] else if (!is.null(pd)) pd[1, ] else NULL
    nombre_de <- function(o) if (!is.null(o$id) &&
        !is.na(o$id$nombre %||% NA)) o$id$nombre else NA_character_
    nom_or <- vapply(ors, nombre_de, "")
    vp <- NA_character_
    vp_origen <- NA_character_
    if (!is.null(prot)) {
        w <- which(nom_or == prot$nombre)
        if (length(w)) { vp <- or[w[which.max(vapply(ors[w], `[[`, 0, "s"))]]
            vp_origen <- "presentacion" }
    }
    if (is.na(vp)) {
        libres <- or[is.na(nom_or)]
        # `or` va ordenado por tiempo de habla
        if (length(libres)) { vp <- libres[1]
            vp_origen <- "mas_habla" }
    }
    oradores <- lapply(ors, function(o) {
        es_p <- identical(o$h, vp)
        nm <- if (es_p && !is.null(prot)) prot$nombre else nombre_de(o)
        ent <- if (es_p &&
            !is.null(prot)) prot$ente_id else if (!is.null(o$id))
            o$id$ente_id %||% NA_character_ else NA_character_
        list(voz = o$voz, nombre = if (is.na(nm)) NULL else nm,
            ente_id = if (is.null(ent) || is.na(ent)) NULL else ent,
            rol = if (es_p) "protagonista" else "orador", s = round(o$s),
            t = round(o$t, 1),
            origen = if (es_p) vp_origen else if (!is.na(nombre_de(o)))
                "presentacion" else NULL,
            oido = if (!is.null(o$id$oido)) o$id$oido else NULL)
    })
    oradores <- unname(oradores[order(vapply(oradores, `[[`, 0, "t"))])
    otras <- setdiff(names(hv), or)
    # habla de los oradores
    so <- s[!is.na(s$h) & s$h %in% or, ]
    txt <- so$texto
    # adversarios y partidos nombrados
    cuenta <- function(pat) { m <- gregexpr(pat, txt, perl = TRUE)
        n <- vapply(m, function(z) sum(z > 0), 0L)
        list(n = sum(n), t = so$t_inicio[n > 0]) }
    pers <- lapply(seq_len(nrow(R$personas)), function(j) {
        c <- cuenta(R$personas$patron[j])
        if (!c$n) return(NULL)
        ent <- if (nzchar(R$personas$ente[j])) .ent_cotejar(R$personas$ente[j],
            k) else NULL
        list(nombre = if (!is.null(ent)) ent$nombre else R$personas$nombre[j],
            corto = R$personas$nombre[j], ente_id = ent$ente_id,
            tipo = "persona", partido = R$personas$partido[j], n = c$n,
            t = as.list(utils::head(round(c$t), 30)))
    })
    pars <- lapply(seq_len(nrow(R$partidos)), function(j) {
        c <- cuenta(R$partidos$patron[j])
        if (!c$n) return(NULL)
        ent <- if (nzchar(R$partidos$ente[j])) DBI::dbGetQuery(con,
            "SELECT id FROM ente WHERE tipo = 'partido' AND nombre = ? LIMIT 1",
            params = list(R$partidos$ente[j]))$id else character(0)
        list(nombre = R$partidos$sigla[j],
            ente_id = if (length(ent)) ent else NULL, tipo = "partido",
            partido = R$partidos$sigla[j],
            n = c$n, t = as.list(utils::head(round(c$t), 30)))
    })
    men <- Filter(Negate(is.null), c(pers, pars))
    men <- men[order(-vapply(men, `[[`, 0, "n"))]
    afines <- c(sigla, strsplit(partido$afines %||% "", "\\s*;\\s*")[[1]])
    es_adv <- vapply(men, function(m) nzchar(m$partido) && !m$partido %in%
        afines, NA)
    # tiempo por bloque CAP: ventanas de habla
    vent <- floor(so$t_inicio / P[["tema_ventana_s"]])
    tx_v <- tapply(tolower(so$texto), vent, paste, collapse = " ")
    s_v <- tapply(so$dur, vent, sum)
    bloques <- unique(R$temas$bloque)
    marcas <- sapply(bloques, function(b) {
        pats <- R$temas$patron[R$temas$bloque == b]
        rowSums(sapply(pats,
            function(pt) vapply(gregexpr(pt, tx_v, perl = TRUE),
                function(z) sum(z > 0), 0L), simplify = "matrix") |>
            matrix(nrow = length(tx_v)))
    }, simplify = "matrix") |>
        matrix(nrow = length(tx_v), dimnames = list(names(tx_v), bloques))
    mej <- apply(marcas, 1,
        function(r) if (max(r) >= P[["tema_min_marcas"]] &&
            sum(r == max(r)) == 1) bloques[which.max(r)] else NA_character_)
    habla <- sum(s_v)
    temas <- lapply(bloques,
        function(b) list(bloque = b, s = round(sum(s_v[mej %in% b])),
            pct = round(100 * sum(s_v[mej %in% b]) / habla, 1)))
    temas <- temas[order(-vapply(temas, `[[`, 0, "s"))]
    temas <- c(Filter(function(z) z$s > 0, temas),
        list(list(bloque = "sin tema reconocido",
            s = round(sum(s_v[is.na(mej)])),
            pct = round(100 * sum(s_v[is.na(mej)]) / habla, 1))))
    # propuestas y datos (tabla afirmacion: regla:propuesta-v3 y los datos con
    # su triaje y contraste)
    af <- DBI::dbGetQuery(con,
        paste0("SELECT t_inicio, quien_literal, tipo, literal, estado FROM ",
            "afirmacion WHERE origen_id LIKE ? AND tipo IN ('propuesta', 'dato')
                                ORDER BY t_inicio"),
        params = list(paste0(x$transcripcion_id, "#%")))
    af$literal <- .hx_correcciones(af$literal)
    quien <- function(q) { o <- Filter(function(z) identical(z$voz, q),
        oradores)
    if (!length(o)) "otras voces" else o[[1]]$nombre %||% "otro orador" }
    pr <- af[af$tipo == "propuesta", ]
    propuestas <- lapply(seq_len(nrow(pr)),
        function(i) list(t = pr$t_inicio[i], literal = pr$literal[i],
            voz = pr$quien_literal[i], quien = quien(pr$quien_literal[i])))
    da <- af[af$tipo == "dato", ]
    tk <- .mitin_tokens(so, vapply(paste("voz", match(so$h, orden)), quien, ""))
    idi <- DBI::dbGetQuery(con, "SELECT idioma FROM transcripcion WHERE id = ?",
        params = list(x$transcripcion_id))$idioma[1]
    list(id = x$id, url = x$url, titulo = x$titulo, canal = x$canal,
        regla = .MITIN_REGLA, autor = "asistente:claude", verificado = FALSE,
        fecha = .hx_dia_titulo(x$titulo, substr(x$publicado_en, 1, 10)),
        publicado = x$publicado_en, duracion_s = x$duracion_s,
        habla_s = round(habla), partido = sigla,
        partido_ente = partido$ente %||% NA_character_,
        protagonista = if (is.null(prot)) NULL else list(nombre = prot$nombre,
            ente_id = if (is.na(prot$ente_id)) NULL else prot$ente_id,
            voz = if (is.na(vp)) NULL else oradores[[which(vapply(oradores,
                `[[`, "", "rol") == "protagonista")]]$voz,
            origen = vp_origen),
        lugar = .mitin_lugar(x$titulo, desc, txt, R), oradores = oradores,
        otras_voces = list(n = length(otras), s = round(sum(hv[otras]))),
        propuestas = propuestas,
        adversarios = men[es_adv], propios = men[!es_adv], temas = temas,
        datos = list(n = nrow(da), por_estado = as.list(table(da$estado))),
        idioma = idi, mensajes = .mitin_mensajes(tk, R, idi),
        .tok = tk)
}

# Frases de argumentario: pasajes que se dicen casi iguales en mítines distintos
# del mismo partido. El habla de los oradores se parte en ventanas de
# `frase_ventana` palabras (cada `frase_paso`); cada ventana es el conjunto de
# raíces (6 primeras letras) de sus palabras con contenido (4 letras o más,
# fuera las de modelo/hoy/palabras_vacias.txt). Dos ventanas de mítines
# distintos son la misma frase si su coseno llega a `frase_coseno` y comparten
# `frase_comunes` raíces o más. Fuera las ventanas que se parecen a
# `frase_letra_veces` - 1 o más del mismo mitin (letra de canción, lema
# coreado). Las ventanas unidas forman un grupo; un grupo que sale en N mítines
# es «se repite en N mítines». Con caché (notas/plan_base.md): el
# cálculo es de todos los mítines a la vez (60 s de ≈250), pero solo lee de cada
# uno `.tok`, `partido`, `id`, `url`, `fecha` y `lugar$nombre`, y solo añade
# `frases` y el atributo `grupos`. Si nada de eso (ni los parámetros ni las
# reglas) cambia respecto a la última pasada, se reponen las `frases` guardadas.
# Mismo resultado.
.mitin_argumentario <- function(ms, P, fuera_re = NULL) {
    clave <- if (.hx_cache_activa()) digest::digest(list(
        .hx_cache_version(seeds = ".mitin_argumentario"), P, fuera_re,
        lapply(ms, function(m) list(m$.tok, m$partido, m$id, m$url, m$fecha,
            m$lugar$nombre))))
    ant <- if (!is.null(clave)) .hx_cache_leer("mitin_argumentario",
        clave) else list()
    if (length(ant) && length(ant$frases) == length(ms)) {
        message("Mítines: argumentario de la caché")
        ms <- Map(function(m, f) { m$.tok <- NULL
            m$frases <- f
            m }, ms, ant$frases)
        attr(ms, "grupos") <- ant$grupos
        return(ms)
    }
    ms <- .mitin_argumentario0(ms, P, fuera_re)
    if (!is.null(clave)) .hx_cache_guardar("mitin_argumentario", clave,
        list(frases = lapply(ms, `[[`, "frases"), grupos = attr(ms, "grupos")))
    ms
}
.mitin_argumentario0 <- function(ms, P, fuera_re = NULL) {
    vac <- .mitin_norm(grep("^#",
        readLines("modelo/hoy/palabras_vacias.txt", warn = FALSE,
            encoding = "UTF-8"), value = TRUE, invert = TRUE))
    L <- P[["frase_ventana"]]
    paso <- P[["frase_paso"]]
    for (i in seq_along(ms)) {
        tk <- ms[[i]]$.tok
        st <- substr(tk$w, 1, P[["frase_raiz"]])
        ok <- nchar(tk$w) >= 4 & !tk$w %in% vac
        ini <- if (nrow(tk) >= L) seq(1, nrow(tk) - L + 1,
            by = paso) else integer(0)
        # saludos, agradecimientos y presentaciones no son argumentario
        # (frase_fuera)
        sal <- if (length(ini) && !is.null(fuera_re)) vapply(ini,
            function(a) grepl(fuera_re,
                paste(tk$raw[a:(a + L - 1)], collapse = " "), perl = TRUE),
            NA) else rep(FALSE, length(ini))
        ms[[i]]$.win <- list(ini = ini,
            bag = lapply(seq_along(ini),
                function(q) { if (sal[q]) return(character(0))
                    r <- ini[q]:(ini[q] + L - 1)
                    unique(st[r][ok[r]]) }))
        ms[[i]]$frases <- list()
    }
    grupos_por <- list()
    por <- split(seq_along(ms), vapply(ms, function(m) m$partido %||% "?", ""))
    for (g in names(por)) {
        ii <- por[[g]]
        if (length(ii) < 2) next
        V <- unique(unlist(lapply(ms[ii], function(m) unlist(m$.win$bag))))
        M <- lapply(ms[ii], function(m) { b <- m$.win$bag
            if (!length(b)) return(NULL)
            x <- Matrix::sparseMatrix(i = rep(seq_along(b), lengths(b)),
                j = match(unlist(b), V), x = 1, dims = c(length(b), length(V)))
            list(m = x, n = x / sqrt(pmax(1, Matrix::rowSums(x)))) })
        par_sim <- function(A, B,
                            umbral = P[["frase_coseno"]]) { cs <-
            as.matrix(Matrix::tcrossprod(A$n, B$n))
        sh <- as.matrix(Matrix::tcrossprod(A$m, B$m))
        which(cs >= umbral & sh >= P[["frase_comunes"]], arr.ind = TRUE) }
        # letra o lema: ventanas que se parecen a otras del mismo mitin (que no
        # se solapan)
        fuera <- lapply(seq_along(ii),
            function(a) { if (is.null(M[[a]])) return(integer(0))
                w <- par_sim(M[[a]], M[[a]], P[["frase_letra_coseno"]])
                w <- w[abs(w[, 1] - w[, 2]) * paso >= L, , drop = FALSE]
                tb <- table(w[, 1])
                as.integer(names(tb)[tb >= P[["frase_letra_veces"]] - 1]) })
        ed <- list()
        for (a in seq_along(ii)) for (b in seq_along(ii)) if (a < b &&
            !is.null(M[[a]]) && !is.null(M[[b]])) {
            w <- par_sim(M[[a]], M[[b]])
            w <- w[!w[, 1] %in% fuera[[a]] & !w[, 2] %in% fuera[[b]], ,
                drop = FALSE]
            if (nrow(w)) ed[[length(ed) + 1]] <- data.frame(a = paste(a,
                w[, 1]), b = paste(b, w[, 2]))
        }
        if (!length(ed)) next
        ed <- do.call(rbind, ed)
        nodos <- unique(c(ed$a, ed$b))
        # ventanas seguidas del mismo mitin que se repiten las dos: un solo
        # pasaje
        nm_ <- as.integer(sub(" .*", "", nodos))
        nw_ <- as.integer(sub(".* ", "", nodos))
        for (q in seq_along(nodos)) { r <- which(nm_ == nm_[q] & nw_ > nw_[q] &
            (nw_ - nw_[q]) * paso < L)
        if (length(r)) ed <- rbind(ed,
            data.frame(a = nodos[q], b = nodos[r])) }
        gr <- seq_along(nodos)
        raiz <- function(q) { while (gr[q] != q) q <- gr[q]
            q }
        for (e in seq_len(nrow(ed))) { ra <- raiz(match(ed$a[e], nodos))
            rb <- raiz(match(ed$b[e], nodos))
            if (ra != rb) gr[rb] <- ra }
        comp <- vapply(seq_along(nodos), raiz, 0)
        mm <- as.integer(sub(" .*", "", nodos))
        ww <- as.integer(sub(".* ", "", nodos))
        grupos <- list()
        for (cq in unique(comp)) {
            z <- which(comp == cq)
            occ <- lapply(split(z, mm[z]), function(zz) {
                m <- ms[[ii[mm[zz[1]]]]]
                tk <- m$.tok
                a0 <- min(m$.win$ini[ww[zz]])
                a1 <- min(nrow(tk), max(m$.win$ini[ww[zz]]) + L - 1)
                a1 <- min(a1, a0 + 2 * L - 1) # como mucho dos ventanas de texto
                list(id = m$id, url = m$url, t = tk$t[a0], fecha = m$fecha,
                    lugar = m$lugar$nombre %||% NULL, quien = tk$quien[a0],
                    texto = paste(tk$raw[a0:a1], collapse = " "),
                    palabras = a1 - a0 + 1)
            })
            occ <- unname(occ[order(vapply(occ, `[[`, "", "fecha"))])
            if (length(occ) < 2) next
            grupos[[length(grupos) + 1]] <- occ
            gid <- paste0(g, "-", length(grupos))
            for (o in occ) {
                k <- match(o$id, vapply(ms, `[[`, "", "id"))
                ms[[k]]$frases[[length(ms[[k]]$frases) + 1]] <- list(g = gid,
                    t = o$t, texto = o$texto, quien = o$quien, n = length(occ),
                    otras = lapply(Filter(function(q) q$id != o$id, occ),
                        function(q) q[c("id", "url", "t", "fecha", "lugar")]))
            }
        }
        grupos_por[[g]] <- grupos[order(-lengths(grupos))]
    }
    ms <- lapply(ms,
        function(m) { if (length(m$frases)) m$frases <-
            m$frases[order(-vapply(m$frases, `[[`, 0, "n"),
                vapply(m$frases, `[[`, 0, "t"))]
        m$.tok <- NULL
        m$.win <- NULL
        m })
    attr(ms, "grupos") <- grupos_por
    ms
}

# primeras frases de un mitin: más clases distintas, luego ataque antes que lo
# demás, luego orden de aparición
.mitin_mensajes_top <- function(ms) {
    if (!length(ms)) return(ms)
    sc <- vapply(ms, function(z) z$score + 0.5 * ("ataque" %in% z$clases) -
        0.01 * abs(lengths(strsplit(z$texto, " ")) - 22) / 10, 0)
    ms[order(-sc, vapply(ms, `[[`, 0, "t"))]
}

# coordenadas de los lugares (Wikidata P625 del municipio, del extracto local
# del volcado: sin SPARQL ni API). Caché en fuentes/WIKIDATA/lugares_p625.tsv;
# solo se recorre el extracto por los lugares nuevos. Se elige la entidad con
# esa etiqueta en castellano, de España (P17 = Q29) y con más enlaces. Lugares
# que no son municipio: modelo/hechos/mitin_lugar_alias.csv. regla:mitin-v1
.mitin_coordenadas <- function(lugares,
    cache = "fuentes/WIKIDATA/lugares_p625.tsv",
    extracto = "fuentes/WIKIDATA/extracto/entidades.jsonl.gz") {
    al <- .mitin_leer("mitin_lugar_alias.csv")
    muni <- trimws(sub("\\s*\\([^)]*\\)\\s*$", "", lugares))
    # «Plaza Virgen Blanca, Gasteiz.» -> «Gasteiz»
    muni <- trimws(sub("[.]$", "", sub("^.*,\\s*", "", muni)))
    j <- match(muni, al$lugar)
    muni[!is.na(j)] <- al$municipio[j[!is.na(j)]]
    tb <- if (file.exists(cache)) utils::read.delim(cache,
        colClasses = c("character", "character", "numeric", "numeric",
            "numeric"), encoding = "UTF-8")
    else data.frame(lugar = character(0), qid = character(0), lat = numeric(0),
        lon = numeric(0), sitelinks = numeric(0))
    faltan <- setdiff(unique(stats::na.omit(muni)), tb$lugar)
    if (length(faltan) && file.exists(extracto)) {
        zc <- gzfile(extracto, "r")
        on.exit(close(zc))
        hal <- list()
        pat <- paste0('"es": "(',
            paste(gsub("([.()])", "\\\\\\1", faltan), collapse = "|"), ')"')
        repeat {
            l <- readLines(zc, n = 50000, encoding = "UTF-8")
            if (!length(l)) break
            l <- l[grepl('"P625"', l, fixed = TRUE) &
                grepl(pat, l, perl = TRUE)]
            for (z in l) { d <- jsonlite::fromJSON(z, simplifyVector = FALSE)
                es <- d$etiquetas$es
                if (!es %in% faltan) next
                dec <- d$declaraciones
                p17 <- vapply(dec$P17 %||% list(),
                    function(v) as.character(v$v), "")
                if (!"Q29" %in% p17) next
                c625 <- unlist(dec$P625[[1]]$v)
                hal[[length(hal) + 1]] <- data.frame(lugar = es, qid = d$id,
                    lat = c625[1], lon = c625[2], sitelinks = d$sitelinks %||%
                        0) }
        }
        if (length(hal)) { h <- do.call(rbind, hal)
            h <- h[order(-h$sitelinks), ]
            h <- h[!duplicated(h$lugar), ]
            tb <- rbind(tb, h)
            utils::write.table(tb, cache, sep = "\t", row.names = FALSE,
                quote = FALSE, fileEncoding = "UTF-8") }
    }
    gz <- .mitin_gazetero()
    lapply(seq_along(muni), function(i) { m <- muni[i]
        k <- match(m, tb$lugar)
        if (is.na(m)) return(NULL)
        if (!is.na(k)) return(list(municipio = m, qid = tb$qid[k],
            lat = tb$lat[k], lon = tb$lon[k],
            fuente = paste0("Wikidata P625 (extracto local del volcado del ",
                "2026-10-26)")))
        .mitin_gaz_buscar(c(m, lugares[i]), gz) })
}

# Gazetero de municipios de España (fuentes/WIKIDATA/municipios_es.tsv,
# municipios_es() en R/municipios_es.R: extracto local de Wikidata, nombres
# es/gl/ca/eu/en normalizados sin acentos) como respaldo de la caché P625:
# «Carballo», «Sada», «Laudio», «Plaza Elíptica. Bilbao», «Frente a la estación
# de Tolosa». Prueba el texto entero, cada trozo separado por coma, punto o
# guion (de derecha a izquierda) y los sufijos de 1 a 4 palabras. regla:mitin-v1
.mitin_gazetero <- function(f = "fuentes/WIKIDATA/municipios_es.tsv") {
    if (!file.exists(f)) return(NULL)
    utils::read.delim(f,
        colClasses = c("character", "character", "character", "numeric",
            "numeric", "numeric", "character"), encoding = "UTF-8", quote = "")
}
.mitin_gaz_buscar <- function(textos, gz) {
    if (is.null(gz)) return(NULL)
    for (t in textos[!is.na(textos)]) {
        trozos <- rev(trimws(unlist(strsplit(t, "[,.;]|\\s[-–]\\s"))))
        for (z in c(trozos, t)) {
            w <- strsplit(.mitin_norm(z), " +")[[1]]
            w <- w[nzchar(w)]
            for (n in min(4, length(w)):1) { if (n < 1) break
                k <- match(paste(utils::tail(w, n), collapse = " "),
                    gz$nombre_norm)
                if (!is.na(k) && !(n == 1 && nchar(w[length(w)]) < 4))
                    return(list(municipio = gz$oficial[k], qid = gz$qid[k],
                        lat = gz$lat[k], lon = gz$lon[k],
                        fuente = paste0("Wikidata P625 (gazetero municipal ",
                            "del extracto local, 2026-11-16)"))) }
        }
    }
    NULL
}

# ---- Marca de cada acto según la provincia (regla:marca-mitin-v1; sin
# verificar) ---- Sumar y
# Podemos concurren con marcas distintas según el lugar
# (modelo/listas/marcas_2026.csv, del agente listas: no se duplica). El partido
# convocante (canal oficial) se conserva en `convocante`; `partido` pasa a ser
# la marca con la que concurre en la provincia del acto: Frente Amplio (canal de
# Sumar, en las generales de 2026), Podemos, o la coalición en la que va
# (Compromís-Front Valencià, UPC). Provincia del lugar: P131 de Wikidata
# (extracto local) hasta una provincia o comunidad uniprovincial; caché en
# fuentes/WIKIDATA/lugares_provincia.tsv.
.PROV_ALIAS <- c("la coruna" = "A Coruña", "vizcaya" = "Bizkaia",
    "guipuzcoa" = "Gipuzkoa", "gerona" = "Girona", "lerida" = "Lleida",
    "orense" = "Ourense",
    "baleares" = "Illes Balears", "islas baleares" = "Illes Balears",
    "comunidad de madrid" = "Madrid", "principado de asturias" = "Asturias",
    "region de murcia" = "Murcia", "comunidad foral de navarra" = "Navarra",
    "alacant" = "Alicante", "castello" = "Castellón", "valencia" = "Valencia",
    "comunidad autonoma de la region de murcia" = "Murcia",
    "comunidad autonoma de cantabria" = "Cantabria",
    "ciudad autonoma de ceuta" = "Ceuta",
    "ciudad autonoma de melilla" = "Melilla")
.mitin_provincias <- function(qids, validas,
    cache = "fuentes/WIKIDATA/lugares_provincia.tsv",
    extracto = "fuentes/WIKIDATA/extracto/entidades.jsonl.gz") {
    sin <- function(x) gsub("^(provincia|comunidad|province) (de |of )?", "",
        tolower(iconv(x, to = "ASCII//TRANSLIT")))
    tabla <- c(stats::setNames(validas, sin(validas)),
        .PROV_ALIAS[!names(.PROV_ALIAS) %in% sin(validas)])
    ya <- if (file.exists(cache)) utils::read.delim(cache,
        colClasses = "character",
        encoding = "UTF-8") else data.frame(qid = character(0),
        provincia = character(0))
    faltan <- setdiff(unique(stats::na.omit(qids)), ya$qid)
    if (length(faltan) && file.exists(extracto)) {
        rec <- list()
        front <- faltan
        res <- stats::setNames(rep(NA_character_, length(faltan)), faltan)
        cad <- stats::setNames(lapply(faltan, function(q) q), faltan)
        for (nivel in 1:4) {
            front <- setdiff(front, names(rec))
            if (!length(front)) break
            pat <- paste0('^\\{"id": "(', paste(front, collapse = "|"), ')"')
            zc <- gzfile(extracto, "r")
            n_ok <- 0
            repeat { l <- readLines(zc, n = 50000, encoding = "UTF-8")
                if (!length(l)) break
                for (z in l[grepl(pat, l,
                    perl = TRUE)]) { d <- jsonlite::fromJSON(z,
                    simplifyVector = FALSE)
                p <- Filter(function(v) is.null(v$q$P582),
                    d$declaraciones$P131 %||% list())
                rec[[d$id]] <- list(es = d$etiquetas$es %||% "",
                    p = vapply(p, function(v) as.character(v$v), "")) } }
            close(zc)
            nxt <- character(0)
            for (q in faltan)
                if (is.na(res[q])) { for (id in cad[[q]]) { r <- rec[[id]]
                    if (is.null(r)) next
                    h <- tabla[sin(r$es)]
                    if (!is.na(h)) { res[q] <- unname(h)
                        break } }
                if (is.na(res[q])) { cad[[q]] <- unique(unlist(lapply(cad[[q]],
                    function(id) rec[[id]]$p)))
                nxt <- c(nxt, cad[[q]]) } }
            front <- unique(nxt)
        }
        ya <- rbind(ya,
            data.frame(qid = names(res),
                provincia = ifelse(is.na(res), "", res)))
        utils::write.table(ya, cache, sep = "\t", row.names = FALSE,
            quote = FALSE, fileEncoding = "UTF-8")
    }
    p <- ya$provincia[match(qids, ya$qid)]
    p[!nzchar(p)] <- NA_character_
    p
}
# partido convocante -> marca en la provincia. Devuelve list(partido, marca,
# integrantes) o NULL si no cambia nada.
.mitin_marca <- function(conv, prov, M, canal_marca) {
    if (is.na(prov) || !nrow(M)) return(NULL)
    f <- M[M$provincia == prov, , drop = FALSE]
    if (!nrow(f)) return(NULL)
    fam <- if (conv ==
        "Podemos") "Podemos" else if (nzchar(canal_marca)) "Frente Amplio" else
        return(NULL)
    r <- f[f$familia_listas == fam, , drop = FALSE]
    if (nrow(r)) return(list(partido = fam, marca = r$marca[1],
        color = r$color[1], candidatura = r$candidatura[1]))
    ig <- grepl(if (conv ==
        "Podemos") "(^|; )Podemos" else
        "(^|; )(Sumar|Movimiento Sumar|Frente Amplio)", f$partidos_integrantes)
    r <- f[ig, , drop = FALSE]
    if (nrow(r)) return(list(partido = r$marca[1], marca = r$marca[1],
        color = r$color[1], candidatura = r$candidatura[1],
        integrantes = r$partidos_integrantes[1]))
    list(partido = fam, marca = NA_character_, color = NA_character_,
        candidatura = NA_character_, no_concurre = TRUE)
}

#' Analizar y exportar los mítines (regla:mitin-v1)
#'
#' Escribe `<dir>/campana_activa.json`: convocatorias con desde <= hoy <=
#' hasta (la votación; en las generales de 2026, `campana_botones_fin`). Lo leen la vista de HECHOS y el botón flotante
#' «Campaña»; ambos vuelven a comprobar con la fecha del navegador.
.campana_activa_exportar <- function(dir = "web/datos") {
    el <- .mitin_leer("mitin_elecciones.csv")
    hoy <- as.character(Sys.Date())
    # accesos del banner: hasta la votación, y las generales del 29-N hasta
    # campana_botones_fin (modelo/calendario.csv)
    fin <- as.character(.calendario("campana_botones_fin"))
    el$hasta <- ifelse(el$id == "generales-2026",
        pmax(as.character(el$fecha), fin), as.character(el$fecha))
    act <- el[as.character(el$desde) <= hoy & hoy <= el$hasta, ,
        drop = FALSE]
    cv <- lapply(seq_len(nrow(act)),
        function(j) list(nombre = act$nombre[j], tipo = act$tipo[j],
            desde = as.character(act$desde[j]),
            votacion = as.character(act$fecha[j]), hasta = act$hasta[j]))
    todas <- lapply(seq_len(nrow(el)),
        function(j) list(nombre = el$nombre[j], tipo = el$tipo[j],
            desde = as.character(el$desde[j]),
            votacion = as.character(el$fecha[j]), hasta = el$hasta[j]))
    jsonlite::write_json(list(generado = .ahora(), activa = length(cv) > 0,
        convocatorias = cv, todas = todas, regla = "regla:mitin-v1"),
    file.path(dir, "campana_activa.json"), auto_unbox = TRUE, null = "null",
    digits = NA)
}

# Entrevistas personales y debates de la convocatoria en curso: puntos negros
# en la línea de tiempo de la vista de
# campaña. regla:entrevista-campana-v1 (asistente:claude, sin verificar).
#  - entrevistado: la persona de la base que sigue a «entrevista a/con»,
#  «hablamos con» (al inicio del título, tras un
#    separador o como verbo: «X entrevista a Y»), o el invitado localizado en
#    pieza_tramo; no la que solo se nombra
#    («tras la entrevista a Abascal», «entrevista de Broncano a Abascal» son
#    comentarios, no la entrevista).
#  - partido: candidatura 2026 de la persona (web/datos/candidatos.json), grupo
#  parlamentario vigente o excepción en
#    modelo/hechos/campana_persona_partido.csv. Sin partido, la entrevista no se
#    muestra; los debates van en «Debates».
.campana_entrevistas <- function(con, k, desde, siglas) {
    p <- DBI::dbGetQuery(con,
        paste0(
            "SELECT p.id, p.url, p.titulo, p.publicado_en, p.tipo_pieza AS ",
            "tipo, p.canal_id, c.nombre AS canal, p.estado
        FROM pieza p JOIN canal c ON c.id = p.canal_id WHERE p.tipo_pieza IN ",
            "('entrevista','debate') AND substr(p.publicado_en,1,10) >= ?"),
        params = list(desde))
    # reserva de minería y analizados sin mostrar
    if (nrow(p)) p <- p[!.medio_decision(p$canal_id) %in%
        c("retirar", "oculto"), , drop = FALSE]
    if (!nrow(p)) return(list())
    p <- p[!duplicated(p$id), ]
    p$titulo <- .hx_texto(p$titulo)
    tr <- DBI::dbGetQuery(con,
        paste0("SELECT pieza_id, invitado, t_cita FROM pieza_tramo WHERE ",
            "invitado IS NOT NULL"))
    # partido de cada persona
    cand <- tryCatch(jsonlite::fromJSON("web/datos/candidatos.json",
        simplifyVector = FALSE)$personas, error = function(e) list())
    fam <- c(PSOE = "PSOE", PP = "PP", Vox = "Vox", ERC = "ERC", PNV = "PNV",
        "CiU y Junts" = "Junts", "PCE e IU" = "IU",
        "Coalición Canaria" = "CC", "Izquierda abertzale" = "Bildu")
    pc <- list()
    for (x in cand) if (!is.null(x$verdad_id)) for (cd in x$candidaturas)
        if (identical(cd$eleccion, "2026") &&
            (!is.null(cd$familia) ||
                grepl("BNG|Bloque Nacionalista",
                    paste(cd$sigla, cd$partido)))) {
            s <- if (grepl("BNG|Bloque Nacionalista",
                paste(cd$sigla, cd$partido))) "BNG" else if (cd$familia %in%
                c("Espacio Podemos-Sumar", "Podemos")) (if (grepl("PODEMOS",
                toupper(cd$sigla %||% ""))) "Podemos" else "Frente Amplio") else
                unname(fam[cd$familia])
            if (!is.na(s)) pc[[x$verdad_id]] <- s }
    gr <- DBI::dbGetQuery(con,
        paste0("SELECT v.ente_a AS id, b.nombre AS g FROM ente_vinculo v JOIN ",
            "ente b ON b.id = v.ente_b WHERE v.tipo = 'miembro_grupo' AND ",
            "v.hasta IS NULL"))
    gmap <- function(g) if (grepl("Popular",
        g)) "PP" else if (grepl("Socialista", g)) "PSOE" else if (grepl("VOX",
        g)) "Vox" else if (grepl("SUMAR", g,
        ignore.case = TRUE)) "Frente Amplio" else
    if (grepl("Republicano|ESQUERRA", g)) "ERC" else if (grepl("Junts",
        g)) "Junts" else if (grepl("Bildu",
        g)) "Bildu" else if (grepl("Vasco|PNV", g)) "PNV" else NA_character_
    for (j in seq_len(nrow(gr)))
        if (is.null(pc[[gr$id[j]]])) { s <- gmap(gr$g[j])
            if (!is.na(s)) pc[[gr$id[j]]] <- s }
    ex <- .mitin_leer("campana_persona_partido.csv")
    for (j in seq_len(nrow(ex))) { i <- k$ente_id[match(.ent_sin(ex$nombre[j]),
        .ent_sin(k$nombre))]
    if (!is.na(i)) pc[[i]] <- ex$partido[j] }
    # entrevistado del título
    pre <- paste0(
        "(?:^|[|:–—,\"«“-]\\s*|\\)\\s*)(?:la\\s+)?(?:entrevista(?:\\s+completa",
        "|\\s+exclusiva)?|hablamos|habla|conversamos|charlamos)\\s+(?:a|",
        "con)\\s+(?:la\\s+|el\\s+|al\\s+)?")
    nom <- function(t, ti) {
        for (rx in c(paste0("(?i)", pre, "([^|:,\"«“(\\-–—]{3,60})"),
            paste0("(?<!la )(?<!su )(?<!de )(?<!una )(?<!en )(?<!tras ",
                ")(?<!sobre )(?<!polémica )(?<!esa )(?<!esta )\\bentrevista a ",
                "(?:la |el )?([^|:,\"«“(\\-–—]{3,60})"))) {
            m <- regmatches(t, regexec(rx, t, perl = TRUE))[[1]]
            if (length(m) < 2) next
            w <- strsplit(trimws(m[2]), "\\s+")[[1]]
            for (n in min(5,
                length(w)):2) { q <- .ent_cotejar(paste(w[seq_len(n)],
                collapse = " "), k)
            if (!is.null(q)) return(q) }
        }
        if (nrow(ti)) for (iv in ti$invitado) { q <- .ent_cotejar(iv, k)
            if (!is.null(q)) return(q) }
        NULL
    }
    out <- list()
    for (i in seq_len(nrow(p))) {
        tipo <- p$tipo[i]
        ti <- tr[tr$pieza_id == p$id[i], , drop = FALSE]
        q <- if (tipo == "entrevista") nom(p$titulo[i], ti) else NULL
        if (tipo == "entrevista" && is.null(q)) next
        if (tipo == "debate" &&
            !grepl(
                paste0("candidat|elecciones|generales|29N|\\bPP\\b|PSOE|",
                        "\\bVox\\b|Sumar|Podemos|Feijóo|Sánchez|Abascal"),
                            p$titulo[i])) next
        par <- if (tipo == "debate") "Debates" else pc[[q$ente_id]] %||%
            NA_character_
        if (is.na(par)) next
        out[[length(out) + 1]] <- list(id = p$id[i], url = p$url[i],
            titulo = p$titulo[i], canal = p$canal[i],
            fecha = substr(p$publicado_en[i], 1, 10),
            tipo = tipo, partido = par, persona = q$nombre %||% NULL,
            ente_id = q$ente_id %||% NULL,
            t = if (nrow(ti) &&
                !is.na(ti$t_cita[1])) round(ti$t_cita[1]) else NULL)
    }
    out
}

# Propuestas iguales (regla:propuesta-igual-v1). Dentro de un partido, dos
# propuestas (de mítines distintos
# o del mismo) son la misma si, tras quitar muletillas y palabras vacías y pasar
# las demás a su raíz (6 primeras letras, sin tildes), comparten `prop_comunes`
# raíces o más y su parecido de Jaccard llega a `prop_jaccard`. Las parejas se
# unen en grupos (enlace simple). A cada propuesta de un grupo de 2 o más se le
# añade `g` (grupo del partido, v2: texto normalizado idéntico (3
# palabras o más) = misma; menciones de la misma pieza a menos de 30 s = una
# (`dup`). «PSOE-p1») y `rep` (TRUE en la versión que se muestra: la más
# parecida a las demás del grupo, entre las de 40 palabras o menos).
.mitin_propuestas_iguales <- function(ms, P, mule, campo = "propuestas",
    txt = "literal", pref = "p", jac = "prop_jaccard", com = "prop_comunes") {
    vac <- .mitin_norm(grep("^#",
        readLines("modelo/hoy/palabras_vacias.txt", warn = FALSE,
            encoding = "UTF-8"), value = TRUE, invert = TRUE))
    mule <- .mitin_norm(strsplit(mule, "|", fixed = TRUE)[[1]])
    raices <- function(x) { w <- strsplit(.mitin_norm(x), " +")[[1]]
        unique(substr(w[nchar(w) >= 4 & !w %in% vac & !w %in% mule], 1, 6)) }
    ref <- do.call(rbind,
        lapply(seq_along(ms), function(i) if (length(ms[[i]][[campo]]))
            data.frame(m = i, j = seq_along(ms[[i]][[campo]]),
                par = ms[[i]]$partido %||% "?",
                lit = vapply(ms[[i]][[campo]], function(z) z[[txt]], ""),
                stringsAsFactors = FALSE)))
    if (is.null(ref)) return(ms)
    ref$tt <- vapply(seq_len(nrow(ref)),
        function(q) as.numeric(ms[[ref$m[q]]][[campo]][[ref$j[q]]]$t %||% 0), 0)
    # caché (notas/plan_base.md): solo lee de cada propuesta/mensaje
    # su texto y su minuto (ref) y el partido, y solo añade `g`, `rep` y `dup`;
    # si ref, los parámetros y las reglas no cambian, se repiten las mismas
    # asignaciones guardadas. Mismo resultado.
    clave <- if (.hx_cache_activa()) digest::digest(list(
        .hx_cache_version(seeds = ".mitin_propuestas_iguales"), P, mule,
        campo, txt, pref, jac, com, ref))
    ant <- if (!is.null(clave)) .hx_cache_leer(paste0("mitin_iguales_", campo),
        clave) else list()
    if (length(ant)) {
        for (d in ant$delta) { ms[[d$m]][[campo]][[d$j]]$g <- d$g
            ms[[d$m]][[campo]][[d$j]]$rep <- d$rep
            if (d$dup) ms[[d$m]][[campo]][[d$j]]$dup <- TRUE }
        return(ms)
    }
    delta <- list()
    rz <- lapply(ref$lit, raices)
    gr <- seq_len(nrow(ref))
    # texto idéntico = misma
    plano <- vapply(ref$lit,
        function(x) { w <- strsplit(.mitin_norm(x), " +")[[1]]
            paste(w[!w %in% mule], collapse = " ") }, "", USE.NAMES = FALSE)
    raiz <- function(q) { while (gr[q] != q) q <- gr[q]
        q }
    for (g in unique(ref$par)) { i <- which(ref$par == g)
        if (length(i) < 2) next
        for (a in seq_len(length(i) - 1)) for (b in (a +
            1):length(i)) { k <- length(intersect(rz[[i[a]]], rz[[i[b]]]))
            igual <- lengths(strsplit(plano[i[a]],
                " +")) >= P[["prop_identica_palabras"]] &&
                plano[i[a]] == plano[i[b]]
            if (igual ||
                (k >= P[[com]] &&
                    k / length(union(rz[[i[a]]],
                        rz[[i[b]]])) >= P[[jac]])) { ra <- raiz(i[a])
                rb <- raiz(i[b])
                if (ra != rb) gr[rb] <- ra } } }
    comp <- vapply(seq_len(nrow(ref)), raiz, 0)
    n_g <- list()
    for (cq in unique(comp)) { z <- which(comp == cq)
        if (length(z) < 2) next
        g <- ref$par[z[1]]
        n_g[[g]] <- (n_g[[g]] %||% 0L) + 1L
        pal <- lengths(strsplit(ref$lit[z], " +"))
        sc <- vapply(seq_along(z),
            function(a) sum(vapply(seq_along(z)[-a],
                function(b) length(intersect(rz[[z[a]]],
                    rz[[z[b]]])) / length(union(rz[[z[a]]], rz[[z[b]]])), 0)),
            0) - ifelse(pal > 40, 1000, 0)
        # en la misma pieza, menciones a menos de `prop_misma_pieza_s` s son
        # una sola (la más larga; si no, la primera): las demás van marcadas
        # `dup`
        dup <- rep(FALSE, length(z))
        for (mi in unique(ref$m[z])) { w <- which(ref$m[z] == mi)
            w <- w[order(ref$tt[z][w])]
            k0 <- w[1]
            for (q in w[-1]) { if (ref$tt[z][q] -
                ref$tt[z][k0] <
                P[["prop_misma_pieza_s"]]) { if (nchar(ref$lit[z][q]) >
                nchar(ref$lit[z][k0])) { dup[k0] <- TRUE
                k0 <- q } else dup[q] <- TRUE } else k0 <- q } }
        sc[dup] <- -Inf
        rep <- z[which.max(sc)]
        for (q in z) { ms[[ref$m[q]]][[campo]][[ref$j[q]]]$g <- paste0(g, "-",
            pref, n_g[[g]])
        ms[[ref$m[q]]][[campo]][[ref$j[q]]]$rep <- (q == rep)
        if (dup[match(q, z)]) ms[[ref$m[q]]][[campo]][[ref$j[q]]]$dup <- TRUE
        delta[[length(delta) + 1L]] <- list(m = ref$m[q], j = ref$j[q],
            g = paste0(g, "-", pref, n_g[[g]]), rep = (q == rep),
            dup = dup[match(q, z)]) } }
    if (!is.null(clave)) .hx_cache_guardar(paste0("mitin_iguales_", campo),
        clave, list(delta = delta))
    ms
}

# Huella de cada mitin para la caché de .mitin_analizar(): la fila de la
# pieza, sus segmentos, sus afirmaciones (propuestas y datos) y el idioma.
# Tres consultas para todos los mítines; cada trozo, igual que la consulta
# por mitin de antes (mismas columnas, orden y nombres de fila), para que la
# huella no cambie.
.mitin_huellas <- function(con, p) {
    ids <- unique(p$transcripcion_id)
    trozos <- function(d, clave) {
        g <- split(d[setdiff(names(d), clave)], factor(d[[clave]], ids))
        # mismos atributos y en el mismo orden que dbGetQuery()
        lapply(g, function(x) {
            n <- as.integer(nrow(x))
            x <- as.list(x)
            attributes(x) <- NULL
            structure(x, names = setdiff(names(d), clave),
                class = "data.frame", row.names = c(NA_integer_, -n))
        })
    }
    sg <- trozos(DBI::dbGetQuery(con, sprintf(paste0("SELECT ",
        "transcripcion_id, t_inicio, t_fin, hablante_local h, texto, ",
        "excluido FROM transcripcion_segmento WHERE transcripcion_id IN ",
        "(%s) ORDER BY transcripcion_id, n"), .lista_sql(ids))),
        "transcripcion_id")
    af <- trozos(DBI::dbGetQuery(con, sprintf(paste0("SELECT * FROM (",
        "SELECT substr(origen_id, 1, instr(origen_id, '#') - 1) tid, ",
        "t_inicio, quien_literal, tipo, literal, estado FROM afirmacion ",
        "WHERE instr(origen_id, '#') > 0 AND tipo IN ('propuesta', ",
        "'dato')) WHERE tid IN (%s) ORDER BY tid, t_inicio"),
        .lista_sql(ids))), "tid")
    idi <- trozos(DBI::dbGetQuery(con, sprintf(paste0("SELECT id, idioma ",
        "FROM transcripcion WHERE id IN (%s)"), .lista_sql(ids))), "id")
    vapply(seq_len(nrow(p)), function(i) {
        id <- p$transcripcion_id[i]
        digest::digest(list(p[i, ], sg[[id]], af[[id]], idi[[id]]))
    }, "")
}

# Análisis de cada mitin con caché por mitin (plan_campana.md):
# `.mitin_analizar` era ≈34 s de ≈50 s del tramo y su resultado depende solo de
# la fila de la pieza, sus segmentos, sus afirmaciones (propuestas y datos), el
# idioma de la transcripción, los partidos de la tabla ente y lo común
# (claves de personas, nombres de pila, reglas R, código y modelo/ de
# `.hx_cache_version()`). La clave de cada mitin resume todo eso; si coincide
# se repone el análisis guardado (incluido `.tok`, que usa el argumentario).
# Mismo resultado; con HECHOS_COMPLETO=1 no hay caché.
.mitin_analizar_todos <- function(con, p, k, pila, R) {
    if (!.hx_cache_activa()) return(lapply(seq_len(nrow(p)),
        function(i) .mitin_analizar(con, p[i, ], k, pila, R)))
    ver <- .hx_cache_version(list(k, pila, R,
        DBI::dbGetQuery(con, "SELECT id, nombre FROM ente
            WHERE tipo = 'partido' ORDER BY id")), ".mitin_analizar_todos")
    ant <- .hx_cache_leer("mitin_analizar", ver)
    huella <- .mitin_huellas(con, p)
    ms <- vector("list", nrow(p))
    nuevo <- 0L
    for (i in seq_len(nrow(p))) {
        a <- ant[[p$id[i]]]
        if (!is.null(a) && identical(a$huella, huella[i])) {
            ms[i] <- list(a$m)
        } else {
            ms[i] <- list(.mitin_analizar(con, p[i, ], k, pila, R))
            nuevo <- nuevo + 1L
        }
    }
    message("Mítines: ", nuevo, " analizados, ", nrow(p) - nuevo,
        " de la caché")
    if (nuevo || !identical(sort(names(ant)), sort(p$id)))
        .hx_cache_guardar("mitin_analizar", ver, stats::setNames(
            lapply(seq_len(nrow(p)), function(i) list(huella = huella[i],
                m = ms[[i]])), p$id))
    ms
}

#' Escribe `<dir>/campana.json` (vista de campaña: mítines por día y partido y,
#' por partido, propuestas, temas, adversarios y frases de argumentario) y
#' `<dir>/m/<pieza>.json` (cada mitin). Sin IA; sin verificar.
#' @export
mitines_exportar <- function(con, dir = "web/datos/hechos", k = NULL) {
    R <- mitin_reglas()
    R$lugar_excluir <- tryCatch(.mitin_leer("mitin_lugar_excluir.csv"),
        error = function(e) NULL)
    R$personas_db <- .mitin_norm(DBI::dbGetQuery(con,
        "SELECT nombre FROM ente WHERE tipo = 'persona'")$nombre)
    .campana_activa_exportar(dirname(dir))
    tryCatch(resultados_exportar(dirname(dir)),
        error = function(e) message("Resultados: ", conditionMessage(e)))
    p <- DBI::dbGetQuery(con, paste0("
        SELECT p.id, p.url, p.titulo, p.descripcion, p.publicado_en, ",
        "p.duracion_s, p.canal_id, c.nombre AS canal, t.id AS transcripcion_id
        FROM pieza p JOIN canal c ON c.id = p.canal_id JOIN fuente f ON f.id ",
        "= p.fuente_id JOIN transcripcion t ON t.fuente_id = f.id
        WHERE p.tipo_pieza = 'mitin' AND t.diarizada = 1"))
    # reserva de minería
    p <- p[!duplicated(p$id) & !.medio_decision(p$canal_id) %in%
        c("retirar", "oculto"), , drop = FALSE]
    if (!nrow(p)) { message("Mítines: ninguno transcrito")
        return(invisible(0L)) }
    p$titulo <- .hx_texto(p$titulo)
    if (is.null(k)) k <- .ent_claves(con)
    pila <- .hx_nombres_pila(con)
    ms <- Filter(Negate(is.null), .mitin_analizar_todos(con, p, k, pila, R))
    # sin partido (canal de un medio, p. ej. un telediario que dice «mitin»): no
    # es un acto de partido de la vista de campaña
    ms <- Filter(function(m) !is.null(m$partido) && !is.na(m$partido), ms)
    if (!length(ms)) return(invisible(0L))
    # campaña electoral de cada mitin (modelo/hechos/mitin_elecciones.csv) y
    # coordenadas de su lugar (Wikidata P625, extracto local)
    el <- .mitin_leer("mitin_elecciones.csv")
    lug <- .mitin_coordenadas(vapply(ms, function(m) m$lugar$nombre %||%
        NA_character_, ""))
    for (i in seq_along(ms)) {
        j <- which(ms[[i]]$fecha >= el$desde & ms[[i]]$fecha <= el$fecha)[1]
        ms[[i]]$eleccion <- if (is.na(j)) NULL else as.list(el[j,
            c("id", "nombre", "tipo", "ambito", "legislatura", "fecha")])
        q <- lug[[i]]
        ms[[i]]$coord <- if (is.null(q)) NULL else q
    }
    # marca de la provincia (regla:marca-mitin-v1): solo en las generales de
    # 2026 (convocatoria de marcas_2026.csv)
    M <- if (file.exists("modelo/listas/marcas_2026.csv"))
        utils::read.csv("modelo/listas/marcas_2026.csv", encoding = "UTF-8",
            stringsAsFactors = FALSE,
            colClasses = "character") else data.frame()
    M <- if (nrow(M)) M[M$convocatoria == "2026" & M$camara == "CONGRESO" &
        (nzchar(M$familia_listas) | nzchar(M$partidos_integrantes)), ,
    drop = FALSE] else M
    provs <- tryCatch(.mitin_provincias(vapply(ms, function(m) m$coord$qid %||%
        NA_character_, ""), unique(M$provincia[M$provincia != "provincia"])),
    error = function(e) { message("Provincias: ", conditionMessage(e))
        rep(NA_character_, length(ms)) })
    # respaldo si la cadena P131 se corta
    ov <- .mitin_leer("mitin_municipio_provincia.csv")
    for (i in which(is.na(provs))) { j <- match(ms[[i]]$coord$municipio %||% "",
        ov$municipio)
    if (!is.na(j)) provs[i] <- ov$provincia[j] }
    colores <- list()
    for (i in seq_along(ms)) {
        conv <- ms[[i]]$partido
        ms[[i]]$convocante <- conv
        if (!identical(ms[[i]]$eleccion$id, "generales-2026")) next
        cm <- R$partidos$marca_generales[match(conv, R$partidos$sigla)] %||% ""
        if (is.na(cm)) cm <- ""
        mk <- .mitin_marca(conv, provs[i], M, cm)
        if (is.null(mk)) { if (nzchar(cm)) ms[[i]]$partido <- cm
            next }
        ms[[i]]$partido <- mk$partido
        ms[[i]]$provincia <- provs[i]
        ms[[i]]$marca <- if (is.na(mk$marca)) NULL else list(nombre = mk$marca,
            candidatura = mk$candidatura, integrantes = mk$integrantes %||%
                NULL)
        if (isTRUE(mk$no_concurre)) ms[[i]]$marca_nota <-
            paste0("sin candidatura propia ni en coalición al Congreso en ",
                "esta provincia según las listas")
        if (nzchar(mk$color %||% "") &&
            !is.na(mk$color)) colores[[mk$partido]] <- mk$color
    }
    # un partido que cambia de marca en 2026: su color de la tabla (Frente
    # Amplio, Podemos); sin color en la tabla, el de la vista
    for (g in c("Frente Amplio", "Podemos")) if (is.null(colores[[g]]) &&
        nrow(M)) { cc <- M$color[M$familia_listas == g & nzchar(M$color)]
        if (length(cc)) colores[[g]] <- cc[1] }
    ms <- .mitin_argumentario(ms, R$par, R$txt[["frase_fuera"]])
    grupos <- attr(ms, "grupos")
    # tapado de teléfonos y nombres de oyentes (decisión jurídica 7): todo
    # texto transcrito que se publica pasa por .hx_tapar()
    .tap_n <- 0L
    oy <- .hx_oyentes()
    .tap <- function(x) {
        if (is.list(x)) { nm <- names(x)
            for (i in seq_along(x)) { if (!is.null(nm) && nm[i] %in%
                c("literal", "texto", "nucleo") && is.character(x[[i]]) &&
                length(x[[i]]) == 1L && !is.na(x[[i]])) {
                y <- .hx_tapar(x[[i]], .hx_oyente_contexto(x[[i]], oy), oy)
                if (!identical(y, x[[i]])) .tap_n <<- .tap_n + 1L
                x[[i]] <- y }
            else if (is.list(x[[i]])) x[[i]] <- .tap(x[[i]]) }
        }
        x
    }
    att <- attributes(ms)[c("grupos")]
    ms <- lapply(ms, .tap)
    grupos <- .tap(grupos)
    ms <- .mitin_propuestas_iguales(ms, R$par, R$txt[["prop_muletillas"]])
    ms <- .mitin_propuestas_iguales(ms, R$par, R$txt[["prop_muletillas"]],
        "mensajes", "texto", "m", "msj_jaccard", "msj_comunes")
    message("Mítines: textos con teléfono u oyente tapados: ", .tap_n)
    # vista de campaña, por partido
    sig <- vapply(ms, function(m) m$partido %||% "?", "")
    partidos <- lapply(unique(sig), function(g) {
        mm <- ms[sig == g]
        pr <- unlist(lapply(mm,
            function(m) lapply(m$propuestas,
                function(z) c(z,
                    list(id = m$id, url = m$url, fecha = m$fecha,
                        lugar = m$lugar$nombre %||% NULL)))), recursive = FALSE)
        pr <- pr[order(vapply(pr, `[[`, "", "fecha"), decreasing = TRUE)]
        te <- unlist(lapply(mm, `[[`, "temas"), recursive = FALSE)
        tb <- tapply(vapply(te, `[[`, 0, "s"), vapply(te, `[[`, "", "bloque"),
            sum)
        hab <- sum(vapply(mm, `[[`, 0, "habla_s"))
        temas <- lapply(names(sort(tb, decreasing = TRUE)),
            function(b) list(bloque = b, s = unname(tb[b]),
                pct = round(100 * tb[[b]] / hab, 1)))
        ad <- unlist(lapply(mm,
            function(m) lapply(m$adversarios,
                function(a) c(a[c("nombre", "ente_id", "tipo", "partido", "n")],
                    list(id = m$id)))), recursive = FALSE)
        adv <- if (length(ad)) {
            nm <- vapply(ad, `[[`, "", "nombre")
            lapply(unique(nm), function(z) { a <- ad[nm == z]
                list(nombre = z, ente_id = a[[1]]$ente_id, tipo = a[[1]]$tipo,
                    partido = a[[1]]$partido,
                    n = sum(vapply(a, `[[`, 0, "n")),
                    mitines = length(unique(vapply(a, `[[`, "", "id")))) })
        } else list()
        adv <- adv[order(-vapply(adv, `[[`, 0, "n"))]
        # frases de argumentario: un grupo por pasaje; se muestra la versión más
        # reciente, con todos los mítines donde sale
        fr <- lapply(grupos[[g]] %||% list(),
            function(occ) { f <- occ[[length(occ)]]
                list(texto = f$texto, quien = f$quien, id = f$id, url = f$url,
                    t = f$t, fecha = f$fecha, lugar = f$lugar, n = length(occ),
                    ocurrencias = lapply(occ,
                        function(o) o[c("id", "url", "t", "fecha", "lugar",
                            "quien")])) })
        men <- unlist(lapply(mm,
            function(m) lapply(utils::head(.mitin_mensajes_top(m$mensajes), 3),
                function(z) c(z[c("t", "texto", "quien", "clases", "score")],
                    list(id = m$id, url = m$url, fecha = m$fecha,
                        lugar = m$lugar$nombre %||% NULL)))), recursive = FALSE)
        list(sigla = g, mitines = length(mm), habla_s = hab, propuestas = pr,
            temas = temas, adversarios = adv, frases = fr, mensajes = men,
            n_mensajes = sum(vapply(mm, function(m) length(m$mensajes), 0L)),
            datos = sum(vapply(mm, function(m) m$datos$n, 0)))
    })
    partidos <- partidos[order(-vapply(partidos, `[[`, 0, "mitines"))]
    # entrevistas y debates de la convocatoria en curso (o la última): puntos
    # negros
    hoy_c <- as.character(Sys.Date())
    cur <- el[as.character(el$desde) <= hoy_c & hoy_c <= as.character(el$fecha),
        , drop = FALSE]
    desde_e <- if (nrow(cur)) min(as.character(cur$desde)) else
        as.character(el$desde[which.max(el$fecha)])
    ent <- tryCatch(.campana_entrevistas(con, k, desde_e, unique(sig)),
        error = function(e) { message("Entrevistas de campaña: ",
            conditionMessage(e))
        list() })
    dir.create(file.path(dir, "m"), recursive = TRUE, showWarnings = FALSE)
    for (m in ms) { jsonlite::write_json(m,
        file.path(dir, "m", paste0(m$id, ".json")), auto_unbox = TRUE,
        null = "null", na = "null", digits = NA) }
    # puente a VERDAD (propuesta): lo prometido en campaña por cada persona
    # identificada, con su minuto
    pp <- unlist(lapply(ms,
        function(m) { or <- Filter(function(o) !is.null(o$ente_id), m$oradores)
            lapply(Filter(function(z) any(vapply(or,
                function(o) identical(o$voz, z$voz), NA)), m$propuestas),
            function(z) {
                o <- Filter(function(o) identical(o$voz, z$voz), or)[[1]]
                list(ente_id = o$ente_id, nombre = o$nombre, fecha = m$fecha,
                    pieza = m$id, url = m$url, t = z$t, literal = z$literal,
                    lugar = m$lugar$nombre %||% NULL, partido = m$partido,
                    regla = c(.MITIN_REGLA, "regla:propuesta-v3"),
                    verificado = FALSE) }) }), recursive = FALSE)
    por_persona <- if (length(pp)) split(pp,
        vapply(pp, `[[`, "", "ente_id")) else list()
    jsonlite::write_json(list(generado = .ahora(), regla = .MITIN_REGLA,
        autor = "asistente:claude", verificado = FALSE,
        mitines = lapply(ms,
            function(m) c(m[c("id", "url", "titulo", "canal", "fecha",
                "publicado", "partido", "convocante", "duracion_s", "habla_s")],
            list(marca = m$marca %||% NULL, provincia = m$provincia %||%
                NULL,
            marca_nota = m$marca_nota %||% NULL,
            protagonista = m$protagonista$nombre %||% NULL,
            lugar = m$lugar$nombre %||% NULL, propuestas = length(m$propuestas),
            datos = m$datos$n, frases = length(m$frases),
            n_mensajes = length(m$mensajes),
            tema = if (length(m$temas) &&
                m$temas[[1]]$bloque !=
                    "sin tema reconocido") m$temas[[1]]$bloque else NULL,
            oradores = lapply(m$oradores,
                function(o) o[intersect(c("nombre", "rol"), names(o))]),
            eleccion = m$eleccion$id %||% NULL, coord = m$coord,
            # detalle para que la página agregue lo que se filtre (elección,
            # legislatura, partido)
            d = list(propuestas = lapply(m$propuestas,
                function(z) z[intersect(c("t", "literal", "quien", "g",
                    "rep", "dup"), names(z))]),
            temas = m$temas,
            mensajes = lapply(
                utils::head(.mitin_mensajes_top(m$mensajes), 12),
                function(z) z[intersect(c("t", "texto", "quien", "clases",
                    "score", "g", "rep", "dup"), names(z))]),
            citadas = lapply(Filter(function(a) a$tipo == "persona",
                c(m$adversarios, m$propios)), function(a)
                c(a[intersect(c("nombre", "ente_id", "partido", "n"),
                    names(a))], list(propio = !a$partido %in% "" &&
                    identical(a$partido, m$convocante)))),
            partidos = lapply(Filter(function(a) a$tipo == "partido",
                m$adversarios), function(a) a[c("nombre", "n")]),
            frases = lapply(m$frases,
                function(f) c(f[c("g", "t", "texto", "quien", "n")],
                    list(otras = lapply(f$otras, `[[`, "id")))))))),
        elecciones = lapply(seq_len(nrow(el)),
            function(j) c(as.list(el[j,
                c("id", "nombre", "tipo", "ambito", "legislatura", "fecha",
                    "desde")]),
            list(mitines = sum(vapply(ms,
                function(m) identical(m$eleccion$id, el$id[j]), NA))))),
        partidos = partidos, por_persona = por_persona, entrevistas = ent,
        colores = colores),
    file.path(dir, "campana.json"), auto_unbox = TRUE, null = "null",
    na = "null", digits = NA)
    message(sprintf("Mítines: %d analizados · %d partidos", length(ms),
        length(partidos)))
    invisible(ms)
}
