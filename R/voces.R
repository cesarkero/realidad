# Quién habla en cada transcripción: regla:voz-v1 (sin verificar). Reglas
# fijas sobre el texto (saludos,
# presentaciones, títulos) y sobre pieza_tramo; las reglas, su confianza y si
# se publican están en modelo/hechos/voz_reglas.csv. Escribe voz_persona y
# nunca toca filas con verificado_por. La cola lo llama al final de cada
# tanda (procesos/30_analizar/posproceso.R → procesos/30_analizar/voces.R).

# ---------- texto

# (*UCP): \w, \b y \s con letras acentuadas, como `re` de Python
.vz_rx <- function(p) paste0("(*UCP)", p)

.vz_sin <- function(s) {
    s <- stringi::stri_trans_nfd(s)
    s <- gsub("\\p{Mn}", "", s, perl = TRUE)
    s <- stringi::stri_trans_tolower(s)
    trimws(gsub("(*UCP)\\s+", " ", s, perl = TRUE))
}

.vz_pal <- function(s) {
    w <- strsplit(s, "(*UCP)\\s+", perl = TRUE)[[1]]
    w[nzchar(w)]
}

.vz_strip <- function(s) trimws(s, whitespace = "[\\h\\v]")

# re.split(r'(?<=[.?!])\s+', x) de Python: conserva el trozo vacío final
.vz_frases <- function(x) {
    m <- gregexpr("(*UCP)(?<=[.?!])\\s+", x, perl = TRUE)[[1]]
    if (m[1] == -1) return(x)
    ini <- c(1, m + attr(m, "match.length"))
    fin <- c(m - 1, nchar(x))
    substring(x, ini, fin)
}

# coincidencias: inicio y fin en caracteres (1..n), texto entero y grupo 1
.vz_todas <- function(p, x) {
    r <- gregexpr(p, x, perl = TRUE)[[1]]
    if (r[1] == -1) return(list())
    ml <- attr(r, "match.length")
    cs <- attr(r, "capture.start")
    cl <- attr(r, "capture.length")
    lapply(seq_along(r), function(k) list(
        s = r[k], e = r[k] + ml[k] - 1,
        g0 = substr(x, r[k], r[k] + ml[k] - 1),
        g1 = if (!is.null(cs)) substr(x, cs[k, 1], cs[k, 1] + cl[k, 1] - 1)
    ))
}
.vz_m <- function(p, x) {
    m <- .vz_todas(p, x)
    if (length(m)) m[[1]] else NULL
}
.vz_cuenta <- function(p, x) {
    r <- gregexpr(p, x, perl = TRUE)[[1]]
    if (r[1] == -1) 0L else length(r)
}

.vz_esc <- function(x) gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x)

# repr() de un número de Python (para los ids, que se calculan como en
# voces.py): None, 12.0, 0.30000000000000004…
.vz_py <- function(x) {
    if (is.null(x) || is.na(x)) return("None")
    for (d in 1:17) {
        s <- formatC(x, digits = d, format = "g")
        if (as.numeric(s) == x) break
    }
    if (grepl("e", s)) {
        s <- format(x, scientific = FALSE, digits = d)
    }
    s <- trimws(s)
    if (!grepl("[.]", s)) s <- paste0(s, ".0")
    s
}

.vz_fmt <- function(x) if (is.null(x) || is.na(x)) "None" else x

# ---------- patrones (los de voces.py, sin cambios)

.vz_M <- "[A-ZÁÉÍÓÚÑ][a-záéíóúñü]+"
.vz_NOM <- paste0(
    "(?:(?i:don|doña)\\s+)?(?:(?i:señor|señora|ministro|ministra|presidente|",
    "presidenta)\\s+)?(", .vz_M, "(?:\\s+(?:(?:de|del|la|los|las|i)\\s+)*",
    .vz_M, "){0,3})"
)
.vz_SAL <- paste0("(?i:buen(?:os|as)\\s+(?:d[ií]as|tardes|noches)|hola|",
                  "buenas)")
.vz_CIERRE <- paste0(
    "(?=\\s*[,.!?;:¿]|\\s*$|\\s+(?i:gracias|y\\s|buenas|muy|un\\s+abrazo|",
    "encantad|qu[ée]\\s+tal|c[oó]mo))"
)
.vz_P <- function() {
    M <- .vz_M
    NOM <- .vz_NOM
    SAL <- .vz_SAL
    list(
        SALUDO = .vz_rx(paste0(SAL, "[,.!¡]*\\s+(?:y\\s+gracias,?\\s+)?",
                               NOM, .vz_CIERRE)),
        INICIO = .vz_rx(paste0(
            "^[¿¡\\W]*", NOM, "(?:[,.:]\\s*(?:", SAL,
            "|(?i:bienvenid[oa]|gracias\\s+por|adelante|cu[ée]ntanos|",
            "muy\\s+buen|un\\s+placer|encantad|nos\\s+(?:cuenta|explica)|",
            "qu[ée]\\s+tal))|[,:]\\s*¿(?!(?i:no|eh|verdad|cierto|vale|sabes|",
            "ves|entiendes)\\s*\\?))"
        )),
        CON = .vz_rx(paste0(
            "(?i:con\\s+nosotros|nos\\s+acompa[ñn]a|tenemos\\s+hoy\\s+",
            "(?:con\\s+nosotros\\s+)?a|tenemos\\s+con\\s+nosotros\\s+a|",
            "entrevistamos\\s+a|conversamos\\s+con|hablamos\\s+(?:ahora\\s+)?",
            "con|con\\s+nosotros\\s+est[áa]|nos\\s+acompa[ñn]an?\\s+hoy|",
            "damos\\s+la\\s+bienvenida\\s+a)[,:]?\\s+", NOM
        )),
        GRACIAS = .vz_rx(paste0(
            "^[¿¡\\W]*(?i:(?:muchas\\s+)?gracias[,.]?\\s+(?:a\\s+ti,?\\s+)?)",
            NOM, .vz_CIERRE
        )),
        SOY = .vz_rx(paste0("(?i:\\bsoy|me\\s+llamo|mi\\s+nombre\\s+es)\\s+",
                            NOM)),
        CARGO = .vz_rx(paste0(
            "^(?:(?i:y|con|ahora|a|escuchamos|escucha|habla|le|su)\\s+){0,2}",
            NOM, "(?:\\s+es|\\s+era)\\s+(?i:(?:el|la|los|las)?\\s*(?:portavoz|",
            "ministr[oa]|presidente|presidenta|secretari[oa]|",
            "vicepresident[ae]|diputad[oa]|senador[a]?|alcalde|alcaldesa|",
            "consejer[oa]|l[ií]der|candidat[oa]|director[a]?|",
            "catedr[aá]tic[oa]|periodista|abogad[oa]|fiscal|juez|jueza|",
            "delegad[oa]|exministr[oa]|expresident[ae]|coordinador[a]?|",
            "jef[ae]|responsable|profesor[a]?|doctor[a]?|m[eé]dic[oa]|",
            "experto|experta|investigador[a]?|ingenier[oa]|economista|",
            "analista|autor[a]?|escritor[a]?|representante|miembro|",
            "subdelegad[oa]|gerente|comisari[oa]|inspector[a]?|general|",
            "capit[aá]n|oficial|portavoces|t[eé]cnic[oa]|",
            "secretari[oa]\\s+general)\\b)"
        )),
        TERCERA = .vz_rx(paste0(
            "^\\W*(?i:(?:(?:y|pero|además|también|que|ahora|hoy)\\s+){0,3}",
            "(?:(?:ha|han|había|habría)\\s+\\w+|es\\s+(?:el|la|un|una|quien|",
            "uno)\\b|era\\s|según|asegura|aseguró|dice|dijo|advierte|",
            "advirtió|explica|explicó|señala|señaló|afirma|afirmó|defiende|",
            "defendió|recuerda|insiste|pide|pidió|cree|considera|lamenta|",
            "en una entrevista|en declaraciones))"
        )),
        SALr = .vz_rx(SAL),
        SALi = .vz_rx(paste0("(?i)", SAL)),
        FUNDIDO = .vz_rx(paste0(
            "(?i)\\b(muy bien|estoy bien|bien,? gracias|aqu[ií] estoy|",
            "de t[uú],? de t[uú]|igualmente|encantad[oa]|un placer|",
            "lo mismo)\\b"
        )),
        NO = .vz_rx("(?i)\\bno\\s+$"),
        LISTA = .vz_rx(paste0("^\\s*(?:,|\\sy\\s|\\se\\s)\\s*", M)),
        NOM2 = paste0(M, "(?:\\s+(?:de\\s+la\\s+|de\\s+)?", M, ")?"),
        TITULO = .vz_rx(paste0(
            "(?:entrevista\\s+a|entrevista\\s+con|con|a)\\s+", NOM,
            "\\s*(?:[:,|\"«”-]|$)"
        )),
        TRAT = .vz_rx(paste0(
            "(?i)^(?:se[ñn]or[a]?|sr\\.?|sra\\.?|don|do[ñn]a|ministr[oa]|",
            "presidente|presidenta|doctor|doctora)\\s+"
        ))
    )
}

.vz_PART <- c("de", "del", "la", "los", "las", "i", "y")
.vz_COLA <- unique(c(strsplit(paste(
    "cuando yo y e o u a al en mi tu su nos os te se me lo le les ese esta",
    "este esto eso aquel también además luego antes después estoy estamos",
    "hola buenos buenas vamos voy vas va eres es somos era será ha han he",
    "hemos hay había tengo tiene tenemos aunque donde mientras según durante",
    "hasta desde entre ante tras bajo contra"), " ")[[1]],
    strsplit(paste(
    "que qué como cómo pero bueno muy pues ya es hoy gracias buenos buenas",
    "hola y e o si sí no un una el la lo los las de del por para con sin ha",
    "han ahora entonces aquí ahí claro vamos esto eso mira oye perdona",
    "perdón asegura dice"), " ")[[1]]))
.vz_CORTA <- strsplit(paste(
    "soy especialista director directora presidente presidenta periodista",
    "experto experta portavoz profesor profesora doctor doctora gracias hola",
    "buenos buenas ministro ministra secretario secretaria responsable jefe",
    "jefa"), " ")[[1]]
.vz_PESO <- c(alta = 3, media = 2, baja = 1)

.vz_fon <- function(w) {
    w <- .vz_sin(w)
    w <- gsub("qu|k", "k", w, perl = TRUE)
    w <- gsub("c(?=[ei])", "s", w, perl = TRUE)
    w <- gsub("c", "k", w, fixed = TRUE)
    for (r in list(c("ll", "i"), c("y", "i"), c("v", "b"), c("z", "s"),
                   c("h", ""), c("w", "u"))) {
        w <- gsub(r[1], r[2], w, fixed = TRUE)
    }
    w
}

.vz_cadena <- function(canal) {
    p <- strsplit(canal, "_", fixed = TRUE)[[1]]
    if (startsWith(canal, "pod_")) paste(p[1], p[2], sep = "_") else p[1]
}

# ---------- estado: nombres conocidos, presentadores y reglas

.vz_estado <- function(con, raiz) {
    E <- new.env()
    pe <- DBI::dbGetQuery(
        con, "select id, nombre from ente where tipo = 'persona'"
    )
    al <- DBI::dbGetQuery(con, paste(
        "select a.ente_id as id, a.alias as nombre from ente_alias a",
        "join ente e on e.id=a.ente_id where e.tipo='persona'"
    ))
    x <- rbind(pe, al)
    x$k <- .vz_sin(x$nombre)
    per <- lapply(split(x$id, factor(x$k, unique(x$k))), unique)
    E$personas <- list2env(per, hash = TRUE)
    # (pila, apellido) -> entes
    claves <- names(per)
    tt <- lapply(strsplit(claves, " ", fixed = TRUE),
                 function(w) w[!w %in% .vz_PART])
    ix <- do.call(rbind, lapply(seq_along(tt), function(i) {
        t <- tt[[i]]
        if (length(t) < 2) return(NULL)
        b <- t[2:min(3, length(t))]
        data.frame(k = rep(paste(t[1], b, sep = "\r"), each = length(per[[i]])),
                   id = rep(per[[i]], times = length(b)))
    }))
    E$IDX <- list2env(lapply(split(ix$id, ix$k), unique), hash = TRUE)
    # nombres de pila: uno por nombre conocido de 2 palabras o más, más uno
    # por fila de presentadores y colaboradores
    pila <- vapply(strsplit(.vz_sin(claves[lengths(strsplit(
        claves, "(*UCP)\\s+", perl = TRUE)) >= 2]), " ", fixed = TRUE),
        function(w) w[1], "")
    E$PRES <- new.env(hash = TRUE)
    for (f in c("presentadores", "colaboradores")) {
        r <- utils::read.csv(file.path(raiz, "modelo", "hechos",
                                       paste0(f, ".csv")),
                             colClasses = "character", encoding = "UTF-8")
        for (i in seq_len(nrow(r))) {
            cn <- r$canal_id[i]
            E$PRES[[cn]] <- unique(c(E$PRES[[cn]], r$nombre[i]))
        }
        pila <- c(pila, vapply(strsplit(.vz_sin(r$nombre), " ", fixed = TRUE),
                               function(w) if (length(w)) w[1] else "", ""))
    }
    np <- table(pila)
    E$np <- list2env(as.list(stats::setNames(as.integer(np), names(np))),
                     hash = TRUE)
    # presentadores de una cadena valen para sus otros canales
    E$CAD <- new.env(hash = TRUE)
    for (cn in ls(E$PRES, sorted = FALSE)) {
        cd <- .vz_cadena(cn)
        E$CAD[[cd]] <- unique(c(E$CAD[[cd]], E$PRES[[cn]]))
    }
    E$REGLAS <- utils::read.csv(file.path(raiz, "modelo", "hechos",
                                          "voz_reglas.csv"),
                                colClasses = "character", encoding = "UTF-8")
    E$P <- .vz_P()
    E$titulo <- ""
    E
}

.vz_npila <- function(E, w) {
    v <- E$np[[w]]
    if (is.null(v)) 0L else v
}

# ---------- de un nombre a una persona

.vz_buscar_ficha <- function(E, n) {
    t <- strsplit(n, " ", fixed = TRUE)[[1]]
    t <- t[nzchar(t) & !t %in% .vz_PART]
    if (length(t) < 2) return(character())
    e <- E$personas[[n]]
    if (length(e)) return(e)
    g <- function(a, b) {
        v <- E$IDX[[paste(a, b, sep = "\r")]]
        if (is.null(v)) character() else v
    }
    if (length(t) == 2) {
        cc <- g(t[1], t[2])
        pat <- .vz_rx(paste0("\\b", .vz_esc(paste(t, collapse = " ")), "\\b"))
        return(if (length(cc) == 1 && grepl(pat, E$titulo, perl = TRUE)) cc
               else character())
    }
    intersect(g(t[1], t[2]), g(t[1], t[3]))
}

.vz_resolver <- function(E, nombre, canal) {
    t <- .vz_pal(nombre)
    if (length(t) > 1) {
        for (k in 2:length(t)) {
            if (.vz_sin(t[k]) %in% .vz_CORTA) {
                t <- t[seq_len(k - 1)]
                break
            }
        }
    }
    while (length(t) && .vz_sin(t[length(t)]) %in% .vz_COLA) {
        t <- t[-length(t)]
    }
    if (!length(t) || .vz_sin(t[1]) %in% .vz_COLA) return(NULL)
    .vz_resolver1(E, paste(t, collapse = " "), canal)
}

# -> list(nombre canónico, ente_id o NULL, calidad) o NULL
.vz_resolver1 <- function(E, nombre, canal) {
    n <- .vz_sin(sub(E$P$TRAT, "", .vz_strip(nombre), perl = TRUE))
    t <- strsplit(n, " ", fixed = TRUE)[[1]]
    t <- t[nzchar(t)]
    if (!length(t) || length(t) > 5) return(NULL)
    comun <- all(vapply(t, function(w) .vz_npila(E, w) >= 20 ||
                            w %in% .vz_PART, NA))
    if (length(t) > 1 && comun) return(NULL)
    # presentadores y colaboradores del canal o de la cadena: nunca se enlazan
    # con una ficha homónima
    pres <- E$PRES[[canal]]
    cand <- unique(c(pres, E$CAD[[.vz_cadena(canal)]]))
    for (p in cand) {
        if (.vz_sin(p) == n) return(list(p, NULL, "habitual"))
    }
    if (length(t) == 1) {
        hit <- Filter(function(p) {
            .vz_fon(strsplit(.vz_sin(p), " ", fixed = TRUE)[[1]][1]) ==
                .vz_fon(n)
        }, pres)
        if (length(hit) == 1) return(list(hit[[1]], NULL, "habitual_pila"))
        return(NULL)
    }
    e <- .vz_buscar_ficha(E, n)
    if (length(e) == 1) return(list(.vz_strip(nombre), e, "ficha"))
    if (length(e) > 1) return(list(.vz_strip(nombre), NULL, "homonimo"))
    # persona sin ficha: nombre de pila conocido y 2-4 palabras; sin apellidos
    # en minúscula inicial
    w <- .vz_pal(nombre)
    w <- w[grepl("^\\p{L}", w, perl = TRUE) & !tolower(w) %in% .vz_PART]
    iniciales <- paste(substr(w, 1, 1), collapse = "")
    if (.vz_npila(E, t[1]) >= 3 && length(t) >= 2 &&
            !grepl("[a-z]", iniciales)) {
        return(list(.vz_strip(nombre), NULL, "sin_ficha"))
    }
    NULL
}

# ---------- de la transcripción a los votos

.vz_segmentos <- function(con, tid) {
    s <- DBI::dbGetQuery(con, paste(
        "select n, t_inicio, t_fin, texto, hablante_local, prob_media",
        "from transcripcion_segmento where transcripcion_id = ? and",
        "excluido is null order by n"
    ), params = list(tid))
    s[!((!is.na(s$prob_media) & s$prob_media < 0.3) |
            (s$t_fin - s$t_inicio) < 0.2), ]
}

# une segmentos seguidos de la misma voz
.vz_turnos <- function(seg) {
    T <- list()
    for (i in seq_len(nrow(seg))) {
        h <- seg$hablante_local[i]
        k <- length(T)
        if (k && identical(T[[k]]$h, h) &&
                seg$t_inicio[i] - T[[k]]$t1 < 3) {
            T[[k]]$t1 <- seg$t_fin[i]
            T[[k]]$texto <- paste(T[[k]]$texto, .vz_strip(seg$texto[i]))
        } else {
            T[[k + 1]] <- list(h = h, t0 = seg$t_inicio[i], t1 = seg$t_fin[i],
                               texto = .vz_strip(seg$texto[i]),
                               n0 = seg$n[i])
        }
    }
    T
}

.vz_n_completos <- function(E, tx) {
    p <- .vz_rx(paste0("(?<![\\w])(", .vz_M,
                       "\\s+(?:(?:de\\s+la|de|del)\\s+)?", .vz_M, ")(?![\\w])"))
    m <- .vz_todas(p, substr(tx, 1, 250))
    length(unique(.vz_sin(vapply(m, function(z) z$g1, ""))))
}

.vz_n_saludados <- function(E, tx) {
    NOM2 <- E$P$NOM2
    a <- .vz_todas(.vz_rx(paste0(
        "(?i:hola|bienvenid[oa]s?|buen(?:os|as)\\s+(?:d[ií]as|tardes|",
        "noches))[,.!]*\\s+(", NOM2, ")"
    )), tx)
    b <- .vz_todas(.vz_rx(paste0(
        "(?:^|[.?!]\\s+)(?:Y\\s+también\\s+)?(", NOM2,
        ")[,.]\\s*(?i:hola|bienvenid|buen)"
    )), tx)
    x <- vapply(c(a, b), function(z) z$g1, "")
    length(unique(vapply(strsplit(.vz_sin(x), " ", fixed = TRUE),
                         function(w) w[1], "")))
}

.vz_ev <- function(t, cab, m = NULL) {
    sprintf("[%.0fs %s] %s%s", t$t0, t$h, substr(cab, 1, 200),
            if (is.null(m)) "" else sprintf("  ⟨%s⟩", m$g0))
}

.vz_inferir <- function(E, con, tid, canal, tipo, titulo, tramos) {
    P <- E$P
    seg <- .vz_segmentos(con, tid)
    T <- .vz_turnos(seg)
    V <- list()
    voto <- function(h, nombre, regla, conf, t, ev) {
        V[[length(V) + 1]] <<- list(h = h, nombre = nombre, regla = regla,
                                    conf = conf, t = t, ev = ev)
    }
    hh <- function(j) T[[j]]$h
    vale <- function(h) !is.null(h) && !is.na(h) && nzchar(h)
    siguiente <- function(i, maxs = 25) {
        h <- T[[i]]$h
        if (i + 1 > min(i + 3, length(T))) return(NULL)
        for (j in (i + 1):min(i + 3, length(T))) {
            if (vale(hh(j)) && !identical(hh(j), h) &&
                    T[[j]]$t0 - T[[i]]$t1 < maxs) return(j)
        }
        NULL
    }
    cabeza <- function(x) {
        substr(paste(utils::head(.vz_frases(x), 3), collapse = " "), 1, 300)
    }
    for (i in seq_along(T)) {
        t <- T[[i]]
        tx <- t$texto
        h <- t$h
        if (!vale(h)) next
        # los patrones miran las 3 primeras frases (saludos) o el turno entero
        cab <- cabeza(tx)
        prev <- if (i > 1) T[[i - 1]] else NULL
        lista <- .vz_n_saludados(E, substr(tx, 1, 500)) >= 2 ||
            .vz_n_completos(E, tx) >= 3
        corto <- (t$t1 - t$t0) <= 15
        tx300 <- substr(tx, 1, 300)
        fundido <- .vz_cuenta(P$SALr, tx300) >= 2 ||
            grepl(P$FUNDIDO, tx300, perl = TRUE)
        tx400 <- substr(tx, 1, 400)
        for (m in .vz_todas(P$SOY, tx400)) {
            if (m$e >= nchar(tx400) && nchar(tx) > 400) next
            antes <- substr(tx, max(1, m$s - 6), m$s - 1)
            if (grepl(P$NO, antes, perl = TRUE)) next   # «no soy X»
            voto(h, m$g1, "soy", "alta", t$t0, .vz_ev(t, cab, m))
        }
        for (m in .vz_todas(P$CON, tx)) {
            j <- siguiente(i)
            lst <- grepl(P$LISTA, substr(tx, m$e + 1, m$e + 18), perl = TRUE)
            if (!is.null(j) && !lst) {
                voto(hh(j), m$g1, "presentacion-con", "media", t$t0,
                     .vz_ev(t, cab, m))
            }
        }
        m <- .vz_m(P$INICIO, cab)
        if (!is.null(m) && !lista && !fundido && corto) {
            j <- siguiente(i)
            if (!is.null(j)) {
                voto(hh(j), m$g1, "nombre-saludo-siguiente", "alta", t$t0,
                     .vz_ev(t, cab, m))
            }
        }
        for (m in .vz_todas(P$SALUDO, cab)) {
            # respuesta a un saludo: X es quien habló antes; si el anterior
            # también nombró a alguien (saludo mutuo), las dos son firmes
            if (m$s - 1 > 60 || fundido) next
            if (!is.null(prev) &&
                    (.vz_n_saludados(E, substr(prev$texto, 1, 500)) >= 2 ||
                         .vz_cuenta(P$SALr, substr(prev$texto, 1, 300)) >= 3)) {
                next
            }
            if (!is.null(prev) && vale(prev$h) && !identical(prev$h, h) &&
                    t$t0 - prev$t1 < 6 &&
                    grepl(P$SALi, substr(prev$texto, 1, 120), perl = TRUE)) {
                mp <- .vz_m(P$SALUDO, cabeza(prev$texto))
                if (is.null(mp)) {
                    mp <- .vz_m(P$INICIO, substr(prev$texto, 1, 300))
                }
                primera <- function(x) {
                    strsplit(.vz_sin(x), " ", fixed = TRUE)[[1]][1]
                }
                if (!is.null(mp) && identical(primera(mp$g1), primera(m$g1))) {
                    next   # los dos saludan al mismo nombre: incoherente
                }
                if (!is.null(mp)) {
                    voto(prev$h, m$g1, "saludo-mutuo", "alta", t$t0,
                         .vz_ev(t, cab, m))
                    voto(h, mp$g1, "saludo-mutuo", "alta", t$t0,
                         sprintf("[%.0fs %s] %s", prev$t0, prev$h,
                                 substr(prev$texto, 1, 200)))
                } else {
                    voto(prev$h, m$g1, "saludo-respuesta", "baja", t$t0,
                         .vz_ev(t, cab, m))
                }
            } else if (!lista && !fundido && corto) {
                j <- siguiente(i)
                if (!is.null(j)) {
                    voto(hh(j), m$g1, "saludo-siguiente", "baja", t$t0,
                         .vz_ev(t, cab, m))
                }
            }
        }
        m <- .vz_m(P$GRACIAS, cab)
        if (!is.null(m) && !is.null(prev) && vale(prev$h) &&
                !identical(prev$h, h) && t$t0 - prev$t1 < 6) {
            voto(prev$h, m$g1, "gracias-anterior", "media", t$t0,
                 .vz_ev(t, cab, m))
        }
        # firma de la crónica: el último enunciado del turno es solo un nombre
        # («Eva Llamazares.», «Canarias, Héctor Fuentes.») y habla otra voz
        u <- .vz_strip(utils::tail(.vz_frases(.vz_strip(tx)), 1))
        mf <- .vz_m(.vz_rx(paste0(
            "^(?:[A-ZÁÉÍÓÚÑ][\\wáéíóúñü]+(?:\\s+[A-ZÁÉÍÓÚÑ][\\wáéíóúñü]+)?,",
            "\\s+)?(", P$NOM2, ")\\s*[.,]?$"
        )), u)
        if (length(u) && !is.null(mf) && nchar(tx) > 25) {
            j <- siguiente(i, 6)
            if (!is.null(j) && T[[j]]$t1 - T[[j]]$t0 >= 8) {
                voto(hh(j), mf$g1, "firma-cronica", "baja", t$t0, sprintf(
                    "[%.0fs %s] ...%s  ⟨%s⟩", t$t0, h,
                    substr(tx, max(1, nchar(tx) - 119), nchar(tx)), u
                ))
            }
        }
        # presentación de cargo al final del turno y cambio de voz:
        # «Esther Muñoz es la portavoz del PP.» + clip
        u <- utils::tail(.vz_frases(tx), 1)
        m <- if (length(u)) .vz_m(P$CARGO, u)
        if (!is.null(m) && nchar(u) < 130 &&
                !grepl(" por último", u, fixed = TRUE) &&
                .vz_n_completos(E, u) <= 1) {
            j <- siguiente(i, 8)
            if (!is.null(j) && T[[j]]$t1 - T[[j]]$t0 > 3 &&
                    !grepl(P$TERCERA, substr(T[[j]]$texto, 1, 120),
                           perl = TRUE)) {
                voto(hh(j), m$g1, "cargo-y-clip", "media", t$t0,
                     sprintf("[%.0fs %s] %s", t$t0, h, substr(u, 1, 200)))
            }
        }
    }
    # ficha de la pieza: tramo localizado dentro del programa
    out_tramos <- list()
    habla <- new.env(hash = TRUE)
    orden <- character()   # orden de inserción, como el dict de Python
    clave <- function(p, h) paste(p, h, sep = "\r")
    hl_seg <- seg$hablante_local
    for (r in seq_len(nrow(tramos))) {
        a <- tramos$t_inicio[r]
        b <- tramos$t_fin[r]
        pid <- tramos$pieza_id[r]
        for (x in which(seg$t_inicio >= a & seg$t_fin <= b &
                            !is.na(hl_seg) & nzchar(hl_seg))) {
            k <- clave(pid, hl_seg[x])
            if (is.null(habla[[k]])) {
                habla[[k]] <- 0
                orden <- c(orden, k)
            }
            habla[[k]] <- habla[[k]] +
                (seg$t_fin[x] - seg$t_inicio[x])
        }
    }
    for (r in seq_len(nrow(tramos))) {
        pid <- tramos$pieza_id[r]
        a <- tramos$t_inicio[r]
        b <- tramos$t_fin[r]
        hl <- tramos$hablante_local[r]
        inv <- tramos$invitado[r]
        ks <- orden[startsWith(orden, paste0(pid, "\r"))]
        tot <- Reduce(`+`, mget(ks, envir = habla), 0)
        hab <- if (is.na(hl)) NULL else habla[[clave(pid, hl)]]
        if (tot && (if (is.null(hab)) 0 else hab) < 0.4 * tot) next
        if (!is.na(inv) && nzchar(inv) && !is.na(hl) && nzchar(hl) &&
                length(.vz_pal(inv)) >= 2 && (b - a) <= 900) {
            out_tramos[[length(out_tramos) + 1]] <- list(
                h = hl, nombre = inv, regla = "tramo-pieza", conf = "media",
                t = a, ev = sprintf("pieza_tramo %s (%s) %.0f-%.0fs", pid,
                                    .vz_fmt(tramos$metodo[r]), a, b),
                desde = a, hasta = b
            )
        }
    }
    # entrevista: el título nombra al protagonista y habla más de una voz
    if (identical(tipo, "entrevista") && !is.na(titulo) && nzchar(titulo)) {
        m <- .vz_m(P$TITULO, titulo)
        if (!is.null(m)) {
            hs <- character()
            ds <- numeric()
            for (x in which(!is.na(hl_seg) & nzchar(hl_seg))) {
                k <- match(hl_seg[x], hs)
                if (is.na(k)) {
                    hs <- c(hs, hl_seg[x])
                    ds <- c(ds, 0)
                    k <- length(hs)
                }
                ds[k] <- ds[k] + (seg$t_fin[x] - seg$t_inicio[x])
            }
            if (length(hs) >= 2) {
                o <- order(-ds, seq_along(ds))
                if (ds[o[1]] > 1.5 * ds[o[2]]) {
                    voto(hs[o[1]], m$g1, "protagonista-titulo", "media", 0,
                         sprintf(paste("título: «%s»; voz con más habla",
                                       "(%.0f s de %.0f)"),
                                 substr(titulo, 1, 90), ds[o[1]],
                                 Reduce(`+`, ds, 0)))
                }
            }
        }
    }
    list(V = V, VT = out_tramos, seg = seg)
}

# regla que manda: la de más peso (alta > media > baja) y, a igualdad, la
# primera de voz_reglas.csv
.vz_principal <- function(E, lst) {
    pr <- match(vapply(lst, function(x) x$v$regla, ""), E$REGLAS$regla)
    pr[is.na(pr)] <- 99
    pe <- -.vz_PESO[vapply(lst, function(x) x$v$conf, "")]
    lst[[order(pe, pr)[1]]]$v$regla
}

.vz_decidir <- function(E, V, canal) {
    por <- list()   # voz -> (nombre, ente) -> votos
    for (v in V) {
        r <- .vz_resolver(E, v$nombre, canal)
        if (is.null(r)) next
        k <- paste(r[[1]], if (is.null(r[[2]])) "\001" else r[[2]], sep = "\r")
        if (is.null(por[[v$h]])) por[[v$h]] <- list()
        if (is.null(por[[v$h]][[k]])) {
            por[[v$h]][[k]] <- list(nombre = r[[1]], ente = r[[2]], l = list())
        }
        por[[v$h]][[k]]$l[[length(por[[v$h]][[k]]$l) + 1]] <-
            list(v = v, cal = r[[3]])
    }
    res <- list()
    for (h in names(por)) {
        d <- por[[h]]
        pesos <- vapply(d, function(z) sum(.vz_PESO[vapply(
            z$l, function(x) x$v$conf, "")]), 0)
        o <- order(-pesos, seq_along(pesos))
        if (length(o) > 1 && pesos[o[2]] * 2 > pesos[o[1]]) next   # ambiguo
        mejor <- d[[o[1]]]
        lst <- mejor$l
        pr <- .vz_principal(E, lst)
        reglas <- vapply(lst, function(x) x$v$regla, "")
        reglas <- c(pr, sort(setdiff(unique(reglas), pr), method = "radix"))
        confs <- vapply(lst, function(x) x$v$conf, "")
        conf <- if (any(confs == "alta") || length(reglas) >= 2) "alta" else
            if (any(confs == "media")) "media" else "baja"
        e <- lst[[which.max(.vz_PESO[confs])]]
        if (e$cal == "habitual_pila" && conf != "alta") next
        res[[h]] <- list(principal = pr, nombre = mejor$nombre,
                         ente_id = mejor$ente, calidad = e$cal,
                         regla = paste(reglas, collapse = "+"),
                         confianza = conf, evidencia = e$v$ev)
    }
    res
}

.vz_publicar <- function(E, regla, conf) {
    r <- E$REGLAS[E$REGLAS$regla == regla, ]
    as.integer(nrow(r) > 0 && r$publicar[1] == "1" && conf != "baja")
}

# filas de voz_persona de una transcripción: list(h, desde, hasta, r)
.vz_procesar <- function(E, con, pid, canal, tipo, titulo, tid) {
    E$titulo <- .vz_sin(if (is.na(titulo)) "" else titulo)
    tramos <- DBI::dbGetQuery(con, paste(
        "select pt.pieza_id, pt.t_inicio, pt.t_fin, pt.hablante_local,",
        "pt.invitado, pt.metodo from pieza_tramo pt where",
        "pt.transcripcion_id = ? and pt.invitado is not null"
    ), params = list(tid))
    x <- .vz_inferir(E, con, tid, canal, tipo, titulo, tramos)
    res <- .vz_decidir(E, x$V, canal)
    filas <- lapply(names(res), function(h) list(h = h, desde = NULL,
                                                 hasta = NULL, r = res[[h]]))
    for (vt in x$VT) {
        r <- .vz_resolver(E, vt$nombre, canal)
        if (is.null(r)) next
        filas[[length(filas) + 1]] <- list(
            h = vt$h, desde = vt$desde, hasta = vt$hasta,
            r = list(nombre = r[[1]], ente_id = r[[2]], calidad = r[[3]],
                     regla = vt$regla, principal = vt$regla,
                     confianza = vt$conf, evidencia = vt$ev)
        )
    }
    filas
}

.vz_id <- function(tid, f) {
    paste0("vzp_", substr(digest::digest(
        sprintf("%s|%s|%s|%s", tid, f$h, .vz_py(f$desde), f$r$regla),
        algo = "sha1", serialize = FALSE
    ), 1, 16))
}

# csv.writer de Python: separador «,», comillas solo si hacen falta, \r\n
.vz_csv <- function(filas, f) {
    q <- function(x) ifelse(grepl("[,\"\r\n]", x),
                            paste0("\"", gsub("\"", "\"\"", x), "\""), x)
    l <- vapply(filas, function(r) paste(q(r), collapse = ","), "")
    writeBin(charToRaw(enc2utf8(paste0(paste0(l, "\r\n"), collapse = ""))), f)
}

# regla:voz-consistencia-v1 (asistente:claude): una asignación publicada queda
# corroborada si coincide con una fuente independiente: (1) es presentador o
# colaborador fijo del programa, (2) el título de la pieza nombra a esa
# persona o (3) dos reglas distintas dan el mismo nombre a la misma voz.
# Escribe data/voces/corroboradas.csv y pendientes.json (publicadas sin
# corroborar, con ficha y con afirmaciones; las 15 con más). Con `escribir`,
# deshace los enlaces a ficha sin corroborar (regla:voz-ficha-v1).
.vz_corroborar <- function(con, raiz, escribir = TRUE) {
    rows <- DBI::dbGetQuery(con, paste(
        "select v.id, v.transcripcion_id, v.hablante_local, v.desde, v.hasta,",
        "v.nombre, v.ente_id, v.calidad, v.regla, v.confianza, v.evidencia,",
        "p.titulo, p.canal_id, substr(p.publicado_en, 1, 10) as dia",
        "from voz_persona v join transcripcion t on t.id = v.transcripcion_id",
        "join pieza p on p.fuente_id = t.fuente_id",
        "where v.aplicada = 1 and v.verificado_por is null group by v.id"
    ))
    tit <- .vz_sin(ifelse(is.na(rows$titulo), "", rows$titulo))
    nom <- .vz_sin(rows$nombre)
    en_titulo <- mapply(function(a, b) grepl(a, b, fixed = TRUE), nom, tit)
    dos <- grepl("+", substring(rows$regla, nchar("regla:voz-v1:") + 1),
                 fixed = TRUE)
    crit <- rep(NA_character_, nrow(rows))
    crit[dos] <- "dos reglas distintas dan el mismo nombre"
    crit[en_titulo %in% TRUE] <- "el título de la pieza nombra a la persona"
    crit[rows$calidad %in% "habitual"] <-
        "presentador o colaborador fijo del programa"
    cor <- rows[!is.na(crit), ]
    cor$crit <- crit[!is.na(crit)]
    pend <- rows[is.na(crit) & !is.na(rows$ente_id), ]
    dir <- file.path(raiz, "data", "voces")
    .vz_csv(c(list(c("voz_persona_id", "criterio", "regla")),
              lapply(seq_len(nrow(cor)), function(i) {
                  c(cor$id[i], cor$crit[i], "regla:voz-consistencia-v1")
              })), file.path(dir, "corroboradas.csv"))
    out <- list()
    for (i in seq_len(nrow(pend))) {
        r <- pend[i, ]
        sg <- DBI::dbGetQuery(con, paste(
            "select n, hablante_local from transcripcion_segmento",
            "where transcripcion_id = ?"
        ), params = list(r$transcripcion_id))
        af <- DBI::dbGetQuery(con, paste(
            "select origen_id, t_inicio, tipo, literal from afirmacion",
            "where origen_tipo = 'transcripcion' and origen_id like ? and",
            "tipo in ('dato', 'propuesta', 'prediccion') order by t_inicio"
        ), params = list(paste0(r$transcripcion_id, "#%")))
        nseg <- as.integer(sub("^.*?#(\\d+)-.*$", "\\1", af$origen_id,
                               perl = TRUE))
        hab <- sg$hablante_local[match(nseg, sg$n)]
        ok <- !is.na(hab) & hab == r$hablante_local &
            (is.na(r$desde) | (r$desde <= af$t_inicio & af$t_inicio <= r$hasta))
        af <- af[ok %in% TRUE, ]
        if (!nrow(af)) next
        out[[length(out) + 1]] <- list(
            id = r$id, nombre = r$nombre, regla = r$regla,
            evidencia = r$evidencia, dia = r$dia, canal = r$canal_id,
            titulo = substr(if (is.na(r$titulo)) "" else r$titulo, 1, 80),
            hablante = r$hablante_local, n = nrow(af),
            ejemplos = lapply(seq_len(min(2, nrow(af))), function(k) list(
                t = round(af$t_inicio[k]), tipo = af$tipo[k],
                literal = substr(af$literal[k], 1, 220)
            ))
        )
    }
    if (length(out)) {
        n <- vapply(out, function(z) z$n, 0L)
        out <- utils::head(out[order(-n, seq_along(n))], 15)
    }
    jsonlite::write_json(out, file.path(dir, "pendientes.json"),
                         auto_unbox = TRUE, pretty = TRUE, null = "null",
                         na = "null", digits = NA)
    if (escribir) {
        todas <- DBI::dbGetQuery(con, paste(
            "select v.id, v.nombre, v.calidad, v.regla, p.titulo",
            "from voz_persona v join transcripcion t",
            "on t.id = v.transcripcion_id",
            "join pieza p on p.fuente_id = t.fuente_id",
            "where v.ente_id is not null and v.verificado_por is null",
            "group by v.id"
        ))
        tt <- .vz_sin(ifelse(is.na(todas$titulo), "", todas$titulo))
        nn <- .vz_sin(todas$nombre)
        en_t <- mapply(function(a, b) grepl(a, b, fixed = TRUE), nn, tt)
        desl <- todas$id[!todas$id %in% cor$id & !(en_t %in% TRUE)]
        if (length(desl)) {
            DBI::dbExecute(con, paste(
                "update voz_persona set ente_id = NULL, calidad = 'sin_ficha'",
                "where id = ?"
            ), params = list(desl))
        }
        message("enlaces a ficha sin corroborar, deshechos: ", length(desl))
    }
    message("publicadas ", nrow(rows), " · corroboradas ", nrow(cor),
            " · con ficha sin corroborar y con afirmaciones: ", nrow(pend),
            " (a revisar: ", length(out), ")")
    invisible(list(cor = cor, out = out))
}

#' Quién habla en cada transcripción (regla:voz-v1)
#'
#' @param modo "nuevas" (transcripciones aún no procesadas), "todo"
#'   (regenera lo no verificado), "publicar" (solo reaplica `aplicada` según
#'   voz_reglas.csv) o "corroborar".
voces <- function(modo = c("nuevas", "todo", "publicar", "corroborar"),
                  raiz = ".", db = file.path(raiz, "data", "realidad.sqlite")) {
    modo <- match.arg(modo)
    con <- db_conectar(db)
    on.exit(DBI::dbDisconnect(con))
    DBI::dbExecute(con, "PRAGMA busy_timeout = 300000")
    reglas <- utils::read.csv(file.path(raiz, "modelo", "hechos",
                                        "voz_reglas.csv"),
                              colClasses = "character", encoding = "UTF-8")
    if (modo == "publicar") {
        DBI::dbWithTransaction(con, {
            DBI::dbExecute(con, paste(
                "update voz_persona set aplicada = 0 where",
                "creado_por = 'regla:voz-v1' and verificado_por is null"
            ))
            for (rg in reglas$regla[reglas$publicar == "1"]) {
                DBI::dbExecute(con, paste(
                    "update voz_persona set aplicada = 1 where",
                    "creado_por = 'regla:voz-v1' and verificado_por is null",
                    "and confianza <> 'baja' and calidad <> 'habitual_pila'",
                    "and instr(trim(nombre), ' ') > 0 and regla like ?"
                ), params = list(paste0("regla:voz-v1:", rg, "%")))
            }
        })
        message("aplicadas: ", DBI::dbGetQuery(
            con, "select count(*) as n from voz_persona where aplicada = 1")$n)
        return(invisible())
    }
    if (modo == "corroborar") return(invisible(.vz_corroborar(con, raiz)))
    dir <- file.path(raiz, "data", "voces")
    # veredictos del usuario (ya sin uso): sí = verificada y publicable; no =
    # rechazada, no se publica ni se regenera
    vf <- file.path(dir, "verificacion_usuario.jsonl")
    if (file.exists(vf)) {
        ult <- list()
        for (l in readLines(vf, encoding = "UTF-8", warn = FALSE)) {
            d <- tryCatch(jsonlite::fromJSON(l), error = function(e) NULL)
            if (!is.null(d$id)) ult[[d$id]] <- d
        }
        for (d in ult) {
            if (identical(d$veredicto, "ok")) {
                DBI::dbExecute(con, paste(
                    "update voz_persona set verificado_por = 'usuario',",
                    "verificado_en = ?, aplicada = 1 where id = ?"
                ), params = list(d$en, d$id))
            } else if (identical(d$veredicto, "error")) {
                DBI::dbExecute(con, paste(
                    "update voz_persona set verificado_por = 'usuario",
                    "(rechazada)', verificado_en = ?, aplicada = 0 where id = ?"
                ), params = list(d$en, d$id))
            }
        }
    }
    hechas_f <- file.path(dir, "hechas.txt")
    hechas <- if (file.exists(hechas_f) && modo != "todo") {
        x <- scan(hechas_f, what = "", quiet = TRUE)
        x[nzchar(x)]
    } else character()
    piezas <- DBI::dbGetQuery(con, paste(
        "select p.id, p.canal_id, p.tipo_pieza, p.titulo, t.id as tid",
        "from transcripcion t join pieza p on p.fuente_id = t.fuente_id",
        "where t.diarizada = 1 group by t.id order by t.id"
    ))
    piezas <- piezas[!piezas$tid %in% hechas, ]
    E <- .vz_estado(con, raiz)
    ahora <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    n_ins <- 0
    DBI::dbBegin(con)
    for (k in seq_len(nrow(piezas))) {
        p <- piezas[k, ]
        filas <- .vz_procesar(E, con, p$id, p$canal_id, p$tipo_pieza,
                              p$titulo, p$tid)
        DBI::dbExecute(con, paste(
            "delete from voz_persona where transcripcion_id = ? and",
            "creado_por = 'regla:voz-v1' and verificado_por is null"
        ), params = list(p$tid))
        for (f in filas) {
            r <- f$r
            pr <- if (is.null(r$principal)) strsplit(r$regla, "+",
                                                     fixed = TRUE)[[1]][1]
                  else r$principal
            ap <- .vz_publicar(E, pr, r$confianza)
            # nunca se publica un nombre de pila suelto
            if (length(.vz_pal(r$nombre)) < 2 || r$calidad == "habitual_pila") {
                ap <- 0L
            }
            n_ins <- n_ins + DBI::dbExecute(con, paste(
                "insert or ignore into voz_persona (id, transcripcion_id,",
                "hablante_local, desde, hasta, ente_id, nombre, calidad,",
                "regla,",
                "confianza, aplicada, evidencia, creado_por, creado_en)",
                "values (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
            ), params = list(
                .vz_id(p$tid, f), p$tid, f$h,
                if (is.null(f$desde)) NA_real_ else f$desde,
                if (is.null(f$hasta)) NA_real_ else f$hasta,
                if (is.null(r$ente_id)) NA_character_ else r$ente_id,
                r$nombre, r$calidad, paste0("regla:voz-v1:", r$regla),
                r$confianza, ap, substr(r$evidencia, 1, 600), "regla:voz-v1",
                ahora
            ))
        }
        hechas <- c(hechas, p$tid)
        if (k %% 100 == 0) {
            DBI::dbCommit(con)
            DBI::dbBegin(con)
        }
    }
    DBI::dbCommit(con)
    writeLines(sort(unique(hechas), method = "radix"), hechas_f, sep = "\n")
    message("voces: ", nrow(piezas), " transcripciones, ", n_ins,
            " asignaciones nuevas")
    .vz_corroborar(con, raiz)
    invisible(n_ins)
}
