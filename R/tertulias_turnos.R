# =============================================================================
# tertulias_turnos.R  —  Cesiones de palabra en las transcripciones de radio
# (turnos de voz)
#
# Reglas fijas, sin modelos (precisión del prototipo ≈90 % en una muestra de 30
# juzgada a mano; sin verificar). Lo usa contertulios (R/tertulias.R).
#  R1 cesión: el turno de A acaba con un vocativo (5 formas) y la voz cambia.
#  R2 no es cesión si el turno de A es solo un saludo corto («Buenas tardes,
# Pilar.»: responde al presentador) o si en
#     los últimos 90 caracteres hay otro saludo con otro nombre («Buenas noches,
# Carlos. ¿Qué tal, Marta?»: voces mezcladas).
#  R3 no es cesión si antes del nombre hay despedida («gracias, Carmen»).
#  R4 presentadores: nombre con que B devuelve el saludo («Buenos días, Aymar»)
# en 2 días o más del programa.
#  R5 nombre completo: el vocativo, o el nombre completo con ese nombre de pila
# en los 300 caracteres previos, o el único
#     de la transcripción, o el único del programa visto en 2 días o más. «José
# Manuel» (compuesto del INE) es nombre de pila.
#  R6 rol de opinión: la cesión pide opinión («¿cómo lo ves?», «¿qué opinas?»…),
# o está en los 30 min siguientes a un
#     anuncio de tertulia y la persona no es presentada con una etiqueta de
# redacción (DGT, corresponsal…).
# Las expresiones llevan (*UCP) para que \s y \b sean Unicode, como en Python.
# =============================================================================

.tt_W <- "[A-ZÁÉÍÓÚÑ][a-záéíóúñü'’-]+"
.tt_NAME <- sprintf(
    "(%s(?:\\s+(?:de\\s+(?:la\\s+|los\\s+)?|del\\s+)?%s){0,3})", .tt_W, .tt_W
)
.tt_SALUDO <-
    paste0("(?:buen[oa]s\\s+(?:días|tardes|noches)|",
            "muy\\s+buen[oa]s(?:\\s+(?:días|tardes|noches))?|qué\\s+tal|hola|",
            "bienvenid[oa]s?|cómo\\s+estás)")
.tt_CEDE <-
    paste0("(?:adelante|cuando\\s+quieras|tienes\\s+la\\s+palabra|tú\\s+dirás|",
            "te\\s+escuchamos|te\\s+escucho|tu\\s+turno|por\\s+favor)")
.tt_CIERRE <-
    paste0("(?:gracias|muchas\\s+gracias|un\\s+abrazo|un\\s+beso|",
            "hasta\\s+(?:luego|mañana|ahora|el\\s+lunes|la\\s+semana)|adiós|",
            "chao|un\\s+saludo|buen\\s+fin\\s+de\\s+semana)")
.tt_RX <- sapply(c(
    nombre_saludo = sprintf(
        "(?:^|[.,?!¿¡]\\s*)%s\\s*,?\\s+(?i:%s|%s)\\s*[.?!]*\\s*$", .tt_NAME,
        .tt_SALUDO, .tt_CEDE
    ),
    saludo_nombre = sprintf(
        "(?i:%s|%s)\\s*,?\\s+%s\\s*[.?!]*\\s*$", .tt_SALUDO, .tt_CEDE, .tt_NAME
    ),
    pregunta_nombre = sprintf(",\\s*%s\\s*\\?\\s*$", .tt_NAME),
    nombre_pregunta = sprintf(
        "(?:^|[.?!]\\s+)¿?%s\\s*,\\s*¿[^?]{3,140}\\?\\s*$", .tt_NAME
    ),
    nombre_solo = sprintf(
        "(?:^|[.?!]\\s+)(?:[Yy]\\s+)?%s\\s*[.?]\\s*$", .tt_NAME
    )
), function(r) paste0("(*UCP)", r))
.tt_RX_CIERRE <- sprintf("(*UCP)(?i:%s)\\s*,?\\s*$", .tt_CIERRE)
.tt_RX_SALUDO_N <- sprintf("(*UCP)(?i:%s)\\s*,?\\s+%s", .tt_SALUDO, .tt_NAME)
.tt_RX_PRESENTADOR <- sprintf(
    "(*UCP)^\\s*¿?(?i:%s|gracias|muchas gracias|sí)\\s*,?\\s*%s", .tt_SALUDO,
    .tt_NAME
)
.tt_OPINION <-
    paste0("(*UCP)(?i)\\b(?:c[oó]mo lo ves|c[oó]mo la ves|c[oó]mo los ves|",
            "qu[eé] opinas|t[uú] qu[eé] (?:crees|piensas|opinas|dices)|qu[eé] ",
            "te parece|qu[eé] (?:lectura|valoraci[oó]n)|valoraci[oó]n|tu ",
            "(?:opini[oó]n|lectura|an[aá]lisis)|lo ves|lo compras|compartes|",
            "est[aá]s de acuerdo|crees que|piensas que|te sorprende|c[oó]mo ",
            "lo interpretas|qu[eé] conclusi[oó]n)")
.tt_REDACCION <-
    paste0("(*UCP)(?i)\\b(?:DGT|tr[aá]fico|corresponsal|enviad[oa] especial|",
            "desde (?:Bruselas|Washington|Par[ií]s|Londres|Roma|Berl[ií]n|",
            "Nueva York|Jerusal[eé]n|Barcelona|Sevilla|Valencia|Bilbao)|",
            "nuestr[oa] compañer[oa]|en la redacci[oó]n|informativos|el ",
            "tiempo|meteorolog|deportes|la [uú]ltima hora|conectamos|se ",
            "acerca|nos cuenta|est[aá] all[ií]|desde all[ií])")
.tt_ANUNCIO <-
    paste0("(*UCP)(?i)\\b(?:tertulia|tertulian[oa]s|la mesa|nuestr[oa]s ",
            "analistas|nos acompañan|mesa de an[aá]lisis|el debate de|la isla ",
            "de los tertulianos|el ruedo|el patio|los colaboradores)")
.tt_EMISORA <-
    paste0("(*UCP)(?i)(?:Onda Cero|COPE|Cadena SER|esRadio|La Brújula|La ",
            "Linterna|Hora 25|Hoy por Hoy|La Ventana|Más de uno|La Tarde|",
            "Mediodía COPE|Julia en la onda)[.,]?\\s+[A-ZÁÉÍÓÚÑ][^.]{2,",
            "40}[.?]\\s*$")
# Palabras que nunca son nombre (se comparan ya sin tildes: las de este texto
# con tilde no casan nunca, como antes)
.tt_NO <- strsplit(
    paste0(
        "bueno buenos buenas pues mira oye gracias señor señora dios ",
        "hombre mujer vale claro hola adelante muy efectivamente exacto ",
        "perdón presidente presidenta ministro ministra don doña majestad ",
        "españa madrid qué cómo"
    ),
    " "
)[[1]]

# Sin tildes ni nada que no sea ASCII, en minúsculas
.tt_norm <- function(s) tolower(
    gsub("[^\\x01-\\x7F]", "", stringi::stri_trans_nfkd(s), perl = TRUE)
)
.tt_pal <- function(s) lapply(
    strsplit(s, "(*UCP)\\s+", perl = TRUE), function(t) t[nzchar(t)]
)
.tt_ult <- function(s, n) substr(s, pmax(1L, nchar(s) - n + 1L), nchar(s))
# Grupo 1 de la primera coincidencia de cada texto (NA si no casa)
.tt_g1 <- function(m, s) {
    st <- attr(m, "capture.start")[, 1]
    ifelse(
        m > 0, substr(s, st, st + attr(m, "capture.length")[, 1] - 1),
        NA_character_
    )
}

#' Cesiones de palabra en las transcripciones de radio
#'
#' Una fila por cesión con medio, programa, día, nombre completo, si es el
#' presentador y si la cesión pide opinión.
#' Corroboran la lista de contertulios; no
#' añaden nombres.
#' @return data.frame (columnas de texto, como el TSV de antes) o NULL
#' @keywords internal
.turnos_voz <-
    function(db = "data/realidad.sqlite", dir_ine = "fuentes/VINCULOS") {
        ine <- .vin_ine(dir_ine)
        dic <- function(v) {
            v[is.na(v)] <- 0
            v[!duplicated(names(v), fromLast = TRUE)]
        }
        INE <- dic(ine$nombre)
        AP <- dic(ine$ap1)
        frec <- function(d, w) {
            f <- unname(d[w])
            f[is.na(f)] <- 0
            f
        }
        es_pila <- function(w) {
            n <- .tt_norm(w)
            !n %in% .tt_NO & frec(INE, n) >= 1000
        }
        solo_pila <- function(nm) frec(INE, .tt_norm(nm)) >= 1000
        # vectorizadas: cada nombre se parte en palabras y se normalizan todas
        # de una vez
        partes <- function(nm) {
            w <- .tt_pal(nm)
            list(
                w = unlist(w), i = rep(seq_along(nm), lengths(w)),
                n = length(nm)
            )
        }
        # quita las palabras finales que no son nombre («Carlos, bueno»)
        recorta <- function(nm) {
            p <- partes(nm)
            no <- .tt_norm(p$w) %in% .tt_NO
            pos <- seq_along(p$w)
            ult <- vapply(
                split(ifelse(no, 0L, pos), factor(p$i, levels = seq_len(p$n))),
                function(x) max(c(0L, x)), 1L
            )
            k <- pos <= ult[p$i]
            vapply(
                split(p$w[k], factor(p$i[k], levels = seq_len(p$n))), paste, "",
                collapse = " ", USE.NAMES = FALSE
            )
        }
        # empieza por un nombre de pila del INE y no lleva palabras vetadas
        valida <- function(nm) {
            p <- partes(nm)
            nw <- .tt_norm(p$w)
            no <- tapply(
                nw %in% .tt_NO, factor(p$i, levels = seq_len(p$n)), any
            )
            pri <- nw[match(seq_len(p$n), p$i)]
            !is.na(pri) & !no %in% TRUE & frec(INE, pri) >= 1000
        }
        npal <- function(s) lengths(.tt_pal(s))
        pila1 <- function(s) vapply(.tt_pal(s), `[`, "", 1)
        completos_en <- function(s) { # nombres completos de cada texto (lista)
            # ICU: gregexpr es cuadrático en textos largos
            g <- stringi::stri_extract_all_regex(
                s, .tt_NAME, omit_no_match = TRUE
            )
            bruto <- unlist(g)
            i <- rep(seq_along(s), lengths(g))
            u <- unique(bruto)
            nu <- recorta(trimws(u))
            oku <- npal(
                nu
            ) >= 2 & valida(nu) & !solo_pila(nu) # cada nombre una vez
            k <- match(bruto, u)
            nm <- nu[k]
            ok <- oku[k]
            split(nm[ok], factor(i[ok], levels = seq_along(s)))
        }
        empieza <- function(cand, nm) .tt_norm(
            vapply(
                .tt_pal(cand),
                function(t) paste(utils::head(t, npal(nm)), collapse = " "), ""
            )
        ) == .tt_norm(nm)

        con <- db_conectar(db, solo_lectura = TRUE)
        on.exit(DBI::dbDisconnect(con))
        meta <- DBI::dbGetQuery(
            con, "SELECT tr.id AS tid, substr(p.publicado_en,1,10) AS dia,
                    c.nombre AS programa, COALESCE(m.nombre,c.nombre) AS medio
                FROM transcripcion tr
                JOIN pieza p ON p.fuente_id=tr.fuente_id
                JOIN canal c ON c.id=p.canal_id
                LEFT JOIN ente m ON m.id=c.ente_id
                WHERE c.propio=0"
        )
        meta <- meta[!duplicated(meta$tid, fromLast = TRUE), ]
        seg <- data.table::as.data.table(
            DBI::dbGetQuery(
                con, "SELECT transcripcion_id AS tid, t_inicio AS ti, texto AS
                        tx, hablante_local AS h
                    FROM transcripcion_segmento
                    WHERE excluido IS NULL AND transcripcion_id IN (SELECT
                        tr.id FROM transcripcion tr JOIN pieza p ON
                        p.fuente_id=tr.fuente_id JOIN canal c ON
                        c.id=p.canal_id WHERE c.propio=0)
                    ORDER BY transcripcion_id, n"
            )
        )
        # turnos: segmentos seguidos de la misma voz (dos sin voz también se
        # juntan)
        hk <- ifelse(is.na(seg$h), "\r", as.character(seg$h))
        seg[, turno := cumsum(c(TRUE, tid[-1] != tid[-.N] | hk[-1] != hk[-.N]))]
        tu <- seg[, .(
            tid = tid[1], h = h[1], ti = ti[1], tx = paste(tx, collapse = " ")
        ), by = turno]
        tu[, `:=`(
            sig = data.table::shift(tid, -1) == tid,
            h_b = data.table::shift(h, -1), ti_b = data.table::shift(ti, -1),
            tx_b = data.table::shift(tx, -1)
        )]
        anun <- tu[grepl(.tt_ANUNCIO, tx, perl = TRUE), .(tid, ta = ti)]
        a <- tu[sig %in% TRUE & !is.na(h) & !is.na(h_b)]
        a[, fin := .tt_ult(tx, 170)]
        # R1: primera forma de vocativo que casa al final del turno (si sus
        # comprobaciones fallan, no se prueba la siguiente)
        a[, regla := NA_character_]
        a[, nm0 := NA_character_]
        a[, st := NA_integer_]
        for (r in names(.tt_RX)) {
            k <- which(is.na(a$regla))
            if (!length(k)) break
            m <- regexpr(.tt_RX[[r]], a$fin[k], perl = TRUE)
            ok <- m > 0
            a[k[ok], `:=`(
                regla = r, nm0 = .tt_g1(m, a$fin[k])[ok],
                st = attr(m, "capture.start")[ok, 1]
            )]
        }
        a <- a[!is.na(regla)]
        a[, nombre := recorta(trimws(nm0))]
        a <- a[valida(nombre) & !(regla == "nombre_solo" & npal(nombre) < 2)]
        a <- a[!grepl(.tt_RX_CIERRE, substr(fin, 1, st - 1), perl = TRUE)] # R3
        a <- a[!(regla == "saludo_nombre" & npal(tx) <= 6)] # R2 respuesta
        f90 <- .tt_ult(a$fin, 90)
        g <- gregexpr(.tt_RX_SALUDO_N, f90, perl = TRUE) # R2 mezcla
        o <- unlist(
            Map(
                function(x, m) if (m[1] > 0) substring(
                    x, attr(m, "capture.start")[, 1],
                    attr(
                        m, "capture.start"
                    )[, 1] + attr(m, "capture.length")[, 1] - 1
                )
                else character(), f90, g
            ),
            use.names = FALSE
        )
        io <- rep(seq_len(nrow(a)), vapply(g, function(m) sum(m > 0), 1L))
        o <- recorta(o)
        mezcla <- seq_len(nrow(a)) %in% io[nzchar(o) & .tt_norm(
            pila1(ifelse(nzchar(o), o, "x"))
        ) != .tt_norm(pila1(a$nombre))[io]]
        a <- a[!mezcla]
        pm <- .tt_g1(regexpr(.tt_RX_PRESENTADOR, a$tx_b, perl = TRUE), a$tx_b)
        p1 <- pila1(ifelse(is.na(pm), "x", pm))
        a[, presentador := ifelse(
            !is.na(pm) & (es_pila(p1) | frec(AP, .tt_norm(p1)) >= 2000),
            recorta(ifelse(is.na(pm), "", pm)), NA_character_
        )]
        a[, `:=`(
            opinion = grepl(.tt_OPINION, .tt_ult(fin, 160), perl = TRUE),
            redaccion = grepl(.tt_REDACCION, .tt_ult(tx, 300), perl = TRUE)
        )]
        an <- split(anun$ta, anun$tid)
        a[, anuncio := mapply(
            function(t, x) any(t - x >= 0 & t - x <= 1800), ti_b,
            lapply(tid, function(k) an[[k]] %||% numeric())
        )]
        a <- merge(a, meta, by = "tid", sort = FALSE)
        if (!nrow(a)) return(NULL)

        # R5: nombre completo (en vectores sueltos: asignar fila a fila en la
        # tabla la copia entera)
        completo <- ifelse(
            npal(a$nombre) >= 2 & !solo_pila(a$nombre), a$nombre, NA_character_
        )
        via <- ifelse(is.na(completo), NA_character_, "completo")
        falta <- which(is.na(completo))
        cf <- completos_en(a$fin[falta])
        for (q in seq_along(falta)) {
            j <- falta[q]
            c1 <- cf[[q]]
            c1 <- c1[empieza(c1, a$nombre[j])]
            if (length(c1)) {
                completo[j] <- c1[length(c1)]
                via[j] <- "presentacion"
            }
        }
        falta <- which(is.na(completo))
        texto <- seg[tid %in% a$tid[falta], .(
            tx = paste(tx, collapse = " ")
        ), by = tid]
        comp <- stats::setNames(completos_en(texto$tx), texto$tid)
        for (j in falta) {
            c1 <- unique(comp[[a$tid[j]]])
            c1 <- c1[empieza(c1, a$nombre[j])]
            if (length(c1) == 1) {
                completo[j] <- c1
                via[j] <- "transcripcion"
            }
        }
        rost <- unique(
            data.table::data.table(
                programa = a$programa, completo, dia = a$dia
            )[!is.na(completo)]
        )[, .(dias = .N), by = .(programa, completo)][dias >= 2]
        for (j in which(is.na(completo))) {
            c1 <- rost$completo[rost$programa == a$programa[j]]
            c1 <- c1[empieza(c1, a$nombre[j])]
            if (length(c1) == 1) {
                completo[j] <- c1
                via[j] <- "programa"
            }
        }
        a[, `:=`(completo = completo, via = via)]
        # R4: presentadores del programa (nombre o apellido con que devuelven el
        # saludo en 2 días o más)
        pr <- a[!is.na(presentador) & nzchar(
            presentador
        ), .(tk = unlist(.tt_pal(.tt_norm(presentador)))), by = .(
            programa, dia
        )]
        pr <- unique(pr)[, .N, by = .(programa, tk)][N >= 2]
        hosts <- split(pr$tk, pr$programa)
        a[, es_presentador := vapply(seq_len(.N), function(j) {
            hs <- hosts[[programa[j]]] %||% character()
            tks <- .tt_pal(
                .tt_norm(if (is.na(completo[j])) nombre[j] else completo[j])
            )[[1]]
            tks <- tks[!tks %in% c("de", "del", "la", "los")]
            firma <- regla[j] == "nombre_solo" && (
                any(
                    tks %in% hs
                ) || grepl(.tt_EMISORA, .tt_ult(fin[j], 90), perl = TRUE))
            firma || (
                .tt_norm(
                    pila1(nombre[j])
                ) %in% hs && !identical(via[j], "completo"))
        }, logical(1))]
        a[, rol_opinion := opinion | (anuncio & !redaccion)]
        data.table::setorder(a, turno)
        out <- a[, .(tid, medio, programa, dia, regla, nombre, completo, via,
            es_presentador = as.character(as.integer(es_presentador)),
            rol_opinion = as.character(as.integer(rol_opinion)),
            t = ifelse(
                ti_b == round(ti_b), sprintf("%.1f", ti_b), as.character(ti_b)
            )
        )] # «8.0», como el float de Python
        out <- as.data.frame(out)
        # como el TSV de antes
        out[] <- lapply(out, function(v) ifelse(v %in% "", NA_character_, v))
        out
    }
