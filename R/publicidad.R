# Publicidad, cuñas y bloques de anuncios en las transcripciones
# (regla:publicidad-v2)
#
# Reglas públicas en `modelo/hechos/publicidad.csv` (columnas `clase` y
# `version`). Motivo de la v2: un bloque de anuncios de COPE con Reale, Fisio
# Prim, Lotería de Navidad y Verisure no se plegaba (cada cuña era de otra voz
# y ninguna reunía dos rasgos de la v1).

.PUB_REGLA <- "regla:publicidad-v2"

.pub_norma <- function(x) gsub("\\s+", " ", trimws(gsub("[^\\p{L}\\p{N} ]", " ",
    stringi::stri_trans_general(tolower(x), "Latin-ASCII"), perl = TRUE
)))

# Detección sobre un conjunto de segmentos, sin tocar la base. `s` lleva t, n,
# t_inicio, t_fin, h, texto y dia. Devuelve `s` ordenado con `motivo`
# (anuncio / bloque / repetida / NA), `senales` del tramo y `ancla`.
.pub_detectar <- function(s, rg, tramo = 20, hueco = 75, turno_max = 45,
    hueco_turno = 60, sin_senal = 10,
                          k_sh = 7, min_repes = 3, rep_dias = 3,
    rep_parte = 0.5) {
    s <- s[order(s$t, s$n), ]
    N <- nrow(s)
    s$norm <- .pub_norma(s$texto)
    h <- ifelse(is.na(s$h), "?", s$h)
    # turnos (la misma voz seguida) y tramos (pausas de menos de 1,5 s, hasta
    # `tramo` s):
    # Whisper parte una cuña en trozos de un segundo y ninguno reúne las señales
    # solo
    nturno <- c(TRUE, s$t[-1] != s$t[-N]) | c(TRUE, h[-1] != h[-N]) | h == "?"
    turno <- cumsum(nturno)
    dur_turno <- ave(s$t_fin, turno, FUN = max) -
        ave(s$t_inicio, turno, FUN = min)
    g0 <- cumsum(nturno | c(TRUE, (s$t_inicio[-1] - s$t_fin[-N]) > 1.5))
    ini <- ave(s$t_inicio, g0, FUN = min)
    kg <- paste(g0, floor((s$t_inicio - ini) / tramo))
    g <- match(kg, unique(kg))
    G <- max(g)
    tx_g <- unname(vapply(split(s$texto, g), paste, "", collapse = " "))
    nm_g <- unname(vapply(split(s$norm, g), paste, "", collapse = " "))
    pr <- !duplicated(g)
    gt <- match(s$t[pr], unique(s$t))
    gdia <- match(s$dia[pr], unique(s$dia))
    # rasgos de cada tramo (una columna por rasgo del CSV)
    ras <- vapply(split(rg$patron, rg$rasgo),
        function(p) grepl(paste0("(?i)", paste(p, collapse = "|")), tx_g,
            perl = TRUE), logical(G))
    if (is.null(dim(ras))) ras <- matrix(ras, nrow = G,
        dimnames = list(NULL, unique(rg$rasgo)))
    # repetida: al menos la mitad de las frases de `k_sh` palabras del tramo
    # salen en
    # `min_repes` transcripciones o más y en `rep_dias` días distintos (una cuña
    # suena
    # semanas; el corte de una noticia, uno o dos días). La sintonía pegada al
    # saludo
    # del presentador («COPE, estar informado. Hola, ¿qué tal?») no basta.
    w <- strsplit(nm_g, " ", fixed = TRUE)
    nw <- lengths(w)
    gid <- rep(seq_len(G), nw)
    wv <- unlist(w, use.names = FALSE)
    idx <- which(sequence(nw) <= rep(nw, nw) - k_sh + 1)
    rep_g <- logical(G)
    if (length(idx)) {
        sh <- wv[idx]
        for (j in seq_len(k_sh - 1)) sh <- paste(sh, wv[idx + j])
        shi <- match(sh, unique(sh))
        rm(sh)
        sg <- gid[idx]
        M <- max(shi)
        cuenta <- function(clave,
            base) tabulate(shi[!duplicated(shi * base + clave)], M)
        rep_sh <- cuenta(gt[sg], max(gt) + 1) >= min_repes &
            cuenta(gdia[sg], max(gdia) + 1) >= rep_dias
        rep_g <- tabulate(sg[rep_sh[shi]], G) / pmax(tabulate(sg, G), 1) >=
            rep_parte
    }
    ras <- cbind(ras, repetida = rep_g)
    # clase de cada rasgo (columna `clase` del CSV): «basta» sola (señal legal);
    # «fuerte»
    # (marca, web, teléfono) o «debil» (precio, fórmula de venta y la frase
    # repetida, que
    # también salen en las noticias). Ancla: una que basta, una fuerte y otra
    # cualquiera,
    # o tres débiles.
    cls <- if (is.null(rg$clase)) ifelse(rg$rasgo == "inequivoco", "basta",
        "debil") else rg$clase
    clase <- c(tapply(cls, rg$rasgo, `[`, 1), repetida = "debil")
    cl <- function(k) {
        v <- intersect(names(clase)[clase == k], colnames(ras))
        if (length(v)) rowSums(ras[, v, drop = FALSE]) else numeric(G)
    }
    fu <- cl("fuerte")
    de <- cl("debil")
    ancla_g <- cl("basta") > 0 | (fu >= 1 & fu + de >= 2) | de >= 3
    anc <- ancla_g[g]
    # el turno entero si es corto (una cuña dura 20-40 s)
    anuncio <- anc | (ave(anc, turno, FUN = any) & dur_turno <= turno_max)
    # bloque: entre dos anuncios a menos de `hueco` s, todo es publicidad aunque
    # cambie la
    # voz (las cuñas son diálogos), salvo que en medio haya un turno de más de
    # `hueco_turno` s
    # ni un turno de más de `sin_senal` s sin ningún rasgo: la desconexión local
    # («felicidades
    # a todas las Almudenas…», el tráfico, el tiempo) va entre cuñas
    # patrocinadas y es contenido
    bloque <- logical(N)
    a <- which(anuncio)
    con_rasgo <- ave(rowSums(ras)[g] > 0, turno, FUN = any)
    if (length(a) >
        1) for (j in which(diff(a) > 1 & s$t[a[-1]] == s$t[a[-length(a)]])) {
        m <- (a[j] + 1):(a[j + 1] - 1)
        if (s$t_inicio[a[j + 1]] - s$t_fin[a[j]] <= hueco &&
            all(dur_turno[m] <= hueco_turno) &&
            all(con_rasgo[m] | dur_turno[m] <= sin_senal)) bloque[m] <- TRUE
    }
    # repetida de siempre (v1): el segmento entero, igual, en 6 transcripciones
    # o más y 3 días o más
    largo <- nchar(s$norm) >= 40
    ki <- match(s$norm, unique(s$norm[largo]))
    ok <- !is.na(ki)
    K <- max(c(ki, 0), na.rm = TRUE)
    nt1 <- tabulate(ki[ok][!duplicated(paste(ki[ok], s$t[ok]))], K)
    nd1 <- tabulate(ki[ok][!duplicated(paste(ki[ok], s$dia[ok]))], K)
    rep1 <- ok & nt1[ifelse(ok, ki, 1)] >= 2 * min_repes &
        nd1[ifelse(ok, ki, 1)] >= 3
    s$motivo <- ifelse(anuncio, "anuncio",
        ifelse(bloque, "bloque", ifelse(rep1, "repetida", NA_character_)))
    sen <- character(G)
    for (cc in colnames(ras)) sen[ras[, cc]] <- paste0(sen[ras[, cc]],
        ifelse(nzchar(sen[ras[, cc]]), "+", ""), cc)
    s$senales <- sen[g]
    s$ancla <- anc
    s$tramo <- g
    s
}

#' Marcar en las transcripciones la publicidad, las cuñas y las sintonías
#'
#' No es lo que se dice en el programa y no debe analizarse como afirmación
#' (regla:publicidad-v2). Reglas públicas en
#' `modelo/hechos/publicidad.csv`, contadas por tramos de la misma voz (hasta 20
#' s):
#'  - **anuncio:** un tramo con una señal legal (clase «basta»: «lea las
#'    instrucciones», «consulte al farmacéutico», «juegue con responsabilidad»,
#'    «solo si eres mayor de edad», TAE…), o con una señal fuerte (marca de
#'    anunciante, web, teléfono de 9 cifras) y otra cualquiera, o con tres
#'    débiles
#'    (precio, fórmula de venta, frase repetida: la mitad de sus frases de 7
#'    palabras en 3 transcripciones y 3 días). Se extiende al turno de esa voz
#'    si
#'    dura ≤ 45 s.
#'  - **bloque:** lo que queda entre dos anuncios separados por menos de 75 s,
#'    aunque cambie la voz (las cuñas son diálogos), si ningún turno en medio
#'    pasa de 60 s ni hay uno de más de 10 s sin ningún rasgo (la desconexión
#'    local con noticias, tráfico o el tiempo va entre cuñas patrocinadas).
#'  - **repetida:** el mismo segmento (≥ 40 caracteres) en 6 transcripciones y
#'    3 días o más.
#' No borra nada: guarda el motivo en `transcripcion_segmento.excluido`.
#' @param tids Transcripciones a revisar; `NULL` = todas. Las repeticiones se
#'   buscan en las transcripciones de ±`dias` días.
#' @param conservar Si es `TRUE`, lo ya marcado se queda marcado (la v1 marcaba
#'   restos de cuñas que la v2 no alcanza).
#' @param seco Si es `TRUE`, no escribe: devuelve los segmentos con su motivo.
#' @export
transcripcion_publicidad <- function(con, tids = NULL,
    reglas = "modelo/hechos/publicidad.csv", conservar = TRUE,
                                     seco = FALSE, dias = 3, ...) {
    rg <- utils::read.csv(reglas, colClasses = "character", encoding = "UTF-8")
    sql <- "SELECT s.transcripcion_id t, s.n, s.t_inicio, s.t_fin,
            s.hablante_local h, s.texto, s.excluido,
            substr(COALESCE(f.fecha_publicacion, t.creado_en), 1, 10) dia,
            COALESCE(NULLIF(t.idioma, ''), 'es') idioma
        FROM transcripcion_segmento s
        JOIN transcripcion t ON t.id = s.transcripcion_id
        JOIN fuente f ON f.id = t.fuente_id"
    if (!is.null(tids)) {
        d <- DBI::dbGetQuery(con, sprintf("SELECT DISTINCT
                substr(COALESCE(f.fecha_publicacion, t.creado_en), 1, 10) d
            FROM transcripcion t
            JOIN fuente f ON f.id = t.fuente_id
            WHERE t.id IN (%s)", .lista_sql(tids)))$d
        if (!length(d)) return(invisible(0L))
        r <- format(range(as.Date(d)) + c(-dias, dias))
        sql <- paste(sql, sprintf(
            paste0("WHERE substr(COALESCE(f.fecha_publicacion, t.creado_en), ",
                "1, 10) BETWEEN '%s' AND '%s' OR s.transcripcion_id IN (%s)"),
            r[1], r[2], .lista_sql(tids)
        ))
    }
    s <- DBI::dbGetQuery(con, sql)
    if (!nrow(s)) return(invisible(0L))
    # por idioma: columna `idioma` del CSV (vacío o «*» = todas las
    # lenguas; «es», «ca»… = solo esa);
    # cada lengua se analiza aparte con sus reglas, para que las fórmulas
    # castellanas no actúen sobre el catalán
    if (is.null(rg$idioma)) rg$idioma <- ""
    rg$idioma[is.na(rg$idioma)] <- ""
    s <- do.call(rbind, lapply(split(s, s$idioma), function(z) {
        r <- rg[rg$idioma %in% c("", "*", z$idioma[1]), , drop = FALSE]
        if (!nrow(r)) return(NULL)
        .pub_detectar(z, r, ...)
    }))
    if (is.null(s) || !nrow(s)) return(invisible(0L))
    if (!is.null(tids)) s <- s[s$t %in% tids, ]
    if (conservar) s$motivo <- ifelse(is.na(s$motivo), s$excluido, s$motivo)
    if (seco) return(s)
    cambia <- which(xor(is.na(s$motivo), is.na(s$excluido)) |
        (!is.na(s$motivo) & !is.na(s$excluido) & s$motivo != s$excluido))
    .transaccion(con, for (i in cambia)
        DBI::dbExecute(con,
            paste0("UPDATE transcripcion_segmento SET excluido = ? WHERE ",
                "transcripcion_id = ? AND n = ?"),
            params = list(s$motivo[i], s$t[i], s$n[i])
        ))
    message(sprintf(
        paste0("Publicidad (%s): %d anuncio, %d bloque, %d repetidos (de %d ",
            "revisados; %d cambian)"), .PUB_REGLA,
        sum(s$motivo %in% "anuncio"), sum(s$motivo %in% "bloque"),
        sum(s$motivo %in% "repetida"), nrow(s), length(cambia)
    ))
    invisible(length(cambia))
}
