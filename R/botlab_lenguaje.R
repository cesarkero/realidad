# SOCIAL-LAB · «uso del lenguaje» de cada mensaje (regla:lenguaje-v3.2; sin
# verificar). Diccionario hunspell es_ES (paquete `hunspell` con
# /usr/share/hunspell/es_ES.aff/.dic); salida en
# data/botlab/lenguaje/mensajes.tsv y comunes.txt.
# - El euskera cuenta como otra lengua (palabras función en
#   modelo/botlab/lenguaje_euskera.txt, `euskera_min` = 0,35).
# - Faltas: «a» por «ha» tras se/me/te/le/les/nos/lo/él/ella (`a_por_ha`,
#   sobre cualquier participio en -ado/-ido), «tú + sustantivo» y «por que +
#   artículo o pronombre»; palabras correctas que el diccionario no trae
#   (ultraderecha, cojones, genocida…) en lenguaje_extra.txt.
# - «?», «!» y «:» pegados a la letra siguiente cuentan como signo pegado
#   (`pegado_ext`); `pegado_grave` existe, probado y apagado.
# - No es cuidado con `emojis_max` emojis o más, ni con `sin_punt_pal` (12)
#   palabras o más sin ningún signo de puntuación. Parámetros en
#   modelo/botlab/lenguaje_params.csv (0 = regla apagada).
#
# Señales de un mensaje (cada una de 0 a 1; solo las que proceden):
#   O ortografía 1 - 3 × proporción de errores: palabras en minúscula no
#   reconocidas + faltas de la lista (modelo/botlab/lenguaje_faltas.csv)
#   P puntuación final correcto, coma en frases de 12 palabras o más, sin «!!»,
#   «??», «....», sin espacio antes de ! ? , ; ni signos pegados
#   T tildes palabras con tilde correcta frente a las que faltan o sobran
#   (qué/cómo tras ¿, «qué todos», «tambien»)
#   M mayúsculas inicio de frase, no más de la mitad en mayúsculas, sin
#   mayúsculas indebidas a mitad de frase en palabras comunes
#   A apertura    ¿ ¡ cuando hay ? o !
# Nota = media ponderada (modelo/botlab/lenguaje_pesos.csv). Mensaje cuidado =
# nota >= 0,85, sin falta grave y con las leves a razón de una
# por cada 25 palabras como mucho. Sin dato: menos de 3 palabras o texto que no
# parece español.
# Uso: Rscript procesos/30_analizar/botlab_lenguaje.R [salida.tsv] (lanzador;
# lee la base en solo lectura)

.BLL_UCP <- "(*UCP)"
.BLL_GRAVES <- c("falta", "gritos", "apertura", "espacio", "minuscula")
.BLL_LEVES <- c("ortografia", "tilde", "mayuscula", "pegado")
.BLL_OTRA <- c("não", "nao", "você", "voce", "vc", "vcs", "muito", "obrigado",
    "obrigada", "são", "isso", "foi",
    "això", "és", "amb", "però", "molt", "també", "aquest", "aquesta", "són",
    "gràcies", "doncs", "perquè")
.BLL_INTERR <- c("que", "como", "cuando", "donde", "quien", "quienes", "cual",
    "cuales", "cuanto", "cuanta", "cuantos", "cuantas")
# orden alfabético: el de «fallos»
.BLL_CAMPOS <- c("apertura", "espacio", "falta", "gritos", "mayuscula",
    "minuscula", "ortografia", "pegado", "tilde")

# expresiones (equivalentes a las de Python; \w y \s de Unicode con (*UCP))
.bll_rx <- function(p) paste0(.BLL_UCP, p)
.BLL_RX <- list(
    url = .bll_rx("https?://\\S+|www\\.\\S+"), tag = "<[^>]+>",
    men0 = .bll_rx("^[@#]\\w+"), men = .bll_rx("[@#]\\w+"),
    rt = .bll_rx("\\bRT\\b"),
    # emojis y símbolos que se cuentan (sin los modificadores de tono de piel)
    emo_n = paste0("[\U0001F000-\U0001F3FA\U0001F400-\U0001FAFF\u2600-\u27BF",
                    "\u2B00-\u2BFF]"),
    # emojis y símbolos (como RE_EMO de Python)
    emo = paste0("[\U0001F000-\U0001FAFF\u2190-\u2BFF\u2600-\u27BF\uFE0F\u200D",
                  "\u200B\u00A0]"),
    tok = .bll_rx("(?<![\\w])[^\\W\\d_]+(?:['\u2019][^\\W\\d_]+)?(?![\\w])"),
    frase = .bll_rx("(?<=[.!?\u2026])\\s+|\\n+"),
    pal = .bll_rx("[^\\W\\d_]+"), w = .bll_rx("\\w+"),
    cola_ok = .bll_rx(paste0("[A-Za-z\u00c1\u00c9\u00cd\u00d3\u00da\u00dc",
                              "\u00d1\u00e1\u00e9\u00ed\u00f3\u00fa\u00fc",
                              "\u00f10-9]\\s*$")))

.bll_unescape <- function(x) {
    i <- grepl("&", x, fixed = TRUE)
    if (!any(i)) return(x)
    nombres <- c(amp = "&", lt = "<", gt = ">", quot = "\"", apos = "'",
        nbsp = " ")
    f <- function(s) {
        m <- gregexpr("&(#[0-9]+|#[xX][0-9a-fA-F]+|amp|lt|gt|quot|apos|nbsp);",
            s)[[1]]
        if (m[1] == -1) return(s)
        ent <- regmatches(s, list(m))[[1]]
        rep <- vapply(ent, function(e) {
            k <- substr(e, 2, nchar(e) - 1)
            if (startsWith(k, "#x") || startsWith(k, "#X"))
                intToUtf8(strtoi(substring(k, 3), 16L))
            else if (startsWith(k, "#")) intToUtf8(as.integer(substring(k, 2)))
            else unname(nombres[k])
        }, "")
        regmatches(s, list(m)) <- list(unname(rep))
        s
    }
    x[i] <- vapply(x[i], f, "", USE.NAMES = FALSE)
    x
}

# texto limpio (como limpia() de Python)
.bll_limpia <- function(t) {
    t <- .bll_unescape(t)
    t <- gsub(.BLL_RX$tag, " ", t, perl = TRUE)
    t <- gsub(.BLL_RX$url, " ", t, perl = TRUE)
    t <- sub(.bll_rx("^\\s+"), "", t, perl = TRUE)
    # @mención al principio: marca para no exigir mayúscula inicial
    t <- sub(.BLL_RX$men0, "", t, perl = TRUE)
    t <- gsub(.BLL_RX$men, " ", t, perl = TRUE)
    gsub(.BLL_RX$rt, " ", t, perl = TRUE)
}

# propiedades de Python sobre cadenas de letras
.bll_islower <- function(w) stringi::stri_detect_regex(w, "\\p{Ll}") &
    !stringi::stri_detect_regex(w, "[\\p{Lu}\\p{Lt}]")
.bll_isupper <- function(w) stringi::stri_detect_regex(w, "\\p{Lu}") &
    !stringi::stri_detect_regex(w, "[\\p{Ll}\\p{Lt}]")
.bll_quita <- function(w) chartr("áéíóúü", "aeiouu", w)

# tokens (texto y posición de inicio, 1-based) de una cadena
.bll_tokens <- function(t) {
    m <- gregexpr(.BLL_RX$tok, t, perl = TRUE)[[1]]
    if (m[1] == -1L) return(list(w = character(0), ini = integer(0)))
    list(w = regmatches(t, list(m))[[1]], ini = as.integer(m))
}

# ¿el token que empieza en `ini` está a mitad de frase?  (vectorizado sobre ini)
.bll_a_mitad <- function(t, ini) {
    antes <- sub("[ \"“«'(\\-—]+$", "", substring(t, 1L, ini - 1L), perl = TRUE)
    ult <- substring(antes, nchar(antes))
    nchar(antes) > 0L & !(ult %in% c(".", "!", "?", "…", "¿", "¡", "\n", ":"))
}

.bll_split <- function(t, rx) {
    m <- gregexpr(rx, t, perl = TRUE)
    regmatches(t, m, invert = TRUE)[[1]]
}

# suma y media como sum() de Python 3.12 (suma compensada de Neumaier): la de R
# acumula en long double y difiere en el 4.º decimal en los empates
.bll_suma <- function(v) {
    f <- 0
    cc <- 0
    for (x in v) { t <- f + x
        cc <- cc + (if (abs(f) >= abs(x)) (f - t) + x else (x - t) + f)
        f <- t }
    if (cc != 0 && is.finite(cc)) f + cc else f
}
.bll_media <- function(v) .bll_suma(v) / length(v)

.bll_n <- function(rx, t) { m <- gregexpr(rx, t, perl = TRUE)[[1]]
    if (m[1] == -1L) 0L else length(m) }

#' Léxicos y reglas de uso del lenguaje (modelo/botlab/lenguaje_*)
.bll_reglas <- function(raiz = ".") {
    pesos_f <- file.path(raiz, "modelo/botlab/lenguaje_pesos.csv")
    pesos <- c(O = 0.35, P = 0.20, T = 0.15, M = 0.15, A = 0.15)
    if (file.exists(pesos_f)) {
        l <- readLines(pesos_f, encoding = "UTF-8")[-1]
        l <- l[nzchar(l)]
        p <- strsplit(l, ",", fixed = TRUE)
        pesos <- stats::setNames(vapply(p, function(z) as.numeric(z[2]), 0),
            vapply(p, `[`, "", 1))
    }
    extra <- readLines(file.path(raiz, "modelo/botlab/lenguaje_extra.txt"),
        encoding = "UTF-8")
    extra <- trimws(extra)
    extra <- extra[nzchar(extra) & !startsWith(extra, "#")]
    fa <- utils::read.csv(file.path(raiz, "modelo/botlab/lenguaje_faltas.csv"),
        encoding = "UTF-8", stringsAsFactors = FALSE)
    # sin fichero, las reglas de la v3 y v3.1 quedan apagadas (= v2)
    prm <- c(emojis_max = 0, sin_punt_pal = 0, euskera_min = 0, pegado_ext = 0,
        pegado_grave = 0)
    pf <- file.path(raiz, "modelo/botlab/lenguaje_params.csv")
    if (file.exists(pf)) {
        d <- utils::read.csv(pf, encoding = "UTF-8", stringsAsFactors = FALSE)
        prm[d$clave] <- as.numeric(d$valor) }
    ef <- file.path(raiz, "modelo/botlab/lenguaje_euskera.txt")
    eu <- if (file.exists(ef)) { z <- trimws(readLines(ef, encoding = "UTF-8"))
        z[nzchar(z) & !startsWith(z, "#")] } else character(0)
    list(pesos = pesos, extra = extra, euskera = eu,
        faltas = paste0(.BLL_UCP, "(?i)", fa$patron), faltas_id = fa$id,
        prm = prm)
}

# Puntúa un trozo de mensajes (vector de textos); devuelve una matriz de texto
# con las columnas de salida.
# `comunes`: palabras comunes del corpus; `hs`: diccionarios hunspell (es, en,
# fr); `R`: reglas.
.bll_puntua_trozo <- function(textos, comunes, hs, R) {
    n <- length(textos)
    T0 <- .bll_limpia(textos)
    T0 <- gsub("​", " ", T0, fixed = TRUE)
    T0 <- gsub(.bll_rx("^\\s+|\\s+$"), "", gsub("\r", "", T0, fixed = TRUE),
        perl = TRUE)
    TK <- lapply(T0, .bll_tokens)
    # vocabulario del trozo, comprobado una vez en los tres diccionarios
    lows <- unique(unlist(lapply(TK, function(z) {
        w <- sub("’", "'", z$w, fixed = TRUE)
        w <- w[!substr(w, 1, 1) %in% character(0)]
        stringi::stri_trans_tolower(w)
    })))
    lows <- lows[nchar(lows) >= 2L]
    es0 <- lows %in% R$extra
    chk <- function(d, w) if (length(w))
        hunspell::hunspell_check(w, dict = d) else logical(0)
    es_v <- es0
    es_v[!es0] <- chk(hs$es, lows[!es0])
    en_v <- chk(hs$en, lows)
    fr_v <- chk(hs$fr, lows)
    # variantes con tilde de las no reconocidas sin tilde
    noes <- lows[!es_v & lows == .bll_quita(lows)]
    vars <- lapply(noes, function(w) {
        ch <- strsplit(w, "", fixed = TRUE)[[1]]
        pos <- which(ch %in% c("a", "e", "i", "o", "u"))
        vapply(pos, function(i) { x <- ch
            x[i] <- chartr("aeiou", "áéíóú", x[i])
            paste(x, collapse = "") }, "")
    })
    uv <- unique(unlist(vars))
    uv_es <- stats::setNames(uv %in% R$extra, uv)
    if (length(uv)) { ii <- !uv_es
        uv_es[ii] <- chk(hs$es, uv[ii]) }
    con_tilde <- stats::setNames(vapply(vars, function(v) length(v) > 0L &&
        any(uv_es[v]), NA), noes)
    idx <- stats::setNames(seq_along(lows), lows)
    salida <- matrix("", n, 9L)
    for (k in seq_len(n)) {
        r <- .bll_puntua_uno(T0[k], TK[[k]], comunes, R, idx, es_v, en_v, fr_v,
            con_tilde)
        if (!is.null(r)) salida[k, ] <- r
    }
    salida
}

.bll_puntua_uno <- function(t, tk, comunes, R, idx, es_v, en_v, fr_v,
        con_tilde) {
    palabras <- tk$w
    if (length(palabras) < 3L) return(NULL)
    n_let <- .bll_n(.bll_rx("\\p{L}"), t)
    if (n_let && .bll_n(.bll_rx("(?![\u0001-\u024F])\\p{L}"), t) / n_let > 0.3)
        return(NULL)
    tl <- stringi::stri_trans_tolower(t)
    if (grepl("[çãõ·]", tl, perl = TRUE) ||
            any(stringi::stri_trans_tolower(palabras) %in% .BLL_OTRA))
        return(NULL)
    # euskera (palabras función de modelo/botlab/lenguaje_euskera.txt; las
    # siglas en mayúsculas, como ETA, no cuentan): otra lengua, sin dato
    if (R$prm[["euskera_min"]] > 0 && length(R$euskera)) {
        kw <- stringi::stri_trans_tolower(palabras) %in% R$euskera &
            !stringi::stri_detect_regex(palabras, "^\\p{Lu}{2,}$")
        if (sum(kw) >= 2L &&
                length(unique(stringi::stri_trans_tolower(palabras[kw]))) >=
                2L && sum(kw) / length(palabras) >= R$prm[["euskera_min"]])
            return(NULL)
    }
    fl <- stats::setNames(numeric(length(.BLL_CAMPOS)), .BLL_CAMPOS)

    # ---- tildes y ortografía
    bien <- 0
    mal <- 0
    err <- 0
    cand <- 0
    k_es <- 0
    k_en <- 0
    k_fr <- 0
    w <- sub("’", "'", tk$w, fixed = TRUE)
    low <- stringi::stri_trans_tolower(w)
    ini <- tk$ini
    interr <- low %in% .BLL_INTERR
    if (any(interr)) {
        for (j in which(interr))
            if (grepl(.bll_rx("¿\\s*$"), substr(t, 1L, ini[j] - 1L),
                perl = TRUE)) { mal <- mal + 1
            fl["tilde"] <- fl["tilde"] + 1
            interr[j] <- TRUE } else interr[j] <- FALSE
    }
    # w[0].isupper()
    mayus1 <- stringi::stri_detect_regex(substr(w, 1, 1), "^\\p{Lu}") & !interr
    n1 <- nchar(low) == 1L
    uno <- !interr & !mayus1 & n1
    qkx <- uno & low %in% c("q", "k", "x")
    cand <- cand + sum(qkx)
    err <- err + sum(qkx)
    fl["ortografia"] <- fl["ortografia"] + sum(qkx)
    rest <- !interr & !mayus1 & !n1
    if (any(rest)) {
        lw <- low[rest]
        ii <- unname(idx[lw])
        e <- es_v[ii]
        cand <- cand + length(lw)
        k_es <- sum(e)
        k_en <- sum(en_v[ii])
        k_fr <- sum(fr_v[ii])
        ne <- !e
        err <- err + sum(ne)
        fl["ortografia"] <- fl["ortografia"] + sum(ne)
        sin_t <- lw == .bll_quita(lw)
        ct <- ne & sin_t
        if (any(ct)) { m1 <- sum(con_tilde[lw[ct]])
            mal <- mal + m1
            fl["tilde"] <- fl["tilde"] + m1 }
        bien <- bien + sum(e & !sin_t)
    }
    bien <- bien +
        .bll_n(.bll_rx(paste0("(?i)¿\\s*(?:qué|cómo|cuándo|dónde|quién|",
                               "quiénes|cuál|cuáles|cuánto|cuánta|cuántos|",
                               "cuántas)\\b")), t)
    m <-
        gregexpr(.bll_rx(paste0("(?i)(?<!por )(?<!¿)(?<!¿ )\\bqué ",
            "(todos|todas|con|ya|han|se|los|las|el|la|no|sus|mis|nos|me|",
            "te)\\b")),
            t, perl = TRUE)[[1]]
    if (m[1] != -1L) {
        fin <- as.integer(m) + attr(m, "match.length") - 1L
        for (j in seq_along(fin)) {
            post <- strsplit(substr(t, fin[j] + 1L, fin[j] + 80L), ".",
                fixed = TRUE)[[1]]
            post <- if (length(post)) post[1] else ""
            if (!grepl("?", post, fixed = TRUE) &&
                    !grepl("¿", substr(t, max(1L, as.integer(m)[j] - 40L),
                        as.integer(m)[j] - 1L), fixed = TRUE)) {
                mal <- mal + 1
                fl["tilde"] <- fl["tilde"] + 1
            }
        }
    }
    til <- if (bien + mal > 0) bien / (bien + mal) else NA_real_
    kes <- if (cand) k_es / cand else 0
    ken <- if (cand) k_en / cand else 0
    kfr <- if (cand) k_fr / cand else 0
    if (cand >= 3 && (ken - kes >= 0.2 || kfr - kes >= 0.2)) return(NULL)

    faltas <- sum(vapply(R$faltas, function(rx) grepl(rx, tl, perl = TRUE), NA))
    fl["falta"] <- fl["falta"] + faltas
    err <- err + faltas
    cand_o <- cand + faltas
    ort <- if (cand_o < 3) NA_real_ else max(0, 1 - 3 * err / cand_o)

    # ---- puntuación
    sc <- numeric(0)
    cola <- sub(.bll_rx("\\s+$"), "", gsub(.BLL_RX$emo, "", t, perl = TRUE),
        perl = TRUE)
    if (nzchar(cola)) {
        ult <- substring(cola, nchar(cola))
        if (!grepl(.BLL_RX$cola_ok, ult, perl = TRUE)) sc <- c(sc, 1)
        else if (!grepl(.BLL_RX$emo, substring(t, max(1L, nchar(t) - 2L)),
            perl = TRUE)) sc <- c(sc, 0)
    }
    fr <- .bll_split(t, .BLL_RX$frase)
    largas <- fr[vapply(fr, function(f) .bll_n(.BLL_RX$w, f) >= 12L, NA)]
    if (length(largas))
        sc <- c(sc, .bll_media(as.numeric(grepl("[,;:()—–-]", largas,
            perl = TRUE))))
    sc <- c(sc, if (grepl("[!?]{2,}|\\.{4,}|(?<!\\.)\\.\\.(?!\\.)|,,", t,
        perl = TRUE)) 0 else 1)
    esp <-
        .bll_n(.bll_rx(paste0("(?<=[^\\W\\d_])[ ",
            "\\t]+[!?,;](?![!?\\w])|(?<=[^\\W\\d_])[ \\t]+\\.(?![.\\w])")), t)
    peg <-
        .bll_n(paste0("(?<=[a-záéíóúñ])[,;](?=[A-Za-záéíóúñ])|",
                       "(?<=[a-záéíóúñ])\\.(?=[A-ZÁÉÍÓÚÑ][a-záéíóúñ])"), t)
    sc <- c(sc, if (esp) 0 else 1, if (peg) 0 else 1)
    fl["espacio"] <- fl["espacio"] + esp
    fl["pegado"] <- fl["pegado"] + peg
    P <- .bll_media(sc)

    # ---- mayúsculas
    M <- NA_real_
    if (n_let) {
        sc <- numeric(0)
        inicio_men <- substr(t, 1L, 1L) == ""
        g <- sub("[ ¿¡\"“«'(\\-—]+$", "",
            sub("^[ ¿¡\"“«'(\\-—]+", "", fr, perl = TRUE), perl = TRUE)
        ok <- nzchar(g) & stringi::stri_detect_regex(substr(g, 1, 1), "^\\p{L}")
        if (inicio_men) ok[1] <- FALSE
        frases <- g[ok]
        if (length(frases)) {
            bajas <- sum(.bll_islower(substr(frases, 1, 1)))
            sc <- c(sc, 1 - bajas / length(frases))
            fl["minuscula"] <- fl["minuscula"] + bajas
        }
        pal <- regmatches(t, gregexpr(.BLL_RX$pal, t, perl = TRUE))[[1]]
        pal <- pal[nchar(pal) >= 4L]
        gritos <- length(pal) > 0L && sum(.bll_isupper(pal)) / length(pal) > 0.5
        sc <- c(sc, if (gritos) 0 else 1)
        if (gritos) fl["gritos"] <- fl["gritos"] + 1
        if (!gritos) {
            tw <- tk$w
            ti <- tk$ini
            sel <- nchar(tw) >= 2L & !.bll_islower(tw)
            mal2 <- 0
            if (any(sel)) {
                am <- .bll_a_mitad(t, ti[sel])
                mal2 <- sum(am & stringi::stri_trans_tolower(tw[sel]) %in%
                    comunes)
            }
            tot <- length(tw)
            sc <- c(sc, if (mal2 > 0) max(0, 1 - 3 * mal2 / max(tot, 1)) else 1)
            fl["mayuscula"] <- fl["mayuscula"] + mal2
        }
        M <- .bll_media(sc)
    }

    # ---- apertura
    sc <- numeric(0)
    for (par in list(c("¿", "?"), c("¡", "!"))) {
        nci <- lengths(regmatches(t, gregexpr(par[2], t, fixed = TRUE)))
        if (nci) sc <- c(sc,
            min(1, lengths(regmatches(t, gregexpr(par[1], t, fixed = TRUE))) /
                nci))
    }
    if (length(sc) && min(sc) < 1) fl["apertura"] <- fl["apertura"] + 1
    A <- if (length(sc)) .bll_media(sc) else NA_real_

    cc <- c(O = ort, T = til, P = P, M = M, A = A)
    usa <- !is.na(cc)
    tot <- .bll_suma(R$pesos[names(cc)][usa])
    if (tot == 0) return(NULL)
    s <- .bll_suma(R$pesos[names(cc)][usa] * cc[usa]) / tot
    grave <- sum(fl[.BLL_GRAVES])
    leve <- sum(fl[.BLL_LEVES])
    # un signo pegado ya no se tolera ni a uno cada 25 palabras
    if (R$prm[["pegado_grave"]] > 0) { grave <- grave + fl[["pegado"]]
        leve <- leve - fl[["pegado"]] }
    cuidado <- if (s >= 0.85 && grave == 0 && leve <= length(palabras) %/% 25L)
        1L else 0L
    # exceso de emojis (colofones de corazones incluidos) y mensajes largos
    # sin ninguna puntuación no son «cuidados»
    if (cuidado == 1L && R$prm[["emojis_max"]] > 0 &&
            .bll_n(.BLL_RX$emo_n, t) >= R$prm[["emojis_max"]]) cuidado <- 0L
    if (cuidado == 1L && R$prm[["sin_punt_pal"]] > 0 && length(palabras) >=
            R$prm[["sin_punt_pal"]] &&
            !grepl("[,;:.()!?]", gsub(.BLL_RX$emo_n, "", t, perl = TRUE),
                perl = TRUE)) cuidado <- 0L
    nz <- fl[.BLL_CAMPOS] != 0
    fallos <- paste(sprintf("%s:%d", .BLL_CAMPOS[nz], as.integer(fl[nz])),
        collapse = ",")
    esc <- function(v) if (is.na(v)) "" else sprintf("%.4f", v)
    c(as.character(length(palabras)), sprintf("%.4f", s), as.character(cuidado),
        esc(cc["O"]), esc(cc["T"]), esc(cc["P"]), esc(cc["M"]), esc(cc["A"]),
        fallos)
}

# palabras comunes: casi nunca con mayúscula a mitad de frase (nombres propios,
# siglas, instituciones: sí)
.bll_comunes_trozo <- function(textos) {
    lo <- character(0)
    alt <- character(0)
    for (tx in .bll_limpia(textos)) {
        tk <- .bll_tokens(tx)
        w <- tk$w
        k <- nchar(w) >= 2L
        w <- w[k]
        ini <- tk$ini[k]
        if (!length(w)) next
        b <- .bll_islower(w)
        lo <- c(lo, w[b])
        if (any(!b)) { am <- .bll_a_mitad(tx, ini[!b])
            alt <- c(alt, stringi::stri_trans_tolower(w[!b][am])) }
    }
    list(baja = table(lo), alta = table(alt))
}

# Palabras comunes del corpus: muchas veces en minúscula (≥ 200) y casi nunca en
# mayúscula (< 5 %).
.bll_comunes <- function(textos, nucleos, trozo) {
    g <- split(seq_along(textos), ceiling(seq_along(textos) / trozo))
    cc <- parallel::mclapply(g, function(i) .bll_comunes_trozo(textos[i]),
        mc.cores = nucleos, mc.preschedule = FALSE)
    suma <- function(l) {
        v <- unlist(lapply(unname(l), function(z)
            stats::setNames(as.numeric(z), names(z))))
        tapply(v, names(v), sum) }
    bajas <- suma(lapply(cc, `[[`, "baja"))
    altas <- suma(lapply(cc, `[[`, "alta"))
    a <- altas[names(bajas)]
    a[is.na(a)] <- 0
    sort(names(bajas)[bajas >= 200 & a / (bajas + a) < 0.05], method = "radix")
}

#' Uso del lenguaje de cada mensaje (SOCIAL-LAB, regla:lenguaje-v3.2). Escribe
#' `salida` y `comunes.txt` junto a ella.
#' @param salida ruta del TSV; por defecto data/botlab/lenguaje/mensajes.tsv
#' @param nucleos procesos paralelos (mclapply)
#' @param cache usar la caché de puntuación (cache_lenguaje.rds junto a
#' `salida`)
#' @param filas data.frame opcional (red, id, autor, texto) en vez de leer la
#' base (para pruebas)
#' @export
botlab_lenguaje <- function(salida = "data/botlab/lenguaje/mensajes.tsv",
        nucleos = max(1L, min(12L, parallel::detectCores() - 4L)),
        filas = NULL, raiz = ".", trozo = 4000L, cache = TRUE) {
    t0 <- Sys.time()
    dir.create(dirname(salida), showWarnings = FALSE, recursive = TRUE)
    de_base <- is.null(filas)
    if (de_base) {
        con <- db_conectar(file.path(raiz, "data/realidad.sqlite"),
            solo_lectura = TRUE)
        on.exit(DBI::dbDisconnect(con), add = TRUE)
        DBI::dbExecute(con, "PRAGMA busy_timeout = 120000")
        yt <- DBI::dbGetQuery(con,
            paste0("SELECT id, autor_yt AS autor, texto FROM yt_comentario ",
                "WHERE autor_yt IS NOT NULL AND desaparecido_en IS NULL AND ",
                "texto ",
                "IS NOT NULL"))
        x <- DBI::dbGetQuery(con,
            paste0("SELECT p.uri_red AS id, r.id_red AS autor, p.texto FROM ",
                "publicacion p JOIN perfil_red r ON r.red = 'x' AND r.usuario ",
                "= ",
                "p.autor_red WHERE p.red = 'x' AND p.texto IS NOT NULL"))
        filas <- rbind(cbind(red = rep("youtube", nrow(yt)), yt),
            cbind(red = rep("x", nrow(x)), x))
    }
    Encoding(filas$texto) <- "UTF-8"
    message(sprintf("lenguaje: %d mensajes (%.0f s)", nrow(filas),
        as.numeric(Sys.time() - t0, units = "secs")))
    R <- .bll_reglas(raiz)
    hs <- list(es = hunspell::dictionary("/usr/share/hunspell/es_ES"),
        en = hunspell::dictionary("/usr/share/hunspell/en_US"),
        fr = hunspell::dictionary("/usr/share/hunspell/fr_FR"))
    # 1) palabras comunes: se calculan una vez al mes y se guardan en
    #    comunes_AAAA-MM.txt. Si cambiaran en cada
    # pasada, la caché de la puntuación (paso 2) se descartaría siempre. Con
    # `filas` de prueba se calculan siempre.
    f_mes <- file.path(dirname(salida),
        paste0("comunes_", format(Sys.Date(), "%Y-%m"), ".txt"))
    if (de_base && file.exists(f_mes))
        comunes <- readLines(f_mes, encoding = "UTF-8")
    else comunes <- .bll_comunes(filas$texto, nucleos, trozo)
    if (de_base) writeLines(comunes, f_mes, useBytes = TRUE)
    writeLines(comunes, file.path(dirname(salida), "comunes.txt"),
        useBytes = TRUE)
    message(sprintf("lenguaje: %d comunes (%.0f s)", length(comunes),
        as.numeric(Sys.time() - t0, units = "secs")))
    # 2) puntuación, con caché: solo se puntúa lo nuevo o cambiado.
    #    La clave de la caché reúne comunes.txt, las reglas
    # (modelo/botlab/lenguaje_*), los diccionarios hunspell y el código de las
    # funciones .bll_*: si algo cambia, se descarta entera.
    # Las palabras comunes (paso 1) se recalculan siempre sobre todo el corpus.
    # Sin caché o con cache = FALSE, igual que antes.
    cache_f <- file.path(dirname(salida), "cache_lenguaje.rds")
    clave <- NULL
    hit <- NULL
    if (isTRUE(cache)) {
        rf <- c(Sys.glob(file.path(raiz, "modelo/botlab/lenguaje_*")),
            Sys.glob("/usr/share/hunspell/*_*.dic"),
            Sys.glob("/usr/share/hunspell/*_*.aff"))
        fn <- mget(grep("^\\.(bll|BLL)_",
            ls(environment(botlab_lenguaje), all.names = TRUE), value = TRUE),
            envir = environment(botlab_lenguaje))
        clave <- digest::digest(list(comunes, unname(tools::md5sum(rf)),
            basename(rf),
            lapply(fn[order(names(fn))], function(f) if (is.function(f))
                deparse(f) else f)))
        hk <- paste(filas$red, filas$id, openssl::md5(enc2utf8(filas$texto)),
            sep = "\t")
        ca <- if (file.exists(cache_f))
            tryCatch(readRDS(cache_f), error = function(e) NULL) else NULL
        if (!is.null(ca) && identical(ca$clave, clave))
            hit <- match(hk,
                ca$k) else message("lenguaje: caché invalidada o ausente")
    }
    m <- matrix("", nrow(filas), 9L)
    falta <- if (is.null(hit)) seq_len(nrow(filas)) else which(is.na(hit))
    if (!is.null(hit)) { ok <- !is.na(hit)
        if (any(ok)) m[ok, ] <- ca$m[hit[ok], , drop = FALSE] }
    message(sprintf("lenguaje: a puntuar %d de %d (%.0f s)", length(falta),
        nrow(filas), as.numeric(Sys.time() - t0, units = "secs")))
    if (length(falta)) {
        g2 <- split(falta, ceiling(seq_along(falta) / trozo))
        res <- parallel::mclapply(g2, function(i)
            .bll_puntua_trozo(filas$texto[i], comunes, hs, R),
            mc.cores = nucleos, mc.preschedule = FALSE)
        err <- vapply(res, inherits, NA, "try-error")
        if (any(err))
            stop("lenguaje: fallaron trozos: ",
                paste(which(err), collapse = ","))
        m[falta, ] <- do.call(rbind, res)
    }
    if (!is.null(clave)) {
        saveRDS(list(clave = clave, k = hk, m = m), paste0(cache_f, ".tmp"))
        file.rename(paste0(cache_f, ".tmp"), cache_f) }
    puntuados <- sum(m[, 2] != "")
    out <- cbind(as.character(filas$id), as.character(filas$autor), filas$red,
        m)
    tmp <- paste0(salida, ".tmp")
    con_o <- file(tmp, "wb")
    writeLines(paste0("mensaje_id\tautor\tred\tpalabras\tscore\tcuidado\tO\tT",
                       "\tP\tM\tA\tfallos"), con_o, useBytes = TRUE)
    writeLines(do.call(paste,
        c(as.data.frame(out, stringsAsFactors = FALSE), sep = "\t")), con_o,
        useBytes = TRUE)
    close(con_o)
    file.rename(tmp, salida)
    message(sprintf("mensajes con puntuación: %d comunes: %d -> %s (%.0f s)",
        puntuados, length(comunes), salida,
        as.numeric(Sys.time() - t0, units = "secs")))
    invisible(salida)
}
