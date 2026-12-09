# =============================================================================
# contraste_ipv_acumulado.R  —  «la vivienda ha subido un X %» y «el alquiler
# un Y %» desde una base (regla:ipv-acumulado-v1)
#
# Mismo esquema que contraste_ipc_acumulado() (R/contraste_acumulado.R), con
# las series de vivienda del INE ya conectadas y archivadas con sha256:
#
#  * Compra: IPV, índice general nacional trimestral (tabla 79563, ine_ipv).
#    Con «nueva» o «segunda mano», esa serie.
#  * Alquiler: IPVA, índice total nacional anual (tabla 59056, ine_ipva).
#
# Periodo de la frase (.ac_periodo(): «desde 2018», «en los últimos cinco
# años», «desde que gobierna Sánchez»; además «con Sánchez» y «con este
# Gobierno»): se acumula desde los trimestres (o años) que caen en esa base y
# hasta el último dato publicado en la fecha de emisión (IPV: 70 días tras
# cerrar el trimestre; IPVA: el último año cerrado publicado). Sin periodo
# («ha subido un 74 %»): se prueban los inicios naturales de
# modelo/contraste/inicios_naturales.csv (Gobierno actual, legislatura, crisis
# de 2021), y solo con cifras de 15 % o más (por debajo suele ser una variación
# anual).
#
# Tolerancia (criterio común, R/contraste_tolerancia.R): cifra ±5 %, ±10 % con
# «casi / unos / en torno a»; «más de / menos de»: desigualdad. Se compara con
# la base más cercana a la cifra dicha.
#
# Estados: coincide si alguna base cuadra; no_coincide si ninguna cuadra y la
# serie llega hasta la fecha; con el IPVA, que solo llega al último año
# cerrado, si aun repitiendo el mayor aumento anual de la serie no se llegaría
# a la cifra, no_coincide; si cabría, sin_dato_oficial.
#
# Siempre en relativo y en el tiempo (regla:relativo-v1): la nota da el cambio
# real frente al IPC general del mismo periodo (INE, tabla 24077), frente al
# coste salarial (ETCL) y marca el pico de 2007-2008 y el valle posterior si la
# base cae en ellos.
# Modo seco: options(realidad.cd_seco = TRUE) no escribe nada.
# =============================================================================

.IA_VERSION <- "ipv-acumulado-v2"

# Índices del IPV por tipo: vectores con nombre «AAAAT#» (trimestre)
.ia_ipv <- function(con) {
    d <- .of_doc(
        con, "INE", "https://www.ine.es/jaxiT3/files/t/es/csv_bdsc/79563.csv",
        paste0(
            "INE, IPV: índices por comunidades autónomas, general, vivienda ",
            "nueva y de segunda mano (tabla 79563)"
        ),
        "Índice de precios de vivienda (IPV)", "csv",
        "https://www.ine.es/jaxiT3/Tabla.htm?t=79563"
    )
    t <- utils::read.csv2(
        .of_ruta(con, d), encoding = "UTF-8", stringsAsFactors = FALSE,
        check.names = FALSE, colClasses = "character"
    )
    t <- t[t[[1]] == "Nacional" & t[[4]] == "Índice", ]
    t$v <- as.numeric(sub(",", ".", t[[6]]))
    k <- c(
        general = "General", nueva = "Vivienda nueva",
        usada = "Vivienda segunda mano"
    )
    list(
        doc = d,
        s = lapply(k, function(z) {
            u <- t[t[[3]] == z, ]
            u <- u[!is.na(u$v), ]
            stats::setNames(u$v, u[[5]])
        })
    )
}

# «2018T1» ↔ índice absoluto de trimestre y mes en que cierra
.ia_qi <- function(t) as.integer(substr(t, 1, 4)) * 4L +
    as.integer(substr(t, 6, 6)) - 1L
.ia_q_txt <- function(qi) sprintf("%dT%d", qi %/% 4L, qi %% 4L + 1L)
.ia_q_fin <- function(qi) .ac_ym(qi %/% 4L, (qi %% 4L + 1L) * 3L)
.ia_q_trim <- function(qi) sprintf("%dT de %d", qi %% 4L + 1L, qi %/% 4L)

# último trimestre publicado en la fecha de emisión (70 días tras cerrar)
.ia_ultimo <- function(emision, qs) {
    e <- as.Date(emision)
    fin <- as.Date(sprintf(
        "%d-%02d-01", qs %/% 4L, (qs %% 4L + 1L) * 3L
    )) + 31
    fin <- as.Date(format(fin, "%Y-%m-01")) - 1 + 70
    ok <- qs[fin <= e]
    if (length(ok)) max(ok) else NA_integer_
}

# IPC general del mismo periodo: media de los tres meses del trimestre
.ia_ipc_q <- function(gen, qi) {
    m <- .ia_q_fin(qi) - 0:2
    v <- gen[as.character(m)]
    if (anyNA(v)) NA_real_ else mean(v)
}

.IA_CON <- paste0(
    "(*UCP)(con (el se[ñn]or |el presidente |don |pedro )?s[áa]nchez|con este ",
    "gobierno|con el gobierno actual|en estos a[ñn]os de gobierno)"
)
.IA_COMPRA <- paste0(
    "(*UCP)(precios? de (la )?(vivienda|compra)|vivienda en compra|compra de ",
    "(una )?vivienda|(la )?vivienda (se ha |ha )?(encarecido|subido|aumentado)",
    "|subir la vivienda|encarecer la vivienda|comprar (una )?vivienda)"
)
.IA_FUERA <- paste0(
    "(*UCP)(", .CD_CIUDAD, "|catalu|madrid|andaluc|galicia|euskadi|canarias|",
    "baleares|ley estatal|ley de vivienda|ciudades|comunidad|hipotec|salari|",
    "sueldo|inflaci|ipc\\b|metro cuadrado|euros|en lo que va|este a[ñn]o|",
    "[úu]ltimo a[ñn]o|interanual|mensual|octubre|noviembre|trimestre|idealista",
    "|fotocasa|seg[úu]n |tecnocasa|observatorio|locales?|comercial|oferta|",
    "portales|empresa|edificio|inquilin|cuota|renovaci|bonificaci|vitalicia|",
    "garant|desahuci|en un alquiler|un alquiler de|a (esta|esa|una) ",
    "persona|se le |se lo |te lo |te suben|",
    "voy a |vamos a |van a |va a |doble|triple|mitad|veces|m[áa]s que|",
    "menos que|tantos|y pico)"
)
.IA_VERBO <- paste0(
    "(*UCP)((ha|han|se ha|se han|hemos|haya|hayan) (subido|aumentado|",
    "encarecido|disparado|crecido|incrementado)|\\b(sube|suben|subi[óo]|",
    "subieron|se dispara|se disparan|se dispar[óo])\\b|(subir|encarecer) la ",
    "vivienda|\\b(subida|encarecimiento|aumento|incremento) (de|del)\\b)"
)

# Candidatos de base (índices de trimestre) para una ventana de meses lo..hi
.ia_bases <- function(lo, hi, qs) {
    e <- vapply(qs, .ia_q_fin, 0L)
    qs[e >= lo - 2L & e <= hi + 1L]
}

#' Contrastar «la vivienda ha subido un X %» y «el alquiler un Y %» con el INE
#'
#' Ver cabecera de `R/contraste_ipv_acumulado.R`. Escribe `coincide`,
#' `no_coincide` y `sin_dato_oficial` con autor `regla:ipv-acumulado-v1`.
#' @param aplicar escribir en la base (si no, solo devuelve los contrastes)
#' @export
contraste_ipv_acumulado <- function(con, autor = "regla:ipv-acumulado-v2",
                                    aplicar = TRUE) {
    seco <- isTRUE(getOption("realidad.cd_seco", FALSE)) || !aplicar
    ip <- .ia_ipv(con)
    va <- .cd_ine(
        con, 59056, 15,
        "INE, IPVA: índices nacionales y por comunidades (tabla 59056)",
        "Alquiler (INE IPVA)"
    )
    ia <- va$s[["IPVA4962"]]
    ia <- stats::setNames(ia$valor, ia$anyo)
    ia <- ia[!is.na(ia)]
    ia <- ia[order(as.integer(names(ia)))]
    S <- .ac_series(con)
    sha <- function(doc) .ee_sha(con, doc)
    .mk_reset(con, autor)
    a <- .mk_cand(con, "(vivienda|alquiler|comprar|compra de)")
    a <- a[nchar(a$literal) <= 450, ]
    n <- c(coincide = 0L, no_coincide = 0L, sin_dato_oficial = 0L,
           sin_regla = 0L)
    ej <- list()
    es <- function(x, d = 1) .ee_es(x, d)
    for (k in seq_len(nrow(a))) {
        x <- tolower(a$literal[k])
        em <- a$emision[k]
        sr <- function() n[["sin_regla"]] <<- n[["sin_regla"]] + 1L
        # v2: no es el índice de precios del mercado, sino un caso («alguien
        # que ha heredado», alquiler de temporada), «el mismo periodo» sin
        # periodo dicho o alquiler y compra a la vez en una sola cifra
        if (grepl(paste0("alguien|heredad|jubilad|fraudulent|temporada|",
                "mismo per[ií]odo|alquiler o|(de la |la )?compra o|",
                "alquileres o"), x, perl = TRUE) ||
            .cd_fut(x) || grepl(.IA_FUERA, x, perl = TRUE) ||
            grepl(.CD_NEG, x, perl = TRUE) ||
            !grepl(.IA_VERBO, x, perl = TRUE)) {
            sr()
            next
        }
        # ---- qué se dice: (compra, alquiler) con su cifra
        par <- regmatches(x, regexec(paste0(
            "(*UCP)(?:vivienda|compra|precios?)[^%]{0,120}?(\\d+(?:,\\d+)?)",
            "\\s*(?:%|por ciento)\\s+y\\s+(?:en\\s+|el\\s+|los\\s+)*",
            "(?:precios?\\s+(?:del\\s+)?)?alquiler(?:es)?[^%]{0,60}?",
            "(\\d+(?:,\\d+)?)\\s*(?:%|por ciento)"
        ), x, perl = TRUE))[[1]]
        pc <- .cd_pcts(x)
        dichos <- list()
        if (length(par) == 3) {
            dichos <- list(
                list(tema = "compra", cif = par[2], v = .cd_num(par[2])),
                list(tema = "alquiler", cif = par[3], v = .cd_num(par[3]))
            )
        } else if (length(pc) == 1) {
            alq <- grepl("alquiler", x)
            cmp <- grepl(.IA_COMPRA, x, perl = TRUE)
            pt <- regexpr(if (alq) "alquiler" else .IA_COMPRA, x, perl = TRUE)
            pp <- regexpr("\\d[\\d.,]*\\s*(%|por ciento)", x, perl = TRUE)
            if (alq == cmp || abs(pt[1] - pp[1]) > 100) {
                sr()
                next
            }
            dichos <- list(list(
                tema = if (alq) "alquiler" else "compra",
                cif = pc[[1]]$cif, v = pc[[1]]$v
            ))
        } else {
            sr()
            next
        }
        if (any(vapply(dichos, function(z) is.na(z$v) || z$v < 15, TRUE)) ||
            (any(vapply(dichos, function(z) z$tema == "compra", TRUE)) &&
                !grepl(.IA_COMPRA, x, perl = TRUE) && length(par) != 3)) {
            sr()
            next
        }
        # ---- periodo
        qs <- .ia_ultimo(em, .ia_qi(names(ip$s$general)))
        if (is.na(qs) || qs < .ia_qi("2015T1")) {
            sr()
            next
        }
        fin <- .ia_q_fin(qs)
        per <- if (grepl(.IA_CON, x, perl = TRUE)) list(
            lo = .ac_ym(2018, 5), hi = .ac_ym(2018, 5),
            etq = "desde el inicio del Gobierno (junio de 2018)"
        ) else .ac_periodo(x, fin)
        # «en esta legislatura»: sin fecha exacta, se prueban los inicios
        # naturales (Gobierno de 2018 y legislatura de 2023)
        if (is.logical(per) && length(per) == 1 && is.na(per) &&
            grepl("(*UCP)legislatura|mandato", x, perl = TRUE) &&
            !grepl("(*UCP)desde|a[ñn]os", x, perl = TRUE)) per <- NULL
        if (is.logical(per) && length(per) == 1 && is.na(per)) {
            sr()
            next
        }
        ini <- NULL
        if (is.null(per)) {
            ini <- .ac_inicios(em, fin)
            if (!nrow(ini)) {
                sr()
                next
            }
        }
        # ---- cada cifra frente a su serie
        res <- list()
        completo <- TRUE
        for (z in dichos) {
            tipo <- if (z$tema == "compra" && grepl("segunda mano|usada", x))
                "usada" else if (z$tema == "compra" && grepl("nueva", x))
                    "nueva" else "general"
            if (z$tema == "compra") {
                idx <- ip$s[[tipo]]
                qn <- .ia_qi(names(idx))
                fin_q <- qs
                if (!(fin_q %in% qn)) {
                    completo <- FALSE
                    break
                }
                bl <- if (is.null(per)) lapply(
                    seq_len(nrow(ini)),
                    function(i) list(
                        et = ini$etiqueta[i],
                        qs = .ia_bases(ini$base[i], ini$base[i], qn)
                    )
                ) else list(list(et = per$etq, qs = .ia_bases(
                    per$lo, per$hi, qn)))
                bl <- Filter(function(b) length(b$qs) > 0, bl)
                if (!length(bl)) {
                    completo <- FALSE
                    break
                }
                cand <- do.call(rbind, lapply(bl, function(b) data.frame(
                    et = b$et, q = b$qs,
                    o = vapply(b$qs, function(q) 100 * (
                        idx[[.ia_q_txt(fin_q)]] / idx[[.ia_q_txt(q)]] - 1), 0),
                    stringsAsFactors = FALSE
                )))
                cand$dif <- abs(cand$o - z$v)
                m <- cand[which.min(cand$dif), ]
                cmp <- tolerancia_comparar(z$v, m$o, x, tolerancia_pos(x, z$v))
                if (is.null(per) && !cmp$ok) {
                    # sin periodo: si otra base cualquiera cuadra, no se sabe
                    todas <- vapply(qn[qn >= .ia_qi("2015T1") & qn < fin_q],
                        function(q) 100 * (idx[[.ia_q_txt(fin_q)]] /
                            idx[[.ia_q_txt(q)]] - 1), 0)
                    if (any(vapply(todas, function(o)
                        tolerancia_comparar(z$v, o, x,
                            tolerancia_pos(x, z$v))$ok, NA))) {
                        completo <- FALSE
                        break
                    }
                }
                bq <- m$q
                # relativo y en el tiempo
                ipc_b <- .ia_ipc_q(S$general, bq)
                ipc_f <- .ia_ipc_q(S$general, fin_q)
                ipc <- if (anyNA(c(ipc_b, ipc_f))) NA_real_ else
                    100 * (ipc_f / ipc_b - 1)
                real <- if (is.na(ipc)) NA_real_ else
                    100 * ((1 + m$o / 100) / (1 + ipc / 100) - 1)
                sal_b <- .ac_sal(S$salario, .ia_q_fin(bq))
                sal_f <- .ac_sal(S$salario, .ia_q_fin(fin_q))
                sal <- if (anyNA(c(sal_b, sal_f))) NA_real_ else
                    100 * (sal_f / sal_b - 1)
                e8 <- names(idx)[as.integer(substr(names(idx), 1, 4)) <= 2012]
                pico <- e8[which.max(idx[e8])]
                valle <- names(idx)[
                    as.integer(substr(names(idx), 1, 4)) >= 2012 &
                        as.integer(substr(names(idx), 1, 4)) <= 2016
                ]
                valle <- valle[which.min(idx[valle])]
                cerca <- function(t) abs(.ia_qi(t) - bq) <= 4L
                marca <- if (cerca(pico)) sprintf(
                    paste0(
                        "ojo: la base cae en el pico de la burbuja (%s)"
                    ), pico
                ) else if (cerca(valle)) sprintf(
                    "ojo: la base cae en el valle posterior a la crisis (%s)",
                    valle
                ) else sprintf(
                    paste0(
                        "la base no cae en el pico de 2008 (%s) ni en el ",
                        "valle posterior (%s)"
                    ), pico, valle
                )
                tx <- sprintf(
                    paste0(
                        "Compra: el IPV (INE, tabla 79563: %s) pasa de %s ",
                        "(%s) a %s (%s), un %s %% más (base %s: %s); la frase ",
                        "dice %s %%. Margen %s. En relativo: el IPC general ",
                        "sube %s %% en el mismo periodo, así que en términos ",
                        "reales son %s %%%s; %s."
                    ),
                    sha(ip$doc), es(idx[[.ia_q_txt(bq)]], 2),
                    .ia_q_trim(bq), es(idx[[.ia_q_txt(fin_q)]], 2),
                    .ia_q_trim(fin_q), es(m$o), m$et, .ia_q_trim(bq), z$cif,
                    cmp$motivo, if (is.na(ipc)) "—" else es(ipc),
                    if (is.na(real)) "—" else es(real),
                    if (is.na(sal)) "" else sprintf(
                        "; el coste salarial por trabajador sube %s %%",
                        es(sal)), marca
                )
                res[[length(res) + 1]] <- list(
                    tema = "compra", ok = cmp$ok, o = m$o, tx = tx,
                    doc = ip$doc, serie = "ine_ipv", z = z,
                    per = sprintf("%s-%s", .ia_q_txt(bq), .ia_q_txt(fin_q)),
                    real = real, ini = idx[[.ia_q_txt(bq)]],
                    fin = idx[[.ia_q_txt(fin_q)]], mot = cmp$motivo
                )
            } else {
                ye <- as.integer(substr(em, 1, 4))
                yn <- as.integer(names(ia))
                Y <- max(yn[yn <= ye - 1L])
                yb <- if (is.null(per)) unique(unlist(lapply(
                    seq_len(nrow(ini)), function(i) ini$base[i] %/% 12L
                ))) else unique((per$lo %/% 12L):(per$hi %/% 12L))
                yb <- yb[yb %in% yn & yb < Y]
                if (!length(yb)) {
                    completo <- FALSE
                    break
                }
                o <- vapply(yb, function(y) 100 * (
                    ia[[as.character(Y)]] / ia[[as.character(y)]] - 1), 0)
                j <- which.min(abs(o - z$v))
                cmp <- tolerancia_comparar(z$v, o[j], x, tolerancia_pos(x, z$v))
                if (is.null(per) && !cmp$ok) {
                    ot <- vapply(yn[yn >= 2015 & yn < Y], function(y) 100 * (
                        ia[[as.character(Y)]] / ia[[as.character(y)]] - 1), 0)
                    if (any(vapply(ot, function(q)
                        tolerancia_comparar(z$v, q, x,
                            tolerancia_pos(x, z$v))$ok, NA))) {
                        completo <- FALSE
                        break
                    }
                }
                yoy <- 100 * (ia[-1] / ia[-length(ia)] - 1)
                mx <- max(yoy)
                falta <- ye - 1L - Y
                tope <- 100 * (
                    ia[[as.character(Y)]] * (1 + mx / 100)^falta /
                        ia[[as.character(min(yb))]] - 1)
                estado_a <- if (cmp$ok) "coincide" else if (
                    falta == 0 || tope * (1 + tolerancia_rel(z$v, x)) < z$v
                ) "no_coincide" else "sin_dato_oficial"
                ipc_b <- mean(S$general[as.character(
                    .ac_ym(yb[j], 1):.ac_ym(yb[j], 12))])
                ipc_f <- mean(S$general[as.character(
                    .ac_ym(Y, 1):.ac_ym(Y, 12))])
                ipc <- 100 * (ipc_f / ipc_b - 1)
                real <- 100 * ((1 + o[j] / 100) / (1 + ipc / 100) - 1)
                tx <- sprintf(
                    paste0(
                        "Alquiler: el IPVA (INE, tabla 59056: %s) pasa de ",
                        "%s (media de %d) a %s (media de %d): %s %% (la frase ",
                        "dice %s %%; margen %s). El IPVA llega hasta %d: %s. ",
                        "En relativo: el IPC general sube %s %% entre esas ",
                        "medias anuales, así que en términos reales son %s ",
                        "%%; el mayor aumento anual de la serie es del %s ",
                        "%%."
                    ),
                    sha(va$doc), es(ia[[as.character(yb[j])]], 2), yb[j],
                    es(ia[[as.character(Y)]], 2), Y, es(o[j]), z$cif,
                    cmp$motivo, Y,
                    if (falta == 0) "cubre el periodo dicho" else sprintf(
                        paste0(
                            "faltan %d año(s) aún sin publicar; repitiendo el ",
                            "mayor aumento anual hasta %d se llegaría como ",
                            "mucho a %s %%"
                        ), falta, ye - 1L, es(tope)),
                    es(ipc), es(real), es(mx)
                )
                res[[length(res) + 1]] <- list(
                    tema = "alquiler", ok = identical(estado_a, "coincide"),
                    estado = estado_a, o = o[j], tx = tx, doc = va$doc,
                    serie = "ine_ipva", z = z,
                    per = sprintf("%d-%d", yb[j], Y), real = real,
                    ini = ia[[as.character(yb[j])]],
                    fin = ia[[as.character(Y)]], mot = cmp$motivo
                )
            }
        }
        if (!completo || !length(res)) {
            sr()
            next
        }
        est <- vapply(res, function(r) r$estado %||% if (r$ok) "coincide"
                      else "no_coincide", "")
        estado <- if (all(est == "coincide")) "coincide" else if (
            any(est == "no_coincide")) "no_coincide" else "sin_dato_oficial"
        nota <- sprintf(
            "Porque %s Regla %s, sin verificar por una persona.",
            paste(vapply(res, function(r) r$tx, ""), collapse = " "),
            .IA_VERSION
        )
        nota <- sub("^Porque (\\w)", "Porque \\L\\1", nota, perl = TRUE)
        filas <- lapply(seq_along(res), function(i) {
            r <- res[[i]]
            list(
                cifra_dicha = paste0(r$z$cif, " %"), valor_dicho = r$z$v,
                unidad = "%", magnitud = paste(
                    "subida acumulada del precio de la vivienda en", r$tema),
                periodo = r$per, serie = r$serie,
                medida = if (r$tema == "compra")
                    "INE, IPV general (índice trimestral)" else
                        "INE, IPVA total (índice anual)",
                valor_oficial = round(r$o, 2), valor_inicio = r$ini,
                valor_fin = r$fin, constantes_pct = round(r$real, 1),
                veredicto = if (est[i] == "sin_dato_oficial") "sin_dato" else
                    est[i], seguridad = "media", porque = r$mot,
                documento_id = r$doc
            )
        })
        if (!seco) afirmacion_contrastar(
            con, a$id[k], estado, res[[1]]$doc, nota, autor = autor,
            cifras = filas
        )
        n[[estado]] <- n[[estado]] + 1L
        ej[[length(ej) + 1]] <- data.frame(
            id = a$id[k], estado = estado, literal = a$literal[k], nota = nota
        )
    }
    message(sprintf(
        paste0(
            "Vivienda acumulada (IPV/IPVA): %d frases · %d coinciden · %d no ",
            "coinciden · %d sin dato oficial · %d sin regla"
        ),
        nrow(a), n[["coincide"]], n[["no_coincide"]],
        n[["sin_dato_oficial"]], n[["sin_regla"]]
    ))
    invisible(structure(n, ejemplos = do.call(rbind, ej)))
}
