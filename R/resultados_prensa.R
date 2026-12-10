# resultados_prensa.R — Composición de prensa de los resultados electorales
# (regla:resultados-prensa-v1; asistente:claude, sin verificar). Mientras el
# Ministerio del Interior no publique sus datos abiertos (su web, tras
# Cloudflare, no se sortea), la vista RESULTADOS se compone con lo que
# publican medios de grupos editoriales distintos, en formas que permiten
# leerlas de manera automática: un JSON público que carga su propia página o
# una tabla HTML. Una cifra se publica solo si coinciden al menos tres medios
# de grupos distintos (escaños y votos, exactos; porcentajes, dentro del
# redondeo); si no, queda sin dato con el motivo.
#
# Reglas y medios: modelo/hechos/resultados_prensa_{reglas,medios,
# candidaturas,circunscripciones}.csv. Capturas con sha256:
# fuentes/RESULTADOS_PRENSA/<medio>/ y su registro_fuentes.csv (solo se
# archiva lo que cambia). Estado intermedio: data/resultados_prensa/.
#
# Red: R/fuentes_red.R (robots.txt, pausa, tope diario, User-Agent del
# proyecto, bloqueos → «solo a mano»). Sin cookies ni navegadores.

.RP_RAIZ <- "fuentes/RESULTADOS_PRENSA/"
.RP_DATOS <- "data/resultados_prensa"

.rp_csv <- function(f) .mitin_leer(f)

.rp_reglas <- function() {
    r <- .rp_csv("resultados_prensa_reglas.csv")
    stats::setNames(r$valor, r$clave)
}

.rp_num <- function(x) suppressWarnings(as.numeric(x))

# Texto con miles «.» y decimal «,» → número
.rp_es <- function(x) {
    x <- gsub("[^0-9,.-]", "", x)
    .rp_num(sub(",", ".", gsub(".", "", x, fixed = TRUE), fixed = TRUE))
}
.rp_dec <- function(x) {
    m <- regmatches(x, regexpr("[,.][0-9]+", x))
    if (!length(m)) 0L else nchar(m) - 1L
}
.rp_norm <- function(x)
    gsub("[^a-z0-9]+", "", tolower(iconv(x, to = "ASCII//TRANSLIT")))

# --- Candidaturas: alias normalizados por medio -------------------------------
.rp_alias <- function(cand, col) {
    a <- lapply(seq_len(nrow(cand)), function(i) {
        v <- strsplit(cand[[col]][i], ";", fixed = TRUE)[[1]]
        if (length(v)) stats::setNames(rep(cand$clave[i], length(v)),
            .rp_norm(v)) else NULL
    })
    unlist(a)
}

# Data frame normalizado de una fuente: clave, votos, pct, dec, escanos
.rp_df <- function(clave, votos, pct, dec, escanos) {
    data.frame(clave = unname(clave), votos = unname(votos),
        pct = unname(pct), dec = unname(dec), escanos = unname(escanos),
        stringsAsFactors = FALSE)
}

# Candidaturas compuestas (PP + UPN-PP): se suman votos y escaños de los
# componentes que da la fuente (UPN-PP solo concurre en Navarra); el
# porcentaje no se deriva
.rp_compuestos <- function(df, cand) {
    for (i in which(nzchar(cand$compuesto))) {
        k <- cand$clave[i]
        if (k %in% df$clave) next
        comp <- strsplit(cand$compuesto[i], ";", fixed = TRUE)[[1]]
        if (!any(comp %in% df$clave)) next
        s <- df[df$clave %in% comp, , drop = FALSE]
        if (all(is.na(s$votos))) next
        df <- rbind(df, .rp_df(k, sum(s$votos, na.rm = TRUE), NA_real_, 0L,
            sum(s$escanos, na.rm = TRUE)))
    }
    df
}

# --- Lectores (uno por tipo de fuente) --------------------------------------
# Todos devuelven list(cab = list(...), partidos = df) o NULL si el cuerpo no
# es lo esperado. cab: censo, votantes, blancos, nulos, escanos_total y
# escrutado = c(valor, decimales).

# JSON de Unidad Editorial (El Mundo): total y circunscripciones
.rp_lee_ue <- function(txt, cand) {
    d <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE),
        error = function(e) NULL)
    if (is.null(d$partidos) || is.null(d$censo)) return(NULL)
    ids <- stats::setNames(cand$clave, cand$id_ue)
    ids <- ids[nzchar(names(ids))]
    leer <- function(o) {
        p <- o$partidos
        k <- ids[vapply(p, function(x) x$id, "")]
        ok <- !is.na(k)
        .rp_df(unname(k[ok]),
            vapply(p[ok], function(x) .rp_num(x$votos), 0),
            vapply(p[ok], function(x) .rp_num(x$porcentaje_votos), 0),
            2L, vapply(p[ok], function(x) .rp_num(x$diputados), 0))
    }
    cab <- function(o) list(censo = o$censo, votantes = o$total_votantes,
        blancos = o$votos_blanco, nulos = o$votos_nulos,
        escanos_total = o$diputados,
        escrutado = c(.rp_num(o$porcentaje_censo_escrutado), 2))
    circ <- lapply(d$circunscripciones, function(o)
        list(cab = cab(o), partidos = leer(o), nombre = o$name))
    names(circ) <- vapply(d$circunscripciones, function(o) o$prov_code, "")
    list(cab = cab(d), partidos = leer(d), circ = circ,
        fuente_ts = d$last_update)
}

# JSON de elDiario.es: «9999» total; «CCPP» = comunidad (99) o provincia
.rp_lee_ed <- function(txt, cand) {
    d <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE),
        error = function(e) NULL)
    if (is.null(d[["9999"]])) return(NULL)
    ids <- stats::setNames(cand$clave, cand$id)
    ids <- ids[nzchar(names(ids))]
    leer <- function(o) {
        k <- ids[names(o$v)]
        ok <- !is.na(k)
        v <- o$v[ok]
        .rp_df(unname(k[ok]), vapply(v, function(x) x$v, 0),
            vapply(v, function(x) x$p / 100, 0), 2L,
            vapply(v, function(x) x$s, 0))
    }
    cab <- function(o) list(censo = o$i$censo, votantes = o$i$ok,
        blancos = o$i$bl, nulos = o$i$nl, escanos_total = o$i$seats,
        escrutado = c(o$i$escrutado / 100, 2))
    sec <- setdiff(names(d), "9999")
    sec <- sec[substr(sec, 3, 4) != "99"]
    circ <- lapply(d[sec], function(o) list(cab = cab(o), partidos = leer(o)))
    names(circ) <- substr(sec, 3, 4)
    list(cab = cab(d[["9999"]]), partidos = leer(d[["9999"]]), circ = circ)
}

# Portada de resultados de RTVE (HTML): cabecera y tabla de candidaturas
.rp_lee_rtve <- function(txt, cand) {
    doc <- tryCatch(xml2::read_html(txt), error = function(e) NULL)
    if (is.null(doc)) return(NULL)
    t <- gsub("\\s+", " ", xml2::xml_text(doc))
    cap <- function(rx) {
        m <- regmatches(t, regexec(rx, t))[[1]]
        if (length(m) < 2) NA_character_ else m[2]
    }
    esc <- cap("([0-9]+,[0-9]+)% escrutado")
    vot <- .rp_es(cap("Votos totales ([0-9.]+)"))
    abs <- .rp_es(cap("Abstenciones ([0-9.]+)"))
    cab <- list(censo = vot + abs, votantes = vot,
        blancos = .rp_es(cap("Votos en blanco ([0-9.]+)")),
        nulos = .rp_es(cap("Votos nulos ([0-9.]+)")),
        escanos_total = .rp_es(cap("Escaños: ?([0-9]+)")),
        escrutado = c(.rp_es(esc), .rp_dec(esc)))
    f <- xml2::xml_find_all(doc, "//tr[.//span[@class='votos']]")
    if (!length(f)) return(NULL)
    al <- .rp_alias(cand, "alias_rtve")
    sig <- vapply(f, function(x) xml2::xml_text(xml2::xml_find_first(x,
        ".//strong[@class='named']")), "")
    xt <- function(x, c) xml2::xml_text(xml2::xml_find_first(x,
        sprintf(".//span[@class='%s']", c)))
    pc <- vapply(f, function(x) xt(x, "xcent"), "")
    k <- al[.rp_norm(sig)]
    ok <- !is.na(k) & !duplicated(sig)
    list(cab = cab, partidos = .rp_df(unname(k[ok]),
        vapply(f[ok], function(x) .rp_es(xt(x, "votos")), 0),
        vapply(pc[ok], .rp_es, 0), vapply(pc[ok], .rp_dec, 0L),
        vapply(f[ok], function(x) .rp_es(xt(x, "scano")), 0)))
}

# Página de La Vanguardia (HTML, tablas): total, comunidad o provincia
.rp_lee_lv <- function(txt, cand) {
    doc <- tryCatch(xml2::read_html(txt), error = function(e) NULL)
    if (is.null(doc)) return(NULL)
    tb <- xml2::xml_find_all(doc, "//table")
    tx <- vapply(tb, function(x) gsub("\\s+", " ", xml2::xml_text(x)), "")
    i <- which(grepl("^ ?Resumen escrutinio Congreso \\(2026\\)", tx))[1]
    j <- which(grepl("PartidosEscaños", tx))[1]
    if (is.na(i) || is.na(j)) return(NULL)
    rs <- xml2::xml_find_all(tb[[i]], ".//tbody/tr")
    res <- stats::setNames(
        vapply(rs, function(r) trimws(xml2::xml_text(xml2::xml_find_all(r,
            "./td")[2])), ""),
        vapply(rs, function(r) trimws(xml2::xml_text(xml2::xml_find_all(r,
            "./td")[1])), ""))
    esc <- res[["Escrutado"]]
    cab <- list(censo = .rp_es(res[["Censo"]]),
        votantes = .rp_es(res[["Votos Totales"]]),
        blancos = .rp_es(res[["Votos Blancos"]]),
        nulos = .rp_es(res[["Votos Nulos"]]),
        escanos_total = .rp_es(res[["Escaños"]]),
        escrutado = c(.rp_es(esc), .rp_dec(esc)))
    f <- xml2::xml_find_all(tb[[j]], ".//tbody/tr")
    ce <- lapply(f, function(x) trimws(xml2::xml_text(
        xml2::xml_find_all(x, "./td"))))
    ce <- Filter(function(c) length(c) >= 5, ce)
    al <- .rp_alias(cand, "alias_lv")
    nom <- vapply(ce, function(c) c[2], "")
    k <- al[.rp_norm(nom)]
    ok <- !is.na(k)
    sin <- nom[which(!ok & vapply(ce, function(c) .rp_es(c[3]) %in% 1:400,
        TRUE))]
    list(cab = cab, partidos = .rp_df(unname(k[ok]),
        vapply(ce[ok], function(c) .rp_es(c[4]), 0),
        vapply(ce[ok], function(c) .rp_es(c[5]), 0),
        vapply(ce[ok], function(c) .rp_dec(c[5]), 0L),
        vapply(ce[ok], function(c) .rp_es(c[3]), 0)), sin_alias = sin)
}

# --- Red --------------------------------------------------------------------
# Una petición con las reglas del proyecto; list(estado, cuerpo)
.rp_pedir <- function(cli, url) {
    host <- .fr_partes(url)$netloc
    rb <- .fr_robots_ok(cli, url)
    if (!rb$ok) {
        .fr_log(cli, host, url, "robots_no", nota = rb$perm)
        return(list(estado = paste0("robots_no:", rb$perm), cuerpo = NULL))
    }
    g <- .fr_get(cli, url, host)
    st <- g$estado
    if (is.null(st)) return(list(estado = "tope", cuerpo = NULL))
    cab <- tolower(substr(rawToChar(g$cuerpo[g$cuerpo != as.raw(0)][
        seq_len(min(3000L, length(g$cuerpo)))]), 1, 3000))
    cf <- is.list(g$cab) && "cf-mitigated" %in% tolower(names(g$cab))
    if (st %in% c(403L, 429L, 503L) || cf || grepl("captcha|just a moment",
            cab)) {
        .fr_log(cli, host, url, st, nota = "bloqueo: solo a mano")
        return(list(estado = paste0("bloqueo:", st), cuerpo = NULL))
    }
    if (st != 200L) {
        .fr_log(cli, host, url, st)
        return(list(estado = paste0("http:", st), cuerpo = NULL))
    }
    .fr_log(cli, host, url, st, .sha256_raw(g$cuerpo))
    list(estado = "ok", cuerpo = g$cuerpo)
}

# Archiva (gzip) un cuerpo con su sha256 y lo anota en registro_fuentes.csv
.rp_archivar <- function(medio, url, cuerpo, ts, nombre, datos_sha) {
    dir.create(file.path(.RP_RAIZ, medio), showWarnings = FALSE,
        recursive = TRUE)
    ruta <- file.path(.RP_RAIZ, medio, sprintf("%s_%s.gz",
        format(ts, "%Y%m%dT%H%M%SZ", tz = "UTC"), nombre))
    con <- gzfile(ruta, "wb")
    writeBin(cuerpo, con)
    close(con)
    sha <- .sha256_raw(cuerpo)
    f <- file.path(.RP_RAIZ, "registro_fuentes.csv")
    fila <- data.frame(url = url, ruta = ruta, sha256 = sha,
        captura = format(ts, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        tipo = "prensa_resultados", medio = medio,
        titulo = paste("Resultados 29-N (Congreso):", nombre),
        datos_sha = datos_sha)
    .csv_escribir(fila, f, cabecera = !file.exists(f), append = TRUE)
    list(ruta = ruta, sha = sha)
}

.rp_estado_f <- function() file.path(.RP_DATOS, "estado.rds")
.rp_estado <- function() {
    f <- .rp_estado_f()
    if (file.exists(f)) readRDS(f) else list()
}

# Una página de un medio: pide, lee y archiva solo si lo leído ha cambiado
# (devuelve el estado de esa página)
.rp_pagina <- function(cli, medio, url, nombre, lector, cand, prev, ts) {
    r <- .rp_pedir(cli, url)
    base <- list(url = url, intento = ts)
    if (r$estado != "ok") return(c(base, list(estado = r$estado,
        datos = prev$datos, captura = prev$captura, ruta = prev$ruta,
        sha = prev$sha, datos_sha = prev$datos_sha)))
    d <- lector(rawToChar(r$cuerpo), cand)
    if (is.null(d)) return(c(base, list(estado = "formato_no_reconocido",
        datos = prev$datos, captura = prev$captura, ruta = prev$ruta,
        sha = prev$sha, datos_sha = prev$datos_sha)))
    h <- digest::digest(d, algo = "sha256")
    if (identical(prev$datos_sha, h)) {
        return(c(base, list(estado = "ok", datos = prev$datos, captura = ts,
            ruta = prev$ruta, sha = prev$sha, datos_sha = h)))
    }
    a <- .rp_archivar(medio, url, r$cuerpo, ts, nombre, h)
    c(base, list(estado = "ok", datos = d, captura = ts, ruta = a$ruta,
        sha = a$sha, datos_sha = h))
}

#' Capturar y leer los resultados de la prensa
#'
#' Pide a cada medio de `resultados_prensa_medios.csv` su fuente de datos
#' (robots.txt, pausa y tope diario de `R/fuentes_red.R`), la lee y archiva con
#' sha256 lo que haya cambiado. Como mucho una vez cada `cada_minutos`; las
#' páginas por provincia de La Vanguardia, cada `provincial_cada_minutos`.
#' Guarda el estado en `data/resultados_prensa/estado.rds`.
#' @param forzar ignora los intervalos.
#' @return el estado (invisible).
#' @export
resultados_prensa_actualizar <- function(forzar = FALSE) {
    rg <- .rp_reglas()
    medios <- .rp_csv("resultados_prensa_medios.csv")
    cand <- .rp_csv("resultados_prensa_candidaturas.csv")
    circs <- .rp_csv("resultados_prensa_circunscripciones.csv")
    dir.create(.RP_DATOS, showWarnings = FALSE, recursive = TRUE)
    dir.create(.RP_RAIZ, showWarnings = FALSE, recursive = TRUE)
    est <- .rp_estado()
    ts <- Sys.time()
    if (!forzar && !is.null(est$ultima) && difftime(ts, est$ultima,
            units = "mins") < .rp_num(rg[["cada_minutos"]])) {
        return(invisible(est))
    }
    cli <- .fr_cliente(.RP_RAIZ, tope = .rp_num(rg[["tope_dia"]]),
        pausa = .rp_num(rg[["pausa_s"]]))
    lector <- list(json_ue = .rp_lee_ue, json_ed = .rp_lee_ed,
        html_rtve = .rp_lee_rtve, html_lv = .rp_lee_lv)
    est$medios <- if (is.null(est$medios)) list() else est$medios
    for (i in seq_len(nrow(medios))) {
        m <- medios$id[i]
        # capturar = no: medios con reserva de minería de datos (art. 67.3
        # LPI); lo ya capturado se conserva sellado y no se vuelve a pedir
        if (identical(medios$capturar[i], "no")) next
        prev <- est$medios[[m]]
        nac <- .rp_pagina(cli, m, medios$url[i], "nacional",
            lector[[medios$tipo[i]]], cand, prev$nac, ts)
        pr <- prev$prov
        # páginas por provincia: La Vanguardia (ruta_lv) y RTVE (ruta_rtve)
        tp <- medios$tipo[i]
        if (tp %in% c("html_lv", "html_rtve") && identical(nac$estado, "ok")) {
            suf <- if (tp == "html_lv") "lv" else "rtve"
            col <- paste0("ruta_", suf)
            marca <- paste0("prov_", suf)
            if (forzar || is.null(pr) || difftime(ts, est[[marca]] %||%
                    as.POSIXct(0, origin = "1970-01-01"), units = "mins") >=
                    .rp_num(rg[["provincial_cada_minutos"]])) {
                pr <- list()
                for (j in seq_len(nrow(circs))) {
                    u <- paste0(sub("/$", "", medios$url[i]), "/",
                        circs[[col]][j])
                    pr[[circs$ine[j]]] <- .rp_pagina(cli, m, u, paste0("prov_",
                        circs$ine[j]), lector[[tp]], cand,
                        prev$prov[[circs$ine[j]]], ts)
                }
                est[[marca]] <- ts
            }
        }
        est$medios[[m]] <- list(nac = nac, prov = pr, intento = ts)
    }
    est$ultima <- ts
    saveRDS(est, .rp_estado_f())
    invisible(est)
}

# --- Acuerdo entre medios ---------------------------------------------------
# v: valores por medio (NA = sin dato); dec: decimales (porcentajes) o NULL
# (exacto). Devuelve el valor acordado y quién lo respalda, o el motivo.
.rp_acuerdo <- function(v, dec = NULL, grupos, min_medios = 3) {
    ok <- which(!is.na(v))
    if (!length(ok)) return(list(valor = NA_real_, apoyo = character(0),
        motivo = "ningún medio lo publica"))
    tol <- function(i, j) if (is.null(dec)) 0 else
        0.5 * (10^-dec[i] + 10^-dec[j]) + 1e-9
    sop <- lapply(ok, function(i) ok[vapply(ok, function(j)
        abs(v[i] - v[j]) <= tol(i, j), TRUE)])
    n <- vapply(sop, function(s) length(unique(grupos[s])), 0L)
    k <- which.max(n)
    s <- sop[[k]]
    if (n[k] >= min_medios) {
        val <- if (is.null(dec)) v[s][1] else v[s][which.max(dec[s])]
        return(list(valor = unname(val), apoyo = names(v)[s], motivo = ""))
    }
    det <- paste(sprintf("%s %s", names(v)[ok], format(v[ok],
        big.mark = ".", decimal.mark = ",", trim = TRUE)), collapse = " · ")
    list(valor = NA_real_, apoyo = character(0), motivo = sprintf(
        "solo %d de %d medios coinciden (%s)", n[k], length(ok), det))
}

# valores de una columna de varias fuentes para una clave
.rp_col <- function(fuentes, clave, col) {
    vapply(fuentes, function(f) {
        z <- f$partidos[f$partidos$clave == clave, , drop = FALSE]
        if (nrow(z)) z[[col]][1] else NA_real_
    }, 0)
}
.rp_cab <- function(fuentes, campo, dec = FALSE) {
    v <- vapply(fuentes, function(f) {
        x <- f$cab[[campo]]
        if (is.null(x)) NA_real_ else as.numeric(x[1])
    }, 0)
    d <- if (dec) vapply(fuentes, function(f) {
        x <- f$cab[[campo]]
        if (is.null(x)) 0L else as.integer(x[2])
    }, 0L) else NULL
    list(v = v, d = d)
}

#' Componer los resultados con la prensa
#'
#' Lee el estado de `resultados_prensa_actualizar()` y aplica la regla de
#' acuerdo (al menos tres medios de grupos distintos). No hace red.
#' @return lista con cabecera, candidaturas, circunscripciones y medios, o
#'   NULL si no hay capturas.
#' @export
resultados_prensa_componer <- function() {
    est <- .rp_estado()
    if (is.null(est$medios)) return(NULL)
    rg <- .rp_reglas()
    mn <- .rp_num(rg[["min_medios"]])
    medios <- .rp_csv("resultados_prensa_medios.csv")
    cand <- .rp_csv("resultados_prensa_candidaturas.csv")
    circs <- .rp_csv("resultados_prensa_circunscripciones.csv")
    nac <- list()
    for (m in medios$id) {
        d <- est$medios[[m]]$nac$datos
        if (!is.null(d)) {
            d$partidos <- .rp_compuestos(d$partidos, cand)
            nac[[m]] <- d
        }
    }
    if (length(nac) < mn) return(NULL)
    nom <- stats::setNames(medios$medio, medios$id)
    gr <- stats::setNames(medios$grupo, medios$id)
    nombrar <- function(v) { names(v) <- nom[names(v)]; v }
    gru <- gr[names(nac)]
    ag <- function(v, dec = NULL) {
        v <- nombrar(v)
        .rp_acuerdo(v, dec, unname(gru), mn)
    }
    sin <- list()
    nota_sin <- function(campo, a) if (!nzchar(a$motivo)) NULL else
        sin[[length(sin) + 1L]] <<- list(campo = campo, motivo = a$motivo)
    cab <- list()
    for (campo in c("censo", "votantes", "blancos", "nulos", "escanos_total")) {
        a <- ag(.rp_cab(nac, campo)$v)
        cab[[campo]] <- if (is.na(a$valor)) NULL else a$valor
        nota_sin(campo, a)
    }
    ce <- .rp_cab(nac, "escrutado", TRUE)
    a <- ag(ce$v, ce$d)
    cab$escrutado <- if (is.na(a$valor)) NULL else a$valor
    nota_sin("escrutado", a)
    tot <- cab$escanos_total
    vot <- cab$votantes
    filas <- lapply(which(cand$nac == "1"), function(i) {
        k <- cand$clave[i]
        e <- ag(.rp_col(nac, k, "escanos"))
        v <- ag(.rp_col(nac, k, "votos"))
        p <- ag(.rp_col(nac, k, "pct"), vapply(nac, function(f) {
            z <- f$partidos[f$partidos$clave == k, , drop = FALSE]
            if (nrow(z)) z$dec[1] else 0L }, 0L))
        mot <- c(escanos = e$motivo, votos = v$motivo, votos_pct = p$motivo)
        list(clave = k, partido = cand$partido[i], marca = cand$marca[i],
            color = cand$color[i],
            votos = if (is.na(v$valor)) NULL else v$valor,
            votos_pct = if (is.na(p$valor)) NULL else p$valor,
            escanos = if (is.na(e$valor)) NULL else e$valor,
            escanos_pct = if (is.na(e$valor) || is.null(tot)) NULL else
                round(100 * e$valor / tot, 2),
            apoyo = list(escanos = e$apoyo, votos = v$apoyo,
                votos_pct = p$apoyo),
            sin_dato = as.list(mot[nzchar(mot)]))
    })
    ord <- order(-vapply(filas, function(x) x$votos %||% -1, 0),
        -vapply(filas, function(x) x$escanos %||% -1, 0))
    filas <- filas[ord]
    # circunscripciones: medios que las dan (elDiario.es, La Vanguardia y
    # RTVE; El Mundo no se usa: reserva TDM, modelo/medios/tdm.csv)
    cp <- list()
    fp <- which(cand$prov == "1")
    for (j in seq_len(nrow(circs))) {
        ine <- circs$ine[j]
        fu <- list()
        for (m in medios$id) {
            d <- if (!is.null(est$medios[[m]]$prov))
                est$medios[[m]]$prov[[ine]]$datos
            else est$medios[[m]]$nac$datos$circ[[ine]]
            if (!is.null(d)) {
                d$partidos <- .rp_compuestos(d$partidos, cand)
                fu[[m]] <- d
            }
        }
        if (length(fu) < mn) next
        gg <- unname(gr[names(fu)])
        agp <- function(v) .rp_acuerdo(nombrar(v), NULL, gg, mn)
        et <- agp(.rp_cab(fu, "escanos_total")$v)
        ps <- lapply(fp, function(i) {
            k <- cand$clave[i]
            e <- agp(.rp_col(fu, k, "escanos"))
            v <- agp(.rp_col(fu, k, "votos"))
            if (all(is.na(.rp_col(fu, k, "votos")))) return(NULL)
            list(clave = k, partido = cand$partido[i], marca = cand$marca[i],
                color = cand$color[i],
                escanos = if (is.na(e$valor)) NULL else e$valor,
                votos = if (is.na(v$valor)) NULL else v$valor,
                sin_dato = as.list(c(escanos = e$motivo,
                    votos = v$motivo)[nzchar(c(e$motivo, v$motivo))]))
        })
        ps <- Filter(Negate(is.null), ps)
        cp[[length(cp) + 1L]] <- list(ine = ine, nombre = circs$nombre[j],
            escanos_total = if (is.na(et$valor)) NULL else et$valor,
            medios = names(fu), partidos = ps)
    }
    ms <- lapply(seq_len(nrow(medios)), function(i) {
        n <- est$medios[[medios$id[i]]]$nac
        list(id = medios$id[i], medio = medios$medio[i],
            grupo = medios$grupo[i], url = medios$url[i],
            estado = n$estado %||% "sin_captura",
            captura = if (is.null(n$captura)) NULL else
                format(n$captura, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
            sha256 = n$sha, usado = medios$id[i] %in% names(nac))
    })
    list(cab = cab, partidos = filas, circunscripciones = cp, medios = ms,
        sin_dato = sin, minimo = mn,
        captura = format(est$ultima, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
}

# --- Vigilancia de los datos abiertos del Ministerio --------------------------
#' ¿Ha publicado el Ministerio del Interior sus datos abiertos del 29-N?
#'
#' Sin tocar su web (infoelectoral está tras Cloudflare y su robots.txt no se
#' puede leer, así que no se pide nada allí): mira el catálogo de
#' datos.gob.es (API abierta) y las copias de Wayback del fichero de descargas
#' de Congreso de la convocatoria (`04_<AAAAMM>_1.zip`). Si aparece algo, lo
#' anota en `data/resultados_prensa/aviso_ministerio.json` y en el mensaje.
#' @param cada_horas intervalo mínimo entre comprobaciones.
#' @return lista con `disponible` y el motivo (invisible).
#' @export
resultados_oficial_vigilar <- function(cada_horas = 3) {
    dir.create(.RP_DATOS, showWarnings = FALSE, recursive = TRUE)
    dir.create(.RP_RAIZ, showWarnings = FALSE, recursive = TRUE)
    fa <- file.path(.RP_DATOS, "aviso_ministerio.json")
    if (file.exists(fa)) {
        a <- jsonlite::read_json(fa)
        if (isTRUE(a$disponible)) return(invisible(a))
        if (!is.null(a$comprobado) && difftime(Sys.time(), as.POSIXct(
                a$comprobado, tz = "UTC"), units = "hours") < cada_horas) {
            return(invisible(a))
        }
    }
    el <- .rp_csv("mitin_elecciones.csv")
    el <- el[el$id == "generales-2026", ]
    aaaamm <- format(as.Date(el$fecha[1]), "%Y%m")
    cli <- .fr_cliente(.RP_RAIZ, tope = 50, pausa = 2)
    senal <- character(0)
    # 1. datos.gob.es: conjuntos del Ministerio del Interior con «elecciones»
    r <- .rp_pedir(cli, paste0("https://datos.gob.es/apidata/catalog/dataset/",
        "title/elecciones?_pageSize=100&_sort=-modified"))
    if (r$estado == "ok") {
        d <- tryCatch(jsonlite::fromJSON(rawToChar(r$cuerpo),
            simplifyVector = FALSE), error = function(e) NULL)
        for (x in d$result$items) {
            if (grepl("E00003901", paste(unlist(x$publisher),
                    collapse = " "), fixed = TRUE) &&
                    grepl(substr(aaaamm, 1, 4), jsonlite::toJSON(x$title,
                    auto_unbox = TRUE))) {
                senal <- c(senal, paste("datos.gob.es:", x$`_about`))
            }
        }
    }
    # 2. Wayback: copia del fichero de descargas de la convocatoria
    u <- sprintf(paste0("https://web.archive.org/cdx/search/cdx?url=",
        "infoelectoral.interior.gob.es/estaticos/docxl/04_%s*&output=txt",
        "&limit=3"), aaaamm)
    r <- .rp_pedir(cli, u)
    if (r$estado == "ok" && nzchar(trimws(rawToChar(r$cuerpo)))) {
        senal <- c(senal, paste("Wayback:", u))
    }
    a <- list(disponible = length(senal) > 0, comprobado = .ahora(),
        senal = as.list(senal), convocatoria = "generales-2026")
    jsonlite::write_json(a, fa, auto_unbox = TRUE)
    if (a$disponible) message("AVISO: datos abiertos del Ministerio del ",
        "Interior detectados para ", a$convocatoria, ": ",
        paste(senal, collapse = "; "))
    invisible(a)
}
