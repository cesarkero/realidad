# resultados_hemiciclo.R — Hemiciclo de la vista RESULTADOS: orden de las
# candidaturas (regla:hemiciclo-orden-v3: puntuación lrgen de la Chapel Hill
# Expert Survey 2024; v1 y v2 guardadas en el CSV), comparación con 2023
# (regla:resultados-2023-v1) y electos provisionales por orden de lista
# (regla:electos-provisionales-v1). asistente:claude, sin verificar.

.res_norm <- function(x) {
    x <- stringi::stri_trans_general(as.character(x), "NFKD; [\\p{Mn}] Remove")
    x <- tolower(gsub("['`´’]", "", x))
    trimws(gsub("[^a-z0-9]+", " ", x))
}

# Hemiciclo: orden, escaños, comparación con 2023 y personas; añade a cada
# candidatura de `c` (lista de la convocatoria) lo necesario para la vista.
.resultados_hemiciclo <- function(c, dir = "web/datos") {
    num <- function(x) suppressWarnings(as.numeric(x))
    pa <- c$partidos
    cl <- vapply(pa, function(x) x$clave, "")
    # 1. orden
    ord <- .mitin_leer("resultados_hemiciclo_orden.csv")
    o <- vapply(cl, function(k) {
        i <- match(k, ord$clave); if (is.na(i)) NA_real_ else num(ord$orden[i])
    }, 0)
    esc <- vapply(pa, function(x) x$escanos %||% 0, 0)
    vot <- vapply(pa, function(x) x$votos %||% 0, 0)
    sin <- is.na(o)
    o[sin] <- 1000 + rank(-esc[sin] * 1e9 - vot[sin], ties.method = "first")
    # 2. comparación con 2023
    r23 <- tryCatch(.mitin_leer("resultados_2023.csv"), error = function(e) NULL)
    c23 <- tryCatch(.mitin_leer("resultados_2023_cabecera.csv"),
        error = function(e) NULL)
    cmp <- .mitin_leer("resultados_comparacion.csv")
    val23 <- if (!is.null(c23)) num(c23$validos[1])
    col <- .resultados_colores(cl)
    for (i in seq_along(pa)) {
        pa[[i]]$orden <- unname(o[i])
        if (!is.na(col[i])) pa[[i]]$color <- unname(col[i])
        j <- match(cl[i], cmp$clave)
        if (is.na(j) || is.null(r23)) next
        sg <- trimws(strsplit(cmp$siglas_2023[j], ";")[[1]])
        if (!length(sg) || !nzchar(cmp$siglas_2023[j])) {
            pa[[i]]$c23 <- list(tipo = "incluida", nota = cmp$nota[j]); next
        }
        f <- r23[r23$sigla %in% sg, , drop = FALSE]
        if (!nrow(f)) next
        v <- sum(num(f$votos)); e <- sum(num(f$escanos))
        pa[[i]]$c23 <- list(tipo = cmp$tipo[j], nota = cmp$nota[j],
            escanos = e, votos = v,
            votos_pct = round(100 * v / val23, 2),
            d_escanos = if (!is.null(pa[[i]]$escanos)) pa[[i]]$escanos - e,
            d_pct = if (!is.null(pa[[i]]$votos_pct))
                round(pa[[i]]$votos_pct - 100 * v / val23, 2))
    }
    ref <- if (!is.null(c23)) list(
        fuente = c23$fuente[1], sha256 = c23$sha256[1], nota = c23$nota[1],
        participacion_pct = round(100 * num(c23$votantes[1]) /
            num(c23$electores[1]), 2),
        votantes = num(c23$votantes[1]), blancos = num(c23$blancos[1]),
        nulos = num(c23$nulos[1]), validos = val23)
    # 3. personas
    pe <- tryCatch(.resultados_electos(c, dir), error = function(e) {
        message("Resultados (electos): ", conditionMessage(e)); NULL })
    for (i in seq_along(pa)) {
        k <- cl[i]
        pa[[i]]$electos <- if (!is.null(pe)) pe$por_clave[[k]]
    }
    list(partidos = pa, ref23 = ref, personas = if (!is.null(pe)) pe$resumen)
}

# Colores de las candidaturas: la misma fuente que ENCUESTAS (color de
# modelo/listas/marcas_2026.csv por marca y, si no hay, el propio de
# modelo/encuestas/candidaturas.csv); si falta en ambas, el de
# resultados_prensa_candidaturas.csv. Así hay una sola paleta en la web.
.resultados_colores <- function(claves) {
    ec <- tryCatch(encuestas_candidaturas(), error = function(e) NULL)
    ca <- .mitin_leer("resultados_prensa_candidaturas.csv")
    k_enc <- c("EH-BILDU" = "BILDU", AA = "ADELANTE", "UPN-PP" = "PP",
        "PP+UPN-PP" = "PP")
    vapply(claves, function(k) {
        e <- if (is.null(ec)) NA_character_ else
            ec$color[match(if (k %in% names(k_enc)) k_enc[[k]] else k,
                ec$cand)]
        if (!is.na(e) && nzchar(e)) return(e)
        v <- ca$color[match(k, ca$clave)]
        if (is.na(v) || !nzchar(v)) NA_character_ else v
    }, "")
}

# Electos provisionales: primeros N titulares de la lista proclamada de cada
# candidatura en cada circunscripción (N = escaños de la composición).
.resultados_electos <- function(c, dir = "web/datos") {
    L <- jsonlite::read_json(file.path(dir, "listas/2026.json"),
        simplifyVector = FALSE)
    K <- jsonlite::read_json(file.path(dir, "c/k_2026.json"))
    al <- .mitin_leer("resultados_lista_alias.csv")
    pn <- vapply(L$provincias, function(p) .res_norm(p$p), "")
    alias_prov <- c(alava = "araba alava", baleares = "illes balears",
        balears = "illes balears", "a coruna" = "a coruna")
    pnorm <- function(n) { z <- .res_norm(n); z <- gsub("/", " ", z)
        z }
    # nombre de circunscripción de resultados → provincia de listas
    buscar <- function(nom) {
        z <- .res_norm(nom)
        i <- which(pn == z)
        if (!length(i)) i <- which(vapply(pn, function(q)
            grepl(paste0("(^| )", q, "( |$)"), z) ||
            grepl(paste0("(^| )", z, "( |$)"), q), TRUE))
        if (length(i) == 1) i else NA_integer_
    }
    sal <- list(); sin <- list()
    for (k in c$circunscripciones) {
        ip <- buscar(k$nombre)
        for (x in k$partidos) {
            n <- x$escanos %||% 0
            if (n < 1) next
            mot <- function(m) sin[[length(sin) + 1]] <<- list(
                circ = k$nombre, clave = x$clave, partido = x$partido,
                n = n, motivo = m)
            if (is.na(ip)) { mot("la circunscripción no se encuentra en las listas proclamadas"); next }
            cands <- Filter(function(z) {
                s <- z$s %||% z$c
                m <- al$clave[match(s, al$sigla_lista)]
                if (is.na(m)) m <- al$clave[match(z$c, al$sigla_lista)]
                !is.na(m) && m == x$clave }, L$provincias[[ip]]$congreso)
            if (length(cands) != 1) {
                mot(if (!length(cands)) "no se localiza su candidatura en las listas proclamadas"
                    else "varias candidaturas coinciden con ella en las listas")
                next }
            z <- cands[[1]]
            tit <- z$t[seq_len(min(n, length(z$t)))]
            clave_f <- if (identical(x$clave, "PP+UPN-PP"))
                (if (identical(z$s, "UPN-PP")) "UPN-PP" else "PP") else x$clave
            for (t in tit) {
                nk <- paste(L$provincias[[ip]]$p, "congreso", .res_norm(t$n),
                    sep = "|")
                cid <- K[[nk]]
                sal[[clave_f]][[length(sal[[clave_f]]) + 1]] <- list(
                    k = k$nombre, i = k$ine, o = t$o, n = t$n,
                    h = t[["p"]] %||% cid %||% NULL, f = !is.null(t[["p"]]))
            }
            if (length(tit) < n) mot(sprintf(
                "la lista proclamada solo tiene %d titulares para %d escaños",
                length(z$t), n))
        }
    }
    falta <- sum(vapply(sin, function(s) s$n, 0))
    con <- sum(vapply(sal, length, 0))
    list(por_clave = sal, resumen = list(
        con_persona = con, sin_persona = falta, sin = sin,
        listas = "web/datos/listas/2026.json",
        regla = "regla:electos-provisionales-v1 (asistente:claude, sin verificar)"))
}
