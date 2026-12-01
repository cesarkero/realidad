# =============================================================================
# Partir afirmaciones compuestas en afirmaciones atómicas (regla:partir-v1)
# Una frase con varias afirmaciones («Tenemos un déficit de 750.000 viviendas.
# Usted se reunía con los fondos buitre… Usted vendió un
# edificio…») se parte en tantas filas de `afirmacion` como partes con
# contenido, cada una con su tipo, su triaje y su contraste.
# Reglas de corte públicas: modelo/afirmaciones/partir.csv. Una parte tiene
# contenido si las reglas de tipo la reconocen como dato,
# hecho, predicción o propuesta (o mensaje con cifra) y tiene al menos 5
# palabras y no casar las reglas «sin_contenido» de partir.csv; lo demás («o
# usted no lo recuerda», «señor Sánchez»,
# una pregunta retórica) se pega a la parte anterior si es corto (8 palabras o
# menos; si no, solo queda en la frase completa); no genera afirmación propia.
# Las partes comparten origen_id y t_inicio con la
# frase original; el vínculo y el orden están en `historial` (accion «partir»,
# registro_id = id de la parte principal, datos = literal
# completo, partes en orden y estado anterior). Lo ya contrastado se reparte por
# cifra (tabla contraste_cifra); lo que no se pueda
# repartir queda en la parte principal con nota. Nunca se parte lo verificado
# por una persona.
# =============================================================================

.PARTIR_VERSION <- "partir-v1"

.partir_reglas <- function(
    ruta = "modelo/afirmaciones/partir.csv") utils::read.csv(ruta,
        encoding = "UTF-8", stringsAsFactors = FALSE)

.n_palabras <- function(x) lengths(strsplit(trimws(x), "\\s+"))

# Trozos de una frase según los cortes de partir.csv (sin juzgar todavía si
# tienen contenido)
.partir_trozos <- function(literal, cortes) {
    t <- trimws(literal)
    for (p in cortes) t <- trimws(unlist(strsplit(t, p, perl = TRUE)))
    t[nzchar(t)]
}

#' Partes atómicas de una frase (función pura)
#' @return character con las partes (longitud 1 si no se parte)
#' @keywords internal
.partir_literal <- function(literal, reglas_tipo, partir = .partir_reglas()) {
    # enumeración de cifras: se corta primero sobre la frase entera (sus puntos
    # y comas separan los elementos de la lista)
    pl0 <- partir$patron[partir$tipo == "corte_lista"]
    z0 <- if (length(pl0)) .partir_trozos(literal, pl0) else literal
    en_lista <- length(z0) >= 3
    if (!en_lista) z0 <- literal
    tr <- unlist(lapply(z0,
        function(z) .partir_trozos(z, partir$patron[partir$tipo == "corte"])))
    # cortes de coma («…, que el 13 %…», «…, vamos a…»): cada trozo así cortado
    # se marca para no pasar por el filtro de fragmentos
    coma <- rep(FALSE, length(tr))
    lista <- rep(en_lista, length(tr))
    pc <- partir$patron[partir$tipo == "corte_coma"]
    pl <- partir$patron[partir$tipo == "corte_lista"]
    cadena <- function(tr, coma, lista, pat, es_lista) {
        tr2 <- character(0)
        co2 <- logical(0)
        li2 <- logical(0)
        for (i in seq_along(tr)) {
            z <- .partir_trozos(tr[i], pat)
            # solo cadenas de 3 o más (un solo «, que…» es una subordinada, no
            # otra afirmación)
            if (length(z) < 3) z <- tr[i]
            tr2 <- c(tr2, z)
            co2 <- c(co2,
                if (length(z) > 1 && !es_lista) rep(TRUE,
                    length(z)) else rep(coma[i], length(z)))
            li2 <- c(li2,
                if (length(z) > 1 && es_lista) rep(TRUE,
                    length(z)) else rep(lista[i], length(z)))
        }
        list(tr = tr2, coma = co2, lista = li2)
    }
    if (length(pc)) {
        r <- cadena(tr, coma, lista, pc, FALSE)
        tr <- r$tr
        coma <- r$coma
        lista <- r$lista
    }
    if (length(tr) < 2) return(trimws(literal))
    ti <- .tipo_clasificar(tr, reglas_tipo)$tipo
    ci <- .cifras_en(tr)
    cif <- !is.na(ci)
    # cifra con magnitud (no «día 13», «CO2»)
    cifmag <- cif &
        grepl("%|por ciento|mill|de cada|euros|\\bmil\\b", ci,
            ignore.case = TRUE)
    tiene <- (ti %in% c("dato", "hecho", "prediccion", "propuesta") |
        (ti %in% "mensaje" & cif) | (is.na(ti) & cifmag)) & .n_palabras(tr) >= 5
    # un trozo cortado por coma solo cuenta con su propia cifra con magnitud
    tiene <- tiene & (!coma | cifmag)
    # enumeración («la leche un 53 %, los huevos un 91 %…»): cada elemento con
    # su cifra cuenta aunque sea corto
    tiene <- tiene | (lista & cif & .n_palabras(tr) >= 3)
    for (p in partir$patron[partir$tipo == "sin_contenido"]) tiene <- tiene &
        !grepl(p, tr, perl = TRUE, ignore.case = TRUE)
    for (p in partir$patron[partir$tipo ==
        "sin_contenido_corte"]) tiene <- tiene &
        (coma | lista | !grepl(p, tr, perl = TRUE, ignore.case = TRUE))
    if (sum(tiene) < 2) return(trimws(literal))
    # sin contenido: se pega a la parte anterior (o a la siguiente si abre la
    # frase)
    out <- character(0)
    pre <- ""
    for (i in seq_along(tr)) {
        # trozo largo sin contenido: solo queda en la frase completa
        if (!tiene[i] && .n_palabras(tr[i]) > 8) next
        if (tiene[i]) {
            out <- c(out, trimws(paste(pre, tr[i])))
            pre <- ""
        } else if (length(out)) out[length(out)] <- paste(out[length(out)],
            tr[i])
        else pre <- paste(pre, tr[i])
    }
    out
}

# Número de una cifra dicha («750.000 viviendas» -> «750.000») para buscarla en
# el literal de cada parte
.cifra_clave <- function(x) regmatches(x,
    regexpr("\\d[\\d.,]*", x, perl = TRUE))

#' Partir las afirmaciones compuestas de la base
#'
#' @param seco TRUE (defecto): solo cuenta y devuelve el plan, sin escribir.
#' @param ids Limitar a estos id (por defecto, todas las pendientes de partir).
#' @return data.frame (invisible), una fila por parte nueva o conservada:
#'   id_principal, orden, literal, tipo, id.
#' @export
afirmaciones_partir <- function(con, seco = TRUE, ids = NULL,
    reglas = afirmacion_reglas(), tanda = 500L) {
    reglas <- .reglas_admitidas(con, reglas)
    partir <- .partir_reglas()
    a <- DBI::dbGetQuery(con, "SELECT *
        FROM afirmacion
        WHERE estado != 'descartada' AND verificado_por IS NULL AND origen_tipo
            != 'comentario_yt' AND (literal GLOB '*[.?!;] *' OR literal LIKE
            '%, que %' OR literal LIKE '%, vamos a %' OR literal LIKE
            '%, voy a %' OR literal LIKE '% usted %' OR literal LIKE
            '% ustedes %' OR literal LIKE '%no s_ de lo que%' OR literal LIKE
            '%lo único que%')")
    if (!is.null(ids)) a <- a[a$id %in% ids, , drop = FALSE]
    ya <- DBI::dbGetQuery(con,
        paste0("SELECT registro_id FROM historial WHERE tabla = 'afirmacion' ",
            "AND accion = 'partir'"))$registro_id
    a <- a[!a$id %in% ya & .idioma_de_origen(con, a$origen_id) == "es", ,
        drop = FALSE]
    # partes de una frase ya partida que vuelven a salir enteras (reanálisis):
    # no se duplican
    ya_o <- DBI::dbGetQuery(con,
        paste0("SELECT DISTINCT json_extract(datos, '$.origen_id') o FROM ",
            "historial WHERE tabla = 'afirmacion' AND accion = 'partir'"))$o
    a <- a[!paste(a$origen_tipo, a$origen_id) %in% ya_o, , drop = FALSE]
    pt <- lapply(a$literal, .partir_literal, reglas_tipo = reglas,
        partir = partir)
    ix <- which(lengths(pt) > 1)
    message(sprintf(paste0("Partir%s: %d de %d frases candidatas se parten, ",
        "en %d partes"), if (seco) " (en seco)" else "", length(ix), nrow(a),
        sum(lengths(pt[ix]))))
    plan <- do.call(rbind,
        lapply(ix,
            function(i) data.frame(id_principal = a$id[i],
                orden = seq_along(pt[[i]]), literal = pt[[i]],
                stringsAsFactors = FALSE)))
    if (is.null(plan)) return(invisible(data.frame()))
    plan$tipo <- .tipo_clasificar(plan$literal, reglas)$tipo
    if (seco) return(invisible(plan))
    ver <- .ACERVO_REGLAS
    hoy <- .ahora()
    cc <- DBI::dbGetQuery(con,
        "SELECT id, afirmacion_id, cifra_dicha FROM contraste_cifra")
    CONTR <- c("coincide", "no_coincide", "otra_magnitud", "sin_dato_oficial",
        "coincide_prensa", "no_coincide_prensa", "coincide_fuente_citada",
        "no_coincide_fuente_citada")
    nota_p <- paste0("Frase partida el ", substr(hoy, 1, 10), " (regla:",
        .PARTIR_VERSION, "): el contraste era de la frase entera.")
    n_hecho <- 0L
    filas <- list()
    for (g in split(ix, ceiling(seq_along(ix) / tanda))) {
        DBI::dbExecute(con, "PRAGMA busy_timeout = 120000")
        .transaccion(con, for (i in g) {
            r <- a[i, ]
            partes <- pt[[i]]
            k <- length(partes)
            tp <- .tipo_clasificar(partes, reglas)
            cf <- grepl("%|por ciento|mill|de cada|euros|\\bmil\\b",
                .cifras_en(partes), ignore.case = TRUE)
            tp$tipo[is.na(tp$tipo)] <- ifelse(cf[is.na(tp$tipo)], "dato",
                r$tipo)
            mias <- cc[cc$afirmacion_id == r$id, , drop = FALSE]
            contrastada <- r$estado %in% CONTR || nrow(mias) > 0
            # a qué parte va cada fila de contraste_cifra (la que contiene su
            # cifra; única o ninguna)
            dest <- vapply(mias$cifra_dicha, function(cd) {
                cl <- .cifra_clave(cd)
                h <- if (length(cl)) which(grepl(cl, partes,
                    fixed = TRUE)) else integer(0)
                if (length(h) == 1L) h else NA_integer_
            }, 1L)
            ci1 <- .cifra_clave(r$cifras %||% "")
            ci1 <- if (length(ci1)) which(grepl(ci1, partes,
                fixed = TRUE))[1] else NA_integer_
            princ <- if (!contrastada) 1L else if (
                any(!is.na(dest))) as.integer(
                    names(sort(-table(dest[!is.na(dest)])))[1]) else if (
                        !is.na(ci1)) ci1 else 1L
            ids_p <- rep(NA_character_, k)
            ids_p[princ] <- r$id
            for (j in setdiff(seq_len(k), princ)) ids_p[j] <- nuevo_id("afi")
            cif <- .cifras_en(partes)
            for (j in seq_len(k)) {
                t <- tp$tipo[j]
                est <- if (t == "prediccion") "no_comprobable" else "pendiente"
                por <- if (t == "prediccion") paste0("regla:",
                    ver) else if (t ==
                        "propuesta") "regla:propuesta-v4" else NA_character_
                nota <- NA_character_
                doc <- NA_character_
                recibe <- contrastada && (j == princ || j %in% dest)
                if (recibe) {
                    est <- r$estado
                    por <- r$contrastado_por
                    doc <- r$documento_id
                    nota <- paste(c(r$nota_contraste,
                        if (j == princ && any(is.na(dest)) &&
                            nrow(mias)) paste0("Alguna cifra no se pudo ",
                                "repartir con seguridad y queda aquí."),
                        nota_p), collapse = " ")
                }
                if (j == princ) {
                    DBI::dbExecute(con,
                        paste0("UPDATE afirmacion SET literal = ?, tipo = ?, ",
                            "cifras = ?, marcas = ?, nucleo = NULL, estado = ",
                            "?, nota_contraste = ?, contrastado_por = ?, ",
                            "documento_id = ?, version_reglas = ? WHERE id = ",
                            "?"),
                        params = list(partes[j], t, cif[j], tp$marcas[j], est,
                            nota, por, doc, ver, r$id)
                    )
                } else {
                    DBI::dbExecute(con, "INSERT OR IGNORE INTO afirmacion (id,
                            origen_tipo, origen_id, fuente_id, quien_ente_id,
                            quien_literal, t_inicio, literal, tipo, cifras,
                            marcas, nucleo, estado, documento_id,
                            nota_contraste, version_reglas, creado_en,
                            contrastado_por)
                        VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, NULL, ?, ?, ?,
                            ?, ?, ?)",
                        params = list(
                            ids_p[j], r$origen_tipo, r$origen_id, r$fuente_id,
                            r$quien_ente_id, r$quien_literal, r$t_inicio,
                            partes[j], t, cif[j], tp$marcas[j],
                            est, doc, nota, ver, hoy, por
                        )
                    )
                }
            }
            for (m in which(!is.na(dest) & dest != princ))
                DBI::dbExecute(con,
                    "UPDATE contraste_cifra SET afirmacion_id = ? WHERE id = ?",
                    params = list(ids_p[dest[m]], mias$id[m]))
            antes <- as.list(r[,
                c("literal", "tipo", "cifras", "marcas", "nucleo", "estado",
                    "nota_contraste", "contrastado_por", "documento_id",
                    "version_reglas")])
            .historial(con, "afirmacion", r$id, "partir", list(
                version = .PARTIR_VERSION, origen_id = r$origen_id,
                partes = ids_p, principal = princ,
                movidas = as.list(mias$id[!is.na(dest) & dest != princ]),
                antes = antes
            ))
            filas[[length(filas) + 1]] <- data.frame(id_principal = r$id,
                orden = seq_len(k), id = ids_p, literal = partes,
                tipo = tp$tipo, stringsAsFactors = FALSE)
        })
    }
    invisible(do.call(rbind, filas))
}

#' Deshacer la partición (todas, o las de `ids` principales)
#'
#' Devuelve a la parte principal su literal, tipo y contraste de antes, borra
#' las demás partes (salvo que alguien las haya verificado) y
#' devuelve a la principal las filas de contraste_cifra movidas.
#' @export
afirmaciones_partir_deshacer <- function(con, ids = NULL) {
    h <- DBI::dbGetQuery(con,
        paste0("SELECT id, registro_id, datos FROM historial WHERE tabla = ",
            "'afirmacion' AND accion = 'partir'"))
    if (!is.null(ids)) h <- h[h$registro_id %in% ids, , drop = FALSE]
    .transaccion(con, for (i in seq_len(nrow(h))) {
        d <- jsonlite::fromJSON(h$datos[i], simplifyVector = FALSE)
        b <- d$antes
        pid <- h$registro_id[i]
        otras <- setdiff(unlist(d$partes), pid)
        for (m in unlist(d$movidas)) DBI::dbExecute(con,
            "UPDATE contraste_cifra SET afirmacion_id = ? WHERE id = ?",
            params = list(pid, m))
        for (o in otras) DBI::dbExecute(con,
            "DELETE FROM contraste_cifra WHERE afirmacion_id = ?",
            params = list(o))
        if (length(otras)) DBI::dbExecute(con,
            sprintf(paste0("DELETE FROM afirmacion WHERE verificado_por IS ",
                "NULL AND id IN (%s)"),
                paste(sprintf("'%s'", otras), collapse = ",")))
        n <- function(x) if (is.null(x)) NA_character_ else x
        DBI::dbExecute(con,
            paste0("UPDATE afirmacion SET literal = ?, tipo = ?, cifras = ?, ",
                "marcas = ?, nucleo = ?, estado = ?, nota_contraste = ?, ",
                "contrastado_por = ?, documento_id = ?, version_reglas = ? ",
                "WHERE id = ?"),
            params = list(b$literal, b$tipo, n(b$cifras), n(b$marcas),
                n(b$nucleo), b$estado, n(b$nota_contraste),
                n(b$contrastado_por), n(b$documento_id), b$version_reglas, pid)
        )
        DBI::dbExecute(con,
            "UPDATE historial SET accion = 'partir_deshecho' WHERE id = ?",
            params = list(h$id[i]))
    })
    invisible(nrow(h))
}

#' Pasar a tipo «hecho» los datos sin cifra que son una acción concreta (regla 3
#' de tipo.csv)
#'
#' Solo toca lo que sigue siendo `dato`, sin verificar y sin contraste de
#' series, del asistente ni de personas (pendiente, o no comprobable
#' por triaje de regla). Deshacer: historial accion «a_hecho» (lista de ids):
#' `UPDATE afirmacion SET tipo = 'dato' WHERE id IN (…)`.
#' @param seco TRUE (defecto) solo cuenta.
#' @export
afirmaciones_a_hecho <- function(con, seco = TRUE,
    reglas = afirmacion_reglas()) {
    reglas <- .reglas_admitidas(con, reglas)
    a <- DBI::dbGetQuery(con, "SELECT id, origen_id, literal
        FROM afirmacion
        WHERE tipo = 'dato' AND verificado_por IS NULL AND origen_tipo !=
            'comentario_yt' AND ((estado = 'pendiente' AND contrastado_por IS
            NULL) OR (estado = 'no_comprobable' AND contrastado_por LIKE
            'regla:%'))")
    # preselección barata
    a <- a[grepl(paste0("\\b(?:se reun|vendi|vend[ée]|aprob|firm|cerr|nombr|",
        "elimin|suprim|derog|contrat|adjudic|votad|votaron|rechaz|indult|",
        "recort|privatiz|transferid|descarcel|ejecutad|dejado de|congel|",
        "entregad|construid|hecho (?:m|menos)|gobernad|hubo|golpe)"), a$literal,
        ignore.case = TRUE, perl = TRUE), , drop = FALSE]
    a <- a[.idioma_de_origen(con, a$origen_id) == "es", , drop = FALSE]
    h <- a[.tipo_clasificar(a$literal, reglas)$tipo %in% "hecho", ,
        drop = FALSE]
    message(sprintf("A hecho%s: %d de %d datos pasan a «hecho»",
        if (seco) " (en seco)" else "", nrow(h), nrow(a)))
    if (!seco && nrow(h)) {
        DBI::dbExecute(con, "PRAGMA busy_timeout = 120000")
        .transaccion(con, {
            for (i in seq_len(nrow(h))) DBI::dbExecute(con,
                "UPDATE afirmacion SET tipo = 'hecho' WHERE id = ?",
                params = list(h$id[i]))
            .historial(con, "afirmacion", "*", "a_hecho",
                list(version = "tipo-v14", n = nrow(h), ids = h$id))
        })
    }
    invisible(h)
}
