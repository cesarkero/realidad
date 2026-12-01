# =============================================================================
# contraste_territorial.R — microdatos territoriales (comunidades, provincias)
# para los mítines y los actos locales
#
# Datos municipales para los mítines. Solo fuentes abiertas con robots.txt que
# lo permite (servicios.ine.es: 404 = sin restricción; pausa de 3 s y
# User-Agent del proyecto), archivadas con sha256 en el acervo. Reglas fijas y
# públicas, sin modelo.
#
#   contraste_epa_territorial() → «la tasa de paro en <comunidad/provincia> es
#   del X %» contra la EPA del INE:
#                                   tabla 65335 (por comunidad y ciudad
#                                   autónoma) y 65349 (por provincia), 16 y más
#                                   años, ambos sexos.
# Reglas: una sola comunidad o provincia nombrada (si no, queda sin regla); una
# sola cifra con «%»; el trimestre es el que nombra la
# frase o el último publicado antes de la emisión; coincide si la tasa dicha es
# la publicada (±0,05 con decimales, ±0,5 si va entera
# o con «casi/ronda»; «más de / menos de» como desigualdad). Fuera: subgrupos
# (jóvenes, mujeres, extranjeros, larga duración…),
# «paro» de huelga o de plantilla, paro registrado (SEPE, solo a mano), pasado
# sin trimestre (años anteriores, «teníamos…»),
# previsiones y la ciudad o el municipio (la EPA no llega a ellos). Solo escribe
# «coincide»; los «no coincide» quedan en .CD$log.
# Autor `regla:epa-territorial-v1`.
# =============================================================================

# Trimestre de la EPA al que se refiere la frase: el que nombra («primer
# trimestre», con o sin año) o el último publicado antes de la
# emisión. El INE publica la EPA hacia el día 24-30 de abril, julio, octubre y
# enero: se toma el 28 y, sin trimestre nombrado, entre el 20
# y el 28 del mes de publicación no se sabe cuál es (NA).
.et_tri <- function(xl, em) {
    e <- as.Date(em)
    y <- as.integer(format(e, "%Y"))
    pub <- function(yy, q)
        as.Date(sprintf("%d-%02d-28", if (q == 4) yy + 1 else yy,
            c(4, 7, 10, 1)[q]))
    q <- if (grepl("\\bprimer trimestre\\b|entre enero y marzo", xl))
        1L else if (grepl("\\bsegundo trimestre\\b|entre abril y junio", xl))
        2L else
        if (grepl("\\btercer trimestre\\b|entre julio y septiembre", xl))
        3L else if (grepl("\\bcuarto trimestre\\b|entre octubre y diciembre",
            xl)) 4L else NA_integer_
    if (!is.na(q)) {
        yy <- if (q == 4 && as.integer(format(e, "%m")) <= 3) y - 1L else y
        return(if (pub(yy, q) <= e)
            sprintf("%dT%d", yy, q) else NA_character_) }
    for (t in unlist(lapply(c(y, y - 1L), function(yy)
        sprintf("%dT%d", yy, 4:1)))) {
        yy <- as.integer(substr(t, 1, 4))
        qq <- as.integer(substr(t, 6, 6))
        pb <- pub(yy, qq)
        if (pb <= e)
            return(if (e - pb < 0 || (e >= pb - 8 && e < pb))
                NA_character_ else t)
        if (e >= pb - 8) return(NA_character_)
    }
    NA_character_
}

# Unidades territoriales con su serie, tomadas de los nombres que da el propio
# INE, y alias hablados
.et_unidades <- function(s65335, s65349) {
    nom <- function(z)
        sub(paste0("^Tasa de paro de la población\\. (.*?)\\. Ambos sexos\\. ",
            "Total\\. ?$"), "\\1", names(z$nombre)[0])
    out <- list()
    f <- function(s, tipo) for (cod in names(s$nombre)) {
        n <- s$nombre[[cod]]
        if (!grepl(paste0("^Tasa de paro de la población\\. .*\\. Ambos ",
            "sexos\\. Total\\. ?$"), n)) next
        u <-
            sub(paste0("^Tasa de paro de la población\\. (.*?)\\. Ambos ",
                "sexos\\. Total\\. ?$"), "\\1", n)
        if (grepl("Ambos sexos", u)) next
        out[[length(out) + 1]] <<- data.frame(unidad = u, tipo = tipo,
            cod = cod, stringsAsFactors = FALSE)
    }
    f(s65335, "ccaa")
    f(s65349, "provincia")
    u <- do.call(rbind, out)
    alias <- c("Asturias, Principado de" = "asturias|principado de asturias",
        "Balears, Illes" = "baleares|illes balears|islas baleares",
        "Castilla - La Mancha" = "castilla[- ]la mancha",
        "Comunitat Valenciana" = "comunidad valenciana|comunitat valenciana",
        "Madrid, Comunidad de" = "comunidad de madrid|madrid",
        "Murcia, Región de" = "regi[óo]n de murcia|murcia",
        "Navarra, Comunidad Foral de" = "navarra",
        "País Vasco" = "pa[íi]s vasco|euskadi", "Rioja, La" = "la rioja|rioja",
        "Alicante/Alacant" = "alicante|alacant",
        "Araba/Álava" = "[áa]lava|araba", "Bizkaia" = "bizkaia|vizcaya",
        "Gipuzkoa" = "gipuzkoa|guip[úu]zcoa",
        "Castellón/Castelló" = "castell[óo]n|castell[óo]",
        "Coruña, A" = "la coru[ñn]a|a coru[ñn]a|provincia de coru[ñn]a",
        "Palmas, Las" = "las palmas",
        "Valencia/València" = paste0("provincia de valencia|provincia de ",
            "val[èe]ncia"),
        "Santa Cruz de Tenerife" = "santa cruz de tenerife|tenerife",
        "Madrid" = "madrid", "Murcia" = "murcia", "Navarra" = "navarra",
        "Cantabria" = "cantabria", "Asturias" = "asturias",
        "Rioja, La" = "la rioja|rioja")
    u$rx <- vapply(seq_len(nrow(u)), function(i) {
        a <- unname(alias[u$unidad[i]])
        if (is.na(a)) tolower(gsub("[/,]", "|", u$unidad[i])) else a }, "")
    # una CCAA uniprovincial y su provincia son la misma unidad: vale la serie
    # de la comunidad
    uni <- c("Madrid", "Murcia", "Navarra", "Cantabria", "Asturias",
        "Rioja, La", "Balears, Illes")
    u <- u[!(u$tipo == "provincia" & u$unidad %in% uni), ]
    u$id_unidad <- u$unidad
    u
}

# Unidades nombradas en la frase; ≠1 → sin regla
.et_unidad_de <- function(xl, U) {
    hit <- vapply(seq_len(nrow(U)), function(i)
        grepl(paste0("(?<![\\p{L}])(", U$rx[i], ")(?![\\p{L}])"), xl,
            perl = TRUE), NA)
    h <- U[hit, ]
    # «Madrid» dentro de «comunidad de madrid», «Valencia» suelta (provincia o
    # comunidad), «Asturias» dentro de «principado de asturias»
    if (nrow(h) > 1) h <- h[!duplicated(h$unidad), ]
    if (grepl("(?<![\\p{L}])valencia(?![\\p{L}])", xl, perl = TRUE) &&
            !grepl("comunidad valenciana|comunitat valenciana|provincia de val",
                xl)) return(NULL)
    if (grepl("castilla(?! y le[óo]n| ?-? ?la mancha)", xl, perl = TRUE))
        return(NULL)
    if (nrow(h) != 1) return(NULL)
    h
}

.et_cand <- function(con, autor = "regla:epa-territorial-v1") {
    a <- DBI::dbGetQuery(con, sprintf("
        SELECT a.id, a.literal, a.contrastado_por,
            substr(COALESCE(p.publicado_en,
                    a.fecha_dicho, a.creado_en), 1, 10) AS emision
        FROM afirmacion a
        LEFT JOIN transcripcion tr ON tr.id = substr(a.origen_id, 1,
            instr(a.origen_id, '#') - 1)
        LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id
        WHERE a.tipo = 'dato' AND a.origen_tipo != 'comentario_yt' AND
            a.verificado_por IS NULL AND ((a.estado = 'pendiente' AND
            a.contrastado_por IS NULL) OR a.contrastado_por IN
            ('regla:triaje-v1', 'regla:contexto-qwen-v1', '%s'))", autor))
    a[!duplicated(a$id) & !is.na(a$emision) & nchar(a$literal) <= 400, ]
}

# Unidad EPA del lugar del acto: la provincia (con «aquí», «esta provincia») o
# la comunidad (con «nuestra comunidad», «nuestra región»)
.ET_UNI <- c(`28` = "Madrid, Comunidad de", `30` = "Murcia, Región de",
    `31` = "Navarra, Comunidad Foral de", `39` = "Cantabria",
    `33` = "Asturias, Principado de", `07` = "Balears, Illes",
    `26` = "Rioja, La")
.ET_CCAA <- c(Andalucía = "Andalucía", Aragón = "Aragón",
    Asturias = "Asturias, Principado de", Baleares = "Balears, Illes",
    Canarias = "Canarias", Cantabria = "Cantabria",
    `Castilla y León` = "Castilla y León",
    `Castilla-La Mancha` = "Castilla - La Mancha", Cataluña = "Cataluña",
    `Comunidad Valenciana` = "Comunitat Valenciana",
    Extremadura = "Extremadura", Galicia = "Galicia",
    `Comunidad de Madrid` = "Madrid, Comunidad de",
    `Región de Murcia` = "Murcia, Región de",
    Navarra = "Navarra, Comunidad Foral de", `País Vasco` = "País Vasco",
    `La Rioja` = "Rioja, La")
.et_unidad_lugar <- function(U, prov, xl) {
    if (is.null(prov) || is.na(prov)) return(NULL)
    cc <- names(.LO_CCAA)[vapply(.LO_CCAA, function(z) prov %in% z, NA)][1]
    if (prov %in% c("51", "52")) {
        r <- U[U$unidad == c(`51` = "Ceuta", `52` = "Melilla")[[prov]], ]
        return(if (nrow(r)) r[1, ] else NULL) }
    if (grepl(paste0("nuestra comunidad|esta comunidad|nuestra regi[óo]n|esta ",
        "regi[óo]n|nuestra tierra|en nuestra comunidad aut[óo]noma"), xl)) {
        r <- U[U$unidad == .ET_CCAA[[cc]], ]
        return(if (nrow(r)) { r$lugar <- TRUE
            r[1, ] } else NULL) }
    if (grepl("\\baqu[íi]\\b|esta provincia|nuestra provincia", xl)) {
        nm <- if (prov %in% names(.ET_UNI))
            .ET_UNI[[prov]] else .LO_PROV$nombre[match(prov, .LO_PROV$cod)]
        r <- U[U$unidad == nm, ]
        return(if (nrow(r)) { r$lugar <- TRUE
            r[1, ] } else NULL) }
    # sin pista en la frase: la comunidad del acto, por defecto (solo se admite
    # si la cifra no coincide también con la tasa nacional: se comprueba al
    # comparar)
    r <- U[U$unidad == .ET_CCAA[[cc]], ]
    if (nrow(r)) { r$lugar <- TRUE
        r$defecto <- TRUE
        r[1, ] } else NULL
}

#' Contrastar la tasa de paro de una comunidad o provincia con la EPA del INE
#'
#' Ver cabecera de `R/contraste_territorial.R`. Solo escribe «coincide». Autor
#' `regla:epa-territorial-v1`.
#' @export
contraste_epa_territorial <- function(con, autor = "regla:epa-territorial-v1") {
    # incremental: solo lo nuevo o cambiado; ver
    # R/contraste_incremental.R
    a <- .et_cand(con, autor)
    pz <- DBI::dbGetQuery(con,
        paste0("SELECT a.id, p.id AS pieza FROM afirmacion a JOIN ",
            "transcripcion tr ON tr.id = substr(a.origen_id, 1, ",
            "instr(a.origen_id, '#') - 1) JOIN pieza p ON p.fuente_id = ",
            "tr.fuente_id WHERE p.tipo_pieza = 'mitin'"))
    a$pieza <- pz$pieza[match(a$id, pz$id)]
    tema <- "\\b(paro|desempleo|parad[oa]s|desemplead[oa]s)\\b"
    a <- a[grepl(tema, a$literal, ignore.case = TRUE, perl = TRUE) &
        grepl("%|por ciento", a$literal), ]
    p <- .ci_plan(con, a, autor, "epa-territorial", contraste_epa_territorial,
        "epa-territorial-v1", .ci_lugares_clave(con))
    c1 <- c2 <- U <- Pd <- NULL
    a <- .ci_empezar(con, autor, p, function() {
        c1 <<- .cd_ine(con, 65335, 100,
            paste0("INE, EPA: tasas de paro por sexo y comunidad autónoma ",
                "(tabla 65335)"), "EPA territorial (INE)")
        c2 <<- .cd_ine(con, 65349, 100,
            paste0("INE, EPA: tasas de actividad, paro y empleo por provincia ",
                "y sexo (tabla 65349)"), "EPA territorial (INE)")
        U <<- .et_unidades(c1, c2)
        Pd <<- .lo_padron(con)
        .ci_sha(con, c(c1$doc, c2$doc, Pd$doc)) })
    if (is.null(a)) return(invisible(NULL))
    sh <- attr(a, "serie")
    serie <- function(cod) {
        z <- if (cod %in% names(c1$s)) c1$s[[cod]] else c2$s[[cod]]
        stats::setNames(z$valor, sprintf("%dT%d", z$anyo, z$per - 18L)) }
    doc_de <- function(cod) if (cod %in% names(c1$s)) c1$doc else c2$doc
    tab_de <- function(cod) if (cod %in% names(c1$s)) "65335" else "65349"
    todas <- c(names(c1$s), names(c2$s))
    ult <- max(sprintf("%dT%d", c1$s[[2]]$anyo, c1$s[[2]]$per - 18L))
    yy <- as.integer(substr(ult, 1, 4))
    q <- as.integer(substr(ult, 6, 6))
    ultima <- list(periodo = ult,
        fecha = as.Date(sprintf("%d-%02d-01", if (q == 4) yy + 1 else yy,
            c(5, 8, 11, 2)[q])))
    L <- .lo_lugares(con, Pd)
    fuera <-
        paste0("juvenil|j[óo]venes|menores ",
            "de|mujeres|hombres|extranjer|inmigrant|larga ",
            "duraci[óo]n|registrad|seguimiento|huelga|plantilla|paro ",
            "(total|t[ée]cnico|biol[óo]gico|agrario)|sindicat|convenio|",
            "prestaci|subsidio|cobran|cobra|",
            "ciudad ",
            "de|municipio|pueblo|capital|barrio|ayuntamiento|comarca|zona|",
            "sector|industria|construcci[óo]n|servicios|agricultura|",
            "funcionari|fijos|",
            "ser[íi]a|podr[íi]a|prev[ée]|previsi|estima|espera|ser[áa]n?\\b|",
            "bajar[áa]|subir[áa]|objetivo|prometemos|vamos a|queremos|",
            "conseguir|llegar a|pasar(emos)? del|pas[ée] del|ten[íi]amos|",
            "ten[íi]a|hubo|hab[íi]a|en la [ée]poca|cuando (gobern|llegu|entr)|",
            "hace \\d+ a[ñn]os|hace (un|dos|tres|cuatro|cinco|diez) a[ñn]os|",
            "dej[óo]|dejaron|heredamos|media nacional|europa|ue\\b|eurozona|",
            "espa[ñn]a es|en espa[ñn]a")
    patron <-
        paste0("(?:tasa de (?:paro|desempleo)|\\bel ",
            "paro\\b|\\bdesempleo\\b|\\bparo\\b)(?<entre>[^.%]{0,",
            "90}?)(?<n>\\d+(?:,\\d+)?)\\s*(?:%|por ciento)(?!\\s*(?:m[áa]s|",
            "menos|respecto|que en|de (?:los )?(?:j[óo]venes|mujeres)))")
    patron2 <-
        "(?<n>\\d+(?:,\\d+)?)\\s*(?:%|por ciento)\\s+de\\s+(?:paro|desempleo)"
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    for (k in seq_len(nrow(a))) {
        x <- a$literal[k]
        xl <- tolower(x)
        em <- a$emision[k]
        sr <- function() n[["sin_regla"]] <<- n[["sin_regla"]] + 1L
        if (grepl(fuera, xl, perl = TRUE) || .cd_fut(xl)) { sr()
            next }
        u <- .et_unidad_de(xl, U)
        lugar <- FALSE
        if (is.null(u) && !is.na(a$pieza[k]) && !is.null(L[[a$pieza[k]]])) {
            u <- .et_unidad_lugar(U, L[[a$pieza[k]]]$prov, xl)
            lugar <- !is.null(u) }
        if (is.null(u)) { sr()
            next }
        # pares «de un 21 % a un 12 %» (en N años): el último a la tasa actual y
        # el primero a la de hace N años
        pr <- regmatches(xl,
            regexec(paste0("(?:del|de un|de|desde el|desde ",
                "un)\\s+(\\d+(?:,\\d+)?)\\s*(?:%|por ",
                "ciento)?[^.%\\d]{0,45}?\\s(?:a|al|hasta)\\s+(?:un\\s+|",
                "el\\s+)?(\\d+(?:,\\d+)?)\\s*(?:%|por ciento)?"), xl,
                    perl = TRUE))[[1]]
        if (length(pr) && length(.cd_pcts(xl)) >= 1 && length(.cd_pcts(xl)) <=
                2 && grepl("(tasa de )?(paro|desempleo)", xl)) {
            tri1 <- .et_tri(xl, em)
            if (is.na(tri1)) { sr()
                next }
            s <- serie(u$cod)
            vx <- .cd_num(pr[2])
            vy <- .cd_num(pr[3])
            if (!is.finite(vx) || !is.finite(vy) || vx <= vy || vy < 3 || vx >
                    45) { sr()
                next }
            oy <- unname(s[tri1])
            qs <- names(s)
            ii <- match(tri1, qs)
            if (is.na(oy) || is.na(ii)) { sr()
                next }
            nn <- regmatches(xl,
                regexec(paste0("en (\\d+|dos|tres|cuatro|cinco|seis|siete|",
                                "ocho|nueve|diez) a[ñn]os"), xl))[[1]]
            nanios <- if (length(nn)) { z <- suppressWarnings(as.integer(nn[2]))
                if (is.na(z))
                    c(dos = 2, tres = 3, cuatro = 4, cinco = 5, seis = 6,
                        siete = 7, ocho = 8, nueve = 9,
                        diez = 10)[[nn[2]]] else z } else NA
            lim <- if (is.na(nanios)) seq_len(min(ii - 1L, 60L)) else {
                c0 <- nanios * 4L
                (c0 - 2L):(c0 + 2L) }
            lim <- lim[ii + lim <= length(qs) | TRUE]
            idx <- ii + lim
            idx <- idx[idx >= 1 & idx <= length(qs)]
            tol_y <- if (grepl(",", pr[3])) 0.1 else 0.5
            tol_x <- if (grepl(",", pr[2])) 0.1 else 0.5
            hit <- idx[abs(s[idx] - vx) <= tol_x + 1e-9]
            nac <- unname(serie("EPA423474")[tri1])
            # también encaja con la tasa nacional: no se sabe de qué territorio
            # habla
            if (isTRUE(u$defecto) && !is.na(nac) && abs(nac - vy) <= tol_y +
                    1e-9) { sr()
                next }
            if (abs(oy - vy) <= tol_y + 1e-9 && length(hit)) {
                nota <-
                    sprintf(paste0("Dice que el paro pasó del %s %% al %s ",
                        "%%%s en %s%s. INE, EPA (tabla %s, 16 y más años): %s ",
                        "%% ",
                        "en %s y %s %% en %s. Tolerancia ±%s puntos en cada ",
                        "cifra."),
                        pr[2], pr[3], if (!is.na(nanios))
                        sprintf(" en %d años", nanios) else "", u$unidad,
                        if (lugar)
                        " (territorio del lugar del acto, por defecto)" else "",
                        tab_de(u$cod),
                        .cd_es(oy, 2), tri1, .cd_es(unname(s[hit[1]]), 2),
                        qs[hit[1]], tol_x)
                .cd_w(con, a$id[k], "coincide", doc_de(u$cod), nota, autor,
                    "epa-territorial", x)
                n[["coincide"]] <- n[["coincide"]] + 1L } else sr()
            next }
        pc <- .cd_pcts(xl)
        if (length(pc) != 1) { sr()
            next }
        pm <- regexpr("(\\d+(?:,\\d+)?)\\s*(?:%|por ciento)", xl, perl = TRUE)
        cif <- sub("\\s*(%|por ciento)$", "", regmatches(xl, pm))
        ent <- ""
        pre <- substr(xl, max(1, pm[1] - 110), pm[1] - 1)
        tt <-
            gregexpr(paste0("tasa de (?:paro|desempleo)|\\bel ",
                "paro\\b|\\bdesempleo\\b|\\bparo\\b"), pre, perl = TRUE)[[1]]
        if (tt[1] > 0) { l <- tail(tt, 1)
            ent <- substr(pre, l + attr(tt, "match.length")[length(tt)],
                nchar(pre)) }
        else if (grepl("^\\s*(?:%|por ciento)?\\s*(?:de )?(?:paro|desempleo)",
            substr(xl, pm[1] + attr(pm, "match.length"), pm[1] +
                attr(pm, "match.length") + 25), perl = TRUE))
            ent <- "" else cif <- NA_character_
        if (is.na(cif)) { sr()
            next }
        # variación («sube el paro un 7 %»), no nivel
        if (grepl(paste0("(sub|baj|aument|crec|ca[eíy]|reduc|descend|repunt|",
                          "dismin|increment|dispar|desplom|recort)\\w*"), ent,
                              perl = TRUE) && !grepl(paste0(
                                  "se sit[úu]a|ronda|est[áa]|es del|alcanza|",
                                  "llega"), ent)) { sr()
            next }
        v <- .cd_num(cif)
        if (is.na(v) || v < 3 || v > 45) { sr()
            next }
        # años dichos distintos del de la emisión: dato pasado
        ys <- regmatches(xl,
            gregexpr("(?<![\\d.,])(?:19|20)\\d\\d(?![\\d.,])", xl,
                perl = TRUE))[[1]]
        if (length(setdiff(ys, substr(em, 1, 4)))) { sr()
            next }
        tri <- .et_tri(xl, em)
        if (is.na(tri)) { sr()
            next }
        s <- serie(u$cod)
        o <- unname(s[tri])
        if (is.na(o)) { sr()
            next }
        if (isTRUE(u$defecto) &&
                abs(unname(serie("EPA423474")[tri]) - .cd_num(cif)) <= 0.5 +
                1e-9) { sr()
            next }
        dec <- grepl(",", cif)
        ap <- grepl(.mk_aprox, xl, perl = TRUE) ||
            grepl("ronda|en torno|cerca", ent)
        rel <-
            if (grepl(paste0("supera|superad|por encima|superior|m[áa]s ",
                "del|doble d[íi]gito"), ent))
            ">" else if (grepl("por debajo|inferior|menos del", ent))
            "<" else "="
        ok <- switch(rel, ">" = o > v, "<" = o < v, if (dec && !ap)
            abs(o - v) <= 0.05 + 1e-9 ||
            (v <= o + 1e-9 && o - v < 0.1 - 1e-9) else abs(o - v) <= 0.5 + 1e-9)
        nota <-
            sprintf(paste0("Dice %s %% de paro en %s (%s). INE, EPA (tabla ",
                "%s, 16 y más años, ambos sexos): tasa de paro %s %% en el ",
                "trimestre %s. Tolerancia: %s.%s"),
                cif, u$unidad, if (u$tipo == "ccaa")
                "comunidad o ciudad autónoma" else "provincia", tab_de(u$cod),
                .cd_es(o, 2), tri,
                if (rel != "=") "desigualdad, sin margen" else if (dec && !ap)
                "±0,05 puntos (o la cifra truncada)" else paste0("±0,5 puntos ",
                    "(cifra entera o aproximada)"),
                paste0(if (grepl("trimestre", xl))
                    "" else paste0(" Trimestre: el último publicado antes de ",
                        "la emisión."),
                    if (lugar)
                    paste0(" Territorio: el del lugar del acto, por defecto ",
                        "(la ",
                        "frase no lo nombra).") else ""))
        .cd_w(con, a$id[k], if (ok) "coincide" else "no_coincide",
            doc_de(u$cod), nota, autor, "epa-territorial", x)
        n[[if (ok) "coincide" else "no_coincide"]] <- n[[if (ok)
            "coincide" else "no_coincide"]] + 1L
    }
    .ci_cerrar(con, autor, "epa-territorial", p, a, sh)
    message(sprintf(paste0("EPA territorial: %d frases · %d coinciden · %d no ",
        "coinciden (no escritas) · %d sin regla"), nrow(a), n[["coincide"]],
        n[["no_coincide"]], n[["sin_regla"]]))
    invisible(n)
}
