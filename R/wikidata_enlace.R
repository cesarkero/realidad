# =============================================================================
# wikidata_enlace.R — Enlace persona → QID por nombre exacto y único
#
# Regla `regla:wd-enlace-v2`. Del extracto local
# del volcado (sin SPARQL ni API). Para las personas con ficha del Congreso
# sin QID:
#   1. el nombre completo de la base, normalizado (sin tildes, sin «de/del/i/
#      y…», «Mª» = María), es igual a la etiqueta o a un alias de Wikidata;
#   2. ese nombre da un único QID en todo el extracto;
#   3. el QID es de España y su descripción dice político/política, o tiene un
#      P39 de diputado/senador de España o de un parlamento;
#   4. el QID no está asignado a otro ente y, si la base y Wikidata dan año de
#      nacimiento, coincide.
# Homónimos y coincidencias dudosas no se enlazan (se devuelven con motivo).
# =============================================================================

.we_clave <- function(x) {
    x <- .fo_norm(x)
    x <- gsub("(^| )(mª|ma|m\\.)( |$)", "\\1maria\\3", x)
    vapply(strsplit(x, " +"), function(w)
        paste(setdiff(w, c("de", "del", "la", "las", "los", "y", "i", "e",
            "d", "l")), collapse = " "), "")
}

#' Enlazar a Wikidata por nombre exacto y único (`regla:wd-enlace-v2`)
#' @param con Conexión a la base.
#' @param aplicar `FALSE`: solo devuelve la clasificación.
#' @return data.frame con `ente_id`, `nombre`, `qid`, `decision`, `motivo`.
#' @export
wikidata_regla_enlace_v2 <- function(con, aplicar = FALSE,
        regla = "regla:wd-enlace-v2") {
    s <- DBI::dbGetQuery(con, paste0(
        "SELECT e.id ente_id, e.nombre FROM ente e WHERE e.tipo = 'persona' ",
        "AND e.wikidata_qid IS NULL AND e.es_ejemplo = 0 AND e.id IN ",
        "(SELECT ente_id FROM congreso_ficha)"))
    pn <- .wd_personas_nombres()
    pn$lab <- ifelse(is.na(pn$etiqueta_es) | pn$etiqueta_es == "",
        pn$etiqueta_mul, pn$etiqueta_es)
    # clave de cada nombre (etiqueta y alias) → QID
    nom <- strsplit(paste(pn$lab, ifelse(is.na(pn$alias), "", pn$alias),
        sep = "|"), "|", fixed = TRUE)
    idx <- unique(data.frame(clave = .we_clave(unlist(nom)),
        qid = rep(pn$qid, lengths(nom)), stringsAsFactors = FALSE))
    idx <- idx[grepl(" ", idx$clave), ]
    s$clave <- .we_clave(s$nombre)
    # solo las claves que interesan
    idx <- idx[idx$clave %in% s$clave, ]
    asignado <- DBI::dbGetQuery(con,
        "SELECT wikidata_qid q FROM ente WHERE wikidata_qid IS NOT NULL")$q
    dec <- .wd_personas_decl()
    nac <- DBI::dbGetQuery(con, paste0("SELECT ente_id, fecha FROM ",
        "persona_nacimiento"))
    parl <- c("Q18171345", "Q19323171")
    filas <- lapply(seq_len(nrow(s)), function(i) {
        q <- unique(idx$qid[idx$clave == s$clave[i]])
        r <- function(qq, d, m) data.frame(ente_id = s$ente_id[i],
            nombre = s$nombre[i], qid = qq, decision = d, motivo = m,
            stringsAsFactors = FALSE)
        if (!length(q)) return(r(NA_character_, "sin_enlace",
            "ningún nombre igual en el extracto"))
        if (length(q) > 1) return(r(paste(q, collapse = "|"), "sin_enlace",
            "homónimos en Wikidata"))
        f <- pn[pn$qid == q, ][1, ]
        p39 <- dec$valor[dec$qid == q & dec$prop == "P39"]
        pol <- grepl("pol[ií]tic", f$descripcion, ignore.case = TRUE)
        parlam <- any(p39 %in% parl)
        if (f$espana != "1" && !parlam) return(r(q, "sin_enlace",
            "no es de España"))
        if (!pol && !parlam) return(r(q, "sin_enlace",
            "ni político por descripción ni P39 parlamentario"))
        if (q %in% asignado) return(r(q, "sin_enlace",
            "QID ya asignado a otro ente"))
        y <- substr(nac$fecha[nac$ente_id == s$ente_id[i]], 1, 4)
        w <- substr(dec$valor[dec$qid == q & dec$prop == "P569"], 1, 4)
        if (length(y) && length(w) && !any(y %in% w))
            return(r(q, "sin_enlace", "año de nacimiento distinto"))
        r(q, "aceptar", if (parlam) "nombre único + P39 parlamentario"
            else "nombre único + descripción de político español")
    })
    res <- do.call(rbind, filas)
    # un QID para dos entes (duplicados de la misma persona): no se enlaza
    dup <- res$decision == "aceptar" & res$qid %in% res$qid[
        duplicated(res$qid) & res$decision == "aceptar"]
    res$decision[dup] <- "sin_enlace"
    res$motivo[dup] <- "mismo QID para varios entes"
    if (!aplicar) return(res)
    for (k in which(res$decision == "aceptar")) {
        id <- nuevo_id("idp")
        .transaccion(con, {
            DBI::dbExecute(con, paste0("UPDATE identificador_propuesta SET ",
                "estado = 'descartada', verificado_por = ?, verificado_en = ?",
                " WHERE ente_id = ? AND sistema = 'wikidata' AND ",
                "estado = 'candidata' AND valor <> ?"),
                params = list(regla, .ahora(), res$ente_id[k], res$qid[k]))
            DBI::dbExecute(con, paste0("DELETE FROM identificador_propuesta ",
                "WHERE ente_id = ? AND sistema = 'wikidata' AND valor = ? ",
                "AND estado = 'candidata'"),
                params = list(res$ente_id[k], res$qid[k]))
            DBI::dbExecute(con, paste0("INSERT INTO identificador_propuesta ",
                "(id, ente_id, sistema, valor, metodo, puntuacion, detalle, ",
                "estado, creado_por, creado_en) VALUES (?, ?, 'wikidata', ?, ",
                "'nombre_unico_extracto', 1, ?, 'candidata', ?, ?)"),
                params = list(id, res$ente_id[k], res$qid[k], res$motivo[k],
                    regla, .ahora()))
        })
        verificar_identificador(con, id, verificador = regla)
    }
    .historial(con, "identificador_propuesta", regla, "regla_aplicada",
        list(aceptadas = sum(res$decision == "aceptar")))
    message("Regla ", regla, ": ", sum(res$decision == "aceptar"),
        " QID verificados")
    invisible(res)
}

# =============================================================================
# regla:wd-enlace-v3: por apellidos y nombre de pila compatible
# =============================================================================

# palabras de un nombre: sin tildes, «Mª»/«M.» = maria, guiones separados,
# sin partículas; los apellidos van al final
.we3_pal <- function(x) {
    x <- .fo_norm(x)
    x <- gsub("(^| )(mª|ma|m)( |$)", "\\1maria\\3", x)
    lapply(strsplit(x, " +"), function(w)
        w[!w %in% c("de", "del", "la", "las", "los", "y", "i", "e", "d",
            "l", "da", "do", "dos", "das", "van", "von")])
}

# variante → forma canónica del nombre de pila
.we3_variantes <- function(ruta = "modelo/verdad/nombres_variantes.csv") {
    v <- utils::read.csv(ruta, stringsAsFactors = FALSE)
    stats::setNames(.fo_norm(v$canon), .fo_norm(v$variante))
}

.we3_canon <- function(w, vr) {
    w <- sub(" .*$", "", w)
    ifelse(w %in% names(vr), unname(vr[w]), w)
}

#' Enlazar a Wikidata por apellidos, año de nacimiento y nombre de pila
#'
#' `regla:wd-enlace-v3`. Para las personas con ficha del Congreso aún sin
#' QID. El QID debe ser de político (descripción) o tener P39 parlamentario;
#' los apellidos de la base (los dos últimos, o el primero si Wikidata solo
#' lleva uno) deben ser los últimos de la etiqueta o de un alias; el nombre
#' de pila, igual, inicial o variante (`modelo/verdad/nombres_variantes.csv`);
#' el año de nacimiento, igual si consta en las dos partes. Un único
#' candidato y un QID libre; homónimos, sin enlazar.
#' @export
wikidata_regla_enlace_v3 <- function(con, aplicar = FALSE,
        regla = "regla:wd-enlace-v3",
        variantes = "modelo/verdad/nombres_variantes.csv") {
    vr <- .we3_variantes(variantes)
    s <- DBI::dbGetQuery(con, paste0(
        "SELECT e.id ente_id, e.nombre FROM ente e WHERE e.tipo = 'persona' ",
        "AND e.wikidata_qid IS NULL AND e.es_ejemplo = 0 AND e.id IN ",
        "(SELECT ente_id FROM congreso_ficha)"))
    pn <- .wd_personas_nombres()
    dec <- .wd_personas_decl()
    parl <- unique(dec$qid[dec$prop == "P39" &
        dec$valor %in% c("Q18171345", "Q19323171")])
    pol <- grepl("pol[ií]tic", pn$descripcion, ignore.case = TRUE)
    pn <- pn[(pol & pn$espana == "1") | pn$qid %in% parl, ]
    pn$lab <- ifelse(is.na(pn$etiqueta_es) | pn$etiqueta_es == "",
        pn$etiqueta_mul, pn$etiqueta_es)
    nom <- strsplit(paste(pn$lab, ifelse(is.na(pn$alias), "", pn$alias),
        sep = "|"), "|", fixed = TRUE)
    L <- data.frame(qid = rep(pn$qid, lengths(nom)), nombre = unlist(nom),
        stringsAsFactors = FALSE)
    w <- .we3_pal(L$nombre)
    L <- L[lengths(w) >= 2, ]
    w <- w[lengths(w) >= 2]
    n <- lengths(w)
    L$ap1 <- vapply(w, function(z) z[length(z)], "")
    L$ap2 <- vapply(w, function(z) if (length(z) >= 3) z[length(z) - 1] else
        NA_character_, "")
    L$dos <- ifelse(is.na(L$ap2), NA, paste(L$ap2, L$ap1))
    L$pila <- .we3_canon(vapply(w, function(z)
        paste(z[seq_len(length(z) - 1)], collapse = " "), ""), vr)
    L$pilas <- vapply(w, function(z) paste(.we3_canon(z[-length(z)], vr),
        collapse = "|"), "")
    L$ini <- substr(vapply(w, `[`, "", 1), 1, 1)
    sp <- .we3_pal(s$nombre)
    nac <- DBI::dbGetQuery(con, "SELECT ente_id, fecha FROM persona_nacimiento")
    asignado <- DBI::dbGetQuery(con,
        "SELECT wikidata_qid q FROM ente WHERE wikidata_qid IS NOT NULL")$q
    p569 <- dec[dec$prop == "P569", c("qid", "valor")]
    filas <- lapply(seq_len(nrow(s)), function(i) {
        z <- sp[[i]]
        r <- function(q, d, m) data.frame(ente_id = s$ente_id[i],
            nombre = s$nombre[i], qid = q, decision = d, motivo = m,
            stringsAsFactors = FALSE)
        if (length(z) < 3) return(r(NA_character_, "sin_enlace",
            "nombre demasiado corto"))
        a1 <- z[length(z) - 1]
        a2 <- z[length(z)]
        gp <- z[seq_len(length(z) - 2)]
        gpc <- .we3_canon(gp, vr)
        gpc_all <- unique(c(gpc, vapply(gp, function(g) .we3_canon(g, vr),
            "")))
        k <- L$ap1 %in% c(a1, a2)
        c1 <- L[k, ]
        if (!nrow(c1)) return(r(NA_character_, "sin_enlace",
            "ningún apellido igual entre los políticos de Wikidata"))
        # tipo A: los dos apellidos; B: solo el primero (etiqueta con un
        # apellido y nombre de pila contenido en el de la base); C: etiqueta
        # de dos palabras con el segundo apellido (exige año en las dos partes)
        ok <- vapply(seq_len(nrow(c1)), function(j) {
            pl <- strsplit(c1$pilas[j], "|", fixed = TRUE)[[1]]
            if (!length(pl)) return("")
            if (!is.na(c1$dos[j]) && c1$dos[j] == paste(a1, a2)) {
                pl <- pl[seq_len(length(pl) - 1)]
                if (length(pl) && (pl[1] == gpc[1] || pl[1] %in% gpc_all ||
                    (nchar(pl[1]) == 1 && substr(gp[1], 1, 1) == pl[1])))
                    return("A")
                return("")
            }
            if (c1$ap1[j] == a1 && all(pl %in% gpc_all |
                (nchar(pl) == 1 & substr(gp[1], 1, 1) == pl))) return("B")
            if (c1$ap1[j] == a2 && length(pl) == 1 && pl[1] == gpc[1])
                return("C")
            ""
        }, "")
        c1$tipo <- ok
        c1 <- c1[ok != "", ]
        if (!nrow(c1)) return(r(NA_character_, "sin_enlace",
            "apellidos iguales pero nombre de pila distinto"))
        y <- substr(nac$fecha[nac$ente_id == s$ente_id[i]], 1, 4)
        c1$anio_ok <- vapply(c1$qid, function(q) {
            w <- substr(p569$valor[p569$qid == q], 1, 4)
            !(length(y) && length(w)) || any(y %in% w)
        }, NA)
        c1$anio_ok <- c1$anio_ok & (c1$tipo != "C" | vapply(c1$qid,
            function(q) length(y) > 0 && any(y %in% substr(
                p569$valor[p569$qid == q], 1, 4)), NA))
        q <- unique(c1$qid[c1$anio_ok])
        if (!length(q)) return(r(paste(unique(c1$qid), collapse = "|"),
            "sin_enlace", "año de nacimiento distinto"))
        if (length(q) > 1) return(r(paste(q, collapse = "|"), "sin_enlace",
            "homónimos o varios candidatos"))
        if (q %in% asignado) return(r(q, "sin_enlace",
            "QID ya asignado a otro ente"))
        # sin año en alguna de las partes y nombre de pila solo por inicial:
        # demasiado débil
        w <- p569$valor[p569$qid == q]
        sin_anio <- !(length(y) && length(w))
        pila_ok <- any(c1$pila[c1$qid == q] == gpc[1] |
            c1$pilas[c1$qid == q] == paste(gpc, collapse = "|"))
        if (sin_anio && !any(c1$tipo[c1$qid == q] == "A"))
            return(r(q, "sin_enlace",
                "sin año de nacimiento y solo un apellido coincide"))
        if (sin_anio && !pila_ok) return(r(q, "sin_enlace",
            "sin año de nacimiento y nombre de pila solo compatible"))
        r(q, "aceptar", paste0("apellidos + nombre de pila compatible",
            if (!sin_anio) " + mismo año de nacimiento" else
                " (sin año en alguna parte)"))
    })
    res <- do.call(rbind, filas)
    dup <- res$decision == "aceptar" & res$qid %in% res$qid[
        duplicated(res$qid) & res$decision == "aceptar"]
    res$decision[dup] <- "sin_enlace"
    res$motivo[dup] <- "mismo QID para varios entes"
    if (!aplicar) return(res)
    for (k in which(res$decision == "aceptar")) {
        id <- nuevo_id("idp")
        .transaccion(con, {
            DBI::dbExecute(con, paste0("UPDATE identificador_propuesta SET ",
                "estado = 'descartada', verificado_por = ?, verificado_en = ?",
                " WHERE ente_id = ? AND sistema = 'wikidata' AND ",
                "estado = 'candidata' AND valor <> ?"),
                params = list(regla, .ahora(), res$ente_id[k], res$qid[k]))
            DBI::dbExecute(con, paste0("DELETE FROM identificador_propuesta ",
                "WHERE ente_id = ? AND sistema = 'wikidata' AND valor = ? ",
                "AND estado = 'candidata'"),
                params = list(res$ente_id[k], res$qid[k]))
            DBI::dbExecute(con, paste0("INSERT INTO identificador_propuesta ",
                "(id, ente_id, sistema, valor, metodo, puntuacion, detalle, ",
                "estado, creado_por, creado_en) VALUES (?, ?, 'wikidata', ?, ",
                "'apellidos_pila_anio', 1, ?, 'candidata', ?, ?)"),
                params = list(id, res$ente_id[k], res$qid[k], res$motivo[k],
                    regla, .ahora()))
        })
        verificar_identificador(con, id, verificador = regla)
    }
    .historial(con, "identificador_propuesta", regla, "regla_aplicada",
        list(aceptadas = sum(res$decision == "aceptar")))
    message("Regla ", regla, ": ", sum(res$decision == "aceptar"),
        " QID verificados")
    invisible(res)
}
