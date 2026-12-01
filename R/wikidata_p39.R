# =============================================================================
# wikidata_p39.R — Reglas generales de identidad con el cargo de Wikidata (P39)
#
# Complementan a wikidata_regla_identidad() (fichas_oficiales.R) con una señal
# que no depende de la fecha de nacimiento: el cargo parlamentario de Wikidata
# (P39 «diputado de España» Q18171345, «senador de España» Q19323171) con sus
# fechas, cruzado con las legislaturas en que la base documenta a la persona.
# Todo sale del extracto local del volcado; sin SPARQL ni API.
#
#   wikidata_regla_p39(con, aplicar)          personas sin QID ni propuesta
#   wikidata_regla_legislaturas_v2(con, aplicar)  candidatas ya propuestas
#
# Dudoso = sigue como candidata (no se verifica).
# =============================================================================

.P39_CARGO <- c(congreso_diputado = "Q18171345", senado_senador = "Q19323171")
.P39_VINCULO <- c(congreso_diputado = "diputado", senado_senador = "senador")

.p39_pal <- function(x)
    setdiff(strsplit(.fo_norm(x), " +")[[1]],
        c("de", "del", "la", "las", "los", "y", "i", "e", "mª", "ma"))

# fechas de cada legislatura general: voto y voto de la siguiente
.p39_legislaturas <-
    function(ruta = "modelo/legislaturas/elecciones_generales.csv") {
        el <- utils::read.csv(ruta, stringsAsFactors = FALSE)
        el <- el[el$tipo == "generales" & el$leg != "XVI", c("voto", "leg")]
        el <- rbind(data.frame(voto = c("1977-06-15", "1979-03-01"),
            leg = c("Constituyente", "I")), el)
        el <- el[order(el$voto), ]
        el$fin <- c(el$voto[-1], "2100-01-01")
        el
    }

# ¿algún intervalo P39 solapa la legislatura `l`? (sin fecha = abierto)
.p39_solapa <- function(iv, l, el) {
    e <- el[el$leg == l, ]
    if (!nrow(e)) return(FALSE)
    f <- function(x) sub("T.*$", "", sub("^\\+", "", ifelse(is.na(x), "", x)))
    s <- f(iv$inicio)
    t <- f(iv$fin)
    any((s == "" | s < e$fin) & (t == "" | t > e$voto))
}

#' Verificar QID por cargo parlamentario (P39) y legislaturas
#'
#' Regla `regla:p39_camara-v1`, sobre las personas sin QID ni propuesta
#' candidata que están en la base como diputados o senadores:
#'   1. todas las palabras (al menos dos) de la etiqueta o de un alias de
#'      Wikidata están en el nombre de la base (sin tildes ni «de/i/y»);
#'   2. ese QID tiene P39 de la cámara correspondiente y sus fechas solapan
#'      TODAS las legislaturas en que la base documenta a la persona;
#'   3. un único QID para la persona, un único candidato por QID y ninguno
#'      asignado ya a otro ente.
#' Con `aplicar = FALSE` solo devuelve la clasificación.
#' @export
wikidata_regla_p39 <- function(con, aplicar = FALSE,
        regla = "regla:p39_camara-v1") {
    pn <- data.table::as.data.table(.wd_personas_nombres())
    dec <- data.table::as.data.table(.wd_personas_decl())
    dec <- dec[dec$prop == "P39" & dec$valor %in% .P39_CARGO]
    pn <- pn[pn$qid %in% dec$qid]
    pn$lab <- ifelse(is.na(pn$etiqueta_es) | pn$etiqueta_es == "",
        pn$etiqueta_mul, pn$etiqueta_es)
    el <- .p39_legislaturas()
    sin <- DBI::dbGetQuery(con, "
        SELECT e.id, e.nombre, i.sistema
        FROM ente e
        JOIN ente_identificador i ON i.ente_id = e.id AND i.sistema IN
            ('congreso_diputado', 'senado_senador')
        WHERE e.tipo = 'persona' AND e.wikidata_qid IS NULL AND e.es_ejemplo =
            0 AND NOT EXISTS (SELECT 1 FROM identificador_propuesta p WHERE
            p.ente_id = e.id AND p.sistema = 'wikidata' AND p.estado =
            'candidata')")
    vin <- DBI::dbGetQuery(con,
        paste0("SELECT ente_a id, tipo, detalle FROM ente_vinculo WHERE tipo ",
            "IN ('diputado', 'senador')"))
    asignado <- DBI::dbGetQuery(con,
        "SELECT wikidata_qid q FROM ente WHERE wikidata_qid IS NOT NULL")$q
    filas <- list()
    for (i in seq_len(nrow(sin))) {
        cam <- sin$sistema[i]
        cargo <- .P39_CARGO[[cam]]
        v <- vin[vin$id == sin$id[i] & vin$tipo == .P39_VINCULO[[cam]], ]
        legs <- unique(unlist(lapply(regmatches(v$detalle,
            gregexpr("Leg\\. [A-Za-z]+", v$detalle)), function(x)
            sub("Leg\\. ", "", x))))
        if (!length(legs)) next
        np <- .p39_pal(sin$nombre[i])
        hit <- pn[vapply(strsplit(paste(pn$lab, pn$alias, sep = "|"), "\\|"),
            function(ls)
            any(vapply(ls, function(l) { w <- .p39_pal(l)
                length(w) >= 2 && all(w %in% np) }, NA)), NA), ]
        for (q in unique(hit$qid)) {
            iv <- dec[dec$qid == q & dec$valor == cargo]
            if (!nrow(iv)) next
            if (!all(vapply(legs, .p39_solapa, NA, iv = iv, el = el))) next
            filas[[length(filas) + 1]] <- data.frame(ente_id = sin$id[i],
                nombre = sin$nombre[i], qid = q,
                etiqueta = hit$lab[hit$qid == q][1], camara = cam,
                legs = paste(legs, collapse = ","))
        }
    }
    r <- if (length(filas)) do.call(rbind, filas) else data.frame()
    if (!nrow(r)) return(r)
    r$unico <- as.vector(table(r$ente_id)[r$ente_id]) == 1 &
        as.vector(table(r$qid)[r$qid]) == 1 & !r$qid %in% asignado
    r$decision <- ifelse(r$unico, "aceptar", "revisar")
    if (!aplicar) return(r)
    for (k in which(r$unico)) {
        id <- nuevo_id("idp")
        .transaccion(con, DBI::dbExecute(con, "INSERT INTO
                identificador_propuesta (id, ente_id, sistema, valor, metodo,
                puntuacion, detalle, estado, creado_por, creado_en)
            VALUES (?, ?, 'wikidata', ?, 'p39_camara+legislaturas', 1, ?,
                'candidata', ?, ?)",
            params = list(id, r$ente_id[k], r$qid[k],
                sprintf(paste0("Wikidata: %s · leg. en base: %s · P39 %s ",
                    "solapa todas (volcado 20261026)"), r$etiqueta[k],
                    r$legs[k], if (r$camara[k] == "congreso_diputado")
                    "diputado de España" else "senador de España"),
                regla, .ahora())))
        verificar_identificador(con, id, verificador = regla)
    }
    .historial(con, "identificador_propuesta", regla, "regla_aplicada",
        list(aceptadas = sum(r$unico)))
    message("Regla ", regla, ": ", sum(r$unico), " QID verificados")
    invisible(r)
}

#' Verificar candidatas con legislaturas contenidas y año de nacimiento
#' compatible
#'
#' Regla `regla:legislaturas_contenidas-v2`. Sobre las candidatas que
#' [wikidata_regla_identidad()] deja en «revisar»: el nombre coincide, el QID
#' es único para la persona, las legislaturas de la base están todas entre las
#' de Wikidata (Wikidata puede tener más), al menos una común, y la fecha de
#' nacimiento oficial o falta o difiere de P569 solo en la misma anualidad
#' (la fecha oficial es la que se publica). Distinta anualidad, QID repetido o
#' varias propuestas: siguen candidatas.
#' @export
wikidata_regla_legislaturas_v2 <- function(con, aplicar = FALSE,
        regla = "regla:legislaturas_contenidas-v2") {
    p <- wikidata_regla_identidad(con)
    d <- DBI::dbGetQuery(con,
        paste0("SELECT id, detalle FROM identificador_propuesta WHERE sistema ",
            "= 'wikidata' AND estado = 'candidata'"))
    p$detalle <- d$detalle[match(p$id, d$id)]
    legs <- function(x, et) { re <- paste0("^.*", et, ":\\s*([^·]*).*$")
        v <- ifelse(grepl(re, x), sub(re, "\\1", x), "")
        lapply(strsplit(trimws(v), ","), function(z)
            trimws(z[nzchar(trimws(z))])) }
    lb <- legs(p$detalle, "leg\\. en base")
    lw <- legs(p$detalle, "leg\\. en Wikidata")
    p$contenidas <- mapply(function(a, b) length(a) > 0 && all(a %in% b), lb,
        lw)
    p$motivo_ok <- p$motivo %in% c("QID sin P569") |
        grepl("^P569 distinta \\(mismo a", p$motivo) |
        grepl("^sin fecha oficial", p$motivo)
    p$decision2 <- ifelse(p$decision == "revisar" & p$contenidas & p$motivo_ok &
        p$nombre_coincide != "no", "aceptar", "revisar")
    r <- p[p$decision2 == "aceptar",
        c("id", "ente_id", "nombre", "qid", "etiqueta", "motivo", "detalle")]
    if (!aplicar) return(r)
    for (id in r$id) verificar_identificador(con, id, verificador = regla)
    .historial(con, "identificador_propuesta", regla, "regla_aplicada",
        list(aceptadas = nrow(r)))
    message("Regla ", regla, ": ", nrow(r), " QID verificados")
    invisible(r)
}
