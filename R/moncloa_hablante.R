# =============================================================================
# moncloa_hablante.R  —  Quién habla en cada turno de las ruedas de prensa de
# La Moncloa (regla:moncloa-hablante-v1)
#
# `transcripcion_oficial_turno.hablante` es texto («Portavoz», «Ministro de
# Hacienda, Arcadi España», «Vicepresidenta segunda y ministra de Trabajo y
# Economía Social»…), no un ente. Esta regla pública
# (modelo/hoy/moncloa_hablante.csv) lo resuelve, sin escribir en la base, por
# estos caminos y en este orden; lo que no resuelve sin dudas queda sin
# atribuir y no se muestra:
#   1. excluir:  preguntas de periodistas («Nombre (Medio)»), «Pregunta», la
#      Familia Real y similares: no son declaración del Gobierno;
#   2. nombre:   el nombre al final del hablante («…y portavoz del Gobierno,
#      Elma Saiz») → la única persona cuyo nombre contiene todas sus palabras
#      (primero entre quienes tienen biografía de La Moncloa);
#   3. documento: un hablante solo con cargo («Ministro de Hacienda»,
#      «Portavoz») → el nombre que lleva ese mismo cargo en otro turno del
#      mismo documento, si es uno solo;
#   4. cercanos: si no, el nombre con ese cargo en documentos de ±60 días,
#      si es uno solo (cargo vigente en esas fechas);
#   5. presidente: «Presidente» en una intervención del presidente cuyo título
#      nombra a la persona de la fila `presidente` vigente en la fecha o no
#      anuncia a otro mandatario (`otro_titulo`: comparecencias conjuntas).
# Todo «sin verificar» (asistente:claude); sin escribir en la base.
#
# API pública:
#   moncloa_turnos_atribuidos()
# =============================================================================

.mh_norm <- function(x) {
    x <- tolower(stringi::stri_trans_general(as.character(x), "Latin-ASCII"))
    trimws(gsub("[^a-z0-9 ]+", " ", x))
}

# Cargo sin género ni signos, para casar «Ministra de X» con «Ministro de X»
.mh_cargo <- function(x) {
    x <- .mh_norm(x)
    x <- gsub("\\b(ministr)a\\b", "\\1o", x)
    x <- gsub("\\b(vicepresident)a\\b", "\\1e", x)
    x <- gsub("\\b(president)a\\b", "\\1e", x)
    x <- gsub("\\bportavoz del gobierno\\b", "portavoz", x)
    x <- gsub("\\b(ministro|ministra) portavoz\\b", "portavoz", x)
    trimws(gsub("\\s+", " ", x))
}

# Nombre al final del hablante tras una coma o un punto
.mh_nombre <- function(h) {
    m <- regexec(paste0("[,.]\\s+((?:[A-ZÁÉÍÓÚÑ][\\p{L}'-]+)(?:\\s+(?:de|del",
        "|de la|i|y)?\\s*[A-ZÁÉÍÓÚÑ][\\p{L}'-]+)+)\\s*$"), h, perl = TRUE)
    r <- regmatches(h, m)
    vapply(r, function(z) if (length(z)) z[2] else NA_character_, "")
}

# Primeras frases con contenido hasta `max` caracteres (como una declaración)
.mh_extracto <- function(texto, max = 392) {
    fr <- stringi::stri_split_regex(trimws(texto), "(?<=[.?!…])\\s+")[[1]]
    util <- nchar(fr) >= 60 & !grepl(
        "^(Bueno,? )?(buenos|buenas|muchas gracias|gracias|vamos|pues)\\b",
        fr, ignore.case = TRUE, perl = TRUE)
    fr <- if (any(util)) fr[which(util)[1]:length(fr)] else fr
    out <- character(0)
    for (f in fr) {
        if (sum(nchar(out)) + length(out) + nchar(f) > max && length(out)) break
        out <- c(out, f)
    }
    x <- paste(out, collapse = " ")
    if (nchar(x) > max) x <- paste0(substr(x, 1, max - 1), "…")
    x
}

#' Turnos de La Moncloa atribuidos a una persona
#'
#' @param con Conexión (solo lectura basta).
#' @param desde Fecha mínima (AAAA-MM-DD) de los turnos devueltos.
#' @param reglas CSV de la regla (`accion`, `patron`, `valor`, `desde`,
#'   `hasta`, `nota`).
#' @param min_car Longitud mínima de un turno para valer como declaración.
#' @param max_turnos Turnos como mucho por persona y documento.
#' @return `data.frame` con `ente_id`, `fecha`, `n`, `texto`, `url`,
#'   `titulo`, `como` (camino de la regla); y el atributo `resumen`.
#' @export
moncloa_turnos_atribuidos <- function(con, desde = "2018-01-01",
        reglas = "modelo/hoy/moncloa_hablante.csv", min_car = 140,
        max_turnos = 3) {
    rg <- utils::read.csv(reglas, colClasses = "character",
        encoding = "UTF-8", comment.char = "#")
    pats <- function(a) rg$patron[rg$accion == a]
    t <- DBI::dbGetQuery(con, "SELECT t.transcripcion_oficial_id AS doc,
            t.n, t.hablante, t.texto, o.fecha, o.tipo, o.url, o.titulo
        FROM transcripcion_oficial_turno t
        JOIN transcripcion_oficial o ON o.id = t.transcripcion_oficial_id
        ORDER BY o.fecha, t.transcripcion_oficial_id, t.n")
    t$hablante[is.na(t$hablante)] <- ""
    excl <- Reduce(`|`, lapply(pats("excluir"), grepl, t$hablante,
        perl = TRUE), FALSE)
    t$nombre <- .mh_nombre(t$hablante)
    t$cargo <- .mh_cargo(t$hablante)
    k <- !is.na(t$nombre)
    t$cargo[k] <- .mh_cargo(substr(t$hablante[k], 1,
        nchar(t$hablante[k]) - nchar(t$nombre[k]) - 1))

    # nombre → ente: todas sus palabras en el nombre de una sola persona
    personas <- DBI::dbGetQuery(con,
        "SELECT id, nombre FROM ente WHERE tipo = 'persona' AND es_ejemplo = 0")
    bio <- DBI::dbGetQuery(con, "SELECT DISTINCT t.ente_id AS id
        FROM trayectoria t JOIN fuente f ON f.id = t.fuente_id
        WHERE f.titulo LIKE 'La Moncloa: biograf%'")$id
    toks_p <- strsplit(.mh_norm(personas$nombre), " ")
    ente_de <- function(nm) {
        w <- setdiff(strsplit(.mh_norm(nm), " ")[[1]], c("de", "del", "la",
            "i", "y"))
        if (length(w) < 2) return(NA_character_)
        ok <- vapply(toks_p, function(x) all(w %in% x), NA)
        c1 <- personas$id[ok]
        if (length(c1) > 1 && any(c1 %in% bio)) c1 <- c1[c1 %in% bio]
        if (length(c1) == 1) c1 else NA_character_
    }
    nombres <- unique(stats::na.omit(t$nombre))
    mapa <- setNames(vapply(nombres, ente_de, ""), nombres)
    t$ente <- unname(mapa[t$nombre])
    t$como <- ifelse(is.na(t$ente), NA_character_, "nombre")
    t$ente[excl] <- NA_character_
    t$como[excl] <- NA_character_

    # cargo → persona, por documento y en documentos cercanos
    nom <- t[!is.na(t$ente) & !excl, c("doc", "fecha", "cargo", "ente")]
    # quien lleva «portavoz» en su cargo lo es también como «Portavoz»
    pv <- t[!is.na(t$ente) & !excl & grepl("portavoz", t$cargo),
        c("doc", "fecha", "cargo", "ente")]
    pv$cargo <- "portavoz"
    nom <- rbind(nom, pv)
    nom <- nom[!duplicated(nom), ]
    nom_por_doc <- split(nom, nom$doc)
    falta <- which(is.na(t$ente) & !excl & nzchar(t$cargo) &
        is.na(t$nombre))
    for (i in falta) {
        d <- nom_por_doc[[t$doc[i]]]
        r <- unique(d$ente[d$cargo == t$cargo[i]])
        if (length(r) == 1) {
            t$ente[i] <- r
            t$como[i] <- "documento"
            next
        }
        if (length(r) > 1) next
        f <- as.Date(t$fecha[i])
        c2 <- nom[nom$cargo == t$cargo[i] &
            abs(as.numeric(as.Date(nom$fecha) - f)) <= 60, ]
        r <- unique(c2$ente)
        if (length(r) == 1) {
            t$ente[i] <- r
            t$como[i] <- "cercanos"
        }
    }
    # presidente, vigente en la fecha
    pr <- rg[rg$accion == "presidente", ]
    for (j in seq_len(nrow(pr))) {
        e <- ente_de(pr$valor[j])
        k <- grepl(pr$patron[j], t$hablante, perl = TRUE) &
            t$tipo %in% strsplit(pr$nota[j], "\\|")[[1]] &
            (grepl(strsplit(pr$valor[j], " ")[[1]][2], t$titulo,
                fixed = TRUE) | !Reduce(`|`, lapply(pats("otro_titulo"),
                grepl, t$titulo, perl = TRUE), FALSE)) &
            t$fecha >= pr$desde[j] &
            (is.na(pr$hasta[j]) | !nzchar(pr$hasta[j]) |
                t$fecha <= pr$hasta[j]) & is.na(t$ente) & !excl
        t$ente[k] <- e
        t$como[k] <- "presidente"
    }

    res <- t[!is.na(t$ente) & t$fecha >= desde, ]
    res <- res[nchar(res$texto) >= min_car, ]
    res <- res[order(res$ente, res$doc, -nchar(res$texto)), ]
    res <- res[stats::ave(seq_len(nrow(res)), res$ente, res$doc,
        FUN = seq_along) <= max_turnos, ]
    res <- res[order(res$fecha, res$doc, res$n), ]
    out <- data.frame(ente_id = res$ente, fecha = res$fecha, n = res$n,
        texto = vapply(res$texto, .mh_extracto, "", USE.NAMES = FALSE),
        url = res$url, titulo = res$titulo, hablante = res$hablante,
        como = res$como, stringsAsFactors = FALSE)
    attr(out, "resumen") <- list(turnos = nrow(t), sin_pregunta = sum(!excl),
        atribuidos = sum(!is.na(t$ente)), personas = length(unique(
            stats::na.omit(t$ente))), por_camino = table(t$como))
    out
}

# Filas con el formato de las declaraciones de hoy_exportar()
.hoy_moncloa <- function(con, desde) {
    x <- moncloa_turnos_atribuidos(con, desde = desde)
    data.frame(hablante_id = x$ente_id, texto_literal = x$texto,
        nivel = NA_integer_, fuente_titulo = x$titulo,
        url_original = x$url, fecha_publicacion = x$fecha,
        origen = rep("regla:moncloa-hablante-v1", nrow(x)),
        stringsAsFactors = FALSE)
}
