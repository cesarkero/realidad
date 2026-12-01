# Alta de personas que la prensa nombra (regla:personas-prensa-v1; p. ej.
# Colau no salía en AHORA).
#
# AHORA y la detección de menciones solo ven a quien tiene ficha (`ente`).
# Esta regla da ficha a los políticos que el proyecto ya conoce por Wikidata
# (`parentesco_item`, politico = 1) y aún no la tienen, cuando su nombre
# (etiqueta de Wikidata, dos palabras o más) sale como palabra completa en
# el título de `min_titulares` piezas o publicaciones de `min_medios`
# canales distintos en las últimas `horas`. Al dar el alta enlaza sus
# menciones de todo el archivo; las nuevas las detecta medios_claves(), que
# lee el nombre de estas fichas. Los alias cortos («Colau») van a mano en
# modelo/medios/alias.csv. Lo que no deba tener ficha, en
# modelo/medios/personas_prensa_excluir.csv (qid, nota).

# Etiqueta como palabra completa dentro de cada texto.
.pp_casa <- function(etiqueta, texto) {
    pre <- grepl(etiqueta, texto, fixed = TRUE)
    pre[pre] <- grepl(paste0("(?<!\\p{L})\\Q", etiqueta, "\\E(?!\\p{L})"),
        texto[pre], perl = TRUE)
    pre
}

#' Fichas para los políticos que la prensa nombra
#'
#' @param horas Ventana hacia atrás.
#' @param min_titulares,min_medios Umbral: títulos y canales distintos.
#' @param aplicar `FALSE` solo dice a quién daría de alta.
#' @return data.frame qid, nombre, titulares, medios, ente_id.
#' @export
personas_prensa <- function(con, horas = 72, min_titulares = 2,
        min_medios = 2, aplicar = TRUE,
        excluir = "modelo/medios/personas_prensa_excluir.csv") {
    desde <- format(Sys.time() - horas * 3600, "%Y-%m-%dT%H:%M:%SZ",
        tz = "UTC")
    pool <- DBI::dbGetQuery(con, "SELECT DISTINCT p.qid, p.etiqueta
        FROM parentesco_item p
        WHERE p.politico = 1 AND p.ente_id IS NULL
            AND NOT EXISTS (SELECT 1 FROM ente e
                WHERE e.wikidata_qid = p.qid OR e.nombre = p.etiqueta)")
    pool <- pool[grepl("\\S\\s+\\S", pool$etiqueta) &
        !duplicated(pool$etiqueta), ]
    if (file.exists(excluir))
        pool <- pool[!pool$qid %in% utils::read.csv(excluir,
            colClasses = "character", encoding = "UTF-8")$qid, ]
    tit <- rbind(
        DBI::dbGetQuery(con, "SELECT canal_id, titulo AS texto FROM pieza
            WHERE publicado_en >= ? AND titulo IS NOT NULL",
            params = list(desde)),
        DBI::dbGetQuery(con, "SELECT canal_id, texto FROM publicacion
            WHERE publicado_en >= ? AND texto IS NOT NULL
                AND tipo <> 'republicacion'", params = list(desde)))
    vacio <- data.frame(qid = character(0), nombre = character(0),
        titulares = integer(0), medios = integer(0), ente_id = character(0))
    if (!nrow(pool) || !nrow(tit)) return(vacio)
    cuenta <- lapply(seq_len(nrow(pool)), function(i) {
        h <- .pp_casa(pool$etiqueta[i], tit$texto)
        c(sum(h), length(unique(tit$canal_id[h])))
    })
    pool$titulares <- vapply(cuenta, `[`, 0, 1)
    pool$medios <- vapply(cuenta, `[`, 0, 2)
    x <- pool[pool$titulares >= min_titulares & pool$medios >= min_medios, ]
    # ficha ya existente con el nombre largo («Salvador Illa i Roca», sin
    # qid): no se duplica; se avisa para enlazarla a mano
    pn <- DBI::dbGetQuery(con, "SELECT nombre FROM ente
        WHERE tipo = 'persona' AND es_ejemplo = 0")$nombre
    ya <- vapply(x$etiqueta, function(e) {
        w <- strsplit(e, "\\s+")[[1]]
        any(grepl(paste0("(?<!\\p{L})", paste0("\\Q", w, "\\E",
            collapse = "(?!\\p{L}).*(?<!\\p{L})"), "(?!\\p{L})"), pn,
            perl = TRUE))
    }, NA)
    if (any(ya)) message("personas-prensa: con ficha parecida, sin alta: ",
        paste(x$etiqueta[ya], collapse = ", "))
    x <- x[!ya, ]
    if (!nrow(x)) return(vacio)
    # fallecidos (P570 en el extracto local de Wikidata): sin ficha; se
    # apuntan en la lista de exclusión para no volver a mirarlos
    wd <- tryCatch(wikidata_ficha_descargar(x$qid), error = function(e) NULL)
    if (is.null(wd)) {
        message("personas-prensa: sin extracto de Wikidata, no se da alta")
        return(vacio)
    }
    muertos <- unique(wd$qid[wd$prop == "P570"])
    if (length(muertos)) {
        ex <- data.frame(qid = muertos, nota = paste0(
            x$etiqueta[match(muertos, x$qid)],
            "; fallecido (Wikidata P570), regla:personas-prensa-v1 ",
            format(Sys.Date())))
        if (aplicar) utils::write.table(ex, excluir, sep = ",",
            row.names = FALSE, col.names = !file.exists(excluir),
            append = file.exists(excluir), fileEncoding = "UTF-8",
            qmethod = "double")
        x <- x[!x$qid %in% muertos, ]
        if (!nrow(x)) return(vacio)
    }
    x <- data.frame(qid = x$qid, nombre = x$etiqueta,
        titulares = x$titulares, medios = x$medios,
        ente_id = NA_character_)
    if (!aplicar) return(x)
    antes <- Sys.getenv("REALIDAD_USUARIO", NA)
    Sys.setenv(REALIDAD_USUARIO = "regla:personas-prensa-v1")
    on.exit(if (is.na(antes)) Sys.unsetenv("REALIDAD_USUARIO") else
        Sys.setenv(REALIDAD_USUARIO = antes), add = TRUE)
    for (i in seq_len(nrow(x))) {
        x$ente_id[i] <- alta_ente(con, "persona", x$nombre[i],
            wikidata_qid = x$qid[i], alias = x$nombre[i],
            descripcion = sprintf(paste("Alta por regla:personas-prensa-v1:",
                "%d títulos de %d canales en %d h"), x$titulares[i],
                x$medios[i], horas))
        DBI::dbExecute(con, "UPDATE parentesco_item SET ente_id = ?
            WHERE qid = ?", params = list(x$ente_id[i], x$qid[i]))
        menciones_enlazar(con, x$ente_id[i], x$nombre[i])
    }
    # foto de Commons (autor y licencia de la página /wiki/File:, con pausa)
    tryCatch(wikidata_imagenes_pagina(con, qids = x$qid),
        error = function(e) message("personas-prensa, fotos: ",
            conditionMessage(e)))
    message("personas-prensa: ", nrow(x), " altas (",
        paste(x$nombre, collapse = ", "), ")")
    x
}

#' Enlaza las menciones de todo el archivo de una ficha nueva
#'
#' Busca las claves (nombre completo o alias) en piezas y publicaciones ya
#' guardadas, con las mismas reglas que la detección de cada día
#' (.menciones), y añade lo que falte en `pieza_ente` y `publicacion_ente`.
#' @return número de filas añadidas, invisible.
#' @export
menciones_enlazar <- function(con, ente_id, claves) {
    cl <- data.frame(clave = claves, ente_id = ente_id, via = "alias",
        pila = NA_character_)
    patron <- DBI::dbQuoteString(con, paste0("%", claves, "%"))
    filtro <- function(campo)
        paste(campo, "LIKE", patron, collapse = " OR ")
    pz <- DBI::dbGetQuery(con, sprintf("SELECT id, titulo, descripcion
        FROM pieza WHERE %s OR %s", filtro("titulo"),
        filtro("descripcion")))
    pb <- DBI::dbGetQuery(con, sprintf("SELECT id, texto AS titulo,
            NULL AS descripcion FROM publicacion
        WHERE tipo <> 'republicacion' AND (%s)", filtro("texto")))
    m1 <- if (nrow(pz)) .menciones(pz, cl)
    m2 <- if (nrow(pb)) .menciones(pb, cl)
    n <- 0L
    .transaccion(con, {
        if (!is.null(m1)) {
            ya <- DBI::dbGetQuery(con, "SELECT pieza_id FROM pieza_ente
                WHERE ente_id = ?", params = list(ente_id))$pieza_id
            m1 <- m1[!m1$pieza_id %in% ya, c("pieza_id", "ente_id", "campo",
                "clave")]
            if (nrow(m1)) DBI::dbAppendTable(con, "pieza_ente", m1)
            n <- n + nrow(m1)
        }
        if (!is.null(m2)) {
            ya <- DBI::dbGetQuery(con, "SELECT publicacion_id FROM
                publicacion_ente WHERE ente_id = ?",
                params = list(ente_id))$publicacion_id
            m2 <- m2[!m2$pieza_id %in% ya, ]
            if (nrow(m2)) DBI::dbAppendTable(con, "publicacion_ente",
                data.frame(publicacion_id = m2$pieza_id,
                    ente_id = m2$ente_id, clave = m2$clave))
            n <- n + nrow(m2)
        }
        .historial(con, "ente", ente_id, "menciones_enlazar",
            list(claves = claves, filas = n))
    })
    message("menciones_enlazar ", ente_id, ": ", n, " filas")
    invisible(n)
}
