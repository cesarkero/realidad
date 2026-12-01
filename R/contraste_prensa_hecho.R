# regla:prensa-hecho-v1: un HECHO sin cifra
# («Hacienda vendió un edificio a un fondo», «X votó en contra de Y»)
# se contrasta por prensa cuando >= 3 GRUPOS editoriales distintos de
# modelo/medios/prensa_mayoritaria.csv lo cuentan POR SU CUENTA:
#   quién (actor), qué (familia de verbo) y sobre qué (>= 2 palabras del objeto)
#   en la misma frase, sin atribuirlo a un orador ni entrecomillarlo.
# coincide_prensa: >= 3 grupos lo afirman. no_coincide_prensa: >= 3 grupos lo
# niegan (negación junto al verbo). Si no, nada: sigue pendiente.
# No es fuente oficial: el hecho sigue en la vigilancia semanal por si aparece
# la oficial. Reglas (actores, verbos, negación, atribución) en
# modelo/contraste/prensa_hecho.csv.
# Descubrimiento: GDELT DOC 2.0 (prensa_buscar); páginas con robots.txt y pausa
# (.pr_pagina). Con GDELT en 429 devuelve «GDELT no responde» y no fuerza nada.

#' Descompone un hecho en quién, qué y sobre qué
#' @export
prensa_hecho_extraer <- function(literal,
    reglas = utils::read.csv(file.path(.raiz(),
        "modelo/contraste/prensa_hecho.csv"), encoding = "UTF-8",
        stringsAsFactors = FALSE)) {
    hit <- function(tipo) {
        r <- reglas[reglas$tipo == tipo, ]
        r[vapply(r$patron,
            function(p) grepl(p, literal, perl = TRUE, ignore.case = TRUE),
            TRUE), ]
    }
    a <- hit("actor")
    v <- hit("verbo")
    pal <- .pr_palabras(literal)
    quita <- tolower(stringi::stri_trans_general(unlist(strsplit(paste(a$clave,
        v$clave, "gobierno"), " ")), "Latin-ASCII"))
    pal <- pal[!vapply(pal, function(w) any(startsWith(w, substr(quita, 1, 5))),
        TRUE)]
    list(actor = a, verbo = v, objeto = utils::head(pal[order(-nchar(pal))], 5))
}

#' ¿Una noticia afirma (o niega) el hecho por su cuenta? Devuelve la frase y
#' «afirma»/«niega», o NULL
#' @export
prensa_hecho_evalua <- function(texto, h,
    reglas = utils::read.csv(file.path(.raiz(),
        "modelo/contraste/prensa_hecho.csv"), encoding = "UTF-8",
        stringsAsFactors = FALSE)) {
    if (!nrow(h$actor) || !nrow(h$verbo) || length(h$objeto) < 2) return(NULL)
    ss <- unlist(strsplit(texto, "(?<=[.!?])\\s+|\n", perl = TRUE))
    ss <- ss[nchar(ss) > 30]
    atrib <- reglas$patron[reglas$tipo == "atribucion"][1]
    neg <- reglas$patron[reglas$tipo == "negacion"][1]
    for (s in ss) {
        if (!any(vapply(h$actor$patron,
            function(p) grepl(p, s, perl = TRUE, ignore.case = TRUE),
            TRUE))) next
        vm <- vapply(h$verbo$patron,
            function(p) regexpr(p, s, perl = TRUE, ignore.case = TRUE)[1], 1L)
        if (all(vm < 0)) next
        if (sum(.pr_palabras(s) %in% h$objeto) < 2) next
        if (grepl(atrib, s, perl = TRUE, ignore.case = TRUE)) next
        k <- min(vm[vm > 0])
        previo <- substr(s, max(1, k - 40), k + 5)
        return(list(frase = trimws(s),
            veredicto = if (grepl(neg, previo, perl = TRUE,
                ignore.case = TRUE)) "niega" else "afirma"))
    }
    NULL
}

#' Contrasta por prensa hechos sin cifra
#'
#' @param ids ids de `afirmacion`. @param escribir FALSE = en seco. @param
#'   buscar función de descubrimiento (por defecto `prensa_buscar`; se puede
#'   inyectar para pruebas).
#' @param pagina función que devuelve list(ok, texto, doc, sha) (por defecto
#'   `.pr_pagina`).
#' @return data.frame id, estado propuesto, motivo
#' @export
prensa_hecho_contrastar <- function(con, ids, escribir = FALSE,
    autor = "regla:prensa-hecho-v1", buscar = prensa_buscar,
    pagina = .pr_pagina, ventana_dias = 90) {
    medios <- prensa_medios()
    a <- DBI::dbGetQuery(con, sprintf("SELECT a.id, a.literal,
            substr(COALESCE(p.publicado_en,
                    a.fecha_dicho, a.creado_en),1,10) emision
        FROM afirmacion a
        LEFT JOIN transcripcion tr ON tr.id =
            substr(a.origen_id,1,instr(a.origen_id,'#')-1)
        LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id
        WHERE a.id IN (%s)", .lista_sql(ids)))
    a <- a[!duplicated(a$id), ]
    res <- lapply(seq_len(nrow(a)), function(i) {
        h <- prensa_hecho_extraer(a$literal[i])
        f <- as.Date(a$emision[i])
        if (!nrow(h$actor) || !nrow(h$verbo) || length(h$objeto) <
            2) return(data.frame(id = a$id[i], estado = NA,
                motivo = paste0("No se distingue quién, qué y sobre qué (",
                    "falta actor, verbo conocido o 2 palabras de objeto)."),
                doc = NA))
        if (f < Sys.Date() -
            100) return(data.frame(id = a$id[i], estado = NA,
                motivo = paste0("Fuera de la ventana de GDELT (~3 meses): ",
                    "solo a mano."), doc = NA))
        n <- tryCatch(buscar(paste(h$actor$clave[1], h$verbo$clave[1],
            paste(h$objeto[1:2], collapse = " ")), f - ventana_dias, f + 7,
            medios), error = function(e) NULL)
        if (is.null(n)) return(data.frame(id = a$id[i], estado = NA,
            motivo = "GDELT no responde (429 o tiempo agotado): se reintenta.",
            doc = NA))
        n <- n[!duplicated(n$url), ]
        ev <- list()
        for (k in seq_len(min(nrow(n), 12))) {
            pg <- pagina(con, n$url[k], n$medio[k])
            if (!isTRUE(pg$ok)) next
            e <- prensa_hecho_evalua(pg$texto, h)
            if (is.null(e)) next
            gr <- if (grepl("\\(EFE\\)",
                pg$texto)) "Agencia EFE" else if (grepl("(?i)europa press",
                    substr(pg$texto, 1, 300),
                    perl = TRUE)) "Europa Press" else n$grupo[k]
            ev[[length(ev) + 1]] <- data.frame(url = n$url[k],
                fecha = n$fecha[k], medio = n$medio[k], grupo = gr,
                frase = e$frase, v = e$veredicto, sha = pg$sha %||% NA,
                doc = pg$doc %||% NA)
        }
        ev <- if (length(ev)) do.call(rbind, ev) else NULL
        mk <- function(s) paste(sprintf("%s (%s, %s): «%s» [%s]", s$medio,
            s$grupo, s$fecha, substr(s$frase, 1, 200), s$url), collapse = " | ")
        if (!is.null(ev)) for (v in c("afirma", "niega")) {
            s <- ev[ev$v == v, ]
            s <- s[!duplicated(s$grupo), ]
            if (nrow(s) >= 3) return(data.frame(
                id = a$id[i],
                estado = if (v ==
                    "afirma") "coincide_prensa" else "no_coincide_prensa",
                doc = s$doc[1],
                motivo = paste0("Porque ", nrow(s), " noticias de ", nrow(s),
                    " grupos editoriales distintos ",
                    if (v ==
                        "afirma") "cuentan por su cuenta que " else
                            "niegan que ", h$actor$clave[1], " (",
                            h$verbo$clave[1], ", ", paste(h$objeto[1:2],
                            collapse = "/"), "): ", mk(s),
                            ". No es fuente oficial: se sigue buscando ",
                            "(regla:prensa-hecho-v1; sin verificar).")
            ))
        }
        data.frame(id = a$id[i], estado = NA,
            motivo = sprintf(paste0("Sin 3 grupos que lo afirmen o lo ",
                "nieguen por su cuenta (%d noticias leídas, %d con actor, ",
                "verbo y objeto)."), min(nrow(n), 12),
                if (is.null(ev)) 0L else nrow(ev)), doc = NA)
    })
    r <- do.call(rbind, res)
    if (escribir) for (i in which(!is.na(r$estado))) {
        if (!.pr_estado_ok(con, r$estado[i])) next
        DBI::dbExecute(con,
            paste0("UPDATE afirmacion SET estado = ?, nota_contraste = ?, ",
                "documento_id = ?, contrastado_por = ? WHERE id = ? AND ",
                "verificado_por IS NULL"),
            params = list(r$estado[i], r$motivo[i], r$doc[i], autor, r$id[i]))
        DBI::dbExecute(con,
            "DELETE FROM contraste_cifra WHERE afirmacion_id = ?",
            params = list(r$id[i]))
        contraste_cifra_escribir(con, r$id[i],
            list(list(cifra_dicha = "(hecho sin cifra)",
                veredicto = if (r$estado[i] ==
                    "coincide_prensa") "coincide" else "no_coincide",
                seguridad = "baja", porque = substr(r$motivo[i], 1, 480),
                documento_id = r$doc[i])), autor = autor)
    }
    r
}
