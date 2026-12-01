# =============================================================================
# Regla de prensa (regla:prensa-v1), capa «fuente citada» y vigilancia
# de la fuente oficial. Todo público y sin LLM; con los mismos datos, el mismo
# resultado.
#
# PRENSA: una cifra queda «contrastada por prensa» solo si, sin fuente oficial,
#   (1) hay >= 3 noticias de medios de modelo/medios/prensa_mayoritaria.csv,
#   (2) de >= 3 GRUPOS editoriales distintos (una noticia que reproduce un
#   teletipo
#       de EFE o Europa Press cuenta como la agencia),
#   (3) cada noticia AFIRMA el dato por su cuenta: la frase con la cifra no
#   atribuye
#       lo dicho a un político, al Gobierno o a un partido, ni va entrecomillada
#       (una noticia que solo repite lo que dijo el político no corrobora nada),
#   (4) misma magnitud (>= 2 palabras clave en común con la frase) y cifra
#   dentro
#       de la tolerancia (3 % por defecto; la de indicadores.csv si la tiene).
# Estados nuevos (migración propuesta en notas/propuesta_migracion_prensa.sql,
# no aplicada):
#   coincide_prensa, no_coincide_prensa, coincide_fuente_citada,
#   no_coincide_fuente_citada.
# Descubrimiento: GDELT DOC 2.0 (índice abierto, 1 petición cada 5 s; solo los
# últimos ~3 meses);
# después, la página, si robots.txt lo permite. Lo que no se pueda, «solo a
# mano».
# =============================================================================

.pr_estados <- c("coincide_prensa", "no_coincide_prensa",
    "coincide_fuente_citada", "no_coincide_fuente_citada")

# ¿el esquema acepta ya el estado? (el CHECK de `afirmacion`)
.pr_estado_ok <- function(con, estado) {
    s <- DBI::dbGetQuery(con,
        "SELECT sql FROM sqlite_master WHERE name = 'afirmacion'")$sql
    grepl(paste0("'", estado, "'"), s, fixed = TRUE)
}

#' Medios de la lista pública de prensa mayoritaria
#' @export
prensa_medios <- function(ruta = file.path(.raiz(),
    "modelo/medios/prensa_mayoritaria.csv"))
    utils::read.csv(ruta, encoding = "UTF-8", stringsAsFactors = FALSE)

# robots.txt: lector común (R/fuentes_red.R); NA = ilegible, no se descarga
.pr_permite <- function(url) .robots_url_ok(url)

#' Busca noticias en GDELT DOC 2.0 (índice abierto) y se queda con los medios de
#' la lista
#' @return data.frame url, titulo, dominio, fecha, medio, grupo (o NULL si GDELT
#'   limita o no responde; data.frame vacío = 0 resultados)
#' @export
prensa_buscar <- function(consulta, desde, hasta, medios = prensa_medios(),
    pausa = 6, intentos = 3, espera = 30) {
    q <- paste0(consulta, " sourcelang:spanish")
    u <- paste0(
        "https://api.gdeltproject.org/api/v2/doc/doc?query=",
        utils::URLencode(q, reserved = TRUE),
        "&mode=artlist&maxrecords=75&format=json&startdatetime=",
        format(as.Date(desde), "%Y%m%d"), "000000",
        "&enddatetime=", format(as.Date(hasta), "%Y%m%d"), "235959"
    )
    # «Please limit requests…» no es JSON ni «sin resultados»: se espera y se
    # reintenta; si persiste, NULL (el llamador deja el caso para otro día)
    j <- NULL
    for (i in seq_len(intentos)) {
        Sys.sleep(if (i == 1) pausa else espera)
        r <- tryCatch(httr2::request(u) |>
            httr2::req_user_agent(.UA_PROYECTO) |>
            httr2::req_timeout(60) |>
            httr2::req_error(is_error = function(r) FALSE) |>
            httr2::req_perform(), error = function(e) NULL)
        if (is.null(r) || httr2::resp_status(r) != 200L) next
        s <- httr2::resp_body_string(r)
        if (!startsWith(trimws(s), "{")) next
        j <- tryCatch(jsonlite::fromJSON(s), error = function(e) NULL)
        if (!is.null(j)) break
    }
    if (is.null(j)) return(NULL)
    if (is.null(j$articles) || !nrow(j$articles)) return(data.frame())
    a <- j$articles
    dom <- tolower(sub("^www\\.", "", a$domain))
    k <- vapply(dom, function(d) {
        i <- which(vapply(medios$dominio, function(m) d == m ||
            endsWith(d, paste0(".", m)), TRUE))
        if (length(i)) i[1] else NA_integer_
    }, 1L)
    a <- a[!is.na(k), , drop = FALSE]
    k <- k[!is.na(k)]
    if (!nrow(a)) return(data.frame())
    data.frame(
        url = a$url, titulo = a$title,
        dominio = dom[!is.na(match(seq_along(dom),
            seq_along(dom)))][seq_len(nrow(a))],
        fecha = substr(a$seendate, 1, 8), medio = medios$medio[k],
        grupo = medios$grupo[k], stringsAsFactors = FALSE
    )
}

.pr_num <- function(s) {
    m <- unlist(regmatches(s,
        gregexpr("\\d{1,3}(?:\\.\\d{3})+(?:,\\d+)?|\\d+(?:,\\d+)?", s,
            perl = TRUE)))
    suppressWarnings(as.numeric(gsub(",", ".",
        gsub("\\.(?=\\d{3})", "", m, perl = TRUE))))
}
.pr_palabras <- function(s) {
    w <- unique(
        strsplit(tolower(stringi::stri_trans_general(gsub("[^[:alnum:] ]", " ",
            s), "Latin-ASCII")), "\\s+")[[1]])
    w <- w[nchar(w) >= 5 & !grepl("^\\d", w)]
    w[!w %in%
        c("usted", "señor", "senor", "ustedes", "hemos", "tiene", "tienen",
            "porque", "cuando", "donde", "sobre", "entre", "desde", "mismo",
            "todos", "estos", "estas")]
}
.pr_habla_politico <- paste0("(\\bS[áa]nchez\\b|\\bFeij[óo]o\\b|",
    "\\bAbascal\\b|\\bd[ií]jo\\b|\\bafirm\\w+|\\baseg\\w+|\\bsostien\\w+|",
    "\\bdefend\\w+|\\bpresidente del Gobierno\\b|\\bel (PP|PSOE|Gobierno|",
    "Ejecutivo)\\b|\\bseg[úu]n (el |la )?(l[íi]der|candidat|president|",
    "ministr|portavoz|Gobierno|PP|PSOE|Vox)|[«\"“])")

#' Texto de una noticia: la descarga solo si robots.txt lo permite; archivada
#' con sha256
.pr_pagina <- function(con, url, medio) {
    p <- .pr_permite(url)
    if (!isTRUE(p)) return(list(ok = FALSE,
        motivo = if (
        is.na(p)) "robots.txt ilegible: solo a mano" else paste0("robots.txt ",
            "lo impide: solo a mano")))
    d <- file.path(.raiz(), "fuentes/ACERVO", gsub("[^A-Za-z0-9]+", "_", medio))
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
    ruta <- file.path(d, paste0(digest::digest(url, algo = "md5"), ".html"))
    if (!file.exists(ruta)) {
        Sys.sleep(5)
        ok <- tryCatch(
            {
                httr2::request(url) |>
                    httr2::req_user_agent(.UA_PROYECTO) |>
                    httr2::req_timeout(60) |>
                    httr2::req_perform(path = ruta)
                TRUE
            },
            error = function(e) FALSE
        )
        if (!ok) return(list(ok = FALSE,
            motivo = "descarga fallida o muro de pago: solo a mano"))
    }
    doc <- tryCatch(xml2::read_html(ruta), error = function(e) NULL)
    if (is.null(doc)) return(list(ok = FALSE, motivo = "HTML ilegible"))
    ps <- xml2::xml_text(xml2::xml_find_all(doc, "//article//p | //main//p"))
    if (!length(ps)) ps <- xml2::xml_text(xml2::xml_find_all(doc, "//p"))
    id <- tryCatch(acervo_registrar(con, medio, url,
        paste0("Noticia (prensa mayoritaria): ", medio),
        serie = "Prensa mayoritaria (regla:prensa-v1)",
        tipo_fuente = "prensa", ext = "html"
    ), error = function(e) NA_character_)
    list(ok = TRUE, texto = paste(ps, collapse = "\n"), doc = id,
        sha = digest::digest(file = ruta, algo = "sha256"))
}

#' Evalúa una noticia frente a una frase con cifra
.pr_evalua <- function(texto, literal, cifra, tol = 0.03) {
    ss <- unlist(strsplit(texto, "(?<=[.!?])\\s+|\n", perl = TRUE))
    ss <- ss[nchar(ss) > 30]
    pal <- .pr_palabras(literal)
    for (s in ss) {
        comun <- sum(.pr_palabras(s) %in% pal)
        nums <- .pr_num(s)
        if (comun < 2 || !length(nums)) next
        dentro <- any(abs(nums / cifra - 1) <= tol)
        indep <- !grepl(.pr_habla_politico, s, perl = TRUE, ignore.case = TRUE)
        if (dentro &&
            indep) return(list(frase = trimws(s), veredicto = "coincide",
                comun = comun))
        if (!dentro && indep && comun >=
            3) return(list(frase = trimws(s), veredicto = "distinta",
                comun = comun))
    }
    NULL
}

#' Contrasta por prensa una frase (o varias) sin fuente oficial
#'
#' @param ids ids de `afirmacion`. @param escribir FALSE = en seco (devuelve el
#'   plan).
#' Solo escribe si el esquema ya acepta el estado (migración del principal).
#' @return data.frame con id, estado propuesto y motivo
#' @export
prensa_contrastar <- function(con, ids, escribir = FALSE,
    autor = "regla:prensa-v1", tol = 0.03, ventana_dias = 90) {
    medios <- prensa_medios()
    a <- DBI::dbGetQuery(con, sprintf("SELECT a.id, a.literal, a.cifras,
            substr(COALESCE(p.publicado_en,
                    a.fecha_dicho, a.creado_en),1,10) emision
        FROM afirmacion a
        LEFT JOIN transcripcion tr ON tr.id =
            substr(a.origen_id,1,instr(a.origen_id,'#')-1)
        LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id
        WHERE a.id IN (%s)", .lista_sql(ids)))
    a <- a[!duplicated(a$id), ]
    res <- lapply(seq_len(nrow(a)), function(i) {
        cif <- .pr_num(a$cifras[i])
        cif <- cif[!is.na(cif)]
        if (!length(cif)) return(data.frame(id = a$id[i], estado = NA,
            motivo = paste0("sin cifra comparable: la regla de prensa de ",
                "hechos sin cifra usa acción+sujeto+objeto (pendiente)")))
        cifra <- cif[1]
        pal <- .pr_palabras(a$literal[i])
        pal <- pal[order(-nchar(pal))][seq_len(min(3, length(pal)))]
        f <- as.Date(a$emision[i])
        if (f < Sys.Date() -
            100) return(data.frame(id = a$id[i], estado = NA,
                motivo = paste0("fuera de la ventana de GDELT (~3 meses): ",
                    "solo a mano")))
        n <- tryCatch(prensa_buscar(paste0(paste(pal, collapse = " "), " ",
            format(cifra, big.mark = ".", decimal.mark = ",")), f -
            ventana_dias, f + 7, medios), error = function(e) NULL)
        if (is.null(n)) return(data.frame(id = a$id[i], estado = NA,
            motivo = "GDELT no responde (límite de peticiones): se reintenta"))
        n <- n[!duplicated(n$url), ]
        ev <- list()
        for (k in seq_len(min(nrow(n), 12))) {
            pg <- .pr_pagina(con, n$url[k], n$medio[k])
            if (!pg$ok) next
            e <- .pr_evalua(pg$texto, a$literal[i], cifra, tol)
            if (is.null(e)) next
            gr <- if (grepl("\\(EFE\\)|\\bEFE\\b", pg$texto) &&
                grepl("EFE", e$frase) == FALSE &&
                grepl("\\(EFE\\)",
                    pg$texto)) "Agencia EFE" else if (grepl("Europa Press",
                        pg$texto) &&
                        grepl("(?i)europa press", substr(pg$texto, 1, 300),
                            perl = TRUE)) "Europa Press" else n$grupo[k]
            ev[[length(ev) + 1]] <- data.frame(url = n$url[k],
                fecha = n$fecha[k], medio = n$medio[k], grupo = gr,
                frase = e$frase, v = e$veredicto, sha = pg$sha, doc = pg$doc)
        }
        ev <- if (length(ev)) do.call(rbind, ev) else NULL
        mk <- function(sub) paste(sprintf("%s (%s, %s): «%s» [%s; sha256 %s]",
            sub$medio, sub$grupo, sub$fecha, substr(sub$frase, 1, 220), sub$url,
            substr(sub$sha, 1, 12)), collapse = " | ")
        if (!is.null(ev)) for (v in c("coincide", "distinta")) {
            s <- ev[ev$v == v, ]
            s <- s[!duplicated(s$grupo), ]
            if (nrow(s) >= 3) {
                est <- if (v ==
                    "coincide") "coincide_prensa" else "no_coincide_prensa"
                nota <- paste0(
                    "Porque ", nrow(s), " noticias de ", nrow(s),
                    " grupos editoriales distintos afirman por su cuenta ",
                    if (v ==
                        "coincide") "una cifra coherente (±3 %) con " else
                            "otra cifra distinta de ", format(cifra,
                            big.mark = ".", decimal.mark = ","), ": ", mk(s),
                    paste0(". No es fuente oficial: se revisa cada semana ",
                        "por si aparece (regla:prensa-v1; sin verificar).")
                )
                return(data.frame(id = a$id[i], estado = est, motivo = nota,
                    doc = s$doc[1]))
            }
        }
        data.frame(id = a$id[i], estado = NA,
            motivo = sprintf(paste0("sin 3 grupos que lo afirmen por su ",
                "cuenta (%d noticias leídas, %d con la cifra)"),
                min(nrow(n), 12), if (is.null(ev)) 0L else nrow(ev)))
    })
    r <- do.call(rbind, lapply(res, function(x) {
        if (is.null(x$doc)) x$doc <- NA_character_
        x
    }))
    if (escribir) for (i in which(!is.na(r$estado))) {
        if (!.pr_estado_ok(con, r$estado[i])) {
            message("El esquema no acepta '", r$estado[i],
                "' todavía (migración pendiente del principal).")
            next
        }
        DBI::dbExecute(con,
            paste0("UPDATE afirmacion SET estado = ?, nota_contraste = ?, ",
                "documento_id = ?, contrastado_por = ? WHERE id = ? AND ",
                "verificado_por IS NULL"),
            params = list(r$estado[i], r$motivo[i], r$doc[i], autor, r$id[i])
        )
    }
    r
}

#' Capa «fuente citada»: escribe contrastes ya calculados contra una fuente no
#' oficial
#'
#' @param tabla data.frame id, estado
#'   (coincide_fuente_citada|no_coincide_fuente_citada|otra_magnitud), nota,
#'   doc.
#' Si el esquema aún no acepta el estado, lo deja en el CSV de propuesta y no
#' escribe.
#' @export
fuente_citada_escribir <- function(con, tabla, autor = "asistente:claude",
    propuesta = file.path(.raiz(),
        "data/fuentes_citadas/propuesta_estados_2026-11-20.csv")) {
    ok <- vapply(tabla$estado, function(e) e %in%
        c("otra_magnitud", "coincide", "no_coincide") || .pr_estado_ok(con, e),
        TRUE)
    if (any(!ok)) utils::write.csv(tabla[!ok, ], propuesta, row.names = FALSE,
        fileEncoding = "UTF-8")
    for (i in which(ok))
        DBI::dbExecute(con,
            paste0("UPDATE afirmacion SET estado = ?, nota_contraste = ?, ",
                "documento_id = ?, contrastado_por = ? WHERE id = ? AND ",
                "verificado_por IS NULL"),
            params = list(tabla$estado[i], tabla$nota[i], tabla$doc[i], autor,
                tabla$id[i])
        )
    invisible(list(escritas = sum(ok), en_propuesta = sum(!ok)))
}

#' Vigilancia de la fuente oficial (semanal o tras añadir series)
#'
#' Reintenta el contraste oficial de lo que está en coincide_prensa,
#' coincide_fuente_citada / no_coincide_fuente_citada, no_coincide_prensa y
#' pendiente.
#' Los pasa a «pendiente» en la misma transacción, corre
#' `contrastes_oficiales()` y
#' restaura (estado, nota, documento y autor) los que siguen sin veredicto
#' oficial.
#' Los que ganan veredicto oficial lo conservan y la nota guarda la capa
#' anterior.
#' @return data.frame con id, antes, despues
#' @export
contraste_vigilar_oficial <- function(con) {
    DBI::dbExecute(con, "PRAGMA busy_timeout=300000")
    estados <- c(.pr_estados[vapply(.pr_estados,
        function(e) .pr_estado_ok(con, e), TRUE)])
    if (!length(estados)) estados <- character(0)
    q <- if (length(estados)) paste0("'", estados, "'",
        collapse = ",") else "''"
    prev <- DBI::dbGetQuery(con, sprintf("SELECT id, estado, nota_contraste,
            documento_id, contrastado_por
        FROM afirmacion
        WHERE estado IN (%s) AND verificado_por IS NULL", q))
    if (!nrow(prev)) return(data.frame(id = character(), antes = character(),
        despues = character()))
    DBI::dbExecute(con, sprintf(
        paste0("UPDATE afirmacion SET estado='pendiente', ",
            "nota_contraste=NULL, documento_id=NULL, contrastado_por=NULL ",
            "WHERE id IN (%s)"),
        .lista_sql(prev$id)
    ))
    contrastes_oficiales(con)
    now <- DBI::dbGetQuery(con,
        sprintf("SELECT id, estado FROM afirmacion WHERE id IN (%s)",
            .lista_sql(prev$id)))
    quedan <- prev[now$estado[match(prev$id, now$id)] == "pendiente", ]
    for (i in seq_len(nrow(quedan)))
        DBI::dbExecute(con,
            paste0("UPDATE afirmacion SET estado=?, nota_contraste=?, ",
                "documento_id=?, contrastado_por=? WHERE id=?"),
            params = list(quedan$estado[i], quedan$nota_contraste[i],
                quedan$documento_id[i], quedan$contrastado_por[i], quedan$id[i])
        )
    ganan <- setdiff(prev$id, quedan$id)
    for (id in ganan) DBI::dbExecute(con,
        paste0("UPDATE afirmacion SET nota_contraste = nota_contraste || ? ",
            "WHERE id = ?"),
        params = list(paste0(" [Antes: ", prev$estado[prev$id == id], " (",
            prev$contrastado_por[prev$id == id],
            "); ahora hay fuente oficial, ", format(Sys.Date()), "]"), id)
    )
    data.frame(id = prev$id, antes = prev$estado,
        despues = now$estado[match(prev$id, now$id)])
}

#' Vigilancia semanal de la fuente oficial (la engancha el diario: una línea)
#'
#' Una vez cada 7 días (o con forzar = TRUE, p. ej. tras añadir series):
#' 1. `afirmaciones_triaje()` rehace el triaje (lo «sin serie oficial» que ahora
#'   casa con un indicador vuelve a pendiente);
#' 2. `contraste_vigilar_oficial()` reintenta lo contrastado por prensa o por
#'   fuente citada;
#' 3. `contrastes_oficiales()` contrasta los pendientes con las series
#'   oficiales.
#' Si aparece la fuente oficial, sustituye la capa anterior y la deja anotada en
#' la nota.
#' @export
vigilancia_oficial_semanal <- function(con, forzar = FALSE) {
    marca <- file.path(.raiz(), "data/fuentes_citadas/.vigilancia_ultima")
    dir.create(dirname(marca), showWarnings = FALSE, recursive = TRUE)
    if (!forzar && file.exists(marca) &&
        as.numeric(Sys.Date() - as.Date(readLines(marca, warn = FALSE)[1])) <
        7) return(invisible(NULL))
    DBI::dbExecute(con, "PRAGMA busy_timeout=300000")
    tryCatch(afirmaciones_triaje(con),
        error = function(e) message("Vigilancia, triaje: ",
            conditionMessage(e)))
    r <- tryCatch(contraste_vigilar_oficial(con), error = function(e) {
        message("Vigilancia: ", conditionMessage(e))
        NULL
    })
    tryCatch(contrastes_oficiales(con),
        error = function(e) message("Vigilancia, contraste: ",
            conditionMessage(e)))
    writeLines(format(Sys.Date()), marca)
    invisible(r)
}
