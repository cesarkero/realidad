# =============================================================================
# bluesky_perfiles.R — Perfiles públicos de Bluesky para el censo de perfiles
# mediáticos
# =============================================================================

#' Perfiles públicos de Bluesky para el censo de perfiles mediáticos
#'
#' API pública sin autenticación (public.api.bsky.app: robots.txt
#' «Allow: /»; 429 = espera). User-Agent del proyecto, pausa de 1 s entre
#' llamadas, parada con el archivo `<salida>/.parar`. Cada respuesta se
#' archiva en gzip con su sha256 en `<salida>/manifiesto_respuestas.tsv`.
#' No escribe en la base (la lee solo para saber a quién preguntar).
#'
#' Tres entradas: autores de publicaciones ya archivadas
#' (`publicacion.autor_red`), handles de Wikidata P12361
#' (`fuentes/PERFIL_MEDIATICO/personas_medios.tsv`) y a quién siguen las
#' cuentas semilla (canales de Bluesky de medios; `getFollows`, de 100 en
#' 100, hasta 2.000 por semilla). Después clasifica la biografía con reglas
#' públicas (`modelo/metapolitica/bio_bluesky.csv`): «periodista»,
#' «colaboradora», «director de…» y, si la regla lo pide, un medio en la
#' biografía o en el nombre. Todo regla:bio-bluesky-v1, sin verificar. Salida:
#' `perfiles.tsv`, `sigue.tsv` y
#' `bio_clasificada.tsv` en `salida`. Lo lee `R/activos.R`.
#'
#' Si dos medios con nombres de la misma longitud salen en una biografía,
#' gana el primero por orden alfabético (el Python elegía al azar).
#' @param salida carpeta de salida
#' @param seco solo cuenta las llamadas previstas
#' @param api dirección de la API
#' @param pausa segundos antes de cada llamada
#' @param db base de datos (solo lectura)
#' @return número de perfiles, invisible
#' @export
bluesky_perfiles <- function(
        salida = file.path(.raiz(), "fuentes", "PERFIL_MEDIATICO", "bluesky"),
        seco = FALSE, api = "https://public.api.bsky.app/xrpc/", pausa = 1,
        db = file.path(.raiz(), "data", "realidad.sqlite")) {
    resp <- file.path(salida, "respuestas")
    dir.create(resp, showWarnings = FALSE, recursive = TRUE)
    parar <- file.path(salida, ".parar")
    n_resp <- 0L
    pide <- function(endpoint, params) {
        if (file.exists(parar)) stop("parada pedida (.parar)")
        q <- paste(.quote_plus(names(params)), .quote_plus(unlist(params)),
                   sep = "=", collapse = "&")
        cuerpo <- NULL
        for (intento in 0:4) {
            Sys.sleep(pausa)
            r <- httr2::request(paste0(api, endpoint, "?", q)) |>
                httr2::req_headers(`User-Agent` = .UA_PROYECTO,
                                   Accept = "application/json") |>
                httr2::req_timeout(60) |>
                httr2::req_error(is_error = function(resp) FALSE) |>
                httr2::req_perform()
            st <- httr2::resp_status(r)
            if (st %in% c(429L, 500L, 502L, 503L)) {
                ra <- suppressWarnings(as.integer(
                    httr2::resp_header(r, "Retry-After", "0")
                ))
                espera <- if (!is.na(ra) && ra != 0L) ra else
                    30L * (intento + 1L)
                message(sprintf("  HTTP %d: espero %d s", st, espera))
                Sys.sleep(espera)
                next
            }
            if (st %in% c(400L, 404L)) return(NULL)
            if (st >= 400L) stop(sprintf("HTTP %d en %s", st, endpoint))
            cuerpo <- httr2::resp_body_raw(r)
            break
        }
        if (is.null(cuerpo)) return(NULL)
        n_resp <<- n_resp + 1L
        nombre <- sprintf("%s_%d_%05d.json.gz", sub("^.*\\.", "", endpoint),
                          as.integer(Sys.time()), n_resp)
        ruta <- file.path(resp, nombre)
        g <- gzcon(file(ruta, "wb"))
        writeBin(cuerpo, g)
        close(g)
        .escribir_lineas(paste(
            nombre, endpoint, substr(q, 1, 300),
            digest::digest(file = ruta, algo = "sha256"),
            format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), sep = "\t"
        ), file.path(salida, "manifiesto_respuestas.tsv"), append = TRUE)
        jsonlite::parse_json(.texto_utf8(cuerpo))
    }
    # --- entradas
    con <- db_conectar(db, solo_lectura = TRUE)
    autores <- DBI::dbGetQuery(con, paste(
        "SELECT DISTINCT autor_red FROM publicacion WHERE red = 'bluesky'"
    ))$autor_red
    sem <- DBI::dbGetQuery(con, paste(
        "SELECT c.url, c.nombre FROM canal c JOIN ente e ON e.id = c.ente_id",
        "WHERE c.plataforma = 'bluesky' AND c.estado = 'activo'",
        "AND e.tipo = 'medio'"
    ))
    sem$actor <- gsub("^/+|/+$", "", sub("^https?://bsky\\.app/profile/", "",
                                         sem$url))
    medios <- .py_strip(.bs_norm(DBI::dbGetQuery(
        con, "SELECT nombre FROM ente WHERE tipo = 'medio'"
    )$nombre))
    DBI::dbDisconnect(con)
    medios <- unique(medios[nchar(medios) >= 4])
    medios <- medios[order(-nchar(medios), medios, method = "radix")]
    wd <- character(0)
    ruta_wd <- file.path(.raiz(), "fuentes", "PERFIL_MEDIATICO",
                         "personas_medios.tsv")
    if (file.exists(ruta_wd)) {
        pm <- .csv_leer(ruta_wd, sep = "\t", comillas = FALSE)
        for (h in strsplit(pm$bluesky, "|", fixed = TRUE)) {
            h <- h[nzchar(h)]
            wd <- c(wd, sub("^@+", "", .py_strip(h)))
        }
    }
    message(sprintf(paste("autores archivados %d · handles de Wikidata %d",
                          "· cuentas semilla %d"),
                    length(autores), length(wd), nrow(sem)))
    if (seco) {
        est <- (length(autores) + length(wd)) / 25 + nrow(sem) * 3 + 40
        message(sprintf(paste("seco: unas %.0f llamadas + ~%.0f de perfiles",
                              "de seguidos; %.0f min"),
                        est, nrow(sem) * 150 / 25, est * (pausa + 0.4) / 60))
        return(invisible(0L))
    }
    # --- perfiles: claves (did o handle) en orden de alta → did
    campos <- c("did", "handle", "displayName", "description",
                "followersCount", "followsCount", "postsCount", "createdAt")
    reg <- new.env(hash = TRUE, parent = emptyenv())
    clave <- new.env(hash = TRUE, parent = emptyenv())
    orden <- character(0)
    pon <- function(k, did) {
        if (!exists(k, envir = clave, inherits = FALSE)) orden <<- c(orden, k)
        assign(k, did, envir = clave)
    }
    alta <- function(p, origen) {
        did <- p[["did"]]
        if (!exists(did, envir = clave, inherits = FALSE)) {
            x <- lapply(campos, function(k) p[[k]])
            names(x) <- campos
            x$origen <- origen
            assign(did, x, envir = reg)
            pon(did, did)
        }
        pon(p[["handle"]], get0(did, envir = clave))
    }
    perfiles <- function(lista, origen) {
        lista <- unique(lista)
        lista <- lista[!is.na(lista) & nzchar(lista)]
        lista <- lista[!vapply(lista, exists, NA, envir = clave,
                               inherits = FALSE)]
        if (!length(lista)) return(invisible())
        for (i in seq(0, length(lista) - 1L, by = 25)) {
            lote <- lista[(i + 1):min(i + 25, length(lista))]
            j <- pide("app.bsky.actor.getProfiles",
                     stats::setNames(as.list(lote), rep("actors",
                                                        length(lote))))
            for (p in j[["profiles"]]) alta(p, origen)
            if (i %% 500 == 0) {
                message(sprintf("  %s: %d/%d", origen, i, length(lista)))
            }
        }
    }
    perfiles(wd, "wikidata")
    perfiles(sem$actor, "semilla")
    sigue <- list()
    for (k in seq_len(nrow(sem))) {
        actor <- sem$actor[k]
        cursor <- NULL
        n <- 0L
        while (n < 20L) {
            p <- list(actor = actor, limit = "100")
            if (!is.null(cursor)) p$cursor <- cursor
            j <- pide("app.bsky.graph.getFollows", p)
            if (is.null(j)) break
            for (s in j[["follows"]]) {
                sigue[[length(sigue) + 1L]] <- c(actor, sem$nombre[k],
                                                 s[["did"]])
                alta(s, paste0("sigue:", actor))
            }
            cursor <- j[["cursor"]]
            n <- n + 1L
            if (is.null(cursor) || !nzchar(cursor)) break
        }
    }
    perfiles(autores, "autor_archivado")
    # --- escritura y clasificación de biografías
    dids <- unique(vapply(orden, get, "", envir = clave, USE.NAMES = FALSE))
    pf <- lapply(dids, get, envir = reg)
    celda <- function(x) {
        if (is.null(x)) return("")
        if (is.character(x)) return(gsub("[\t\n]", " ", x))
        if (is.logical(x)) return(if (x) "True" else "False")
        as.character(x)
    }
    tabla <- as.data.frame(do.call(rbind, lapply(pf, function(p) {
        vapply(c(campos, "origen"), function(k) celda(p[[k]]), "")
    })), stringsAsFactors = FALSE)
    .csv_escribir(tabla, file.path(salida, "perfiles.tsv"), sep = "\t")
    sg <- .bs_tabla(sigue, c("semilla", "medio", "did_seguido"))
    .csv_escribir(sg, file.path(salida, "sigue.tsv"), sep = "\t")
    reglas <- .csv_leer(file.path(.raiz(), "modelo", "metapolitica",
                                  "bio_bluesky.csv"))
    rx_med <- paste0("(?<![a-z0-9])", .rx_literal(medios), "(?![a-z0-9])")
    filas <- list()
    for (p in pf) {
        dn <- if (is.null(p$displayName)) "" else p$displayName
        de <- if (is.null(p$description)) "" else p$description
        texto <- paste(dn, de)
        nt <- .bs_norm(texto)
        hay <- which(vapply(rx_med, grepl, NA, x = nt, perl = TRUE))
        medio <- if (length(hay)) medios[hay[1]] else ""
        for (r in seq_len(nrow(reglas))) {
            if (grepl(paste0("(*UCP)(?i)", reglas$patron[r]), texto,
                      perl = TRUE) &&
                    (nzchar(medio) || reglas$necesita_medio[r] == "0")) {
                filas[[length(filas) + 1L]] <- c(
                    p$did, p$handle, dn, reglas$papel[r], medio, p$origen,
                    "regla:bio-bluesky-v1", "sin verificar",
                    substr(gsub("\n", " ", de, fixed = TRUE), 1, 300)
                )
                break
            }
        }
    }
    bio <- .bs_tabla(filas, c("did", "handle", "nombre", "papel",
                              "medio_en_bio", "origen", "regla", "estado",
                              "bio"))
    .csv_escribir(bio, file.path(salida, "bio_clasificada.tsv"), sep = "\t")
    message(sprintf(paste("%d perfiles; %d seguidos de %d semillas; %d con",
                          "biografía de medios (sin verificar)"),
                    length(pf), length(sigue), nrow(sem), length(filas)))
    invisible(length(pf))
}

# Sin tildes ni nada fuera de ASCII, en minúsculas, solo [a-z0-9@ ]
.bs_norm <- function(s) {
    s[is.na(s)] <- ""
    s <- gsub("[^\\x01-\\x7f]", "", stringi::stri_trans_nfkd(s), perl = TRUE)
    gsub("[^a-z0-9@ ]+", " ", tolower(s), perl = TRUE)
}

# Lista de vectores de texto → tabla con esas columnas
.bs_tabla <- function(filas, cols) {
    m <- matrix(as.character(unlist(filas)), ncol = length(cols), byrow = TRUE,
                dimnames = list(NULL, cols))
    as.data.frame(m, stringsAsFactors = FALSE)
}

# `re.escape()`: un texto como regex literal
.rx_literal <- function(x) gsub("([^A-Za-z0-9_])", "\\\\\\1", x, perl = TRUE)
