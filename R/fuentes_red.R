# =============================================================================
# fuentes_red.R — Cliente de red prudente para el peinado de fuentes
#
# robots.txt, pausa de 2 s o más por servidor, tope por servidor y día,
# User-Agent del proyecto, archivo con sha256 y sin sortear bloqueos
# (Cloudflare, captcha, 403/429/503 → «solo a mano»). Registro:
# fuentes/FUENTES/registro_peticiones.csv; contador diario:
# fuentes/FUENTES/_contador.json. Lo usan fuentes_peinar() y pe_meps().
#
# Solo necesita httr2, jsonlite, digest y R/formato_salida.R, para poder
# cargarse con source() en el mini PC (procesos/10_recoger/fuentes_peinar.R).
# =============================================================================


#' Cliente de red prudente (estado de una pasada)
#'
#' @param raiz carpeta de archivo, registro y contador, con «/» final (se
#'   escribe tal cual en el registro)
#' @param tope peticiones por servidor y día
#' @param pausa segundos mínimos entre dos peticiones al mismo servidor
#' @return un entorno con el estado (última petición y robots por servidor)
#' @noRd
.fr_cliente <- function(raiz = "fuentes/FUENTES/", tope = 200, pausa = 2) {
    cli <- new.env(parent = emptyenv())
    cli$raiz <- raiz
    cli$tope <- tope
    cli$pausa <- pausa
    cli$ultima <- list()
    cli$robots <- list()
    cli
}

.fr_hoy <- function() format(Sys.Date(), "%Y-%m-%d")

.fr_contador_leer <- function(cli) {
    f <- paste0(cli$raiz, "_contador.json")
    d <- if (file.exists(f)) jsonlite::read_json(f) else list()
    if (!length(d)) d <- stats::setNames(list(), character(0))
    d
}

# Mismo texto que json.dump() de Python: {"día": {"servidor": n, ...}, ...}
.fr_contador_escribir <- function(cli, d) {
    js <- function(x) jsonlite::toJSON(x, auto_unbox = TRUE)
    dias <- vapply(names(d), function(k) {
        h <- d[[k]]
        cuerpo <- if (length(h)) {
            paste(sprintf("%s: %d", vapply(names(h), js, ""),
                          as.integer(unlist(h))), collapse = ", ")
        } else ""
        sprintf("%s: {%s}", js(k), cuerpo)
    }, "")
    cat(paste0("{", paste(dias, collapse = ", "), "}"),
        file = paste0(cli$raiz, "_contador.json"))
}

.fr_hechas <- function(cli, host) {
    n <- .fr_contador_leer(cli)[[.fr_hoy()]][[host]]
    if (is.null(n)) 0L else as.integer(n)
}

.fr_suma <- function(cli, host) {
    d <- .fr_contador_leer(cli)
    hoy <- .fr_hoy()
    dia <- d[[hoy]]
    if (is.null(dia)) dia <- stats::setNames(list(), character(0))
    dia[[host]] <- (if (is.null(dia[[host]])) 0L else
        as.integer(dia[[host]])) + 1L
    d[[hoy]] <- dia
    .fr_contador_escribir(cli, d)
    dia[[host]]
}

.fr_log <- function(cli, host, url, estado, sha = "", ruta = "", nota = "") {
    f <- paste0(cli$raiz, "registro_peticiones.csv")
    nuevo <- !file.exists(f)
    fila <- data.frame(
        fecha = format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), host = host,
        url = url, estado = if (is.null(estado)) "" else as.character(estado),
        sha256 = sha, archivo = ruta, nota = nota
    )
    .csv_escribir(fila, f, cabecera = nuevo, append = TRUE)
}

.fr_espera <- function(cli, host) {
    t <- cli$ultima[[host]]
    if (!is.null(t)) {
        d <- as.numeric(Sys.time()) - t
        if (d < cli$pausa) Sys.sleep(cli$pausa - d)
    }
    cli$ultima[[host]] <- as.numeric(Sys.time())
}

# Petición GET: list(estado, cabeceras, cuerpo). estado NULL = tope del día;
# 0 = error de red (cabeceras = mensaje). Con error HTTP, solo 2.000 bytes.
.fr_get <- function(cli, url, host, accept = "*/*") {
    if (.fr_hechas(cli, host) >= cli$tope) {
        return(list(estado = NULL, cab = "tope", cuerpo = raw(0)))
    }
    .fr_espera(cli, host)
    .fr_suma(cli, host)
    r <- tryCatch(
        httr2::request(url) |>
            httr2::req_headers(`User-Agent` = .UA_PROYECTO, Accept = accept,
                               `Accept-Language` = "es") |>
            httr2::req_timeout(40) |>
            httr2::req_error(is_error = function(resp) FALSE) |>
            httr2::req_perform(),
        error = function(e) e
    )
    if (inherits(r, "error")) {
        return(list(estado = 0L, cab = substr(conditionMessage(r), 1, 120),
                    cuerpo = raw(0)))
    }
    st <- httr2::resp_status(r)
    b <- if (httr2::resp_has_body(r)) httr2::resp_body_raw(r) else raw(0)
    if (st >= 400 && length(b) > 2000) b <- b[1:2000]
    list(estado = st, cab = httr2::resp_headers(r), cuerpo = b)
}

#' ¿Deja robots.txt pedir esta dirección? Pide y guarda el robots.txt de
#' cada servidor una vez por pasada
#' @return list(ok, perm)
#' @noRd
.fr_robots_ok <- function(cli, url) {
    p <- .fr_partes(url)
    host <- p$netloc
    if (is.null(cli$robots[[host]])) {
        ru <- sprintf("%s://%s/robots.txt", p$scheme, host)
        g <- .fr_get(cli, ru, host)
        st <- g$estado
        rp <- NULL
        if (identical(st, 200L)) {
            rp <- .robots_parsear(.py_splitlines(.texto_utf8(g$cuerpo)))
            perm <- "rp"
        } else if (!is.null(st) && st %in% c(404L, 410L)) {
            perm <- "sin_robots"
        } else {
            perm <- paste0("bloq_", if (is.null(st)) "None" else st)
        }
        if (!is.null(st) && st != 0L) {
            dir.create(paste0(cli$raiz, "_robots"), showWarnings = FALSE)
            writeBin(g$cuerpo, paste0(cli$raiz, "_robots/", host, ".txt"))
        }
        .fr_log(cli, host, ru, st,
                if (length(g$cuerpo)) .sha256_raw(g$cuerpo) else "", "", perm)
        cli$robots[[host]] <- list(rp = rp, perm = perm)
    }
    rb <- cli$robots[[host]]
    if (rb$perm == "sin_robots") return(list(ok = TRUE, perm = rb$perm))
    if (is.null(rb$rp)) return(list(ok = FALSE, perm = rb$perm))
    list(ok = .robots_permite(rb$rp, .UA_PROYECTO, url), perm = rb$perm)
}

#' Descarga y archiva una dirección con las reglas del cliente
#'
#' Archiva en `<raiz><sitio>/<AAAA-MM-DD>_<nombre>`.
#' @return list(estado, ruta, sha): estado «ok», «tope», «robots_no:…»,
#'   «bloqueo:…» o «http:…»
#' @noRd
.fr_descargar <- function(cli, sitio, url, nombre = NULL, accept = "*/*") {
    host <- .fr_partes(url)$netloc
    rb <- .fr_robots_ok(cli, url)
    if (!rb$ok) {
        .fr_log(cli, host, url, "robots_no", nota = rb$perm)
        return(list(estado = paste0("robots_no:", rb$perm), ruta = NULL,
                    sha = NULL))
    }
    g <- .fr_get(cli, url, host, accept)
    st <- g$estado
    if (is.null(st)) return(list(estado = "tope", ruta = NULL, sha = NULL))
    b <- g$cuerpo
    cuerpo <- b[seq_len(min(3000L, length(b)))]
    may <- as.integer(cuerpo) >= 65L & as.integer(cuerpo) <= 90L
    cuerpo[may] <- as.raw(as.integer(cuerpo[may]) + 32L)
    cf <- is.list(g$cab) && "cf-mitigated" %in% tolower(names(g$cab))
    if (st %in% c(403L, 429L, 503L) || cf ||
            length(grepRaw("captcha", cuerpo, fixed = TRUE)) ||
            length(grepRaw("just a moment", cuerpo, fixed = TRUE))) {
        .fr_log(cli, host, url, st, nota = "bloqueo: solo a mano")
        return(list(estado = paste0("bloqueo:", st), ruta = NULL, sha = NULL))
    }
    if (st != 200L) {
        .fr_log(cli, host, url, st)
        return(list(estado = paste0("http:", st), ruta = NULL, sha = NULL))
    }
    sha <- .sha256_raw(b)
    dir.create(paste0(cli$raiz, sitio), showWarnings = FALSE, recursive = TRUE)
    if (is.null(nombre)) {
        p <- .fr_partes(url)
        nombre <- substr(gsub("[^A-Za-z0-9._-]+", "_",
                              paste0(gsub("^/+|/+$", "", p$path), "_",
                                     p$query), perl = TRUE), 1, 80)
        if (!nzchar(nombre)) nombre <- "index"
    }
    ruta <- sprintf("%s%s/%s_%s", cli$raiz, sitio, .fr_hoy(), nombre)
    writeBin(b, ruta)
    .fr_log(cli, host, url, st, sha, ruta)
    list(estado = "ok", ruta = ruta, sha = sha)
}

.sha256_raw <- function(b) digest::digest(b, algo = "sha256", serialize = FALSE)

# `urllib.parse.urlsplit()`: esquema, servidor, ruta, consulta y fragmento
.fr_partes <- function(url) .py_urlsplit(url)

# `str.splitlines()` de Python
.py_splitlines <- function(s) {
    if (!nzchar(s)) return(character(0))
    x <- strsplit(s, "\r\n|[\n\r\v\f\u001c\u001d\u001e\u0085\u2028\u2029]",
                  perl = TRUE)[[1]]
    x
}

# `urllib.parse.unquote()`: %XX como bytes UTF-8 (lo inválido, U+FFFD)
.py_unquote <- function(s) {
    if (!grepl("%", s, fixed = TRUE)) return(s)
    m <- gregexpr("(%[0-9A-Fa-f]{2})+", s, perl = TRUE)
    regmatches(s, m) <- list(vapply(regmatches(s, m)[[1]], function(x) {
        h <- substring(x, seq(2, nchar(x), 3), seq(3, nchar(x), 3))
        .texto_utf8(as.raw(strtoi(h, 16L)))
    }, "", USE.NAMES = FALSE))
    s
}

# --- robots.txt: lectura como urllib.robotparser (Python 3.12) y decisión
# por RFC 9309: «*» y «$» son comodines, decide la regla más
# larga y, si empatan, Allow. El primer grupo cuyo agente está contenido
# en el nuestro gana y «*» va el último.

.robots_ruta <- function(path) .quote_url(.py_urlunparse(.py_urlparse(path)))

.robots_parsear <- function(lineas) {
    rp <- list(entradas = list(), defecto = NULL)
    nueva <- function() list(agentes = character(0), reglas = list())
    entrada <- nueva()
    estado <- 0L
    anade <- function(e) {
        if ("*" %in% e$agentes) {
            if (is.null(rp$defecto)) rp$defecto <<- e
        } else {
            rp$entradas[[length(rp$entradas) + 1L]] <<- e
        }
    }
    for (l in lineas) {
        if (!nzchar(l)) {
            if (estado == 1L) {
                entrada <- nueva()
                estado <- 0L
            } else if (estado == 2L) {
                anade(entrada)
                entrada <- nueva()
                estado <- 0L
            }
        }
        i <- regexpr("#", l, fixed = TRUE)
        if (i > 0) l <- substr(l, 1, i - 1)
        l <- .py_strip(l)
        if (!nzchar(l)) next
        i <- regexpr(":", l, fixed = TRUE)
        if (i < 0) next
        k <- tolower(.py_strip(substr(l, 1, i - 1)))
        v <- .py_unquote(.py_strip(substring(l, i + 1)))
        if (k == "user-agent") {
            if (estado == 2L) {
                anade(entrada)
                entrada <- nueva()
            }
            entrada$agentes <- c(entrada$agentes, v)
            estado <- 1L
        } else if (k %in% c("disallow", "allow")) {
            if (estado != 0L) {
                permite <- k == "allow" || !nzchar(v)
                entrada$reglas[[length(entrada$reglas) + 1L]] <-
                    list(ruta = .robots_ruta(v), permite = permite)
                estado <- 2L
            }
        } else if (k %in% c("crawl-delay", "request-rate")) {
            if (estado != 0L) estado <- 2L
        }
    }
    if (estado == 2L) anade(entrada)
    rp
}

.robots_permite <- function(rp, ua, url) {
    p <- .py_urlparse(.py_unquote(url))
    p$scheme <- ""
    p$netloc <- ""
    r <- .quote_url(.py_urlunparse(p))
    if (!nzchar(r)) r <- "/"
    ua <- tolower(sub("/.*$", "", ua))
    # RFC 9309: casan todas las reglas cuyo patrón encaja («*» cualquier
    # cosa, «$» final); decide la más larga y, si empatan, Allow
    casa <- function(ruta) {
        if (ruta == "*") return(TRUE)
        fin <- endsWith(ruta, "%24")
        if (fin) ruta <- substr(ruta, 1, nchar(ruta) - 3)
        trozos <- strsplit(ruta, "%2A", fixed = TRUE)[[1]]
        if (!length(trozos)) trozos <- ""
        rx <- paste0("^", paste(gsub("([][{}()+.?^$|\\\\])", "\\\\\\1",
            trozos), collapse = ".*"), if (endsWith(ruta, "%2A")) ".*",
            if (fin) "$")
        grepl(rx, r, perl = TRUE)
    }
    decide <- function(e) {
        mejor <- -1L
        permite <- TRUE
        for (g in e$reglas) {
            if (!nzchar(g$ruta) || !casa(g$ruta)) next
            n <- nchar(gsub("%2A|%24$", "*", g$ruta))
            if (n > mejor || (n == mejor && g$permite)) {
                mejor <- n
                permite <- g$permite
            }
        }
        permite
    }
    for (e in rp$entradas) {
        aplica <- any(e$agentes == "*" |
                          vapply(tolower(e$agentes), grepl, NA, x = ua,
                                 fixed = TRUE))
        if (aplica) return(decide(e))
    }
    if (!is.null(rp$defecto)) return(decide(rp$defecto))
    TRUE
}

# ¿Deja robots.txt pedir esta dirección? El único lector común del paquete
# (salvo el cliente de .fr_robots_ok(), que además guarda copia y estados).
# Pide el robots.txt de cada servidor una vez por sesión, con el User-Agent
# del proyecto y 1 s de pausa. TRUE = se puede; FALSE = lo prohíbe (también
# 401/403); NA = no se pudo leer (sin red, 5xx o no UTF-8): no se descarga.
# Sin robots.txt (404 y demás 4xx) no hay reglas, como urllib.robotparser.
.robots_cache <- new.env(parent = emptyenv())
.robots_url_ok <- function(url) {
    raiz <- sub("^(https?://[^/?#]+).*$", "\\1", url)
    x <- .robots_cache[[raiz]]
    if (is.null(x)) {
        r <- tryCatch(
            httr2::request(paste0(raiz, "/robots.txt")) |>
                httr2::req_user_agent(.UA_PROYECTO) |>
                httr2::req_timeout(30) |>
                httr2::req_error(is_error = function(r) FALSE) |>
                httr2::req_perform(),
            error = function(e) NULL
        )
        Sys.sleep(1)
        x <- if (is.null(r)) list(st = NA_integer_) else {
            s <- rawToChar(httr2::resp_body_raw(r))
            Encoding(s) <- "UTF-8"
            st <- httr2::resp_status(r)
            list(st = st, rp = if (st == 200L && validUTF8(s))
                .robots_parsear(.py_splitlines(s)))
        }
        .robots_cache[[raiz]] <- x
    }
    if (is.na(x$st) || x$st >= 500L) return(NA)
    if (x$st %in% c(401L, 403L)) return(FALSE)
    if (x$st >= 400L) return(TRUE)
    if (is.null(x$rp)) return(NA)
    .robots_permite(x$rp, .UA_PROYECTO, url)
}
