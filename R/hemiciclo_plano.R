# hemiciclo_plano.R — Plano oficial del hemiciclo del Congreso (mapa de
# imagen de congreso.es/es/hemiciclo: un círculo por escaño, con diputado y
# grupo) y asignación asiento a asiento al dibujo de la vista (para la XVI).
# El orden angular de la regla:hemiciclo-orden-v2, sustituida por la v3, está
# en procesos/99_archivo/R/2026-11-30_hemiciclo_plano_orden.R.
# asistente:claude, sin verificar. congreso.es devuelve «Access Denied» a
# peticiones directas (protección anti-bots, no se sortea): se lee la copia
# de la Wayback Machine, que archiva la página tal cual.

.HP_DIR <- "fuentes/CONGRESO/hemiciclo"

# Escaños del plano: x, y (píxeles, y crece hacia abajo; la presidencia está
# abajo, mirando hacia arriba), grupo y nombre del diputado
hemiciclo_plano_leer <- function(html) {
    if (length(html) > 1) html <- paste(html, collapse = "\n")
    a <- regmatches(html, gregexpr(
        "<area[^>]*?alt=\"[^\"]*\"\\s*coords=\"[0-9,]+\\s*\"[^>]*?mostrarFotografiaHemiciclo\\([^\n]*",
        html, perl = TRUE))[[1]]
    f <- lapply(a, function(z) {
        nom <- sub("(?s)^.*?alt=\"([^\"]*)\".*$", "\\1", z, perl = TRUE)
        co <- as.integer(strsplit(sub("(?s)^.*?coords=\"([0-9,]+).*$", "\\1", z,
            perl = TRUE), ",")[[1]])
        q <- regmatches(z, gregexpr("'[^']*'", z))[[1]]
        q <- gsub("^'|'$", "", q)
        data.frame(x = co[1], y = co[2], nombre = trimws(sub(" \\(.*$", "",
            nom)), grupo = trimws(q[5]), stringsAsFactors = FALSE)
    })
    do.call(rbind, f)
}

# Asiento a asiento (para el plano de la XVI): cada escaño del dibujo de
# js/hemiciclo.js hereda el grupo del asiento oficial que ocupa la misma
# posición. El dibujo reparte los `total` escaños en `filas` filas
# concéntricas (mismo reparto que asientos() de js/hemiciclo.js) y los
# numera de izquierda a derecha (data-i); el plano oficial se ordena igual:
# por distancia al centro se parte en filas con el mismo número de escaños
# que el dibujo y, dentro de cada fila, por ángulo. Se descartan los asientos
# sin grupo («G. P.» a secas: miembros del Gobierno); los de la Mesa quedan
# como «G. P. Mesa del Congreso» (el plano no dice su grupo: se resuelven por
# el nombre o se dejan sin asignar). Devuelve, por escaño del
# dibujo (i desde 0), grupo y nombre; si el plano no tiene `total` asientos
# de diputado, falla (no se inventa). Límite: el plano real tiene pasillos y
# filas irregulares; el reparto por filas es la aproximación justificable.
hemiciclo_plano_a_dibujo <- function(pl, total = 350, filas = 10, r0 = 0.38,
                                     centro = c(270, 300)) {
    pl <- pl[pl$grupo != "G. P.", ]
    if (nrow(pl) != total)
        stop("el plano trae ", nrow(pl), " asientos de diputado, no ", total)
    radios <- r0 + (1 - r0) * (seq_len(filas) - 1) / (filas - 1)
    n <- round(total * radios / sum(radios))
    n[filas] <- n[filas] + total - sum(n)
    pl$r <- sqrt((pl$x - centro[1])^2 + (centro[2] - pl$y)^2)
    pl$ang <- atan2(pl$x - centro[1], centro[2] - pl$y)
    pl <- pl[order(pl$r), ]
    pl$fila <- rep(seq_len(filas), n)
    # dibujo: posiciones (fila, j) -> ángulo a decreciente (izquierda 1.º)
    d <- do.call(rbind, lapply(seq_len(filas), function(i) data.frame(
        fila = i, j = seq_len(n[i]), a = pi * (1 - if (n[i] == 1) 0.5 else
            (seq_len(n[i]) - 1) / (n[i] - 1)), r = radios[i])))
    d <- d[order(-d$a, d$r), ]
    d$i <- seq_len(nrow(d)) - 1L
    sal <- lapply(split(pl, pl$fila), function(z) z[order(z$ang), ])
    d$grupo <- NA_character_; d$nombre <- NA_character_
    for (i in seq_len(filas)) {
        k <- which(d$fila == i)
        k <- k[order(d$j[k])]
        z <- sal[[as.character(i)]]
        d$grupo[k] <- z$grupo; d$nombre[k] <- z$nombre
    }
    d[order(d$i), c("i", "fila", "grupo", "nombre")]
}

# Vigía barato (una petición al índice CDX de la Wayback + otra si hay
# captura nueva): avisa si hay una captura posterior a la archivada cuyo
# plano cambia (p. ej. XVI legislatura tras constituirse el Congreso).
hemiciclo_plano_vigilar <- function() {
    ua <- .UA_PROYECTO
    u <- paste0("http://web.archive.org/cdx/search/cdx?url=congreso.es/es/",
        "hemiciclo&output=txt&fl=timestamp,statuscode&filter=statuscode:200",
        "&from=20261201&limit=-1")
    r <- httr2::request(u) |> httr2::req_user_agent(ua) |>
        httr2::req_timeout(40) |> httr2::req_perform()
    ts <- trimws(utils::tail(strsplit(httr2::resp_body_string(r), "\n")[[1]], 1))
    ts <- sub(" .*$", "", ts)
    if (!nzchar(ts)) return(invisible("sin capturas nuevas"))
    Sys.sleep(5)
    u2 <- sprintf(paste0("http://web.archive.org/web/%sid_/https://www.",
        "congreso.es/es/hemiciclo"), ts)
    b <- httr2::request(u2) |> httr2::req_user_agent(ua) |>
        httr2::req_timeout(90) |> httr2::req_perform() |> httr2::resp_body_raw()
    html <- rawToChar(memDecompress(b, "gzip"))
    pl <- tryCatch(hemiciclo_plano_leer(html), error = function(e) NULL)
    if (is.null(pl) || nrow(pl) < 300)
        return(invisible(paste("captura", ts, "sin plano (disolución?)")))
    sha <- .sha256_raw(charToRaw(html))
    reg <- file.path(.HP_DIR, "registro_fuentes.csv")
    if (file.exists(reg) && sha %in% utils::read.csv(reg)$sha256_html)
        return(invisible("plano ya archivado"))
    ruta <- file.path(.HP_DIR, sprintf("hemiciclo_%s.html.gz", ts))
    con <- gzfile(ruta, "wb"); writeBin(charToRaw(html), con); close(con)
    .csv_escribir(data.frame(url = u2, ruta = ruta, sha256_html = sha,
        captura = ts, tipo = "plano_hemiciclo", escanos = nrow(pl)),
        reg, cabecera = !file.exists(reg), append = TRUE)
    message("AVISO: plano nuevo del hemiciclo (", ts, "); ", nrow(pl),
        " escaños. Sustituir modelo/hechos/resultados_hemiciclo_orden.csv")
    invisible(ruta)
}
