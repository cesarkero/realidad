# =============================================================================
# botlab.R  —  SOCIAL-LAB: señales explicables sobre cuentas etiquetadas
#
# Cada señal se explica en una frase y se calcula igual para cualquier red.
# Los grupos se comparan entre sí: el SOCIAL-LAB enseña dónde se separan los
# bots de las personas y dónde no.
#
#   Ritmo       hueco_nocturno: parte de mensajes en las 6 horas más tranquilas
#               de la propia cuenta (no depende del huso horario). Las personas
#               duermen y su valor queda cerca de 0.
#   Rachas      rachas: (σ − μ) / (σ + μ) de los intervalos entre mensajes.
#               Las personas escriben a rachas (> 0) y un programa con
#               temporizador tiende a 0 o a valores negativos.
#   Repetición  repetidos: parte de mensajes cuyo texto normalizado (sin
#               enlaces, menciones ni cifras) ya había usado la cuenta.
#   Secuencia   adn: compresibilidad de la secuencia de acciones (Digital DNA:
#               A = escribe, C = responde, T = republica). Cuanto más baja, más
#               repetitivo es el patrón.
#   Programa    automatico: parte de mensajes enviados desde clientes que no
#               son las aplicaciones habituales de la red.
#   Coordinación compartidos: parte de sus frases propias (≥ 30 letras) que
#               también escriben al menos otras 4 cuentas del conjunto.
#   Perfil      edad_dias, por_dia, digitos_nombre, foto_defecto,
#               sin_descripcion, ratio_seguidos.
#
# Sin LLM: todo es recuento y estadística reproducible.
#
# API pública:
#   botlab_cresci()    →  señales por cuenta de Cresci-2017
#   botlab_exportar()  →  web/datos/botlab.json (solo agregados, sin cuentas)
#   botlab_exportar_perfiles()  →  web/datos/botlab/: buscador de perfiles de
#                      la base (índice y fichas) y distribución de referencia
#                      de cada señal para el formulario de la web
# =============================================================================

# data.table sin importarlo entero (está en Suggests)
.datatable.aware <- TRUE

# Clientes oficiales o de uso humano corriente (Twitter, 2014-2017)
.BOTLAB_CLIENTES <- c("Twitter Web Client", "Twitter for iPhone",
    "Twitter for Android",
    "Twitter for iPad", "TweetDeck", "Twitter for Windows Phone",
    "Mobile Web", "Mobile Web (M2)", "Mobile Web (M5)", "Twitter for Mac",
    "Twitter for Windows", "Tweetbot for iOS", "Tweetbot for iΟS",
    "Tweetbot for Mac", "Twitter for Android Tablets", "Twitter Lite",
    "Twitter for BlackBerry", "Twitter for BlackBerry®", "Echofon",
    "Facebook", "Instagram", "Tweetlogix", "Twitterrific", "Janetter")

# Parte de mensajes en las `h` horas consecutivas (circulares) más tranquilas
.hueco_nocturno <- function(horas, h = 6) {
    n <- tabulate(horas + 1L, 24L)
    if (sum(n) == 0) return(NA_real_)
    v <- vapply(0:23, function(i) sum(n[(i + 0:(h - 1)) %% 24 + 1]), 0)
    min(v) / sum(n)
}

# Coeficiente de rachas de Goh y Barabási sobre los intervalos (segundos)
.rachas <- function(t) {
    d <- diff(sort(as.numeric(t)))
    if (length(d) < 5) return(NA_real_)
    s <- stats::sd(d)
    m <- mean(d)
    if (s + m == 0) return(-1)
    (s - m) / (s + m)
}

# Reparto de mensajes por hora, girado para que cada cuenta empiece en su
# hueco más tranquilo de 6 horas (así se comparan cuentas de husos distintos)
.dia_tipico <- function(horas, h = 6) {
    n <- tabulate(horas + 1L, 24L)
    v <- vapply(0:23, function(i) sum(n[(i + 0:(h - 1)) %% 24 + 1]), 0)
    n[(which.min(v) - 1 + 0:23) %% 24 + 1] / sum(n)
}

# Bytes comprimidos por acción de la secuencia A/C/T (Digital DNA)
.adn <- function(acciones) {
    if (length(acciones) < 20) return(NA_real_)
    x <- paste(acciones, collapse = "")
    length(memCompress(charToRaw(x), "gzip")) / nchar(x)
}

.normalizar_texto <- function(x) {
    x <- tolower(x)
    x <- gsub("https?://\\S+|@\\w+|^rt\\s+|[0-9]+", " ", x, perl = TRUE)
    trimws(gsub("[^\\p{L}#]+", " ", x, perl = TRUE))
}

# Fecha de la API de Twitter («Fri May 01 00:18:11 +0000 2015»), en inglés
.fecha_tw <- function(x) {
    lc <- Sys.getlocale("LC_TIME")
    on.exit(Sys.setlocale("LC_TIME", lc))
    Sys.setlocale("LC_TIME", "C")
    f <- as.POSIXct(x, format = "%a %b %d %H:%M:%S %z %Y", tz = "UTC")
    # algunos grupos traen milisegundos desde 1970 («1283282654000L»)
    ms <- is.na(f) & grepl("^[0-9]{12,13}L?$", x)
    f[ms] <- as.POSIXct(as.numeric(sub("L$", "", x[ms])) / 1000,
        origin = "1970-01-01", tz = "UTC")
    f
}

#' Señales por cuenta del conjunto etiquetado Cresci-2017
#'
#' Lee usuarios y tuits de cada grupo (genuinas, bots sociales, bots
#' tradicionales, seguidores falsos) y calcula las señales explicables de
#' este fichero. Las señales de tuits se calculan con al menos `min_tuits`.
#'
#' @param dir Carpeta `datasets_full.csv` de Cresci-2017.
#' @param max_tuits Tuits como mucho por cuenta (los más recientes).
#' @return data.frame: una fila por cuenta, con `grupo`, `bot` y las señales;
#'   en el atributo `dia_tipico`, una matriz cuentas × 24 horas.
#' @export
botlab_cresci <- function(dir = "fuentes/BOTLAB/cresci-2017/datasets_full.csv",
        min_tuits = 20, max_tuits = 3200) {
    if (!requireNamespace("data.table", quietly = TRUE))
        stop("Falta el paquete data.table.")
    grupos <- c(genuine_accounts = "persona", social_spambots_1 = "bot social",
        social_spambots_2 = "bot social", social_spambots_3 = "bot social",
        traditional_spambots_1 = "bot tradicional",
        traditional_spambots_2 = "bot tradicional",
        traditional_spambots_3 = "bot tradicional",
        traditional_spambots_4 = "bot tradicional",
        fake_followers = "seguidor falso")
    res <- lapply(names(grupos), function(g) {
        d <- file.path(dir, paste0(g, ".csv"))
        u <- data.table::fread(file.path(d, "users.csv"), encoding = "UTF-8",
            showProgress = FALSE,
            colClasses = list(character = "id"))
        alta <- .fecha_tw(u$created_at)
        # fecha de la captura; si no consta, la última del conjunto (2015-2017)
        ref <- as.POSIXct(u$crawled_at %||% u$updated %||% u$timestamp %||%
            NA_character_, tz = "UTC")
        if (length(ref) != nrow(u)) ref <- rep(ref[1], nrow(u))
        ref[is.na(ref)] <- if (any(!is.na(ref)))
            max(ref, na.rm = TRUE) else as.POSIXct("2017-01-01", tz = "UTC")
        edad <- pmax(as.numeric(difftime(ref, alta, units = "days")), 1)
        out <- data.frame(id = u$id, conjunto = g, grupo = grupos[[g]],
            bot = grupos[[g]] != "persona",
            edad_dias = edad, por_dia = u$statuses_count / edad,
            digitos_nombre = grepl("[0-9]{4,}$", u$screen_name),
            foto_defecto = u$default_profile_image %in% c(1, "1", TRUE),
            sin_descripcion = is.na(u$description) |
            !nzchar(trimws(u$description)),
            # cociente sin logaritmo: la escala log10 se aplica al exportar
            ratio_seguidos = (u$friends_count + 1) / (u$followers_count + 1),
            tuits = NA_integer_, hueco_nocturno = NA_real_, rachas = NA_real_,
            repetidos = NA_real_, adn = NA_real_, automatico = NA_real_,
            compartidos = NA_real_)
        textos <- NULL
        dia <- NULL
        ft <- file.path(d, "tweets.csv")
        if (file.exists(ft)) {
            tw <- data.table::fread(ft, encoding = "UTF-8",
                showProgress = FALSE, fill = TRUE,
                select = c("user_id", "text", "source", "created_at",
                    "in_reply_to_status_id", "retweeted_status_id"),
                colClasses = list(character = c("user_id",
                    "in_reply_to_status_id",
                    "retweeted_status_id")))
            tw[, t := .fecha_tw(created_at)]
            tw <- tw[!is.na(t)]
            data.table::setorder(tw, user_id, -t)
            tw <- tw[, utils::head(.SD, max_tuits), by = user_id]
            tw[, accion := data.table::fifelse(!retweeted_status_id %in%
                c("0", "", NA), "T",
                data.table::fifelse(!in_reply_to_status_id %in% c("0", "", NA),
                    "C", "A"))]
            tw[, cliente := gsub("<[^>]+>", "", source)]
            tw[, norm := .normalizar_texto(text)]
            s <- tw[, {
                p <- accion != "T"
                nt <- norm[p]
                list(tuits = .N,
                    hueco_nocturno = if (.N >= min_tuits)
                    .hueco_nocturno(as.integer(format(t, "%H",
                        tz = "UTC"))) else NA_real_,
                    rachas = if (.N >= min_tuits) .rachas(t) else NA_real_,
                    repetidos = if (sum(p) >= min_tuits)
                    mean(duplicated(nt) & nchar(nt) > 10) else NA_real_,
                    adn = if (.N >= min_tuits) .adn(rev(accion)) else NA_real_,
                    automatico = if (.N >= min_tuits)
                    mean(!cliente %in% .BOTLAB_CLIENTES) else NA_real_)
            }, by = user_id]
            k <- match(out$id, s$user_id)
            for (v in c("tuits", "hueco_nocturno", "rachas", "repetidos", "adn",
                "automatico"))
                out[[v]] <- s[[v]][k]
            textos <- unique(tw[accion != "T" & nchar(norm) >= 30,
                list(user_id, norm)])
            d24 <- tw[, if (.N >= min_tuits)
                as.list(.dia_tipico(as.integer(format(t, "%H", tz = "UTC")))),
                by = user_id]
            dia <- as.matrix(d24[, -1])
            rownames(dia) <- d24$user_id
        }
        message(sprintf("%s: %d cuentas, %d con señales de tuits", g, nrow(out),
            sum(!is.na(out$rachas))))
        list(out = out, textos = textos, dia = dia)
    })
    out <- do.call(rbind, lapply(res, `[[`, "out"))
    # Coordinación: frases que escriben 5 cuentas o más
    tx <- data.table::rbindlist(lapply(res, `[[`, "textos"))
    tx[, cuentas := data.table::uniqueN(user_id), by = norm]
    co <- tx[, list(n = .N, compartidos = mean(cuentas >= 5)),
        by = user_id][n >= min_tuits]
    out$compartidos <- co$compartidos[match(out$id, co$user_id)]
    dia <- do.call(rbind, lapply(res, `[[`, "dia"))
    attr(out, "dia_tipico") <- dia[rownames(dia) %in% out$id, , drop = FALSE]
    out
}

# Señales que se muestran, en el orden de la página, con su explicación llana
.BOTLAB_SENALES <- list(
    compartidos = list(titulo = "Frases compartidas", escala = "parte",
        frase = paste0("Qué parte de sus frases propias escriben también ",
            "otras 4 cuentas o más. Las personas casi nunca coinciden palabra ",
            "por palabra; una campaña sí.")),
    ratio_seguidos = list(titulo = "Sigue a muchos, le siguen pocos",
        escala = "log10",
        frase = paste0("Cuántas veces más cuentas sigue de las que le siguen ",
            "(escala de 10 en 10). Seguir en masa es la forma barata de ganar ",
            "visibilidad.")),
    edad_dias = list(titulo = "Edad de la cuenta", escala = "log10",
        frase = paste0("Días desde que se creó la cuenta hasta que se ",
            "observó. Las campañas suelen estrenar cuentas.")),
    por_dia = list(titulo = "Mensajes al día", escala = "log10",
        frase = paste0("Media de mensajes al día desde su alta. Mucho y sin ",
            "descanso, o casi nada (cuentas que solo están para seguir).")),
    automatico = list(titulo = "Enviado por programa", escala = "parte",
        frase = paste0("Qué parte de sus mensajes salen de aplicaciones que ",
            "no son las habituales de la red (programadores, servicios ",
            "automáticos).")),
    repetidos = list(titulo = "Se repite a sí misma", escala = "parte",
        frase = paste0("Qué parte de sus mensajes ya los había escrito antes, ",
            "casi igual (sin contar enlaces, menciones ni cifras).")),
    hueco_nocturno = list(titulo = "Duerme", escala = "parte",
        frase = paste0("Qué parte de sus mensajes caen en sus 6 horas más ",
            "tranquilas. Una persona duerme y ahí apenas escribe.")),
    rachas = list(titulo = "Escribe a rachas", escala = "lineal",
        frase = paste0("Las personas escriben a ráfagas y luego callan (valor ",
            "alto). Un temporizador reparte los mensajes más regulares (cerca ",
            "de 0).")),
    adn = list(titulo = "Secuencia repetitiva (ADN digital)", escala = "lineal",
        frase = paste0("Cada acción es una letra (escribe, responde, ",
            "republica). Cuanto más se comprime la secuencia, más repetitiva ",
            "es.")),
    sin_descripcion = list(titulo = "Sin descripción", escala = "si_no",
        frase = "La biografía del perfil está vacía."),
    digitos_nombre = list(titulo = "Nombre con muchas cifras", escala = "si_no",
        frase = paste0("El nombre de usuario acaba en 4 cifras o más, como ",
            "los que proponen las redes al crear cuentas en serie.")),
    foto_defecto = list(titulo = "Sin foto", escala = "si_no",
        frase = "Mantiene la imagen por defecto de la red."))

# AUC: probabilidad de que un bot al azar tenga más valor que una persona al
# azar
.auc <- function(x, y) {
    ok <- !is.na(x)
    x <- x[ok]
    y <- y[ok]
    n1 <- sum(y)
    n0 <- sum(!y)
    if (!n1 || !n0) return(NA_real_)
    (sum(rank(x)[y]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

.BOTLAB_GRUPOS <- c("persona", "bot social", "bot tradicional",
    "seguidor falso")
.BOTLAB_PERFIL <- c("ratio_seguidos", "edad_dias", "por_dia", "sin_descripcion",
    "digitos_nombre", "foto_defecto")
.BOTLAB_TUITS  <- c("compartidos", "automatico", "repetidos", "hueco_nocturno",
    "rachas", "adn")
# Señales que se ven en YouTube y en X: base del modelo de conducta
.BOTLAB_CONDUCTA <- c("edad_dias", "hueco_nocturno", "rachas", "repetidos",
    "adn")

# Escala en la que se comparan las señales (logarítmica para las de 10 en 10)
.botlab_trans <- function(v, x)
    switch(.BOTLAB_SENALES[[v]]$escala, log10 = log10(pmax(x, 1e-3)),
        as.numeric(x))

# Cuentas reservadas para medir el acierto (misma semilla, mismo reparto)
.botlab_prueba <- function(s, prueba = 0.3, semilla = 2017) {
    set.seed(semilla)
    stats::runif(nrow(s)) < prueba
}

# Regresión logística sobre señales tipificadas, ajustada en las cuentas que no
# son de prueba y medida en las de prueba. Devuelve también el intercepto, las
# medias y las desviaciones para aplicar el modelo fuera de R (en la web).
.botlab_modelo <- function(s, vars, filas) {
    X <- as.data.frame(lapply(setNames(vars, vars), function(v)
        .botlab_trans(v, s[[v]])))[filas, , drop = FALSE]
    for (v in vars) X[[v]][is.na(X[[v]])] <- 0
    mu <- vapply(X, mean, 0)
    sg <- vapply(X, stats::sd, 0)
    sg[sg == 0] <- 1
    Z <- as.data.frame(scale(X, mu, sg))
    y <- s$bot[filas]
    te <- s$prueba[filas]
    fit <- stats::glm(y ~ ., data = cbind(Z, y = y)[!te, ],
        family = stats::binomial())
    p <- stats::predict(fit, Z[te, , drop = FALSE], type = "response")
    yt <- y[te]
    pr <- p >= 0.5
    vp <- sum(pr & yt)
    fp <- sum(pr & !yt)
    fn <- sum(!pr & yt)
    vn <- sum(!pr & !yt)
    sens <- vp / (vp + fn)
    esp <- vn / (vn + fp)
    list(variables = vars, cuentas_ajuste = sum(!te), cuentas_prueba = sum(te),
        pesos = setNames(as.list(round(stats::coef(fit)[-1], 3)), vars),
        intercepto = round(unname(stats::coef(fit)[1]), 4),
        medias = as.list(round(mu, 5)), desviaciones = as.list(round(sg, 5)),
        bots_ajuste = mean(y[!te]),
        aciertos = list(vp = vp, fp = fp, fn = fn, vn = vn),
        exactitud = (vp + vn) / sum(te), precision = vp / (vp + fp),
        sensibilidad = sens, especificidad = esp,
        f1 = 2 * vp / (2 * vp + fp + fn), auc = .auc(p, yt),
        por_grupo = lapply(setNames(.BOTLAB_GRUPOS, .BOTLAB_GRUPOS),
            function(g) {
                k <- s$grupo[filas][te] == g
                list(n = sum(k), marcadas = if (any(k)) mean(pr[k]) else NA)
            }))
}

#' Exportar los agregados del SOCIAL-LAB para la web
#'
#' Solo agregados: reparto de cada señal por grupo, día típico, capacidad de
#' cada señal para separar (AUC) y un modelo interpretable (regresión
#' logística) evaluado en cuentas que no vio al ajustarse. Ningún nombre de
#' cuenta sale de aquí.
#'
#' @param s Resultado de [botlab_cresci()].
#' @param prueba Parte de cuentas reservada para medir el acierto.
#' @return Invisible: ruta escrita.
#' @export
botlab_exportar <- function(s, dir = "web/datos", prueba = 0.3,
        semilla = 2017) {
    grupos <- .BOTLAB_GRUPOS
    trans <- .botlab_trans
    senales <- lapply(names(.BOTLAB_SENALES), function(v) {
        m <- .BOTLAB_SENALES[[v]]
        x <- trans(v, s[[v]])
        if (m$escala == "si_no") {
            dist <- lapply(grupos, function(g)
                list(grupo = g, n = sum(!is.na(x[s$grupo == g])),
                    si = mean(x[s$grupo == g], na.rm = TRUE)))
        } else {
            lim <- stats::quantile(x, c(.01, .99), na.rm = TRUE)
            br <- seq(lim[1], lim[2], length.out = 31)
            dist <- lapply(grupos, function(g) {
                xg <- x[s$grupo == g & !is.na(x)]
                if (length(xg) < 30) return(list(grupo = g, n = length(xg)))
                h <- graphics::hist(pmin(pmax(xg, lim[1]), lim[2]), breaks = br,
                    plot = FALSE)
                list(grupo = g, n = length(xg), mediana = stats::median(xg),
                    parte = h$counts / length(xg))
            })
        }
        auc <- setNames(lapply(grupos[-1], function(g) {
            k <- s$grupo %in% c("persona", g)
            .auc(x[k], s$grupo[k] == g)
        }), grupos[-1])
        c(list(id = v), m,
            list(cortes = if (m$escala != "si_no") br, grupos = dist,
                auc = auc))
    })

    # Día típico: media por grupo del reparto horario girado
    d <- attr(s, "dia_tipico")
    gd <- s$grupo[match(rownames(d), s$id)]
    dia <- lapply(grupos, function(g) list(grupo = g, n = sum(gd == g),
        parte = if (any(gd == g)) unname(colMeans(d[gd == g, , drop = FALSE]))))

    # Modelos interpretables: con lo que se ve en el perfil, y con todo
    s$prueba <- .botlab_prueba(s, prueba, semilla)
    modelos <- list(perfil = .botlab_modelo(s, .BOTLAB_PERFIL,
        rep(TRUE, nrow(s))),
        completo = .botlab_modelo(s, c(.BOTLAB_PERFIL, .BOTLAB_TUITS),
            !is.na(s$rachas)),
        sin_coordinacion = .botlab_modelo(s,
            c(.BOTLAB_PERFIL, setdiff(.BOTLAB_TUITS, "compartidos")),
            !is.na(s$rachas)))

    out <- list(generado = .ahora(),
        fuente = list(nombre = "Cresci-2017 (The Fake Project, IIT-CNR)",
            cita = paste0("Cresci, Di Pietro, Petrocchi, Spognardi y Tesconi ",
                "(2017). The paradigm-shift of social spambots. WWW ",
                "Companion, 963-972."),
            url = "https://botometer.osome.iu.edu/bot-repository/datasets.html",
            licencia = paste0("Solo para investigación académica; aquí solo ",
                "se publican agregados.")),
        grupos = lapply(grupos, function(g)
            list(grupo = g, cuentas = sum(s$grupo == g),
                con_tuits = sum(s$grupo == g & !is.na(s$rachas)))),
        senales = senales, dia_tipico = dia, modelos = modelos)
    ruta <- file.path(dir, "botlab.json")
    jsonlite::write_json(out, ruta, auto_unbox = TRUE, na = "null",
        null = "null", digits = 4)
    message(sprintf(paste0(
        "SOCIAL-LAB: %d señales · perfil F1 %.2f · completo ",
        "F1 %.2f · %.0f KB"),
        length(senales), modelos$perfil$f1, modelos$completo$f1,
        file.size(ruta) / 1024))
    invisible(ruta)
}

# -----------------------------------------------------------------------------
# Herramienta: buscador de perfiles y referencia para el formulario
# -----------------------------------------------------------------------------

# Argumentario: cuando sale un tema de agenda, las cuentas de parte repiten las
# mismas frases. Se buscan secuencias de `n` palabras seguidas que escriben
# `min_cuentas` cuentas distintas o más de la misma red en `ventana_h` horas,
# con al menos 3 palabras con contenido, y que no son expresiones hechas (las
# que salen repartidas en más de `max_dias` días). Se compara con la propia base
# (contexto español), no con Cresci-2017. Señala tanto a granjas de bots como a
# personas que siguen un argumentario. Devuelve una fila por autor: mensajes,
# mensajes con alguna frase de argumentario, frases en las que fue de los
# primeros (primer 20 % de cuentas) y sus tres frases más repetidas.
.botlab_argumentario <- function(cm, n = 6L, min_cuentas = 5L, ventana_h = 72,
        max_dias = 30, vacias = character(), titulos = character(),
        excluir = "modelo/botlab/argumentario_excluir.txt", nucleos = 1L) {
    m <- cm[is.na(desaparecido_en) & !is.na(t), list(id, red, autor, t)]
    # reutiliza `norm` (el mismo `.normalizar_texto` ya aplicado a
    # cada texto) si existe
    sel <- is.na(cm$desaparecido_en) & !is.na(cm$t)
    pal <- strsplit(if ("norm" %in% names(cm))
        cm$norm[sel] else .normalizar_texto(cm$texto[sel]), "\\s+", perl = TRUE)
    pal <- lapply(pal, function(w) w[nzchar(w)])
    L <- lengths(pal)
    if (!any(L >= n))
        return(data.table::data.table(autor = character(), mensajes = integer(),
            con_arg = integer(), pronto = integer(), n_frases = integer(),
            frases = list()))
    # todas las secuencias de n palabras de una vez (vectorizado)
    w <- unlist(pal, use.names = FALSE)
    mi <- rep(seq_along(pal), L)
    pos <- sequence(L)
    ini <- which(pos <= L[mi] - n + 1L)
    pega <- function(ix)
        do.call(paste, lapply(0:(n - 1L), function(o) w[ix + o]))
    g <- data.table::data.table(i = mi[ini],
        g = if (nucleos > 1L && .Platform$OS.type == "unix" && length(ini) >
                1e5)
        unlist(parallel::mclapply(split(ini, ceiling(seq_along(ini) / 500000L)),
            pega, mc.cores = nucleos), use.names = FALSE) else pega(ini))
    g <- unique(g)
    # primero, solo las que escriben `min_cuentas` cuentas o más (deja pocas
    # para lo demás)
    g[, autor := m$autor[i]]
    # cuentas distintas por frase con enteros y recuento, no `uniqueN` por
    # grupo (de 260 s a unos 10 s); mismo resultado
    ug <- unique(g$g)
    u <- unique(data.table::data.table(gi = match(g$g, ug),
        ai = match(g$autor, unique(g$autor))))
    varias <- ug[tabulate(u$gi, nbins = length(ug)) >= min_cuentas]
    g <- g[g %in% varias]
    # al menos 3 palabras con contenido (fuera de las vacías y de 4 letras o
    # más)
    todas <- unique(g$g)
    cont <- vapply(strsplit(todas, " ", fixed = TRUE), function(w)
        sum(nchar(w) >= 4 & !w %in% vacias), 0L)
    # fuera las fórmulas de cortesía (pésame, ánimo, saludos): lista pública
    ex <- if (file.exists(excluir)) {
        l <- readLines(excluir, warn = FALSE, encoding = "UTF-8")
        l[!grepl("^\\s*(#|$)", l)] } else character()
    formula <- if (length(ex))
        grepl(paste(ex, collapse = "|"), .botlab_plano(todas),
            perl = TRUE) else FALSE
    quedan <- todas[cont >= 3 & !formula]
    # fuera lo que es un titular (frase que aparece en un título de medio
    # o de vídeo)
    if (length(titulos) && length(quedan)) {
        bigt <- paste(titulos, collapse = " | ")
        quedan <- quedan[!vapply(quedan, function(g)
            grepl(g, bigt, fixed = TRUE), NA)]
    }
    g <- g[g %in% quedan]
    g[, `:=`(red = m$red[i], t = m$t[i])]
    # primera vez de cada cuenta con cada frase
    pr <- g[, list(t = min(t)), by = list(red, g, autor)]
    cand <- pr[,
        list(cuentas = .N,
            dias = as.numeric(difftime(max(t), min(t), units = "days"))),
        by = list(red, g)][cuentas >= min_cuentas & dias <= max_dias]
    pr <- pr[cand[, list(red, g)], on = c("red", "g"), nomatch = 0L]
    data.table::setorder(pr, red, g, t)
    # que `min_cuentas` la escriban dentro de `ventana_h` horas
    ok <- pr[, list(ok = .N >= min_cuentas &&
        any(as.numeric(difftime(t[min_cuentas:.N], t[1:(.N - min_cuentas + 1L)],
            units = "hours")) <= ventana_h),
        cuentas = .N), by = list(red, g)][ok == TRUE]
    pr <- pr[ok, on = c("red", "g"), nomatch = 0L]
    pr[, pronto := seq_len(.N) <= max(1L, ceiling(0.2 * .N)), by = list(red, g)]
    usa <- unique(g[ok, on = c("red", "g"), nomatch = 0L, list(autor, i)])
    tot <- m[, list(mensajes = .N), by = autor]
    con <- usa[, list(con_arg = data.table::uniqueN(i)), by = autor]
    top <- pr[order(-cuentas),
        list(pronto = sum(pronto), frases = list(utils::head(unique(g), 3)),
            n_frases = .N), by = autor]
    out <- merge(merge(tot, con, by = "autor", all.x = TRUE), top, by = "autor",
        all.x = TRUE)
    out[is.na(con_arg), con_arg := 0L][is.na(pronto),
        pronto := 0L][is.na(n_frases), n_frases := 0L]
    out
}

# --- Huella social: cómo conversa una cuenta (sin LLM: léxicos y recuentos) ---
# Texto plano para los léxicos: minúsculas, sin tildes, sin enlaces ni menciones
.botlab_plano <- function(x) {
    x <- chartr("áéíóúüñàèìòùâêîôû", "aeiouunaeiouaeiou", .normalizar_texto(x))
    trimws(gsub("[^a-z ]+", " ", x))
}

# Léxico de modelo/botlab (una entrada por línea, «*» = cualquier final) → regex
.botlab_lexico <- function(archivo) {
    l <- trimws(readLines(archivo, warn = FALSE, encoding = "UTF-8"))
    # «*» sobrevivía mal (.botlab_plano lo borraba antes de
    # convertirlo) y «idiota*» solo casaba «idiota»;
    # se protege con una marca de letras que el texto plano respeta
    l <- gsub("\\*", "zstarz", l[nzchar(l) & !startsWith(l, "#")])
    l <- .botlab_plano(l)
    l <- gsub("zstarz", "[a-z]*", gsub(" ", " +", l[nzchar(l)]))
    paste0("(^| )(", paste(l, collapse = "|"), ")( |$)")
}

# SOCIESCORE (`regla:sociescore-v4.21`; asistente:claude, sin verificar;
# historial de versiones en notas/plan_botlab.md). Cinco ejes de 0 a 100 con
# 100 = conducta deseable según una regla pública; nota = media simple de los
# cinco con dato en al menos tres; letras por cortes fijos (20/40/60/80,
# `.botlab_grado`); el percentil por red solo informa. Mínimo `min_n` mensajes
# (10). Los parámetros y lo que hace cada interruptor, en `.BL40()`; se cambian
# con options(botlab.v40 = list(...)) sin tocar el código.
#   variedad      lo que ve (entropía del reparto entre tipos de canal; el
#                 reparto entre canales lo mide Amplitud), temas (entropía del
#                 reparto entre temas de los vídeos donde comenta;
#                 `data/botlab/temas/video_tema.tsv` si existe, si no
#                 `modelo/botlab/temas.csv`) y lo que dice (no repetirse, no
#                 autorrepetirse, dispersión, repetición de fondo de
#                 R/botlab_autorepeticion.R), a partes iguales. En X, el tipo
#                 es el de la cuenta a la que responde y el tema sale del
#                 propio mensaje
#   tono          100 × max(0, 1 − Σpeso / (n + 10) / 0,50) y tope por
#                 frecuencia de hostiles; un mensaje suma el peso de su nivel
#                 más probable (leve 0,5 · media 1 · grave 1,5) si esa
#                 probabilidad es >= `tono_u` y, como mínimo, el de los léxicos
#                 de tono (`modelo/botlab/lexico_<nombre>.txt`); un mensaje
#                 grave pone techo
#   elaboracion   longitud (mediana de palabras por mensaje; hilos de la misma
#                 persona en X, un solo mensaje), riqueza léxica (solo con 100
#                 palabras o más; si no, su peso se reparte), «da razones» (sin
#                 años sueltos) y uso del lenguaje (R/botlab_lenguaje.R:
#                 proporción de mensajes cuidados en ortografía, tildes,
#                 puntuación, mayúsculas y signos de apertura; neutral ante la
#                 longitud)
#   participacion mitad diálogo y mitad valoración (positiva, a otras personas o
#                 al creador, entera; sin balance negativo); lo hostil no
#                 cuenta
#   amplitud      100 × mín(1, Q_r / `amp_umbral`)
#                 (procesos/30_analizar/botlab_amplitud.R: cociente frente al
#                 azar con validación cruzada y pertenencia gradual), con 3
#                 comentarios de YouTube (primer nivel o respuestas) o más y el
#                 suavizado común; en X, sus respuestas a cuentas con canal
#                 equivalente
# Independencia no entra en la nota: la coincidencia de textos queda como aviso
# con pruebas en la ficha.
# `canal_tipo`: tipo de cada canal (`modelo/botlab/canales_tipo.csv`);
# `tema_vid`: tema(s) de cada vídeo por su título.
# Emojis: se mantienen como fichas para detectar repeticiones y hostilidad
.BOTLAB_EMOJI <- "[\U0001F000-\U0001FAFF←-⯿☀-➿]"
# 🤮 💩 🤢: dos ya cuentan como hostil
.BOTLAB_EMOJI_ASCO <- "[\U0001F92E\U0001F4A9\U0001F922]"
# 🤮 🤬 😡 💀 👹 ☠
.BOTLAB_EMOJI_ODIO <- "[\U0001F92E\U0001F92C\U0001F621\U0001F480\U0001F479☠]"
# Texto normalizado para detectar repeticiones, con los emojis como fichas
# (también cuentan los mensajes muy cortos)
.botlab_clave_repeticion <- function(texto) {
    t <- tolower(gsub("https?://\\S+|@\\S+", " ", texto, perl = TRUE))
    t <- gsub(paste0("(", .BOTLAB_EMOJI, ")"), " \\1 ", t, perl = TRUE)
    t <- gsub("[!-/:-@\\[-`{-~¡¿“”«»…]", " ", t, perl = TRUE)
    trimws(gsub("\\s+", " ", t, perl = TRUE))
}
.botlab_entropia <- function(x, k) {
    x <- x[!is.na(x)]
    if (!length(x)) return(NA_real_)
    p <- as.numeric(table(x)) / length(x)
    min(1, -sum(p * log(p)) / log(k))
}
# Tope de Tono por frecuencia, diálogo hostil y resta por concentración en un
# vídeo.
.BL35 <- function() utils::modifyList(list(
    # un mensaje con peso de tono >= 0,5 (al menos «leve» de media) cuenta como
    # hostil
    peso_hostil = 0.5, tono_h0 = 0.05, tono_h1 = 0.20, tono_min = 40,
    # un hilo que solo sostienen mensajes hostiles no cuenta como diálogo
    dial_host = 0,
    vid_umbral = 0.5, vid_resta = 0.5),
    getOption("botlab.v35", list()))
# Parámetros del SOCIESCORE. `tono_u` y `razon_senales` salen de la validación
# externa con la API (data/botlab/validacion_v4/analisis.md): umbral 0,5 y, en
# las dos redes, conectores, cifras sin años y comillas, sin enlaces.
# Se pueden cambiar con options(botlab.v40 = list(...)) sin tocar el código.
.BL40 <- function() utils::modifyList(list(
    tono_u = 0.5, peso_nivel = c(leve = 0.5, media = 1, grave = 1.5),
    razon_senales = list(youtube = c("conectores", "cifras", "comillas"),
        x = c("conectores", "cifras", "comillas")),
    # «máximo» fijo y el mismo en todas las redes: 20 palabras de mediana
    # (dos frases) y 1 de cada 3 mensajes con razón
    elab_pal = 20, elab_razones = 1/3, riqueza_min_pal = 100,
    # FALSE = umbrales fijos; TRUE = en cada otra red, el mismo percentil que
    # en YouTube
    umbral_por_red = FALSE,
    # con menos cuentas elegibles en una red se usan los umbrales de YouTube
    # (solo si umbral_por_red)
    min_cuentas_pct_red = 10,
    # MATTR-100 que vale 0 y 1 (fijos; NULL = percentiles 5 y 95 de la
    # población)
    riqueza_p = c(0.62, 0.77),
    elab_pesos = c(longitud = 0.30, riqueza = 0.10, razones = 0.25,
        lenguaje = 0.35),
    # «da razones» estricto: sin @menciones ni #etiquetas, cifra solo con
    # unidad, decimal o %; mínimo de palabras; una pregunta de menos de
    # `razon_preg_pal` palabras no cuenta por su conector
    razon_estricta = TRUE, razon_min_pal = 8, razon_preg_pal = 15,
    # con menos del 15 % de mensajes cuidados (`n`), la Elaboración no pasa
    # de 55 (`max`); NULL = sin techo
    elab_techo = c(n = 0.15, max = 55),
    # un mensaje repetido literalmente cuenta una vez en Elaboración
    # (longitud, razones, lenguaje)
    elab_dedup = TRUE,
    # peso mínimo de tono del mensaje si casa con el léxico
    # (modelo/botlab/lexico_<nombre>.txt); numeric(0) = sin léxicos; el peso
    # final es el mayor entre el clasificador y el léxico
    tono_lex = c(desprecio = 1, humilla = 1, castigo = 0.5, insulto = 1,
        odio_identidad = 1, apodo = 0.5, denigra = 0.5, apodo_nuevo = 0.5,
        # violencia (grave), deshumanización, burla física y «terrorista
        # musulmán» o «ha matado españoles» como etiqueta (regla:tono-hostil-v1)
        violencia = 1.5, deshumaniza = 1, burla = 0.5, acusa_grave = 0.5),
    # uso del lenguaje: "cuidada" (proporción de mensajes cuidados,
    # regla:lenguaje-v2) o "media" (nota media de los mensajes)
    len_modo = "cuidada",
    # "media": 0,5 → 0 y 0,9 → 1; "cuidada": proporción de mensajes cuidados que
    # vale 1 (3 de cada 4)
    len_0 = 0.5, len_1 = 0.9, len_max = 0.75,
    # mínimo de mensajes puntuables; sin la columna `cuidado` del fichero,
    # mensaje cuidado = nota >= len_cuidada
    len_min = 5, len_cuidada = 0.85,
    # 3 tipos de canal y 5 temas a partes iguales = máximo de la entropía
    k_tipos = 3, k_temas = 5,
    # Q_r (cociente frente al azar) que vale 100 en Amplitud (1 = repartir
    # como el azar)
    amp_umbral = 0.75,
    # 1 de cada 3 hilos con diálogo y 1,3 mensajes por hilo = máximo
    dial_hilos = 1/3, dial_mph = 0.3,
    # etiqueta de video_tema.tsv que significa «sin tema definido»
    tema_ignorar = "otro",
    # peso de la valoración al creador o al vídeo frente a la dirigida a otra
    # persona
    val_creador = 1,
    # Variedad con la repetición de fondo (regla:autorepeticion-v3); FALSE =
    # sin ella
    var_fondo = TRUE,
    # tipo y tema también en X (Variedad); FALSE = X sin Variedad ni Amplitud
    x_ve = TRUE,
    # mínimo de comentarios para Amplitud y suavizado común (5 comentarios de
    # previa)
    amp_min = 3, amp_k = 5,
    # las respuestas de YouTube también cuentan para Amplitud (FALSE = solo el
    # primer nivel)
    amp_respuestas = TRUE,
    # semejanza entre agrupaciones = coseno de sus perfiles de audiencia
    # ("cero" = 0 entre núcleos)
    amp_s = "coseno", amp_fusion = 0.5,
    # Cada parámetro se deshace por separado
    # (`options(botlab.v40 = list(...))`).
    # Variedad: pesos tipos/temas/lo que dice, 1/3 cada uno; `var_dominios`
    # (dominios por mensaje con qwen) queda APAGADO: probado y no aprobado.
    # Variedad por dominios: ruta de dominio_subtema.tsv (qwen), pesos
    # tipos/temas/dice, mensajes de previa del entorno y mínimo de mensajes con
    # dominio
    var_dominios = NULL, dom_modo = "dominio", var_pesos = c(1/3, 1/3, 1/3),
    dom_k0 = 5, dom_min = 5,
    # Participación constructiva: un mensaje hostil o descalificador no cuenta
    # como diálogo (mensajes por hilo) ni como valoración
    part_constr = TRUE,
    # riqueza corregida por longitud: (n·r + k·mu)/(n + k), n = palabras usadas
    # (0 = sin corrección)
    riqueza_k = 100, riqueza_mu = 0.708,
    # Elaboración M4: en longitud y razones un mensaje no cuidado cuenta
    # `elab_mal` (0 = como uno cuidado; 1-2: valen 0, 3: solo los cuidados;
    # probados y descartados)
    elab_cuidados = 4, elab_mal = 0.5, amp_hostil = TRUE, amp_hostil_pal = 40,
    # Tono: `tono_eval` mide sobre los mensajes evaluables (3 palabras o más, o
    # con peso >= 0,5); `tono_emoji` = emojis de desprecio
    # (modelo/botlab/lexico_emoji_hostil.txt) cuentan como hostil
    # (uno, leve; dos o más, medio); `tono_emoji_dirigido` = un mensaje de solo
    # emojis cuenta solo si responde a otro perfil o menciona a alguien;
    # `tono_eval_min` = parte mínima de mensajes evaluables (0 = sin mínimo).
    tono_eval = TRUE, tono_eval_min = 0, tono_emoji = TRUE,
    tono_emoji_dirigido = TRUE,
    # Participación: `part_emoji` = un mensaje con más emojis que palabras no
    # cuenta como diálogo ni valoración. Variedad: `var_cap` = k: no pasa de
    # 100·(k + lo que dice) (NULL = sin tope).
    part_emoji = TRUE, var_cap = 0.3,
    # con menos de `var_min_texto` mensajes con texto (3 palabras o más,
    # como Tono) Variedad no se puntúa («sin texto suficiente»); el
    # suavizado la dejaba en la media de la población. 0 = sin mínimo.
    var_min_texto = 10,
    # un mensaje grave pone techo `grave_tono` a Tono (NULL = sin techo).
    # Grave = amenaza velada en segunda persona (`lexico_velada.txt`) o
    # violencia, amenaza o deshumanización con peso >= `grave_peso` dirigida
    # a otro perfil (`grave_dirigido`), sin contar lo citado ni atribuido a
    # otro ni las consignas (`lexico_consigna.txt`); `grave_min` mensajes
    # graves como mínimo; `grave_nota` = nota máxima con algún mensaje grave
    # (NULL = sin techo de nota; 59.99 = nunca B)
    grave_tono = 40, grave_peso = 1, grave_dirigido = TRUE, grave_min = 1,
    grave_nota = NULL,
    # réplica con descalificación. Un mensaje marcado «ataque a la persona» y
    # sin otra señal hostil (etiqueta, amenaza, léxicos de insulto o
    # desprecio, emojis) es una réplica si, sin las fórmulas de ataque ni los
    # insultos, conserva al menos `replica_pal` palabras (`replica_pal_razon`
    # si además da razones) y esas palabras son al menos `replica_frac` del
    # mensaje. Su peso de Tono no pasa de `replica_peso`. `replica_pal = 0` =
    # sin réplicas.
    replica_pal = 20, replica_pal_razon = 10, replica_frac = 0.6,
    replica_peso = 0.5,
    # letra A solo con este número de ejes con dato como mínimo
    a_ejes_min = 4,
    # tope de nota por repetición de fondo (NULL = sin tope); 19,99 = nunca
    # más de E; `rep_min` = parte de mensajes casi iguales; `rep_n` = mensajes
    # con texto como mínimo
    rep_tope = 19.99, rep_min = 0.9, rep_n = 20,
    # léxicos de descalificación personal (`denigra`) y apodos despectivos
    # nuevos (`apodo_nuevo`); `tono_lex_pal` = menos de N palabras para que el
    # léxico cuente (un insulto dentro de un mensaje largo y razonado puede
    # ser crítica mordaz)
    tono_lex_pal = list(denigra = 40, deshumaniza = 40, burla = 40,
        acusa_grave = 40),
    # APAGADO (precisión 40 % en 100 mensajes). 0.5 = peso mínimo de un
    # insulto escrito en MAYÚSCULAS (modelo/botlab/lexico_grito.txt, texto
    # original)
    tono_grito = NULL,
    # Amplitud: `amp_fusion_s` = coseno S entre ecosistemas a partir del cual se
    # unen (NULL = sin unión); `amp_s_pot` y `amp_cap`: probados y NO aprobados
    # (1 y NULL = sin efecto)
    amp_fusion_s = 0.5, amp_s_pot = 1, amp_cap = NULL),
    getOption("botlab.v40", list()))
# Mensajes graves que ponen techo a Tono. Grave = amenaza velada en
# segunda persona (`lexico_velada.txt`), o violencia, amenaza o deshumanización
# (léxicos) con peso de Tono >= `grave_peso`, dirigida a otro perfil. No cuenta
# lo que va entre comillas ni lo que se atribuye a otro («quien dice que…»,
# «según…», «X dijo…»; se corta en la coma o el punto siguiente, así una
# amenaza propia al lado de una cita sigue contando) ni las consignas y
# posturas generales (`lexico_consigna.txt`: «muerte a…», «pena de muerte»,
# «paredón»), que pesan en Tono pero no ponen techo.
.botlab_grave <- function(texto, plano_h, peso, a_otro, amenaza_re,
        P = .BL40(), dir = "modelo/botlab") {
    lx <- function(f) .botlab_lexico(file.path(dir, f))
    cand_re <- paste(c(amenaza_re, lx("lexico_violencia.txt"),
        lx("lexico_deshumaniza.txt")), collapse = "|")
    vel_re <- lx("lexico_velada.txt")
    con_re <- lx("lexico_consigna.txt")
    sel <- which(grepl(cand_re, plano_h, perl = TRUE) |
        grepl(vel_re, plano_h, perl = TRUE))
    out <- rep(FALSE, length(texto))
    if (!length(sel)) return(out)
    t <- gsub("\"[^\"]{3,}\"|\u00ab[^\u00bb]*\u00bb|\u201c[^\u201d]*\u201d",
        " ", texto[sel], perl = TRUE)
    t <- gsub(paste0("(?i)\\b(?:quien(?:es)?|los que|el que|alguien)?\\s*",
        "(?:dice[n]?|dec[i\u00ed]a[n]?|dijo|dijeron|ha[n]? dicho|",
        "seg[u\u00fa]n|asegura[n]?|gritaba[n]?|grita[n]?|ped[i\u00ed]a[n]?|",
        "pide[n]?|afirma[n]?|escribi[o\u00f3])\\b[^.;!?,\n]*"), " ", t,
        perl = TRUE)
    th <- .botlab_plano_hostil(t)
    # dos pasadas: el espacio que consume una coincidencia es el de la
    # siguiente
    tc <- gsub(con_re, " ", gsub(con_re, " ", th, perl = TRUE), perl = TRUE)
    lex <- grepl(cand_re, tc, perl = TRUE) & peso[sel] >= P$grave_peso &
        (a_otro[sel] | !isTRUE(P$grave_dirigido))
    out[sel] <- lex | grepl(vel_re, th, perl = TRUE)
    out
}
# palabras propias de un mensaje: las que quedan al quitar las fórmulas
# de ataque, los insultos y los léxicos de tono (`plano_h` ya normalizado).
.botlab_propias <- function(plano_h, ataque_re, desc_re, P = .BL40(),
        dir = "modelo/botlab") {
    res <- c(ataque_re, desc_re, vapply(names(P$tono_lex), function(k)
        .botlab_lexico(file.path(dir, paste0("lexico_", k, ".txt"))), ""))
    # dos pasadas: el espacio que consume una coincidencia es el de la
    # siguiente
    for (r in res) plano_h <- gsub(r, " ", gsub(r, " ", plano_h, perl = TRUE),
        perl = TRUE)
    lengths(regmatches(plano_h, gregexpr("[a-z]+", plano_h)))
}

# réplica con descalificación (ver `replica_pal` en `.BL40()`). Un
# mensaje con «ataque a la persona» (`lexico_ataque.txt`) y sin otra señal
# hostil, que además tiene contenido propio. No cuenta si es grave.
.botlab_replica <- function(x, ataque_re, desc_re, P = .BL40()) {
    out <- rep(FALSE, nrow(x))
    sel <- which(x$ataq & !x$desc & !x$etiq & !x$amen & !x$emo & !x$lexhit &
        !x$grave)
    if (length(sel)) {
        own <- .botlab_propias(x$plano_h[sel], ataque_re, desc_re, P)
        out[sel] <- (own >= P$replica_pal |
            (own >= P$replica_pal_razon & x$razon[sel])) &
            own / pmax(x$palabras[sel], 1) >= P$replica_frac
    }
    out
}
# Peso de tono de cada mensaje: el del nivel más probable si su
# probabilidad llega a `u`; si no, 0
.botlab_peso_tono <- function(pw, u = .BL40()$tono_u, w = .BL40()$peso_nivel) {
    P <- cbind(pw$p_leve, pw$p_media, pw$p_grave)
    m <- max.col(P, ties.method = "first")
    pm <- P[cbind(seq_len(nrow(P)), m)]
    setNames(ifelse(pm >= u, unname(w[m]), 0), pw$mensaje_id)
}
# Señales de «da razones» (Elaboración): conectores del léxico, cifras (sin años
# sueltos), enlaces y comillas; `sen` dice cuáles cuentan en la red
.botlab_razon <- function(texto, plano, razones_re, sen, palabras = NULL,
        P = .BL40()) {
    r <- rep(FALSE, length(texto))
    est <- isTRUE(P$razon_estricta) && !is.null(palabras)
    # una pregunta corta («¿porque no detienen…?») no argumenta por llevar
    # un conector
    pregunta <- if (est) grepl("\\?\\s*$", trimws(texto)) & palabras <
        P$razon_preg_pal else rep(FALSE, length(texto))
    if ("conectores" %in% sen && !is.null(razones_re)) r <- r |
        (grepl(razones_re, plano, perl = TRUE) & !pregunta)
    if ("cifras" %in% sen) {
        # los años sueltos (1900-2099) no son una cifra de datos; «2023
        # personas» o «2,5» sí
        t <-
            gsub(paste0("(?<![0-9.,])(19|20)[0-9]{2}(?![0-9]|[.,][0-9]| ",
                "?(%|€|euros|millones|mil|personas|muertos|votos|escaños))"),
                " ",
                texto, perl = TRUE)
        if (est) {
            # sin @menciones ni #etiquetas (sus dígitos no son una cifra)
            # y la cifra, con unidad, decimal o %
            t <- gsub("[@#]\\S+", " ", t, perl = TRUE)
            r <- r |
                grepl(paste0("[0-9]+[.,][0-9]+|[0-9]+ ",
                    "?(%|€|euros|millones|mil|años|personas|muertos|votos|",
                    "escaños)"), t, perl = TRUE)
        } else r <- r |
            grepl(paste0("[0-9]{3,}|[0-9]+[.,][0-9]+|[0-9]+ ",
                "?(%|€|euros|millones|mil|años|personas|muertos|votos|",
                "escaños)"), t,
                perl = TRUE)
    }
    if ("enlaces" %in% sen) r <- r |
        grepl("https?://|www\\.", texto, perl = TRUE)
    if ("comillas" %in% sen) r <- r | grepl("[«“\"]", texto, perl = TRUE)
    if (est) r <- r & palabras >= P$razon_min_pal
    r
}
# Hilos de la misma persona en X: cada mensaje apunta a la raíz de su cadena de
# respuestas a sí misma (YouTube: cada mensaje es su raíz)
.botlab_raiz_hilo <- function(id, padre, autor, red) {
    par <- ifelse(red == "x" & !is.na(padre), sub("^x:", "", padre),
        NA_character_)
    ip <- match(par, id)
    ip[!is.na(ip) & autor[ip] != autor] <- NA
    raiz <- seq_along(id)
    for (it in 1:30) { s <- !is.na(ip[raiz])
        if (!any(s)) break
        raiz[s] <- ip[raiz[s]] }
    id[raiz]
}
# Cálculo por cuenta de la huella (preparación de los mensajes y una fila por
# cuenta). Va aparte de `.botlab_huella` para poder calcular solo las cuentas
# con cambios (modo incremental); cada cuenta se calcula con sus propios
# mensajes, así que el resultado no depende de qué otras cuentas haya.
.botlab_huella_calc <- function(x, desc_re, val_re, ataque_re = NULL,
        amenaza_re = NULL, etiqueta_re = NULL, neg_re = NULL,
        vacias = character(0),
        vocab = character(0), canal_tipo = character(0), tema_vid = list(),
        razones_re = NULL, min_pal_part = 3, autorep = numeric(0),
        disp = numeric(0), pesos = numeric(0), canal_video = character(0),
        lenguaje = numeric(0), cuidado = numeric(0), nucleos = 1L,
        ent_dom = numeric(0),
        ctx_tipo = character(0), tema_x = NULL) {
    P40 <- .BL40()
    t_h <- Sys.time()
    x[, plano := .botlab_plano(texto)]
    # Tono: el léxico hostil se aplica a un texto limpio: sin lo que va
    # entre comillas (cita), sin lo que le llaman o le tachan
    # («me llaman facha») ni lo negado («no soy fascista», «no es un idiota»)
    x[, plano_h := .botlab_plano_hostil(texto)]
    casa <- function(re) if (is.null(re))
        rep(FALSE, nrow(x)) else grepl(re, x$plano_h, perl = TRUE)
    # «da razones» (Elaboración): señales configurables por red
    # (`.BL40()$razon_senales`), sin años sueltos
    razon <- rep(FALSE, nrow(x))
    for (rd in unique(x$red)) { s <- x$red == rd
        sen <- P40$razon_senales[[rd]] %||% P40$razon_senales$youtube
        razon[s] <- .botlab_razon(x$texto[s], x$plano[s], razones_re, sen,
            palabras = lengths(regmatches(x$plano[s],
                gregexpr("[a-z]+", x$plano[s]))), P = P40) }
    x[, `:=`(desc = grepl(desc_re, plano_h, perl = TRUE),
        val = grepl(val_re, plano, perl = TRUE), razon = razon,
        ataq = casa(ataque_re), amen = casa(amenaza_re),
        etiq = casa(etiqueta_re),
        palabras = lengths(regmatches(plano, gregexpr("[a-z]+", plano))))]
    # tres o más emojis de asco, ira, muerte o demonio también cuentan
    # como hostil
    # dos emojis de asco o desprecio (🤮🤮, 💩💩) o tres de asco, ira, muerte
    # o demonio cuentan como hostil
    x[, emo := lengths(regmatches(texto,
        gregexpr(.BOTLAB_EMOJI_ASCO, texto, perl = TRUE))) >= 2L |
        lengths(regmatches(texto,
            gregexpr(.BOTLAB_EMOJI_ODIO, texto, perl = TRUE))) >= 3L]
    x[, clave_rep := .botlab_clave_repeticion(texto)]
    x[, hostil := desc | ataq | etiq | amen | emo]
    # Tono por gravedad (regla:tono-cpu-v1; solo niveles claros):
    # el peso de cada mensaje (0; leve 0,5 · media 1 · grave 1,5) sale de
    # data/botlab/tono/peso_cpu.tsv (procesos/30_analizar/tono_local.py
    # peso_cpu) con `.botlab_peso_tono`; sin peso, el léxico es la señal de
    # respaldo (1 si hostil, 0 si no)
    x[, peso := {p <- unname(pesos[id])
        data.table::fifelse(is.na(p), as.numeric(hostil), p)}]
    # `tono_lex`: los léxicos de desprecio, humillación y castigo dan un
    # peso mínimo (el mayor entre el del clasificador y el del léxico), venga de
    # quien venga
    x[, lexhit := FALSE]
    for (k in names(P40$tono_lex)) { w_k <- P40$tono_lex[[k]]
        re_k <- .botlab_lexico(file.path("modelo/botlab",
            paste0("lexico_", k, ".txt")))
        sel_k <- grepl(re_k, x$plano_h, perl = TRUE)
        # `tono_lex_pal` = máximo de palabras para que el léxico `k`
        # cuente (el insulto de un mensaje largo y razonado puede ser crítica
        # mordaz)
        if (!is.null(P40$tono_lex_pal[[k]])) sel_k <- sel_k &
            lengths(regmatches(x$plano_h, gregexpr("[a-z]+", x$plano_h))) <
            P40$tono_lex_pal[[k]]
        x[sel_k, `:=`(peso = pmax(peso, w_k), lexhit = TRUE)] }
    # v4.14 (`tono_grito`, regla:tono-hostil-v1): insulto o palabra de asco
    # escrito en MAYÚSCULAS (palabra de 4 letras o más) en el texto original
    if (!is.null(P40$tono_grito) &&
            file.exists("modelo/botlab/lexico_grito.txt")) {
        re_g <- .botlab_lexico("modelo/botlab/lexico_grito.txt")
        mayus <- vapply(regmatches(x$texto,
            gregexpr("(?<![\\p{L}])\\p{Lu}{4,}(?![\\p{L}])", x$texto,
                perl = TRUE)), paste, "", collapse = " ")
        sel_g <- nzchar(mayus) & grepl(re_g, .botlab_plano(mayus), perl = TRUE)
        x[sel_g, peso := pmax(peso, P40$tono_grito)] }
    # `tono_emoji`: léxico público de emojis de desprecio o asco
    # (modelo/botlab/lexico_emoji_hostil.txt)
    if (isTRUE(P40$tono_emoji)) {
        ef <- readLines("modelo/botlab/lexico_emoji_hostil.txt", warn = FALSE,
            encoding = "UTF-8")
        ef <- ef[!grepl("^\\s*(#|$)", ef)]
        eh <- lengths(regmatches(x$texto,
            gregexpr(paste0("(", paste(trimws(ef), collapse = "|"), ")"),
                x$texto, perl = TRUE)))
        # un mensaje de solo emojis (sin 3 palabras) de desprecio cuenta
        # solo si va dirigido: responde a otro perfil o menciona a alguien
        # (`tono_emoji_dirigido`)
        if (isTRUE(P40$tono_emoji_dirigido)) {
            pal0 <- lengths(regmatches(x$plano, gregexpr("[a-z]+", x$plano)))
            dir <- (x$respuesta &
                (is.na(x$autor_padre) | x$autor_padre != x$autor)) |
                grepl("@", x$texto, fixed = TRUE)
            eh[pal0 < min_pal_part & !dir] <- 0L }
        x[eh >= 1L, `:=`(peso = pmax(peso, 0.5), hostil = TRUE)]
        x[eh >= 2L, peso := pmax(peso, 1)] }
    # uso del lenguaje de cada mensaje, buscado una vez para todos (dentro de
    # cada cuenta costaba 150 ms por cuenta, el 80 % del cálculo)
    x[, `:=`(len_s = unname(lenguaje[id]), cuid_s = if (length(cuidado))
        unname(cuidado[id]) else rep(NA_real_, .N))]
    # lo que ve: tipo del canal (YouTube); temas: de los vídeos (YouTube) o del
    # propio mensaje (X)
    yt <- "video_id" %in% names(x)
    x[, tipo := if (yt) unname(canal_tipo[video_id]) else NA_character_]
    x[, tema1 := if (yt) vapply(video_id, function(v) { t <- tema_vid[[v]]
        if (is.null(t) || !length(t)) NA_character_ else t[1] }, "")
        else NA_character_]
    # también en X. Tipo: el de la cuenta a la que se responde (`ctx_tipo`:
    # usuario de X en minúsculas → tipo del canal de YouTube equivalente o de
    # modelo/botlab/x_cuentas_tipo.csv). Tema: el primero de temas.csv que
    # casa con el propio mensaje (`tema_x`), como el vídeo en YouTube
    if (length(ctx_tipo)) { sx <- x$red == "x" & x$contexto != "propia"
        if (any(sx)) x[sx, tipo := unname(ctx_tipo[tolower(contexto)])] }
    if (length(tema_x)) { sx <- x$red == "x"
        if (any(sx))
            x[sx, tema1 := vapply(plano, function(p) {
                for (k in names(tema_x)) if (grepl(tema_x[[k]], p, perl = TRUE))
                    return(k)
                NA_character_ }, "")] }
    # un vídeo con varios temas cuenta en el primero que casa (orden de
    # temas.csv)
    x[, hilo_id := data.table::fifelse(is.na(padre_id),
        data.table::fifelse(red == "x", paste0("x:", id), id), padre_id)]
    x[, a_otro := respuesta & (is.na(autor_padre) | autor_padre != autor)]
    x[, grave := .botlab_grave(texto, plano_h, peso, a_otro, amenaza_re)]
    x[, replica := FALSE]
    if (P40$replica_pal > 0) {
        x[, replica := .botlab_replica(x, ataque_re, desc_re, P40)]
        x[replica == TRUE, peso := pmin(peso, P40$replica_peso)]
    }
    # la valoración dirigida a otras personas cuenta entera; la dirigida al
    # creador del vídeo (comentario suelto o respuesta a él), la mitad
    x[, a_creador := !a_otro |
        (!is.na(autor_padre) & !is.na(canal_video[video_id]) & autor_padre ==
            canal_video[video_id])]
    # hilos de la misma persona en X = un solo mensaje (longitud y razones)
    x[, uni := .botlab_raiz_hilo(id, padre_id, autor, red)]
    # Por cuenta (preferencia R, en paralelo): las cuentas
    # se reparten en trozos contiguos, cada uno lo calcula un proceso hijo
    # (`parallel::mclapply`, fork) y los resultados se pegan en el orden de
    # aparición, así que la tabla sale igual que en serie
    message(sprintf("SOCIAL-LAB huella: preparación de %d mensajes en %.0f s",
        nrow(x), as.numeric(difftime(Sys.time(), t_h, units = "secs"))))
    calc_h <- function(x) x[, {
        # `elab_cuidados`: un mensaje cuenta para Elaboración solo si es
        # cuidado (sin dato de lenguaje = cuenta); escribir mucho y mal no es
        # elaborar
        cu_ok <- if (P40$elab_cuidados > 0 && length(cuidado)) { z <- cuid_s
            is.na(z) | z == 1 } else rep(TRUE, .N)
        w <- unlist(regmatches(if (P40$elab_cuidados >= 2)
            plano[cu_ok] else plano,
            gregexpr("[a-z]+", if (P40$elab_cuidados >= 2)
                plano[cu_ok] else plano)))
        # también emojis y mensajes muy cortos repetidos
        rep_lit <- mean(duplicated(clave_rep) & nchar(clave_rep) >= 1)
        # autorrepetición casi igual (una consigna repetida con
        # variaciones; R/botlab_autorepeticion.R) y dispersión de lo que dice
        ar <- autorep[autor]
        ar <- if (is.na(ar)) 0 else ar
        dsp <- disp[autor]
        rep <- max(rep_lit, ar)
        # riqueza léxica solo con 100 palabras o más en total (ventana de
        # 100 sobre el texto conjunto); con menos, sin dato y su peso se reparte
        wh <- utils::head(w, 2000)
        mt <- if (length(wh) >= P40$riqueza_min_pal)
            mean(vapply(seq_len(length(wh) - 99L), function(i)
                length(unique(wh[i:(i + 99L)])) / 100, 0)) else NA_real_
        if (!is.na(mt) && P40$riqueza_k > 0)
            mt <- (length(wh) * mt + P40$riqueza_k * P40$riqueza_mu) /
            (length(wh) + P40$riqueza_k)
        # Participación: un mensaje de solo emojis o casi sin
        # texto (menos de `min_pal_part` palabras) no cuenta como
        # diálogo (ni como «vuelve» ni como respuesta) ni como valoración; sí
        # cuenta en los denominadores (diluye)
        ok_t <- palabras >= min_pal_part
        ok_p <- ok_t
        if (isTRUE(P40$part_emoji)) ok_p <- ok_p &
            !(lengths(regmatches(texto,
                gregexpr(.BOTLAB_EMOJI, texto, perl = TRUE))) > palabras)
        P35 <- .BL35()
        # mensaje hostil según el peso de tono (solo niveles claros)
        hm <- peso >= P35$peso_hostil
        th <- table(hilo_id)
        nh <- length(th)
        hilos_ok <- function(ok) { to <- table(hilo_id[ok])
            union(names(to)[to >= 2], unique(hilo_id[a_otro & ok])) }
        # un hilo cuenta como diálogo pleno si lo sostienen mensajes no
        # hostiles; si solo lo sostienen hostiles, cuenta `dial_host`
        # también el hostil o descalificador del léxico
        hmc <- if (isTRUE(P40$part_constr)) hm | hostil else hm
        h_lim <- hilos_ok(ok_p & !hmc)
        h_tod <- hilos_ok(ok_p)
        dh <- mean(ifelse(names(th) %in% h_lim, 1,
            ifelse(names(th) %in% h_tod, P35$dial_host, 0)))
        okc <- if (isTRUE(P40$part_constr)) ok_p & !hmc else ok_p
        mph <- sum(okc) / nh
        pw <- mean(palabras)
        pos <- sum(val & okc)
        # longitud = mediana de palabras por mensaje; razones = parte de
        # mensajes con razón; los hilos de la misma persona en X cuentan como
        # uno
        # `elab_dedup`: un mensaje repetido literalmente (mismo texto
        # normalizado, como en `rep_lit`) cuenta una sola vez en longitud,
        # razones y lenguaje
        ke <- if (isTRUE(P40$elab_dedup))
            !(duplicated(clave_rep) & nchar(clave_rep) >= 1) else rep(TRUE, .N)
        # solo cuentan los mensajes cuidados; con menos de `len_min` cuidados,
        # longitud y razones valen 0
        if (P40$elab_cuidados == 3) {
            kc <- ke & cu_ok
            if (sum(kc) >= P40$len_min) {
                pu <- tapply(palabras[kc], uni[kc], sum)
                ru <- tapply(razon[kc], uni[kc], any)
                pal_med <- as.numeric(stats::median(pu))
                raz <- mean(ru) }
            else { pal_med <- 0
                raz <- 0 }
        } else {
            # 4: los mensajes no cuidados cuentan `elab_mal` (0-1)
            cw <- if (P40$elab_cuidados == 4)
                ifelse(cu_ok, 1, P40$elab_mal) else as.numeric(cu_ok)
            pu <- tapply((palabras * cw)[ke], uni[ke], sum)
            ru <- tapply((razon * cw)[ke], uni[ke], max)
            pal_med <- as.numeric(stats::median(pu))
            raz <- mean(ru)
        }
        # uso del lenguaje (R/botlab_lenguaje.R, regla:lenguaje-v1): media
        # de la nota de los mensajes puntuables (3 palabras o más, en español)
        ls <- len_s[ke]
        ls <- ls[!is.na(ls)]
        len_n <- length(ls)
        len_m <- if (len_n >= P40$len_min) mean(ls) else NA_real_
        cu <- if (length(cuidado)) cuid_s else len_s >= P40$len_cuidada
        cu <- cu[ke][!is.na(len_s[ke])]
        len_c <- if (len_n >= P40$len_min) mean(cu) else NA_real_
        # valoración: positiva hacia otras personas, entera; hacia el creador
        # o el vídeo, la mitad; sin balance negativo (discrepar no resta)
        pos_w <- sum((val & okc) * ifelse(a_creador, P40$val_creador, 1))
        # lo que ve: solo el reparto entre tipos de canal (3 tipos a partes
        # iguales = máximo; casi nadie comenta en canales de instituciones o
        # partidos); el reparto entre canales ya no entra (se solapa con
        # Amplitud). `ve_canales` y `ve_top` quedan como información
        top_ca <- if (yt) max(table(contexto)) / .N else NA_real_
        ent_ca <- if (yt) .botlab_entropia(contexto, 5) else NA_real_
        ent_ti <- .botlab_entropia(tipo, P40$k_tipos)
        ent_ve <- ent_ti
        ent_te <- if (sum(!is.na(tema1)) >= 5)
            .botlab_entropia(tema1, P40$k_temas) else NA_real_
        # componentes ausentes (canal sin tipo o vídeos sin tema) se omiten y se
        # reparte su peso; sin ninguna de las dos, sin dato
        # 0,955 o menos = dice siempre lo mismo; 1 = cada mensaje, un tema
        # distinto
        dsc <- if (is.na(dsp))
            NA_real_ else min(1, max(0, (dsp - 0.955) / 0.045))
        # el mínimo de no repetirse (literal o con emojis), no autorrepetirse
        # casi igual y la dispersión de lo que dice; y con más de la mitad de
        # mensajes casi iguales entre sí, Variedad no pasa de 50
        nr <- min(c(1 - rep_lit, 1 - ar, dsc), na.rm = TRUE)
        ed <- if (length(ent_dom)) unname(ent_dom[autor[1]]) else NA_real_
        # entropía de dominios por mensaje (suavizada con el entorno)
        if (!is.na(ed)) ent_te <- ed
        # pesos de lo que ve, temas y lo que dice (`var_pesos`)
        wv <- P40$var_pesos * c(!is.na(ent_ve), !is.na(ent_te), TRUE)
        v_ve <- if (is.na(ent_ve) && is.na(ent_te)) NA_real_ else
            100 * sum(wv * c(ent_ve %|NA|% 0, ent_te %|NA|% 0, nr)) / sum(wv)
        if (!is.na(v_ve) && sum(ok_t) < P40$var_min_texto)
            v_ve <- NA_real_
        if (!is.na(v_ve) && ar > 0.5) v_ve <- min(v_ve, 50)
        if (!is.na(v_ve) && !is.null(P40$var_cap))
            v_ve <- min(v_ve, 100 * (P40$var_cap + nr))
        # concentrarse en un solo vídeo resta (YouTube): con más del 50 %
        # de los mensajes en un mismo vídeo, resta en proporción
        top_vid <- if (yt) max(table(video_id)) / .N else NA_real_
        if (!is.na(v_ve) && !is.na(top_vid))
            v_ve <- v_ve *
            (1 - P35$vid_resta *
                max(0, (top_vid - P35$vid_umbral) / (1 - P35$vid_umbral)))
        v_val <- 100 * min(1, (pos_w / .N) / 0.10)
        v_dia <- 100 *
            (0.7 * min(1, dh / P40$dial_hilos) + 0.3 *
                min(1, max(0, (mph - 1) / P40$dial_mph)))
        ph <- sum(hostil) / (.N + 10)
        # `tono_eval`: el Tono se mide sobre los mensajes evaluables (3
        # palabras o más, o con peso hostil >= 0,5: «Calla, X» también cuenta);
        # los demás (solo emojis o casi sin texto) no suben el Tono
        ev <- if (isTRUE(P40$tono_eval)) ok_t | peso >= 0.5 else rep(TRUE, .N)
        ne <- sum(ev)
        no_med <- sum(ok_t) < 10 ||
            (isTRUE(P40$tono_eval) && P40$tono_eval_min > 0 && ne / .N <
                P40$tono_eval_min)
        list(n = .N, red = red[1], repite = rep, descalifica = mean(desc),
            valora = pos / .N, valora_otros = sum(val & okc & !a_creador) / .N,
            palabras = pal_med, palabras_media = pw, riqueza = mt,
            n_pal = length(wh), ataque = mean(ataq), amenaza = mean(amen),
            n_amenaza = sum(amen), etiqueta = mean(etiq), hostil = mean(hostil),
            respuestas = mean(respuesta),
            hilos = nh, hilos_dialogo = dh, mensajes_hilo = mph,
            a_otros = mean(a_otro),
            ve = ent_ve, ve_top = top_ca, ve_canales = ent_ca,
            ve_tipos = ent_ti, temas_ent = ent_te,
            canales = data.table::uniqueN(contexto),
            sin_texto = pw < 5, sin_texto_n = sum(!ok_t),
            emojis_odio = sum(emo), tipo_top = if (yt && any(!is.na(tipo)))
            names(sort(table(tipo), decreasing = TRUE))[1] else NA_character_,
            tema_top = if (yt && any(!is.na(tema1)))
            names(sort(table(tema1), decreasing = TRUE))[1] else NA_character_,
            variedad = v_ve, autorep = ar, disp = dsp, razones = raz,
            lenguaje_m = len_m, lenguaje_n = len_n, lenguaje_cuidada = len_c,
            # sin al menos 10 mensajes con texto (no solo emojis y 3
            # palabras o más) el Tono no se puede medir: NA («sin texto
            # suficiente»)
            # tono = 100 × max(0, 1 − Σpeso / (n + 10) / 0,50); además de la
            # media de gravedad, un tope según la parte de mensajes hostiles
            # (rampa: 100 con <= tono_h0, tono_min con >= tono_h1); los pesos
            # solo cuentan los niveles claros
            tono_media = if (no_med) NA_real_ else 100 *
            max(0, 1 - sum(peso[ev]) / (ne + 10) / 0.50), tono = if (no_med)
            NA_real_ else min(100 *
                max(0, 1 - sum(peso[ev]) / (ne + 10) / 0.50),
                100 - (100 - P35$tono_min) *
                min(1, max(0, (sum(hm & ev) / (ne + 10) - P35$tono_h0) /
                    (P35$tono_h1 - P35$tono_h0))),
                if (is.null(P40$grave_tono) ||
                        sum(grave & ev) < P40$grave_min) 100 else
                    P40$grave_tono),
            n_grave_lex = sum(grave & ev),
            hostiles = sum(hm) / .N, top_video = top_vid,
            peso_medio = mean(peso), n_graves = sum(peso >= 1.2),
            n_texto = sum(ok_t),
            valoracion = v_val, dialogo = v_dia, participacion = 0.5 * v_val +
            0.5 * v_dia)
    }, by = autor]
    t_h <- Sys.time()
    h <- if (nucleos > 1L && .Platform$OS.type == "unix") {
        au <- unique(x$autor)
        nu <- x[, .N, by = autor]$N
        trozo <- ceiling(cumsum(nu) / sum(nu) * (nucleos * 4L))
        trozo <- pmax(1L, pmin(nucleos * 4L, trozo))
        sub <- split(au, trozo)
        r <- parallel::mclapply(sub, function(a) calc_h(x[autor %in% a]),
            mc.cores = nucleos, mc.preschedule = FALSE)
        mal <- which(!vapply(r, data.table::is.data.table, NA))
        if (length(mal))
            stop("SOCIAL-LAB: fallaron ", length(mal), " trozos de la huella: ",
                paste(utils::head(as.character(r[[mal[1]]]), 1)))
        data.table::rbindlist(r)
    } else calc_h(x)
    message(sprintf("SOCIAL-LAB huella: %d cuentas en %.0f s (%d procesos)",
        nrow(h), as.numeric(difftime(Sys.time(), t_h, units = "secs")),
        nucleos))
    h
}

.botlab_huella <- function(cm, desc_re, val_re, min_n = 10, ataque_re = NULL,
        amenaza_re = NULL, etiqueta_re = NULL,
        neg_re = NULL, vacias = character(0), vocab = character(0),
        canal_tipo = character(0), tema_vid = list(), tema_re = NULL,
        razones_re = NULL, min_pal_part = 3, autorep = numeric(0),
        disp = numeric(0),
        pesos = numeric(0), canal_video = character(0), lenguaje = numeric(0),
        cuidado = numeric(0), nucleos = 1L,
        cache_h = NULL, completo = TRUE, ent_dom = numeric(0),
        ctx_tipo = character(0), tema_x = NULL) {
    x <- cm[is.na(desaparecido_en) & !is.na(texto)]
    x[, n_autor := .N, by = autor]
    x <- x[n_autor >= min_n]
    if (!nrow(x)) return(data.table::data.table(autor = character(0)))
    P40 <- .BL40()
    # Modo incremental: huella guardada por cuenta con la huella
    # dactilar de todo lo que la determina (mensajes, su texto, pesos de tono,
    # uso del
    # lenguaje, canal y tema del vídeo, autorrepetición y dispersión). Solo se
    # recalculan las cuentas cuya huella dactilar cambió; las reglas
    # (parámetros,
    # léxicos y código de las funciones) van en `global`: si cambian, se
    # recalcula todo. `completo = TRUE` ignora la caché (y la renueva).
    huella_fp <- NULL
    h_cache <- NULL
    hit <- logical(0)
    if (!is.null(cache_h)) {
        vd <- .bl_h64
        na0 <- function(v) ifelse(is.na(v), "\001", as.character(v))
        tema_r <- vapply(x$video_id, function(v) { t <- tema_vid[[v]]
            if (is.null(t) || !length(t)) NA_character_ else t[1] }, "")
        rk <- paste(x$id, x$red, vd(na0(x$texto)), na0(x$padre_id),
            na0(x$video_id), x$respuesta, na0(x$autor_padre), na0(x$contexto),
            na0(unname(canal_tipo[x$video_id])),
            na0(tema_r), na0(unname(canal_video[x$video_id])),
            na0(unname(pesos[x$id])), na0(unname(lenguaje[x$id])),
            na0(if (length(cuidado))
                unname(cuidado[x$id]) else rep(NA, nrow(x))), sep = "\r")
        ak <- data.table::data.table(autor = x$autor, k = rk)[,
            list(s = paste(k, collapse = "\n")), by = autor]
        fp <- vd(paste(vd(ak$s), na0(unname(autorep[ak$autor])),
            na0(unname(disp[ak$autor])), na0(unname(ent_dom[ak$autor])),
            vd(paste(ctx_tipo, collapse = "|")),
            vd(paste(tema_x, collapse = "|")), sep = "\r"))
        huella_fp <- stats::setNames(fp, ak$autor)
        gl <- digest::digest(list(3L, P40, .BL35(),
            lapply(names(P40$tono_lex), function(k)
                .botlab_lexico(file.path("modelo/botlab",
                    paste0("lexico_", k, ".txt")))),
            .botlab_lexico("modelo/botlab/lexico_grito.txt"), desc_re, val_re,
            ataque_re, amenaza_re, etiqueta_re, neg_re, razones_re, min_n,
            min_pal_part, .BOTLAB_EMOJI_ASCO, .BOTLAB_EMOJI_ODIO,
            lapply(list(.botlab_huella, .botlab_huella_calc, .botlab_plano,
                .botlab_plano_hostil, .botlab_razon,
                .botlab_clave_repeticion, .botlab_entropia, .botlab_raiz_hilo,
                .normalizar_texto), deparse)))
        if (!completo && file.exists(cache_h)) {
            c0 <- tryCatch(readRDS(cache_h), error = function(e) NULL)
            if (!is.null(c0) && identical(c0$global, gl)) h_cache <- c0
        }
        if (!is.null(h_cache)) {
            k <- match(names(huella_fp), names(h_cache$fp))
            hit <- !is.na(k) & !is.na(h_cache$fp[k]) & h_cache$fp[k] ==
                huella_fp
        }
        message(sprintf(paste0(
            "SOCIAL-LAB huella: %d cuentas, %d de la caché, ",
            "%d a calcular"), length(huella_fp), sum(hit), length(huella_fp) -
            sum(hit)))
    }
    x_new <- if (length(hit)) x[!autor %in% names(huella_fp)[hit]] else x
    h_new <- if (nrow(x_new))
        .botlab_huella_calc(x_new, desc_re, val_re, ataque_re, amenaza_re,
            etiqueta_re, neg_re, vacias, vocab, canal_tipo, tema_vid,
            razones_re, min_pal_part, autorep, disp, pesos, canal_video,
            lenguaje,
            cuidado, nucleos, ent_dom, ctx_tipo, tema_x) else NULL
    h <- if (sum(hit))
        data.table::rbindlist(list(h_cache$h[match(names(huella_fp)[hit],
            h_cache$h$autor)], h_new), use.names = TRUE, fill = TRUE) else h_new
    if (!is.null(huella_fp)) {
        # el orden de las cuentas, el de aparición, como en el modo completo
        h <- h[match(names(huella_fp), h$autor)]
        dir.create(dirname(cache_h), showWarnings = FALSE, recursive = TRUE)
        saveRDS(list(global = gl, fp = huella_fp, h = h),
            paste0(cache_h, ".tmp"), compress = FALSE)
        file.rename(paste0(cache_h, ".tmp"), cache_h)
    }
    # riqueza léxica escalada: MATTR-100 fijo (`riqueza_p`: 0 y 1); con
    # `riqueza_p = NULL`, percentiles 5 y 95 de la población
    rq <- h$riqueza[h$n_texto >= 10 & !is.na(h$riqueza)]
    q <- if (is.null(P40$riqueza_p))
        stats::quantile(rq, c(0.05, 0.95), names = FALSE) else P40$riqueza_p
    message(sprintf(
        "SOCIAL-LAB riqueza léxica: %s = %.3f, %s = %.3f (%d cuentas)",
        if (is.null(P40$riqueza_p)) "p5" else "0", q[1],
        if (is.null(P40$riqueza_p)) "p95" else "1", q[2], length(rq)))
    h[, riqueza_esc := ifelse(is.na(riqueza), NA_real_,
        pmin(1, pmax(0, (riqueza - q[1]) / (q[2] - q[1]))))]
    # umbrales de «máximo»: fijos y los mismos en todas las redes (20 palabras
    # de mediana, 1 de cada 3 mensajes con razón); con `umbral_por_red`, en cada
    # otra red el mismo punto (percentil) de su distribución entre
    # las cuentas con 10 mensajes con texto o más
    h[, `:=`(umbral_pal = P40$elab_pal, umbral_raz = P40$elab_razones)]
    el <- h$n_texto >= 10
    yt_ok <- el & h$red == "youtube"
    if (isTRUE(P40$umbral_por_red) && any(yt_ok)) {
        p_pal <- mean(h$palabras[yt_ok] < P40$elab_pal)
        p_raz <- mean(h$razones[yt_ok] < P40$elab_razones)
        for (rd in setdiff(unique(h$red), "youtube")) {
            s <- el & h$red == rd
            if (sum(s) >= P40$min_cuentas_pct_red) {
                h[h$red == rd,
                    `:=`(umbral_pal = max(1,
                        stats::quantile(h$palabras[s], p_pal, names = FALSE)),
                        umbral_raz = max(0.05,
                            stats::quantile(h$razones[s], p_raz,
                                names = FALSE)))]
            }
        }
    }
    # Elaboración: longitud, riqueza (sin dato con menos de 100 palabras),
    # razones y uso del lenguaje (sin dato con menos de `len_min` mensajes
    # puntuables), con los pesos de `elab_pesos`; lo que falta reparte su peso
    # entre el resto
    L <- pmin(1, h$palabras / h$umbral_pal)
    Z <- pmin(1, h$razones / h$umbral_raz)
    R <- h$riqueza_esc * pmin(1, h$palabras / (0.8 * h$umbral_pal))
    N <- if (identical(P40$len_modo, "cuidada"))
        pmin(1, h$lenguaje_cuidada / P40$len_max)
    else pmin(1, pmax(0, (h$lenguaje_m - P40$len_0) / (P40$len_1 - P40$len_0)))
    W <- P40$elab_pesos
    wr <- ifelse(is.na(R), 0, W[["riqueza"]])
    wn <- ifelse(is.na(N), 0, W[["lenguaje"]])
    h[, elaboracion := 100 *
        (W[["longitud"]] * L + wr * ifelse(is.na(R), 0, R) + W[["razones"]] *
            Z + wn * ifelse(is.na(N), 0, N)) /
        (W[["longitud"]] + wr + W[["razones"]] + wn)]
    # `elab_techo`: techo de Elaboración para las cuentas con poca
    # proporción de mensajes cuidados (escribir muy mal limita lo que dan la
    # longitud y las razones)
    if (!is.null(P40$elab_techo))
        h[, elaboracion := ifelse(!is.na(lenguaje_cuidada) & lenguaje_cuidada <
            P40$elab_techo[["n"]], pmin(elaboracion, P40$elab_techo[["max"]]),
            elaboracion)]
    attr(h, "riqueza_p") <- q
    h
}

# tabla id, dominio; con modo = "combinado" la política se parte en sus
# subtemas (los 7 bloques CAP; «Otro político» queda como «politica»)
.botlab_dom_tabla <- function(f, modo = "dominio") {
    d <- data.table::fread(f, select = c("id", "dominio", "subtema"),
        colClasses = "character", encoding = "UTF-8")
    if (identical(modo, "combinado"))
        d[dominio == "politica" & nzchar(subtema) & subtema != "Otro político",
            dominio := paste0("pol: ", subtema)]
    d[, list(id, dominio)]
}
# Variedad por dominios: entropía (k = 3) del reparto de dominios de los
# mensajes de cada cuenta, suavizada con el reparto de dominios de los canales
# donde
# comenta ("entorno": (P + k0·Q)/(n + k0)); solo con `min_nd` mensajes con
# dominio o más. `dom`: tabla id, dominio (clasificación de qwen; «sin_tema» =
# sin dominio).
.botlab_ent_dom <- function(x, dom, canal_video, k0 = 5, min_nd = 5, k = 3) {
    d <- data.table::data.table(autor = x$autor,
        canal = unname(canal_video[x$video_id]),
        dom = dom$dominio[match(x$id, dom$id)])
    d[dom %in% c("sin_tema", ""), dom := NA_character_]
    doms <- sort(unique(stats::na.omit(d$dom)))
    dd <- d[!is.na(dom) & !is.na(canal)]
    cm <- data.table::dcast(dd[, .N, by = list(canal, dom)], canal ~ dom,
        value.var = "N", fill = 0)
    CM <- as.matrix(cm[, -1])
    rownames(CM) <- cm$canal
    CM <- CM[, doms, drop = FALSE]
    CM <- CM / rowSums(CM)
    ac <- d[!is.na(canal) & canal %in% rownames(CM), list(N = .N),
        by = list(autor, canal)]
    num <- rowsum(CM[ac$canal, , drop = FALSE] * ac$N, ac$autor)
    Q <- num / as.vector(rowsum(ac$N, ac$autor))
    au <- rownames(Q)
    cnt <- d[!is.na(dom) & autor %in% au, list(N = .N), by = list(autor, dom)]
    P <- matrix(0, length(au), length(doms), dimnames = list(au, doms))
    P[cbind(match(cnt$autor, au), match(cnt$dom, doms))] <- cnt$N
    nd <- rowSums(P)
    Ps <- (P + k0 * Q[, doms, drop = FALSE]) / (nd + k0)
    # k = 3 grupos a partes iguales = máximo
    ent <- apply(Ps, 1, function(p) { p <- p[p > 0]
        min(1, -sum(p * log(p)) / log(k)) })
    stats::setNames(ifelse(nd >= min_nd, ent, NA_real_), au)
}

# Texto para el léxico hostil (Tono): quita lo citado entre comillas, lo que
# le llaman o le tachan y lo negado
.botlab_plano_hostil <- function(texto) {
    # insultos ofuscados con cifras o símbolos dentro de la palabra
    # («put4», «m1erda», «p*ta», «put@»); la cifra suelta de un texto normal no
    # se toca
    texto <- gsub("(?<=\\p{L})4(?![0-9])|(?<=\\p{L})@(?!\\w)", "a", texto,
        perl = TRUE)
    texto <- gsub("(?<=\\p{L})3(?=\\p{L})", "e",
        gsub("(?<=\\p{L})1(?=\\p{L})", "i",
            gsub("(?<=\\p{L})0(?![0-9])", "o", texto, perl = TRUE),
            perl = TRUE),
        perl = TRUE)
    texto <- gsub("(?<![\\p{L}*])([pP])\\*([tT][aAoO])(?![\\p{L}])", "\\1u\\2",
        gsub("(?<![\\p{L}*])([mM])\\*([eE][rR][dD][aA])(?![\\p{L}])", "\\1i\\2",
            texto, perl = TRUE), perl = TRUE)
    t <- gsub("(«[^»]*»|“[^”]*”|\"[^\"]*\")", " ", texto, perl = TRUE)
    p <- .botlab_plano(t)
    p <-
        gsub(paste0("\\b(me|te|le|nos|les|lo|la) ",
            "(llam[a-z]*|tach[a-z]*|acus[a-z]*)( de| a)?( [a-z]+)?"), " ", p,
            perl = TRUE)
    gsub(paste0("\\bno (soy|eres|es|son|sois|somos)( un| una| unos| unas| ",
        "muy| tan)? [a-z]+"), " ", p, perl = TRUE)
}

# Comentarios casi iguales en un mismo vídeo (texto normalizado de 20 letras o
# más, escrito por 3 cuentas o más en el
# mismo vídeo): parte de los mensajes de cada cuenta que caen en esa situación.
# Sustituye a la coactividad y a las ráfagas.
.botlab_casi_iguales <- function(cm, min_cuentas = 3L, min_letras = 20L,
        ruta = if (file.exists("data/botlab/casi_iguales_v32.tsv"))
        "data/botlab/casi_iguales_v32.tsv" else "data/botlab/casi_iguales.tsv")
            {
    # casi iguales entre cuentas distintas, en cualquier vídeo y en
    # ventana de 14 días (MinHash, Jaccard >= 0,6):
    # lo calcula procesos/30_analizar/botlab_casi_iguales.py; si falta el
    # fichero se usa la versión antigua (idénticos en un mismo vídeo)
    if (file.exists(ruta)) {
        # equivalentes por significado (multilingual-e5, coseno >= 0,94,
        # sin cortesía) entre cuentas distintas en 14 días;
        # `con_texto` = mensajes con texto (no solo emojis y 3 palabras o más),
        # base del mínimo y del denominador de Independencia
        z <- data.table::fread(ruta, encoding = "UTF-8")
        if ("con_texto" %in% names(z)) return(z[, list(autor, con_texto, casi)])
        return(z[casi > 0, list(autor, casi)])
    }
    x <- cm[is.na(desaparecido_en) & !is.na(video_id) & nchar(norm) >=
        min_letras, list(autor, video_id, norm)]
    x[, k := data.table::uniqueN(autor), by = list(video_id, norm)]
    x[k >= min_cuentas, list(casi = .N), by = autor]
}

# Independencia (antes Coordinación): 100 = escribe por su cuenta. Tres
# componentes, cada una limitada a 1 con su umbral
# de «máximo»: argumentario (10 % de mensajes con frase de 6 palabras que 5
# cuentas o más escriben en 72 h), frases
# compartidas (5 % de frases propias idénticas en 5 cuentas o más) y comentarios
# casi iguales en un mismo vídeo (10 %).
# Pesos 0,40 / 0,30 / 0,30 y raíz cuadrada: cualquier rastro saca de la A.
# Mínimo 20 mensajes. Si falta una componente
# (menos de 20 frases propias) se reparte su peso entre las demás.
.botlab_independencia <- function(autores, n_msj, ag, co, casi) {
    cl <- function(v) pmin(1, pmax(0, v))
    # n_a = mensajes con texto de `casi$con_texto` (NA → 0); sin 10
    # mensajes con texto, Independencia es NA («sin texto suficiente»)
    n_a <- if ("con_texto" %in% names(casi))
        casi$con_texto[match(autores, casi$autor)] else n_msj[autores]
    n_a[is.na(n_a)] <- 0
    ia <- match(autores, ag$autor)
    # penalización PROPORCIONAL. Cada componente crece en línea con su % y
    # llega al máximo con el 20 %; vale 0 solo sin coincidencias (desde 1; con
    # mínimo 2 el 78 % volvía a 100); sin raíz cuadrada.
    rampa <- function(k, n, tope = 0.20)
        ifelse(is.na(k) | k <= 0, 0, cl(k / pmax(n, 1) / tope))
    k_a <- ifelse(is.na(ia), 0, ag$con_arg[ia])
    a <- ifelse(n_a >= 10, rampa(k_a, ifelse(is.na(ia), 1, ag$mensajes[ia])),
        NA_real_)
    ci <- match(autores, co$autor)
    c_ <- ifelse(!is.na(ci) & co$frases[ci] >= 10,
        rampa(co$compartidas[ci], co$frases[ci]), NA_real_)
    cj <- match(autores, casi$autor)
    n_ <- ifelse(n_a >= 10, rampa(ifelse(is.na(cj), 0, casi$casi[cj]), n_a),
        NA_real_)
    W <- c(a = 0.40, c = 0.30, n = 0.30)
    M <- cbind(a = a, c = c_, n = n_)
    peso <- rowSums((!is.na(M)) * rep(W, each = nrow(M)))
    pen <- rowSums(M * rep(W, each = nrow(M)), na.rm = TRUE) /
        ifelse(peso >= 0.5, peso, NA_real_)
    data.table::data.table(autor = autores, independencia = 100 * (1 - pen),
        ind_arg = a, ind_comp = c_, ind_casi = n_)
}

# Grado A-E por cortes absolutos (20/40/60/80, estándar absoluto; el reparto
# de letras se revisa con datos)
# La A exige `a_ejes_min` ejes con dato (4); con 3 ejes la letra más alta es B
# (`a_ejes_min = 3` = sin esa exigencia).
.botlab_grado <- function(v, ejes_n = NULL, a_min = 4) {
    g <- as.character(cut(v, c(-Inf, 20, 40, 60, 80, Inf),
        labels = c("E", "D", "C", "B", "A"), right = FALSE))
    if (!is.null(ejes_n))
        g[g %in% "A" & !is.na(ejes_n) & ejes_n < a_min] <- "B"
    g
}

# Nota global (media simple de los cinco ejes con dato, con al menos 3),
# grado y percentil por red (empates en el rango medio;
# X solo con 100 cuentas puntuadas o más). Escribe en `hu` las columnas puntos,
# nota, ejes_n, pct_<eje> y pct_global.
# con 40 mensajes con texto el eje se mueve el 11 % de su distancia a la
# media; con 15, el 25 %
K_SUAVIZADO <- 5
.botlab_sociescore <- function(hu,
        ejes = c("variedad", "tono", "elaboracion", "participacion",
            "amplitud")) {
    P40 <- .BL40()
    # suavizado por pocos mensajes: cada eje (menos Tono, que ya usa n + 10) se
    # encoge hacia la media de la población (cuentas con 10 mensajes con
    # texto o más): eje_s = (n·eje + k·media)/(n + k), n = mensajes con texto, k
    # = K_SUAVIZADO
    for (e in c("variedad", "elaboracion", "participacion")) {
        # la media de Variedad sigue siendo la de YouTube (X ya tiene
        # Variedad)
        mp <- mean(hu[[e]][hu$n_texto >= 10 &
            (e != "variedad" | hu$red %in% "youtube")], na.rm = TRUE)
        hu[[paste0(e, "_bruto")]] <- hu[[e]]
        hu[[e]] <- ifelse(is.na(hu[[e]]), NA_real_,
            (hu$n_texto * hu[[e]] + K_SUAVIZADO * mp) /
            (hu$n_texto + K_SUAVIZADO))
    }
    # Amplitud: bruta = 100 × mín(1, Q_r / `amp_umbral`) de
    # procesos/30_analizar/botlab_amplitud.R; con 3 comentarios de YouTube
    # (primer nivel o respuestas) o más y el mismo suavizado, con n =
    # comentarios usados y la media de las cuentas con 5 o más
    if (!"amp_k" %in% names(hu))
        hu[, `:=`(amp_k = NA_real_, amp_bruta = NA_real_, amp_lo = NA_real_,
            amp_hi = NA_real_)]
    k <- hu$amp_k
    ok <- !is.na(k) & k >= P40$amp_min & !is.na(hu$amp_bruta)
    # media de YouTube (X ya puede tener Amplitud)
    mu <- mean(hu$amp_bruta[!is.na(k) & k >= 5 & !is.na(hu$amp_bruta) &
        hu$red %in% "youtube"])
    sua <- function(a) (k * a + P40$amp_k * mu) / (k + P40$amp_k)
    hu[, amplitud_bruto := ifelse(ok, amp_bruta, NA_real_)]
    hu[, amplitud := ifelse(ok, sua(amp_bruta), NA_real_)]
    hu[, amp_margen := ifelse(ok & !is.na(amp_lo) & !is.na(amp_hi),
        (sua(amp_hi) - sua(amp_lo)) / 2, NA_real_)]
    m <- as.matrix(hu[, ejes, with = FALSE])
    hu[, ejes_n := rowSums(!is.na(m))]
    hu[, puntos := ifelse(ejes_n >= 3, rowMeans(m, na.rm = TRUE), NA_real_)]
    if (!is.null(P40$grave_nota) && "n_grave_lex" %in% names(hu))
        hu[n_grave_lex >= P40$grave_min & puntos > P40$grave_nota,
            puntos := P40$grave_nota]
    # un perfil con `rep_n` mensajes con texto o más y `autorep` >= `rep_min`
    # (casi todo son el mismo mensaje) no pasa de `rep_tope` (E). No afecta a
    # los canales públicos.
    hu[, rep_tope := NA_integer_]
    if (!is.null(P40$rep_tope) &&
            all(c("autorep", "publica") %in% names(hu))) {
        rt <- !is.na(hu$autorep) & hu$autorep >= P40$rep_min &
            hu$n_texto >= P40$rep_n & !(hu$publica %in% TRUE)
        hu[rt, rep_tope := 1L]
        hu[rt & !is.na(puntos) & puntos > P40$rep_tope,
            puntos := P40$rep_tope]
    }
    hu[, nota := .botlab_grado(puntos, ejes_n, P40$a_ejes_min)]
    pc <- function(v, red) {
        out <- rep(NA_real_, length(v))
        for (r in unique(red)) {
            i <- which(red == r & !is.na(v))
            if (length(i) < (if (r == "x") 100 else 10)) next
            ref <- sort(v[i])
            out[i] <- 100 *
                (findInterval(v[i] - 1e-9, ref) + 0.5 *
                    (findInterval(v[i] + 1e-9, ref) -
                        findInterval(v[i] - 1e-9, ref))) / length(ref)
        }
        out
    }
    for (e in c(ejes, "puntos"))
        hu[, (paste0("pct_", sub("^puntos$", "global", e))) := pc(get(e), red)]
    hu
}

# Miniatura de cada perfil, leída de los JSON brutos ya archivados (sin llamar
# a la API): canales de YouTube (88 px) y usuarios de X (73 px, tanto de
# users/by como de los `includes` de una búsqueda). Si se consultó varias
# veces, la última.
# Hallazgos de datos personales en paralelo: trozos de textos,
# mismo resultado y mismo orden que `.bl_dp_hallazgos` (por regla y, dentro de
# ella, por texto)
# Huella dactilar de 64 bits de cada texto (dos `digest::digest2int` con
# semillas distintas; vectorizado en C, mucho más rápido que `getVDigest`); no
# admite NA
.bl_h64 <- function(x) { x <- as.character(x)
    paste0(digest::digest2int(x, 0L), ":", digest::digest2int(x, 1L)) }

# `.bl_ocultar_menciones` en paralelo (función elemento a elemento)
.bl_ocultar_par <- function(x, publicos, nucleos = 1L, trozo = 20000L) {
    if (nucleos <= 1L || .Platform$OS.type != "unix" || length(x) <= trozo)
        return(.bl_ocultar_menciones(x, publicos))
    r <- parallel::mclapply(split(x, ceiling(seq_along(x) / trozo)),
        .bl_ocultar_menciones, publicos = publicos, mc.cores = nucleos,
        mc.preschedule = FALSE)
    if (any(!vapply(r, is.character, NA)))
        stop("SOCIAL-LAB: fallaron trozos del enmascarado de menciones")
    unlist(r, use.names = FALSE)
}

.bl_dp_hallazgos_par <- function(x, R, nucleos = 1L, trozo = 20000L) {
    if (nucleos <= 1L || .Platform$OS.type != "unix" || length(x) <= trozo)
        return(.bl_dp_hallazgos(x, R))
    g <- split(seq_along(x), ceiling(seq_along(x) / trozo))
    r <- parallel::mclapply(g, function(ix) { h <- .bl_dp_hallazgos(x[ix], R)
        h$i <- ix[h$i]
        h }, mc.cores = nucleos, mc.preschedule = FALSE)
    if (any(!vapply(r, is.data.frame, NA)))
        stop("SOCIAL-LAB: fallaron trozos de datos personales")
    h <- do.call(rbind, r)
    h <- h[order(match(h$regla, R$reglas$id), h$i, method = "radix"), ]
    rownames(h) <- NULL
    h
}

# Término buscado en una consulta de X, sin los operadores («urda lang:es
# -is:retweet» → «urda»)
.botlab_termino_x <- function(parametros) {
    q <- vapply(parametros, function(p) if (is.na(p)) NA_character_ else
        tryCatch(jsonlite::fromJSON(p)$query %||% NA_character_,
            error = function(e) NA_character_), "")
    trimws(gsub("\\s*-?\\b(lang|is|has|from|to|conversation_id):\\S+", "", q,
        perl = TRUE))
}

#' Exportar el buscador de perfiles del SOCIAL-LAB
#'
#' Escribe en `dir`:
#' - `referencia.json`: distribución de cada señal entre las personas de
#'   Cresci-2017 (cuantiles del 0 al 100, media y desviación en la escala de
#'   la señal), medianas de cada grupo de bots, el modelo de perfil con sus
#'   coeficientes (para el formulario) y el reparto de algunas señales entre
#'   los comentaristas de YouTube de la base (sin etiquetar, solo contexto).
#' - `indice.json`: una fila por perfil (usuario, nombre, comentarios, red,
#'   marca de datos personales y, en cuentas públicas, bloque de su ficha e id)
#'   y los vídeos comentados (el bloque de cada perfil sale de un hash estable
#'   de su seudónimo, no de su posición).
#' - `bloques/NNNN.json`: `n_bloques` bloques fijos; cada uno guarda las fichas
#'   de los perfiles cuyo hash cae en él, ordenadas por id: parámetros públicos
#'   del perfil, volumen e interacción, a qué vídeos reacciona, con quién
#'   conversa, sus últimos comentarios en texto literal con enlace y las señales
#'   estables.
#' - `puntos.json`: lo que depende de la población (ejes suavizados, nota,
#'   percentiles, Amplitud y márgenes), en columnas; la página lo une a la
#'   ficha.
#'
#' Los mensajes son los comentarios de YouTube (`yt_comentario`) y las
#' publicaciones de X (`publicacion`, red `x`). En X se ven además los
#' seguidos, las publicaciones totales y la foto de serie, así que tienen las
#' seis señales del modelo de perfil.
#'
#' Solo lee la base y los JSON ya archivados: no llama a ninguna API. Los
#' comentarios desaparecidos se cuentan pero su texto no se publica.
#'
#' @param con Conexión a la base.
#' @param s Señales de Cresci-2017 ([botlab_cresci()]).
#' @param n_bloques Número de bloques de fichas (fijo: 8.192, unos 23 perfiles y
#' 40 kB por bloque con 186.000 cuentas; medido con un día ligero, 1 % de fichas
#' distintas, solo cambian el 18 % de los bloques, frente al 55 % con 2.048 y al
#' 100 % con 1.244 por orden; si el número cambia, todos los perfiles cambian de
#' bloque).
#' @param max_comentarios Comentarios literales por ficha (los más recientes).
#' @param nucleos Procesos en paralelo (miniaturas, datos personales, frases,
#' huella y fichas; 1 = en serie).
#' @param modo `"auto"` (por defecto): incremental, con una pasada completa cada
#' 7 días o si cambian las reglas o el código; `"completo"`: todo desde cero
#' (respaldo). La huella y las fichas de cada cuenta se guardan en `cache`
#' (`huella.rds`, `fichas.rds`, `meta.rds`); `cache = NULL` desactiva las
#' cachés. Lo poblacional (suavizado, percentiles, letras y Amplitud) se rehace
#' siempre entero.
#' @return Invisible: número de perfiles exportados.
#' @export
botlab_exportar_perfiles <- function(con,
        s = readRDS("data/botlab/cresci2017_senales.rds"),
        dir = "web/datos/botlab", n_bloques = 8192L, max_comentarios = 30,
        prueba = 0.3, semilla = 2017,
        lex_desc = "modelo/botlab/lexico_descalifica.txt",
        lex_val = "modelo/botlab/lexico_valora.txt",
        nivel = c("publico", "completo"), solo_huella = FALSE,
        nucleos = getOption("botlab.nucleos", 16L),
        modo = c("auto", "completo"), cache = "data/botlab/cache/perfiles") {
    # nivel: "publico" = particulares con seudónimo (web pública);
    # "completo" = con nombre, foto, descripción y
    # enlaces (versión privada, p. ej. tras Cloudflare Access; NO probado). En
    # los dos siguen aplicándose: datos de contacto
    # retirados, datos personales de terceros truncados, retiradas y exclusión
    # de menores y categorías especiales.
    nivel <- match.arg(nivel)
    # al salir, sin excluidos ni nombres de víctimas en los textos
    # (R/publicar_filtros.R): solo mira los bloques recién escritos
    t_excl <- Sys.time() - 1
    on.exit(.excluir_en_salida(con, file.path(dir, "bloques"), t_excl),
        add = TRUE)
    # Modo: "auto" = incremental (huella y fichas solo de las
    # cuentas con cambios) y una pasada completa cada 7 días o si cambian las
    # reglas o el
    # código; "completo" = todo desde cero (respaldo). `cache = NULL` desactiva
    # las cachés. Lo poblacional (suavizado, percentiles, letras, Amplitud) se
    # rehace entero.
    .tt <- Sys.time()
    .t <- function(e) {
        message(sprintf("SOCIAL-LAB tiempo %-40s %6.1f s", e,
            as.numeric(Sys.time() - .tt, units = "secs")))
        .tt <<- Sys.time() }
    modo <- match.arg(modo)
    completo <- TRUE
    if (!is.null(cache) && modo == "auto" &&
            file.exists(file.path(cache, "meta.rds"))) {
        meta <- tryCatch(readRDS(file.path(cache, "meta.rds")),
            error = function(e) NULL)
        completo <- is.null(meta) || is.null(meta$completo_en) ||
            as.numeric(Sys.Date() - as.Date(meta$completo_en)) >= 7
    }
    message(sprintf("SOCIAL-LAB perfiles: modo %s", if (completo)
        "completo" else "incremental"))
    if (!requireNamespace("data.table", quietly = TRUE))
        stop("Falta el paquete data.table.")
    # miles de subconjuntos diminutos: un solo hilo es mucho más rápido
    hilos <- data.table::getDTthreads()
    data.table::setDTthreads(1L)
    on.exit(data.table::setDTthreads(hilos))
    dir.create(file.path(dir, "bloques"), showWarnings = FALSE,
        recursive = TRUE)

    # --- Perfiles con su última foto de contadores
    p <- DBI::dbGetQuery(con, "
        SELECT p.red, p.id_red, p.nombre, p.usuario, p.alta, p.descripcion,
            p.foto_defecto, p.pais, p.descubierto_en, f.capturado_en, f.estado,
            f.seguidores, f.siguiendo, f.publicaciones, f.vistas, (SELECT
            COUNT(*) FROM perfil_foto g WHERE g.red = p.red AND g.id_red =
            p.id_red) consultas
        FROM perfil_red p
        LEFT JOIN perfil_foto f ON f.red = p.red AND f.id_red = p.id_red AND
            f.capturado_en = (SELECT MAX(capturado_en) FROM perfil_foto g WHERE
            g.red = p.red AND g.id_red = p.id_red)")
    # Cuentas retiradas a petición (retiradas.csv en la carpeta privada,
    # .dir_privado()): fuera de ficha, índice y listados
    ret <- .bl_retiradas()
    p <- p[!.bl_es_retirada(p$red, p$id_red, p$usuario, ret), , drop = FALSE]
    # Seudónimos y perfiles excluidos (menores y categorías especiales:
    # modelo/botlab/exclusion_perfiles.csv)
    sdt <- .bl_seudonimos()
    if (nivel == "completo") sdt$publica <- TRUE
    k <- match(paste(p$red, p$id_red), paste(sdt$red, sdt$id_red))
    if (anyNA(k))
        stop(sum(is.na(k)),
            paste0(" cuentas sin seudónimo: regenera ",
                "data/botlab/seudonimos.tsv ",
                "con procesos/40_publicar/botlab_seudonimos.R"))
    p$seud <- sdt$seudonimo[k]
    p$publica <- sdt$publica[k]
    ids_excl <- p$id_red[sdt$excluida[k]]
    p <- p[!sdt$excluida[k], , drop = FALSE]
    publicos <- unique(tolower(sub("^@", "",
        sdt$usuario[sdt$publica & nzchar(sdt$usuario)])))
    ret_id <- function(id)
        vapply(id, function(z) any(ret$cuenta_id == tolower(z)) || z %in%
            ids_excl, NA)
    .t("perfiles y seudónimos")

    # --- Mensajes de todas las redes en una tabla: comentarios de YouTube y
    # publicaciones de X. `autor` es el id del perfil en su red; `padre_id`,
    # el mensaje al que responde (si está en la base).
    .t("miniaturas")
    cm <- data.table::as.data.table(DBI::dbGetQuery(con,
        "
        SELECT 'youtube' red, id, video_id, padre_id, autor_yt autor,
            autor_nombre, texto, publicado_en, me_gusta, respuestas_n,
            desaparecido_en
        FROM yt_comentario
        WHERE autor_yt IS NOT NULL"))
    # fuera de ámbito: vídeos de la búsqueda ajenos a la actualidad española
    # (modelo/botlab/videos_fuera.csv)
    cm <- cm[!video_id %in% .botlab_fuera()]
    cm[, `:=`(url = sprintf("https://www.youtube.com/watch?v=%s&lc=%s",
        video_id, id), tipo = NA_character_,
        objetivo = NA_character_, termino = NA_character_)]
    xp <- data.table::as.data.table(DBI::dbGetQuery(con,
        "
        SELECT 'x' red, p.uri_red id, p.responde_a, p.cita_a, r.id_red autor,
            p.autor_nombre, p.texto, p.publicado_en, p.metricas, p.url, p.tipo,
            c.parametros
        FROM publicacion p
        JOIN perfil_red r ON r.red = 'x' AND r.usuario = p.autor_red
        LEFT JOIN consulta_api c ON c.ruta_json = p.ruta_json
        WHERE p.red = 'x'"))
    if (nrow(xp)) {
        met <- lapply(xp$metricas, function(m)
            tryCatch(jsonlite::fromJSON(m), error = function(e) list()))
        xp[, `:=`(video_id = NA_character_,
            padre_id = ifelse(is.na(responde_a), NA_character_,
                paste0("x:", responde_a)),
            me_gusta = vapply(met, function(m) as.integer(m$like_count %||% NA),
                0L),
            respuestas_n = vapply(met, function(m)
                as.integer(m$reply_count %||% NA), 0L),
            desaparecido_en = NA_character_,
            objetivo = data.table::fifelse(!is.na(responde_a), responde_a,
                cita_a),
            termino = .botlab_termino_x(parametros))]
        cm <- data.table::rbindlist(list(cm, xp[, names(cm), with = FALSE]))
    }
    .t("lectura de mensajes (YouTube y X)")
    cm[, t := as.POSIXct(publicado_en, format = "%Y-%m-%dT%H:%M:%OSZ",
        tz = "UTC")]
    cm[, respuesta := !is.na(padre_id)]
    # memoria: fuera lo que ya no hace falta antes de repartir el
    # trabajo entre procesos hijos (con unos 16 GB de montón, el recolector de
    # basura de
    # cada hijo copiaba páginas y era un tercio del tiempo de las fichas)
    suppressWarnings(rm(list = intersect(c("xp", "met"), ls())))
    # Datos personales de terceros (regla:botlab-datos-personales-v1): el
    # mensaje original queda en la base y en las pruebas
    # (procesos/90_mantener/botlab_pruebas.R); lo publicado lleva `texto_pub`
    dp <- .bl_dp_reglas()
    dph <- .bl_dp_cache(cm$texto, dp, nucleos, if (!is.null(cache))
        file.path(cache,
            "dp.rds") else if (!is.null(getOption("botlab.cache_aux")))
        file.path(getOption("botlab.cache_aux"), "dp.rds"), usar = !completo ||
        is.null(cache))
    .t("datos personales: hallazgos")
    tp0 <- .sin_datos_personales(cm$texto, dp, dph)
    .t("datos personales: retirada")
    cm[, texto_pub := .bl_ocultar_par(tp0, publicos, nucleos)]
    cm[, dp_tipos := NA_character_]
    if (nrow(dph)) {
        tp <- tapply(dph$tipo, dph$i, function(z)
            paste(sort(unique(z)), collapse = ","))
        data.table::set(cm, as.integer(names(tp)), "dp_tipos", as.character(tp))
    }
    message(sprintf("SOCIAL-LAB datos personales: %d mensajes, %d perfiles",
        sum(!is.na(cm$dp_tipos)),
        data.table::uniqueN(cm$autor[!is.na(cm$dp_tipos)])))
    .t("datos personales")
    vi <- DBI::dbGetQuery(con,
        "SELECT id, titulo, canal_nombre, canal_yt, publicado_en FROM yt_video")

    # Frases compartidas: frases propias (≥ 30 letras) que escriben 5 cuentas o
    # más de la misma red
    # Caché auxiliar de pruebas (`options(botlab.cache_aux =
    # <carpeta>)`, la usa procesos/30_analizar/botlab_probar_eje.R): normalizado
    # y argumentario solo
    # dependen de los mensajes y del código que los calcula; clave = md5 de
    # ambos. Sin la opción no se usa (la exportación normal no cambia).
    aux <- getOption("botlab.cache_aux")
    aux_get <- function(nombre, clave, calc) {
        if (is.null(aux)) return(calc())
        f <- file.path(aux, paste0(nombre, ".rds"))
        k <- digest::digest(clave)
        c0 <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL)
        if (!is.null(c0) && identical(c0$k, k)) {
            message("SOCIAL-LAB caché auxiliar: ", nombre, " reutilizado")
            return(c0$v) }
        v <- calc()
        dir.create(aux, showWarnings = FALSE, recursive = TRUE)
        saveRDS(list(k = k, v = v), paste0(f, ".tmp"), compress = FALSE)
        file.rename(paste0(f, ".tmp"), f)
        v
    }
    k_msg <- if (!is.null(aux))
        list(cm$id, cm$autor, cm$texto, cm$t, cm$padre_id, cm$red) else NULL
    cm[, norm := aux_get("norm", list(k_msg, deparse(.normalizar_texto)),
        function() if (nucleos > 1L && .Platform$OS.type == "unix")
        unlist(parallel::mclapply(split(texto,
            ceiling(seq_along(texto) / 20000L)), .normalizar_texto,
            mc.cores = nucleos), use.names = FALSE)
        else .normalizar_texto(texto))]
    fr <- unique(cm[nchar(norm) >= 30, list(red, autor, norm)])
    fr[, cuentas := data.table::uniqueN(autor), by = list(red, norm)]
    co <- fr[, list(frases = .N, compartidas = sum(cuentas >= 5)), by = autor]

    # --- Coordinación (Pacheco et al., 2021): lo que un bot suelto disimula
    # pero
    # un grupo no. Ráfaga: la misma frase propia (≥ 30 letras) escrita por 5
    # cuentas o más de la misma red en 10 minutos. Coactividad: dos cuentas que
    # comentan (no responden) en el mismo vídeo y la misma media hora, en 3
    # momentos distintos y al menos 2 vídeos; los momentos con más de 50
    # cuentas (multitud de un viral) no cuentan.
    .t("normalizar y frases")
    casi <- .botlab_casi_iguales(cm)

    # Conversaciones: autor del mensaje al que responde cada respuesta
    cm[, autor_padre := cm$autor[match(padre_id, cm$id)]]
    # Nombre que se muestra: el que da YouTube en los comentarios; en X,
    # @usuario
    nombre_de <- cm[red == "youtube"][order(-t), list(nom = autor_nombre[1]),
        by = autor]
    nom <- setNames(nombre_de$nom, nombre_de$autor)
    px <- p$red == "x" & !is.na(p$usuario)
    nom[p$id_red[px]] <- paste0("@", p$usuario[px])
    # nombre que se publica: el real solo si la cuenta es de relevancia pública;
    # si no, el seudónimo
    seud_de <- setNames(sdt$seudonimo, sdt$id_red)
    pub_de <- setNames(sdt$publica, sdt$id_red)
    nom_pub <- ifelse(pub_de[names(nom)] %in% TRUE, nom, seud_de[names(nom)])
    names(nom_pub) <- names(nom)

    # Señales de comportamiento por cuenta

    # Huella social (≥ 10 mensajes): sitio de cada mensaje, léxicos y ejes
    canal_de <- setNames(vi$canal_nombre, vi$id)
    cm[, contexto := data.table::fifelse(red == "youtube",
        unname(canal_de[video_id]),
        data.table::fifelse(respuesta | grepl("^@", texto),
            sub("^@(\\w+).*$", "\\1", texto), "propia"))]
    lx <- function(f) .botlab_lexico(file.path(dirname(lex_desc), f))
    lee <- function(f) { l <- readLines(f, warn = FALSE, encoding = "UTF-8")
        .botlab_plano(l[!grepl("^\\s*(#|$)", l)]) }
    vac <- unique(c(lee("modelo/hoy/palabras_vacias.txt"),
        lee("modelo/hechos/vacias_habla.txt")))
    tit <- .botlab_plano(DBI::dbGetQuery(con,
        paste0("SELECT titulo FROM pieza WHERE titulo IS NOT NULL AND ",
            "publicado_en >= ?"),
        params = list(format(Sys.Date() - 90)))$titulo)
    # Argumentario / frases de moda: frases de 5 palabras que repiten 5
    # cuentas o más en 14 días, sin titulares
    .t("temas y léxicos previos")
    ag <- aux_get("argumentario",
        list(k_msg, vac, tit, vi$titulo, deparse(.botlab_argumentario)),
        function()
        .botlab_argumentario(cm, n = 5L, ventana_h = 14 * 24, max_dias = 60,
            vacias = vac, titulos = c(tit, .botlab_plano(vi$titulo)),
            nucleos = nucleos))
    data.table::setkey(ag, autor)
    # vocabulario de temas: palabras de 6 letras o más en 5 titulares de medios
    # o más de los últimos 90 días
    df <- table(unlist(lapply(regmatches(tit, gregexpr("[a-z]{6,}", tit)),
        unique)))
    vocab <- names(df)[df >= 5]
    # «lo que ve» y temas del eje Variedad: tipo de cada canal
    # (canales_tipo.csv) y temas de cada vídeo por su título (temas.csv)
    .t("argumentario")
    ct <- utils::read.csv("modelo/botlab/canales_tipo.csv", comment.char = "#",
        stringsAsFactors = FALSE, encoding = "UTF-8")
    canal_tipo <- setNames(ct$tipo[match(trimws(vi$canal_nombre),
        trimws(ct$canal_nombre))], vi$id)
    # deporte, motor, ocio: fuera de «lo que ve»
    canal_tipo[canal_tipo %in% "otro"] <- NA
    tm <- utils::read.csv("modelo/botlab/temas.csv", stringsAsFactors = FALSE,
        encoding = "UTF-8")
    tit_vid <- .botlab_plano(vi$titulo)
    tema_vid <- setNames(lapply(seq_along(tit_vid), function(i)
        tm$id[vapply(tm$palabras, function(w)
            grepl(paste0("(^| )(", w, ")( |$)"), tit_vid[i], perl = TRUE),
            NA)]),
        vi$id)
    # temas con embeddings locales (data/botlab/temas/video_tema.tsv:
    # video_id, tema, similitud, método) si existe; los vídeos que no
    # estén en el fichero (o sin tema) siguen con las palabras de temas.csv
    f_tema <- "data/botlab/temas/video_tema.tsv"
    if (file.exists(f_tema)) {
        vt <- data.table::fread(f_tema, encoding = "UTF-8",
            colClasses = "character")
        vt_all <- vt
        # «otro» = sin tema definido: no cuenta como tema
        vt <- vt[!is.na(tema) & nzchar(tema) & !tema %in%
            c("NA", "ninguno", "sin tema", .BL40()$tema_ignorar)]
        # los vídeos del fichero mandan: «otro» los deja sin tema (no vuelven a
        # las palabras de temas.csv)
        tema_vid[unique(vt_all$video_id)] <- list(character(0))
        for (i in seq_len(nrow(vt))) tema_vid[[vt$video_id[i]]] <- vt$tema[i]
        message(sprintf(
            "SOCIAL-LAB temas: %d vídeos con tema de embeddings (%s)",
            nrow(vt), f_tema))
    } else message(
        "SOCIAL-LAB temas: sin video_tema.tsv; palabras de temas.csv")
    canal_video <- setNames(vi$canal_yt, vi$id)
    # tipo de cada cuenta de X a la que se responde
    # (`modelo/botlab/x_medios_canales.csv` → tipo del canal de YouTube;
    # `x_cuentas_tipo.csv` para las que no tienen canal) y temas del propio
    # mensaje
    ctx_tipo_x <- character(0)
    tema_x <- NULL
    if (isTRUE(.BL40()$x_ve)) {
        xm <- utils::read.csv("modelo/botlab/x_medios_canales.csv",
            stringsAsFactors = FALSE, encoding = "UTF-8")
        tx <- ct$tipo[match(trimws(xm$canal_nombre), trimws(ct$canal_nombre))]
        tx[tx %in% "otro"] <- NA
        ctx_tipo_x <- setNames(tx, tolower(xm$usuario_x))
        f_xt <- "modelo/botlab/x_cuentas_tipo.csv"
        if (file.exists(f_xt)) {
            xt <- utils::read.csv(f_xt, comment.char = "#",
                stringsAsFactors = FALSE, encoding = "UTF-8")
            xt <- xt[!tolower(xt$usuario_x) %in% names(ctx_tipo_x), ]
            ctx_tipo_x <- c(ctx_tipo_x,
                setNames(xt$tipo, tolower(xt$usuario_x))) }
        ctx_tipo_x[ctx_tipo_x %in% "otro"] <- NA
        ctx_tipo_x <- ctx_tipo_x[!is.na(ctx_tipo_x)]
        tema_x <- setNames(paste0("(^| )(", tm$palabras, ")( |$)"), tm$id)
        message(sprintf(paste0(
            "SOCIAL-LAB variedad en X: %d cuentas con tipo, ",
            "%d temas por palabras"), length(ctx_tipo_x), length(tema_x)))
    }
    cob <- DBI::dbGetQuery(con,
        "SELECT video_id, COUNT(*) n FROM yt_comentario GROUP BY 1")
    message(sprintf(paste0(
        "SOCIAL-LAB variedad: %.1f %% de los comentarios en ",
        "canales con tipo; %.1f %% en vídeos con tema (%d de %d vídeos)"),
        100 * sum(cob$n[!is.na(canal_tipo[cob$video_id])]) / sum(cob$n),
        100 * sum(cob$n[lengths(tema_vid[cob$video_id]) > 0]) / sum(cob$n),
        sum(lengths(tema_vid) > 0), length(tema_vid)))
    .t("temas de vídeos")
    ar_t <- if (file.exists("data/botlab/autorepeticion.tsv"))
        data.table::fread("data/botlab/autorepeticion.tsv",
            encoding = "UTF-8") else NULL
    # v4.15 (regla:autorepeticion-v3): si el TSV trae `autorep_c`
    # y `disp_c` (repetición de fondo: actores nombrados y descalificación
    # suelta agrupados; R/botlab_autorepeticion.R), Variedad usa esos (nunca
    # menos repetición que los literales). `var_fondo = FALSE` en `.BL40()`
    # deja los literales.
    ar_c <- !is.null(ar_t) && isTRUE(.BL40()$var_fondo) &&
        all(c("autorep_c", "disp_c") %in% names(ar_t))
    ar_v <- if (is.null(ar_t)) numeric(0) else
        setNames(if (ar_c) ar_t$autorep_c else ar_t$autorep, ar_t$autor)
    ds_v <- if (is.null(ar_t)) numeric(0) else
        setNames(if (ar_c) ar_t$disp_c else ar_t$disp, ar_t$autor)
    # solo cuentan los niveles claros (probabilidad del nivel más probable
    # >= `tono_u`); el resto pesa 0
    # configurable para pruebas de eje
    f_pw <- getOption("botlab.peso_cpu", "data/botlab/tono/peso_cpu.tsv")
    pw_t <- if (file.exists(f_pw))
        data.table::fread(f_pw, encoding = "UTF-8",
            select = c("mensaje_id", "p_leve", "p_media", "p_grave")) else NULL
    pesos_v <- if (is.null(pw_t)) numeric(0) else .botlab_peso_tono(pw_t)
    message(sprintf(paste0("SOCIAL-LAB tono por gravedad: %d pesos cargados ",
        "(umbral %.2f; %.1f %% de los mensajes con peso)"), length(pesos_v),
        .BL40()$tono_u, 100 * mean(pesos_v > 0)))
    # uso del lenguaje de cada mensaje (R/botlab_lenguaje.R →
    # data/botlab/lenguaje/mensajes.tsv); sin el fichero, Elaboración reparte su
    # peso
    ent_dom <- numeric(0)
    if (!is.null(P40x <- .BL40()$var_dominios) && file.exists(P40x)) {
        ent_dom <- .botlab_ent_dom({
            z <- cm[red == "youtube" & is.na(desaparecido_en) & !is.na(texto)]
            z[, n_a := .N, by = autor][n_a >= 10]},
            .botlab_dom_tabla(P40x, .BL40()$dom_modo),
            canal_video, .BL40()$dom_k0, .BL40()$dom_min)
        message(sprintf(paste0(
            "SOCIAL-LAB variedad por dominios: %d cuentas con ",
            "entropía de dominios (%s)"), sum(!is.na(ent_dom)), P40x))
    }
    # configurable para pruebas de eje
    f_len <- getOption("botlab.lenguaje", "data/botlab/lenguaje/mensajes.tsv")
    lenguaje_v <- numeric(0)
    cuidado_v <- numeric(0)
    if (file.exists(f_len)) {
        cab <- names(data.table::fread(f_len, nrows = 0L))
        lt <- data.table::fread(f_len, encoding = "UTF-8",
            select = intersect(c("mensaje_id", "score", "cuidado"), cab),
            colClasses = list(character = "mensaje_id"))
        lt <- lt[!is.na(score)]
        lenguaje_v <- stats::setNames(lt$score, lt$mensaje_id)
        if ("cuidado" %in% names(lt))
            cuidado_v <- stats::setNames(as.numeric(lt$cuidado), lt$mensaje_id)
        message(sprintf("SOCIAL-LAB lenguaje: %d mensajes puntuados (%s)",
            length(lenguaje_v), f_len))
        if (Sys.Date() - as.Date(file.mtime(f_len)) > 7)
            message(paste0(
                "SOCIAL-LAB: el uso del lenguaje tiene más de 7 días ",
                "(procesos/30_analizar/botlab_lenguaje.R)"))
    } else message(paste0("SOCIAL-LAB: sin data/botlab/lenguaje/mensajes.tsv; ",
        "Elaboración sin uso del lenguaje ",
        "(procesos/30_analizar/botlab_lenguaje.R)"))
    .t("ficheros auxiliares")
    invisible(gc())
    hu <- .botlab_huella(cm, .botlab_lexico(lex_desc), .botlab_lexico(lex_val),
        ataque_re = lx("lexico_ataque.txt"),
        amenaza_re = lx("lexico_amenaza.txt"),
        etiqueta_re = lx("lexico_etiqueta.txt"),
        neg_re = lx("lexico_valora_negativa.txt"), vacias = vac, vocab = vocab,
        canal_tipo = canal_tipo, tema_vid = tema_vid,
        razones_re = .botlab_lexico("modelo/botlab/lexico_razones.txt"),
        autorep = ar_v, disp = ds_v, pesos = pesos_v, canal_video = canal_video,
        lenguaje = lenguaje_v, cuidado = cuidado_v, nucleos = nucleos,
        ent_dom = ent_dom, ctx_tipo = ctx_tipo_x, tema_x = tema_x,
        cache_h = if (!is.null(cache)) file.path(cache, "huella.rds"),
        completo = completo)
    .t("huella")
    # marcas de cada mensaje que se enseña (amenaza, ataque, etiqueta,
    # descalifica)
    re_marca <- c(amenaza = lx("lexico_amenaza.txt"),
        ataque = lx("lexico_ataque.txt"), etiqueta = lx("lexico_etiqueta.txt"),
        descalifica = .botlab_lexico(lex_desc))
    # desprecio, humilla, castigo
    re_marca <- c(re_marca,
        vapply(names(.BL40()$tono_lex), function(k)
            .botlab_lexico(file.path("modelo/botlab",
                paste0("lexico_", k, ".txt"))), ""))
    # la amenaza velada también se marca
    re_marca <- c(re_marca, velada = lx("lexico_velada.txt"))
    razones_marca <- .botlab_lexico("modelo/botlab/lexico_razones.txt")
    # un mensaje que solo lleva «ataque» y tiene contenido propio es una
    # «réplica con descalificación» (misma regla que `.botlab_replica`, con
    # los conectores como única señal de razones)
    es_replica <- function(p, ph, m) {
        P <- .BL40()
        if (P$replica_pal <= 0 || !identical(m, "ataque")) return(FALSE)
        own <- .botlab_propias(ph, re_marca[["ataque"]],
            re_marca[["descalifica"]], P)
        n <- lengths(regmatches(p, gregexpr("[a-z]+", p)))
        (own >= P$replica_pal | (own >= P$replica_pal_razon &
            grepl(razones_marca, p, perl = TRUE))) &&
            own / max(n, 1) >= P$replica_frac
    }
    marcas_de <- function(t) { p <- .botlab_plano(t)
        m <- names(re_marca)[vapply(re_marca, function(r) grepl(r, p,
            perl = TRUE), NA)]
        if (es_replica(p, .botlab_plano_hostil(t), m)) "replica" else m }
    hu[, tema_top := {n <- setNames(tm$nombre, tm$id)
        ifelse(tema_top %in% names(n), unname(n[tema_top]), tema_top)}]
    # Independencia ya no puntúa: sus tres componentes quedan como señales
    # del aviso de coincidencia de textos
    # el mínimo de 10 se cuenta en mensajes con texto
    cq <- .botlab_independencia(hu$autor, setNames(hu$n_texto, hu$autor), ag,
        co, casi)
    hu <- merge(hu, cq[, list(autor, ind_arg, ind_comp, ind_casi)],
        by = "autor", sort = FALSE)
    # aviso de coincidencia: con cuántas otras cuentas comparte frases idénticas
    # (≥ 30 letras, escritas por 5 cuentas o más de la misma red)
    sh <- fr[cuentas >= 5, list(red, autor, norm)]
    par <- merge(sh, sh[, list(red, norm, otro = autor)], by = c("red", "norm"),
        allow.cartesian = TRUE)[autor != otro]
    coin <- par[,
        list(coin_cuentas = data.table::uniqueN(otro),
            coin_frases = data.table::uniqueN(norm)), by = autor]
    hu <- merge(hu, coin, by = "autor", all.x = TRUE, sort = FALSE)
    hu[is.na(coin_cuentas), `:=`(coin_cuentas = 0L, coin_frases = 0L)]
    rm(par, sh, coin)
    # Amplitud: sale de procesos/30_analizar/botlab_amplitud.R (ecosistemas
    # de canales; se recalcula cada día: data/botlab/amplitud/)
    f_amp <- getOption("botlab.amplitud", "data/botlab/amplitud/cuentas.tsv")
    if (file.exists(f_amp)) {
        am <- data.table::fread(f_amp, encoding = "UTF-8",
            colClasses = list(character = c("id_red", "eco_nombre")))
        if (Sys.Date() - as.Date(file.mtime(f_amp)) > 3)
            message(paste0("SOCIAL-LAB: el mapa de ecosistemas tiene más de 3 ",
                "días (procesos/30_analizar/botlab_amplitud.R)"))
        j <- match(hu$autor, am$id_red)
        hu[, `:=`(amp_k = am$k[j], amp_bruta = am$a_bruta[j],
            amp_lo = am$a_lo[j], amp_hi = am$a_hi[j], amp_fuera = am$fuera[j],
            amp_azar = am$azar[j], amp_eco = am$eco_nombre[j])]
    } else message(paste0("SOCIAL-LAB: sin data/botlab/amplitud/cuentas.tsv; ",
        "Amplitud sin dato (procesos/30_analizar/botlab_amplitud.R)"))
    .t("independencia, coincidencias y Amplitud")
    hu[, red := cm$red[match(autor, cm$autor)]]
    # la repetición de fondo limita la nota; los canales públicos no
    hu[, publica := pub_de[autor] %in% TRUE]
    hu <- .botlab_sociescore(hu)
    data.table::setkey(hu, autor)
    # simulación: copia de la huella completa
    if (!is.null(getOption("botlab.guardar_hu")))
        saveRDS(hu, getOption("botlab.guardar_hu"))
    if (solo_huella) return(invisible(hu))

    .t("SOCIESCORE")
    # --- Señales de perfil (mismas reglas que en Cresci-2017)
    alta <- as.POSIXct(substr(p$alta, 1, 19), format = "%Y-%m-%dT%H:%M:%S",
        tz = "UTC")
    visto <- as.POSIXct(p$descubierto_en, format = "%Y-%m-%dT%H:%M:%SZ",
        tz = "UTC")
    p$edad_dias <- pmax(as.numeric(difftime(visto, alta, units = "days")), 1)
    usu <- ifelse(is.na(p$usuario), sub("^@", "", nom[p$id_red]),
        sub("^@", "", p$usuario))
    p$digitos_nombre <- ifelse(is.na(usu), NA, grepl("[0-9]{4,}$", usu))
    p$sin_descripcion <- is.na(p$descripcion) | !nzchar(trimws(p$descripcion))
    p$sin_descripcion[is.na(p$alta)] <- NA
    # solo en X hay seguidos y publicaciones totales comparables con Cresci-2017
    # (en YouTube `publicaciones` son vídeos subidos y la foto de serie no se
    # ve)
    ex <- p$red == "x"
    p$ratio_seguidos <- ifelse(ex, (p$siguiendo + 1) / (p$seguidores + 1),
        NA_real_)
    p$por_dia <- ifelse(ex, p$publicaciones / p$edad_dias, NA_real_)
    p$foto_defecto <- ifelse(ex, p$foto_defecto == 1, NA)

    # Orden: más mensajes primero (el orden fija el fichero de cada ficha)
    ncm <- cm[, .N, by = autor]
    p$n <- ncm$N[match(p$id_red, ncm$autor)]
    p$n[is.na(p$n)] <- 0L
    p$mostrar <- ifelse(!is.na(nom[p$id_red]), nom[p$id_red], p$usuario)
    p <- p[order(-p$n, tolower(ifelse(p$publica, p$mostrar, p$seud))), ]
    # Bloque de la ficha: hash estable del seudónimo (Jenkins,
    # `digest2int`) módulo `n_bloques`; no depende del orden ni del resto de
    # perfiles,
    # así un perfil nuevo o una cuenta que sube de puesto no mueve a las demás.
    # El orden de `p` (por mensajes) solo fija las filas del índice.
    n_bloques <- as.integer(n_bloques)
    p$bloque <- digest::digest2int(as.character(p$seud), 0L) %% n_bloques
    redes <- sort(unique(p$red))

    data.table::setkey(cm, autor)
    data.table::setkey(co, autor)
    lr <- cm[respuesta & !is.na(autor_padre) & autor_padre != autor &
        is.na(desaparecido_en), .N, by = list(autor_padre, autor)]
    data.table::setkey(lr, autor_padre)
    hora_mad <- function(t) as.integer(format(t, "%H", tz = "Europe/Madrid"))
    url_desc <- function(d) if (is.na(d))
        character(0) else unique(regmatches(d,
            gregexpr("https?://[^\\s)\\]>\"']+", d, perl = TRUE))[[1]])
    # sin valor (también si el perfil no tiene mensajes en la base): NULL
    r4 <- function(x) if (!length(x) || is.na(x)) NULL else round(x, 4)
    # campos de perfil: también retira correos genéricos de contacto
    dpp <- .bl_dp_reglas_perfil()
    # correos: filtro común .sin_correos()
    # (R/exportar.R); se respetan las cuentas públicas del fediverso
    # «@usuario@servidor», salvo si el servidor es de correo (gmail, hotmail…)
    sin_corr <- function(z) {
        z <-
            gsub(paste0("(?<![A-Za-z0-9._%+-])(@[A-Za-z0-9_.-]+)@(?!(?:gmail|",
                         "googlemail|hotmail|outlook|live|yahoo|icloud|me|",
                         "proton|protonmail|msn|telefonica|movistar)\\.)"),
                             "\\1\001", z, perl = TRUE)
        gsub("\001", "@", .sin_correos(z), fixed = TRUE)
    }
    sd <- function(z) sin_corr(.sin_datos_personales(z, dpp))
    # el enmascarado de los campos de perfil se hace una vez, en vectores (ficha
    # a ficha tardaba más de una hora)
    # Particulares: solo el seudónimo (sin usuario, nombre, lugar, descripción,
    # enlaces, foto ni enlace al perfil)
    pb <- p$publica
    p$mostrar_pub <- p$seud
    p$nombre_pub <- NA_character_
    p$pais_pub <- NA_character_
    p$desc_pub <- NA_character_
    p$mostrar_pub[pb] <- sd(p$mostrar[pb])
    p$nombre_pub[pb] <- sd(p$nombre[pb])
    p$pais_pub[pb] <- sd(p$pais[pb])
    p$desc_pub[pb] <- sd(p$descripcion[pb])
    # semanas de recogida por red (para la constancia)
    t0_red <- sapply(split(as.numeric(cm$t), cm$red), min, na.rm = TRUE)
    tf_red <- sapply(split(as.numeric(cm$t), cm$red), max, na.rm = TRUE)
    sem_red <- floor((tf_red - t0_red) / 604800) + 1
    # frases idénticas compartidas (≥ 5 cuentas de la red): pruebas del aviso de
    # coincidencia
    frc <- unique(fr[cuentas >= 5, list(red, norm, cuentas)])
    coincide <- function(x, hh) {
        if (!nrow(hh)) return(NULL)
        # solo frases idénticas compartidas (los casi iguales y el argumentario
        # tocan al 42 % de las cuentas: no son aviso)
        if (hh$coin_cuentas == 0) return(NULL)
        ej <- x[is.na(dp_tipos) & nchar(norm) >= 30][frc, on = c("red", "norm"),
            nomatch = 0L][, list(texto = texto_pub[1], cuentas = cuentas[1]),
                by = norm][order(-cuentas)]
        list(cuentas = hh$coin_cuentas, frases = hh$coin_frases,
            ej = lapply(seq_len(min(3L, nrow(ej))), function(k)
                list(t = substr(ej$texto[k], 1, 160), n = ej$cuentas[k])))
    }
    .t("perfiles: orden, respuestas, enmascarado")
    ficha <- function(i) {
        # `pid`, no `id`: dentro de cm[...] `id` sería la columna del comentario
        f <- p[i, ]
        id <- pid <- f$id_red
        pub <- f$publica
        x <- cm[list(pid), nomatch = 0L]
        vivos <- x[is.na(desaparecido_en)][order(-t)]
        yt <- f$red == "youtube"
        vids <- if (yt)
            vivos[is.na(dp_tipos), .N,
                by = video_id][order(-
                    N)] else data.table::data.table(video_id = character(0),
                        N = integer(0))
        # En X, a qué reacciona: la publicación a la que responde o que cita
        # (enlace a X) y, si es propia, el término de la búsqueda que la trajo
        reac_x <- if (!yt && nrow(vivos))
            vivos[, list(titulo = data.table::fifelse(tipo == "respuesta",
                "Responde a una publicación",
                data.table::fifelse(tipo == "cita", "Cita una publicación",
                    "Publicación propia")),
                # enlace al original solo en cuentas de relevancia pública
                url = if (pub)
                data.table::fifelse(is.na(objetivo), url,
                    paste0("https://x.com/i/status/",
                        objetivo)) else NA_character_,
                termino)][, .N, by = list(titulo, url, termino)][order(-N)]
        resp_a <- vivos[respuesta & !is.na(autor_padre) & autor_padre != pid,
            .N, by = autor_padre][order(-N)]
        resp_a <- resp_a[!ret_id(autor_padre)]
        le_resp <- lr[list(pid), nomatch = 0L][order(-N)]
        le_resp <- le_resp[!ret_id(autor)]
        dias <- if (nrow(vivos))
            table(format(vivos$t, "%Y-%m-%d",
                tz = "Europe/Madrid")) else integer(0)
        list(id = if (pub) id else f$seud, red = f$red, publica = pub,
            usuario = f$mostrar_pub, nombre = f$nombre_pub,
            url = if (!pub) NULL else if (yt)
            paste0("https://www.youtube.com/channel/",
                id) else if (!is.na(f$usuario))
            paste0("https://x.com/", f$usuario),
            # particulares: solo año y mes
            alta = if (pub) f$alta else substr(f$alta, 1, 7),
            visto = f$descubierto_en, pais = f$pais_pub,
            descripcion = f$desc_pub, enlaces = I(if (pub)
            url_desc(f$desc_pub) else character(0)),
            estado = f$estado, consultado = f$capturado_en,
            consultas = f$consultas,
            seguidores = f$seguidores, siguiendo = f$siguiendo,
            vistas = f$vistas,
            # YouTube: vídeos subidos; X: publicaciones totales de la cuenta
            videos = if (yt) f$publicaciones, publicaciones = if (!yt)
            f$publicaciones,
            actividad = list(comentarios = sum(!vivos$respuesta),
                respuestas = sum(vivos$respuesta),
                desaparecidos = sum(!is.na(x$desaparecido_en)),
                videos = nrow(vids), dias = length(dias),
                max_dia = if (length(dias)) max(dias) else 0L,
                primero = if (nrow(vivos)) min(vivos$publicado_en),
                ultimo = if (nrow(vivos)) max(vivos$publicado_en),
                # constancia: semanas con algún mensaje, de las que lleva
                # recogiendo la red (bloques de 7 días desde el primer mensaje)
                semanas_activa = if (yt && nrow(vivos))
                length(unique(floor((as.numeric(vivos$t) -
                    t0_red[[f$red]]) / 604800))),
                # solo YouTube: en X la base lleva publicaciones de años (la
                # ventana de recogida no es la misma)
                semanas_total = if (yt) sem_red[[f$red]],
                me_gusta = sum(vivos$me_gusta, na.rm = TRUE),
                respuestas_recibidas = sum(vivos$respuestas_n, na.rm = TRUE),
                horas = tabulate(hora_mad(vivos$t) + 1L, 24L),
                # día de la semana (1 = lunes) × hora, en hora de Madrid: 168
                # cifras por filas
                semana = if (nrow(vivos))
                as.integer(t(table(factor(format(vivos$t, "%u",
                    tz = "Europe/Madrid"), levels = 1:7),
                    factor(hora_mad(vivos$t), levels = 0:23))))),
            reacciona = if (yt)
            lapply(seq_len(nrow(vids)), function(k)
                list(v = vids$video_id[k], n = vids$N[k]))
            else lapply(seq_len(NROW(reac_x)), function(k)
                list(t = reac_x$titulo[k], u = reac_x$url[k],
                    s = reac_x$termino[k], n = reac_x$N[k])),
            responde_a = lapply(seq_len(min(10, nrow(resp_a))), function(k)
                list(u = nom_pub[[resp_a$autor_padre[k]]], n = resp_a$N[k])),
            le_responden = lapply(seq_len(min(10, nrow(le_resp))), function(k)
                list(u = nom_pub[[le_resp$autor[k]]], n = le_resp$N[k])),
            huella = {
                h1 <- hu[list(pid), nomatch = 0L]
                # lo que depende de la población (ejes suavizados,
                # nota, percentiles y Amplitud) va a puntos.json (`.BL_PUNTOS`)
                if (nrow(h1))
                    lapply(as.list(h1[, .BL_HUELLA_FICHA, with = FALSE]),
                        function(v) if (is.na(v)) NULL else if (is.character(v))
                        v else round(v, 3))
            },
            # aviso de coincidencia de textos (antes, Independencia): solo
            # si lo hay, con sus pruebas
            coincide = coincide(x, hu[list(pid), nomatch = 0L]),
            # «A la vez que» (coactividad) fuera de la ficha pública desde el
            # pasa al eje Coordinación del SOCIESCORE
            # indicador crítico: mensajes con datos personales de terceros (el
            # dato no se publica; el original se guarda como prueba)
            graves = if (any(!is.na(x$dp_tipos)))
            list(comparte_datos = sum(!is.na(x$dp_tipos)),
                tipos = I(sort(unique(unlist(strsplit(x$dp_tipos[!is.na(
                    x$dp_tipos)], ",")))))) else list(),
            ultimos = lapply(seq_len(min(max_comentarios, nrow(vivos))),
                function(k) {
                    y <- vivos[k]
                    # con datos personales: sin id, vídeo ni enlace (no deben
                    # llevar
                    # a la víctima; quedan en la prueba sellada)
                    dpm <- !is.na(y$dp_tipos)
                    # enlace al original (y id del mensaje) solo en cuentas de
                    # relevancia pública; en particulares, el vídeo como
                    # contexto
                    list(id = if (!dpm && pub) y$id, v = if (yt && !dpm)
                        y$video_id, t = y$publicado_en, r = y$respuesta,
                        texto = y$texto_pub, marcas = I(marcas_de(y$texto)),
                        me_gusta = y$me_gusta, url = if (!dpm && pub) y$url,
                        tipo = if (!yt)
                        c(original = "publicación", respuesta = "respuesta",
                            cita = "cita")[[y$tipo]],
                        ctx = if (!yt && !is.na(y$termino))
                        sprintf("búsqueda «%s»", y$termino))
                }))
    }
    .t("definición de ficha")
    # Fichas por bloques. Cada ficha se guarda como texto JSON con la huella
    # dactilar de sus entradas (su perfil, sus mensajes, las respuestas que
    # recibe y a quién, su huella social, la foto y las reglas); en el modo
    # incremental solo se rehacen las que cambian, los bloques se arman con los
    # textos guardados y un fichero solo se reescribe si su contenido cambia
    # (md5). Los bloques que sobran se borran al final.
    # bloques fijos por hash del seudónimo (`p$bloque`); dentro de cada
    # bloque, por id de la ficha
    id_f <- ifelse(p$publica, p$id_red, p$seud)
    o_b <- order(p$bloque, id_f, method = "radix")
    # solo los bloques con perfiles; el nombre es el número de bloque
    bloques <- split(o_b, p$bloque[o_b])
    pad <- max(3L, nchar(n_bloques - 1L))
    vd <- .bl_h64
    na0 <- function(v) ifelse(is.na(v), "\001", as.character(v))
    clave <- paste(p$red, p$id_red)
    fp_f <- gl_f <- NULL
    json_c <- NULL
    hit_f <- rep(FALSE, nrow(p))
    if (!is.null(cache)) {
        ua <- unique(c(cm$autor_padre[!is.na(cm$autor_padre)], lr$autor))
        # = ret_id(ua), vectorizado
        rf <- stats::setNames(tolower(ua) %in% ret$cuenta_id | ua %in% ids_excl,
            ua)
        rkc <- paste(cm$id, vd(na0(cm$texto)), vd(na0(cm$texto_pub)),
            na0(cm$publicado_en), na0(cm$me_gusta), na0(cm$respuestas_n),
            na0(cm$desaparecido_en),
            na0(cm$video_id), na0(cm$padre_id), na0(cm$autor_padre),
            na0(unname(nom_pub[cm$autor_padre])),
            na0(unname(rf[cm$autor_padre])), na0(cm$url),
            na0(cm$tipo), na0(cm$objetivo), na0(cm$termino), na0(cm$dp_tipos),
            cm$red, sep = "\r")
        ck <- data.table::data.table(autor = cm$autor, k = rkc)[,
            list(s = paste(k, collapse = "\n")), by = autor]
        ck[, s := vd(s)]
        lrk <- data.table::data.table(ap = lr$autor_padre,
            s = paste(lr$autor, lr$N, na0(unname(nom_pub[lr$autor])),
                na0(unname(rf[lr$autor])), sep = ","))[,
                    list(s = paste(s, collapse = ";")), by = ap]
        hk <- do.call(paste,
            c(lapply(as.list(hu[, .BL_HUELLA_FICHA, with = FALSE]), na0),
                sep = "\r"))
        hk <- stats::setNames(vd(hk), hu$autor)
        pk <- do.call(paste,
            c(lapply(as.list(p[,
                c("red", "id_red", "usuario", "publica", "seud", "mostrar_pub",
                    "nombre_pub", "pais_pub", "desc_pub", "alta",
                    "descubierto_en", "estado", "capturado_en", "consultas",
                    "seguidores", "siguiendo", "vistas", "publicaciones")]),
                na0),
                sep = "\r"))
        fp_f <- vd(paste(pk, na0(ck$s[match(p$id_red, ck$autor)]),
            na0(lrk$s[match(p$id_red, lrk$ap)]),
            na0(unname(hk[p$id_red])), sep = "|"))
        # el aviso de coincidencia depende de otras cuentas: siempre se rehace
        fp_f[p$id_red %in% hu$autor[hu$coin_cuentas > 0]] <- NA_character_
        names(fp_f) <- clave
        gl_f <- digest::digest(list(4L, nivel, .BL_HUELLA_FICHA,
            max_comentarios, t0_red, sem_red, re_marca,
            lapply(list(ficha, coincide, marcas_de, hora_mad, url_desc, r4, sd,
                sin_corr), deparse)))
        f_c <- file.path(cache, "fichas.rds")
        if (!completo && file.exists(f_c)) {
            c0 <- tryCatch(readRDS(f_c), error = function(e) NULL)
            if (!is.null(c0) && identical(c0$global, gl_f)) {
                k <- match(clave, names(c0$fp))
                json_c <- c0$json[k]
                hit_f <- !is.na(k) & !is.na(c0$fp[k]) & !is.na(fp_f) &
                    c0$fp[k] == fp_f
            }
        }
    }
    .t("huella dactilar de fichas")
    message(sprintf(
        "SOCIAL-LAB fichas: %d, %d de la caché, %d a rehacer", nrow(p),
        sum(hit_f), sum(!hit_f)))
    # En paralelo (preferencia R): `ficha` solo lee tablas
    # ya cargadas en memoria (ninguna conexión a la base); cada trozo lo hace un
    # proceso hijo (`parallel::mclapply`, fork). `nucleos = 1` = serie.
    genera <- function(ix)
        vapply(ix, function(i)
            as.character(jsonlite::toJSON(ficha(i), auto_unbox = TRUE,
                null = "null", na = "null", digits = NA)), "")
    cambia <- which(!hit_f)
    invisible(gc())
    json <- character(nrow(p))
    if (any(hit_f)) json[hit_f] <- json_c[hit_f]
    if (length(cambia)) {
        trozos <- split(cambia, ceiling(seq_along(cambia) / 150L))
        r <- if (nucleos > 1L && .Platform$OS.type == "unix")
            parallel::mclapply(trozos, genera, mc.cores = nucleos,
                mc.preschedule = FALSE) else lapply(trozos, genera)
        mal <- which(!vapply(r, is.character, NA))
        if (length(mal))
            stop("SOCIAL-LAB: fallaron ", length(mal), " trozos de fichas: ",
                paste(utils::head(as.character(r[[mal[1]]]), 1)))
        json[cambia] <- unlist(r, use.names = FALSE)
    }
    if (!is.null(cache)) {
        dir.create(cache, showWarnings = FALSE, recursive = TRUE)
        saveRDS(list(global = gl_f, fp = fp_f,
            json = stats::setNames(json, clave)),
            file.path(cache, "fichas.rds.tmp"), compress = FALSE)
        file.rename(file.path(cache, "fichas.rds.tmp"),
            file.path(cache, "fichas.rds"))
    }
    .t("fichas: generar y guardar caché")
    esc_f <- 0L
    f_blq <- file.path(dir, "bloques",
        sprintf(paste0("%0", pad, "d.json"), as.integer(names(bloques))))
    for (b in seq_along(bloques)) {
        txt <- paste0("[", paste(json[bloques[[b]]], collapse = ","), "]\n")
        f <- f_blq[b]
        if (!file.exists(f) || unname(tools::md5sum(f)) !=
                digest::digest(txt, algo = "md5", serialize = FALSE)) {
            writeBin(charToRaw(enc2utf8(txt)), paste0(f, ".tmp"))
            file.rename(paste0(f, ".tmp"), f)
            esc_f <- esc_f + 1L
        }
    }
    unlink(setdiff(list.files(file.path(dir, "bloques"), full.names = TRUE),
        f_blq))
    # formato anterior (bloques por posición, con las puntuaciones dentro)
    unlink(file.path(dir, "fichas"), recursive = TRUE)
    message(sprintf("SOCIAL-LAB fichas: %d bloques de %d reescritos", esc_f,
        length(bloques)))
    if (!is.null(cache) && completo)
        saveRDS(list(completo_en = format(Sys.Date())),
            file.path(cache, "meta.rds"))
    .t("fichas: escribir bloques")
    # Búsqueda por vídeo: vídeo → perfiles (posición en el índice y
    # nº de comentarios), los 150 con más comentarios
    cv <- cm[red == "youtube" & is.na(desaparecido_en) & !is.na(video_id),
        list(n = .N), by = list(video_id, autor)]
    cv[, i := match(autor, p$id_red) - 1L]
    cv <- cv[!is.na(i)][order(video_id, -n)]
    cv <- cv[, head(.SD, 150L), by = video_id]
    vc <- lapply(split(cv, cv$video_id), function(z) as.vector(rbind(z$i, z$n)))
    # = write_json
    txt_vc <- paste0(jsonlite::toJSON(vc, auto_unbox = FALSE, digits = NA),
        "\n")
    f_vc <- file.path(dir, "videos_cuentas.json")
    if (!file.exists(f_vc) || unname(tools::md5sum(f_vc)) !=
            digest::digest(txt_vc, algo = "md5", serialize = FALSE))
        writeBin(charToRaw(enc2utf8(txt_vc)), f_vc)
    .t("búsqueda por vídeo")
    mp <- p$mostrar_pub
    np <- p$nombre_pub
    datos_autores <- unique(cm$autor[!is.na(cm$dp_tipos)])
    usados <- unique(cm$video_id)
    vi <- vi[vi$id %in% usados, ]
    # vídeos de medios analizados sin mostrar (tdm.csv): sin título
    { cn <- DBI::dbGetQuery(con, "SELECT id, nombre FROM canal")
        oc <- cn$nombre[!.medio_mostrable(cn$id)]
        if (length(oc))
            vi$titulo[trimws(vi$canal_nombre) %in%
                oc] <- "(vídeo de un medio sin mostrar)" }
    # indice.json: las filas (186.000 listas pequeñas) se convierten en trozos y
    # en paralelo; el texto resultante es el mismo que con un solo `write_json`
    # fila: usuario o seudónimo, nombre, mensajes, red, marca de datos
    # personales y, solo en cuentas públicas, bloque de la ficha e id de la
    # ficha
    es_dp <- p$id_red %in% datos_autores
    red_i <- match(p$red, redes) - 1L
    # filas del índice: texto armado en vectores (el JSON es el mismo que con
    # `toJSON` fila a fila; 7 s menos)
    ids_i <- .bl_json_str(p$id_red)
    mp_i <- .bl_json_str(mp)
    np_i <- .bl_json_str(np)
    cuerpo <- function(ix)
        paste0("[", mp_i[ix], ",", np_i[ix], ",", p$n[ix], ",", red_i[ix], ",",
            ifelse(es_dp[ix], "1", "null"),
            ifelse(p$publica[ix], paste0(",", p$bloque[ix], ",", ids_i[ix]),
                ""),
            "]", collapse = ",")
    tr_i <- split(seq_len(nrow(p)), ceiling(seq_len(nrow(p)) / 12000L))
    fj <- if (nucleos > 1L && .Platform$OS.type == "unix")
        parallel::mclapply(tr_i, cuerpo, mc.cores = nucleos,
            mc.preschedule = FALSE) else lapply(tr_i, cuerpo)
    if (any(!vapply(fj, is.character, NA)))
        stop("SOCIAL-LAB: fallaron trozos del índice")
    j2 <- jsonlite::toJSON(list(videos = setNames(lapply(seq_len(nrow(vi)),
        function(i) list(vi$titulo[i], vi$canal_nombre[i], vi$publicado_en[i])),
        vi$id)),
        auto_unbox = TRUE, null = "null", na = "null")
    # índice en trozos (2026-11-30): `indice.json` lleva las filas con 10
    # mensajes o más (las únicas con puntuación); el resto, de 20.000 en
    # 20.000 en `indice/NNN.json`, que la web pide al buscar. `p` va ordenado
    # por mensajes: el orden de las posiciones no cambia.
    n_cab <- sum(p$n >= 10L)
    tam_t <- 20000L
    tr_c <- split(seq_len(nrow(p))[-seq_len(n_cab)],
        ceiling(seq_len(nrow(p) - n_cab) / tam_t))
    cuerpo_i <- cuerpo(seq_len(n_cab))
    dir.create(file.path(dir, "indice"), showWarnings = FALSE)
    unlink(setdiff(list.files(file.path(dir, "indice"), full.names = TRUE),
        file.path(dir, "indice", sprintf("%03d.json", seq_along(tr_c)))))
    for (k in seq_along(tr_c)) {
        txt_t <- paste0("[", cuerpo(tr_c[[k]]), "]\n")
        .bl_escribir_si_cambia_txt(file.path(dir, "indice",
            sprintf("%03d.json", k)), txt_t)
    }
    n_por_red <- table(factor(redes[red_i + 1L], levels = redes))
    # filas (posición en `filas`) de los perfiles cuyo canal más
    # habitual es de un tema no político (deporte, música, cultura, ocio);
    # filtro política / no política de la web
    kn <- match(hu$autor[hu$tipo_top %in%
        c("deporte", "musica", "cultura", "ocio")], p$id_red) - 1L
    kn <- sort(kn[!is.na(kn)])
    esc_i <- .bl_escribir_si_cambia(file.path(dir, "indice.json"), function(g) {
        j1 <- jsonlite::toJSON(list(generado = g, bloques = n_bloques,
            total = nrow(p), por_red = as.list(n_por_red),
            trozo = tam_t, trozos = length(tr_c),
            redes = I(redes), no_politica = I(kn)), auto_unbox = TRUE,
            null = "null", na = "null")
        paste0(substr(j1, 1L, nchar(j1) - 1L), ",\"filas\":[", cuerpo_i, "],",
            substring(j2, 2L), "\n")
    })

    .t("índice")
    # puntos.json: lo que depende de la población, en columnas y
    # una fila por cuenta con huella (la página lo une a la ficha por su id).
    k_h <- match(hu$autor, p$id_red)
    ok_h <- !is.na(k_h)
    pu <- hu[ok_h]
    k_h <- k_h[ok_h]
    eco_u <- sort(unique(pu$amp_eco[!is.na(pu$amp_eco)]))
    col_p <- lapply(setNames(.BL_PUNTOS, .BL_PUNTOS), function(e) {
        v <- pu[[e]]
        if (e == "amp_eco") I(match(v, eco_u) - 1L) else if (is.character(v))
            I(v) else I(round(v, 3))
    })
    cuerpo_p <- substring(jsonlite::toJSON(c(list(id = I(ifelse(p$publica[k_h],
        p$id_red[k_h], p$seud[k_h]))), col_p, list(eco = I(eco_u))),
        auto_unbox = TRUE, null = "null", na = "null", digits = NA), 2L)
    esc_p <- .bl_escribir_si_cambia(file.path(dir, "puntos.json"), function(g)
        paste0("{\"generado\":\"", g, "\",", cuerpo_p, "\n"))
    message(sprintf(paste0(
        "SOCIAL-LAB puntos.json: %d cuentas con huella, %.2f ",
        "MB; indice.json %s"), length(k_h),
        file.size(file.path(dir, "puntos.json")) / 2^20,
        if (esc_i) "reescrito" else "sin cambios"))
    .t("puntos.json")
    # Referencia: ya no se calcula ni se publica ninguna probabilidad de bot (ni
    # modelos de Cresci-2017, ni señales de bots, ni tasa base). Solo la mediana
    # de cada eje del SOCIESCORE por red.
    # forma de referencia de la huella social: mediana de cada eje por red
    ref_l <- lapply(split(hu, hu$red), function(h) c(list(n = nrow(h)),
        lapply(h[, list(variedad, tono, elaboracion, participacion, amplitud,
            puntos)],
            function(v) if (all(is.na(v)))
            NULL else round(stats::median(v, na.rm = TRUE), 1))))
    .bl_escribir_si_cambia(file.path(dir, "referencia.json"), function(g)
        paste0(jsonlite::toJSON(list(generado = g, huella_ref = ref_l),
            auto_unbox = TRUE, null = "null", na = "null", digits = NA), "\n"))
    .t("referencia")
    message(sprintf(paste0(
        "SOCIAL-LAB perfiles: %d (%s) en %d bloques · %d con ",
        "≥ 20 comentarios · %.1f MB"),
        nrow(p), paste(redes, collapse = ", "), length(bloques), sum(p$n >= 20),
        sum(file.size(list.files(dir, recursive = TRUE, full.names = TRUE))) /
        2^20))
    invisible(nrow(p))
}

# Columnas de la huella que dependen de la población (suavizado hacia la media,
# percentiles por red y mapa de ecosistemas de cada día): salen de las fichas y
# van
# a `puntos.json`. `tono` no depende de la población y se queda en
# la ficha.
.BL_HUELLA_FICHA <- c("n", "tono", "hostiles", "valora_otros", "palabras_media",
    "valoracion", "dialogo", "razones", "lenguaje_m", "lenguaje_n",
    "lenguaje_cuidada",
    "ve", "ve_top", "ve_canales", "ve_tipos", "sin_texto", "sin_texto_n",
    "n_texto", "autorep", "disp", "peso_medio", "n_graves", "emojis_odio",
    "temas_ent", "canales", "tipo_top", "tema_top", "repite", "descalifica",
    "hostil", "valora", "palabras", "riqueza", "ataque", "amenaza",
    "n_amenaza", "etiqueta", "respuestas", "hilos", "hilos_dialogo",
    "mensajes_hilo", "a_otros", "ind_arg", "ind_comp", "ind_casi",
    "coin_cuentas", "coin_frases")
.BL_PUNTOS <- c("variedad", "elaboracion", "participacion", "amplitud",
    "puntos", "nota", "ejes_n",
    "pct_variedad", "pct_tono", "pct_elaboracion", "pct_participacion",
    "pct_amplitud", "pct_global", "rep_tope",
    "amp_k", "amp_fuera", "amp_azar", "amp_margen", "amp_eco")

# Cadenas JSON en vectores (NA → null). Lo corriente (ASCII imprimible sin
# comillas, barras ni contrabarras) se arma con `paste0`; el resto, con
# `toJSON`.
.bl_json_str <- function(x) {
    x <- as.character(x)
    out <- rep("null", length(x))
    ok <- which(!is.na(x))
    # `\\z`, no `$`: PCRE deja pasar un salto de línea final con `$`
    y <- x[ok]
    simple <- grepl("^[ !#-.0-\\[\\]-~]*\\z", y, perl = TRUE)
    y[simple] <- paste0('"', y[simple], '"')
    y[!simple] <- vapply(y[!simple], function(z)
        as.character(jsonlite::toJSON(z, auto_unbox = TRUE)), "",
        USE.NAMES = FALSE)
    out[ok] <- y
    out
}

# Hallazgos de datos personales con caché por texto: se buscan solo
# en los textos distintos que no se han mirado ya (`cache/dp.rds`; invalida el
# cambio de reglas o de código) y el resultado se reparte a todos los mensajes
# con ese texto. Misma tabla, mismo orden que `.bl_dp_hallazgos_par`.
.bl_dp_cache <- function(x, R, nucleos = 1L, ruta = NULL, usar = TRUE) {
    x <- as.character(x)
    x[is.na(x)] <- ""
    u <- unique(x)
    gl <- digest::digest(list(R,
        lapply(list(.bl_dp_hallazgos, .bl_dp_valida), deparse)))
    c0 <- if (!is.null(ruta) && usar && file.exists(ruta))
        tryCatch(readRDS(ruta), error = function(e) NULL)
    if (!is.null(c0) && !identical(c0$global, gl)) c0 <- NULL
    nuevos <- if (is.null(c0)) u else u[!u %in% c0$vistos]
    hn <- .bl_dp_hallazgos_par(nuevos, R, nucleos)
    hn$texto <- nuevos[hn$i]
    cols <- c("texto", "regla", "tipo", "ini", "fin")
    hits <- if (is.null(c0))
        hn[, cols] else rbind(c0$hits[c0$hits$texto %in% u, cols], hn[, cols])
    if (!is.null(ruta) &&
            (length(nuevos) || is.null(c0) || length(u) != length(c0$vistos))) {
        dir.create(dirname(ruta), showWarnings = FALSE, recursive = TRUE)
        saveRDS(list(global = gl, vistos = u, hits = hits),
            paste0(ruta, ".tmp"), compress = FALSE)
        file.rename(paste0(ruta, ".tmp"), ruta)
    }
    iu <- match(x, u)
    hits$u <- match(hits$texto, u)
    por_u <- split(seq_along(iu), factor(iu, levels = seq_along(u)))
    h <- hits[rep(seq_len(nrow(hits)), lengths(por_u)[hits$u]),
        c("regla", "tipo", "ini", "fin")]
    h$i <- unlist(por_u[hits$u], use.names = FALSE)
    h <- h[order(match(h$regla, R$reglas$id), h$i, method = "radix"),
        c("i", "regla", "tipo", "ini", "fin")]
    rownames(h) <- NULL
    h
}

# Escribe `txt` en `f` solo si cambia (md5); devuelve TRUE si escribió.
# `txt_fun(generado)` arma el texto con la marca de generación: con los mismos
# datos se reutiliza la marca del fichero anterior (los ficheros se reescriben,
# y se suben, solo si algo cambia).
# Escribe un texto fijo (sin «generado») solo si cambia.
.bl_escribir_si_cambia_txt <- function(f, txt) {
    ant <- if (file.exists(f)) readBin(f, "raw", file.size(f)) else NULL
    nuevo <- charToRaw(enc2utf8(txt))
    if (identical(nuevo, ant)) return(FALSE)
    writeBin(nuevo, paste0(f, ".tmp"))
    file.rename(paste0(f, ".tmp"), f)
    TRUE
}

.bl_escribir_si_cambia <- function(f, txt_fun) {
    ant <- if (file.exists(f)) readBin(f, "raw", file.size(f)) else NULL
    if (!is.null(ant)) {
        g <- regmatches(rawToChar(ant[seq_len(min(length(ant), 200L))]),
            regexpr('"generado":"[^"]*"',
                rawToChar(ant[seq_len(min(length(ant), 200L))])))
        if (length(g)) {
            t0 <- txt_fun(sub('^"generado":"(.*)"$', "\\1", g))
            if (identical(charToRaw(enc2utf8(t0)), ant)) return(FALSE)
        }
    }
    writeBin(charToRaw(enc2utf8(txt_fun(.ahora()))), paste0(f, ".tmp"))
    file.rename(paste0(f, ".tmp"), f)
    TRUE
}

# Seudónimos: los particulares salen en la web con un seudónimo estable; con
# nombre, las cuentas de relevancia pública y la propia del usuario. La tabla
# (local, fuera de la web y de git) la escribe `botlab_seudonimos()`
# (R/botlab_seudonimos.R): HMAC con una sal privada (ver su documentación).
.bl_seudonimos <- function(ruta = "data/botlab/seudonimos.tsv") {
    if (!file.exists(ruta))
        stop("Falta ", ruta,
            paste0(": ejecuta antes  Rscript ",
                "procesos/40_publicar/botlab_seudonimos.R"))
    t <- utils::read.delim(ruta, colClasses = "character", quote = "",
        na.strings = character(0), encoding = "UTF-8")
    t$publica <- t$publica == "1"
    t$excluida <- t$excluida == "1"
    t
}

# @usuario de terceros fuera de los textos, salvo cuentas de relevancia pública
# (`publicos`: usuarios en minúsculas, sin @)
.bl_ocultar_menciones <- function(x, publicos) {
    k <- which(!is.na(x) & grepl("@", x, fixed = TRUE))
    if (!length(k)) return(x)
    x[k] <- vapply(x[k], function(t) {
        m <- gregexpr("@[\\p{L}\\p{N}_.-]+", t, perl = TRUE)
        r <- regmatches(t, m)[[1]]
        if (!length(r)) return(t)
        regmatches(t,
            m) <- list(ifelse(tolower(sub("^@", "", r)) %in% publicos, r,
                "@[usuario]"))
        t
    }, "")
    x
}

# Lee modelo/botlab/interes.txt: un perfil por línea («@usuario» = X; enlace
# de X o de YouTube; «yt @canal» = YouTube) y, detrás, el motivo libre.
.botlab_leer_interes <- function(archivo) {
    l <- trimws(readLines(archivo, warn = FALSE, encoding = "UTF-8"))
    l <- l[nzchar(l) & !startsWith(l, "#")]
    filas <- lapply(l, function(x) {
        tk <- strsplit(x, "\\s+")[[1]]
        yt <- tolower(tk[1]) %in% c("yt", "youtube")
        if (yt) tk <- tk[-1]
        if (!length(tk)) return(NULL)
        p <- tk[1]
        motivo <- paste(tk[-1], collapse = " ")
        if (yt || grepl("youtube\\.com|youtu\\.be", p)) {
            uc <- regmatches(p, regexpr("UC[A-Za-z0-9_-]{22}", p))
            h <- regmatches(p, regexpr("@[^/?#\\s]+", p))
            data.frame(red = "youtube", id_red = if (length(uc))
                uc else NA_character_,
                usuario = if (length(h)) h else NA_character_, motivo = motivo)
        } else {
            u <- sub("^@", "",
                sub("^https?://(www\\.)?(x|twitter)\\.com/([^/?#]+).*$", "\\3",
                    p))
            data.frame(red = "x", id_red = NA_character_, usuario = u,
                motivo = motivo)
        }
    })
    out <- do.call(rbind, filas)
    if (is.null(out))
        data.frame(red = character(0), id_red = character(0),
            usuario = character(0), motivo = character(0)) else out
}

#' Atender la cola de perfiles de interés del SOCIAL-LAB
#'
#' Lee `archivo` (modelo/botlab/interes.txt: perfiles en los que el usuario
#' vio algo raro, uno por línea, con el mínimo de datos) y recopila más de
#' cada uno, una sola vez:
#' - X: su línea de tiempo (`max` publicaciones, unos 0,50 USD por 100), como
#'   mucho `max_dia` perfiles al día y `max_mes` USD al mes en líneas de
#'   tiempo, además del tope general de X;
#' - YouTube: consulta del perfil (1 unidad; con «@canal» se busca antes su
#'   id, otra unidad); la API no da los comentarios de una persona.
#' @return Invisible: número de perfiles atendidos.
#' @export
botlab_interes <- function(con, archivo = "modelo/botlab/interes.txt",
        max_dia = 2, max_mes = 8, max = 100,
        dir_x = "fuentes/REDES/x", dir_yt = "fuentes/REDES/youtube") {
    if (!file.exists(archivo)) return(invisible(0L))
    q <- .botlab_leer_interes(archivo)
    if (!nrow(q)) return(invisible(0L))
    q$usuario <- sub("^@", "", q$usuario)
    q$anotado_en <- "1970-01-01"   # cada perfil se atiende una vez
    n <- 0L

    # X: líneas de tiempo, con tope diario y mensual propio
    lineas <- function(desde) DBI::dbGetQuery(con,
        "SELECT endpoint, hecha_en, coste_usd
        FROM consulta_api
        WHERE red = 'x' AND endpoint LIKE 'users/%/tweets' AND hecha_en >= ?",
        params = list(desde))
    hechas_dia <- length(unique(lineas(format(Sys.Date(),
        "%Y-%m-%dT00:00:00Z"))$endpoint))
    for (i in which(q$red == "x")) {
        if (hechas_dia >= max_dia) break
        if (sum(lineas(.x_mes())$coste_usd, na.rm = TRUE) + max *
                .X_TARIFA[["publicacion"]] > max_mes) {
            message("SOCIAL-LAB interés: tope mensual de líneas de tiempo (",
                max_mes, " USD)")
            break
        }
        id <- q$id_red[i]
        if (is.na(id) || !nzchar(id))
            id <- DBI::dbGetQuery(con,
                paste0("SELECT id_red FROM perfil_red WHERE red = 'x' AND ",
                    "lower(usuario) = lower(?)"),
                params = list(q$usuario[i]))$id_red[1]
        if (!is.na(id) &&
                nrow(DBI::dbGetQuery(con,
                    paste0("SELECT 1 FROM consulta_api WHERE red = 'x' AND ",
                        "endpoint = ? AND hecha_en >= ?"),
                    params = list(sprintf("users/%s/tweets", id),
                        q$anotado_en[i]))))
            next
        r <- tryCatch(x_linea_tiempo(con, q$usuario[i], max = max, dir = dir_x),
            error = function(e) {
                message("SOCIAL-LAB interés @", q$usuario[i], ": ",
                    conditionMessage(e))
                NULL })
        if (is.null(r)) next
        hechas_dia <- hechas_dia + 1L
        n <- n + 1L
    }

    # YouTube: perfil al día (sin coste en dinero)
    sin_id <- which(q$red == "youtube" & is.na(q$id_red) & !is.na(q$usuario))
    for (i in sin_id) {
        ya <- DBI::dbGetQuery(con,
            paste0("SELECT id_red FROM perfil_red WHERE red = 'youtube' AND ",
                "lower(usuario) = lower(?)"),
            params = list(paste0("@", q$usuario[i])))$id_red
        q$id_red[i] <- if (length(ya))
            ya[1] else tryCatch(youtube_id_handle(con, q$usuario[i], dir_yt),
                error = function(e) NA_character_)
    }
    yt <- q[q$red == "youtube" & !is.na(q$id_red) & nzchar(q$id_red), ]
    if (nrow(yt)) {
        ult <- DBI::dbGetQuery(con, sprintf("SELECT id_red, MAX(capturado_en) u
            FROM perfil_foto
            WHERE red = 'youtube' AND id_red IN (%s)
            GROUP BY id_red", .lista_sql(yt$id_red)))
        ids <- yt$id_red[is.na(ult$u[match(yt$id_red, ult$id_red)]) |
            ult$u[match(yt$id_red, ult$id_red)] < yt$anotado_en]
        if (length(ids)) {
            tryCatch(youtube_perfiles(con, dir_yt, max = length(ids),
                extra = unique(ids)),
                error = function(e)
                message("SOCIAL-LAB interés YouTube: ", conditionMessage(e)))
            n <- n + length(unique(ids))
        }
    }
    message(sprintf(
        "SOCIAL-LAB interés: %d perfiles atendidos de %d en la cola",
        n, nrow(q)))
    invisible(n)
}

# Vídeos apartados del SOCIAL-LAB por estar fuera de ámbito (lista pública y
# revisable)
.botlab_fuera <- function(ruta = "modelo/botlab/videos_fuera.csv") {
    if (!file.exists(ruta)) return(character(0))
    utils::read.csv(ruta, colClasses = "character", encoding = "UTF-8")$video_id
}

# Direcciones postales fuera de lo que se publica: un comentario puede dar el
# domicilio de alguien para señalarlo (caso del 2026-11-05). Se sustituye
# «calle/avenida/plaza… Nombre, número» por [dirección retirada]; el texto
# original sigue en la base y en el JSON bruto archivado.
.sin_direcciones <- function(x) {
    # «camino» no cuenta («camino de Argentina»); el número no puede ser un año
    # ni un porcentaje
    gsub(paste0("(?i)\\b(calle|c/|avenida|avda\\.?|av\\.|plaza|pza\\.?|paseo|",
                 "ronda|traves[íi]a|carrer|rúa|rua|kalea)\\s+(de(l| la| los| ",
                 "las)?\\s+)?[\\p{Lu}][\\p{L}\\p{M}' .-]{1,40}?,",
                 "?\\s*(n\\.?\\s*[ºo°]\\s*|número\\s*)?(?!(1[89]|",
                 "20)\\d\\d\\b)\\d{1,4}\\b(?!\\s*%)[^.;\\n]{0,30}"),
        "[dirección retirada]", x, perl = TRUE)
}
