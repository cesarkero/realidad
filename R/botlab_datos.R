# SOCIAL-LAB · datos personales de terceros en los mensajes.
# Los mensajes con datos personales se guardan (pueden ser prueba de un delito:
# procesos/90_mantener/botlab_pruebas.R) pero NO se publican: cada dato sale
# como «[dato personal retirado]»
# en todo lo exportado (fichas, menciones, índice), y el perfil lleva el
# indicador
# «Comparte datos personales». Reglas públicas y editables:
#   modelo/botlab/datos_personales.csv           (tipo + expresión regular)
#   modelo/botlab/datos_personales_contexto.txt (contexto de amenaza que activa
#   los «vínculos»)
#   modelo/botlab/datos_personales_excluir.csv (contactos públicos de
#   instituciones, partidos y medios)
# Versión: regla:botlab-datos-personales-v1; sin verificar.
# El mismo CSV lo lee procesos/30_analizar/botlab_datos.py (menciones); no
# cambiar uno sin el otro.

.BL_DP_MARCA <- "[dato personal retirado]"

.bl_dp_reglas <- function(dir = "modelo/botlab") {
    r <- utils::read.csv(file.path(dir, "datos_personales.csv"),
        colClasses = "character", encoding = "UTF-8")
    ex <- utils::read.csv(file.path(dir, "datos_personales_excluir.csv"),
        colClasses = "character", encoding = "UTF-8")
    cx <- readLines(file.path(dir, "datos_personales_contexto.txt"),
        encoding = "UTF-8")
    cx <- strsplit(cx[nzchar(cx) & !startsWith(cx, "#")], "\t", fixed = TRUE)
    list(reglas = r, excluir = ex,
        contexto = stats::setNames(lapply(cx, `[`, 2), vapply(cx, `[`, "", 1)))
}

# Reglas para los campos de texto libre del PERFIL (descripción, nombre, lugar):
# ahí un correo de
# «info@»/«contacto@» de un canal o negocio es dato de contacto y se retira.
# Solo se mantienen las exclusiones de dominios de instituciones, partidos y
# medios y las líneas gratuitas.
.bl_dp_reglas_perfil <- function(dir = "modelo/botlab") {
    R <- .bl_dp_reglas(dir)
    R$excluir <- R$excluir[!(R$excluir$tipo == "email" &
        startsWith(R$excluir$regex, "(?i)^")), , drop = FALSE]
    R
}

# Cuentas retiradas a petición (retiradas.csv en la carpeta privada,
# .dir_privado()/botlab:
# red, cuenta_id, fecha, motivo_publico).
# `cuenta_id` es el id de la cuenta en su red (en X también vale el usuario). Se
# omiten por completo
# en lo que se exporta; en la base no se borra nada.
.bl_retiradas <- function(dir = file.path(.dir_privado(), "botlab")) {
    f <- file.path(dir, "retiradas.csv")
    r <- if (file.exists(f)) utils::read.csv(f, colClasses = "character",
        encoding = "UTF-8", comment.char = "#") else NULL
    if (is.null(r) ||
            !nrow(r)) return(data.frame(red = character(),
                cuenta_id = character()))
    data.frame(red = tolower(trimws(r$red)),
        cuenta_id = tolower(trimws(r$cuenta_id)))
}
.bl_es_retirada <- function(red, id, usuario = NA, ret = .bl_retiradas()) {
    if (!nrow(ret)) return(rep(FALSE, length(id)))
    k <- paste(ret$red, ret$cuenta_id)
    paste(tolower(red), tolower(id)) %in% k |
        paste(tolower(red), tolower(sub("^@", "", usuario))) %in% k
}

.bl_dp_valida <- function(v, s) {
    if (v == "") return(rep(TRUE, length(s)))
    z <- toupper(gsub("[ -]", "", s))
    if (v %in% c("dni", "nie")) {
        pre <- ifelse(substr(z, 1, 1) %in% c("X", "Y", "Z"),
            match(substr(z, 1, 1), c("X", "Y", "Z")) - 1L, NA)
        num <- suppressWarnings(as.numeric(ifelse(is.na(pre),
            substr(z, 1, nchar(z) - 1),
            paste0(pre, substr(z, 2, nchar(z) - 1)))))
        let <- substring("TRWAGMYFPDXBNJZSQVHLCKE", num %% 23 + 1, num %% 23 +
            1)
        return(!is.na(num) & substr(z, nchar(z), nchar(z)) == let)
    }
    if (v == "luhn") {
        return(vapply(z, function(q) {
            d <- rev(as.integer(strsplit(gsub("[^0-9]", "", q), "")[[1]]))
            if (length(d) < 13) return(FALSE)
            i <- seq_along(d) %% 2 == 0
            d[i] <- d[i] * 2L
            d[d > 9] <- d[d > 9] - 9L
            sum(d) %% 10 == 0
        }, TRUE, USE.NAMES = FALSE))
    }
    if (v == "iban") {
        return(vapply(z, function(q) {
            if (nchar(q) < 15 || nchar(q) > 34) return(FALSE)
            q2 <- paste0(substring(q, 5), substring(q, 1, 4))
            d <- strsplit(q2, "")[[1]]
            d <- ifelse(grepl("[A-Z]", d), as.character(match(d, LETTERS) + 9L),
                d)
            resto <- 0
            for (ch in strsplit(paste(d, collapse = ""),
                "")[[1]]) resto <- (resto * 10 + as.integer(ch)) %% 97
            resto == 1
        }, TRUE, USE.NAMES = FALSE))
    }
    rep(TRUE, length(s))
}

# Hallazgos de datos personales: tabla (i = posición del texto, tipo, ini, fin)
.bl_dp_hallazgos <- function(x, R = .bl_dp_reglas()) {
    x <- as.character(x)
    x[is.na(x)] <- ""
    out <- list()
    for (k in seq_len(nrow(R$reglas))) {
        r <- R$reglas[k, ]
        # (*UCP): \w, \d y \b en Unicode, como `re` de Python
        m <- gregexpr(paste0("(*UCP)", r$regex), x, perl = TRUE)
        n <- vapply(m, function(z) if (z[1] == -1L) 0L else length(z), 0L)
        if (!any(n > 0)) next
        i <- rep(seq_along(x), n)
        ini <- unlist(m[n > 0])
        len <- unlist(lapply(m[n > 0], attr, "match.length"))
        s <- substring(x[i], ini, ini + len - 1L)
        ok <- .bl_dp_valida(r$valida, s)
        for (j in which(R$excluir$tipo == r$tipo)) {
            # cifras tipográficas (𝟵𝟬𝟬) a ASCII antes de comparar (NFKC)
            cmp <- if (r$tipo == "telefono")
                gsub("[^0-9]", "", stringi::stri_trans_nfkc(s)) else s
            ok <- ok & !grepl(R$excluir$regex[j], cmp, perl = TRUE)
        }
        if (r$contexto != "") {
            # el contexto de amenaza debe estar cerca (150 caracteres) del
            # vínculo, no en otra parte del mensaje
            vent <- substring(x[i], pmax(1L, ini - 150L), ini + len + 150L)
            ctx <- Reduce(`|`,
                lapply(R$contexto[strsplit(r$contexto, "+", fixed = TRUE)[[1]]],
                    function(p) grepl(paste0("(*UCP)", p), vent,
                        perl = TRUE)))
            ok <- ok & ctx
        }
        if (any(ok)) out[[length(out) + 1L]] <- data.frame(i = i[ok],
            regla = r$id, tipo = r$tipo, ini = ini[ok], fin = ini[ok] +
            len[ok] - 1L)
    }
    if (!length(out)) return(data.frame(i = integer(), regla = character(),
        tipo = character(), ini = integer(), fin = integer()))
    do.call(rbind, out)
}

# Texto con cada dato personal sustituido por «[dato personal retirado]»
.sin_datos_personales <- function(x, R = .bl_dp_reglas(), h = NULL) {
    if (!length(x)) return(x)
    if (is.null(h)) h <- .bl_dp_hallazgos(x, R)
    y <- x
    for (i in unique(h$i)) {
        hh <- h[h$i == i, ]
        hh <- hh[order(hh$ini, -hh$fin), ]
        # une tramos solapados
        ini <- hh$ini[1]
        fin <- hh$fin[1]
        tr <- list()
        for (k in seq_len(nrow(hh))[-1]) {
            if (hh$ini[k] <= fin + 1L) fin <- max(fin, hh$fin[k]) else {
                tr[[length(tr) + 1L]] <- c(ini, fin)
                ini <- hh$ini[k]
                fin <- hh$fin[k] }
        }
        tr[[length(tr) + 1L]] <- c(ini, fin)
        t <- x[i]
        res <- ""
        pos <- 1L
        for (z in tr) {
            res <- paste0(res, substr(t, pos, z[1] - 1L), .BL_DP_MARCA)
            pos <- z[2] + 1L }
        y[i] <- paste0(res, substring(t, pos))
    }
    y
}
