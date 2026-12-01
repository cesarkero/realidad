# Marcas de candidatura (regla:listas-marcas-v1, asistente:claude,
# sin verificar). Une, por candidatura proclamada en el BOE/BOA, tres cosas que
# el BOE da por separado:
#   denominación, siglas (o integrantes) y familia. Reglas editables en
#   modelo/listas/:
#   marcas_reglas.csv (patrón sobre la denominación -> marca y familia) y
#   siglas_integrantes.csv (token de las siglas -> partido y familia de
#   familias.csv).
# El BOE no lista los partidos que integran una marca salvo en el paréntesis; no
# se infiere nada más.

.lm_norm <- function(x) {
    x <- gsub("[\u00ba\u00aa\u00b0]", "", gsub("\\[(.*)\\]\\s*$", "(\\1)", x))
    toupper(iconv(x, "UTF-8", "ASCII//TRANSLIT"))
}

# Nombre legible de la marca cuando no hay regla: sin las siglas finales y en
# título si venía en mayúsculas
.lm_titulo <- function(x) {
    x <- trimws(sub("\\s*\\((?:[^()]|\\([^()]*\\))*\\)\\s*$", "",
        gsub("\\[(.*)\\]\\s*$", "(\\1)", x), perl = TRUE))
    vapply(x, function(s) {
        if (s != toupper(s)) return(s)
        part <- c("de", "del", "la", "las", "los", "el", "y", "e", "i", "per",
            "amb", "en", "con", "para", "por", "a", "al", "dels", "d")
        w <- strsplit(tolower(s), "(?<=[ -])", perl = TRUE)[[1]]
        w <- vapply(seq_along(w),
            function(j) { k <- trimws(w[j], whitespace = "[ -]")
                if (j > 1 && k %in%
                    part) w[j] else paste0(toupper(substring(w[j], 1, 1)),
                    substring(w[j], 2)) }, "")
        paste(w, collapse = "")
    }, "", USE.NAMES = FALSE)
}

.lm_reglas <- function(dir_modelo = "modelo/listas") {
    r <- utils::read.csv(file.path(dir_modelo, "marcas_reglas.csv"),
        stringsAsFactors = FALSE, na.strings = character(), encoding = "UTF-8")
    t <- utils::read.csv(file.path(dir_modelo, "siglas_integrantes.csv"),
        stringsAsFactors = FALSE, na.strings = character(), encoding = "UTF-8")
    t$k <- .lm_norm(t$token)
    t <- t[order(-nchar(t$k)), ]
    list(r = r, t = t)
}

# Una fila por candidatura (texto literal del BOE). Devuelve data.frame con
# marca, familia_listas, familias_modelo (separadas por «|», la primera es la
# principal), partidos y sin_identificar.
.lm_marca <- function(cand, fam_modelo, R = .lm_reglas()) {
    cand <- gsub("\\[(.*)\\]\\s*$", "(\\1)", cand)
    sg <- .listas_sigla(cand)
    nm <- .lm_norm(cand)
    leg <- .listas_familias(cand, fam_modelo)
    res <- lapply(seq_along(cand), function(i) {
        r <- R$r[vapply(R$r$patron, function(p) grepl(p, nm[i], perl = TRUE),
            NA), , drop = FALSE]
        r <- if (nrow(r)) r[1, ] else NULL
        txt <- gsub("[()]", " ", .lm_norm(if (!is.na(sg[i])) sg[i] else ""))
        part <- character()
        fams <- character()
        resto <- paste0(" ", txt, " ")
        if (nzchar(txt) &&
            !(!is.null(r) &&
                (r$familias_modelo == "-" || r$marca %in%
                    c("Podemos")))) for (k in seq_len(nrow(R$t))) {
            kk <- gsub("([.+*?()\\[\\]])", "\\\\\\1", R$t$k[k])
            pat <- paste0("(?<![A-Z0-9])", kk, "(?![A-Z0-9])")
            if (grepl(pat, resto, perl = TRUE)) {
                part <- c(part, R$t$partido[k])
                if (nzchar(R$t$familia_modelo[k])) fams <- c(fams,
                    R$t$familia_modelo[k])
                resto <- gsub(pat, " - ", resto, perl = TRUE)
            }
        }
        sin <- trimws(strsplit(gsub("[-,/ ]+", " ", resto), " ",
            fixed = TRUE)[[1]])
        sin <- sin[nzchar(sin)]
        # una sola sigla: no hay integrantes que identificar
        if (!grepl("[-,/]", txt) ||
            (!is.null(r) && r$marca == "Podemos")) sin <- character()
        if (!is.null(r)) {
            base <- if (r$familias_modelo ==
                "-") character() else c(strsplit(r$familias_modelo, "|",
                fixed = TRUE)[[1]], fams)
            marca <- r$marca
            nota <- r$nota
            fl <- r$familia_listas
        } else {
            base <- c(strsplit(leg[i], "|", fixed = TRUE)[[1]], fams)
            marca <- NA_character_
            nota <- ""
            fl <- ""
        }
        base <- unique(base[nzchar(base)])
        # si hay reglas de integrantes y la de siglas no se parece a un partido
        # único, no son «sin identificar»
        list(marca = marca, familia_listas = fl,
            familias_modelo = paste(base, collapse = "|"),
            partidos = paste(unique(part), collapse = "; "),
            sin_identificar = paste(sin, collapse = " "),
            nota = nota, regla = if (is.null(r)) "legado" else "marcas_reglas")
    })
    d <- do.call(rbind.data.frame, c(res, stringsAsFactors = FALSE))
    # familia principal por defecto: la primera de familias_modelo
    pri <- vapply(strsplit(d$familias_modelo, "|", fixed = TRUE),
        function(v) if (length(v)) v[1] else "", "")
    d$familia_listas <- ifelse(d$familia_listas == "-", "",
        ifelse(nzchar(d$familia_listas), d$familia_listas, pri))
    d$siglas_boe <- sg
    d
}

# Tabla pública: modelo/listas/marcas_2026.csv (candidatura x provincia x
# cámara, solo las de 2026)
listas_marcas_tabla <- function(dir = "fuentes/VINCULOS", web = "web",
    out = "modelo/listas/marcas_2026.csv") {
    fam <- jsonlite::fromJSON(file.path(web, "datos", "familias.json"))
    col <- stats::setNames(fam$color, fam$familia)
    col[["Frente Amplio"]] <- "#c9348a"
    una <- function(f, conv) {
        d <- readRDS(f)
        d <- d[!is.na(d$candidatura), c("junta", "camara", "candidatura")]
        d$convocatoria <- conv
        d$provincia <- .listas_provincia(d$junta)
        unique(d[, c("convocatoria", "camara", "provincia", "candidatura")])
    }
    x <- una(file.path(dir, "BOE", "candidaturas_2026.rds"), "2026")
    fa <- file.path(dir, "BOA", "candidaturas_2026.rds")
    if (file.exists(fa)) x <- rbind(x, una(fa, "aragon-2026"))
    u <- unique(x$candidatura)
    m <- .lm_marca(u, fam)
    m$candidatura <- u
    x <- cbind(x,
        m[match(x$candidatura, u),
            c("siglas_boe", "marca", "familia_listas", "partidos",
                "sin_identificar", "familias_modelo", "nota", "regla")])
    x$marca <- ifelse(is.na(x$marca), .lm_titulo(x$candidatura), x$marca)
    x$color <- unname(col[x$familia_listas])
    x$color[is.na(x$color)] <- ""
    x <- x[order(x$convocatoria, x$camara, x$provincia, x$candidatura), ]
    names(x)[names(x) == "partidos"] <- "partidos_integrantes"
    utils::write.csv(x, out, row.names = FALSE, fileEncoding = "UTF-8", na = "")
    invisible(x)
}
