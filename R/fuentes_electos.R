# Cruce de fuentes oficiales en bloque (ya archivadas con sha256) con los
# candidatos de 2026 (web/datos/candidatos.json). Sin red.
# Regla regla:fuentes-electos-v1: nombre completo idéntico (sin tildes ni
# mayúsculas), con 3 palabras o más y (misma familia política o provincia
# coherente); con 2 palabras, las dos cosas. Lo demás es «posible» (no se
# publica), y si el nombre es de los más frecuentes, también.
# Modos: madrid (concejales históricos del Ayuntamiento) y bop (candidaturas
# municipales de 2023 en los boletines provinciales).
# Salida: fuentes/FUENTES/electos/hallazgos_electos.csv (se reescribe por
# modo). fuentes_electos_cargar() lo vuelca en persona_fuente; es reaplicable
# porque borra antes sus propias filas. Deshacer:
#   DELETE FROM persona_fuente WHERE creado_por = 'regla:fuentes-electos-v1'
# Lo llama procesos/30_analizar/fuentes_electos.R.

.fe_salida <- "fuentes/FUENTES/electos/hallazgos_electos.csv"
.fe_cols <- c("modo", "persona_ref", "nombre", "nombre_fuente", "tipo", "url",
              "origen", "cargo", "institucion", "desde", "hasta", "estado",
              "motivo", "captura", "archivo", "sha256")

# minúsculas, sin tildes ni signos (como la normalización de candidatos.json)
.fe_norm <- function(x) {
    x <- stringi::stri_trans_nfkd(stringi::stri_trans_tolower(x))
    x <- gsub("[^\x01-\x7F]", "", x, perl = TRUE)
    trimws(gsub("[^a-z0-9]+", " ", x, perl = TRUE))
}

# candidatos, índice por nombre normalizado y apellidos más frecuentes
.fe_candidatos <- function(raiz) {
    P <- jsonlite::read_json(file.path(raiz, "web/datos/candidatos.json"),
                             simplifyVector = FALSE)$personas
    nn <- vapply(P, function(p) p$nombre_norm, "")
    pal <- strsplit(nn, " ", fixed = TRUE)
    ap <- unlist(lapply(pal, function(w) if (length(w) >= 3) utils::tail(w, 2)))
    u <- unique(ap)
    n <- tabulate(match(ap, u), length(u))
    frec <- u[order(-n, seq_along(u))][seq_len(min(60, length(u)))]
    list(P = P, nn = nn, por = split(seq_along(P), factor(nn, unique(nn))),
         frec = frec)
}

.fe_juzgar <- function(C, i, familia = NULL, provincias = character()) {
    p <- C$P[[i]]
    w <- strsplit(p$nombre_norm, " ", fixed = TRUE)[[1]]
    cs <- Filter(function(x) identical(x$eleccion, "2026"), p$candidaturas)
    mf <- !is.null(familia) &&
        any(vapply(cs, function(x) identical(x$familia, familia), NA))
    alias <- c("la coruna" = "a coruna", "vizcaya" = "bizkaia",
               "guipuzcoa" = "gipuzkoa")
    pv <- .fe_norm(provincias)
    pv <- ifelse(pv %in% names(alias), alias[pv], pv)
    mp <- length(provincias) > 0 &&
        any(.fe_norm(vapply(cs, function(x) x$provincia, "")) %in% pv)
    ok <- if (length(w) >= 3) mf || mp else mf && mp
    frecuente <- length(w) >= 3 && all(utils::tail(w, 2) %in% C$frec)
    if (ok && frecuente && !(mf && mp)) return(c("posible", "nombre frecuente"))
    mot <- paste(c("familia", "provincia")[c(mf, mp)], collapse = "+")
    c(if (ok) "regla" else "posible", if (nzchar(mot)) mot else "solo nombre")
}

.fe_ref <- function(p) {
    v <- p$verdad_id
    if (is.null(v) || !nzchar(v)) p$id else v
}

.fe_madrid <- function(C, raiz) {
    arch <- file.path("fuentes/FUENTES/abiertos/madrid",
                      "concejales_historico_2026-10-09.csv")
    f <- file.path(raiz, arch)
    h <- .sha256_archivo(f)
    url <- "https://datos.madrid.es/dataset/300184-0-concejales-historico"
    fam <- c(PP = "PP", PSOE = "PSOE", VOX = "Vox",
             MM = "Espacio Podemos-Sumar", AM = "Espacio Podemos-Sumar",
             IU = "PCE e IU", PCE = "PCE e IU")
    x <- utils::read.csv(f, sep = ";", colClasses = "character",
                         encoding = "UTF-8", fileEncoding = "UTF-8-BOM",
                         check.names = FALSE)
    nom <- trimws(paste(trimws(x$Nombre), trimws(x$Apellidos)))
    k <- .fe_norm(nom)
    fecha <- function(v) {
        m <- regmatches(v, regexec("^(\\d\\d)/(\\d\\d)/(\\d{4})", v))
        vapply(m, function(z) if (length(z)) paste(z[4], z[3], z[2],
                                                   sep = "-") else "", "")
    }
    out <- list()
    for (kk in unique(k)) {
        ps <- C$por[[kk]]
        if (is.null(ps)) next
        i <- ps[1]
        p <- C$P[[i]]
        r <- x[k == kk, , drop = FALSE]
        grupos <- unique(trimws(sub(" .*$", "",
                                    r[["Grupo municipal/Lista electoral"]])))
        f1 <- names(fam)[names(fam) %in% grupos][1]
        j <- .fe_juzgar(C, i, if (is.na(f1)) NULL else unname(fam[f1]),
                        "Madrid")
        pos <- sort(Filter(nzchar, fecha(r[["Fecha de posesión"]])))
        ces <- sort(Filter(nzchar, fecha(r[["Fecha de cese"]])))
        activo <- any(startsWith(r$Corporación, "Corporación 2023") &
                          !nzchar(trimws(r[["Fecha de cese"]])))
        corp <- paste(sort(unique(sub("Corporación ", "", r$Corporación,
                                      fixed = TRUE))), collapse = ", ")
        out[[length(out) + 1]] <- list(
            modo = "madrid", persona_ref = .fe_ref(p), nombre = p$nombre,
            nombre_fuente = nom[k == kk][1], tipo = "perfil_oficial",
            url = url, origen = "abiertos:madrid:300184",
            cargo = paste0("Concejal/a (", corp, ")"),
            institucion = "Ayuntamiento de Madrid",
            desde = if (length(pos)) pos[1] else "",
            hasta = if (activo) "" else if (length(ces)) utils::tail(ces, 1)
                    else "",
            estado = j[1], motivo = j[2], captura = "2026-11-10",
            archivo = arch, sha256 = h
        )
    }
    out
}

.fe_bop <- function(C, raiz) {
    man <- utils::read.csv(
        file.path(raiz, "fuentes/FUENTES/mir_locales/pdfs_manifiesto.csv"),
        colClasses = "character", encoding = "UTF-8"
    )
    man <- man[man$estado == "ok" & nzchar(man$archivo), ]
    claves <- names(C$por)
    claves <- claves[lengths(strsplit(claves, " ", fixed = TRUE)) >= 3]
    buscadas <- paste0(" ", claves, " ")
    # para cada nombre de 3 palabras o más: ¿aparece como cadena completa,
    # con palabras enteras, en el texto del boletín?
    hits <- list()
    for (m in seq_len(nrow(man))) {
        # como en Python: un PDF que pdftotext no lee del todo no para el cruce
        t <- suppressWarnings(system2(
            "pdftotext", c("-layout", shQuote(file.path(raiz, man$archivo[m])),
                           "-"), stdout = TRUE, stderr = FALSE
        ))
        tt <- paste0(" ", .fe_norm(paste(t, collapse = "\n")), " ")
        for (kk in claves[stringi::stri_detect_fixed(tt, buscadas)]) {
            hits[[kk]] <- c(hits[[kk]], m)
        }
    }
    out <- list()
    for (kk in names(hits)) {
        i <- C$por[[kk]][1]
        p <- C$P[[i]]
        ms <- hits[[kk]]
        provs <- unique(gsub("_", " ", man$provincia[ms], fixed = TRUE))
        j <- .fe_juzgar(C, i, NULL, provs)
        # sin familia en el boletín: «regla» solo si la provincia coincide y el
        # nombre sale en un único boletín-provincia
        est <- if (j[1] == "regla" && length(provs) == 1) "regla" else "posible"
        mot <- if (length(provs) > 1) {
            paste0(j[2], ";varias provincias")
        } else {
            j[2]
        }
        for (m in utils::head(ms, 3)) {
            out[[length(out) + 1]] <- list(
                modo = "bop", persona_ref = .fe_ref(p), nombre = p$nombre,
                nombre_fuente = p$nombre, tipo = "boletin", url = man$url[m],
                origen = paste0("mir_locales2023:", man$provincia[m]),
                cargo = "Candidato/a municipal 2023 (candidatura proclamada)",
                institucion = paste("BOP", gsub("_", " ", man$provincia[m],
                                                fixed = TRUE)),
                desde = "2023-05-28", hasta = "2023-05-28", estado = est,
                motivo = mot, captura = "2026-11-10",
                archivo = man$archivo[m], sha256 = man$sha256[m]
            )
        }
    }
    out
}

#' Cruza una fuente en bloque con los candidatos y reescribe sus filas en
#' hallazgos_electos.csv
#' @param modo "madrid" o "bop".
fuentes_electos <- function(modo = c("madrid", "bop"), raiz = ".") {
    modo <- match.arg(modo)
    C <- .fe_candidatos(raiz)
    filas <- if (modo == "madrid") .fe_madrid(C, raiz) else .fe_bop(C, raiz)
    nuevas <- do.call(rbind, lapply(filas, as.data.frame))
    if (is.null(nuevas)) {
        nuevas <- as.data.frame(stats::setNames(
            replicate(length(.fe_cols), character(), simplify = FALSE),
            .fe_cols))
    }
    salida <- file.path(raiz, .fe_salida)
    previo <- if (file.exists(salida)) {
        x <- utils::read.csv(salida, colClasses = "character",
                             encoding = "UTF-8", na.strings = character())
        x[x$modo != modo, .fe_cols, drop = FALSE]
    }
    utils::write.csv(rbind(previo, nuevas[, .fe_cols, drop = FALSE]), salida,
                     row.names = FALSE, fileEncoding = "UTF-8")
    message(modo, " ", nrow(nuevas), " filas (",
            paste(names(table(nuevas$estado)), table(nuevas$estado),
                  sep = ": ", collapse = ", "),
            "), personas ", length(unique(nuevas$persona_ref)), ", con ficha ",
            length(unique(grep("^ent_", nuevas$persona_ref, value = TRUE))))
    invisible(nuevas)
}

#' Vuelca hallazgos_electos.csv en persona_fuente (borra antes sus filas)
fuentes_electos_cargar <- function(raiz = ".",
                                   db = file.path(raiz, "data/realidad.sqlite"),
                                   regla = "regla:fuentes-electos-v1") {
    x <- utils::read.csv(file.path(raiz, .fe_salida), colClasses = "character",
                         encoding = "UTF-8", na.strings = character())
    nulo <- function(v) ifelse(nzchar(v), v, NA_character_)
    con <- db_conectar(db)
    on.exit(DBI::dbDisconnect(con))
    DBI::dbExecute(con, "PRAGMA busy_timeout = 300000")
    DBI::dbWithTransaction(con, {
        DBI::dbExecute(con, "DELETE FROM persona_fuente WHERE creado_por = ?",
                       params = list(regla))
        DBI::dbExecute(con, paste(
            "INSERT OR IGNORE INTO persona_fuente (persona_ref, nombre, tipo,",
            "url, origen, regla, estado, cargo, institucion, desde, hasta,",
            "captura, archivo, sha256, creado_por)",
            "VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
        ), params = list(
            x$persona_ref, x$nombre, x$tipo, x$url, x$origen,
            rep(regla, nrow(x)), x$estado, x$cargo, x$institucion,
            nulo(x$desde), nulo(x$hasta), x$captura, x$archivo, x$sha256,
            rep(regla, nrow(x))
        ))
    })
    print(DBI::dbGetQuery(con, paste(
        "SELECT estado, tipo, count(*) AS n, count(DISTINCT persona_ref) AS",
        "personas FROM persona_fuente WHERE creado_por = ? GROUP BY 1, 2"
    ), params = list(regla)))
    invisible(nrow(x))
}
