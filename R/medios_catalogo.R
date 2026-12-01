# Catálogo y fichas de medios (Activos, METAPOLÍTICA).
# Reglas: modelo/medios/fichas.csv (id estable, alias, grupo, web,
# logo, tdm). Autoría: regla:medios-v1. Lee lo ya exportado (tertulias.json,
# opinion.json, hechos/indice.json, botlab/menciones/) y escribe
# datos/medios.json. Llamar después de tertulias_exportar() y
# opinion_exportar().

.med_norm <- function(x) {
    x <- iconv(x, to = "ASCII//TRANSLIT")
    x <- tolower(gsub("[^A-Za-z0-9]+", "", x)); x[is.na(x)] <- ""; x
}

#' Exporta el catálogo de medios (web/datos/medios.json)
#' @export
medios_exportar <- function(dir = "web/datos") {
    raiz <- .raiz()
    fi <- utils::read.csv(file.path(raiz, "modelo", "medios", "fichas.csv"),
                          colClasses = "character", encoding = "UTF-8")
    lg <- utils::read.csv(file.path(raiz, "modelo", "medios", "logos.csv"),
                          colClasses = "character", encoding = "UTF-8")
    # copia propia, sin cookies (R/fotos_commons.R)
    lg$logo_url <- .foto_local(lg$logo_url, pagina = lg$logo_pagina)
    tdm <- .tdm()   # decisión por medio (R/hechos.R)
    leer <- function(f) { r <- file.path(dir, f)
                          if (file.exists(r)) jsonlite::read_json(r,
                          simplifyVector = TRUE) else NULL }
    te <- leer("tertulias.json"); op <- leer("opinion.json")
    hx <- leer("hechos/indice.json")
    cv <- utils::read.csv(file.path(raiz, "modelo", "medios", "canales.csv"),
                          colClasses = "character", encoding = "UTF-8")
    # menciones en SOCIAL-LAB: nombre de medio -> n
    mf <- list.files(file.path(dir, "botlab", "menciones", "e"),
                     full.names = TRUE)
    men <- list()
    for (f in mf) { m <- tryCatch(jsonlite::read_json(f,
        simplifyVector = TRUE)$medios, error = function(e) NULL)
        if (length(m) &&
            is.data.frame(m)) for (i in seq_len(nrow(m)))
            men[[m$nombre[i]]] <- (men[[m$nombre[i]]] %||% 0) + m$n[i] }
    men_n <- function(al) { k <- names(men); if (!length(k)) return(0L)
                            as.integer(sum(unlist(men[k %in% al])) ) }
    cn <- if (!is.null(hx)) hx$canales else NULL
    cn_base <- if (!is.null(cn)) sub(" · (web|actos de campaña)$", "",
                                     cn$nombre) else character()
    medios <- lapply(seq_len(nrow(fi)), function(i) {
        f <- fi[i, ]
        al <- unique(c(f$nombre, strsplit(f$alias, "|", fixed = TRUE)[[1]]))
        lgf <- lg[lg$medio == f$logo & nzchar(f$logo), ]
        # DICEN: canales del catálogo que son de este medio
        sel <- integer()
        if (length(cn_base)) {
            par <- sub("^.*\\(([^()]+)\\)$", "\\1", cn_base)
            par[par == cn_base] <- NA
            sel <- which(cn_base %in% al | par %in% al |
                         (!is.na(cn$medio) & cn$medio %in% al) |
                         (nzchar(f$canales_re) & grepl(f$canales_re, cn_base)))
        }
        cs <- if (length(sel)) cn[sel, ] else NULL
        es_tdm <- nzchar(f$tdm); tr <- tdm[tdm$medio == f$tdm, ]
        dec <- if (es_tdm && nrow(tr)) tr$nivel[1] else "todo"
        estado <- if (dec %in% c("retirar",
                                 "oculto")) "sin_analisis" else "analizado"
        # se analiza, no se muestra (sin recuentos)
        sin_mostrar <- dec == "oculto"
        motivo <- NULL
        # afirmaciones y enlace, sin transcripción; con sus
        # recuentos
        solo_citas <- dec == "solo_citas"
        if (solo_citas)
            motivo <- "Solo citas: falta autorización para la transcripción."
        else if (sin_mostrar)
            motivo <-
            "Analizado, pero sin mostrar: falta autorización escrita del medio."
        else if (estado == "sin_analisis") motivo <- if (!f$id %in% c("eitb",
            "crtvg"))
            paste0("Reserva expresa de minería de textos y datos (art. 67.3 ",
                   "del RDL 24/2021): este proyecto la respeta y no analiza ",
                   "sus emisiones.")
            else paste0("Sus condiciones de uso no permiten analizar sus ",
                        "contenidos sin autorización: solo catalogado.")
        op_p <- if (!is.null(op)) op$piezas[op$piezas$medio %in% al, ] else NULL
        tt <- if (!is.null(te)) te$medios[te$medios$medio %in% al, ] else NULL
        n_prog <- if (!is.null(cs)) sum(cs$plataforma %in% c("web",
            "podcast")) else 0L
        c(list(id = f$id, nombre = f$nombre, tipo = f$tipo, alias = as.list(al),
               grupo = if (nzchar(f$grupo)) f$grupo else NULL,
                   grupo_fuente = if (nzchar(f$grupo)) f$grupo_fuente else NULL,
               web = if (nzchar(f$web)) f$web else NULL,
               logo_url = if (nrow(lgf)) lgf$logo_url[1] else NULL,
                   logo_pagina = if (nrow(lgf)) lgf$logo_pagina[1] else NULL,
               estado = estado, motivo = motivo,
                   solo_citas = if (solo_citas) TRUE,
                   comprobado = if (es_tdm &&
                                    nrow(tr)) tr$comprobado[1] else NULL,
               tertulia = if (!is.null(tt) && nrow(tt)) tt$medio[1] else NULL),
          if (estado == "analizado") list(
              opinion = if (!is.null(op_p) &&
                            nrow(op_p)) list(nombre = op_p$medio[1],
                                             piezas = nrow(op_p), firmas =
                                 length(unique(op_p$autor[!op_p$institucional &
                                     !is.na(op_p$autor)]))) else NULL,
              tertulias = if (!is.null(tt) &&
                              nrow(tt))
                              list(contertulios = sum(tt$contertulios),
                                   vinculados = sum(tt$vinculados %||%
                                                    tt$parlamentarios),
                                   programas = sum(tt$programas)) else NULL,
              dicen = if (!is.null(cs)) list(programas = n_prog,
                                             canales_youtube =
                                             sum(cs$plataforma == "youtube"),
                                             cuentas = sum(cs$plataforma %in%
                                             c("x", "bluesky"))) else NULL,
              menciones = men_n(al)) else list(dicen = if (!is.null(cs) &&
                  !sin_mostrar) list(canales_retirados = nrow(cs)) else NULL,
                                               sin_mostrar = if (sin_mostrar)
                                               TRUE))
    })
    # tabla de equivalencias nombre/alias -> id (normalizada) para que otros
    # espacios enlacen
    eq <- list()
    for (m in medios) for (a in m$alias) eq[[.med_norm(a)]] <- m$id
    # otros medios del catálogo de canales (sin ficha propia todavía)
    usados <- unique(.med_norm(unlist(lapply(medios, function(m) m$alias))))
    ot <- cv[cv$ente_tipo == "medio" & cv$estado == "activo" &
             !(.med_norm(cv$ente) %in% usados), ]
    otros <- lapply(split(ot, ot$ente),
                    function(d) list(nombre = d$ente[1],
                                     plataformas =
                                     as.list(sort(unique(d$plataforma)))))
    out <- list(generado = .ahora(), autor = "regla:medios-v1", medios = medios,
                equivalencias = eq, otros = unname(otros))
    jsonlite::write_json(out, file.path(dir, "medios.json"), auto_unbox = TRUE,
                         null = "null", na = "null", pretty = FALSE)
    invisible(out)
}
