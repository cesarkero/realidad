# =============================================================================
# contraste_incremental.R — contrastes que solo evalúan lo nuevo o cambiado
#
# Las tres reglas más lentas del posproceso (padrón ampliado, EPA territorial,
# afiliación por provincia) reseteaban todo lo que habían contrastado
# y lo volvían a evaluar en cada pasada (~30 al día). Ahora guardan un registro
# por regla en data/cache/contrastes/<regla>.rds:
#   codigo huella del código de la regla (su función y las auxiliares
#   .lo_/.et_/.cd_/.mk_/tolerancia_) y de la versión
#   serie huella de los datos oficiales usados (sha256 de los archivos
#   archivados)
#   dia último día en que se miró la serie (una vez al día basta: el archivo se
#   descarga una vez al día)
#   filas por afirmación: huella de su entrada (texto, emisión, lugar del acto)
#   y si la regla la dejó escrita
# Se evalúa solo: afirmaciones sin registro, con entrada distinta (texto,
# emisión o lugar cambiados) o cuyo estado ya no es el que dejó la regla.
# Se evalúa todo (como antes) si cambia el código, la versión o algún archivo
# oficial de la serie, o si no hay registro. Borrar el archivo del
# registro obliga a una pasada completa. Si no hay nada que evaluar y hoy ya se
# miró la serie, la función sale sin leer ni descargar nada.
# Modo seco (options(realidad.cd_seco = TRUE)): no usa ni escribe registro.
# =============================================================================

.ci_dir <- function() getOption("realidad.ci_dir",
    file.path(.raiz(), "data/cache/contrastes"))
.ci_ruta <- function(regla) file.path(.ci_dir(),
    paste0(gsub("[^A-Za-z0-9._-]+", "_", regla), ".rds"))

# Huella del código: la función principal y las auxiliares con prefijo de la
# familia de contrastes
.ci_codigo <- function(fn, version) {
    ns <- environment(fn)
    nm <- ls(ns, all.names = TRUE,
        pattern = paste0("^(\\.lo_|\\.LO_|\\.et_|\\.ET_|\\.cd_|\\.CD_|\\.MK_|",
            "\\.mk_|tolerancia_)"))
    digest::digest(c(version, deparse(fn),
        unlist(lapply(sort(nm), function(z) c(z, deparse(get(z, ns)))))),
        algo = "xxhash64")
}

# Clave del lugar del acto de cada pieza (misma fuente que .lo_lugares:
# campana.json y título del mitin), sin necesitar el padrón
.ci_lugares_clave <- function(con) {
    out <- list()
    f <- file.path(.raiz(), "web/datos/hechos/campana.json")
    if (file.exists(f)) {
        j <- jsonlite::fromJSON(f, simplifyVector = FALSE)
        for (m in j$mitines) out[[m$id]] <- paste(m$coord$municipio %||%
            m$lugar %||% "", m$provincia %||% "", sep = "|")
    }
    p <- DBI::dbGetQuery(con,
        "SELECT id, titulo FROM pieza WHERE tipo_pieza = 'mitin'")
    for (i in seq_len(nrow(p))) out[[p$id[i]]] <- paste(out[[p$id[i]]] %||% "",
        p$titulo[i], sep = "#")
    function(pieza) {
        z <- if (is.na(pieza)) NULL else out[[pieza]]
        z %||% ""
    }
}

.ci_fila_huella <- function(literal, emision, pieza, clave_lugar)
    vapply(seq_along(literal),
        function(i) digest::digest(paste(literal[i], emision[i],
            clave_lugar(pieza[i]), sep = "␟"), algo = "xxhash64"), "")

.ci_leer <- function(regla) {
    f <- .ci_ruta(regla)
    if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL)
}
.ci_guardar <- function(regla, reg) {
    dir.create(.ci_dir(), recursive = TRUE, showWarnings = FALSE)
    tmp <- paste0(.ci_ruta(regla), ".tmp")
    saveRDS(reg, tmp)
    file.rename(tmp, .ci_ruta(regla))
}

# Plan de la pasada. `a`: data.frame con id, literal, emision, pieza,
# contrastado_por (candidatas y las ya escritas por esta regla, ya filtradas).
# Devuelve list(a = filas a evaluar (NULL si todo está al día y no hace falta
# mirar la serie), completa, reg, h, nuevo).
.ci_plan <- function(con, a, autor, regla, fn, version, clave_lugar) {
    if (isTRUE(getOption("realidad.cd_seco", FALSE))) return(list(a = a,
        completa = TRUE, seco = TRUE))
    a$h <- .ci_fila_huella(a$literal, a$emision, a$pieza, clave_lugar)
    a$propia <- !is.na(a$contrastado_por) & a$contrastado_por == autor
    cod <- .ci_codigo(fn, version)
    reg <- .ci_leer(regla)
    if (is.null(reg) ||
        !identical(reg$codigo, cod)) return(list(a = a, completa = TRUE, h = a,
            cod = cod,
            motivo = if (is.null(reg)) "sin registro" else paste0("cambia el ",
                "código o la versión")))
    f <- reg$filas
    i <- match(a$id, f$id)
    al_dia <- !is.na(i) & f$h[i] == a$h & f$escrita[i] == a$propia
    list(
        a = a[!al_dia, , drop = FALSE], completa = FALSE, reg = reg, h = a,
        cod = cod, al_dia = a$id[al_dia],
        mirar_serie = !identical(reg$dia, as.character(Sys.Date())) ||
        any(!al_dia)
    )
}

# Prepara la pasada: resetea lo que toca y devuelve las filas a evaluar, o NULL
# si no hay nada que hacer.
# `serie_huella`: función sin argumentos que carga la serie (descarga si hace
# falta) y devuelve su huella; se llama solo cuando hay que mirarla.
.ci_empezar <- function(con, autor, p, serie_huella) {
    if (isTRUE(p$seco)) {
        sh <- serie_huella()
        .cd_reset(con, autor)
        attr(p$a, "serie") <- sh
        return(p$a)
    }
    if (!p$completa && !p$mirar_serie) {
        message("Contraste incremental ", autor, ": sin novedades")
        return(NULL)
    }
    sh <- serie_huella()
    if (is.null(sh)) {
        message("Contraste incremental ", autor,
            ": serie no disponible, no se toca nada")
        return(NULL)
    }
    if (!p$completa && !identical(p$reg$serie, sh)) {
        p$completa <- TRUE
        p$motivo <- "archivo oficial nuevo"
    }
    if (p$completa) {
        message("Contraste incremental ", autor, ": pasada completa (",
            p$motivo %||% "archivo oficial nuevo", ")")
        .cd_reset(con, autor)
        p$a <- p$h
    } else {
        propias <- DBI::dbGetQuery(con,
            paste0("SELECT id FROM afirmacion WHERE contrastado_por = ? AND ",
                "verificado_por IS NULL"), params = list(autor))$id
        # escritas por la regla que ya no están al día: se vuelven a evaluar
        reset <- setdiff(propias, p$al_dia)
        for (ch in split(reset, ceiling(seq_along(reset) / 500)))
            DBI::dbExecute(con, sprintf(
                paste0("UPDATE afirmacion SET estado = 'pendiente', ",
                    "documento_id = NULL, nota_contraste = NULL, ",
                    "contrastado_por = NULL WHERE contrastado_por = ? AND ",
                    "verificado_por IS NULL AND id IN (%s)"),
                paste(sprintf("'%s'", gsub("'", "", ch)), collapse = ",")
            ), params = list(autor))
        message(sprintf(paste0("Contraste incremental %s: %d por evaluar de ",
            "%d (resto al día)"), autor, nrow(p$a), nrow(p$h)))
    }
    attr(p$a, "serie") <- sh
    p$a
}

# Guarda el registro al acabar: lo que ya estaba al día más lo evaluado ahora
# (con si la regla lo dejó escrito)
.ci_cerrar <- function(con, autor, regla, p, a_ev, sh) {
    if (isTRUE(p$seco)) return(invisible())
    propias <- DBI::dbGetQuery(con,
        paste0("SELECT id FROM afirmacion WHERE contrastado_por = ? AND ",
            "verificado_por IS NULL"), params = list(autor))$id
    todo <- p$h[, c("id", "h")]
    todo$escrita <- todo$id %in% propias
    .ci_guardar(regla,
        list(codigo = p$cod, serie = sh, dia = as.character(Sys.Date()),
            filas = todo))
}

# sha256 de los documentos archivados (huella de los datos oficiales usados)
.ci_sha <- function(con, docs) {
    docs <- unique(as.character(docs[!is.na(docs)]))
    s <- DBI::dbGetQuery(con,
        sprintf(paste0("SELECT d.id, f.sha256 FROM acervo_documento d JOIN ",
            "fuente f ON f.id = d.fuente_id WHERE d.id IN (%s)"),
            paste(sprintf("'%s'", gsub("'", "", docs)), collapse = ",")))
    paste(sort(s$sha256), collapse = ",")
}
