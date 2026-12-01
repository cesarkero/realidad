# =============================================================================
# hechos_firma.R  —  ¿Ha cambiado algo de lo que alimenta DICEN?
#
# La exportación (hechos_exportar) tardaba ≈8 min cada 15 y casi siempre sacaba
# lo mismo. `hechos_firma()` resume en un hash todo lo que lee; si coincide con
# el de la última exportación completa, `hechos_exportar_si_cambia()` sale en
# unos segundos. La firma vive en data/cache/hechos/firma.rds.
#
#   - Código y reglas: md5 de los R/*.R y modelo/ que alcanza la exportación
#     (`.hx_dep_hash()`, más abajo; ya no todo R/ y todo modelo/).
#   - Ficheros que lee fuera de modelo/ (propuestas del verificador,
#     contrastes en relativo sin su «generado», comentarios de YouTube, marcas
#     e hitos de AHORA, y los de mítines: candidatos, lugares, pasadas).
#   - Base (solo lectura): tablas pequeñas enteras; las grandes (pieza,
#     historial, fuente, transcripcion_segmento), por agregados.
#   - Se exporta igualmente si pasan más de 24 h desde la última pasada
#     forzada (red de seguridad contra una entrada que la firma no vea) o con
#     `completa = TRUE` (`--completa` en exportar_hechos.R; HECHOS_COMPLETO=1
#     además desactiva las cachés de hechos_exportar).
# =============================================================================

.HX_FIRMA_RUTA <- "data/cache/hechos/firma.rds"
.HX_FIRMA_HORAS <- 24

# ficheros sueltos que lee la exportación (rutas relativas a la raíz)
.hx_firma_ficheros <- function() {
    c("data/verificador/propuestas.jsonl",
        list.files("fuentes/REDES/youtube/casos", "comentarios\\.csv$",
            recursive = TRUE, full.names = TRUE))
}

# ficheros grandes y estables (mítines: candidatos, lugares, pasadas del
# modelo local): tamaño y fecha de modificación bastan
.hx_firma_grandes <- function() {
    c("web/datos/candidatos.json",
        list.files("data/contexto", "^pasada_.*\\.jsonl$", full.names = TRUE),
        list.files("fuentes/WIKIDATA", "\\.(tsv|jsonl\\.gz)$",
            recursive = TRUE, full.names = TRUE))
}

.hx_firma_info <- function(f) {
    f <- f[file.exists(f)]
    i <- file.info(f)
    stats::setNames(paste(i$size, format(i$mtime, "%Y%m%d%H%M%OS3")), f)
}

.hx_firma_md5 <- function(f) {
    f <- f[file.exists(f)]
    stats::setNames(unname(tools::md5sum(f)), f)
}

# -----------------------------------------------------------------------------
# Dependencias reales de cada caché
#
# Antes la firma y las cachés de la exportación mezclaban todo R/*.R y todo
# modelo/: cualquier edición de otro espacio las invalidaba. Ahora cada una
# usa solo lo que su código alcanza, derivado solo del propio código:
#   - R: se parsea R/*.R (sin ejecutarlo) y cada definición de primer nivel es
#     un nodo; desde las funciones de partida (`seeds`) se siguen todos los
#     nombres que aparecen (símbolos y textos, por si se llama con
#     do.call/match.fun) hasta que no entra nada nuevo. Archivos = los de los
#     nodos alcanzados (los sueltos de primer nivel de un archivo alcanzado
#     también entran). Es por exceso a propósito: mejor una invalidación de
#     más que servir algo viejo.
#   - modelo/: rutas en los textos de esos nodos ("modelo/…", file.path(…,
#     "modelo", …), y .mitin_leer("x.csv")). Si la ruta es una carpeta, entra
#     entera; si no existe como archivo, los que empiezan por ella.
#   - A mano, en un único sitio: `.HX_LECTORES` (funciones que leen un archivo
#     de una carpeta fija por su nombre) y `.HX_DEPS_A_MANO` (lo que no se ve
#     en el código; vacío hoy). Se comprobó con strace en una pasada completa.
# Los nodos se guardan en data/cache/hechos/deps.rds, con clave el md5 de
# R/*.R: tocar un archivo reparsea (≈2 s); la lista de dependencias no cambia
# si el archivo tocado no está en ella. Si algo falla, se usa todo R/ y todo
# modelo/ (la opción segura).
# -----------------------------------------------------------------------------

.HX_LECTORES <- c(.mitin_leer = "modelo/hechos")
.HX_DEPS_A_MANO <- list(r = character(), modelo = character())
.HX_NODOS_RUTA <- "data/cache/hechos/deps.rds"

# información de un nodo: nombres (símbolos y textos) y rutas de modelo/
.hx_nodo_info <- function(e, nm) {
    sim <- character()
    cad <- character()
    rut <- character()
    lit <- function(a) is.character(a) && length(a) == 1L
    ir <- function(x) {
        if (is.symbol(x)) {
            v <- as.character(x)
            if (nzchar(v)) sim <<- c(sim, v)
            return(invisible())
        }
        if (is.character(x)) {
            cad <<- c(cad, x)
            return(invisible())
        }
        if (!is.call(x) && !is.pairlist(x)) return(invisible())
        if (is.call(x) && is.symbol(x[[1]])) {
            fn <- as.character(x[[1]])
            if (fn == "file.path") {
                a <- as.list(x)[-1]
                es <- vapply(a, lit, TRUE)
                if (any(es)) {
                    i <- which(es)[1]
                    j <- i
                    while (j < length(a) && es[j + 1L]) j <- j + 1L
                    rut <<- c(rut, do.call(file.path, a[i:j]))
                }
            } else if (fn %in% names(.HX_LECTORES) && length(x) > 1L &&
                    lit(x[[2]])) {
                rut <<- c(rut, file.path(.HX_LECTORES[[fn]], x[[2]]))
            }
        }
        if (is.pairlist(x)) sim <<- c(sim, names(x))
        for (i in seq_along(x)) ir(x[[i]])
    }
    ir(e)
    rut <- c(rut, cad)
    rut <- rut[grepl("^modelo(/[^ ]+)?$", rut) & rut != "modelo"]
    if (!is.null(nm) && nm %in% names(.HX_LECTORES)) rut <- character()
    list(nm = if (is.null(nm)) "" else nm, sim = unique(sim),
        cad = unique(cad[nchar(cad) < 80]),
        rut = unique(sub("/+$", "", rut)))
}

.hx_parsear_nodos <- function(fr) {
    n <- list()
    for (f in fr) {
        ex <- tryCatch(parse(f, keep.source = FALSE), error = function(e) NULL)
        if (is.null(ex)) stop("no se puede leer ", f)
        for (e in ex) {
            nm <- NULL
            if (is.call(e) && is.symbol(e[[1]]) && as.character(e[[1]]) %in%
                    c("<-", "=", "<<-") && length(e) >= 3L &&
                    (is.symbol(e[[2]]) || is.character(e[[2]])))
                nm <- as.character(e[[2]])
            z <- .hx_nodo_info(e, nm)
            z$file <- f
            # este archivo solo nombra rutas para buscarlas, no las lee
            if (basename(f) == "hechos_firma.R") z$rut <- character()
            n[[length(n) + 1L]] <- z
        }
    }
    n
}

# nodos de R/*.R; en memoria y en disco, con clave el md5 de los archivos
.hx_nodos <- local({
    memo <- NULL
    function() {
        fr <- sort(list.files("R", "\\.R$", full.names = TRUE))
        clave <- digest::digest(list(fr, unname(tools::md5sum(fr))))
        if (!is.null(memo) && identical(memo$clave, clave)) return(memo$n)
        z <- if (file.exists(.HX_NODOS_RUTA)) tryCatch(
            readRDS(.HX_NODOS_RUTA), error = function(e) NULL)
        if (is.null(z) || !identical(z$clave, clave)) {
            z <- list(clave = clave, n = .hx_parsear_nodos(fr))
            tryCatch({
                dir.create(dirname(.HX_NODOS_RUTA), recursive = TRUE,
                    showWarnings = FALSE)
                tmp <- paste0(.HX_NODOS_RUTA, ".tmp", Sys.getpid())
                saveRDS(z, tmp)
                file.rename(tmp, .HX_NODOS_RUTA)
            }, error = function(e) NULL)
        }
        memo <<- z
        z$n
    }
})

# Archivos de R/ y de modelo/ que alcanzan las funciones `seeds` (sin entrar
# en las de `excluir`). Devuelve list(r, modelo), rutas relativas ordenadas.
.hx_deps <- function(seeds, excluir = character()) {
    n <- .hx_nodos()
    nm <- vapply(n, function(z) z$nm, "")
    fl <- vapply(n, function(z) z$file, "")
    tomado <- rep(FALSE, length(n))
    need <- setdiff(seeds, c(excluir, ""))
    repeat {
        nuevo <- which(!tomado & nm %in% need & !nm %in% excluir)
        arch <- unique(fl[tomado])
        nuevo <- union(nuevo, which(!tomado & nm == "" & fl %in% arch))
        if (!length(nuevo)) break
        tomado[nuevo] <- TRUE
        for (i in nuevo) need <- union(need, c(n[[i]]$sim, n[[i]]$cad))
        need <- setdiff(need, c(excluir, ""))
    }
    rut <- unique(unlist(lapply(n[tomado], function(z) z$rut)))
    todos <- sort(list.files("modelo", recursive = TRUE, full.names = TRUE))
    mod <- unlist(lapply(rut, function(p) {
        if (file.exists(p) && !dir.exists(p)) return(p)
        todos[startsWith(todos, p)]
    }))
    list(r = sort(unique(c(fl[tomado], .HX_DEPS_A_MANO$r))),
        modelo = sort(unique(c(mod, .HX_DEPS_A_MANO$modelo))))
}

# md5 de esas dependencias. R, tal como estaba al cargar el paquete
# (`.HX_R_MD5`, en hechos.R); modelo/, al vuelo. Ante cualquier fallo: todo R/
# y todo modelo/.
.hx_dep_hash <- function(seeds, excluir = character()) {
    d <- tryCatch(.hx_deps(seeds, excluir), error = function(e) NULL)
    if (is.null(d) || !length(d$r)) d <- list(
        r = sort(list.files("R", "\\.R$", full.names = TRUE)),
        modelo = sort(list.files("modelo", recursive = TRUE,
            full.names = TRUE)))
    mr <- vapply(d$r, function(f) if (f %in% names(.HX_R_MD5))
        unname(.HX_R_MD5[f]) else unname(tools::md5sum(f)), "")
    digest::digest(list(d$r, unname(mr), d$modelo,
        unname(tools::md5sum(d$modelo))))
}

# funciones de partida de la exportación entera (fichas, índice y mítines)
.HX_SEMILLAS <- c("hechos_exportar", "hechos_exportar_si_cambia",
    "hechos_firma")

hechos_firma <- function(con, dir = "web/datos/hechos") {
    # contrastes en relativo: sin «generado» (se renueva en cada pasada)
    rel <- tryCatch(relativo_exportar(), error = function(e) list())
    rel <- lapply(rel, function(z) { z$generado <- NULL
        z })
    hoy <- file.path(dirname(dir), "hoy.json")
    hoy <- if (file.exists(hoy)) tryCatch({
        h <- jsonlite::fromJSON(hoy, simplifyVector = FALSE)
        list(h$marcas, h$hitos) }, error = function(e) NULL)
    q <- function(sql) DBI::dbGetQuery(con, sql)
    tablas <- c("afirmacion", "acervo_cita", "acervo_documento",
        "contraste_cifra", "pieza_tramo", "voz_persona",
        "transcripcion", "ente", "ente_vinculo", "ente_identificador",
        "pieza_ente", "afirmacion_grupo", "origen")
    db <- lapply(stats::setNames(tablas, tablas),
        function(t) digest::digest(tryCatch(q(paste("SELECT * FROM", t)),
            error = function(e) NULL)))
    db$canal <- digest::digest(q("SELECT id, plataforma, nombre, url, ente_id,
        propio, comprobado_via, estado FROM canal"))
    db$pieza <- q("SELECT count(*) AS n, max(rowid) AS m, total(length(titulo))
            AS t, total(length(coalesce(descripcion, ''))) AS d,
            total(tipo_pieza = 'mitin') AS mi,
            total(tipo_pieza = 'corte') AS co,
            total(tipo_pieza = 'entrevista') AS en FROM pieza")
    db$pieza_ficha <- digest::digest(q("SELECT p.id, p.titulo, p.descripcion,
            p.tipo_pieza, p.publicado_en, p.duracion_s, p.canal_id, p.url,
            f.sha256, f.fecha_captura, t.id AS tid, t.idioma
        FROM pieza p JOIN fuente f ON f.id = p.fuente_id
        JOIN transcripcion t ON t.fuente_id = f.id ORDER BY p.id"))
    db$historial <- q("SELECT count(*) AS n, max(rowid) AS m FROM historial")
    db$fuente <- q("SELECT count(*) AS n, max(rowid) AS m FROM fuente")
    db$segmentos <- digest::digest(q("SELECT transcripcion_id, count(*) AS n,
            total(length(texto)) AS l, total(length(coalesce(hablante_local,
            ''))) AS h, total(excluido IS NOT NULL) AS e, max(rowid) AS m
        FROM transcripcion_segmento WHERE transcripcion_id IN (SELECT t.id
            FROM transcripcion t WHERE EXISTS (SELECT 1 FROM afirmacion a
                WHERE a.origen_tipo = 'transcripcion' AND a.origen_id >=
                t.id || '#' AND a.origen_id < t.id || '$') OR
                COALESCE(NULLIF(t.idioma, ''), 'es') <> 'es' OR t.id IN
                (SELECT t2.id FROM transcripcion t2 JOIN pieza p ON
                    p.fuente_id = t2.fuente_id WHERE p.tipo_pieza = 'mitin'))
        GROUP BY transcripcion_id"))
    partes <- list(
        deps = .hx_dep_hash(.HX_SEMILLAS),
        ficheros = .hx_firma_md5(.hx_firma_ficheros()),
        grandes = .hx_firma_info(.hx_firma_grandes()),
        relativo = digest::digest(rel), hoy = hoy, db = db,
        salida = file.exists(file.path(dir, "indice.json")))
    # (las partes por separado: si la firma cambia, el mensaje dice cuáles)
    z <- digest::digest(partes)
    attr(z, "partes") <- vapply(c(partes[names(partes) != "db"],
        stats::setNames(db, paste0("db.", names(db)))), digest::digest, "")
    z
}

# Exporta solo si la firma cambió, ha pasado más de un día o se pide completa.
# Devuelve invisible(TRUE) si exportó, FALSE si no hacía falta.
hechos_exportar_si_cambia <- function(con, dir = "web/datos/hechos",
        completa = FALSE, ruta = .HX_FIRMA_RUTA) {
    t0 <- Sys.time()
    completa <- completa || Sys.getenv("HECHOS_COMPLETO") == "1"
    firma <- hechos_firma(con, dir)
    ant <- if (file.exists(ruta)) tryCatch(readRDS(ruta),
        error = function(e) NULL)
    horas <- if (is.null(ant)) Inf else as.numeric(difftime(Sys.time(),
        ant$cuando, units = "hours"))
    motivo <- if (completa) "completa pedida" else if (is.null(ant))
        "sin firma previa" else if (horas >= .HX_FIRMA_HORAS)
        sprintf("firma de hace %.0f h", horas) else if (!identical(ant$firma,
            firma)) "cambió algo" else NA_character_
    if (identical(motivo, "cambió algo")) {
        pa <- attr(firma, "partes")
        pb <- attr(ant$firma, "partes")
        message("HECHOS: cambió: ", paste(if (is.null(pb)) "(sin detalle)"
            else names(pa)[!pa == pb[names(pa)] | is.na(pb[names(pa)])],
            collapse = ", "))
    }
    if (is.na(motivo)) {
        message(sprintf("HECHOS: sin cambios (firma en %.1f s)",
            as.numeric(difftime(Sys.time(), t0, units = "secs"))))
        tryCatch(cat(sprintf("%s total=%.0fs sin cambios (firma)\n",
            format(t0, "%Y-%m-%d %H:%M:%S"),
            as.numeric(difftime(Sys.time(), t0, units = "secs"))),
            file = "data/registros/medios/exportar_hechos.log", append = TRUE),
            error = function(e) NULL)
        return(invisible(FALSE))
    }
    message("HECHOS: se exporta (", motivo, "; firma en ",
        sprintf("%.1f", as.numeric(difftime(Sys.time(), t0, units = "secs"))),
        " s)")
    # pasada forzada (pedida, diaria o la primera): también se rehacen todas
    # las fichas, sin fiarse de su caché (HECHOS_SIN_FICHAS)
    if (motivo != "cambió algo") Sys.setenv(HECHOS_SIN_FICHAS = "1")
    hechos_exportar(con, dir)
    # la firma (tomada ANTES de exportar: si algo cambia durante la pasada, la
    # siguiente lo ve) se guarda al acabar bien; `cuando`, la última pasada
    # forzada (la que cuenta para las 24 h), solo se renueva si lo fue
    firma_cuando <- if (motivo == "cambió algo" &&
        !is.null(ant)) ant$cuando else Sys.time()
    dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
    tmp <- paste0(ruta, ".tmp", Sys.getpid())
    saveRDS(list(firma = firma, cuando = firma_cuando), tmp)
    file.rename(tmp, ruta)
    invisible(TRUE)
}
