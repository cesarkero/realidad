# Aligerado del disco de trabajo (código: asistente:claude). Operación
# privada: va en .gitignore y no entra en el paquete (no usa devtools; solo
# DBI, RSQLite y digest).
#
# Mueve a un disco aparte lo pesado que ya no hace falta en local y deja en
# su sitio un enlace simbólico, para que los procesos sigan encontrando el
# archivo (si el disco no está montado, fallan con «falta el audio» o
# similar, visible). Destino: ALIGERAR_DEST en procesos/local.env.sh (y
# ALIGERAR_MONTAJE, si es un disco que se monta); sin él no se mueve nada.
# Cada lote va a <ALIGERAR_DEST>/<AAAAMMDD-HHMM>_<lote>/ con la misma ruta
# relativa al proyecto y un manifiesto (ruta, bytes, sha256). Solo se borra
# el original tras comprobar el sha256 de la copia.
#
# Uso (desde la raíz del proyecto):
#   Rscript procesos/90_mantener/aligerar.R audio [--dias 3] [--simular]
#       [--si-toca]
#       audio transcrito con voces y fuera de listas pendientes; con
#       --si-toca, solo si el último aligerado de audio tiene 7 días o más
#       (el cron lo intenta cada hora: si el PC estaba apagado el domingo,
#       se hace en cuanto se encienda)
#   Rscript procesos/90_mantener/aligerar.R rutas <dir_o_archivo>... \
#       [--simular]
#       directorios enteros (un enlace por directorio)
# Deshacer un lote:
#   Rscript procesos/90_mantener/aligerar.R traer <dir_del_lote>
#       copia de vuelta, comprueba sha256 y quita el enlace
#
# Con source() solo define las funciones (para probarlas).

ARG <- grep("^--file=", commandArgs(FALSE), value = TRUE)[1]
# con source() desde la raíz del proyecto no hay --file
RAIZ <- if (is.na(ARG)) getwd() else normalizePath(file.path(dirname(
    normalizePath(sub("^--file=", "", ARG))), "..", ".."), mustWork = FALSE)
# valores de este equipo: procesos/local.env.sh
source(file.path(RAIZ, "R", "local_env.R"))
DEST <- .local_env("ALIGERAR_DEST", raiz = RAIZ)
MONTAJE <- sub("/+$", "", .local_env("ALIGERAR_MONTAJE", raiz = RAIZ))
AUDIO <- c(".opus", ".mp3", ".m4a", ".wav", ".webm")

sha <- function(p) digest::digest(file = p, algo = "sha256")

es_enlace <- function(p) nzchar(Sys.readlink(p))

# Destino listo: existe y, con ALIGERAR_MONTAJE, ese punto de montaje
# está en /proc/mounts (como `os.path.ismount()`)
montado <- function() {
    if (!nzchar(DEST)) return(FALSE)
    if (nzchar(MONTAJE)) {
        pm <- vapply(strsplit(readLines("/proc/mounts", warn = FALSE), " "),
                     `[`, "", 2)
        if (!MONTAJE %in% pm) return(FALSE)
    }
    dir.exists(DEST)
}

# Una fila del manifiesto (como csv.writer: comillas si hace falta, \r\n)
fila_csv <- function(con, x) {
    x <- as.character(x)
    q <- grepl("[,\"\r\n]", x)
    x[q] <- paste0("\"", gsub("\"", "\"\"", x[q], fixed = TRUE), "\"")
    writeLines(paste(x, collapse = ","), con, sep = "\r\n")
}

# Copia el contenido de un archivo (como shutil.copyfile)
copiar <- function(de, a) {
    ok <- file.copy(de, a, overwrite = TRUE, copy.mode = FALSE,
                    copy.date = FALSE)
    if (!ok) stop("no se pudo copiar ", de)
}

mover_archivo <- function(rel, lote, man) {
    src <- file.path(RAIZ, rel)
    if (es_enlace(src) || !file_test("-f", src)) return(0)
    dst <- file.path(lote, rel)
    dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE)
    h <- sha(src)
    copiar(src, paste0(dst, ".parcial"))
    if (sha(paste0(dst, ".parcial")) != h) {
        file.remove(paste0(dst, ".parcial"))
        message("  sha256 distinto, no se mueve: ", rel)
        return(0)
    }
    file.rename(paste0(dst, ".parcial"), dst)
    n <- file.size(src)
    tmp <- paste0(src, ".enlace")
    file.symlink(dst, tmp)
    # sustitución atómica: nunca hay un instante sin archivo
    file.rename(tmp, src)
    fila_csv(man, c(rel, format(n, scientific = FALSE), h))
    n
}

# ¿Corre ahora una retranscripción (rehacer_asr.R)?
retranscribiendo <- function() {
    for (d in Sys.glob("/proc/[0-9]*/cmdline")) {
        b <- tryCatch(suppressWarnings(readBin(d, "raw", 1e5)),
                      error = function(e) raw(0))
        if (!length(b)) next
        r <- split(b, cumsum(b == as.raw(0)))
        argv <- vapply(r, function(x) rawToChar(x[x != as.raw(0)]), "")
        if (length(argv) && basename(argv[1]) %in% c("R", "Rscript") &&
                any(endsWith(argv[-1], "rehacer_asr.R"))) {
            return(TRUE)
        }
    }
    FALSE
}

candidatos_audio <- function(dias) {
    c <- DBI::dbConnect(RSQLite::SQLite(),
                        file.path(RAIZ, "data/realidad.sqlite"),
                        flags = RSQLite::SQLITE_RO)
    on.exit(DBI::dbDisconnect(c))
    DBI::dbExecute(c, "PRAGMA busy_timeout=120000")
    pz <- DBI::dbGetQuery(c, "SELECT id, fuente_id, estado FROM pieza")
    tr <- DBI::dbGetQuery(c, "SELECT fuente_id, diarizada FROM transcripcion")
    # pendientes de retranscribir: fuentes de una lista de rehacer sin
    # «rehecha_fin» posterior a la lista (solo mientras corre una
    # retranscripción: al acabar, lo que queda en la lista lo saltó a
    # propósito, p. ej. ya puntuado)
    fin <- DBI::dbGetQuery(c, paste0(
        "SELECT t.fuente_id, MAX(h.momento) AS m FROM historial h JOIN ",
        "transcripcion t ON t.id = h.registro_id WHERE h.tabla = ",
        "'transcripcion' AND h.accion = 'rehecha_fin' GROUP BY 1"
    ))
    fin_de <- function(f) {
        v <- fin$m[match(f, fin$fuente_id)]
        ifelse(is.na(v), "", v)
    }
    pend <- character(0)
    if (retranscribiendo()) {
        for (lst in Sys.glob(file.path(RAIZ, "data/medios/rehacer",
                                       "*lista*.csv"))) {
            desde <- format(as.POSIXct(file.mtime(lst)), "%Y-%m-%d %H:%M:%S",
                            tz = "UTC")
            r <- tryCatch(utils::read.csv(lst, colClasses = "character",
                                          encoding = "UTF-8"),
                          error = function(e) NULL)
            if (is.null(r) || is.null(r$fuente_id)) next
            f <- fin_de(r$fuente_id)
            pend <- c(pend, r$fuente_id[substr(sub("T", " ", f), 1, 19) <
                                            desde])
        }
    }
    lim <- as.numeric(Sys.time()) - dias * 86400
    fs <- list.files(file.path(RAIZ, "fuentes/MEDIOS"), recursive = TRUE,
                     full.names = TRUE)
    fs <- fs[Reduce(`|`, lapply(AUDIO, function(x) endsWith(fs, x)))]
    fs <- fs[!nzchar(Sys.readlink(fs)) & file_test("-f", fs)]
    pid <- ifelse(grepl("pie_[0-9a-f]{16}", basename(fs)),
                  sub("^.*(pie_[0-9a-f]{16}).*$", "\\1", basename(fs)), NA)
    fid <- pz$fuente_id[match(pid, pz$id)]
    est <- pz$estado[match(pid, pz$id)]
    diar <- tapply(!is.na(tr$diarizada) & tr$diarizada != 0, tr$fuente_id, all)
    ok <- !is.na(fid) & nzchar(fid) & !fid %in% pend & fid %in% names(diar)
    ok[ok] <- diar[fid[ok]]
    ok <- ok & !is.na(est) & est == "capturada" &
        as.numeric(file.mtime(fs)) <= lim
    rel <- substring(fs[ok], nchar(RAIZ) + 2L)
    rel
}

# Archivos bajo un directorio, como os.walk: primero los de la carpeta,
# luego los de cada subcarpeta; sin entrar en enlaces a directorios (los
# enlaces a archivos sí cuentan)
recorrer <- function(p) {
    x <- list.files(p, all.files = TRUE, no.. = TRUE, full.names = TRUE)
    d <- dir.exists(x)
    sub <- x[d & !nzchar(Sys.readlink(x))]
    c(x[!d], unlist(lapply(sub, recorrer)))
}

traer <- function(lote) {
    man <- utils::read.csv(file.path(lote, "manifiesto.csv"),
                           colClasses = "character", encoding = "UTF-8")
    for (i in seq_len(nrow(man))) {
        rel <- man$ruta[i]
        h <- man$sha256[i]
        src <- file.path(lote, rel)
        loc <- file.path(RAIZ, rel)
        if (dir.exists(src)) {
            if (es_enlace(loc)) {
                tmp <- paste0(loc, ".trayendo")
                if (system2("cp", c("-a", shQuote(src), shQuote(tmp))) != 0) {
                    stop("no se pudo copiar ", src)
                }
                file.remove(loc)
                file.rename(tmp, loc)
            }
            next
        }
        if (!es_enlace(loc)) next
        tmp <- paste0(loc, ".trayendo")
        copiar(src, tmp)
        if (sha(tmp) != h) {
            file.remove(tmp)
            cat("  sha256 distinto:", rel, "\n")
            next
        }
        file.rename(tmp, loc)
    }
    cat("traído:", lote, "\n")
    invisible(0)
}

# `os.path.relpath(os.path.abspath(x), RAIZ)`
relativa <- function(x) {
    a <- if (startsWith(x, "/")) x else file.path(getwd(), x)
    a <- gsub("/+", "/", a)
    partes <- strsplit(a, "/", fixed = TRUE)[[1]]
    res <- character(0)
    for (s in partes[nzchar(partes)]) {
        if (s == "..") res <- utils::head(res, -1) else if (s != ".") {
            res <- c(res, s)
        }
    }
    a <- paste0("/", paste(res, collapse = "/"))
    if (startsWith(a, paste0(RAIZ, "/"))) substring(a, nchar(RAIZ) + 2L) else a
}

main <- function(a = commandArgs(TRUE)) {
    if (!length(a)) {
        h <- readLines(file.path(RAIZ, "procesos/90_mantener/aligerar.R"))
        cat(h[2:grep("^# Con source", h)[1]], sep = "\n")
        return(1)
    }
    modo <- a[1]
    simular <- "--simular" %in% a
    if (modo == "traer") return(traer(a[2]))
    if (!nzchar(DEST)) {
        cat("falta ALIGERAR_DEST en procesos/local.env.sh (plantilla:",
            "local.env.ejemplo.sh): no se mueve nada\n")
        if (!simular) return(2)
    } else if (!montado()) {
        cat("destino no disponible (", DEST, "): no se mueve nada\n", sep = "")
        if (!simular) return(2)
    }
    # marca del último aligerado de audio terminado (fecha)
    marca <- file.path(RAIZ, "data", "registros", "respaldo",
                       ".aligerar_audio")
    if (modo == "audio" && "--si-toca" %in% a && file.exists(marca)) {
        ult <- as.Date(readLines(marca, n = 1, warn = FALSE))
        if (!is.na(ult) && Sys.Date() - ult < 7) return(0)
    }
    if (modo == "audio") {
        dias <- if ("--dias" %in% a) {
            as.integer(a[match("--dias", a) + 1])
        } else {
            3
        }
        lista <- candidatos_audio(dias)
        nombre <- "audio"
    } else if (modo == "rutas") {
        x <- a[-1]
        lista <- vapply(x[!startsWith(x, "--")], relativa, "",
                        USE.NAMES = FALSE)
        nombre <- "rutas"
    } else {
        return(main(character(0)))
    }
    p <- file.path(RAIZ, lista)
    tot <- sum(ifelse(file_test("-f", p), file.size(p), 0))
    cat(format(Sys.time(), "%F %T"), " aligerar ", nombre, ": ",
        length(lista), " elementos",
        if (tot) sprintf(", %.1f GB en archivos sueltos", tot / 1e9), "\n",
        sep = "")
    if (simular) return(0)
    if (!length(lista)) {
        if (modo == "audio") writeLines(format(Sys.Date()), marca)
        return(0)
    }
    lote <- file.path(DEST, paste0(format(Sys.time(), "%Y%m%d-%H%M"), "_",
                                   nombre))
    dir.create(lote, recursive = TRUE, showWarnings = FALSE)
    movido <- 0
    man <- file(file.path(lote, "manifiesto.csv"), "w", encoding = "UTF-8")
    on.exit(close(man))
    fila_csv(man, c("ruta", "bytes", "sha256"))
    for (i in seq_along(lista)) {
        rel <- lista[i]
        p <- file.path(RAIZ, rel)
        if (dir.exists(p) && !es_enlace(p)) {
            # directorio entero: se copia archivo a archivo con sha256 y se
            # sustituye por un enlace
            n_dir <- 0
            ok <- TRUE
            for (s2 in recorrer(p)) {
                r2 <- substring(s2, nchar(RAIZ) + 2L)
                t2 <- file.path(lote, r2)
                dir.create(dirname(t2), recursive = TRUE, showWarnings = FALSE)
                h <- sha(s2)
                copiar(s2, t2)
                if (sha(t2) != h) {
                    ok <- FALSE
                    cat("  sha256 distinto:", r2, "\n")
                }
                n_dir <- n_dir + file.size(s2)
                fila_csv(man, c(r2, format(file.size(s2), scientific = FALSE),
                                h))
            }
            if (ok) {
                viejo <- paste0(p, ".borrando")
                file.rename(p, viejo)
                file.symlink(file.path(lote, rel), p)
                unlink(viejo, recursive = TRUE)
                fila_csv(man, c(rel, format(n_dir, scientific = FALSE),
                                "directorio"))
                movido <- movido + n_dir
            } else {
                cat("  directorio no sustituido:", rel, "\n")
            }
        } else {
            movido <- movido + mover_archivo(rel, lote, man)
        }
        if (i %% 200 == 0) {
            flush(man)
            cat(sprintf("  %d/%d · %.1f GB\n", i, length(lista), movido / 1e9))
        }
    }
    cat(format(Sys.time(), "%F %T"), " fin: ", sprintf("%.1f", movido / 1e9),
        " GB movidos a ", lote, "\n", sep = "")
    if (modo == "audio") writeLines(format(Sys.Date()), marca)
    0
}

if (sys.nframe() == 0L) quit(status = main())
