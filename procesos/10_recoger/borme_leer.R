# =============================================================================
# BORME, sección A: lee los PDF del índice y conserva SOLO los actos de
# personas cuyo nombre empieza por los apellidos de algún diputado de la XV
# (minimización pedida por juridico, 2026-11-25). Intermedio temporal:
# data/borme/tmp/prefiltro_AAAA-MM.rds (lo borra borme_cruce.R). Reanudable
# (un trozo por mes). Registro: data/borme/leer.log. Candidato; no se publica.
#   nice Rscript procesos/10_recoger/borme_leer.R [nucleos=4] [desde=YYYYMMDD]
# =============================================================================
args <- commandArgs(TRUE)
nuc <- as.integer(if (length(args) >= 1) args[1] else 4)
desde <- if (length(args) >= 2) args[2] else "00000000"
raiz <- normalizePath(".")
.raiz <- function() raiz
`%||%` <- function(a, b) if (is.null(a)) b else a
source("R/borme.R")
dir <- "data/borme/tmp"
dir.create(dir, showWarnings = FALSE, recursive = TRUE)
lg <- function(...) cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), ..., "\n",
    file = "data/borme/leer.log", append = TRUE)
con <- DBI::dbConnect(RSQLite::SQLite(), "data/realidad.sqlite",
    flags = RSQLite::SQLITE_RO)
dip <- borme_diputados(con)
DBI::dbDisconnect(con)
ix <- utils::read.delim("fuentes/BORME/indice.tsv",
    colClasses = "character", quote = "")
ix <- ix[!grepl("^ÍNDICE", ix$provincia) & ix$fecha >= desde, ]
ix$mes <- substr(ix$fecha, 1, 6)
lg("inicio v2:", nrow(ix), "PDF,", nuc, "núcleos")
for (m in sort(unique(ix$mes))) {
    f <- file.path(dir, sprintf("prefiltro_%s-%s.rds", substr(m, 1, 4),
        substr(m, 5, 6)))
    if (file.exists(f)) next
    x <- ix[ix$mes == m, ]
    t0 <- Sys.time()
    r <- parallel::mclapply(seq_len(nrow(x)), function(i) {
        tryCatch({
            a <- borme_leer_pdf(file.path(raiz, x$ruta[i]), x$fecha[i],
                x$identificador[i], x$provincia[i])
            borme_prefiltro(a, dip)
        }, error = function(e) NULL)
    }, mc.cores = nuc)
    r <- do.call(rbind, r)
    if (!is.null(r)) r$cargo_tipo <- borme_cargo_tipo(r$cargo)
    saveRDS(r, f)
    lg(m, nrow(x), "PDF,", NROW(r), "filas conservadas,",
        round(as.numeric(Sys.time() - t0, units = "mins"), 1), "min")
}
lg("fin de la lectura")
