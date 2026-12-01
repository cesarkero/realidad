# =============================================================================
# BORME, sección A (actos inscritos): sumarios y PDF por provincia (piloto
# VERDAD,
# 2026-11-10, aprobado por el usuario). Solo lo que permite robots.txt: la API
# de
# datos abiertos (sumarios) y los PDF de /borme/dias/…/pdfs/. Nada de xml.php ni
# del buscador anborme.php. User-Agent del proyecto y pausa de 1 s como mínimo
# (si el BOE responde 429/503, se espera más). Reanudable: lo ya bajado no se
# pide
# otra vez; cada PDF queda en indice.tsv con su sha256. Parada: crear .parar.
#   Rscript procesos/10_recoger/borme_descargar.R [desde=2016-01-01] [hasta=hoy]
# Orden: primero la XV (desde 2023-08-17 hacia hoy), luego hacia atrás hasta
# `desde`.
# =============================================================================
args <- commandArgs(TRUE)
desde <- as.Date(if (length(args) >= 1) args[1] else "2016-01-01")
hasta <- as.Date(if (length(args) >= 2) args[2] else format(Sys.Date()))
dir <- "fuentes/BORME"
ua <- "realidad-proyecto/0.1 (investigacion)"
log_f <- file.path(dir, "descarga.log")
idx <- file.path(dir, "indice.tsv")
parar <- file.path(dir, ".parar")
dir.create(file.path(dir, "sumarios"), showWarnings = FALSE, recursive = TRUE)
lg <- function(...) cat(
    format(Sys.time(), "%Y-%m-%d %H:%M:%S"), ..., "\n", file = log_f,
    append = TRUE
)
if (!file.exists(idx)) cat(
    "fecha\tidentificador\tprovincia\turl\truta\tbytes\tsha256\tcapturado\n",
    file = idx
)
hechos <- if (file.exists(idx)) utils::read.delim(
    idx, colClasses = "character", quote = ""
)$identificador else character()
pausa <- 1
pedir <- function(url, ruta = NULL, json = FALSE) {
    for (intento in 1:5) {
        Sys.sleep(pausa)
        r <- tryCatch(
            {
                q <- httr2::request(url) |>
                    httr2::req_user_agent(ua) |>
                    httr2::req_timeout(120) |>
                    httr2::req_error(is_error = function(x) FALSE)
                if (json) q <- httr2::req_headers(
                    q, Accept = "application/json"
                )
                httr2::req_perform(q, path = ruta)
            },
            error = function(e) NULL
        )
        st <- if (is.null(r)) 0 else httr2::resp_status(r)
        if (st %in% c(429, 503) || st == 0) {
            pausa <<- min(60, pausa * 2)
            lg("espera", st, "pausa", pausa, url)
            next
        }
        if (pausa > 1 && st == 200) pausa <<- max(1, pausa / 2)
        return(list(st = st, r = r))
    }
    list(st = -1, r = NULL)
}
fechas <- c(
    seq(max(desde, as.Date("2023-08-17")), hasta, by = "day"),
    rev(seq(desde, min(hasta, as.Date("2023-08-16")), by = "day"))
)
fechas <- fechas[
    !weekdays(fechas, abbreviate = FALSE) %in%
        c("sábado", "domingo", "Saturday", "Sunday")
]
lg(
    "inicio", length(fechas), "días hábiles de", format(desde), "a",
    format(hasta), "· ya en el índice:", length(hechos)
)
for (f in as.list(fechas)) {
    if (file.exists(parar)) {
        lg("parada por .parar")
        break
    }
    d <- format(f, "%Y%m%d")
    sj <- file.path(dir, "sumarios", paste0(d, ".json"))
    if (!file.exists(sj)) {
        x <- pedir(
            sprintf("https://www.boe.es/datosabiertos/api/borme/sumario/%s", d),
            sj, json = TRUE
        )
        if (x$st != 200) {
            unlink(sj)
            lg("sin sumario", d, x$st)
            next
        }
    }
    j <- tryCatch(
        jsonlite::fromJSON(sj, simplifyVector = FALSE), error = function(e) NULL
    )
    di <- j$data$sumario$diario
    if (is.null(di)) next
    di <- if (!is.null(di$seccion)) list(di) else di
    for (dd in di) {
        secs <- dd$seccion
        secs <- if (!is.null(secs$codigo)) list(secs) else secs
        a <- Filter(function(s) identical(s$codigo, "A"), secs)
        if (!length(a)) next
        its <- a[[1]]$item
        its <- if (!is.null(its$identificador)) list(its) else its
        for (it in its) {
            if (file.exists(parar)) break
            id <- it$identificador
            if (id %in% hechos) next
            url <- it$url_pdf$texto
            if (
                is.null(url) ||
                    !grepl("^https://www\\.boe\\.es/borme/dias/", url)
            ) next
            ruta <- file.path(
                dir, "pdf", substr(d, 1, 4), substr(d, 5, 6), paste0(id, ".pdf")
            )
            dir.create(dirname(ruta), showWarnings = FALSE, recursive = TRUE)
            x <- pedir(url, ruta)
            if (x$st != 200 || !file.exists(ruta) || file.size(ruta) < 1000) {
                unlink(ruta)
                lg("fallo", id, x$st)
                next
            }
            cat(paste(
                d, id, it$titulo, url, ruta, file.size(ruta),
                digest::digest(file = ruta, algo = "sha256"),
                format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), sep = "\t"
            ), "\n", file = idx, append = TRUE, sep = "")
            hechos <- c(hechos, id)
        }
    }
    lg("día", d, "· total", length(hechos))
}
lg("fin")
