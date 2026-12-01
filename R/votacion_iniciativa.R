# Propuesta (VERDAD) para R/votacion_iniciativa.R; necesita la
# migración 051.
# Lee el sumario de los Diarios de Sesiones del Pleno ya archivados (fuente con
# sha256),
# sin peticiones nuevas, y guarda la iniciativa de cada votación nominal.

.ds_sumario <- function(pdf) {
    t <- system2("pdftotext", c("-layout", "-l", "12", shQuote(pdf), "-"),
        stdout = TRUE)
    ses <- suppressWarnings(as.integer(sub(".*Sesión plenaria núm\\. *(\\d+).*",
        "\\1", grep("Sesión plenaria núm", t, value = TRUE)[1])))
    leg <- sub(".*\\b([XVI]+) LEGISLATURA.*", "\\1",
        grep("LEGISLATURA", t, value = TRUE)[1])
    fin <- grep("Se abre la sesión", t)[1]
    if (is.na(fin)) fin <- length(t)
    x <- gsub("\\s+", " ",
        gsub("\\.{3,}\\s*\\d*", " ",
            paste(trimws(t[seq_len(fin)]), collapse = " ")))
    m <- regmatches(x,
        gregexpr("— [^—]*?\\(Número de expediente (\\d{3}/\\d{6})\\)", x,
            perl = TRUE))[[1]]
    if (!length(m) || is.na(ses)) return(NULL)
    data.frame(
        legislatura = leg, sesion = ses,
        expediente = sub(".*expediente (\\d{3}/\\d{6})\\)$", "\\1", m),
        titulo = trimws(gsub("cve: *\\S+", " ",
            sub("^— (.*?)(«BOCG.*)?\\(Número de expediente.*$", "\\1", m,
                perl = TRUE))),
        stringsAsFactors = FALSE
    )
}

.palabras_titulo <- function(x) {
    x <- gsub("cve: *\\S+", " ", x)
    x <- tolower(iconv(x, to = "ASCII//TRANSLIT"))
    x <- gsub("\\bsenora\\b", "sra", gsub("\\bsenor\\b", "sr", x))
    x <- gsub("[^a-z0-9 ]", " ", x)
    lapply(strsplit(x, "\\s+"),
        function(z) z[nchar(z) > 2 & !z %in%
            c("del", "las", "los", "que", "por", "para", "con", "una", "sobre",
                "grupo", "parlamentario")])
}

#' Iniciativa de cada votación nominal, desde el sumario del Diario de Sesiones
#' @param umbral Parte mínima de las palabras del título (hasta 30) que debe
#'   estar en el texto de la votación.
#' @param seco Si TRUE, devuelve las filas sin escribir.
#' @export
votacion_iniciativas <- function(con, umbral = 0.8, seco = FALSE) {
    ds <- DBI::dbGetQuery(con,
        paste0("SELECT id, ruta_archivo FROM fuente WHERE ruta_archivo LIKE ",
            "'%/DSCD-%-PL-%.PDF' AND sha256 IS NOT NULL"))
    ds <- ds[file.exists(ds$ruta_archivo), ]
    d <- do.call(rbind, lapply(seq_len(nrow(ds)), function(i) {
        x <- tryCatch(.ds_sumario(ds$ruta_archivo[i]), error = function(e) NULL)
        if (!is.null(x)) x$fuente_id <- ds$id[i]
        x
    }))
    vt <- DBI::dbGetQuery(con,
        paste0("SELECT id, legislatura, sesion, texto_expediente FROM ",
            "votacion WHERE texto_expediente IS NOT NULL"))
    dw <- .palabras_titulo(d$titulo)
    vw <- .palabras_titulo(vt$texto_expediente)
    out <- list()
    for (i in which(vt$legislatura %in% d$legislatura)) {
        s0 <- as.integer(vt$sesion[i])
        k <- which(d$legislatura == vt$legislatura[i] & d$sesion %in%
            (s0 - 2):s0)
        if (!length(k)) next
        p <- vapply(k, function(j) {
            a <- head(unique(dw[[j]]), 30)
            if (length(a) < 3) 0 else mean(a %in% vw[[i]])
        }, 0)
        # a igual parecido, la sesión más cercana
        p2 <- p - 0.001 * (s0 - d$sesion[k])
        e <- unique(d$expediente[k][p2 == max(p2)])
        if (max(p) < umbral || length(e) != 1) next
        j <- k[which.max(p2)]
        out[[length(out) + 1]] <- data.frame(
            votacion_id = vt$id[i], legislatura = vt$legislatura[i],
            num_expediente = e,
            titulo_diario = d$titulo[j], fuente_id = d$fuente_id[j],
            sesion_diario = d$sesion[j],
            parecido = round(max(p), 3), metodo = "regla:diario-sumario-v1",
            creado_en = .ahora()
        )
    }
    r <- do.call(rbind, out)
    if (seco || is.null(r)) return(invisible(r))
    .transaccion(con, {
        DBI::dbExecute(con,
            paste0("DELETE FROM votacion_iniciativa WHERE metodo = 'regla:",
                "diario-sumario-v1'"))
        DBI::dbAppendTable(con, "votacion_iniciativa", r)
    })
    .historial(con, "votacion_iniciativa", "*", "carga",
        list(filas = nrow(r), metodo = "regla:diario-sumario-v1"))
    message("Votaciones con iniciativa: ", nrow(r), " de ", nrow(vt))
    invisible(r)
}
