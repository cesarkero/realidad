# =============================================================================
# botlab_candidatos.R — Candidatos a entes nuevos de las citas de SOCIAL-LAB:
# lo que la gente ya cita de forma recurrente
#
# Lanzador: procesos/30_analizar/botlab_candidatos.R. El corpus es el mismo
# que arma cargar_corpus() de procesos/30_analizar/botlab_menciones.py (no
# cambiar uno sin el otro).
# =============================================================================

.BLC_MAY <- "[A-ZÁÉÍÓÚÑ]"
.BLC_PAL <- "[\\wÁÉÍÓÚÑáéíóúñ'’·]*"
# «podcast Nombre Propio» (hasta 6 palabras, la primera con mayúscula) o
# «podcast "Nombre"» / «podcast «Nombre»»
.BLC_PODCAST <- paste0(
    "(*UCP)\\b[Pp][oó]dcast(?:\\s+(?:de|del|llamado|titulado))?\\s+",
    "(?:[\"“«'‘]\\s*)?(", .BLC_MAY, .BLC_PAL,
    "(?:\\s+(?:de|del|la|el|los|las|y|en|", .BLC_MAY, ")", .BLC_PAL,
    "){0,5})"
)
# «La Escóbula de la Brújula podcast»: nombre propio justo antes de «podcast»
.BLC_PODCAST_PRE <- paste0(
    "(*UCP)((?:", .BLC_MAY, .BLC_PAL, "\\s+){1,4})[Pp][oó]dcast\\b"
)
.BLC_MENCION <- "(*UCP)(?<![\\w@])@([A-Za-z0-9_]{4,15})\\b"
.BLC_RUIDO <- c("el", "la", "los", "las", "de", "del", "y", "en", "que", "si",
                "no", "es", "un", "una", "con", "por", "para")

# `limpio()` del .py: sin palabras vacías al final, cinco palabras como mucho
.blc_limpio <- function(n) {
    vapply(strsplit(.py_strip(.py_espacios(n)), " ", fixed = TRUE),
           function(t) {
               while (length(t) && tolower(t[length(t)]) %in% .BLC_RUIDO) {
                   t <- t[-length(t)]
               }
               paste(utils::head(t, 5), collapse = " ")
           }, "")
}

# Corpus de las citas (autor y texto, en el orden de cargar_corpus() de
# botlab_menciones.py): comentarios de YouTube y publicaciones de X de
# cuentas con seudónimo no excluidas ni retiradas, y publicaciones de
# Bluesky de los canales vigilados
.blc_corpus <- function(c, raiz = .raiz()) {
    q <- function(sql) DBI::dbGetQuery(c, sql)
    fuera <- .csv_leer(file.path(raiz, "modelo/botlab/videos_fuera.csv"))
    fuera <- if (is.null(fuera)) character(0) else fuera$video_id
    f_ret <- file.path(.dir_privado(), "botlab", "retiradas.csv")
    ret <- character(0)
    if (file.exists(f_ret)) {
        rr <- .csv_leer(f_ret)
        if (!is.null(rr) && nrow(rr)) {
            ret <- paste(tolower(.py_strip(rr$red)),
                         sub("^@+", "", tolower(.py_strip(rr$cuenta_id))),
                         sep = "\001")
        }
    }
    px <- q(paste0(
        "SELECT id_red, usuario FROM perfil_red WHERE red='x' AND usuario ",
        "IS NOT NULL"
    ))
    ret <- c(ret, paste0("x\001", tolower(px$usuario[
        paste0("x\001", tolower(px$id_red)) %in% ret
    ])))
    sd <- .csv_leer(file.path(raiz, "data/botlab/seudonimos.tsv"), sep = "\t")
    if (is.null(sd)) {
        stop("Falta data/botlab/seudonimos.tsv: ejecuta antes ",
             "Rscript procesos/40_publicar/botlab_seudonimos.R")
    }
    kid <- paste(sd$red, sd$id_red, sep = "\001")
    ex_id <- stats::setNames(sd$excluida == "1", kid)
    ex_id <- ex_id[!duplicated(names(ex_id), fromLast = TRUE)]
    con_u <- nzchar(sd$usuario)
    ku <- paste(sd$red, sub("^@+", "", tolower(sd$usuario)), sep = "\001")
    ex_u <- stats::setNames(sd$excluida[con_u] == "1", ku[con_u])
    ex_u <- ex_u[!duplicated(names(ex_u), fromLast = TRUE)]
    yt <- q(paste0(
        "SELECT video_id, autor_yt, texto FROM yt_comentario WHERE texto IS ",
        "NOT NULL AND desaparecido_en IS NULL AND autor_yt IS NOT NULL"
    ))
    k <- paste0("youtube\001", yt$autor_yt)
    e <- ex_id[k]
    ok <- !(yt$video_id %in% fuera) &
        !(paste0("youtube\001", tolower(yt$autor_yt)) %in% ret) &
        !is.na(e) & !e
    x <- q(paste0(
        "SELECT autor_red, texto FROM publicacion WHERE red='x' AND texto ",
        "IS NOT NULL"
    ))
    au <- tolower(ifelse(is.na(x$autor_red), "", x$autor_red))
    e2 <- ex_u[paste0("x\001", au)]
    ok2 <- !(paste0("x\001", au) %in% ret) & !is.na(e2) & !e2
    bs <- q(paste0(
        "SELECT p.canal_id, p.texto FROM publicacion p JOIN canal c ON c.id ",
        "= p.canal_id WHERE p.red='bluesky' AND p.tipo <> 'republicacion' ",
        "AND p.texto IS NOT NULL"
    ))
    data.frame(
        autor = c(yt$autor_yt[ok], x$autor_red[ok2], bs$canal_id),
        texto = c(yt$texto[ok], x$texto[ok2], bs$texto),
        stringsAsFactors = FALSE
    )
}

# Grupo 1 de todas las coincidencias de una regex en cada texto: tabla con
# el número de mensaje y el texto casado, en orden
.blc_grupos <- function(rx, texto) {
    m <- regmatches(texto, gregexec(rx, texto, perl = TRUE))
    n <- vapply(m, function(x) if (length(x)) ncol(x) else 0L, 0L)
    g <- unlist(lapply(m[n > 0], function(x) x[2, ]))
    data.frame(msg = rep(seq_along(texto), n),
               g = if (is.null(g)) character(0) else g,
               stringsAsFactors = FALSE)
}

#' Candidatos a entes nuevos de las citas de SOCIAL-LAB
#'
#' Escribe `data/botlab/menciones/candidatos.tsv` (no se publica; son
#' candidatos para revisar, no altas automáticas):
#' - pódcast: nombre propio que sigue a «pódcast/podcast» o lo precede
#'   («el podcast La Escóbula de la Brújula»);
#' - cuenta: @usuario que aparece en mensajes y no es ya una cuenta
#'   conocida de un ente.
#' Una persona revisa la lista y pasa lo esencial a
#' `modelo/botlab/podcasts_citas.csv` (o `entes_extra.csv`).
#' @param minimo cuentas distintas que lo citan, como mínimo
#' @param db base (solo lectura)
#' @param salida TSV de salida
#' @return invisible: data.frame escrito
#' @export
botlab_candidatos <- function(minimo = 5,
                              db = file.path(.raiz(), "data/realidad.sqlite"),
                              salida = file.path(.raiz(), "data/botlab",
                                                 "menciones",
                                                 "candidatos.tsv")) {
    c <- db_conectar(db, solo_lectura = TRUE)
    on.exit(DBI::dbDisconnect(c))
    corp <- .blc_corpus(c)
    conocidas <- DBI::dbGetQuery(c, paste0(
        "SELECT lower(usuario) AS u FROM perfil_red WHERE red='x' AND ",
        "usuario IS NOT NULL"
    ))$u
    t <- corp$texto
    a <- .blc_grupos(.BLC_PODCAST, t)
    b <- .blc_grupos(.BLC_PODCAST_PRE, t)
    pod <- rbind(cbind(a, sub = rep(1L, nrow(a)), ord = seq_len(nrow(a))),
                 cbind(b, sub = rep(2L, nrow(b)), ord = seq_len(nrow(b))))
    pod <- pod[order(pod$msg, pod$sub, pod$ord), ]
    pod$n <- .blc_limpio(pod$g)
    pod <- pod[nchar(pod$n) >= 4, ]
    men <- .blc_grupos(.BLC_MENCION, t)
    men <- men[!tolower(men$g) %in% conocidas, ]
    men$n <- men$g
    resume <- function(d, tipo) {
        if (!nrow(d)) return(NULL)
        d$autor <- corp$autor[d$msg]
        k <- factor(d$n, levels = unique(d$n))
        cu <- tapply(d$autor, k, function(x) length(unique(x)))
        ve <- tabulate(k, nlevels(k))
        o <- order(-cu)
        r <- data.frame(tipo = tipo, texto = levels(k)[o],
                        cuentas_distintas = as.integer(cu[o]),
                        mensajes = ve[o], stringsAsFactors = FALSE)
        r[r$cuentas_distintas >= minimo, ]
    }
    out <- rbind(resume(pod, "pódcast"), resume(men, "cuenta"))
    if (is.null(out)) {
        out <- data.frame(tipo = character(0), texto = character(0),
                          cuentas_distintas = integer(0),
                          mensajes = integer(0))
    }
    dir.create(dirname(salida), recursive = TRUE, showWarnings = FALSE)
    .escribir_lineas(c("tipo\ttexto\tcuentas_distintas\tmensajes",
                       if (nrow(out)) do.call(paste, c(out, sep = "\t"))),
                     salida)
    cat("escrito", salida, "\n")
    invisible(out)
}
