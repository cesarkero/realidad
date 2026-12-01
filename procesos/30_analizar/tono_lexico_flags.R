# Banderas del léxico de Tono v3.1 por mensaje (las mismas que .botlab_huella):
# lo llama procesos/30_analizar/tono_local.py peso_cpu.
# Uso: Rscript procesos/30_analizar/tono_lexico_flags.R salida.csv (lee la base
# en solo lectura; no modifica nada)
args <- commandArgs(TRUE)
suppressMessages(devtools::load_all(quiet = TRUE))
con <- DBI::dbConnect(RSQLite::SQLite(), "data/realidad.sqlite",
    flags = RSQLite::SQLITE_RO)
xy <- DBI::dbGetQuery(con,
    paste0("SELECT id, autor_yt AS autor, texto FROM yt_comentario WHERE ",
        "desaparecido_en IS NULL AND texto IS NOT NULL AND ",
        "length(trim(texto))>=3"))
# X con las mismas claves que R/botlab.R: mensaje = uri_red, autor =
# perfil_red.id_red
xx <- DBI::dbGetQuery(con,
    paste0("SELECT p.uri_red AS id, r.id_red AS autor, p.texto FROM ",
        "publicacion p JOIN perfil_red r ON r.red = 'x' AND r.usuario = ",
        "p.autor_red WHERE p.red = 'x' AND p.texto IS NOT NULL AND ",
        "length(trim(p.texto))>=3"))
x <- rbind(xy[, c("id", "autor")], xx[, c("id", "autor")])
t <- c(xy$texto, xx$texto)
DBI::dbDisconnect(con)
lx <- function(f) .botlab_lexico(file.path("modelo/botlab", f))
# 2026-11-23: por trozos en paralelo (mclapply; BOTLAB_NUCLEOS, 12 por defecto);
# el resultado es idéntico al de un solo proceso
rx <- lapply(c(desc = "lexico_descalifica.txt", ataq = "lexico_ataque.txt",
    amen = "lexico_amenaza.txt", etiq = "lexico_etiqueta.txt"), lx)
nuc <- suppressWarnings(as.integer(Sys.getenv("BOTLAB_NUCLEOS", "12")))
if (is.na(nuc) || nuc < 1L) nuc <- 12L
trozo <- function(tt) {
    ph <- .botlab_plano_hostil(tt)
    g <- function(re) grepl(re, ph, perl = TRUE)
    data.frame(desc = g(rx$desc), ataq = g(rx$ataq), amen = g(rx$amen),
        etiq = g(rx$etiq),
        emo = lengths(regmatches(tt,
            gregexpr(.BOTLAB_EMOJI_ODIO, tt, perl = TRUE))) >= 3L)
}
gr <- split(seq_along(t), ceiling(seq_along(t) / 5000L))
res <- parallel::mclapply(gr, function(i) trozo(t[i]), mc.cores = nuc,
    mc.preschedule = FALSE)
if (any(vapply(res, inherits, NA, "try-error"))) stop("flags: fallaron trozos")
r <- do.call(rbind, res)
write.csv(data.frame(id = x$id, autor = x$autor, lex = r$desc | r$ataq |
    r$amen | r$etiq | r$emo, r), args[1], row.names = FALSE)
