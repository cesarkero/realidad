# SOCIAL-LAB · autorrepetición y dispersión de lo que dice cada cuenta
# (SOCIESCORE; regla:autorepeticion-v3; sin verificar).
# R + Matrix (producto de matrices dispersas) + stringi. Cálculo exacto con
# todos los pares y determinista (sin azar).
#
# Además de `autorep` y `disp` (texto literal), mide la repetición de fondo
# con `autorep_c` y `disp_c`: cada mensaje se reduce a sus CONCEPTOS (los
# actores nombrados pasan a una clave por ente; los insultos y
# descalificaciones sueltas, a una sola clase; un mensaje que solo es eso
# queda en esa clase). Solo se reducen así los mensajes con 2 palabras de
# contenido propias o menos: si un mensaje argumenta, nombrar a un actor no lo
# hace repetido. Nunca sube la variedad: se toma el mínimo.

.bl_ar_norm <- function(t) {
    t <- stringi::stri_replace_all_regex(
        stringi::stri_trans_tolower(t), "https?://\\S+|@\\S+", " ")
    t <- stringi::stri_trans_general(t, "NFD; [:Mn:] Remove")
    t <- stringi::stri_replace_all_regex(t, "[^a-z0-9 ]+", " ")
    stringi::stri_trim_both(stringi::stri_replace_all_regex(t, "\\s+", " "))
}

# Líneas útiles de un fichero de reglas (sin vacías ni comentarios)
.bl_ar_lineas <- function(f) {
    if (!file.exists(f)) return(character())
    l <- readLines(f, encoding = "UTF-8", warn = FALSE)
    l[nzchar(trimws(l)) & !startsWith(l, "#")]
}

# Matriz de Jaccard entre las filas de una lista de conjuntos
.bl_ar_jaccard <- function(conj) {
    k <- length(conj)
    lg <- lengths(conj)
    cl <- unlist(conj, use.names = FALSE)
    if (!length(cl)) return(matrix(0, k, k))
    u <- unique(cl)
    m <- Matrix::sparseMatrix(
        i = match(cl, u), j = rep.int(seq_len(k), lg), x = 1,
        dims = c(length(u), k))
    inter <- as.matrix(Matrix::crossprod(m))
    uni <- outer(lg, lg, "+") - inter
    inter / pmax(1, uni)
}

# Reglas de los conceptos: regex de la clase «descalificación suelta» y
# actores (alias normalizado -> clave de ente)
.bl_ar_reglas <- function(dir = "modelo/botlab") {
    ficheros <- paste0("lexico_", c(
        "sin_argumento", "descalifica", "insulto", "denigra", "deshumaniza",
        "apodo", "apodo_nuevo", "burla", "desprecio", "humilla"), ".txt")
    l <- unlist(lapply(file.path(dir, ficheros), .bl_ar_lineas))
    l <- gsub("\\*", "zstarz", l)
    l <- .bl_ar_norm(l)
    l <- gsub("zstarz", "[a-z]*", l[nzchar(l)])
    l <- gsub(" ", " +", unique(l))
    re <- paste0("(?<![a-z0-9])(", paste(l, collapse = "|"), ")(?![a-z0-9])")
    al <- utils::read.csv(file.path(dir, "alias.csv"),
                          stringsAsFactors = FALSE, encoding = "UTF-8")
    al$a <- .bl_ar_norm(al$alias)
    ex <- .bl_ar_norm(.bl_ar_lineas(
        file.path(dir, "variedad_alias_excluir.txt")))
    al <- al[nzchar(al$a) & !al$a %in% ex, ]
    # los alias más largos primero («Sánchez Castejón» antes que «Sánchez»)
    al <- al[order(-nchar(al$a)), ]
    list(re = re, alias = al$a, ente = al$ente)
}

# Conceptos de cada mensaje normalizado: vector de claves por mensaje.
# Un mensaje con `max_propias` palabras con contenido o menos (sin contar
# actores ni descalificación) se reduce a sus conceptos; uno con más conserva
# sus palabras (si argumenta, nombrar a un actor no lo hace repetido).
.bl_ar_conceptos <- function(n, reglas, vac, max_propias = 2L) {
    lit <- lapply(stringi::stri_extract_all_regex(
        n, "[a-z]{4,}", omit_no_match = TRUE),
        function(w) unique(w[!w %in% vac]))
    p <- paste0(" ", n, " ")
    clave <- match(reglas$ente, unique(reglas$ente))
    for (i in seq_along(reglas$alias))
        p <- stringi::stri_replace_all_fixed(
            p, paste0(" ", reglas$alias[i], " "),
            paste0(" zente", clave[i], "z "))
    p <- stringi::stri_replace_all_regex(p, reglas$re, " zdescz ")
    pal <- stringi::stri_extract_all_regex(
        p, "zente[0-9]+z|zdescz|[a-z]{4,}", omit_no_match = TRUE)
    lapply(seq_along(pal), function(i) {
        w <- unique(pal[[i]][!pal[[i]] %in% vac])
        propias <- w[!startsWith(w, "zente") & w != "zdescz"]
        if (length(propias) > max_propias) return(lit[[i]])
        if (!length(propias) && "zdescz" %in% w) return("zdescz")
        w
    })
}

#' Autorrepetición y dispersión de lo que dice cada cuenta (SOCIAL-LAB)
#'
#' Por cuenta con 10 mensajes o más (los que tienen 3 palabras o más cuentan):
#' `autorep` es la parte de sus mensajes casi iguales a otro suyo (Jaccard
#' >= `umbral` entre 5-gramas de caracteres del texto normalizado) y `disp`
#' es 1 menos la similitud media entre todos los pares (Jaccard de palabras
#' con contenido de 4 letras o más). Desde la v3, `autorep_c` y `disp_c` miden
#' lo mismo sobre los conceptos de cada mensaje (actores nombrados y
#' descalificación suelta agrupados; `umbral_c` de Jaccard) y valen como
#' máximo y mínimo, respectivamente, de los literales. `desc_sola` es la
#' parte de mensajes que se reducen a descalificación suelta. Lee la base en
#' solo lectura y escribe `salida`.
#' @param salida ruta del TSV.
#' @param umbral umbral de Jaccard de la autorrepetición literal.
#' @param umbral_c umbral de Jaccard de la autorrepetición de conceptos.
#' @param db ruta de la base.
#' @return invisible: la tabla escrita.
#' @export
botlab_autorepeticion <- function(salida = "data/botlab/autorepeticion.tsv",
                                  umbral = 0.4, umbral_c = 0.5,
                                  db = "data/realidad.sqlite") {
    t0 <- Sys.time()
    fuera <- utils::read.csv("modelo/botlab/videos_fuera.csv",
                             stringsAsFactors = FALSE,
                             encoding = "UTF-8")$video_id
    vac <- character()
    for (f in c("modelo/hoy/palabras_vacias.txt",
                "modelo/hechos/vacias_habla.txt"))
        vac <- c(vac, .bl_ar_norm(.bl_ar_lineas(f)))
    reglas <- .bl_ar_reglas()
    con <- db_conectar(db, solo_lectura = TRUE)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    yt <- DBI::dbGetQuery(con, paste(
        "SELECT video_id, autor_yt AS autor, texto FROM yt_comentario",
        "WHERE autor_yt IS NOT NULL AND desaparecido_en IS NULL",
        "AND texto IS NOT NULL"))
    yt <- yt[!yt$video_id %in% fuera, c("autor", "texto")]
    # X con las claves de R/botlab.R (autor = perfil_red.id_red)
    x <- DBI::dbGetQuery(con, paste(
        "SELECT r.id_red AS autor, p.texto FROM publicacion p",
        "JOIN perfil_red r ON r.red = 'x' AND r.usuario = p.autor_red",
        "WHERE p.red = 'x' AND p.texto IS NOT NULL"))
    d <- rbind(yt, x)
    d$autor <- as.character(d$autor)
    por <- split(d$texto, d$autor)
    por <- por[lengths(por) >= 10]
    fila <- lapply(names(por), function(a) {
        ts <- por[[a]]
        n <- .bl_ar_norm(ts)
        n <- n[lengths(stringi::stri_extract_all_regex(
            n, "[a-z]+", omit_no_match = TRUE)) >= 3]
        k <- length(n)
        if (k < 2) return(list(a, length(ts), k, 0, NA_real_, 0, NA_real_, 0))
        L <- nchar(n)
        g5 <- lapply(seq_len(k), function(i)
            unique(stringi::stri_sub(n[i], seq_len(max(1L, L[i] - 4L)),
                                     length = 5L)))
        pal <- lapply(stringi::stri_extract_all_regex(
            n, "[a-z]{4,}", omit_no_match = TRUE),
            function(w) unique(w[!w %in% vac]))
        j5 <- .bl_ar_jaccard(g5)
        diag(j5) <- 0
        jp <- .bl_ar_jaccard(pal)
        ar <- sum(rowSums(j5 >= umbral) > 0) / k
        ds <- 1 - mean(jp[upper.tri(jp)])
        # conceptos: actores y descalificación suelta agrupados
        cc <- .bl_ar_conceptos(n, reglas, vac)
        jc <- .bl_ar_jaccard(cc)
        hay <- lengths(cc) > 0
        jm <- jc
        diag(jm) <- 0
        jm[!hay, ] <- 0
        jm[, !hay] <- 0
        ar_c <- max(ar, sum(rowSums(jm >= umbral_c) > 0) / k)
        ds_c <- min(ds, 1 - mean(jc[upper.tri(jc)]))
        sola <- mean(vapply(cc, identical, NA, "zdescz"))
        list(a, length(ts), k, ar, ds, ar_c, ds_c, sola)
    })
    r <- data.table::rbindlist(fila)
    data.table::setnames(r, c("autor", "mensajes", "texto", "autorep", "disp",
                              "autorep_c", "disp_c", "desc_sola"))
    con_f <- file(salida, "w", encoding = "UTF-8")
    on.exit(close(con_f), add = TRUE)
    writeLines(paste("autor", "mensajes", "texto", "autorep", "disp",
                     "autorep_c", "disp_c", "desc_sola", sep = "\t"), con_f)
    f4 <- function(v, na = "") ifelse(is.na(v), na, sprintf("%.4f", v))
    writeLines(sprintf("%s\t%d\t%d\t%s\t%s\t%s\t%s\t%s", r$autor, r$mensajes,
                       r$texto, ifelse(r$texto < 2, "0", f4(r$autorep)),
                       f4(r$disp), ifelse(r$texto < 2, "0", f4(r$autorep_c)),
                       f4(r$disp_c), f4(r$desc_sola, "0")), con_f)
    message(sprintf(
        "SOCIAL-LAB autorrepetición: %d cuentas en %.1f s -> %s", nrow(r),
        as.numeric(difftime(Sys.time(), t0, units = "secs")), salida))
    invisible(r)
}
