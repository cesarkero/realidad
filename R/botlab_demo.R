# SOCIAL-LAB · muestra para la minibase de demostración.
# Escribe en `dir/botlab/` una muestra mínima que hace funcionar la página
# (perfiles y `?v=citas`) a partir de lo ya exportado en `web/datos/botlab/`.
# Reglas (jurídico 11 y 12; R1, R2, R9):
# - solo YouTube: ningún texto literal de perfiles de X ni de Bluesky;
# - solo seudónimos de particulares, con sal propia de la demo (no enlazan
#   con la web viva); sin nombre, usuario, foto, descripción, lugar ni enlaces;
# - sin id de vídeo en los mensajes ni `videos_cuentas.json`; fechas de los
#   textos solo con el mes (jurídico 13, C6), `alta` con el año; audiencias en
#   tramos; `responde_a` y `le_responden` solo con el número; sin `motivo`
#   (título y canal del vídeo del día) en las entidades de citas;
# - sin contacto en ningún texto; mensajes como cita breve y sin los de
#   categoría especial en primera persona, violentos o que nombran a terceros
#   (`modelo/botlab/demo_texto.csv`, `regla:demo-texto-v2`: además adhesión
#   o voto en primera persona, acusaciones de delito, insultos y nombres de
#   pila de `nombres_pila.txt`, que es del INE);
# - nada de cuentas públicas, retiradas, con «comparte datos», con marcas de
#   gravedad o con audiencia grande; los mismos filtros valen para los autores
#   de los ejemplos de citas.
# No toca la base ni lo privado (solo lee `retiradas.csv` para descartar).

.BLD_MAX_TEXTO <- 200L        # caracteres por mensaje
.BLD_MAX_MSJ <- 3L            # mensajes por perfil o por entidad
.BLD_MAX_SEGUIDORES <- 2000   # más audiencia: se reconoce, no entra
.BLD_TRAMOS <- c(0, 1, 5, 10, 25, 50, 100, 250, 500, 1000, 2000)

`%nulo%` <- function(a, b) if (is.null(a)) b else a

# Texto sin tildes ni mayúsculas, para comparar. Antes de `iconv` se quitan
# símbolos y emojis (si no, «💜» pasa a «<3» y rompe «mas podemos»).
.bld_plano <- function(x) {
    x <- gsub("(*UTF8)[\\p{So}\\p{Sk}\\x{FE0F}\\x{200D}]", " ", enc2utf8(x),
              perl = TRUE)
    x <- tolower(iconv(x, to = "ASCII//TRANSLIT", sub = ""))
    trimws(gsub("[[:space:]]+", " ", x))
}

# Reglas de texto de la demo: CSV público (más el local, si existe),
# léxicos de violencia del proyecto
# y nombres de entes públicos (para no tratarlos como terceros).
.bld_reglas <- function(dir = "modelo/botlab", origen = "web/datos/botlab") {
    csv <- utils::read.csv(file.path(dir, "demo_texto.csv"),
                           colClasses = "character", encoding = "UTF-8")
    # Pasadas a mano con fragmentos literales de mensajes de particulares:
    # solo en local, fuera de git (revisión jurídica 15)
    loc <- file.path(dir, "demo_texto_local.csv")
    if (file.exists(loc)) {
        csv <- rbind(csv, utils::read.csv(loc, colClasses = "character",
                                          encoding = "UTF-8"))
    }
    lex <- unlist(lapply(
        c("violencia", "amenaza", "castigo", "deshumaniza"), function(n) {
            l <- readLines(file.path(dir, paste0("lexico_", n, ".txt")),
                           encoding = "UTF-8")
            l[nzchar(trimws(l)) & !startsWith(l, "#")]
        }))
    lex <- unique(trimws(.bld_plano(lex)))
    lex <- gsub("\\*", "\\\\w*", gsub("([.+?()\\[\\]{}|^$])", "\\\\\\1",
                                       lex, perl = TRUE))
    perm <- readLines(file.path(dir, "demo_texto_permitidos.txt"),
                      encoding = "UTF-8")
    perm <- perm[nzchar(perm) & !startsWith(perm, "#")]
    mi <- jsonlite::fromJSON(file.path(origen, "menciones", "indice.json"),
                             simplifyVector = FALSE)
    nom <- unlist(lapply(mi$entes, function(e) c(e[[2]], unlist(e[[9]]))))
    al <- utils::read.csv(file.path(dir, "alias.csv"), colClasses = "character",
                          encoding = "UTF-8")
    nom <- unique(.bld_plano(c(nom, al$alias, al$ente, perm)))
    pila <- readLines(file.path(dir, "nombres_pila.txt"), encoding = "UTF-8")
    pila <- pila[nzchar(pila) & !startsWith(pila, "#")]
    lex <- paste0("(^|\\W)(", paste(lex, collapse = "|"), ")($|\\W)")
    list(csv = csv, pila = pila, lex = lex, nombres = nom[grepl(" ", nom)])
}

# Nombres propios de varias palabras que no son de un ente público
.bld_tercero <- function(x, nombres) {
    pat <- paste0("\\b[A-ZÁÉÍÓÚÑ][a-záéíóúñ]{2,}(?: (?:de la |de los |",
                  "del |de |van |von |y )?[A-ZÁÉÍÓÚÑ][a-záéíóúñ]{2,})+")
    m <- gregexpr(pat, x, perl = TRUE)
    vapply(seq_along(x), function(i) {
        s <- regmatches(x[i], m[i])[[1]]
        if (!length(s)) return(FALSE)
        any(!vapply(.bld_plano(s), function(q)
            any(vapply(nombres, function(n) grepl(n, q, fixed = TRUE) ||
                           grepl(q, n, fixed = TRUE), NA)), NA))
    }, NA)
}

# Nombre de pila suelto (palabra con mayúscula inicial, de la lista del INE)
# que no forma parte del nombre de un ente público presente en el texto.
.bld_pila <- function(x, R) {
    m <- gregexpr("\\p{Lu}\\p{L}{2,}", x, perl = TRUE)
    vapply(seq_along(x), function(i) {
        s <- .bld_plano(regmatches(x[i], m[i])[[1]])
        s <- unique(s[s %in% R$pila])
        if (!length(s)) return(FALSE)
        p <- .bld_plano(x[i])
        any(vapply(s, function(q) {
            ent <- R$nombres[grepl(paste0("\\b", q, "\\b"), R$nombres)]
            !any(vapply(ent, function(n) grepl(n, p, fixed = TRUE), NA))
        }, NA))
    }, NA)
}

# ¿Se excluye el texto? Categoría especial en primera persona, violencia o
# tercero sin vida pública. Devuelve el motivo (o "" si pasa).
.bld_excluir <- function(x, R) {
    p <- .bld_plano(x)
    mot <- rep("", length(x))
    for (i in seq_len(nrow(R$csv))) {
        h <- mot == "" & grepl(R$csv$regex[i], p, perl = TRUE)
        mot[h] <- R$csv$tipo[i]
    }
    h <- mot == "" & grepl(R$lex, p, perl = TRUE)
    mot[h] <- "violencia"
    h <- mot == ""
    mot[h][.bld_pila(x[h], R)] <- "nombre_pila"
    h <- mot == ""
    mot[h][.bld_tercero(x[h], R$nombres)] <- "tercero"
    mot
}

# Recorta a cita breve y retira contacto: reglas públicas de datos personales
# (con las de perfil, más estrictas) y, además, correos, teléfonos, enlaces y
# @menciones, que en una cita no hacen falta.
.bld_texto <- function(x, R = .bl_dp_reglas_perfil()) {
    if (!length(x)) return(x)
    x <- as.character(x)
    x[is.na(x)] <- ""
    x <- .sin_datos_personales(x, R)
    x <- gsub("[[:alnum:]._%+-]+ ?(@|\\(at\\)) ?[[:alnum:].-]+\\.[a-z]{2,}",
              "[contacto retirado]", x, ignore.case = TRUE, perl = TRUE)
    x <- gsub("(https?://|www\\.)[^[:space:]]+", "[enlace]", x,
              ignore.case = TRUE, perl = TRUE)
    x <- gsub("@[[:alnum:]_.]+", "@…", x, perl = TRUE)
    x <- gsub("(\\+?[0-9][ .-]?){9,}", "[contacto retirado]", x, perl = TRUE)
    x <- gsub("(?i)\\b(calle|c/|avda\\.?|avenida|plaza|paseo)\\s+[^,.;]{2,40}"
              , "[dato retirado]", x, perl = TRUE)
    trimws(gsub("[[:space:]]+", " ", x))
}

.bld_corte <- function(x) {
    long <- !is.na(x) & nchar(x) > .BLD_MAX_TEXTO
    x[long] <- paste0(trimws(substr(x[long], 1L, .BLD_MAX_TEXTO)), "…")
    x
}

# Texto publicable (o NA): limpio, sin marcas de retirada y sin exclusión
.bld_citable <- function(x, R, Rt) {
    y <- .bld_texto(x, R)
    ok <- nzchar(y) & !grepl("\\[(dato|contacto|enlace)", y) &
        .bld_excluir(y, Rt) == ""
    y[!ok] <- NA_character_
    .bld_corte(y)
}

# Fecha solo con el día (a mediodía UTC, que es lo que la página sabe leer)
.bld_dia <- function(t) {
    if (is.null(t)) return(NULL)
    paste0(substr(t, 1L, 10L), "T12:00:00Z")
}

# Fecha de un texto: solo el mes («AAAA-MM»; la página la muestra como mes)
.bld_mes <- function(t) {
    if (is.null(t)) return(NULL)
    substr(t, 1L, 7L)
}

# Cifra en tramo (límite inferior del tramo), no exacta
.bld_banda <- function(x) {
    if (is.null(x) || is.na(x)) return(x)
    max(.BLD_TRAMOS[.BLD_TRAMOS <= x], 0)
}

# Seudónimo propio de la demo: sal nueva, que no está en ningún archivo.
.bld_seud <- function(id, sal) {
    alf <- c(LETTERS[LETTERS != "O" & LETTERS != "I"], 2:9)
    vapply(id, function(i) {
        h <- digest::digest(paste0(sal, i), "sha256", serialize = FALSE)
        b <- strtoi(substring(h, seq(1, 11, 2), seq(2, 12, 2)), 16L)
        paste0("Perfil-", paste(alf[b %% length(alf) + 1L], collapse = ""))
    }, "", USE.NAMES = FALSE)
}

# Cita de una ficha: fecha con el mes, texto recortado; sin id de mensaje,
# vídeo, enlace ni contexto, y nunca mensajes con marcas ni excluidos.
.bld_ultimos <- function(u, R, Rt) {
    u <- Filter(function(m) !length(m$marcas) && !isTRUE(m$r), u)
    if (!length(u)) return(list())
    tx <- .bld_citable(vapply(u, function(m) m$texto %nulo% "", ""), R, Rt)
    u <- u[!is.na(tx)]
    tx <- tx[!is.na(tx)]
    k <- utils::head(which(!duplicated(tx)), .BLD_MAX_MSJ)
    lapply(k, function(i) list(
        id = NULL, v = NULL, t = .bld_mes(u[[i]]$t), r = FALSE,
        texto = tx[i], marcas = list(),
        me_gusta = .bld_banda(u[[i]]$me_gusta), url = NULL, tipo = NULL,
        ctx = NULL))
}

# `reacciona`: sin id de vídeo; se suma por canal (público) o por tipo
.bld_reacciona <- function(r, videos) {
    if (!length(r)) return(list())
    et <- vapply(r, function(z) {
        if (!is.null(z$v)) (videos[[z$v]][[2]] %nulo% "") else ""
    }, "")
    n <- vapply(r, function(z) as.numeric(z$n %nulo% 1), 1)
    sal <- list()
    for (i in seq_along(r)) {
        if (nzchar(et[i])) {
            k <- paste("canal", et[i])
            ti <- "vídeos del canal"
        } else {
            k <- paste("x", r[[i]]$t, r[[i]]$s)
            ti <- r[[i]]$t %nulo% ""
        }
        if (is.null(sal[[k]]))
            sal[[k]] <- list(t = ti, s = r[[i]]$s, c = et[i], n = 0)
        sal[[k]]$n <- sal[[k]]$n + n[i]
    }
    sal <- sal[order(-vapply(sal, function(z) z$n, 1))]
    unname(lapply(sal, function(z) {
        o <- list(t = z$t, n = z$n)
        if (nzchar(z$c)) o$canal <- z$c
        if (!is.null(z$s)) o$s <- z$s
        o
    }))
}

# `responde_a` / `le_responden`: solo el número, sin seudónimos
.bld_dialogo <- function(l) {
    if (!length(l)) return(list())
    list(list(u = "otros perfiles",
              n = sum(vapply(l, function(z) as.numeric(z$n %nulo% 1), 1))))
}

# Ficha mínima: sin nombre, usuario, foto, lugar, descripción ni enlaces; con
# seudónimo nuevo, fechas con el día y audiencias en tramos.
.bld_ficha <- function(f, nuevo, videos, R, Rt, red = "") {
    # solo YouTube: de un perfil de X no sale ningún texto literal
    ult <- if (red == "youtube") .bld_ultimos(f$ultimos, R, Rt) else list()
    rea <- .bld_reacciona(f$reacciona, videos)
    f$publica <- FALSE
    f$id <- f$usuario <- nuevo
    for (k in c("nombre", "url", "foto", "pais", "descripcion"))
        f[k] <- list(NULL)
    f$enlaces <- list()
    if (!is.null(f$alta)) f$alta <- substr(f$alta, 1L, 4L)
    for (k in c("visto", "consultado")) f[[k]] <- .bld_dia(f[[k]])
    for (k in c("seguidores", "siguiendo", "vistas", "videos", "publicaciones"))
        if (!is.null(f[[k]])) f[[k]] <- .bld_banda(f[[k]])
    for (k in c("primero", "ultimo"))
        if (!is.null(f$actividad[[k]]))
            f$actividad[[k]] <- .bld_dia(f$actividad[[k]])
    f$ultimos <- ult
    f$reacciona <- rea
    f$responde_a <- .bld_dialogo(f$responde_a)
    f$le_responden <- .bld_dialogo(f$le_responden)
    f
}

# Hash de bloque: el mismo que la página (`digest2int` módulo n de bloques).
.bld_bloque <- function(s, n) digest::digest2int(s, 0L) %% n

#' Muestra de SOCIAL-LAB para la minibase de demostración
#'
#' Escribe `dir/botlab/` con unos 20-30 perfiles seudonimizados (varias redes
#' y letras de SOCIESCORE), sus puntuaciones, mensajes recortados y el análisis
#' de citas como agregados de entidades públicas. No lee la base.
#' @param dir carpeta de salida de la demo (por defecto `data/demo/datos`)
#' @param origen carpeta exportada de SOCIAL-LAB
#' @param por_grupo máximo de perfiles por letra y red
#' @param entidades número de entidades públicas de citas que se conservan
#' @param semilla semilla del muestreo (la muestra es reproducible)
#' @param sal sal de los seudónimos de la demo; por defecto se genera al azar
#'   en cada llamada y no se guarda en ningún sitio (no enlazan con la web)
#' @return invisible: lista con `perfiles`, `entidades`, `textos` y `dir`.
#' @export
demo_botlab <- function(dir = "data/demo/datos", origen = "web/datos/botlab",
                        por_grupo = c(youtube = 4L, x = 3L), entidades = 40L,
                        semilla = 24L, sal = NULL) {
    jl <- function(f) jsonlite::fromJSON(file.path(origen, f),
                                         simplifyVector = FALSE)
    esc <- function(o, f) jsonlite::write_json(
        o, f, auto_unbox = TRUE, null = "null", na = "null", digits = NA)
    if (is.null(sal)) {
        set.seed(NULL)
        sal <- paste(sample(c(letters, 0:9), 40L, TRUE), collapse = "")
    }
    sal_dp <- .bl_dp_reglas_perfil()
    Rt <- .bld_reglas(origen = origen)
    sal_dir <- file.path(dir, "botlab")
    unlink(sal_dir, recursive = TRUE)
    dir.create(file.path(sal_dir, "bloques"), recursive = TRUE)
    dir.create(file.path(sal_dir, "menciones", "e"), recursive = TRUE)

    idx <- jl("indice.json")
    pts <- jl("puntos.json")
    nbl <- idx$bloques
    ret <- tryCatch(.bl_retiradas(), error = function(e) NULL)

    # --- candidatos: seudónimos, sin «comparte datos», con huella ---
    filas <- idx$filas
    fid <- vapply(filas, function(x) x[[1]], "")
    comp <- vapply(filas, function(x) isTRUE(x[[5]] == 1), NA)
    red <- vapply(filas, function(x) idx$redes[[x[[4]] + 1L]], "")
    nota <- unlist(pts$nota)
    ejes <- unlist(pts$ejes_n)
    pid <- unlist(pts$id)
    ok <- startsWith(fid, "Perfil-") & !comp
    if (!is.null(ret) && nrow(ret))
        ok <- ok & !.bl_es_retirada(red, fid, ret = ret)
    cache <- new.env()
    leer_ficha <- function(i) {
        b <- .bld_bloque(fid[i], nbl)
        k <- as.character(b)
        if (is.null(cache[[k]])) cache[[k]] <- jsonlite::fromJSON(
            file.path(origen, "bloques",
                      sprintf("%0*d.json", max(3L, nchar(nbl - 1L)), b)),
            simplifyVector = FALSE)
        for (f in cache[[k]]) if (identical(f$id, fid[i])) return(f)
        NULL
    }
    # ficha apta: sin marcas de gravedad ni audiencia que la delate
    apta <- function(f) !is.null(f) && !length(f$graves) &&
        !isTRUE(f$publica) && (f$seguidores %nulo% 0) < .BLD_MAX_SEGUIDORES
    set.seed(semilla)
    cand <- sample(which(ok & fid %in% pid[ejes >= 4L & !is.na(nota)]))
    nota_c <- nota[match(fid[cand], pid)]
    cuota <- integer()
    elegidos <- list()
    videos <- idx$videos
    for (j in seq_along(cand)) {
        i <- cand[j]
        g <- paste(nota_c[j], red[i])
        tope <- por_grupo[[red[i]]]
        if (is.null(tope) || sum(cuota[names(cuota) == g]) >= tope) next
        f <- leer_ficha(i)
        if (!apta(f)) next
        cuota[g] <- sum(cuota[names(cuota) == g]) + 1L
        elegidos[[length(elegidos) + 1L]] <- list(i = i, f = f)
        if (length(elegidos) >= 30L) break
    }
    ii <- vapply(elegidos, function(e) e$i, 1L)
    ii <- ii[order(-vapply(filas[ii], function(x) x[[3]], 1))]
    elegidos <- elegidos[match(ii, vapply(elegidos, function(e) e$i, 1L))]
    ids <- fid[ii]
    nuevos <- .bld_seud(ids, sal)
    elegidos <- lapply(seq_along(elegidos), function(k) list(
        i = elegidos[[k]]$i,
        f = .bld_ficha(elegidos[[k]]$f, nuevos[k], videos, sal_dp, Rt,
                        red[elegidos[[k]]$i])))

    # --- bloques, índice y puntos ---
    bl <- vapply(nuevos, .bld_bloque, 1, n = nbl)
    pad <- max(3L, nchar(nbl - 1L))
    for (b in unique(bl)) {
        fs <- lapply(elegidos[bl == b], function(e) e$f)
        esc(fs, file.path(sal_dir, "bloques", sprintf("%0*d.json", pad, b)))
    }
    nf <- lapply(seq_along(ii), function(k) {
        x <- filas[[ii[k]]]
        list(nuevos[k], NULL, .bld_banda(x[[3]]), x[[4]], NULL)
    })
    esc(list(generado = substr(idx$generado, 1L, 10L), bloques = nbl,
             redes = idx$redes, no_politica = list(), filas = nf,
             videos = setNames(list(), character())),
        file.path(sal_dir, "indice.json"))
    m <- match(ids, pid)
    cols <- setdiff(names(pts), c("id", "eco", "generado"))
    pm <- c(list(generado = substr(pts$generado, 1L, 10L),
                 id = as.list(nuevos)),
            lapply(pts[cols], function(v) v[m]))
    pm$eco <- pts$eco
    esc(pm, file.path(sal_dir, "puntos.json"))
    file.copy(file.path(origen, "referencia.json"),
              file.path(sal_dir, "referencia.json"), overwrite = TRUE)

    # --- citas: agregados de entidades públicas ---
    mi <- jl("menciones/indice.json")
    en <- mi$entes
    en <- en[order(-vapply(en, function(x) x[[4]], 1))]
    en <- utils::head(en, entidades)
    mi$entes <- en
    esc(mi, file.path(sal_dir, "menciones", "indice.json"))
    file.copy(file.path(origen, "menciones", "postura.json"),
              file.path(sal_dir, "menciones", "postura.json"),
              overwrite = TRUE)
    aut_ok <- new.env()
    autor_apto <- function(a) {
        if (!is.null(aut_ok[[a]])) return(aut_ok[[a]])
        i <- match(a, fid)
        r <- !is.na(i) && ok[i] && apta(leer_ficha(i))
        aut_ok[[a]] <- r
        r
    }
    n_ej <- 0L
    for (x in en) {
        e <- jl(file.path("menciones", "e", paste0(x[[1]], ".json")))
        aut <- vapply(e$ejemplos, function(z) z$autor %nulo% "", "")
        h <- startsWith(aut, "Perfil-") & vapply(e$ejemplos, function(z)
            !isTRUE(z$implicito) && identical(z$f, "yt"), NA)
        h[h] <- vapply(aut[h], autor_apto, NA)
        eje <- e$ejemplos[h]
        tx <- if (length(eje)) .bld_citable(
            vapply(eje, function(z) z$texto %nulo% "", ""), sal_dp, Rt)
        eje <- eje[!is.na(tx)]
        tx <- tx[!is.na(tx)]
        k <- utils::head(seq_along(eje), .BLD_MAX_MSJ)
        e$ejemplos <- lapply(k, function(i) {
            z <- eje[[i]]
            z$texto <- tx[i]
            z$url <- NULL
            z$fecha <- .bld_mes(z$fecha)
            z$autor <- .bld_seud(z$autor, sal)
            z
        })
        n_ej <- n_ej + length(k)
        e$autores <- lapply(unique(vapply(e$ejemplos, function(z) z$autor,
                                          "")), function(a) {
            list(n = sum(vapply(e$ejemplos, function(z) z$autor == a, NA)),
                 nombre = a, red = "YouTube")
        })
        e$huella <- NULL
        e$motivo <- NULL   # título y canal del vídeo del día (C6)
        esc(e, file.path(sal_dir, "menciones", "e", paste0(x[[1]], ".json")))
    }
    n_pf <- sum(vapply(elegidos, function(e) length(e$f$ultimos), 1L))
    message("demo_botlab: ", length(ids), " perfiles (", n_pf, " mensajes), ",
            length(en), " entidades (", n_ej, " ejemplos) en ", sal_dir)
    invisible(list(perfiles = nuevos, entidades = vapply(en, `[[`, "", 1L),
                   textos = n_pf + n_ej, dir = sal_dir))
}
