# =============================================================================
# botlab_seudonimos.R — SOCIAL-LAB: seudónimos de particulares, cuentas con
# nombre y perfiles excluidos (sin verificar)
#
# Lo llama procesos/40_publicar/diario.R; lanzador a mano:
# procesos/40_publicar/botlab_seudonimos.R.
# =============================================================================

# Alfabeto sin vocales ni 0/1 (sin palabras ni confusiones)
.BLS_ALF <- strsplit("BCDFGHJKLMNPQRSTVWXZ23456789", "")[[1]]

# Ruta de la sal: primero en la carpeta privada ($REALIDAD_PRIVADO/botlab/),
# si no en la de siempre (~/.config/realidad/botlab_sal). Nunca se imprime.
.bls_ruta_sal <- function() {
    cand <- c(file.path(.dir_privado(), "botlab", "botlab_sal"),
              path.expand("~/.config/realidad/botlab_sal"))
    hay <- cand[file.exists(cand)]
    if (length(hay)) hay[1] else cand[1]
}

# La sal como texto (64 hex). Si no existe en ningún sitio, se crea en la
# carpeta privada con permisos 600 (como hacía el .py en ~/.config): ojo, una
# sal nueva cambia todos los seudónimos.
.bls_sal <- function() {
    ruta <- .bls_ruta_sal()
    if (!file.exists(ruta)) {
        dir.create(dirname(ruta), recursive = TRUE, mode = "0700",
                   showWarnings = FALSE)
        old <- Sys.umask("077")
        on.exit(Sys.umask(old), add = TRUE)
        writeLines(paste(as.character(openssl::rand_bytes(32)), collapse = ""),
                   ruta)
        Sys.chmod(ruta, "0600")
    }
    .py_strip(paste(readLines(ruta, warn = FALSE), collapse = "\n"))
}

# Códigos de 12 caracteres: HMAC-SHA256(sal, "red|id_red") como entero
# grande, en base 28 con .BLS_ALF, de la cifra menos significativa a la más
# (como el `divmod` del .py). Vectorizado.
.bls_codigo <- function(sal, red, id_red) {
    h <- unclass(openssl::sha256(enc2utf8(paste0(red, "|", id_red)), key = sal))
    n <- length(h)
    if (!n) return(character(0))
    b <- matrix(strtoi(substring(rep(h, each = 32),
                                 seq(1, 63, 2), seq(2, 64, 2)), 16L),
                nrow = n, byrow = TRUE)
    out <- character(n)
    for (k in 1:12) {
        vivo <- rowSums(b) > 0
        if (!any(vivo)) break
        r <- numeric(n)
        for (j in 1:32) {
            cur <- r * 256 + b[, j]
            b[, j] <- cur %/% 28
            r <- cur %% 28
        }
        out[vivo] <- paste0(out[vivo], .BLS_ALF[r[vivo] + 1])
    }
    out
}

# `norm()` del .py: sin espacios a los lados, sin «@» delante, minúsculas
.bls_norm <- function(s) {
    s[is.na(s)] <- ""
    stringi::stri_trans_tolower(sub("^@+", "", .py_strip(s)))
}

# CSV de modelo/botlab (todo texto), vacío si es opcional y no está
.bls_csv <- function(raiz, nombre, opcional = FALSE) {
    ruta <- file.path(raiz, "modelo", "botlab", nombre)
    if (opcional && !file.exists(ruta)) return(NULL)
    .csv_leer(ruta)
}

# (red, cuenta) de los entes con ficha en el extracto local de Wikidata
# (P2002 → x, P2397 → youtube, P11245 → youtube_h)
.bls_cuentas_wikidata <- function(raiz) {
    ruta <- file.path(raiz, "fuentes/WIKIDATA/extracto/ficha.tsv.gz")
    if (!file.exists(ruta)) return(character(0))
    lin <- system2("sh", c("-c", shQuote(sprintf(
        "zcat %s | LC_ALL=C grep -E %s", shQuote(ruta),
        shQuote("^[^\t]*\t(P2002|P2397|P11245)\t")
    ))), stdout = TRUE)
    Encoding(lin) <- "UTF-8"
    p <- stringi::stri_split_fixed(lin, "\t")
    p <- p[lengths(p) > 3]
    prop <- vapply(p, `[`, "", 2)
    v <- vapply(p, `[`, "", 4)
    ok <- nzchar(v)
    prop <- prop[ok]
    v <- v[ok]
    red <- c(P2002 = "x", P2397 = "youtube", P11245 = "youtube_h")[prop]
    cu <- ifelse(prop == "P2397", .py_strip(v), .bls_norm(v))
    unique(paste(red, cu, sep = "\001"))
}

# Primera regla (por orden) que casa con cada texto: id y categoría, o NA
.bls_primera <- function(texto, reglas) {
    rid <- rep(NA_character_, length(texto))
    cat_ <- rep(NA_character_, length(texto))
    for (k in seq_len(nrow(reglas))) {
        libre <- which(is.na(rid))
        if (!length(libre)) break
        si <- libre[grepl(paste0("(*UCP)(?i)", reglas$patron[k]), texto[libre],
                          perl = TRUE)]
        rid[si] <- reglas$id[k]
        cat_[si] <- reglas$categoria[k]
    }
    list(id = rid, categoria = cat_)
}

#' Tabla de seudónimos de SOCIAL-LAB
#'
#' Escribe `data/botlab/seudonimos.tsv` (local, fuera de la web y de git,
#' permisos 600): una fila por cuenta de `perfil_red` con red, id_red,
#' usuario, seudonimo, publica (1 = relevancia pública: sale con su
#' nombre), motivo_publica, excluida (1 = no sale en la web) y
#' motivo_exclusion. Lo leen R/botlab.R (`botlab_exportar_perfiles()`),
#' R/x_api.R y
#' procesos/30_analizar/botlab_menciones.py. Solo lee la base y los
#' extractos locales; sin red.
#'
#' SEUDÓNIMO = «Perfil-» + 6 caracteres (8 si colisiona) de
#' HMAC-SHA256(sal, red|id_red). La sal (64 hex) vive fuera del
#' repositorio: en `$REALIDAD_PRIVADO/botlab/botlab_sal` o, mientras no se
#' mueva allí, en `~/.config/realidad/botlab_sal` (600). Sin ella el
#' seudónimo no se puede rehacer ni volver al usuario o al id. NUNCA se
#' imprime ni se escribe en otro sitio. Si se pierde o cambia, todos los
#' seudónimos cambian (los enlaces ?u= antiguos mueren).
#'
#' CUENTA CON NOMBRE (publica = 1), por este orden de reglas públicas:
#' 1. `modelo/botlab/cuentas_publicas.csv` (a mano, público) y
#'    `cuentas_publicas_local.csv` (a mano, fuera del repositorio);
#' 2. canal vigilado por el proyecto (tabla canal: x, youtube, bluesky; no
#'    de baja);
#' 3. cuenta de X o canal de YouTube de un ente con ficha en Wikidata (P2002,
#'    P2397, P11245 del extracto local);
#' 4. canal que ha publicado un vídeo que recoge el proyecto
#'    (`yt_video.canal_yt`).
#'
#' EXCLUIDA (excluida = 1): reglas de `modelo/botlab/exclusion_perfiles.csv`
#' (menores que se declaran tales y categorías especiales del art. 9 RGPD
#' declaradas en la descripción). Las cuentas con nombre no se excluyen.
#' @param db base (solo lectura)
#' @param salida TSV de salida
#' @param raiz raíz del proyecto
#' @return invisible: data.frame escrito
#' @export
botlab_seudonimos <- function(db = file.path(.raiz(), "data/realidad.sqlite"),
                              salida = file.path(.raiz(),
                                                 "data/botlab/seudonimos.tsv"),
                              raiz = .raiz()) {
    c <- db_conectar(db, solo_lectura = TRUE)
    on.exit(DBI::dbDisconnect(c))
    q <- function(sql) DBI::dbGetQuery(c, sql)
    sal <- .bls_sal()
    perf <- q("SELECT red, id_red, usuario, descripcion FROM perfil_red")
    # --- relevancia pública
    man <- rbind(.bls_csv(raiz, "cuentas_publicas.csv"),
                 .bls_csv(raiz, "cuentas_publicas_local.csv", TRUE))
    manual <- character(0)
    if (!is.null(man) && nrow(man)) {
        k <- paste(stringi::stri_trans_tolower(.py_strip(man$red)),
                   .bls_norm(man$cuenta), sep = "\001")
        manual <- stats::setNames(.py_strip(man$motivo), k)
        manual <- manual[!duplicated(names(manual), fromLast = TRUE)]
    }
    can <- q(paste0(
        "SELECT plataforma, url FROM canal WHERE estado <> 'baja' AND ",
        "plataforma IN ('x','youtube','bluesky')"
    ))
    url <- ifelse(is.na(can$url), "", can$url)
    canales <- character(0)
    m1 <- regmatches(url, regexec("(?:x|twitter)\\.com/([A-Za-z0-9_]+)", url,
                                  perl = TRUE))
    m2 <- regmatches(url, regexec("(*UCP)youtube\\.com/channel/([\\w-]+)",
                                  url, perl = TRUE))
    m3 <- regmatches(url, regexec("youtube\\.com/@([^/?#]+)", url, perl = TRUE))
    for (i in seq_along(url)) {
        if (can$plataforma[i] == "x" && length(m1[[i]])) {
            canales <- c(canales, paste0("x\001", .bls_norm(m1[[i]][2])))
        }
        if (can$plataforma[i] == "youtube" && length(m2[[i]])) {
            canales <- c(canales, paste0("youtube\001", m2[[i]][2]))
        }
        if (can$plataforma[i] == "youtube" && length(m3[[i]])) {
            canales <- c(canales, paste0("youtube_h\001",
                                         .bls_norm(m3[[i]][2])))
        }
    }
    wd <- .bls_cuentas_wikidata(raiz)
    videos <- q(paste0(
        "SELECT DISTINCT canal_yt FROM yt_video WHERE canal_yt IS NOT NULL"
    ))$canal_yt
    red <- perf$red
    idr <- ifelse(is.na(perf$id_red), "", perf$id_red)
    u <- .bls_norm(perf$usuario)
    k1 <- paste(red, .bls_norm(idr), sep = "\001")
    k2 <- paste(red, u, sep = "\001")
    pub <- rep("", nrow(perf))
    pon <- function(cond, motivo) {
        i <- which(!nzchar(pub) & cond)
        pub[i] <<- if (length(motivo) > 1) motivo[i] else motivo
    }
    pon(k1 %in% names(manual), paste0("excepción manual: ", manual[k1]))
    pon(k2 %in% names(manual), paste0("excepción manual: ", manual[k2]))
    vig <- "canal vigilado por el proyecto"
    ex <- red == "x"
    yt <- red == "youtube"
    pon(ex & paste0("x\001", u) %in% canales, vig)
    pon(ex & paste0("x\001", u) %in% wd,
        "ente con ficha en Wikidata (cuenta de X)")
    # en YouTube, por este orden: canal vigilado (id, @), Wikidata (id, @)
    # y canal con vídeos; en X lo de arriba
    pend <- yt & !nzchar(pub)
    sig <- rep("", nrow(perf))
    sig[pend & paste0("youtube\001", idr) %in% canales] <- vig
    r <- pend & !nzchar(sig)
    sig[r & paste0("youtube_h\001", u) %in% canales] <- vig
    wdt <- "ente con ficha en Wikidata (canal de YouTube)"
    r <- pend & !nzchar(sig)
    sig[r & paste0("youtube\001", idr) %in% wd] <- wdt
    r <- pend & !nzchar(sig)
    sig[r & paste0("youtube_h\001", u) %in% wd] <- wdt
    r <- pend & !nzchar(sig)
    sig[r & idr %in% videos] <-
        "canal que publica vídeos recogidos por el proyecto"
    pub[pend] <- sig[pend]
    # --- exclusiones (la primera marca de cada cuenta manda)
    reg <- .bls_csv(raiz, "exclusion_perfiles.csv")
    campos <- strsplit(reg$campo, "|", fixed = TRUE)
    rd <- reg[vapply(campos, function(x) "descripcion" %in% x, TRUE), ]
    rt <- reg[vapply(campos, function(x) "texto" %in% x, TRUE), ]
    marcas <- list()
    d <- perf$descripcion
    hay <- which(!is.na(d) & nzchar(d))
    p1 <- .bls_primera(d[hay], rd)
    marcas[[1]] <- data.frame(k = paste(red[hay], idr[hay], sep = "\001"),
                              id = p1$id, cat = p1$categoria)
    co <- q(paste0(
        "SELECT autor_yt, texto FROM yt_comentario WHERE autor_yt IS NOT ",
        "NULL AND texto IS NOT NULL"
    ))
    p2 <- .bls_primera(co$texto, rt)
    marcas[[2]] <- data.frame(k = paste0("youtube\001", co$autor_yt),
                              id = p2$id, cat = p2$categoria)
    rm(co)
    xs <- q(paste0(
        "SELECT id_red, usuario FROM perfil_red WHERE red='x' AND usuario ",
        "IS NOT NULL"
    ))
    xid <- stats::setNames(xs$id_red, stringi::stri_trans_tolower(xs$usuario))
    xid <- xid[!duplicated(names(xid), fromLast = TRUE)]
    px <- q(paste0(
        "SELECT autor_red, texto FROM publicacion WHERE red='x' AND texto ",
        "IS NOT NULL"
    ))
    au <- stringi::stri_trans_tolower(ifelse(is.na(px$autor_red), "",
                                             px$autor_red))
    i <- xid[au]
    px <- px[!is.na(i), ]
    i <- i[!is.na(i)]
    p3 <- .bls_primera(px$texto, rt)
    marcas[[3]] <- data.frame(k = paste0("x\001", unname(i)), id = p3$id,
                              cat = p3$categoria)
    mk <- do.call(rbind, marcas)
    mk <- mk[!is.na(mk$id), ]
    mk <- mk[!duplicated(mk$k), ]
    excl <- stats::setNames(sprintf("%s (%s)", mk$id, mk$cat), mk$k)
    # --- seudónimos (6 caracteres; 8 si dos cuentas coinciden)
    kk <- paste(red, idr, sep = "\001")
    uk <- !duplicated(kk)
    cod_u <- .bls_codigo(sal, red[uk], idr[uk])
    cod <- cod_u[match(kk, kk[uk])]
    rep6 <- table(substr(cod_u, 1, 6))
    n <- ifelse(rep6[substr(cod, 1, 6)] == 1, 6L, 8L)
    e <- ifelse(nzchar(pub), NA_character_, excl[kk])
    filas <- data.frame(
        red = red, id_red = idr,
        usuario = ifelse(is.na(perf$usuario), "", perf$usuario),
        seudonimo = paste0("Perfil-", substr(cod, 1, n)),
        publica = as.integer(nzchar(pub)), motivo_publica = pub,
        excluida = as.integer(!is.na(e)),
        motivo_exclusion = ifelse(is.na(e), "", e), stringsAsFactors = FALSE
    )
    dir.create(dirname(salida), recursive = TRUE, showWarnings = FALSE)
    tmp <- paste0(salida, ".tmp")
    old <- Sys.umask("077")
    .csv_escribir(filas, tmp, sep = "\t", eol = "\n")
    Sys.umask(old)
    Sys.chmod(tmp, "0600")
    file.rename(tmp, salida)
    .bls_resumen(filas)
    invisible(filas)
}

# Cifras como las daba el .py
.bls_resumen <- function(f) {
    nn <- nrow(f)
    np <- sum(f$publica)
    cat(sprintf(paste0("cuentas: %d · con nombre: %d (X %d, YouTube %d) · ",
                       "seudónimo: %d · excluidas: %d\n"),
                nn, np, sum(f$publica[f$red == "x"]),
                sum(f$publica[f$red == "youtube"]), nn - np, sum(f$excluida)))
    dic <- function(x) {
        t <- table(factor(x, levels = unique(x)))
        paste0("{", paste0("'", names(t), "': ", t, collapse = ", "), "}")
    }
    cat("motivos de nombre: ",
        dic(sub(":.*$", "", f$motivo_publica[f$publica == 1])), "\n", sep = "")
    cat("excluidas por regla: ", dic(f$motivo_exclusion[f$excluida == 1]),
        "\n", sep = "")
    cat("seudónimos distintos: ", length(unique(f$seudonimo)), " de ", nn,
        "\n", sep = "")
}

#' Seudónimo de una cuenta o cuenta de un seudónimo (solo local)
#'
#' Como `botlab_seudonimos.py --de red cuenta` y `--inverso Perfil-XXXXXX`:
#' lee `data/botlab/seudonimos.tsv` y escribe lo que encuentra.
#' @param red red (`x`, `youtube`…), para `de`
#' @param cuenta id o @usuario, para `de`
#' @param seudonimo seudónimo, para el inverso
#' @param ruta tabla de seudónimos
#' @return invisible: filas encontradas
#' @export
botlab_seudonimo_buscar <- function(
    red = NULL, cuenta = NULL, seudonimo = NULL,
    ruta = file.path(.raiz(), "data/botlab/seudonimos.tsv")
) {
    t <- .csv_leer(ruta, sep = "\t")
    if (!is.null(seudonimo)) {
        r <- t[tolower(t$seudonimo) == tolower(seudonimo), ]
        for (i in seq_len(nrow(r))) {
            cat(r$red[i], " ", r$id_red[i], " ", r$usuario[i], "\n", sep = "")
        }
    } else {
        qn <- .bls_norm(cuenta)
        r <- t[t$red == red & (.bls_norm(t$id_red) == qn |
                                   .bls_norm(t$usuario) == qn), ]
        for (i in seq_len(nrow(r))) {
            cat(r$seudonimo[i], " ",
                if (r$publica[i] == "1") "con nombre" else "seudónimo", "\n",
                sep = "")
        }
    }
    invisible(r)
}
