# Amplitud de SOCIESCORE (sin verificar; versión vigente en R/botlab.R).
# Matrix (matrices dispersas), igraph (Leiden), stats (hclust) y parallel
# (semillas y comentaristas en paralelo).
#
# - Semejanza graduada: S entre dos agrupaciones es el coseno de sus perfiles
#   de audiencia (`.amp_sim_bloques()`); comentar en dos agrupaciones cercanas
#   es menos amplio que en dos lejanas; dentro de una, 1. Con
#   `amp_s = "cero"` en `.BL40()`, S = 0 entre agrupaciones.
# - Partes de la validación cruzada fijas por cuenta (`.amp_fold()`), para
#   que la Amplitud no cambie de un día a otro por azar.
# - Las respuestas de YouTube cuentan para medir a la cuenta (se usa el canal
#   del vídeo), pero el mapa de ecosistemas se aprende solo con comentarios de
#   primer nivel (`mapa_respuestas = FALSE`): con ellas cambian el número y la
#   composición de los ecosistemas. `amp_respuestas = FALSE` las deja fuera.
#
# ¿Reparte la cuenta sus comentarios de YouTube (primer nivel y respuestas)
# entre ecosistemas de canales o los concentra en uno?
#  1. B = cuentas × canales (comentó o no); proyección con BiCM (Saracco et al.
#   2017): pares de canales con más cuentas en común que el azar,
#     por aproximación normal refinada (Volkova) o Poisson si λ < 10, y
# corrección de Benjamini-Hochberg al 1 %. El punto fijo del BiCM se
#     resuelve por clases de grado (las cuentas del mismo grado comparten x_i):
# el mismo resultado con unas 4.000 veces menos celdas.
#  2. Leiden (modularidad, igraph::cluster_leiden) con `semillas` semillas y
#   consenso por co-asociación (hclust medio, corte a 0,5).
#  3. Pertenencia gradual de cada canal a cada ecosistema, afinidades S = V V' y
#   c = 1 − π' S π.
#  4. Q_r por validación cruzada en 5 partes (la estructura se aprende sin las
#   cuentas de la parte que se mide), con su intervalo del 90 %
#     (Dirichlet-multinomial). Amplitud bruta = 100 × mín(1, Q_r / umbral).
# Escribe data/botlab/amplitud/{cuentas.tsv, ecosistemas.json, hecho.txt} (el
# mismo formato que el script de Python).

.amp_cargar <-
    function(base, raiz = ".", respuestas = TRUE, hasta = NULL, excluir = NULL)
        {
        con <- db_conectar(base, solo_lectura = TRUE)
        on.exit(DBI::dbDisconnect(con))
        d <- data.table::as.data.table(DBI::dbGetQuery(con, paste0(
            "
                SELECT c.id, c.autor_yt autor, c.video_id, v.canal_yt canal,
                    v.canal_nombre cn, c.padre_id IS NOT NULL resp
                FROM yt_comentario c
                JOIN yt_video v ON v.id = c.video_id
                WHERE c.autor_yt IS NOT NULL AND c.desaparecido_en IS NULL AND
                    v.canal_yt IS NOT NULL AND c.autor_yt <> v.canal_yt",
            if (!is.null(hasta)) " AND c.visto_primero <= ?"
        ), params = if (!is.null(hasta)) list(hasta)))
        d[, resp := resp == 1L]
        # comentarios que no cuentan (insulto sin argumento fuera del
        # ecosistema principal; `.amp_hostiles_fuera()`)
        if (length(excluir)) d <- d[!id %in% excluir]
        if (!respuestas) d <- d[resp == FALSE]
        fuera <- utils::read.csv(
            file.path(raiz, "modelo/botlab/videos_fuera.csv"),
            stringsAsFactors = FALSE
        )$video_id
        d <- d[!video_id %in% fuera]
        sd <- data.table::fread(
            file.path(raiz, "data/botlab/seudonimos.tsv"),
            sep = "\t", colClasses = "character", quote = ""
        )
        d <- d[!autor %in% sd[red == "youtube" & excluida == "1", id_red]]
        autores <- sort(unique(d$autor), method = "radix")
        canales <- sort(unique(d$canal), method = "radix")
        d[, `:=`(i = match(autor, autores), c = match(canal, canales))]
        cn <- d[!duplicated(c), cn][order(d[!duplicated(c), c])]
        # dos canales distintos pueden llamarse igual: se distingue con el id
        rep <- table(cn)
        nom <- ifelse(
            rep[cn] > 1, paste0(cn, " (", substr(canales, 1, 6), ")"), cn
        )
        list(d = d, autores = autores, nombres = unname(nom), canales = canales)
    }

# Comentarios de YouTube que son insulto sin argumento (<
# `amp_hostil_pal` palabras) y caen fuera del ecosistema principal de su autor.
# Hostil = peso de tono >= 0,5 (clasificador
# local + léxicos `tono_lex`) o léxico hostil (descalifica, ataque, etiqueta,
# amenaza, emojis de asco u odio); sin argumento = ninguna señal de «da razones»
# (conectores, cifra con unidad,
# comillas; >= 8 palabras). Sin ecosistema principal, todo el insulto sin
# argumento queda fuera. Devuelve los id de comentario.
.amp_hostiles_fuera <- function(base, raiz, ecosistemas, cuentas) {
    P40 <- .BL40()
    con <- db_conectar(base, solo_lectura = TRUE)
    on.exit(DBI::dbDisconnect(con))
    d <- data.table::as.data.table(
        DBI::dbGetQuery(
            con, "SELECT c.id, c.autor_yt autor, v.canal_yt canal, c.texto
                FROM yt_comentario c
                JOIN yt_video v ON v.id = c.video_id
                WHERE c.autor_yt IS NOT NULL AND c.desaparecido_en IS NULL AND
                    v.canal_yt IS NOT NULL AND c.texto IS NOT NULL"
        )
    )
    lx <- function(f) .botlab_lexico(file.path(raiz, "modelo/botlab", f))
    ph <- .botlab_plano_hostil(d$texto)
    pl <- .botlab_plano(d$texto)
    g <- function(re, x) grepl(re, x, perl = TRUE)
    hostil <- g(
        lx("lexico_descalifica.txt"), ph
    ) | g(lx("lexico_ataque.txt"), ph) | g(lx("lexico_etiqueta.txt"), ph) | g(
        lx("lexico_amenaza.txt"), ph
    ) |
        lengths(
            regmatches(
                d$texto, gregexpr(.BOTLAB_EMOJI_ASCO, d$texto, perl = TRUE)
            )
        ) >= 2L | lengths(
        regmatches(d$texto, gregexpr(.BOTLAB_EMOJI_ODIO, d$texto, perl = TRUE))
    ) >= 3L
    f_pw <- getOption(
        "botlab.peso_cpu", file.path(raiz, "data/botlab/tono/peso_cpu.tsv")
    )
    peso <- if (file.exists(f_pw)) unname(
        .botlab_peso_tono(
            data.table::fread(
                f_pw, select = c("mensaje_id", "p_leve", "p_media", "p_grave")
            )
        )[d$id]
    ) else rep(NA_real_, nrow(d))
    peso <- ifelse(is.na(peso), as.numeric(hostil), peso)
    for (k in names(P40$tono_lex))
        peso <- ifelse(
            g(lx(paste0("lexico_", k, ".txt")), ph),
            pmax(peso, P40$tono_lex[[k]]), peso
        )
    pal <- lengths(regmatches(pl, gregexpr("[a-z]+", pl)))
    razon <- .botlab_razon(
        d$texto, pl, lx("lexico_razones.txt"), P40$razon_senales$youtube,
        palabras = pal
    )
    sin_arg <- (peso >= 0.5 | hostil) & !razon & pal < P40$amp_hostil_pal
    eco_de <- stats::setNames(cuentas$eco, cuentas$id_red)[d$autor]
    can <- lapply(ecosistemas, function(e) e$canales_ids)
    names(can) <- vapply(ecosistemas, function(e) as.character(e$id), "")
    dentro <- rep(FALSE, nrow(d))
    ok <- !is.na(eco_de) & eco_de >= 0
    for (e in unique(eco_de[ok])) {
        i <- which(ok & eco_de == e)
        dentro[i] <- d$canal[i] %in% can[[as.character(e)]]
    }
    d$id[sin_arg & !dentro]
}

# Parte (0 a 4) de la validación cruzada de cada cuenta, fija por cuenta:
# depende solo del id (md5), no de cuántas cuentas haya ni de su orden, así
# que la Amplitud no cambia de un día a otro por el reparto. Sigue sin
# relación con los datos, con partes de tamaño casi igual.
.amp_fold <- function(ids, k = 5L) {
    h <- digest::getVDigest("md5")(ids, serialize = FALSE)
    as.integer(strtoi(substr(h, 1L, 7L), 16L) %% k)
}

# Semejanza entre agrupaciones = coseno de sus perfiles de audiencia.
# Perfil de una agrupación = fracción de sus comentaristas (B binaria, cuentas x
# canales) que comenta en cada canal;
# H marca a qué agrupación pertenece cada canal del núcleo. Devuelve E x E con 1
# en la diagonal.
.amp_sim_bloques <- function(B, eco, E) {
    H <- matrix(0, ncol(B), E)
    H[cbind(which(eco < E), eco[eco < E] + 1L)] <- 1
    A <- as.matrix((B %*% H) > 0) * 1
    Pf <- t(t(as.matrix(Matrix::crossprod(B, A))) / pmax(colSums(A), 1))
    crossprod(Pf) / sqrt(outer(colSums(Pf^2), colSums(Pf^2)))
}

# Punto fijo del BiCM por clases de grado: devuelve P (clases × canales),
# multiplicidad y clase de cada cuenta
.amp_bicm <- function(B, iters = 3000L, tol = 1e-9) {
    du <- as.numeric(Matrix::rowSums(B))
    dv <- as.numeric(Matrix::colSums(B))
    gr <- match(du, sort(unique(du)))
    dg <- sort(unique(du))
    m <- tabulate(gr)
    x <- dg / sqrt(sum(du))
    y <- dv / sqrt(sum(du))
    for (it in seq_len(iters)) {
        D <- 1 + outer(x, y)
        xn <- dg / rowSums(rep(y, each = length(x)) / D)
        D <- 1 + outer(xn, y)
        yn <- dv / colSums(m * xn / D)
        # canales sin cuentas en esta parte: y = 0, no cuentan para la
        # convergencia
        pos <- y > 0
        err <- max(abs(xn / x - 1), abs(yn[pos] / y[pos] - 1))
        x <- xn
        y <- yn
        if (err < tol) break
    }
    P <- outer(x, y)
    P <- P / (1 + P)
    list(P = P, m = m, clase = gr, it = it, err = err)
}

.amp_bh <- function(p, q) {
    o <- order(p)
    ok <- p[o] <= q * (seq_along(p) / length(p))
    r <- rep(FALSE, length(p))
    if (any(ok)) r[o[seq_len(max(which(ok)))]] <- TRUE
    r
}

# Estructura (ecosistemas duros y afinidades) con las cuentas de N (cuentas ×
# canales, recuentos); las demás se ignoran
.amp_estructura <-
    function(N,
             q = 0.01, semillas = 30L, nucleos = 1L, min_eco = 3L,
             m_pseudo = 20, lab_ext = NULL, semilla0 = 0L, fusion = NULL,
             fusion_s = NULL) {
        N <- N[Matrix::rowSums(N) > 0, , drop = FALSE]
        C <- ncol(N)
        n <- nrow(N)
        B <- N
        B@x[] <- 1
        dc <- as.numeric(Matrix::colSums(B))
        K <- as.matrix(Matrix::crossprod(B))
        bi <- .amp_bicm(B)
        Ps <- bi$P * sqrt(bi$m)
        lam_m <- crossprod(Ps)
        q2 <- crossprod((bi$P^2) * sqrt(bi$m))
        q3 <- crossprod((bi$P^3) * sqrt(bi$m))
        ij <- which(upper.tri(K), arr.ind = TRUE)
        iu <- ij[, 1]
        ju <- ij[, 2]
        k <- K[ij]
        lam <- lam_m[ij]
        s2 <- lam - q2[ij]
        m3 <- lam - 3 * q2[ij] + 2 * q3[ij]
        sig <- sqrt(pmax(s2, 1e-12))
        g <- m3 / sig^3
        x <- (k - 0.5 - lam) / sig
        # aproximación normal refinada (Volkova)
        cdf <- stats::pnorm(x) + g / 6 * (1 - x^2) * stats::dnorm(x)
        prna <- pmin(1, pmax(1 - cdf, 1e-300))
        ppois <- pmin(
            1, pmax(stats::ppois(k - 1, lam, lower.tail = FALSE), 1e-300)
        )
        # con λ pequeño la normal falla: manda Poisson
        pb <- ifelse(lam < 10, ppois, prna)
        vb <- .amp_bh(pb, q)
        # Leiden con consenso (modularidad, pesos −log10 p)
        if (is.null(lab_ext)) {
            w <- pmin(50, pmax(0, -log10(pb[vb])))
            nodos <- sort(unique(c(iu[vb], ju[vb])))
            M <- length(nodos)
            ed <- cbind(match(iu[vb], nodos), match(ju[vb], nodos))
            gr <- igraph::graph_from_edgelist(ed, directed = FALSE)
            igraph::E(gr)$weight <- w
            lei <- function(s) {
                set.seed(s)
                igraph::cluster_leiden(gr,
                    objective_function = "modularity",
                    weights = igraph::E(gr)$weight,
                    resolution = 1, n_iterations = -1
                )$membership
            }
            parts <- if (nucleos > 1L) parallel::mclapply(
                seq_len(semillas) - 1L + semilla0, lei, mc.cores = nucleos
            ) else lapply(seq_len(semillas) - 1L + semilla0, lei)
            co <- Reduce(
                `+`, lapply(parts, function(l) outer(l, l, "==") * 1)
            ) / semillas
            cons <- stats::cutree(
                stats::hclust(stats::as.dist(1 - co), "average"), h = 0.5
            )
            lab <- rep(-1L, C)
            for (gg in unique(cons)) {
                mi <- nodos[cons == gg]
                if (length(mi) >= min_eco) lab[mi] <- gg
            }
            # prueba de equivalencia: etiquetas de otro método (Python)
        } else lab <- as.integer(lab_ext)
        # fusión dinámica: dos ecosistemas se unen si al
        # menos `fusion` (0,5) de los comentaristas del menor comentan también
        # en el otro.
        # Se repite con el par más solapado hasta que no quede ninguno y se
        # recalcula cada día: si la muestra separa los bloques, se deshace sola.
        # NULL la desactiva.
        while (!is.null(fusion)) {
            gs <- setdiff(unique(lab), -1L)
            if (length(gs) < 2L) break
            # cuentas × ecosistemas: ¿comenta en él?
            Cm <- vapply(
                gs,
                function(g) Matrix::rowSums(B[, lab == g, drop = FALSE]) > 0,
                logical(nrow(B))
            )
            ov <- crossprod(Cm) / pmin(
                outer(colSums(Cm), rep(1, length(gs))),
                outer(rep(1, length(gs)), colSums(Cm))
            )
            diag(ov) <- 0
            if (max(ov) < fusion) break
            ab <- which(ov == max(ov), arr.ind = TRUE)[1, ]
            lab[lab == gs[ab[2]]] <- gs[ab[1]]
        }
        # se unen los ecosistemas cuyo coseno de audiencia S pase de
        # `fusion_s` (el par más parecido primero; S se recalcula tras cada
        # unión)
        while (!is.null(fusion_s)) {
            gs <- setdiff(unique(lab), -1L)
            if (length(gs) < 2L) break
            ecoT <- rep(length(gs), C)
            for (r in seq_along(gs)) ecoT[lab == gs[r]] <- r - 1L
            Sg <- .amp_sim_bloques(B, ecoT, length(gs))
            diag(Sg) <- 0
            if (max(Sg) < fusion_s) break
            ab <- which(Sg == max(Sg), arr.ind = TRUE)[1, ]
            lab[lab == gs[ab[2]]] <- gs[ab[1]]
        }
        # ids 0.. por número de comentaristas del ecosistema; los canales
        # sueltos, cada uno su ecosistema (id >= E)
        ids <- setdiff(unique(lab), -1L)
        orden <- ids[order(-vapply(ids, function(gg) sum(dc[lab == gg]), 0))]
        eco <- rep(-1L, C)
        for (r in seq_along(orden)) eco[lab == orden[r]] <- r - 1L
        E <- length(orden)
        su <- which(eco < 0)
        eco[su] <- E + seq_along(su) - 1L
        nucleo <- eco < E
        com_c <- as.numeric(Matrix::colSums(N))
        O <- as.matrix(Matrix::crossprod(B, N))
        diag(O) <- 0
        H <- matrix(0, C, E)
        H[cbind(which(nucleo), eco[nucleo] + 1L)] <- 1
        Og <- O %*% H
        pig <- as.numeric(com_c %*% H)
        pig <- pig / sum(pig)
        Pm <- matrix(rep(pig, each = C), C, E)
        q_cg <- (Og + m_pseudo * Pm) / (rowSums(Og) + m_pseudo)
        V <- q_cg
        V[] <- pmax(0, q_cg - Pm) / (1 - Pm)
        V[nucleo, ] <- H[nucleo, ]
        S <- V %*% t(V)
        diag(S) <- 1
        pi <- com_c / sum(com_c)
        list(
            eco = eco, E = E, V = V, Ss = S, pi = pi, validados = sum(vb),
            bicm_it = bi$it, bicm_err = bi$err
        )
    }

# Mapa anterior (con la lista completa de canales de cada ecosistema), o lista
# vacía si no lo hay
.amp_previo <- function(dir) {
    f <- file.path(dir, "ecosistemas.json")
    if (!file.exists(f)) return(list())
    j <- tryCatch(
        jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) NULL
    )
    e <- j$ecosistemas
    if (is.null(e) || !length(e) || is.null(e[[1]]$canales_ids)) return(list())
    lapply(
        e,
        function(x) list(
            id = as.integer(x$id), nombre_ids = unlist(x$nombre_ids),
            canales_ids = unlist(x$canales_ids)
        )
    )
}

# Amplitud de las cuentas de X (ver `botlab_amplitud`): matriz cuentas ×
# canales de YouTube con las respuestas de X a cuentas con canal equivalente y
# su Q_r con la estructura completa.
.amp_x_medir <-
    function(base,
             raiz, canales, N, Nmap, Ns, full, pi_medida, sim, sim_pot, alfa0,
             nd, umbral, semilla, Hm, V, E, cuota, id_nuevo,
             mapa_nombre) {
        con <- db_conectar(base, solo_lectura = TRUE)
        on.exit(DBI::dbDisconnect(con))
        xp <- data.table::as.data.table(
            DBI::dbGetQuery(
                con, "SELECT r.id_red autor, lower(r.usuario) u, p.responde_a,
                        p.texto
                    FROM publicacion p
                    JOIN perfil_red r ON r.red = 'x' AND r.usuario =
                        p.autor_red
                    WHERE p.red = 'x' AND p.texto IS NOT NULL"
            )
        )
        xp <- xp[!is.na(responde_a) | grepl("^@", texto)]
        xp[, objetivo := tolower(sub("^@(\\w+).*$", "\\1", texto))]
        xp <- xp[grepl("^@", texto) & objetivo != u]
        xm <- utils::read.csv(
            file.path(raiz, "modelo/botlab/x_medios_canales.csv"),
            stringsAsFactors = FALSE, encoding = "UTF-8"
        )
        xp[, canal := xm$canal_yt[match(objetivo, tolower(xm$usuario_x))]]
        xp[, cj := match(canal, canales)]
        xp <- xp[!is.na(cj)]
        sd <- data.table::fread(
            file.path(raiz, "data/botlab/seudonimos.tsv"),
            sep = "\t", colClasses = "character", quote = ""
        )
        xp <- xp[!autor %in% sd[red == "x" & excluida == "1", id_red]]
        if (!nrow(xp)) return(NULL)
        au <- sort(unique(xp$autor), method = "radix")
        C <- ncol(N)
        Nx <- as.matrix(
            Matrix::sparseMatrix(
                i = match(xp$autor, au), j = xp$cj, x = 1,
                dims = c(length(au), C)
            )
        )
        kx <- rowSums(Nx)
        tr <- colSums(if (pi_medida == "todo") N else Nmap)
        pi <- tr / sum(tr)
        S <- full$Ss
        if (identical(sim, "coseno")) {
            Sb <- .amp_sim_bloques(Ns > 0, full$eco, full$E)^sim_pot
            diag(Sb) <- 1
            S <- full$V %*% Sb %*% t(full$V)
            diag(S) <- 1
        }
        cc <- as.numeric(1 - pi %*% S %*% pi)
        P <- 1 - rowSums((Nx %*% S) * Nx) / kx^2
        Pr <- ifelse(kx >= 2, (kx / (kx - 1)) * P / cc, NA_real_)
        set.seed(semilla + 9000L)
        lo <- hi <- rep(NA_real_, length(au))
        for (i in which(kx >= 3)) {
            a <- Nx[i, ] + alfa0 * pi
            th <- matrix(
                stats::rgamma(nd * C, shape = rep(pmax(a, 1e-9), each = nd)),
                nd, C
            )
            th <- th / rowSums(th)
            q <- stats::quantile(
                1 - rowSums((th %*% S) * th), c(0.05, 0.95), names = FALSE
            ) / cc * (kx[i] / (kx[i] - 1))
            lo[i] <- q[1]
            hi[i] <- q[2]
        } # mismo sesgo k/(k-1) que Pr
        A <- 100 * pmin(1, pmax(Pr, 0) / umbral)
        masa <- Nx %*% V
        eco <- max.col(masa, ties.method = "first") - 1L
        eco[kx == 0] <- -1L
        TH <- Nx %*% Hm
        dentro <- ifelse(
            eco >= 0, TH[cbind(seq_along(au), pmax(eco, 0L) + 1L)], 0
        )
        fuera <- kx - dentro
        azar <- ifelse(eco >= 0, kx * (1 - cuota[pmax(eco, 0L) + 1L]), NA_real_)
        eco <- ifelse(eco >= 0, id_nuevo[pmax(eco, 0L) + 1L], -1L)
        o <- data.table::data.table(
            id_red = au, k = as.integer(kx), k1 = 0L, kr = as.integer(kx),
            pr = round(Pr, 4), a_bruta = round(A, 2),
            a_lo = round(100 * pmin(1, lo / umbral), 2),
            a_hi = round(100 * pmin(1, hi / umbral), 2), eco = eco,
            fuera = as.integer(fuera), azar = round(azar, 2),
            n_eco = as.integer(rowSums(TH >= 2))
        )
        o[, eco_nombre := ifelse(
            eco >= 0, unname(mapa_nombre[as.character(eco)]), ""
        )]
        message(
            sprintf(
                paste0(
                    "amplitud X: %d cuentas con respuestas a medios con ",
                    "canal; %d con 3 o más"
                ),
                nrow(o), sum(o$k >= 3)
            )
        )
        o
    }

#' Amplitud de SOCIESCORE: ecosistemas de canales y Q_r por cuenta
#'
#' Port a R de `procesos/99_archivo/py/botlab_amplitud.py`. Empareja los
#' ecosistemas con los del mapa anterior para conservar número y nombre. Lee la
#' base en solo lectura (`base`) y escribe `cuentas.tsv`, `ecosistemas.json` y
#' `hecho.txt` en `dir`.
#' @param respuestas Si las respuestas de YouTube cuentan para medir a la cuenta
#'   (por defecto `.BL40()$amp_respuestas`). `mapa_respuestas`: si también
#'   entran al aprender el mapa (FALSE: solo primer nivel, el mapa de la v4.2).
#'   `pi_medida`: distribución de referencia del azar ("todo": todos los
#'   comentarios de entrenamiento; "mapa": solo los del mapa).
#' @param fold_estable TRUE: la parte de cada cuenta sale del
#'   md5 de su id (estable de un día a otro); FALSE: reparto al azar
#'   (`sample(n) %% 5`). `hasta`: solo comentarios vistos por primera vez hasta
#'   esa fecha (ISO; para medir cambios entre días).
#' @param fusion fracción de solape para unir dos ecosistemas (0,5: la
#'   mitad de los comentaristas del menor comentan también en el otro); NULL =
#'   v4.3.
#' @param fold Opcional: vector de partes (0 a 4) por cuenta en el orden de
#'   `sort(unique(autor), method = "radix")`; para comparar con Python.
#' @param sim "coseno": S entre agrupaciones = coseno de sus perfiles de
#'   audiencia; "cero": S = 0 entre núcleos.
#' @return Invisible: lista con los ecosistemas y la tabla de cuentas.
#' @export
botlab_amplitud <-
    function(base = "data/realidad.sqlite",
             dir = "data/botlab/amplitud", semillas = 30L,
             umbral = .BL40()$amp_umbral, q = 0.01,
             nucleos = getOption("botlab.nucleos", 8L), semilla = 20261119L,
             raiz = ".", fold = NULL, alfa0 = 0.1, nd = 100L, labs = NULL,
             semilla_leiden = 0L, respuestas = .BL40()$amp_respuestas,
             mapa_respuestas = FALSE, pi_medida = c("todo", "mapa"),
             fold_estable = TRUE, hasta = NULL, fusion = .BL40()$amp_fusion,
             sim = .BL40()$amp_s,
             excluir_hostil = .BL40()$amp_hostil, excluir = NULL,
             fusion_s = .BL40()$amp_fusion_s, sim_pot = .BL40()$amp_s_pot,
             cap = .BL40()$amp_cap) {
        pi_medida <- match.arg(pi_medida)
        # el insulto sin argumento en un canal de fuera del
        # ecosistema principal de la cuenta no cuenta como amplitud (entrar a
        # insultar no amplía nada).
        # Dos pasadas: la primera, con todos los comentarios, da el ecosistema
        # principal de cada cuenta (en un directorio temporal, con el mapa
        # anterior para conservar nombres);
        # la segunda, sin esos comentarios, es la que se escribe.
        # `excluir_hostil = FALSE` = v4.7.
        if (isTRUE(excluir_hostil) && is.null(excluir)) {
            tmp <- file.path(tempdir(), "amp_pasada1")
            dir.create(tmp, showWarnings = FALSE, recursive = TRUE)
            if (file.exists(file.path(dir, "ecosistemas.json")))
                file.copy(
                    file.path(dir, "ecosistemas.json"),
                    file.path(tmp, "ecosistemas.json"), overwrite = TRUE
                )
            r1 <- botlab_amplitud(
                base, tmp, semillas, umbral, q, nucleos, semilla, raiz, fold,
                alfa0, nd, labs, semilla_leiden, respuestas, mapa_respuestas,
                pi_medida, fold_estable, hasta, fusion, sim,
                excluir_hostil = FALSE, fusion_s = fusion_s, sim_pot = sim_pot,
                cap = cap
            )
            excluir <- .amp_hostiles_fuera(
                base, raiz, r1$ecosistemas, r1$cuentas
            )
            message(
                format(Sys.time(), "%H:%M:%S"), " amplitud: ", length(excluir),
                paste0(" comentarios de insulto sin argumento fuera del ",
                        "ecosistema principal no cuentan")
            )
        }
        t0 <- Sys.time()
        lg <- function(...) message(format(Sys.time(), "%H:%M:%S"), " ", ...)
        hilos <- data.table::getDTthreads()
        data.table::setDTthreads(1L)
        on.exit(data.table::setDTthreads(hilos), add = TRUE)
        dir.create(dir, showWarnings = FALSE, recursive = TRUE)
        z <- .amp_cargar(base, raiz, respuestas, hasta, excluir)
        d <- z$d
        n <- length(z$autores)
        C <- length(z$nombres)
        Ns <- Matrix::sparseMatrix(i = d$i, j = d$c, x = 1, dims = c(n, C))
        # mapa: solo comentarios de primer nivel (o todos si mapa_respuestas);
        # medida: todos los comentarios (también las respuestas si respuestas)
        dm <- if (mapa_respuestas) d else d[resp == FALSE]
        Nm_sp <- Matrix::sparseMatrix(i = dm$i, j = dm$c, x = 1, dims = c(n, C))
        kk <- as.numeric(Matrix::rowSums(Ns))
        N <- as.matrix(Ns)
        Nmap <- as.matrix(Nm_sp)
        k1 <- as.numeric(Matrix::rowSums(Nm_sp))
        lg("cuentas ", n, " canales ", C, " comentarios ", nrow(d))
        set.seed(semilla)
        if (is.null(fold))
            fold <- if (fold_estable) .amp_fold(z$autores) else sample(n) %% 5L
        full <- .amp_estructura(Nm_sp, q, semillas, nucleos,
            lab_ext = labs[[1]], semilla0 = semilla_leiden, fusion = fusion,
            fusion_s = fusion_s
        )
        folds <- lapply(0:4, function(f) {
            lg("parte ", f)
            .amp_estructura(
                Nm_sp[fold != f, , drop = FALSE], q, semillas, nucleos,
                lab_ext = labs[[f + 2L]], semilla0 = semilla_leiden,
                fusion = fusion, fusion_s = fusion_s
            )
        })
        Pr <- rep(NA_real_, n)
        lo <- hi <- rep(NA_real_, n)
        for (f in 0:4) {
            tr <- colSums(
                (
                    if (pi_medida == "todo")
                        N else Nmap)[fold != f, , drop = FALSE]
            )
            pi <- tr / sum(tr)
            fo <- folds[[f + 1L]]
            S <- fo$Ss
            if (identical(sim, "coseno")) {
                Sb <- .amp_sim_bloques(
                    Ns[fold != f, , drop = FALSE] > 0, fo$eco, fo$E
                )^sim_pot
                diag(Sb) <- 1
                S <- fo$V %*% Sb %*% t(fo$V)
                diag(S) <- 1
            } # coseno entre agrupaciones (V = pertenencia de cada canal)
            cc <- as.numeric(1 - pi %*% S %*% pi)
            m <- which(fold == f)
            Nm <- N[m, , drop = FALSE]
            k <- rowSums(Nm)
            P <- 1 - rowSums((Nm %*% S) * Nm) / k^2
            Pr[m] <- ifelse(k >= 2, (k / (k - 1)) * P / cc, NA_real_)
            cand <- m[kk[m] >= 3]
            iv <- function(idx) vapply(idx, function(i) {
                a <- N[i, ] + alfa0 * pi
                th <- matrix(
                    stats::rgamma(
                        nd * C, shape = rep(pmax(a, 1e-9), each = nd)
                    ),
                    nd, C
                )
                th <- th / rowSums(th)
                stats::quantile(
                    1 - rowSums((th %*% S) * th), c(0.05, 0.95), names = FALSE
                ) / cc * (sum(N[i, ]) / (sum(N[i, ]) - 1))
            }, c(0, 0)) # mismo sesgo k/(k-1) que Pr
            trozos <- split(
                cand, cut(seq_along(cand), max(1L, nucleos), labels = FALSE)
            )
            res <- if (nucleos > 1L) parallel::mclapply(trozos, function(ix) {
                set.seed(semilla + f * 1000L + ix[1])
                iv(ix)
            }, mc.cores = nucleos) else lapply(trozos, iv)
            r <- do.call(cbind, res)
            lo[cand] <- r[1, ]
            hi[cand] <- r[2, ]
            lg("medida parte ", f)
        }
        A <- 100 * pmin(1, pmax(Pr, 0) / umbral)
        Alo <- 100 * pmin(1, lo / umbral)
        Ahi <- 100 * pmin(1, hi / umbral)
        # lo que se enseña: ecosistema principal (estructura completa),
        # comentarios fuera de él y los que habría por azar
        V <- full$V
        Hm <- V >= 0.5
        E <- full$E
        masa <- N %*% V
        eco <- max.col(masa, ties.method = "first") - 1L
        eco[kk == 0] <- -1L
        TH <- N %*% Hm
        dentro <- ifelse(eco >= 0, TH[cbind(seq_len(n), pmax(eco, 0L) + 1L)], 0)
        cuota <- colSums(full$pi * Hm)
        fuera <- kk - dentro
        azar <- ifelse(eco >= 0, kk * (1 - cuota[pmax(eco, 0L) + 1L]), NA_real_)
        com_c <- colSums(N)
        corto <- function(x) trimws(sub(" \\([A-Za-z0-9_-]{4,8}\\)$", "", x))
        # Emparejamiento con el mapa anterior
        # (data/botlab/amplitud/ecosistemas.json): cada ecosistema nuevo hereda
        # número y nombre del anterior con el que
        # comparte más canales (Jaccard >= 0,5, uno a uno, de mayor a menor);
        # los que no emparejan reciben un número nuevo y se nombran por sus 3
        # canales con más comentarios
        mem <- lapply(seq_len(E), function(g) z$canales[Hm[, g]])
        prev <- .amp_previo(dir)
        id_nuevo <- rep(NA_integer_, E)
        prev_de <- rep(NA_integer_, E)
        if (length(prev)) {
            J <- outer(seq_along(prev), seq_len(E), Vectorize(function(i, j) {
                u <- union(prev[[i]]$canales_ids, mem[[j]])
                length(intersect(prev[[i]]$canales_ids, mem[[j]])) / length(u)
            }))
            o <- order(-J)
            usado_p <- usado_n <- logical(0)
            for (k in o) {
                i <- (k - 1L) %% nrow(J) + 1L
                j <- (k - 1L) %/% nrow(J) + 1L
                if (J[i, j] < 0.5) break
                if (!is.na(id_nuevo[j]) || prev[[i]]$id %in% id_nuevo) next
                id_nuevo[j] <- prev[[i]]$id
                prev_de[j] <- prev[[i]]$id
            }
        }
        # ecosistemas anteriores sin pareja (los absorbidos por una
        # fusión) con >= 50 % de sus canales dentro de uno nuevo: ese nuevo
        # hereda el número del
        # primero (el de menor número) si no tenía pareja, y su nombre se forma
        # con los canales de todos (ver `nm_de`)
        absorbe <- lapply(
            seq_len(E),
            function(j) Filter(
                function(p) !p$id %in% id_nuevo && mean(
                    p$canales_ids %in% mem[[j]]
                ) >= 0.5,
                prev
            )
        )
        for (j in which(is.na(id_nuevo) & lengths(absorbe) > 0)) {
            a <- absorbe[[j]]
            id_nuevo[j] <- min(vapply(a, function(p) p$id, 0L))
            prev_de[j] <- id_nuevo[j]
        }
        sig <- max(
            -1L, vapply(prev, function(p) p$id, 0L), id_nuevo, na.rm = TRUE
        ) + 1L
        for (j in which(is.na(id_nuevo))) {
            id_nuevo[j] <- sig
            sig <- sig + 1L
        }
        eco_def <- lapply(seq_len(E), function(j) {
            ids <- which(Hm[, j])
            ids <- ids[order(-com_c[ids], ids)]
            pj <- Filter(function(p) identical(p$id, prev_de[j]), prev)
            # nombre: los 3 canales del nombre anterior que siguen dentro, y se
            # completa con los de más comentarios
            # con fusión, los nombres anteriores de los ecosistemas unidos se
            # intercalan (el 1.º de cada uno, luego el 2.º…) para que el nombre
            # tenga canales de ambos
            pj <- c(
                pj,
                Filter(function(p) !identical(p$id, prev_de[j]), absorbe[[j]])
            )
            fijos <- if (length(pj)) {
                nn <- lapply(
                    pj,
                    function(p) intersect(unlist(p$nombre_ids), z$canales[ids])
                )
                unlist(
                    lapply(
                        seq_len(3L),
                        function(r) vapply(
                            nn,
                            function(x) if (length(x) >=
                                r) x[r] else NA_character_,
                            ""
                        )
                    )
                )
            } else character(0)
            id3 <- utils::head(
                unique(c(fijos[!is.na(fijos)], z$canales[ids])), 3L
            )
            nm <- unique(corto(z$nombres[match(id3, z$canales)]))
            todos <- unique(corto(z$nombres[ids]))
            list(
                id = id_nuevo[j], nombre = paste(nm, collapse = ", "),
                nombre_ids = I(id3), canales = I(utils::head(todos, 6)),
                n_canales = length(ids), cuota_comentarios = round(cuota[j], 4),
                emparejado_con = prev_de[j], canales_ids = I(z$canales[ids])
            )
        })
        ord <- order(vapply(eco_def, function(e) e$id, 0L))
        eco_def <- eco_def[ord]
        mapa_nombre <- setNames(
            vapply(eco_def, function(e) e$nombre, ""),
            vapply(eco_def, function(e) e$id, 0L)
        )
        eco <- ifelse(eco >= 0, id_nuevo[pmax(eco, 0L) + 1L], -1L)
        # probado y no aprobado (F3): con menos de cap["n"] ecosistemas en los
        # que comenta `cap["com"]` veces o más (pertenencia dura de la
        # estructura completa), la Amplitud bruta no pasa de cap["max"]
        n_eco <- rowSums(TH >= (if (is.null(cap)) 2 else cap[["com"]]))
        # con cap["sueltos"] = 1, cada canal suelto (fuera de todo ecosistema)
        # con `com` comentarios o más cuenta como un grupo más
        if (!is.null(cap) && isTRUE(cap[["sueltos"]] == 1)) {
            suelto <- which(colSums(Hm) == 0)
            if (length(suelto))
                n_eco <- n_eco + rowSums(
                    N[, suelto, drop = FALSE] >= cap[["com"]]
                )
        }
        if (!is.null(cap)) {
            cp <- n_eco < cap[["n"]]
            A[cp] <- pmin(A[cp], cap[["max"]])
            Alo[cp] <- pmin(Alo[cp], cap[["max"]])
            Ahi[cp] <- pmin(Ahi[cp], cap[["max"]])
        }
        # Amplitud también para cuentas de X. Sus
        # respuestas a medios, partidos e instituciones con canal de YouTube
        # equivalente
        # (`modelo/botlab/x_medios_canales.csv`) se sitúan en los canales de la
        # estructura ya aprendida con YouTube. Las cuentas de X no entran en la
        # estructura (ni en el mapa
        # ni en la población de referencia `pi`), así que no hace falta
        # validación cruzada: se miden con la estructura completa. YouTube no
        # cambia (esto va después de todo su cálculo).
        ox <- NULL
        if (isTRUE(.BL40()$x_ve))
            ox <- .amp_x_medir(
                base, raiz, z$canales, N, Nmap, Ns, full, pi_medida, sim,
                sim_pot, alfa0, nd, umbral, semilla, Hm, V, E, cuota, id_nuevo,
                mapa_nombre
            )
        out <- data.table::data.table(
            id_red = z$autores, k = as.integer(kk), k1 = as.integer(k1),
            kr = as.integer(kk - k1), pr = round(Pr, 4), a_bruta = round(A, 2),
            a_lo = round(Alo, 2), a_hi = round(Ahi, 2), eco = eco,
            fuera = as.integer(fuera), azar = round(azar, 2),
            n_eco = as.integer(n_eco)
        )
        out[, eco_nombre := ifelse(
            eco >= 0, unname(mapa_nombre[as.character(eco)]), ""
        )]
        if (!is.null(ox) && nrow(ox))
            out <- data.table::rbindlist(list(out, ox), use.names = TRUE)
        out <- out[k >= 1]
        data.table::fwrite(
            out, file.path(dir, "cuentas.tsv"), sep = "\t", na = ""
        )
        jsonlite::write_json(list(
            generado = format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), umbral = umbral,
            semillas = semillas, alfa0 = alfa0,
            ecosistemas = eco_def, cuentas = nrow(out)
        ), file.path(
            dir, "ecosistemas.json"
        ), auto_unbox = TRUE, pretty = TRUE, na = "null")
        writeLines(format(Sys.Date()), file.path(dir, "hecho.txt"))
        lg(
            "hecho ", dir, " ", nrow(out), " cuentas en ",
            round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1),
            " min"
        )
        invisible(list(ecosistemas = eco_def, cuentas = out, fold = fold))
    }
