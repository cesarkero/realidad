# =============================================================================
# prensa_persona.R — Noticias y piezas de medios en las que sale una persona
# de la base o un candidato (regla:prensa-persona-v2 +
# prensa-corroboracion-v2)
# =============================================================================

#' Noticias y piezas de medios en las que sale una persona o un candidato
#'
#' Regla: el nombre completo (3 palabras o más, sin tildes ni mayúsculas,
#' con límites de palabra) en el título o la descripción de una pieza
#' archivada, de un titular de diario (`prensa_sitemaps()`) o de la prensa
#' local del mini PC. Un nombre que valga para dos personas solo cuenta si
#' el texto trae además un cargo o un partido; los candidatos sin ficha
#' (`cand_…`) exigen siempre su partido o su territorio (en la prensa local,
#' que su provincia sea del medio). Se añaden las claves de AHORA ya
#' detectadas al descubrir cada pieza (`pieza_ente`).
#'
#' Corroboración (`modelo/prensa/corroboracion.csv`): un enlace persona →
#' noticia necesita dos apoyos independientes entre título, descripción y
#' dirección (slug); el título solo sale aparte («sin corroborar») y, si la
#' dirección nombra a otra persona, como posible error de la fuente. Los
#' vídeos sin corroborar con transcripción archivada se recuperan si la
#' transcripción nombra a la persona o se marcan como error del título si
#' nombra a otra.
#'
#' Lee la base en solo lectura y escribe: la tabla `prensa_persona` (la
#' reemplaza entera en una transacción corta; migración 060),
#' `data/verdad/prensa_persona.csv` (todas las menciones, con su estado) y
#' `web/datos/prensa/<xx>.json` (por id; lo lee `web/hacen.qmd`). Todo
#' «sin verificar». Solo título, medio, fecha y enlace.
#' @param a_db escribir la tabla (como antes, `PRENSA_A_DB=0` lo apaga)
#' @param csv CSV de salida
#' @param dir_json carpeta de los JSON por id (se vacía antes)
#' @param db base de datos
#' @return número de menciones, invisible
#' @export
prensa_persona <- function(
        a_db = Sys.getenv("PRENSA_A_DB", "1") != "0",
        csv = file.path(.raiz(), "data", "verdad", "prensa_persona.csv"),
        dir_json = file.path(.raiz(), "web", "datos", "prensa"),
        db = file.path(.raiz(), "data", "realidad.sqlite")) {
    raiz <- .raiz()
    con <- db_conectar(db, solo_lectura = TRUE)
    on.exit(DBI::dbDisconnect(con))
    q <- function(s) DBI::dbGetQuery(con, s)
    # --- nombres → ids
    nom <- .pp_nombres(q, raiz)
    mx <- max(lengths(strsplit(unique(nom$tabla$k), " ", fixed = TRUE)))
    # --- piezas (sin los canales propios de partidos e instituciones)
    can <- q("select id, nombre, propio from canal")
    propios <- can$id[can$propio %in% 1]
    meta <- stats::setNames(can$nombre, can$id)
    pz <- q(paste("select id, canal_id, url, titulo, descripcion,",
                  "publicado_en from pieza where titulo is not null"))
    pz <- pz[!pz$canal_id %in% propios, ]
    pz <- data.frame(pid = pz$id, cid = pz$canal_id, url = pz$url,
                     tit = pz$titulo, des = pz$descripcion,
                     pub = pz$publicado_en, stringsAsFactors = FALSE)
    ts <- .csv_leer(file.path(raiz, "fuentes", "MEDIOS", "prensa",
                              "titulares.tsv"), sep = "\t")
    if (!is.null(ts) && nrow(ts)) {
        meta[paste0("_p_", ts$medio)] <- ts$medio
        pz <- rbind(pz, data.frame(
            pid = paste0("prs_", ts$url), cid = paste0("_p_", ts$medio),
            url = ts$url, tit = ts$titulo, des = NA_character_,
            pub = .pp_fecha(ts$fecha, Sys.Date()),
            stringsAsFactors = FALSE
        ))
    }
    url_titulo <- character(0)
    dl <- file.path(raiz, "data", "minipc", "prensa_local")
    for (fn in .orden_c(list.files(dl, "^titulares_.*\\.tsv$"))) {
        r <- .csv_leer(file.path(dl, fn), sep = "\t", comillas = FALSE)
        if (is.null(r) || !nrow(r)) next
        r <- r[!is.na(r$url) & nzchar(r$url) & !is.na(r$titulo) &
                   nzchar(r$titulo), ]
        if (!nrow(r)) next
        cid <- paste0("_l_", r$dominio)
        meta[cid] <- r$medio
        ref <- sub("^titulares_([0-9]{4})([0-9]{2})([0-9]{2})[.]tsv$",
                   "\\1-\\2-\\3", fn)
        r$fecha <- .pp_fecha(r$fecha, ref)
        pid <- paste0("prl_", r$url)
        url_titulo <- union(url_titulo, pid[r$titulo_de %in% "url"])
        pz <- rbind(pz, data.frame(
            pid = pid, cid = cid, url = r$url, tit = r$titulo,
            des = NA_character_, pub = r$fecha, stringsAsFactors = FALSE
        ))
    }
    dom <- .csv_leer(file.path(raiz, "modelo", "prensa", "dominios.csv"))
    ambito <- stats::setNames(lapply(strsplit(dom$provincias, "|",
                                              fixed = TRUE),
                                     function(x) x[nzchar(x)]), dom$dominio)
    pz$local <- startsWith(ifelse(is.na(pz$cid), "", pz$cid), "_l_")
    pz$nm <- .pp_medio(meta, pz$cid)
    # --- menciones por nombre completo
    fb <- .pp_menciones(pz, nom, mx, ambito)
    # --- claves de AHORA ya detectadas al descubrir cada pieza
    fc <- .pp_claves_hoy(q, nom, meta, propios, fb)
    filas <- rbind(fb, fc)
    # --- corroboración
    par <- .csv_leer(file.path(raiz, "modelo", "prensa", "corroboracion.csv"))
    par <- stats::setNames(par$valor, par$parametro)
    filas <- .pp_corroborar(filas, nom, mx, par, url_titulo)
    cu <- table(paste(filas$est, filas$tipo))
    message("corroboración ", paste(names(cu), cu, sep = "=",
                                    collapse = " · "))
    filas <- .pp_transcripcion(q, filas, nom, mx)
    # --- salida
    regla <- "regla:prensa-persona-v2+prensa-corroboracion-v2"
    filas$local <- as.integer(startsWith(filas$pid, "prl_"))
    filas$tdu <- as.integer(filas$pid %in% url_titulo)
    if (a_db) message(.pp_a_tabla(db, con, filas, regla))
    dir.create(dirname(csv), showWarnings = FALSE, recursive = TRUE)
    o <- order(filas$i, filas$fe, method = "radix")
    .csv_escribir(data.frame(
        ente_id = filas$i, pieza_id = filas$pid, clave = filas$g,
        campo = filas$campo, contexto = filas$c, medio = filas$nm,
        fecha = filas$fe, titulo = filas$tit, url = filas$url,
        regla = regla, local = filas$local, titulo_de_url = filas$tdu,
        corroboracion = filas$est, apoyos = filas$ap, tipo = filas$tipo,
        stringsAsFactors = FALSE
    )[o, ], csv)
    .pp_json(filas, dir_json)
    n_ok <- sum(filas$est == "ok")
    message(sprintf(paste(
        "menciones %d publicadas %d sin corroborar %d error de la fuente %d",
        "| fichas con prensa %d | candidatos sin ficha con prensa %d"
    ), nrow(filas), n_ok, sum(filas$est == "sin_corroborar"),
    sum(filas$est %in% c("error_fuente", "error_titulo")),
    length(unique(filas$i[filas$est == "ok" & startsWith(filas$i, "ent_")])),
    length(unique(filas$i[filas$est == "ok" & startsWith(filas$i, "cand_")]))))
    invisible(nrow(filas))
}

# Nombre normalizado: sin tildes ni nada fuera de ASCII, en minúsculas y
# solo [a-z0-9] con espacios sueltos
.pp_norm <- function(s) {
    s[is.na(s)] <- ""
    s <- gsub("[^\\x01-\\x7f]", "", stringi::stri_trans_nfd(s), perl = TRUE)
    s <- gsub("[^a-z0-9]+", " ", tolower(s), perl = TRUE)
    gsub("^ +| +$", "", s, perl = TRUE)
}

.PP_CARGO <- paste0(
    "\\b(diputad[oa]s?|senador[a]?s?|ministr[oa]s?|alcald(e|esa)s?|",
    "concejal(a)?s?|candidat[oa]s?|president[ea]s?|portavoz|consejer[oa]s?|",
    "eurodiputad[oa]s?|secretari[oa]|vicepresident[ea]|lider|politic[oa]s?|",
    "parlamentari[oa]s?|pp|psoe|vox|sumar|podemos|erc|junts|pnv|bildu|bng|",
    "cc|upn)\\b"
)
.pp_cargo <- function(x) grepl(.PP_CARGO, x, perl = TRUE)

.pp_medio <- function(meta, cid) {
    nm <- unname(meta[ifelse(is.na(cid), "", cid)])
    nm[is.na(nm)] <- ""
    gsub(" · web", "", nm, fixed = TRUE)
}

# Tabla nombre normalizado → id (3 palabras o más), ids con ficha o
# candidatos sin ficha (etiq) y el contexto de cada candidato sin ficha
.pp_nombres <- function(q, raiz) {
    n <- character(0)
    id <- character(0)
    alta <- function(nombre, i) {
        n <<- c(n, nombre)
        id <<- c(id, i)
    }
    en <- q("select id, nombre from ente where tipo='persona' and es_ejemplo=0")
    alta(en$nombre, en$id)
    etiq <- en$id
    idf <- q(paste("select ente_id, valor from ente_identificador where",
                   "sistema in ('congreso_diputado','senado_senador')"))
    idf <- idf[grepl(",", idf$valor, fixed = TRUE), ]
    i <- regexpr(",", idf$valor, fixed = TRUE)
    alta(paste(.py_strip(substring(idf$valor, i + 1)),
               .py_strip(substr(idf$valor, 1, i - 1))), idf$ente_id)
    al <- q(paste("select a.ente_id, a.alias from ente_alias a join ente e",
                  "on e.id=a.ente_id where e.tipo='persona'"))
    alta(al$alias, al$ente_id)
    cands <- jsonlite::read_json(file.path(raiz, "web", "datos",
                                           "candidatos.json"))$personas
    prov <- list()
    ctx <- list()
    for (p in cands) {
        if (!is.null(p$verdad_id) && nzchar(p$verdad_id)) {
            alta(p$nombre, p$verdad_id)
            next
        }
        alta(p$nombre, p$id)
        etiq <- c(etiq, p$id)
        cs <- p$candidaturas
        pv <- unlist(lapply(cs, function(x) x$provincia))
        prov[[p$id]] <- unique(pv[nzchar(pv)])
        x <- unlist(lapply(cs, function(x) c(x$provincia, x$sigla,
                                                x$partido)))
        x <- .pp_norm(x[nzchar(x)])
        ctx[[p$id]] <- unique(x[nchar(x) >= 2])
    }
    k <- .pp_norm(n)
    ok <- lengths(strsplit(k, " ", fixed = TRUE)) >= 3
    tabla <- unique(data.table::data.table(k = k[ok], id = id[ok]))
    ids <- split(tabla$id, tabla$k)
    list(tabla = tabla, etiq = unique(etiq), prov = prov, ctx = ctx,
         ids = ids, claves = names(ids))
}

# Menciones por nombre completo en título y descripción, en el orden en
# que las recorría el Python (pieza, campo, n-grama de menos a más palabras
# y de izquierda a derecha); para cada (pieza, id) vale la primera que pasa
# la regla, y sus apoyos son los campos de esa y de las siguientes
.pp_menciones <- function(pz, nom, mx, ambito) {
    tx <- data.table::data.table(
        pidx = rep(seq_len(nrow(pz)), 2),
        campo = rep(c("titulo", "descripcion"), each = nrow(pz)),
        tx = c(pz$tit, pz$des)
    )
    tx <- tx[!is.na(tx) & nzchar(tx)]
    tx[, nt := .pp_norm(tx)]
    w <- strsplit(tx$nt, " ", fixed = TRUE)
    nw <- lengths(w)
    tx[, nw := nw]
    keep <- nw >= 3
    tx <- tx[keep]
    w <- w[keep]
    tx[, tid := .I]
    tx[, ctx := .pp_cargo(nt)]
    pal <- unlist(w, use.names = FALSE)
    tid <- rep(tx$tid, tx$nw)
    pos <- sequence(tx$nw)
    primeras <- unique(sub(" .*$", "", nom$claves))
    s <- which(pal %in% primeras)
    hits <- list()
    claves <- nom$claves
    for (n in 3:mx) {
        s <- s[s + n - 1L <= length(pal)]
        s <- s[tid[s + n - 1L] == tid[s]]
        if (!length(s)) break
        g <- pal[s]
        for (j in seq_len(n - 1L)) g <- paste(g, pal[s + j])
        h <- g %in% claves
        if (any(h)) {
            hits[[length(hits) + 1L]] <- data.table::data.table(
                tid = tid[s[h]], n = n, pos = pos[s[h]], g = g[h]
            )
        }
    }
    vacia <- data.table::data.table(
        i = character(), pid = character(), g = character(),
        campo = character(), c = integer(), nm = character(),
        fe = character(), tit = character(), url = character(),
        ap = character()
    )
    if (!length(hits)) return(vacia)
    h <- data.table::rbindlist(hits)
    data.table::setorder(h, tid, n, pos)
    h <- h[!duplicated(h[, .(tid, g)])]
    h[, ord_g := seq_len(.N)]
    h <- h[nom$tabla, on = .(g = k), nomatch = NULL,
           allow.cartesian = TRUE]
    data.table::setnames(h, "id", "i")
    h <- merge(h, tx[, .(tid, pidx, campo, nt, ctx)], by = "tid")
    h[, `:=`(pid = pz$pid[pidx], cid = pz$cid[pidx],
             local = pz$local[pidx])]
    h[, esc := list(lapply(ifelse(local, substring(cid, 4), ""), function(d) {
        if (d %in% names(ambito)) ambito[[d]] else character(0)
    }))]
    h[, hay_esc := local & lengths(esc) > 0]
    # en prensa local, un candidato solo cuenta si su provincia es del medio
    mira <- which(h$hay_esc & startsWith(h$i, "cand_"))
    fuera <- mira[!vapply(mira, function(r) {
        length(intersect(nom$prov[[h$i[r]]], h$esc[[r]])) > 0
    }, NA)]
    if (length(fuera)) h <- h[-fuera]
    h[, nids := .N, by = .(tid, g)]
    es_cand <- startsWith(h$i, "cand_")
    ok <- logical(nrow(h))
    cok <- integer(nrow(h))
    for (r in seq_len(nrow(h))) {
        if (es_cand[r]) {
            v <- if (h$hay_esc[r]) {
                h$nids[r] == 1L || h$ctx[r]
            } else {
                t <- paste0(" ", h$nt[r], " ")
                any(vapply(nom$ctx[[h$i[r]]], function(x) {
                    grepl(paste0(" ", x, " "), t, fixed = TRUE)
                }, NA))
            }
            ok[r] <- v
            cok[r] <- as.integer(v)
        } else {
            ok[r] <- !(h$nids[r] > 1L && !h$ctx[r])
            cok[r] <- as.integer(h$ctx[r] || (h$hay_esc[r] &&
                                                 h$nids[r] == 1L))
        }
    }
    h[, `:=`(ok = ok, cok = cok)]
    data.table::setorder(h, pidx, ord_g)
    h[, ord := seq_len(.N)]
    h[, primera := if (any(ok)) ord[which(ok)[1]] else NA_integer_,
      by = .(pid, i)]
    h <- h[!is.na(primera) & ord >= primera]
    ap <- h[, .(ap = paste(.orden_c(unique(campo)), collapse = "+")),
            by = .(pid, i)]
    f <- h[ord == primera]
    f <- ap[f, on = .(pid, i)]
    data.table::setorder(f, ord)
    pub <- pz$pub[f$pidx]
    pub[is.na(pub)] <- ""
    data.table::data.table(
        i = f$i, pid = f$pid, g = f$g, campo = f$campo, c = f$cok,
        nm = pz$nm[f$pidx], fe = substr(pub, 1, 10), tit = pz$tit[f$pidx],
        url = pz$url[f$pidx], ap = f$ap
    )
}

.pp_claves_hoy <- function(q, nom, meta, propios, fb) {
    pe <- q(paste(
        "select pe.pieza_id, pe.ente_id, pe.campo, pe.clave, p.canal_id,",
        "p.url, p.titulo, p.publicado_en from pieza_ente pe join pieza p",
        "on p.id=pe.pieza_id"
    ))
    vistos <- paste(fb$pid, fb$i, sep = "\r")
    k <- paste(pe$pieza_id, pe$ente_id, sep = "\r")
    pe <- pe[!k %in% vistos & pe$ente_id %in% nom$etiq &
                 !pe$canal_id %in% propios, ]
    pe <- pe[!duplicated(paste(pe$pieza_id, pe$ente_id, sep = "\r")), ]
    tit <- pe$titulo
    tit[is.na(tit)] <- ""
    pub <- pe$publicado_en
    pub[is.na(pub)] <- ""
    kc <- .pp_norm(pe$clave)
    data.table::data.table(
        i = pe$ente_id, pid = pe$pieza_id, g = kc, campo = pe$campo,
        c = as.integer(lengths(strsplit(kc, " ", fixed = TRUE)) >= 3 |
                           .pp_cargo(.pp_norm(tit))),
        nm = .pp_medio(meta, pe$canal_id), fe = substr(pub, 1, 10),
        tit = tit, url = pe$url, ap = pe$campo
    )
}

# Primer n-grama (de menos a más palabras, de izquierda a derecha) de unas
# palabras que es el nombre de otra persona (no de `i`) y no sale en `no_en`
.pp_otra <- function(pal, i, nom, mx, no_en = NULL) {
    if (length(pal) < 3) return(NA_character_)
    for (n in 3:min(mx, length(pal))) {
        k <- seq_len(length(pal) - n + 1L)
        g <- pal[k]
        for (j in seq_len(n - 1L)) g <- paste(g, pal[k + j])
        for (x in g[g %in% nom$claves]) {
            if (!i %in% nom$ids[[x]] &&
                    (is.null(no_en) || !grepl(x, no_en, fixed = TRUE))) {
                return(x)
            }
        }
    }
    NA_character_
}

# Palabras de la dirección (el tramo con más palabras), si parece un slug
.pp_slug <- function(u, minw) {
    p <- .py_urlparse(u)
    if (grepl("youtube", p$netloc, fixed = TRUE) ||
            grepl("youtu.be", p$netloc, fixed = TRUE)) return(character(0))
    tr <- strsplit(paste0(p$path, "\001"), "/", fixed = TRUE)[[1]]
    tr[length(tr)] <- sub("\001$", "", tr[length(tr)])
    nl <- vapply(gregexpr("[a-z]{3,}", stringi::stri_trans_tolower(tr)),
                 function(m) sum(m > 0), 0)
    seg <- tr[which.max(nl)]
    pal <- strsplit(.pp_norm(sub("_[0-9a-f]{12,}.*$", "", seg, perl = TRUE)),
                    " ", fixed = TRUE)[[1]]
    pal <- pal[grepl("^[a-z]{2,}$", pal)]
    if (grepl("-", seg, fixed = TRUE) && length(pal) >= minw) pal else
        character(0)
}

.PP_STOP <- c("de", "del", "la", "las", "los", "el", "y", "e", "i", "da",
              "do", "dos", "das", "van", "von")

.pp_toks <- function(g) {
    t <- strsplit(g, " ", fixed = TRUE)[[1]]
    s <- t[nchar(t) >= 4 & !t %in% .PP_STOP]
    if (length(s)) s else t
}

.pp_corroborar <- function(filas, nom, mx, par, url_titulo) {
    pv <- function(k, d = NULL) if (k %in% names(par)) par[[k]] else d
    minp <- as.integer(pv("minimo_apoyos", "2"))
    minw <- as.integer(pv("apoyo_slug_minimo_palabras", "3"))
    uu <- unique(filas$url)
    slugs <- stats::setNames(lapply(uu, .pp_slug, minw = minw), uu)
    n <- nrow(filas)
    est <- character(n)
    aps <- character(n)
    tipo <- character(n)
    for (r in seq_len(n)) {
        url <- filas$url[r]
        pal <- slugs[[url]]
        video <- grepl("youtube.com", url, fixed = TRUE) ||
            grepl("youtu.be", url, fixed = TRUE)
        ap <- strsplit(filas$ap[r], "+", fixed = TRUE)[[1]]
        sl <- length(pal) > 0 && any(vapply(.pp_toks(filas$g[r]), grepl, NA,
                                            x = paste(pal, collapse = ""),
                                            fixed = TRUE))
        if (sl) ap <- c(ap, "slug")
        ap <- unique(ap)
        e <- if (filas$pid[r] %in% url_titulo &&
                     identical(pv("exento_titulo_de_url"), "1")) {
            "ok"
        } else if (identical(ap, "titulo") && length(pal) && !sl &&
                       !is.na(otra <- .pp_otra(pal, filas$i[r], nom, mx)) &&
                       !grepl(otra, .pp_norm(filas$tit[r]), fixed = TRUE)) {
            pv("slug_contradice", "error_fuente")
        } else if (length(ap) >= minp || ("descripcion" %in% ap &&
                       identical(pv("descripcion_basta"), "1"))) {
            "ok"
        } else if (video) {
            if (identical(pv("solo_titulo_video"), "aceptar")) "ok" else
                "sin_corroborar"
        } else if (!length(pal)) {
            if (identical(pv("solo_titulo_texto_sin_slug", "aceptar"),
                          "aceptar")) "ok" else "sin_corroborar"
        } else {
            if (identical(pv("solo_titulo_texto_con_slug_distinto"),
                          "aceptar")) "ok" else "sin_corroborar"
        }
        est[r] <- e
        aps[r] <- paste(.orden_c(ap), collapse = "+")
        tipo[r] <- if (video) "video" else "texto"
    }
    filas[, `:=`(est = est, ap = aps, tipo = tipo)]
    filas
}

# Vídeos sin corroborar con transcripción archivada
# (regla:prensa-corroboracion-v2)
.pp_transcripcion <- function(q, filas, nom, mx) {
    pend <- unique(filas$pid[filas$est == "sin_corroborar"])
    tr <- q(paste(
        "select p.id, group_concat(s.texto, ' ') as tx from pieza p",
        "join transcripcion t on t.fuente_id=p.fuente_id",
        "join transcripcion_segmento s on s.transcripcion_id=t.id",
        "where coalesce(s.excluido,0)=0 group by p.id"
    ))
    tr <- tr[tr$id %in% pend, ]
    ttx <- stats::setNames(paste0(" ", .pp_norm(tr$tx), " "), tr$id)
    cuenta <- c(recuperado = 0L, error_titulo = 0L,
                transcrito_sin_decidir = 0L)
    for (r in which(filas$est == "sin_corroborar" & filas$pid %in% tr$id)) {
        tx <- ttx[[filas$pid[r]]]
        g <- filas$g[r]
        toks <- .pp_toks(g)
        nombra <- grepl(paste0(" ", g, " "), tx, fixed = TRUE) ||
            sum(vapply(toks, function(t) {
                grepl(paste0(" ", t, " "), tx, fixed = TRUE)
            }, NA)) >= min(2, length(toks))
        if (nombra) {
            filas$est[r] <- "ok"
            filas$ap[r] <- "titulo+transcripcion"
            cuenta["recuperado"] <- cuenta["recuperado"] + 1L
            next
        }
        w <- strsplit(.py_strip(tx), " ", fixed = TRUE)[[1]]
        ot <- .pp_otra(w, filas$i[r], nom, mx, no_en = .pp_norm(filas$tit[r]))
        if (!is.na(ot)) {
            filas$est[r] <- "error_titulo"
            filas$ap[r] <- paste("transcripcion nombra a", ot)
            cuenta["error_titulo"] <- cuenta["error_titulo"] + 1L
        } else {
            cuenta["transcrito_sin_decidir"] <-
                cuenta["transcrito_sin_decidir"] + 1L
        }
    }
    message("v2 transcripción: ", paste(names(cuenta), cuenta, sep = "=",
                                        collapse = " "),
            " | vídeos sin corroborar con transcripción: ",
            length(ttx), " de ", length(pend))
    filas
}

.pp_a_tabla <- function(db, con, filas, regla) {
    if (!DBI::dbExistsTable(con, "prensa_persona")) {
        return(paste("sin tabla prensa_persona (migración 060 no aplicada):",
                     "solo CSV"))
    }
    rw <- db_conectar(db)
    on.exit(DBI::dbDisconnect(rw))
    DBI::dbExecute(rw, "PRAGMA busy_timeout = 60000")
    tryCatch({
        DBI::dbExecute(rw, "begin immediate")
        DBI::dbExecute(rw, "delete from prensa_persona")
        DBI::dbExecute(rw, paste(
            "insert or ignore into prensa_persona (ente_id,pieza_id,clave,",
            "campo,contexto,medio,fecha,titulo,url,local,titulo_de_url,",
            "corroboracion,apoyos,tipo,regla,creado_por) values",
            "(?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)"
        ), params = list(
            filas$i, filas$pid, filas$g, filas$campo, filas$c, filas$nm,
            filas$fe, filas$tit, filas$url, filas$local, filas$tdu,
            filas$est, filas$ap, filas$tipo, rep(regla, nrow(filas)),
            rep("regla:prensa-persona-v2", nrow(filas))
        ))
        DBI::dbExecute(rw, "commit")
        sprintf("tabla prensa_persona reemplazada: %d filas", nrow(filas))
    }, error = function(e) {
        try(DBI::dbExecute(rw, "rollback"), silent = TRUE)
        paste("error en tabla (CSV sí):", conditionMessage(e))
    })
}

# Fecha de un titular a ISO (AAAA-MM-DD), sin inventar horas. Las fuentes
# RSS dan RFC 822 («Fri, 20 Nov 2026 10:00:00 +0100»); se pasa a la fecha de
# Europe/Madrid. Las antiguas del mini PC venían cortadas a 10 caracteres
# («Fri, 20 No», «25 Nov 202»): sin año ni mes completo, se resuelven con la
# fecha del archivo (`ref`: mes por prefijo único, año el del archivo o el
# anterior) y, si trae día de la semana, debe coincidir; si no, NA.
.pp_fecha <- function(x, ref = NA_character_) {
    x <- as.character(x)
    out <- x
    ini <- !is.na(x) & grepl("^([A-Za-z]{3}, )?[0-9]{1,2} [A-Za-z]{2,}", x)
    if (!any(ini)) return(out)
    mes <- c("jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sep",
             "oct", "nov", "dec")
    dsem <- c("mon", "tue", "wed", "thu", "fri", "sat", "sun")
    ref <- as.Date(ref)
    for (k in which(ini)) {
        out[k] <- NA_character_
        p <- strsplit(trimws(x[k]), "[ ,]+")[[1]]
        if (!grepl("^[0-9]", p[1])) {
            sem <- tolower(p[1])
            p <- p[-1]
        } else {
            sem <- NA_character_
        }
        p <- c(sem, p)
        d <- suppressWarnings(as.integer(p[2]))
        m <- which(startsWith(mes, tolower(p[3])))
        if (length(m) != 1 || is.na(d)) next
        completa <- length(p) >= 6 && grepl("^[0-9]{4}$", p[4])
        if (completa) {
            t <- as.POSIXct(sprintf("%s-%02d-%02d %s", p[4], m, d, p[5]),
                            tz = "UTC", format = "%Y-%m-%d %H:%M:%S")
            z <- p[6]
            if (grepl("^[+-][0-9]{4}$", z)) {
                sg <- ifelse(substr(z, 1, 1) == "-", -1, 1)
                t <- t - sg * (as.integer(substr(z, 2, 3)) * 3600 +
                               as.integer(substr(z, 4, 5)) * 60)
            } else if (!z %in% c("GMT", "UT", "UTC", "Z")) {
                next
            }
            dia <- as.Date(format(t, tz = "Europe/Madrid"))
        } else if (!is.na(ref)) {
            y <- as.integer(format(ref, "%Y"))
            dia <- suppressWarnings(as.Date(sprintf("%d-%02d-%02d", y, m, d)))
            if (!is.na(dia) && dia > ref + 1) {
                dia <- suppressWarnings(
                    as.Date(sprintf("%d-%02d-%02d", y - 1L, m, d)))
            }
            if (is.na(dia) || (!is.na(p[1]) &&
                    p[1] != dsem[as.integer(format(dia, "%u"))])) next
        } else {
            next
        }
        if (!is.na(dia)) out[k] <- format(dia)
    }
    out
}

# Función url -> url con la que DICEN conoce la ficha (NA si no hay)
.pp_dicen <- function(ruta = "web/datos/hechos/indice.json") {
    z <- if (file.exists(ruta)) {
        jsonlite::fromJSON(ruta, simplifyVector = FALSE)$fichas
    } else list()
    urls <- vapply(z, function(x) x$url %||% NA_character_, "")
    yts <- vapply(z, function(x) x$yt %||% NA_character_, "")
    function(u) {
        if (u %in% urls) return(u)
        y <- regmatches(u, regexpr("(?:v=|youtu\\.be/)[\\w-]{11}", u,
                                   perl = TRUE))
        if (!length(y)) return(NA_character_)
        y <- substr(y, nchar(y) - 10, nchar(y))
        k <- which(yts == y)
        if (length(k)) urls[k[1]] else NA_character_
    }
}

# web/datos/prensa/<xx>.json: por id, las 40 más recientes publicadas y
# las 15 más recientes sin corroborar
.pp_json <- function(filas, d) {
    ord <- function(f) {
        f[order(f$fe, f$nm, f$tit, f$url, f$c, f$e, f$ap,
                decreasing = TRUE, method = "radix"), ]
    }
    f <- data.frame(i = filas$i, fe = filas$fe, nm = filas$nm,
                    tit = filas$tit, url = filas$url, c = filas$c,
                    e = filas$tdu, ap = filas$ap, est = filas$est,
                    stringsAsFactors = FALSE)
    ok <- split(f[f$est == "ok", ], f$i[f$est == "ok"])
    sc <- split(f[f$est == "sin_corroborar", ],
                f$i[f$est == "sin_corroborar"])
    ids <- .orden_c(union(names(ok), names(sc)))
    # Enlace a la ficha de DICEN (por url exacta o id de YouTube), para que
    # la web no baje hechos/indice.json entero
    dic <- .pp_dicen()
    item <- function(x, con_e) {
        lapply(seq_len(nrow(x)), function(j) {
            o <- list(f = x$fe[j], m = x$nm[j], t = x$tit[j], u = x$url[j],
                      c = x$c[j])
            dj <- dic(x$url[j])
            if (!is.na(dj)) o$d <- dj
            if (con_e && x$e[j] == 1L) o$e <- 1L
            o
        })
    }
    sh <- list()
    for (i in ids) {
        l <- if (is.null(ok[[i]])) f[0, ] else ord(ok[[i]])
        o <- list(n = nrow(l), l = item(utils::head(l, 40), TRUE))
        s <- sc[[i]]
        if (!is.null(s) && nrow(s)) {
            s <- ord(s)
            o$ns <- nrow(s)
            o$s <- item(utils::head(s, 15), FALSE)
        }
        k <- substr(sub("^.*_", "", i), 1, 2)
        sh[[k]][[i]] <- o
    }
    dir.create(d, showWarnings = FALSE, recursive = TRUE)
    unlink(list.files(d, full.names = TRUE))
    for (k in names(sh)) {
        .escribir_lineas(as.character(jsonlite::toJSON(
            sh[[k]], auto_unbox = TRUE, digits = NA
        )), file.path(d, paste0(k, ".json")), eol = "")
    }
}
