# Listas electorales de 1982-1993 leídas por OCR (asistente:claude,
# regla:listas-ocr-v1).
# El mini PC rehízo el OCR de los BOE de candidaturas (300 ppi, 3 columnas,
# `tesseract -l spa --psm 4`) en
# fuentes/VINCULOS/BOE/ocr/ocr/<año>/pNNN.txt, con marcas @@col1/@@col2/@@col3
# en orden de lectura
# (sha256 de cada PDF en ocr/manifiesto.csv). Solo se cargan las listas del
# CONGRESO (el Senado no está medido).
# Los nombres llevan erratas del OCR: se publican «leídos por OCR» con su
# acierto medido frente a opendata del Congreso
# (listas_calidad(), R/listas_calidad.R).

.LISTAS_OCR <- data.frame(
    anio = c("1982", "1986", "1989", "1993"),
    id = c("BOE-A-1982-25721", "BOE-A-1986-12408", "BOE-A-1989-23194",
        "BOE-A-1993-12230"),
    fecha = c("1982-10-02", "1986-05-21", "1989-09-30", "1993-05-11"),
    rd = c("2057/1982, de 27 de agosto", "794/1986, de 22 de abril",
        "1047/1989, de 1 de septiembre", "534/1993, de 12 de abril"),
    pdf = c("fuentes/VINCULOS/BOE/pdf/BOE-A-1982-25721.pdf",
        "fuentes/VINCULOS/BOE/pdf/BOE-1986-suplemento.pdf",
        "fuentes/VINCULOS/BOE/pdf/BOE-A-1989-23194.pdf",
        "fuentes/VINCULOS/BOE/pdf/BOE-A-1993-12230.pdf"),
    url = c("https://www.boe.es/diario_boe/txt.php?id=BOE-A-1982-25721",
        "https://www.boe.es/boe/dias/1986/05/21/pdfs/C00001-00071.pdf",
        "https://www.boe.es/diario_boe/txt.php?id=BOE-A-1989-23194",
        "https://www.boe.es/diario_boe/txt.php?id=BOE-A-1993-12230"),
    stringsAsFactors = FALSE)

# regla:listas-ocr-v1
.ocr_leer <- function(dir) {
    fs <- sort(list.files(dir, pattern = "^p[0-9]+\\.txt$", full.names = TRUE))
    unlist(lapply(fs, function(f) {
        l <- readLines(f, encoding = "UTF-8", warn = FALSE)
        l <- l[!grepl("^@@col[0-9]$", l)]      # columnas ya en orden de lectura
        c(l, "")
    }))
}
.ocr_ruido <- function(x)
    grepl(
        "^(B\\.? ?O\\.? del E|BOLET[IÍ]N OFICIAL|BOE n|OE n|Núm\\.|SUPLEMENTO)",
        x, ignore.case = TRUE) |
        grepl(
            paste0("^(Lunes|Martes|Mi[ée]rcoles|Jueves|Viernes|S[áa]bado|",
                "Domingo) [0-9]+ \\p{L}+ [0-9]{4}"), x, perl = TRUE) |
        grepl("^[0-9 ._—-]{1,8}$", x) | nchar(x) < 2
.ocr_mayus <- function(x) {
    l <- gsub("[^[:alpha:]]", "", gsub("\\([^)]*\\)", "", x))
    nchar(l) >= 3 && l == toupper(l) }
.ocr_quita_num <- function(
        x) sub(
            paste0("^[^\\p{L}0-9(]*(?:[0-9]{1,3}|[\\p{L}$%|",
                "]{1,2})?\\s*[.,)]+\\s*(?=[\\p{L}(])"), "", x, perl = TRUE)

.OCR_PROV <- c("ALAVA","ALBACETE","ALICANTE","ALMERÍA","ASTURIAS","AVILA",
    "BADAJOZ","BALEARES","BARCELONA","BURGOS","CÁCERES","CÁDIZ","CANTABRIA",
    "CASTELLÓN","CEUTA","CIUDAD REAL","CÓRDOBA","CUENCA","GIRONA","GRANADA",
    "GUADALAJARA","GUIPÚZCOA","HUELVA","HUESCA","JAÉN","LA CORUÑA","LA RIOJA",
    "LAS PALMAS","LEÓN","LLEIDA","LUGO","MADRID","MÁLAGA","MELILLA","MURCIA",
    "NAVARRA","ORENSE","PALENCIA","PONTEVEDRA","SALAMANCA","SANTA CRUZ",
    "SEGOVIA","SEVILLA","SORIA","TARRAGONA","TERUEL","TOLEDO","VALENCIA",
    "VALLADOLID","VIZCAYA","ZAMORA","ZARAGOZA")
.ocr_sn <- function(x) toupper(trimws(gsub("[^A-Za-z ]", "",
    iconv(x, to = "ASCII//TRANSLIT"))))
.ocr_prov <- function(s) {
    s <- .ocr_sn(s)
    if (nchar(s) < 4) return(NA_character_)
    cn <- .ocr_sn(.OCR_PROV)
    alias <- c(GERONA = "GIRONA", LERIDA = "LLEIDA", OVIEDO = "ASTURIAS",
        SANTANDER = "CANTABRIA", LOGRONO = "LA RIOJA", PAMPLONA = "NAVARRA",
        PALMAS = "LAS PALMAS", `LAS PALMAS DE GRAN CANARIA` = "LAS PALMAS",
        CORUNA = "LA CORUNA", `A CORUNA` = "LA CORUNA", GUIPUZCOA = "GUIPUZCOA",
        `SANTA CRUZ DE TENERIFE` = "SANTA CRUZ", TENERIFE = "SANTA CRUZ",
        ALAVA = "ALAVA", SAEN = "JAEN", `ILLES BALEARS` = "BALEARES",
        `PALMA DE MALLORCA` = "BALEARES")
    if (s %in% names(alias)) s <- alias[[s]]
    h <- which(cn == s)
    if (length(h)) return(.OCR_PROV[h])
    h <- which(startsWith(s, cn) & nchar(cn) >= 5 |
        (startsWith(cn, s) & nchar(s) >= 6))
    if (length(h) == 1) return(.OCR_PROV[h])
    h <- which(adist(s, cn)[1, ] <= 1 & nchar(s) >= 5)
    if (length(h) == 1) .OCR_PROV[h] else NA_character_
}

# ¿Es una cabecera de candidatura (mayúsculas con numeración rota y erratas del
# OCR)? Devuelve el texto limpio o NA
.ocr_cab <- function(x) {
    x1 <- gsub("\\([^)]*\\)", "", x)
    w <- strsplit(trimws(x1), " +")[[1]]
    if (!length(w)) return(NA_character_)
    nl <- nchar(gsub("[^[:alpha:]]", "", w))
    up <- vapply(w, function(z) { l <- gsub("[^[:alpha:]]", "", z)
        if (!nchar(l)) NA_real_ else mean(strsplit(l, "")[[1]] ==
            toupper(strsplit(l, "")[[1]])) }, 0)
    largos <- which(nl >= 3)
    if (!length(largos)) { l <- gsub("[^[:alpha:]]", "", x1)
        return(if (nchar(l) >= 3 && l ==
                toupper(l)) toupper(trimws(x)) else NA_character_) }
    if (mean(up[largos] >= .7) < .8 ||
            !any(up[largos] == 1)) return(NA_character_)
    i1 <- largos[1]
    if (i1 > 1 && any(nl[seq_len(i1 - 1)] > 2)) return(NA_character_)
    t <- sub("^(?:[^\\p{L}(]*\\p{L}{1,2}(?![\\p{L}])[^\\p{L}(]+)+(?=[\\p{L}(])",
        "", x, perl = TRUE)
    t <- sub("^[^\\p{L}(]+", "", t, perl = TRUE)
    t <- gsub("(^| )[0-9*|¿¡}{\\]\\[«»—–]+(?= |$)", " ", t, perl = TRUE)
    t <- trimws(gsub(" +", " ", t))
    t <- gsub("([A-ZÁÉÍÓÚÑ]{3,})- ([A-ZÁÉÍÓÚÑ]{3,})", "\\1\\2", t)
    toupper(t)
}

listas_parsear_ocr <- function(dir, id, fecha, titulo) {
    L <- trimws(gsub("[\\s\\p{Z}]+", " ", .ocr_leer(dir), perl = TRUE))
    # unir palabras cortadas por guion y renglones de nombre partidos
    out <- character()
    i <- 1
    n <- length(L)
    while (i <= n) {
        x <- L[i]
        if (nzchar(x) && !.ocr_ruido(x)) {
            # «Gar-» + «cia-Consuegra.»
            while (grepl("[[:alpha:]]-$", x) && i < n) {
                j <- i + 1
                while (j < n && (!nzchar(L[j]) || .ocr_ruido(L[j]))) j <- j + 1
                x <- paste0(sub("-$", "", x), L[j])
                i <- j
            }
            out <- c(out, x)
        } else if (!nzchar(x)) out <- c(out, "")
        i <- i + 1
    }
    L <- out
    m <- length(L)
    res <- character()
    i <- 1
    # renglón sin punto final seguido de otro de ≤2 palabras acabado en punto:
    # es el mismo nombre
    while (i <= m) {
        x <- L[i]
        if (
                grepl(
                    paste0("^[^\\p{L}]*[Jj]?\\s?[uú]nta\\s+[EeFf]lector\\p{L}?",
                            # «Junta Electoral» / «de Santa Cruz de Tenerife»
                            # en dos renglones
                            "[l!1]?\\s*$"), x, perl = TRUE) && i < m) {
            j <- i + 1
            while (j < m && !nzchar(L[j])) j <- j + 1
            if (grepl("^de ", L[j])) { res <- c(res, paste(x, L[j]))
                i <- j + 1
                next }
        }
        if (nzchar(x) && i < m && nzchar(L[i + 1]) && !grepl("[.,;:)]$", x) &&
                !.ocr_mayus(x) && !grepl("^S[uü]p", x) &&
                !grepl("^Junta", x) && lengths(strsplit(L[i + 1], " ")) <= 2 &&
                grepl("[.,]$", L[i + 1]) && !.ocr_mayus(L[i + 1])) {
            res <- c(res, paste(x, L[i + 1]))
            i <- i + 2
        } else { res <- c(res, x)
            i <- i + 1 }
    }
    L <- res
    junta <- NA_character_
    camara <- NA_character_
    cand <- NA_character_
    sup <- FALSE
    orden <- 0L
    ult <- 0L
    nmiembros <- 0L
    en_cab <- FALSE
    ncid <- 0L
    filas <- list()
    k <- 0
    alta <- function(nombre, es_sup, ord) {
        nota <- regmatches(nombre, regexpr("\\(([^)]*)\\)", nombre))
        nombre <- trimws(gsub("\\s*\\([^)]*\\)", "", nombre))
        nombre <- trimws(gsub("[.,;:\"'«»]+$|^[«»\"']+", "", nombre))
        np <- strsplit(nombre, " ")[[1]]
        if (length(np) < 2 || length(np) > 9 ||
                !grepl("^[[:upper:]]", nombre) ||
                grepl("[0-9]{2}", nombre)) return(FALSE)
        sn <- gsub("[ ]", "", nombre)
        if (sum(grepl("[[:alpha:]]", strsplit(sn, "")[[1]])) / nchar(sn) <
                .85) return(FALSE)
        k <<- k + 1
        filas[[k]] <<- list(junta = junta, camara = camara, candidatura = cand,
            cid = ncid, orden = ord, suplente = es_sup,
            nombre = nombre, nota = if (length(nota)) nota else NA_character_)
        TRUE
    }
    for (x in L) {
        if (!nzchar(x)) { en_cab <- FALSE
            next }
        x0 <- sub("\\((?:La|Las)\\)", "", x, perl = TRUE)
        mj <- regmatches(x0,
            regexec(
                paste0(
                    "^(?:[^\\p{L}]*\\p{L}{0,2}[^\\p{L}]+)?(?:[Jj]\\s?)?[uú]nta",
                    "\\s+[EeFf]lector\\p{L}?[l!1]?\\s+(?:[Pp]rovincial\\s+)?d[",
                    "ev]\\s+([\\p{L} ",
                    "]+?)[^\\p{L}]*(?:,.*)?$"), x0, perl = TRUE))[[1]]
        if (length(mj) && nchar(x) < 70) {
            pj <- .ocr_prov(mj[2])
            if (!is.na(pj) &&
                    !identical(junta, paste("JUNTA ELECTORAL DE", pj))) {
                junta <- paste("JUNTA ELECTORAL DE", pj)
                camara <- NA_character_
                cand <- NA_character_ }
            en_cab <- FALSE
            next }
        if (grepl("^(CONG|SENA)[[:alnum:]]{2,}", x) &&
                .ocr_mayus(sub("[^[:alnum:] ]+.*$", "", x)) && nchar(x) < 40) {
            camara <- if (grepl("^CONG",
                x)) "CONGRESO DE LOS DIPUTADOS" else "SENADO"
            cand <- NA_character_
            en_cab <- FALSE
            next }
        if (
                grepl(
                    paste0("^(CANDIDATURAS|Presidente|El Presidente|El ",
                        "Secretario|La Junta|Lo que|Madrid,|En cumplimiento)|",
                        "proclam|Real Decreto|art[íi]culo"), x)) {
            cand <- NA_character_
            en_cab <- FALSE
            next }
        if (grepl("^[^[:alpha:]]*S[uü]p[[:alpha:]]{2,7}[.:]?\\s*$", x) &&
                !grepl(":", sub("^[^:]*", "", x)) ) { sup <- TRUE
            orden <- 0L
            en_cab <- FALSE
            next }
        mm <- regmatches(x,
            regexec("^[^[:alpha:]]*S[uü]p[[:alpha:]]{2,7}\\s*[:;.]\\s*(.+)$",
                x))[[1]]
        if (length(mm)) {
            if (!is.na(cand)) alta(.ocr_quita_num(mm[2]), TRUE, ult)
            next }
        y <- if (grepl("^\\(.*\\)\\.?$", x)) x else .ocr_quita_num(x)
        hc <- if (grepl("^\\(.*\\)\\.?$", x)) x else .ocr_cab(x)
        if (!is.na(hc)) {
            numerada <- grepl("^[^[:alpha:]]{0,3}[0-9]{1,3}[.,)]", x)
            if (en_cab ||
                    (!is.na(cand) && nmiembros == 0L &&
                        !numerada)) cand <- paste(cand, sub("\\.$", "", hc))
            else { cand <- sub("\\.$", "", hc)
                nmiembros <- 0L
                ncid <- ncid + 1L }
            sup <- FALSE
            orden <- 0L
            en_cab <- TRUE
            next
        }
        en_cab <- FALSE
        if (is.na(cand)) next
        if (is.na(camara)) camara <- "CONGRESO DE LOS DIPUTADOS"
        if (!is.na(cand) && grepl("^[^[:alpha:]]*(Suplente|Supl)", x)) next
        if (alta(y, sup, orden + 1L)) { orden <- orden + 1L
            ult <- orden
            nmiembros <- nmiembros + 1L }
    }
    if (!k) return(NULL)
    d <- do.call(rbind,
        lapply(filas[seq_len(k)], as.data.frame, stringsAsFactors = FALSE))
    cbind(id = id, fecha = fecha, titulo = titulo, d, stringsAsFactors = FALSE)
}

#' Carga las listas del Congreso de 1982-1993 leídas por OCR
#'
#' Lee el OCR por columnas del mini PC, limpia las cabeceras (numeración rota,
#' restos de página, erratas de palabras
#' que existen en cabeceras limpias de 1996 en adelante) y añade las filas a
#' `candidaturas.rds` (sustituye las de
#' ese `id` si ya estaban). Da de alta el PDF en `fuente` (sha256, «leída por
#' OCR»).
#' @param anios años a cargar (por defecto los que superan el umbral: ver
#' plan_listas.md §8)
#' @export
listas_cargar_ocr <- function(anios = .LISTAS_OCR$anio,
        dir = "fuentes/VINCULOS", ocr = "fuentes/VINCULOS/BOE/ocr/ocr",
        registrar = TRUE) {
    cache <- file.path(dir, "BOE", "candidaturas.rds")
    d0 <- readRDS(cache)
    man <- utils::read.csv(file.path(dirname(ocr), "manifiesto.csv"),
        stringsAsFactors = FALSE)
    ids_ocr <- .LISTAS_OCR$id
    base <- d0[!d0$id %in% ids_ocr, ]
    hw <- function(x) {
        w <- unlist(strsplit(gsub("\\([^)]*\\)", " ", .ocr_sn(unique(x))),
            "[^A-Z]+"))
        w[nchar(w) >= 3] }
    nuevos <- list()
    docs <- list()
    for (a in intersect(anios, .LISTAS_OCR$anio)) {
        h <- .LISTAS_OCR[.LISTAS_OCR$anio == a, ]
        titulo <- paste0(
            paste0("Candidaturas proclamadas para las elecciones al Congreso ",
                "de los Diputados y al Senado, convocadas por Real Decreto "),
            h$rd, ".")
        d <- listas_parsear_ocr(file.path(ocr, a), h$id, h$fecha, titulo)
        d <- d[d$camara == "CONGRESO DE LOS DIPUTADOS" & !is.na(d$junta) &
            !is.na(d$candidatura), ]
        # cabeceras: vocabulario limpio (cabeceras de 1996+ y palabras que se
        # repiten en ≥ 4 candidaturas del año)
        g <- unique(d[, c("junta", "candidatura")])
        cnt <- table(unlist(lapply(g$candidatura, function(c) unique(hw(c)))))
        voc <- unique(c(hw(base$candidatura), names(cnt)[cnt >= 4]))
        orig <- table(unlist(strsplit(gsub("\\([^)]*\\)", " ",
            unique(base$candidatura)), "[^[:alpha:]ÁÉÍÓÚÑÜ]+")))
        orig <- orig[nchar(names(orig)) >= 5]
        sn_orig <- .ocr_sn(names(orig))
        mapa <- tapply(names(orig), sn_orig, function(v) v[which.max(orig[v])])
        arregla <- function(h1) {
            m <- gregexpr("[[:alpha:]ÁÉÍÓÚÑÜ]{6,}", h1)
            w <- regmatches(h1, m)[[1]]
            if (!length(w)) return(h1)
            for (x in w) { k <- .ocr_sn(x)
                if (k %in% voc) next
                cerca <- voc[nchar(voc) >= 6 & abs(nchar(voc) - nchar(k)) <= 1 &
                    substr(voc, 1, 1) == substr(k, 1, 1)]
                cerca <- cerca[adist(k, cerca)[1, ] <= 1]
                if (length(cerca) == 1) h1 <- sub(x,
                    if (!is.na(mapa[cerca])) mapa[[cerca]] else cerca, h1,
                    fixed = TRUE) }
            h1
        }
        cands <- unique(d$candidatura)
        nuevo <- vapply(cands, arregla, "")
        score <- vapply(nuevo, function(h1) { w <- unique(hw(h1))
            if (!length(w)) 0 else mean(w %in% voc) }, 0)
        malos <- grepl(
            paste0("BOLET|OFICIAL DEL|JUNTAS|PROVINCIALES|MINIST|MARTES|",
                "SUPLEMENTO|(^| )AÑO "), nuevo) | score < .5 |
            !vapply(nuevo, function(h1) any(nchar(hw(h1)) >= 5), NA)
        nuevo <- trimws(gsub("\\s+", " ", nuevo))
        d$candidatura <- nuevo[match(d$candidatura, cands)]
        # cabeceras ilegibles: se numeran por junta (el exportador identifica la
        # candidatura por su nombre) y sin paréntesis (no son sigla)
        il <- d$candidatura %in% nuevo[malos]
        d$candidatura[il] <- paste("Denominación ilegible en el OCR nº",
            ave(d$cid[il], d$junta[il], FUN = function(v) match(v, unique(v))))
        d <- d[, names(d0)]
        message(
            sprintf(
                paste0("OCR %s: %d filas, %d juntas, %d candidaturas (%d con ",
                    "cabecera ilegible)"), a, nrow(d), length(unique(d$junta)),
                nrow(unique(d[, c("junta", "candidatura")])), sum(malos)))
        nuevos[[a]] <- d
        docs[[a]] <- data.frame(h,
            sha256 = man$sha256_pdf[match(as.integer(a), man$anio)],
            titulo = titulo, stringsAsFactors = FALSE)
        if (digest::digest(file = h$pdf, algo = "sha256") !=
                docs[[a]]$sha256) stop("el sha256 de ", h$pdf,
                    " no coincide con el manifiesto del OCR")
    }
    if (registrar && length(docs)) {
        con <- db_conectar()
        on.exit(DBI::dbDisconnect(con), add = TRUE)
        for (z in docs) if (is.na(fuente_por_url(con, z$url)))
            alta_fuente(con, "documento_oficial", z$url,
                descubierto_via = "listas_cargar_ocr", titulo = z$titulo,
                fecha_publicacion = z$fecha, fecha_captura = .ahora(),
                sha256 = z$sha256, ruta_archivo = z$pdf,
                licencia = "BOE (reutilización con cita de la fuente)",
                notas = paste0(z$id,
                    paste0(" · leída por OCR (tesseract spa, 300 ppi, 3 ",
                        "columnas; OCR en fuentes/VINCULOS/BOE/ocr) · ",
                        "regla:listas-ocr-v1 · solo Congreso")))
    }
    fuera <- d0[d0$id %in% ids_ocr, ]
    saveRDS(rbind(base, do.call(rbind, nuevos)), cache)
    invisible(list(nuevos = nuevos, sustituidas = nrow(fuera)))
}
