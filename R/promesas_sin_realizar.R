# =============================================================================
# promesas_sin_realizar.R — «sin realizar» frente a «sin evidencia»
# (regla:promesa-sin-realizar-v1; asistente:claude, sin verificar)
#
# Promesas «no medibles» de partidos de Gobierno que nombran una norma
# existente (modelo/promesas/normas_alias.csv: alias → BOE-A-…). Con el
# identificador cerrado se puede comprobar si la norma cambió en el periodo:
#   cumplida    la norma que se prometía aprobar se publicó en el periodo
#   parcial     se modificó, sin vínculo de contenido: no se sabe si es la
#               reforma prometida
#   sin_realizar  TODAS: partido de Gobierno, legislatura cerrada,
#               identificador cerrado y vigente, verbo de acción, cero
#               modificaciones del BOE consolidado en el periodo, cero
#               disposiciones con el nombre en el BOE y cero iniciativas del
#               Congreso (solo hay datos de la XV)
#   sin_evidencia  el resto: no se pudo descartar que se hiciera. Fuera de la
#               XV nunca es «sin realizar» (no hay iniciativas que descartar)
# Prueba en seco: no escribe en la base ni en web/datos/.
# =============================================================================

.PSR_PREF <- paste0("(\\bley(es)?|\\bllei|c[oó]digo|estatuto|reglamento|",
    "refundido|norma(tiva)?|regulaci[oó]n|legislaci[oó]n|",
    "marco\\s+(legal|normativo)|reform\\w*|modific\\w+|impuesto|",
    "\\bart[ií]culo)",
    "\\W+(\\w+\\W+){0,6}?")

# Trozos de una alternancia de primer nivel (los «|» fuera de paréntesis)
.psr_trozos <- function(a) {
    ch <- strsplit(a, "")[[1]]
    d <- 0
    out <- character()
    cur <- ""
    for (c in ch) {
        if (c == "(") d <- d + 1 else if (c == ")") d <- d - 1
        if (c == "|" && d == 0) {
            out <- c(out, cur)
            cur <- ""
        } else cur <- paste0(cur, c)
    }
    c(out, cur)
}

#' Alias de norma → expresión que exige nombrar la norma
#'
#' Las alternativas que ya traen «ley», «código»… valen tal cual; las
#' temáticas («IVA», «violencia de género») solo si van tras un término de
#' norma (ley, reforma, impuesto…): un tema no es una norma.
#' @export
psr_alias <- function(a) {
    t <- .psr_trozos(a)
    ex <- grepl(paste0("(?i)(ley|c\\[o.\\]digo|estatuto|reglamento|",
        "enjuiciamiento|constituci|reforma\\\\s\\+laboral)|",
        "^\\\\b(LO|LR|EB)[A-Z]{1,4}\\\\b$"), t, perl = TRUE)
    paste0("(*UCP)(?i)(", paste(ifelse(ex, t, paste0(.PSR_PREF, "(", t, ")")),
        collapse = "|"), ")")
}

# Fecha ISO de una modificación a partir del texto del análisis del BOE
# («…, por Ley Orgánica 7/2012, de 27 de diciembre»); NA si no se lee
.psr_fecha_texto <- function(texto, id) {
    m <- regmatches(texto, regexec(paste0("de\\s+(\\d{1,2})\\s+de\\s+(enero|",
        "febrero|marzo|abril|mayo|junio|julio|agosto|septiembre|octubre|",
        "noviembre|diciembre)(\\s+de\\s+(\\d{4}))?\\s*$"), texto))[[1]]
    if (!length(m)) return(NA_character_)
    mes <- match(m[3], c("enero", "febrero", "marzo", "abril", "mayo", "junio",
        "julio", "agosto", "septiembre", "octubre", "noviembre", "diciembre"))
    anio <- if (nzchar(m[5])) m[5] else {
        n <- regmatches(texto, regexpr("\\d+/(\\d{4})", texto))
        if (length(n)) sub("^.*/", "", n) else sub("^BOE-.-(\\d{4})-.*$", "\\1",
            id)
    }
    sprintf("%s-%02d-%02d", anio, mes, as.integer(m[2]))
}

#' Modificaciones posteriores de una norma (análisis archivado del BOE)
#'
#' Lee `<dir>/<id>_analisis_*.xml` (API legislacion-consolidada, archivado con
#' sha256). Devuelve id de la disposición modificadora, relación, texto y
#' fecha (ISO, o solo el año si el texto no la trae).
#' @export
psr_modificaciones <- function(id, dir = "fuentes/PROGRAMAS/normas_alias",
        boe = NULL) {
    f <- list.files(dir, pattern = paste0("^", id, "_analisis_.*xml$"),
        full.names = TRUE)
    if (!length(f)) return(NULL)
    d <- xml2::read_xml(f[1])
    p <- xml2::xml_find_all(d, "//posteriores/posterior")
    if (!length(p)) return(data.frame(id = character(), relacion = character(),
        texto = character(), fecha = character(), exacta = logical()))
    r <- data.frame(id = xml2::xml_text(xml2::xml_find_first(p, "id_norma")),
        relacion = xml2::xml_text(xml2::xml_find_first(p, "relacion")),
        texto = trimws(xml2::xml_text(xml2::xml_find_first(p, "texto"))),
        stringsAsFactors = FALSE)
    r$fecha <- vapply(seq_len(nrow(r)), function(i)
        .psr_fecha_texto(r$texto[i], r$id[i]), "")
    if (!is.null(boe)) {
        k <- match(r$id, boe$identificador)
        r$fecha[!is.na(k)] <- boe$fecha[k[!is.na(k)]]
    }
    r$exacta <- !is.na(r$fecha)
    r$fecha[is.na(r$fecha)] <- sub("^BOE-.-(\\d{4})-.*$", "\\1-07-01",
        r$id[is.na(r$fecha)])
    r
}

.PSR_REFORMA <- paste0("(?i)\\b(reform\\w+|modific\\w+|actualiz\\w+|revis\\w+|",
    "derog\\w*|derrog\\w*|elimin\\w*|suprim\\w*|sustitu\\w*|adapt\\w*|",
    "ampli\\w*|introduc\\w*|incorporar\\w*|endurec\\w*|tipific\\w*|",
    "revoc\\w*|flexibiliz\\w*|simplific\\w*|reform|modificaci[oó]n)\\b")
.PSR_APROBAR <- paste0("(?i)\\b(aprobar\\w*|aprobaci[oó]n|elaborar\\w*|",
    "presentar\\w*|crear\\w*|impulsar\\w*|regular\\w*)\\b")
# una ley «nueva» no se cumple con cambios en la que ya existe
.PSR_NUEVA <- paste0("(?i)\\bnuev[oa]s?\\s+(\\w+\\s+)?(ley|c[oó]digo|estatuto|",
    "texto\\s+refundido|norma)\\b")
# negación explícita: «no modificaremos…» no promete un cambio
.PSR_NO_ACCION <- paste0("(?i)\\bno\\s+(vamos\\s+a\\s+|se\\s+)?",
    "(modific|reform|derog|subir|toc)\\w*")

.PSR_GENERICAS <- c("reformar", "reformaremos", "modificar", "modificaremos",
    "aprobar", "aprobaremos", "impulsar", "impulsaremos", "elaborar",
    "legislatura", "gobierno", "nuestro", "nuestra", "nuestros", "nuestras",
    "mediante", "ciudadanos", "ciudadanía", "sociedad", "público", "pública",
    "públicos", "públicas", "general", "nacional", "estatal", "además",
    "garantizar", "garantizaremos", "fortalecer", "mejorar", "mejoraremos",
    "adaptar", "adaptaremos", "actualizar", "actualizaremos", "desarrollar",
    "desarrollaremos", "derogaremos", "derogar", "regular", "regularemos",
    "norma", "normas", "legal", "legales", "ámbito", "artículo", "artículos",
    "régimen", "medidas", "sistema", "marco", "nueva", "nuevo", "presentar",
    "presentaremos", "orgánica", "reforma", "revisar", "revisaremos",
    "incorporar", "incorporaremos", "introducir", "introduciremos",
    "ampliar", "ampliaremos", "tomará", "través", "forma", "modo", "caso",
    "casos", "derechos", "derecho", "persona", "personas", "social",
    "sociales")

.psr_terminos <- function(frase, nombre) {
    w <- tolower(unlist(strsplit(gsub("[^[:alpha:]áéíóúñü]+", " ", frase),
        " ")))
    n <- tolower(unlist(strsplit(gsub("[^[:alpha:]áéíóúñü]+", " ", nombre),
        " ")))
    w <- w[nchar(w) >= 7 & !grepl(paste0("^(modific|derog|reform|elimin|",
        "revis|actualiz|desarroll|propuest|impuls|garantiz|fortalec|",
        "promov|aprob|present|incorpor|introduc|establec|mejor)"), w)]
    setdiff(unique(w), c(.PSR_GENERICAS, n))
}

#' «Sin realizar» frente a «sin evidencia» para las promesas con norma nombrada
#'
#' @param des CSV del desenlace actual (`promesas_desenlace()`).
#' @param min_fecha_ini ya no se usa; el periodo sale de `gob`.
#' @return data.frame por promesa de programa con `estado_anterior`,
#'   `estado_nuevo` (igual al anterior si la regla no se aplica) y la evidencia.
#' @export
promesas_sin_realizar <- function(con, hoy = format(Sys.Date()),
        gob = programas_gobiernos(con),
        des = "data/promesas/desenlace/desenlace.csv",
        alias = "modelo/promesas/normas_alias.csv",
        dir = "fuentes/PROGRAMAS/normas_alias") {
    regla <- "regla:promesa-sin-realizar-v1"
    d <- utils::read.csv(des, stringsAsFactors = FALSE, na.strings = "",
        encoding = "UTF-8")
    d <- d[d$origen == "programa", ]
    p <- DBI::dbGetQuery(con, "SELECT q.id, q.frase, e.legislatura, e.siglas
        FROM programa_promesa q JOIN programa_electoral e
        ON e.id = q.programa_id")
    x <- merge(d[, c("id", "tipo", "desenlace", "motivo_d")], p, by = "id")
    x$estado_anterior <- x$desenlace
    x$estado_nuevo <- x$desenlace
    for (v in c("regla", "norma", "boe_id", "periodo", "terminos", "n_mod",
        "n_boe", "n_ini", "motivo")) x[[v]] <- NA_character_
    al <- utils::read.csv(alias, stringsAsFactors = FALSE, na.strings = "",
        encoding = "UTF-8")
    al$rx <- vapply(al$alias, psr_alias, "")
    gob <- gob[!is.na(gob$desde), ]
    boe <- DBI::dbGetQuery(con, "SELECT identificador, fecha, titulo FROM
        boe_disposicion")
    ini <- DBI::dbGetQuery(con, "SELECT num_expediente, legislatura, objeto,
        resultado FROM iniciativa_legislativa")
    memo <- new.env()
    cand <- which(x$desenlace == "no_medible" &
        !grepl("no gobern|no form", x$motivo_d))
    for (i in cand) {
        f <- gsub("\\s+", " ", x$frase[i])
        g <- gob[gob$legislatura == x$legislatura[i] &
            gob$siglas == x$siglas[i], ]
        if (!nrow(g) || grepl(.PSR_NO_ACCION, f, perl = TRUE)) next
        reforma <- grepl(.PSR_REFORMA, f, perl = TRUE) &&
            !grepl(.PSR_NUEVA, f, perl = TRUE)
        aprobar <- grepl(.PSR_APROBAR, f, perl = TRUE)
        if (!reforma && !aprobar) next
        k <- which(vapply(al$rx, grepl, TRUE, x = f, perl = TRUE))
        if (length(unique(al$boe_id[k])) != 1) next
        k <- k[1]
        desde <- min(g$desde)
        hasta <- max(g$hasta)
        cerrada <- !is.na(hasta) && hasta < hoy
        id <- al$boe_id[k]
        if (is.null(memo[[id]])) memo[[id]] <- list(psr_modificaciones(id, dir,
            boe))
        mod <- memo[[id]][[1]]
        if (is.null(mod)) next
        mi <- mod[mod$fecha >= desde & mod$fecha <= hasta, ]
        raw <- paste0("(*UCP)(?i)(", al$alias[k], ")")
        bt <- boe[boe$fecha >= desde & boe$fecha <= hasta &
            grepl(raw, boe$titulo, perl = TRUE) &
            boe$identificador != id, ]
        xv <- x$legislatura[i] == "XV"
        ii <- if (xv) ini[ini$legislatura == "Leg.15" &
            grepl(raw, ini$objeto, perl = TRUE), ] else ini[0, ]
        pub <- al$fecha_publicacion[k]
        nueva <- !is.na(pub) && pub >= desde && pub <= hasta
        per <- sprintf("%s a %s", desde, if (is.na(hasta)) "hoy" else hasta)
        busq <- sprintf("alias «%s»; análisis de %s; títulos BOE",
            al$alias[k], id)
        vinc <- character()
        if (nrow(mi)) {
            tt <- boe$titulo[boe$identificador %in% mi$id]
            tm <- .psr_terminos(f, al$nombre[k])
            vinc <- tm[vapply(tm, function(w) any(grepl(w, tolower(tt),
                fixed = TRUE)), TRUE)]
        }
        # la norma debe existir al empezar el periodo (un alias que apunta a
        # una ley posterior o a un texto refundido tardío no es la promesa)
        if (nueva && !aprobar) next
        if (!nueva && (!reforma || is.na(pub) || pub >= desde)) next
        if (nueva) {
            e <- "cumplida"
            m <- sprintf("«%s» se publicó el %s, dentro del periodo (%s)",
                al$nombre[k], pub, per)
        } else if (nrow(mi)) {
            e <- "parcial"
            m <- sprintf(paste0("«%s» se modificó en el periodo (%s): %s; no ",
                "se sabe si es la reforma prometida%s"), al$nombre[k], per,
                paste(utils::head(mi$id, 3), collapse = ", "),
                if (length(vinc)) sprintf(paste0(" (indicio: el título de la ",
                    "modificación comparte «%s» con la promesa)"), vinc[1])
                else "")
        } else {
            falta <- c(
                if (!cerrada) "legislatura abierta",
                if (!xv) paste0("fuera de la XV no hay iniciativas del ",
                    "Congreso que descartar"),
                if (nrow(ii)) sprintf("iniciativa del Congreso %s",
                    ii$num_expediente[1]),
                if (nrow(bt)) sprintf("disposición del BOE con ese nombre: %s",
                    bt$identificador[1]),
                if (isTRUE(al$derogada[k])) "la norma figura derogada")
            e <- if (length(falta)) "sin_evidencia" else "sin_realizar"
            m <- if (length(falta)) sprintf(paste0("«%s»: ninguna modificación",
                " en el periodo %s, pero no se descarta: %s"), al$nombre[k],
                per, paste(falta, collapse = "; ")) else
                sprintf(paste0("«%s» (%s): cero modificaciones del texto ",
                    "consolidado, cero disposiciones del BOE con ese nombre y ",
                    "cero iniciativas del Congreso (XV) en %s"), al$nombre[k],
                    id, per)
        }
        x$estado_nuevo[i] <- e
        x$regla[i] <- regla
        x$norma[i] <- al$nombre[k]
        x$boe_id[i] <- id
        x$periodo[i] <- per
        x$terminos[i] <- busq
        x$n_mod[i] <- nrow(mi)
        x$n_boe[i] <- nrow(bt)
        x$n_ini[i] <- if (xv) nrow(ii) else NA
        x$motivo[i] <- sprintf("%s · %s [asistente:claude, sin verificar]",
            regla, m)
    }
    x[, c("id", "siglas", "legislatura", "tipo", "frase", "estado_anterior",
        "estado_nuevo", "regla", "norma", "boe_id", "periodo", "terminos",
        "n_mod", "n_boe", "n_ini", "motivo")]
}
