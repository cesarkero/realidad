# =============================================================================
# hechos.R  —  HECHOS: la ficha de datos de un recurso (notas/plan_hechos.md)
#
# Para una entrevista, un vídeo o un audio ya archivado y transcrito: qué
# datos, predicciones y mensajes contiene (con su minuto), qué fuentes cita,
# el contraste de cada dato con el acervo y lo que dicen los comentarios con
# cifras. La web busca la ficha por la URL del recurso.
#
# Partes de una misma entrevista: piezas del mismo canal y del mismo día cuyo
# título nombra a la misma persona (dos palabras con mayúscula seguidas,
# «Ada Colau»). Se enlazan entre sí.
#
# Comentarios: se publica el texto y el enlace al comentario en YouTube, no
# el nombre de la cuenta (son particulares; quien quiera lo ve en la fuente).
#
# API pública:
#   hechos_exportar()  →  <dir>/indice.json y <dir>/<pieza>.json
# =============================================================================

# Día de emisión que da el título («21:00H | 02 NOV 2026», «Más de uno
# 03/11/2026»); si no, `defecto`
.hx_dia_titulo <- function(titulo, defecto) {
    mes <- c(ENE = 1, FEB = 2, MAR = 3, ABR = 4, MAY = 5, JUN = 6, JUL = 7,
        AGO = 8, SEP = 9, SET = 9, OCT = 10, NOV = 11, DIC = 12)
    m1 <- regmatches(titulo,
        regexec(
            paste0("(?i)\\b(\\d{1,2})\\s+(ENE|FEB|MAR|ABR|MAY|JUN|JUL|AGO|",
                "SEPT?|SET|OCT|NOV|DIC)[A-Z]*\\.?\\s+(\\d{4})\\b"), titulo,
            perl = TRUE))
    m2 <- regmatches(titulo,
        regexec("\\b(\\d{1,2})/(\\d{1,2})/(\\d{4})\\b", titulo, perl = TRUE))
    out <- defecto
    for (k in seq_along(titulo)) {
        if (length(m1[[k]]) == 4) out[k] <- sprintf("%s-%02d-%02d", m1[[k]][4],
            mes[[substr(toupper(m1[[k]][3]), 1, 3)]], as.integer(m1[[k]][2]))
        else if (length(m2[[k]]) == 4) out[k] <- sprintf("%s-%02d-%02d",
            m2[[k]][4], as.integer(m2[[k]][3]), as.integer(m2[[k]][2]))
    }
    out
}

.yt_id <- function(url) {
    m <- regmatches(url,
        regexec("(?:v=|youtu\\.be/|/shorts/|/live/)([A-Za-z0-9_-]{11})", url))
    vapply(m, function(x) if (length(x) == 2) x[2] else NA_character_, "")
}

# Nombres propios de un título: pares de palabras con mayúscula seguidas
.nombres_titulo <- function(t) {
    r <- regmatches(t,
        gregexpr("\\b\\p{Lu}\\p{Ll}+\\s+\\p{Lu}\\p{Ll}+\\b", t, perl = TRUE))
    lapply(r, unique)
}

# De qué se habla en una transcripción, por reglas (sin LLM):
#  - personas de la base nombradas (claves de nombre de medios_claves(), como
#    en HOY), con veces y minuto de la primera mención;
#  - términos de la transcripción (familias de palabras y parejas de HOY) que
#    ese día o el anterior también estaban en los titulares de al menos dos
#    medios distintos, ordenados por segmentos en que salen × rareza (TF-IDF);
#  - los cortes que la emisora publicó ese día del mismo programa (su título
#    suele decir quién habla y de qué).
.hx_segmentos <- function(con, tid) DBI::dbGetQuery(con,
    "SELECT t_inicio, texto
        FROM transcripcion_segmento
        WHERE transcripcion_id = ? AND excluido IS NULL
        ORDER BY n", params = list(tid))
# Términos de los titulares de un día (y el anterior) que salen en al menos
# dos medios distintos, sin contar el canal de la propia pieza
.hx_titulares_dia <- local({
    memo <- list()
    memo_c <- list()
    function(con, dia, canal_id, vacias, familias) {
        if (is.null(memo[[dia]])) {
            t <- DBI::dbGetQuery(con,
                "SELECT p.canal_id, c.ente_id, p.titulo
                    FROM pieza p
                    JOIN canal c ON c.id = p.canal_id
                    WHERE substr(p.publicado_en, 1, 10) IN (?, ?) AND p.titulo
                        IS NOT NULL",
                params = list(dia, format(as.Date(dia) - 1)))
            tm <- .hoy_terminos(t$titulo, vacias, familias)
            memo[[dia]] <<- data.frame(clave = unlist(tm),
                canal = rep(t$canal_id, lengths(tm)),
                medio = rep(ifelse(is.na(t$ente_id), t$canal_id, t$ente_id),
                    lengths(tm)))
        }
        k <- paste(dia, canal_id)
        # rendimiento: el mismo día y canal sale en varias fichas
        if (!is.null(memo_c[[k]])) return(memo_c[[k]])
        x <- memo[[dia]]
        x <- x[x$canal != canal_id, ]
        n <- tapply(x$medio, x$clave, function(m) length(unique(m)))
        # tema del día: en titulares de 3 medios o más y entre los 150 términos
        # con más medios
        # («usted» o «puerta» salen en titulares de dos medios cualquier día)
        n <- sort(n[n >= 3], decreasing = TRUE)
        memo_c[[k]] <<- utils::head(names(n), 150)
    }
})
# Nombres de pila de las personas de la base (primera palabra del nombre), sin
# tildes
.hx_nombres_pila <- local({
    memo <- NULL
    function(con) {
        if (
                is.null(memo)) memo <<- unique(
                    stringi::stri_trans_general(tolower(sub("\\s.*$", "",
                        DBI::dbGetQuery(con,
                            paste0("SELECT nombre FROM ente WHERE tipo = ",
                                    "'persona'"))$nombre)), "Latin-ASCII"))
        memo
    }
})
# Personas nombradas en el texto de una pieza (ente_id, n = veces, t = primer
# minuto), antes de poner el nombre y recortar a 12.
# Solo depende del texto y de las claves: es lo que guarda la caché de
# .hx_personas(). NULL si no sale ninguna.
.hx_personas_de <- function(s, claves) {
    if (!nrow(s)) return(NULL)
    # personas: literal y palabra completa (primero el filtro rápido)
    per <- list()
    # rendimiento: un solo texto con todos los segmentos y una
    # búsqueda vectorizada por clave; el resultado es el mismo
    # (solo se miran segmento a segmento las claves que salen en algún punto)
    txt_todo <- paste(ifelse(is.na(s$texto), "", s$texto), collapse = "\n")
    tok <- unique(stringi::stri_extract_all_regex(txt_todo, "\\p{L}+")[[1]])
    lead <- stringi::stri_extract_first_regex(claves$clave, "^\\p{L}+")
    # la clave exige palabra completa: su primera palabra tiene que ser una
    # palabra del texto
    cand_k <- is.na(lead) | lead %in% tok
    esta <- rep(FALSE, nrow(claves))
    esta[cand_k] <- stringi::stri_detect_fixed(txt_todo, claves$clave[cand_k])
    for (k in which(esta %in% TRUE)) {
        pre <- grepl(claves$clave[k], s$texto, fixed = TRUE)
        if (!any(pre)) next
        hit <- pre
        hit[pre] <- grepl(paste0("(?<!\\p{L})\\Q", claves$clave[k],
            "\\E(?!\\p{L})"), s$texto[pre], perl = TRUE)
        if (any(hit)) per[[length(per) +
            1]] <- data.frame(ente_id = claves$ente_id[k], n = sum(hit),
                t = min(s$t_inicio[hit]))
    }
    per <- do.call(rbind, per)
    if (!is.null(per)) per <- do.call(rbind,
        lapply(split(per, per$ente_id),
            function(x) data.frame(ente_id = x$ente_id[1], n = max(x$n),
                t = min(x$t))))
    per
}
# `per`: personas ya calculadas por .hx_personas() (con caché); si no se pasan,
# se calculan aquí
.hx_de_que <- function(con, s, tm, docs, n_docs, canal_id, dia, claves, vacias,
        familias, tid = NA_character_, per = .hx_personas_de(s, claves)) {
    if (!nrow(s)) return(NULL)
    if (!is.null(per)) {
        per$nombre <- DBI::dbGetQuery(con,
            sprintf("SELECT id, nombre FROM ente WHERE id IN (%s)",
                .lista_sql(per$ente_id)))$nombre[
                    match(per$ente_id,
                        DBI::dbGetQuery(con,
                            sprintf("SELECT id FROM ente WHERE id IN (%s)",
                                .lista_sql(per$ente_id)))$id)]
        per <- utils::head(per[order(-per$n, per$t), ], 12)
    }
    # términos: segmentos en que sale cada familia (o pareja), pesados por lo
    # raros que son en el resto de transcripciones (TF-IDF); fuera las partes de
    # los nombres
    et <- attr(tm, "etiqueta")
    df <- table(unlist(lapply(tm, unique)))
    # rendimiento: subconjuntos de un `table` son lentos; vector
    # con nombres, mismo valor
    df <- stats::setNames(as.integer(df), names(df))
    nombres <- strsplit(tolower(paste(per$nombre, collapse = " ")), "\\s+")[[1]]
    # solo lo que ese día también estaba en los titulares de al menos dos medios
    # distintos: deja fuera la publicidad y los nombres de pila de quien
    # presenta
    # (los filtros se aplican de más barato a más caro, el de partes
    # de nombres solo sobre lo que queda; mismo resultado)
    keep <- df >= 2 & names(df) %in%
        .hx_titulares_dia(con, dia, canal_id, vacias, familias)
    keep[keep] <- !vapply(names(df)[keep],
        function(k) all(strsplit(tolower(et[[k]]), " ")[[1]] %in% nombres), NA)
    df <- df[keep]
    # una palabra sola que es nombre de pila de alguien de la base no es un tema
    # («Pilar», «Carlos»)
    pila <- .hx_nombres_pila(con)
    df <- df[!(lengths(strsplit(names(df), " ")) == 1 &
        stringi::stri_trans_general(tolower(et[names(df)]), "Latin-ASCII") %in%
        pila)]
    # rendimiento: `docs[names(df)]` sobre 1,3 millones de nombres
    # tardaba 0,4 s por pieza (la mitad de «de_que»); `docs` puede ser un
    # entorno (hash) con los mismos valores, y entonces se busca de uno en uno.
    # Mismo resultado.
    dd <- if (is.environment(docs)) vapply(names(df), get, 0L, envir = docs,
        inherits = FALSE, USE.NAMES = FALSE) else docs[names(df)]
    peso <- as.numeric(df) * log(n_docs / pmax(1, dd))
    df <- df[order(-peso)][peso[order(-peso)] > 0]
    # una pareja desplaza a sus dos palabras si aparece casi tanto como ellas
    big <- names(df)[grepl(" ", names(df))]
    fuera <- unlist(lapply(big, function(b) { p <- strsplit(b, " ")[[1]]
        p[!is.na(df[p]) & df[p] <= 1.5 * df[[b]]] }))
    df <- df[!names(df) %in% fuera]
    temas <- utils::head(data.frame(termino = unname(et[names(df)]),
        n = as.integer(df)), 10)
    # entrevistas y secciones que la emisora publicó aparte y que están en esta
    # transcripción (cortes_localizar(): por la cita del título;
    # asistente:claude)
    ent <- DBI::dbGetQuery(con,
        "SELECT p.id, p.titulo, p.url, pt.invitado, pt.t_inicio, pt.t_fin,
                pt.t_cita
            FROM pieza_tramo pt
            JOIN pieza p ON p.id = pt.pieza_id
            WHERE pt.transcripcion_id = ?
            ORDER BY pt.t_inicio", params = list(tid))
    cortes <- DBI::dbGetQuery(con,
        "SELECT p.titulo, p.url
            FROM pieza p
            WHERE p.canal_id = ? AND p.tipo_pieza = 'corte' AND
                substr(p.publicado_en, 1, 10) = ? AND NOT EXISTS (SELECT 1 FROM
                pieza_tramo pt WHERE pt.pieza_id = p.id)
            ORDER BY p.publicado_en", params = list(canal_id, dia))
    list(personas = if (!is.null(per)) lapply(seq_len(nrow(per)),
        function(i) list(nombre = per$nombre[i], n = per$n[i], t = per$t[i])),
        temas = lapply(seq_len(nrow(temas)), function(i) as.list(temas[i, ])),
        entrevistas = lapply(seq_len(nrow(ent)),
            function(i) list(id = ent$id[i], titulo = .hx_texto(ent$titulo[i]),
                url = ent$url[i],
                invitado = if (
                        is.na(ent$invitado[i])) NULL else ent$invitado[i],
                t = ent$t_inicio[i], t_fin = ent$t_fin[i],
                t_cita = ent$t_cita[i])),
        cortes = lapply(seq_len(nrow(cortes)),
            function(i) list(titulo = .hx_texto(cortes$titulo[i]),
                url = cortes$url[i])))
}

# Entidades HTML que traen algunos feeds en los títulos (&quot;, &#039;, &amp;…)
.hx_texto <- function(x) {
    x <- gsub("&#0*39;|&apos;", "'", x)
    x <- gsub("&quot;", '"', x)
    x <- gsub("&lt;", "<", x)
    x <- gsub("&gt;", ">", x)
    gsub("&amp;", "&", x)
}

# Desconexiones locales: palabras muy propias del catalán (no
# existen en castellano); un turno de 20 palabras o más con un 6 % de ellas está
# en catalán. Los canales en catalán (Catalunya Ràdio…) no se miran.
.HX_CATALAN <- c("amb", "els", "perquè", "però", "també", "aquesta", "aquest",
    "aquests", "això", "avui", "dels", "pels",
    "són", "seva", "seu", "doncs", "gràcies", "nostra", "nostre", "molt",
    "molts", "estat", "fins", "vols",
    "teves", "teva", "fer", "fet", "ara", "aquí", "hem", "heu", "llavors",
    "encara", "sempre", "mateix", "cap", "quan")
.HX_SINTONIA_LOCAL <- paste0("(?i)^\\W*(onda cero|cope|radio|cadena ser|ser|",
    "rne|radio nacional)\\s+(?!(nacional|espa|exterior|cl[aá]sica|",
    "3\\b))(\\p{Lu}[\\p{Ll}]+)(\\s+\\p{Lu}[\\p{Ll}]+)?\\W*$")
.hx_otra_lengua <- function(txt) {
    w <- regmatches(tolower(txt),
        gregexpr("[\\p{L}·']+", tolower(txt), perl = TRUE))[[1]]
    length(w) >= 20 && mean(w %in% .HX_CATALAN) >= 0.06
}
.hx_canal_castellano <- function(
        canal_id) !grepl("catradio|tv3|ib3|apunt|crtvg|eitb|ccma", canal_id)

# Correcciones de la transcripción automática
# (modelo/transcripcion/correcciones.csv):
# errores de oído de Whisper con nombres y siglas («señor Fijo» → Feijóo, «Pepe
# y Vox» → PP y Vox).
# Se aplican al publicar y al buscar personas; el texto guardado en la base no
# cambia.
.hx_correcciones <- local({
    memo <- NULL
    memo_mtime <- NA
    function(x, idioma = "es") {
        # idioma: columna `idioma` del CSV (vacío = solo
        # castellano; «*» = todos; «ca», «eu»…)
        # se relee si el CSV cambia: una tanda larga no se queda
        # con las correcciones viejas
        f <- "modelo/transcripcion/correcciones.csv"
        mt <- if (file.exists(f)) file.mtime(f) else NA
        if (is.null(memo) || !identical(mt, memo_mtime)) {
            memo <<- if (!is.na(mt)) utils::read.csv(f, encoding = "UTF-8",
                stringsAsFactors = FALSE) else data.frame(patron = character(0))
            memo_mtime <<- mt
        }
        idioma <- if (is.null(idioma) || is.na(idioma) ||
                !nzchar(idioma)) "es" else idioma
        li <- if (is.null(memo$idioma)) rep("es",
            nrow(memo)) else ifelse(is.na(memo$idioma) | !nzchar(memo$idioma),
                "es", memo$idioma)
        for (k in which(li %in% c("*", idioma))) x <- gsub(memo$patron[k],
            memo$reemplazo[k], x, perl = TRUE)
        x
    }
})
# Bloque de deportes: un turno con dos o más términos
# distintos
# de deporte no es parte del análisis (sus «predicciones» son de tertulia
# deportiva).
# «partido» solo cuenta como «partido de fútbol…», para no confundirlo con un
# partido político.
.HX_DEPORTE <- paste0("\\b(gol(es|eador)?|delanter[oa]|porter[oa]|defensa ",
    "central|centrocampista|entrenador|plantilla|tiro libre|falta directa|",
    "fichajes?|champions|laliga|primera divisi[óo]n|penaltis?|[áa]rbitro|",
    "bal[óo]n|vestuario|derbi|partido de (f[úu]tbol|baloncesto|tenis)|real ",
    "madrid|bar[çc]a|atl[ée]tico de madrid|eurocopa|tenista|ciclista|",
    "f[óo]rmula 1|motogp|nba)\\b")
.hx_deporte <- function(txt, idioma = "es") {
    # términos castellanos
    if (!is.na(idioma) && idioma != "es") return(rep(FALSE, length(txt)))
    m <- regmatches(tolower(txt),
        gregexpr(.HX_DEPORTE, tolower(txt), perl = TRUE))
    # solo términos inequívocos (ni «jornada», ni «carrera», ni «selección»):
    # dos distintos
    vapply(m, function(v) length(unique(v)) >= 2, NA)
}
# motivos del triaje que no se publican en la ficha (no son lo que se dice en el
# programa o no aportan)
.HX_TRIAJE_FUERA <- paste0("Cuña publicitaria|Deporte o espectáculo|Cifras ",
    "sin unidad|Suceso sin alcance")

# Contraste por cifra (contraste_cifra, migración 066): lista por id de
# afirmación, una fila por cifra y medida oficial; NULL en columnas vacías.
# Entra en la ficha (y por tanto en la comparación «solo escribir si cambia»),
# así que un cambio en la tabla regenera la pieza.
.hx_contraste_cifra <- function(con) {
    d <- tryCatch(DBI::dbGetQuery(con,
        "SELECT * FROM contraste_cifra ORDER BY afirmacion_id, orden, id"),
        error = function(e) NULL)
    if (is.null(d) || !nrow(d)) return(list())
    # url_consulta de modelo/fuentes/series.csv: manda sobre la deducción
    us_all <- .url_consulta_series()
    d$tendencia <- lapply(d$tendencia,
        function(x) if (is.na(x) ||
                !nzchar(x)) NULL else tryCatch(jsonlite::fromJSON(x,
                    simplifyVector = FALSE), error = function(e) NULL))
    lapply(split(seq_len(nrow(d)), d$afirmacion_id),
        function(ix) lapply(ix, function(i) {
            r <- as.list(d[i,
                setdiff(names(d), c("id", "afirmacion_id", "creado_en")),
                drop = FALSE])
            r$tendencia <- d$tendencia[[i]]
            us <- us_all[[as.character(d$serie[i])]]
            if (!is.null(us)) r$consulta_serie <- us
            r[!vapply(r, function(v) is.null(v) || (length(v) == 1 && is.na(v)),
                NA)] }))
}

# Frases partidas en afirmaciones atómicas (R/afirmaciones_partir.R; historial
# accion «partir»): para cada parte, su grupo (id de la
# parte principal), su orden y la frase completa. NULL si no hay ninguna.
.hx_partes <- function(con) {
    h <- tryCatch(DBI::dbGetQuery(con,
        paste0("SELECT registro_id, datos FROM historial WHERE tabla = ",
            "'afirmacion' AND accion = 'partir'")), error = function(e) NULL)
    if (is.null(h) || !nrow(h)) return(NULL)
    z <- lapply(seq_len(nrow(h)), function(i) {
        d <- tryCatch(jsonlite::fromJSON(h$datos[i], simplifyVector = FALSE),
            error = function(e) NULL)
        if (is.null(d)) return(NULL)
        list(g = h$registro_id[i], ids = unlist(d$partes),
            frase = d$antes$literal) })
    z <- Filter(Negate(is.null), z)
    list(grupo = stats::setNames(unlist(lapply(z,
        function(d) rep(d$g, length(d$ids)))), unlist(lapply(z, `[[`, "ids"))),
        orden = stats::setNames(unlist(lapply(z, function(d) seq_along(d$ids))),
            unlist(lapply(z, `[[`, "ids"))),
        frase = stats::setNames(vapply(z, `[[`, "", "frase"),
            vapply(z, `[[`, "", "g")))
}

# Filas de contraste_cifra de una afirmación publicada (que puede ser varias
# fundidas: el orden se separa por frase) con su documento enlazado; NULL si no
# hay.
.hx_cifras_de <- function(cc_all, ids, doc, doc_de) {
    out <- list()
    for (i in seq_along(ids)) for (r in cc_all[[ids[i]]] %||% list()) {
        did <- if (
                is.null(r$documento_id)) NA_character_ else as.character(
                    r$documento_id)
        r$documento <- doc_de(did) %||% doc_de(doc$id[match(did, doc$sha256)])
        r$documento_id <- NULL
        if (!is.null(r$consulta_serie) &&
                !is.null(r$documento)) r$documento$consulta <- r$consulta_serie
        r$consulta_serie <- NULL
        r$orden <- (r$orden %||% 1L) + 100L * (i - 1L)
        out[[length(out) + 1L]] <- r
    }
    if (length(out)) out else NULL
}

# Propuestas del verificador local por capas (verificador_lote(),
# R/verificador_lote.R): una línea por afirmación en
# data/verificador/propuestas.jsonl
# (gana la última). Devuelve lista nombrada por id de afirmación con lo que la
# ficha muestra; autor regla:/modelo:, siempre sin verificar.
.hx_propuestas_verificador <- function(
        ruta = "data/verificador/propuestas.jsonl") {
    if (!file.exists(ruta)) return(list())
    l <- readLines(ruta, warn = FALSE, encoding = "UTF-8")
    l <- l[nzchar(l)]
    out <- list()
    for (x in l) {
        d <- tryCatch(jsonlite::fromJSON(x, simplifyVector = FALSE),
            error = function(e) NULL)
        if (is.null(d) || is.null(d$afirmacion_id)) next
        ev <- lapply(d$evidencia %||% list(),
            function(e) e[c("tipo", "fuente", "organismo", "url", "sha256",
                "texto", "similitud")])
        out[[d$afirmacion_id]] <- list(veredicto = d$veredicto, autor = d$autor,
            confianza = d$confianza, capa = d$capa, metodo = d$metodo,
            nota = d$nota, evidencia = ev,
            fuentes_sugeridas = d$fuentes_sugeridas, generado = d$generado,
            estado_verificacion = "sin verificar")
    }
    out
}

# Magnitud detectada por el modelo local (propuesta «b»; asistente:qwen3:8b,
# SIN VERIFICAR).
# Lee data/contexto/pasada_*_g{0,1}.jsonl
# (procesos/99_archivo/contexto_pasada.py) sin tocar la base. Solo las salidas
# con esquema válido, cita contenida
# en la ventana, confianza alta y magnitud dicha. Es un dato descriptivo («de
# qué habla la cifra»), nunca un veredicto.
.hx_magnitudes_qwen <- local({
    memo <- NULL
    sello <- NULL
    function(dir = "data/contexto") {
        fn <- list.files(dir, "^pasada_.*_g[01]\\.jsonl$", full.names = TRUE)
        if (!length(fn)) return(list())
        s <- paste(fn, file.mtime(fn), collapse = "|")
        if (identical(s, sello)) return(memo)
        out <- list()
        for (f in fn) for (x in readLines(f, warn = FALSE,
            encoding = "UTF-8")) {
            if (!nzchar(x)) next
            d <- tryCatch(jsonlite::fromJSON(x, simplifyVector = FALSE),
                error = function(e) NULL)
            z <- d$salida
            if (is.null(d) || is.null(z) || !isTRUE(z$cita_ok) ||
                    !identical(z$confianza, "alta")) next
            m <- trimws(z$magnitud %||% "")
            if (!nzchar(m) || tolower(m) %in%
                    c("no consta", "ninguna", "ninguno")) next
            u <- trimws(z$unidad %||% "")
            v <- trimws(as.character(z$valor %||% ""))
            if (tolower(u) %in%
                    c("", "ninguna", "ninguno", "no consta", "unidad",
                        "unidades", "unitat", "unitats")) u <- ""
            if (nzchar(u) &&
                    # «105 euros» + «euros»
                    grepl(u, v, ignore.case = TRUE, fixed = TRUE)) u <- ""
            if (u %in% c("%", "porcentaje") && nzchar(v)) {
                v <- paste0(sub("\\s*%$", "", v), " %")
                u <- "" }
            out[[d$id]] <- list(que = m, referente = z$referente %||% "",
                valor = trimws(paste(v, u)), lugar = z$territorio %||% "",
                periodo = z$periodo %||% "", cita = z$cita_contexto %||% "",
                porque = z$por_que %||% "")
        }
        memo <<- out
        sello <<- s
        out
    }
})
# ¿alguna palabra (≥ 3 letras o un número) de `x` aparece en el texto? Para no
# publicar un lugar o periodo que el modelo se inventó.
.hx_aparece <- function(x, txt) {
    if (!nzchar(x) || tolower(x) %in%
            c("no consta", "ninguno", "ninguna")) return(FALSE)
    t <- strsplit(tolower(gsub("[^[:alnum:]áéíóúñüç ]", " ", x)), "\\s+")[[1]]
    t <- t[nchar(t) >= 3 | grepl("^[0-9]+$", t)]
    length(t) > 0 && any(vapply(t, grepl, NA, x = txt, fixed = TRUE))
}

# =============================================================================
# Publicación: íntegra o por tramos (regla:publicacion-v1)
# modelo/hechos/publicacion.csv: la primera regla que casa decide si la
# transcripción de la
# pieza se publica ENTERA (actos institucionales) o solo en TRAMOS (cada
# afirmación analizada
# con ≈1 min de contexto a cada lado y el enlace al original con el minuto).
# Tapado de oyentes (regla:oyentes-v1): teléfonos y nombres de oyentes en
# llamadas, en todo
# lo publicado (modelo/hechos/oyentes.csv, oyentes_marcas.txt,
# nombres_pila.txt).
# =============================================================================
.HX_TRAMO_CONTEXTO_S <- 60

.hx_publicacion_reglas <- function(
        ruta = "modelo/hechos/publicacion.csv") utils::read.csv(ruta,
            stringsAsFactors = FALSE, encoding = "UTF-8")

# Decisión por medio (modelo/medios/tdm.csv, columna `decision`; único punto de
# verdad):
#   «no sin autorización» → retirar nada en la web (reserva de minería de textos
#   y datos)
#   «analizado_sin_mostrar» → oculto se analiza y no se muestra (sin filas hoy;
#   se conserva como palanca jurídica)
#   «solo_citas» → solo_citas afirmaciones literales cortas con su análisis y
#   enlace, sin transcripción ni tramos (art. 32.1 LPI)
#   «se transcribe»         → todo
# `canales`: ids o globs separados por «;» (pod_cope_*; yt_cope). Si casan
# varias filas, decide la más restrictiva.
# Retirar, ocultar o publicar un medio = cambiar la celda y volver a exportar.
.TDM_DECISION <- c("no sin autorización" = "retirar",
    "analizado_sin_mostrar" = "oculto", "solo_citas" = "solo_citas",
    "se transcribe" = "todo")
.tdm <- local({
    cache <- NULL
    function(ruta = file.path(.raiz(), "modelo", "medios", "tdm.csv")) {
        clave <- list(ruta, file.mtime(ruta))
        if (is.na(clave[[2]])) stop("Falta ", ruta,
            ": sin él no se sabe qué medios retirar")
        if (identical(clave, cache$clave)) return(cache$t)
        t <- utils::read.csv(ruta, colClasses = "character", encoding = "UTF-8")
        t$nivel <- unname(.TDM_DECISION[t$decision])
        if (anyNA(t$nivel)) stop("tdm.csv: decisión desconocida: ",
            paste(unique(t$decision[is.na(t$nivel)]), collapse = ", "))
        t$re <- vapply(strsplit(t$canales, ";", fixed = TRUE), function(g) {
            g <- trimws(g)
            g <- g[nzchar(g)]
            paste0("^(",
                paste(gsub("*", ".*", gsub(".", "\\.", g, fixed = TRUE),
                    fixed = TRUE), collapse = "|"), ")$")
        }, "")
        # de más a menos restrictiva
        t <- t[order(match(t$nivel, .TDM_DECISION)), ]
        cache <<- list(clave = clave, t = t)
        t
    }
})

# Tipo de ente de cada canal según modelo/medios/canales.csv (medio, partido,
# institucion, persona; NA si no está)
.canal_tipo <- local({
    cache <- NULL
    function(canal_id,
            ruta = file.path(.raiz(), "modelo", "medios", "canales.csv")) {
        clave <- list(ruta, file.mtime(ruta))
        if (!identical(clave, cache$clave)) {
            x <- utils::read.csv(ruta, colClasses = "character",
                encoding = "UTF-8")
            cache <<- list(clave = clave,
                t = stats::setNames(x$ente_tipo, x$id))
        }
        unname(cache$t[canal_id])
    }
})

# Canales activos de medios sin fila en tdm.csv (para avisar al exportar)
tdm_sin_fila <- function(ruta = file.path(.raiz(), "modelo", "medios",
    "canales.csv")) {
    x <- utils::read.csv(ruta, colClasses = "character", encoding = "UTF-8")
    x <- x[x$estado == "activo" & x$ente_tipo == "medio" &
        grepl("^(yt_|web_|pod_|tv_)", x$id), ]
    x$id[is.na(.tdm_fila(x$id))]
}

# Fila de .tdm() que decide cada canal (NA si ninguna casa)
.tdm_fila <- function(canal_id) {
    t <- .tdm()
    f <- rep(NA_integer_, length(canal_id))
    for (i in seq_len(nrow(t))) f[is.na(f) &
        grepl(t$re[i], canal_id, perl = TRUE)] <- i
    f
}

# Decisión de cada canal: «retirar», «oculto», «solo_citas» o «todo». La beta
# (`nivel = "completo"`, solo el usuario)
# lo muestra todo menos lo retirado: la reserva de minería no depende del nivel.
.medio_decision <- function(canal_id, nivel = "publico") {
    d <- .tdm()$nivel[.tdm_fila(canal_id)]
    # sin fila en tdm.csv: un medio (o un canal desconocido) va a «solo_citas»
    # hasta revisar su aviso legal; partidos,
    # instituciones y personas, «todo» («por defecto solo
    # citas + revisar»)
    sin <- is.na(d)
    d[sin] <- ifelse(.canal_tipo(canal_id[sin]) %in%
        c("partido", "institucion", "persona"), "todo", "solo_citas")
    if (identical(nivel, "completo")) d[d != "retirar"] <- "todo"
    d
}

# FALSE para los canales ocultos. Lo retirado se filtra aparte
# (.medio_decision() == "retirar"), porque Activos y tertulias
# siguen usando sus metadatos.
.medio_mostrable <- function(canal_id,
        nivel = "publico") .medio_decision(canal_id, nivel) != "oculto"

# Fragmento SQL « AND <col> NOT IN (…)» con los canales ocultos, para los
# exportadores que consultan `pieza` directamente
.sql_mostrable <- function(con, col = "p.canal_id") {
    id <- DBI::dbGetQuery(con, "SELECT id FROM canal")$id
    id <- id[!.medio_mostrable(id)]
    if (!length(id)) "" else sprintf(" AND %s NOT IN (%s)", col,
        paste0("'", gsub("'", "''", id), "'", collapse = ","))
}

# Modo de publicación de una pieza: «integra» o «tramos» (lo dudoso, a tramos)
.hx_modo_publicacion <- function(tipo_pieza, canal_id, propio,
        reglas = .hx_publicacion_reglas()) {
    tipo_pieza <- if (is.na(tipo_pieza)) "" else tipo_pieza
    for (r in seq_len(nrow(reglas))) {
        ok_t <- reglas$tipo_pieza[r] == "." ||
            # «.» = cualquier tipo, también sin tipo
            grepl(reglas$tipo_pieza[r], tipo_pieza, perl = TRUE)
        ok_p <- reglas$propio[r] %in% c(".", "") ||
            identical(as.integer(propio), as.integer(reglas$propio[r]))
        ok_c <- grepl(reglas$canal_id[r], canal_id, perl = TRUE)
        if (ok_t && ok_p && ok_c) return(reglas$modo[r])
    }
    "tramos"
}

.hx_oyentes <- local({
    memo <- NULL
    function(con = NULL) {
        if (is.null(memo)) {
            pila <- if (file.exists("modelo/hechos/nombres_pila.txt"))
                grep("^\\s*(#|$)",
                    readLines("modelo/hechos/nombres_pila.txt", warn = FALSE,
                        encoding = "UTF-8"), value = TRUE,
                    invert = TRUE) else character(0)
            if (!is.null(con)) pila <- c(pila,
                tryCatch(.hx_nombres_pila(con),
                    error = function(e) character(0)))
            pila <- setdiff(unique(pila[nchar(pila) >= 3]),
                c("don", "dona", "del", "los", "las", "san", "santa", "sra",
                    "dra"))
            marcas <- grep("^\\s*(#|$)",
                readLines("modelo/hechos/oyentes_marcas.txt", warn = FALSE,
                    encoding = "UTF-8"), value = TRUE, invert = TRUE)
            memo <<- list(reglas = utils::read.csv("modelo/hechos/oyentes.csv",
                stringsAsFactors = FALSE, encoding = "UTF-8"),
                pila = pila, marcas = paste(marcas, collapse = "|"))
        }
        memo
    }
})

# Nombres de pila de quien presenta o colabora en ese canal (no son oyentes): no
# se tapan
.hx_oyentes_excluir <- local({
    memo <- NULL
    function(canal_id) {
        if (is.null(memo)) memo <<- do.call(rbind,
            lapply(c("modelo/hechos/presentadores.csv",
                "modelo/hechos/colaboradores.csv",
                "modelo/hechos/colaboradores_fijos.csv"),
                function(f) if (file.exists(f)) utils::read.csv(f,
                    stringsAsFactors = FALSE, encoding = "UTF-8")[,
                        c("canal_id", "nombre")]))
        unique(stringi::stri_trans_general(tolower(sub("\\s.*$", "",
            memo$nombre[memo$canal_id == canal_id])), "Latin-ASCII"))
    }
})

# TRUE en las frases que están a ≤ 4 de una marca de llamada de oyentes
.hx_oyente_contexto <- function(txt, o = .hx_oyentes()) {
    if (!length(txt)) return(logical(0))
    m <- as.numeric(grepl(o$marcas, txt, ignore.case = TRUE, perl = TRUE))
    n <- length(m)
    cs <- c(0, cumsum(m))
    a <- pmax(1, seq_len(n) - 4)
    b <- pmin(n, seq_len(n) + 4)
    (cs[b + 1] - cs[a]) > 0
}

# Tapa teléfonos (siempre) y nombres de oyentes (solo donde `ctx` es TRUE y que
# no sean de quien presenta o colabora: `excluir`).
.hx_tapar <- function(txt, ctx = rep(FALSE, length(txt)), o = .hx_oyentes(),
        excluir = character(0)) {
    if (!length(txt)) return(txt)
    na <- is.na(txt)
    txt[na] <- ""
    for (r in which(o$reglas$clase == "telefono"))
        txt <- gsub(o$reglas$patron[r], "[teléfono]", txt, perl = TRUE)
    nm <- "[A-ZÁÉÍÓÚÑ][a-záéíóúñü]+"
    k <- which(ctx & nzchar(txt))
    if (length(k)) for (r in which(o$reglas$clase == "nombre")) {
        pat <- gsub("@NOMBRE@", nm, o$reglas$patron[r], fixed = TRUE)
        m <- gregexpr(pat, txt[k], perl = TRUE)
        reg <- regmatches(txt[k], m)
        hay <- lengths(reg) > 0
        if (!any(hay)) next
        reg[hay] <- lapply(reg[hay], function(v) {
            pn <- stringi::stri_trans_general(tolower(sub("\\s.*$", "", v)),
                "Latin-ASCII")
            ifelse(pn %in% o$pila & !pn %in% excluir, "[nombre]", v) })
        regmatches(txt[k], m) <- reg
    }
    txt[na] <- NA_character_
    txt
}

# Reparte `idx` entre procesos hijos (parallel::mclapply, núcleos en la variable
# HECHOS_NUCLEOS, 8 por defecto; 1 = en serie).
# `f(i, bd)`: `bd` es una conexión SQLite de solo lectura propia de cada hijo
# (nunca la del padre por fork). El orden del resultado
# es el de `idx`; si un hijo falla, se rehace todo en serie con la conexión del
# padre. (la exportación
# completa tardaba ≈105 min, casi todo aquí.)
.hx_paralelo <- function(idx, f, con = NULL) {
    nc <- suppressWarnings(as.integer(Sys.getenv("HECHOS_NUCLEOS", "8")))
    if (is.na(nc) || nc < 1L) nc <- 8L
    serie <- function() lapply(idx, f, bd = con)
    if (nc == 1L || length(idx) < 4L * nc || .Platform$OS.type !=
            "unix") return(serie())
    grupos <- split(seq_along(idx), seq_along(idx) %% nc)
    ruta <- if (!is.null(con)) con@dbname else NULL
    res <- parallel::mclapply(grupos, function(g) {
        bd <- NULL
        if (!is.null(ruta)) {
            bd <- DBI::dbConnect(RSQLite::SQLite(), ruta,
                flags = RSQLite::SQLITE_RO)
            DBI::dbExecute(bd, "PRAGMA busy_timeout = 60000")
            on.exit(DBI::dbDisconnect(bd)) }
        lapply(idx[g], f, bd = bd)
    }, mc.cores = nc, mc.preschedule = FALSE)
    if (any(vapply(res, function(r) inherits(r, "try-error") || is.null(r),
        NA))) { message("HECHOS: un proceso hijo falló; se rehace en serie")
        return(serie()) }
    out <- vector("list", length(idx))
    for (k in seq_along(grupos)) out[grupos[[k]]] <- res[[k]]
    out
}

# Escribir solo si cambia: serializa en memoria igual
# que jsonlite::write_json (mismo texto + salto de línea),
# lo compara byte a byte con el fichero que hay y solo entonces escribe, de
# forma atómica (temporal + cambio de nombre).
# `est` es un entorno con contadores (escritos, iguales). Con
# `ignorar_generado`, el campo «generado» (el del índice y el de los
# «relativos» de cada ficha, que contrastes.jsonl renueva en cada pasada) no
# cuenta (eran ≈500 fichas reescritas cada 15 min solo por eso).
.hx_escribir <- function(obj, ruta, est, ignorar_generado = FALSE, ...) {
    json <- jsonlite::toJSON(obj, ...)
    nuevo <- charToRaw(paste0(enc2utf8(as.character(json)), "\n"))
    if (file.exists(ruta)) {
        viejo <- readBin(ruta, "raw", file.size(ruta))
        if (identical(viejo, nuevo)) { est$iguales <- est$iguales + 1L
            return(invisible(FALSE)) }
        if (ignorar_generado) {
            q <- function(r) gsub('"generado":"[^"]*"', '"generado":""',
                rawToChar(r))
            if (identical(q(viejo), q(nuevo))) { est$iguales <- est$iguales + 1L
                return(invisible(FALSE)) }
        }
    }
    tmp <- paste0(ruta, ".tmp", Sys.getpid())
    writeBin(nuevo, tmp)
    file.rename(tmp, ruta)
    est$escritos <- est$escritos + 1L
    invisible(TRUE)
}

# ---- Caché de HECHOS (notas/plan_base.md): no recalcular lo que no ha
# cambiado ----
# Cada caché es un .rds en data/cache/hechos/ (fuera de web/) con una `version`
# y un objeto `e` (entradas por clave). La `version` mezcla el md5 del código
# que lo produce y el de las reglas que lee: solo los R/*.R y modelo/ que
# alcanzan las funciones de partida de cada caché (`seeds`; se derivan del
# propio código, ver `.hx_deps()` en hechos_firma.R), con el
# código tal como estaba al cargar el paquete. Si algo de eso cambia, la caché
# entera se descarta; editar otro espacio (R/botlab.R, modelo/botlab/…) no.
# Cada entrada lleva además la huella de sus propias entradas
# (texto, partidos, propuestas…), así que solo se rehace lo que cambia.
# Resultado idéntico al de sin caché (se comprobó byte a byte).
# Desactivar: options(realidad.hechos_cache = FALSE) o HECHOS_COMPLETO=1.
# Borrarla del todo: unlink("data/cache/hechos", recursive = TRUE).
.HX_R_MD5 <- local({
    f <- sort(list.files("R", "\\.R$", full.names = TRUE))
    stats::setNames(unname(tools::md5sum(f)), f) })
.HX_CODIGO_V <- if (all(file.path("R", c("hechos.R", "mitines.R",
        "entrevistas.R", "hoy.R")) %in% names(.HX_R_MD5))) "ok" else
    NA_character_
.hx_cache_activa <- function() !identical(getOption("realidad.hechos_cache",
    TRUE), FALSE) && Sys.getenv("HECHOS_COMPLETO") != "1" &&
    !is.na(.HX_CODIGO_V)
.hx_cache_version <- function(extra = NULL, seeds, excluir = character()) {
    digest::digest(list(.hx_dep_hash(seeds, excluir), extra))
}
# `e`: lista con nombre; vacía si la caché no vale (otra versión, ilegible,
# desactivada)
.hx_cache_leer <- function(nombre, version) {
    ruta <- file.path("data/cache/hechos", paste0(nombre, ".rds"))
    z <- if (.hx_cache_activa() && file.exists(ruta)) tryCatch(readRDS(ruta),
        error = function(e) NULL)
    if (is.null(z) || !identical(z$version, version)) list() else z$e
}
.hx_cache_guardar <- function(nombre, version, e) {
    if (!.hx_cache_activa()) return(invisible(FALSE))
    dir.create("data/cache/hechos", recursive = TRUE, showWarnings = FALSE)
    ruta <- file.path("data/cache/hechos", paste0(nombre, ".rds"))
    tmp <- paste0(ruta, ".tmp", Sys.getpid())
    saveRDS(list(version = version, e = e), tmp)
    file.rename(tmp, ruta)
    invisible(TRUE)
}

# Personas nombradas en cada pieza, con caché por pieza: huella = texto y
# minutos de los segmentos (ya corregidos) + claves (clave y ente_id).
# `completo`: pasada con todas las piezas (la caché se reemplaza); si es un
# subconjunto (solo/trozo), se añade a lo que ya había.
.hx_personas <- function(segs, tids, claves, completo = TRUE) {
    ver <- .hx_cache_version(list(claves$clave, claves$ente_id),
        ".hx_personas")
    ant <- .hx_cache_leer("personas", ver)
    huella <- vapply(segs,
        function(s) digest::digest(list(s$t_inicio, s$texto)), "")
    valen <- vapply(seq_along(tids),
        function(i) identical(ant[[tids[i]]]$huella, huella[i]), NA)
    nuevos <- .hx_paralelo(which(!valen),
        function(i, ...) .hx_personas_de(segs[[i]], claves))
    pers <- lapply(seq_along(tids), function(i) ant[[tids[i]]]$per)
    pers[!valen] <- nuevos
    message("HECHOS: personas de ", sum(!valen), " piezas calculadas, ",
        sum(valen), " de la caché")
    if (any(!valen) || (completo && !identical(names(ant), tids))) {
        nuevo <- stats::setNames(lapply(seq_along(tids),
            function(i) list(huella = huella[i], per = pers[[i]])), tids)
        if (!completo) { ant[names(nuevo)] <- nuevo
            nuevo <- ant }
        .hx_cache_guardar("personas", ver, nuevo)
    }
    pers
}

# Caché de términos por pieza (era 785 s de 3.150 s).
# Los términos de una pieza salen solo de su texto y de las reglas
# (vacías, familias, R/hoy.R), así que se guardan en
# data/cache/hechos_terminos.rds con la huella del texto de cada pieza (md5 del
# texto ya corregido).
# Si la huella no cambia, se reutilizan; si cambia o la pieza es nueva, se
# calculan. Todo se invalida si cambian las reglas o el código
# (campo `version`), cada semana ISO (pasada completa) o con HECHOS_COMPLETO=1
# (respaldo: ignora la caché y la rehace).
# Lo poblacional (TF-IDF, claves, «de qué trata») NO se cachea: depende de
# cuántas piezas hay y se rehace entero siempre.
.hx_terminos <- function(segs, tids, vacias, familias, guardar = TRUE) {
    ruta <- "data/cache/hechos_terminos.rds"
    version <- digest::digest(list(readLines("R/hoy.R", warn = FALSE), vacias,
        familias, format(Sys.Date(), "%G-%V")))
    ant <- if (Sys.getenv("HECHOS_COMPLETO") != "1" &&
            file.exists(ruta)) tryCatch(readRDS(ruta), error = function(e) NULL)
    piezas <- if (identical(ant$version, version)) ant$piezas else list()
    huella <- vapply(segs, function(s) digest::digest(s$texto), "")
    valen <- vapply(seq_along(tids),
        function(i) identical(piezas[[tids[i]]]$huella, huella[i]), NA)
    nuevos <- .hx_paralelo(which(!valen), function(i, ...) { s <- segs[[i]]
        if (nrow(s)) .hoy_terminos(s$texto, vacias, familias) else list() })
    tms <- lapply(seq_along(tids), function(i) piezas[[tids[i]]]$tm)
    tms[!valen] <- nuevos
    message("HECHOS: términos de ", sum(!valen), " piezas calculados, ",
        sum(valen), " de la caché")
    #  sin cambios (misma versión, mismas piezas, todas de la caché)
    # no se reescribe: son 180 MB y ≈25 s por pasada
    if (guardar &&
            (any(!valen) || !identical(ant$version, version) ||
                !identical(names(piezas), tids))) {
        dir.create(dirname(ruta), showWarnings = FALSE)
        saveRDS(list(version = version,
            piezas = stats::setNames(lapply(seq_along(tids),
                function(i) list(huella = huella[i], tm = tms[[i]])), tids)),
            paste0(ruta, ".tmp"))
        file.rename(paste0(ruta, ".tmp"), ruta)
    }
    tms
}

# Estado de una frase a partir de sus cifras (regla:estado-por-cifras-v1; sin
# verificar).
# `filas`: lista de filas de contraste_cifra de la frase (tras .hx_cifras_de).
# El estado de la frase es el de sus filas (que ya llevan la tolerancia
# declarada: porcentajes ±5 puntos si el oficial es >= 20 %, si no ±5 %
# relativo; el resto ±5 % relativo): una cifra sin dato no hunde a las demás.
# Filas de una misma cifra (misma cifra_dicha y valor: lecturas alternativas del
# periodo) que se contradicen no deciden nada (se deja el estado
# que ya tenía); tampoco si alguna es «otra magnitud». Solo se corrige
# coincide/no_coincide; nunca lo verificado por una persona.
# Devuelve NULL si no cambia nada, o list(estado, porque) con el porqué por
# cifra.
.hx_estado_por_cifras <- function(filas, estado, verificado_por = NA) {
    if (!length(filas) || !estado %in% c("coincide", "no_coincide") ||
            !is.na(verificado_por)) return(NULL)
    g <- function(r, k) { v <- r[[k]]
        if (is.null(v) || length(v) != 1) NA else v }
    ver <- vapply(filas, function(r) as.character(g(r, "veredicto")), "")
    ver[is.na(ver)] <- "sin_dato"
    cif <- vapply(filas,
        function(r) paste(g(r, "cifra_dicha"), g(r, "valor_dicho")), "")
    por <- vapply(split(ver, factor(cif, levels = unique(cif))), function(v) {
        v <- setdiff(v, "sin_dato")
        if (!length(v)) "sin_dato" else if ("otra_magnitud" %in%
                v) "otra_magnitud" else if (all(v == "coincide")) "coincide"
        else if (all(v == "no_coincide")) "no_coincide" else "ambigua" }, "")
    dec <- setdiff(por, "sin_dato")
    if (!length(dec) ||
            any(dec %in% c("ambigua", "otra_magnitud"))) return(NULL)
    nuevo <- if ("no_coincide" %in% dec) "no_coincide" else "coincide"
    if (identical(nuevo, estado)) return(NULL)
    et <- c(coincide = "coincide", no_coincide = "no coincide",
        sin_dato = "sin dato oficial")
    cifra_txt <- vapply(names(por), function(k) sub(" [-0-9.e+]+$", "", k), "")
    list(estado = nuevo,
        porque = paste0("Por cifra: ",
            paste0(cifra_txt, " ", et[por], collapse = "; "), ". ",
            if (any(por ==
                "sin_dato")) paste0("Una cifra sin dato oficial no cuenta ",
                    "contra la frase; queda pendiente de comprobar. ") else "",
            paste0(
                "Estado de la frase deducido de sus cifras con la tolerancia ",
                "declarada (regla:estado-por-cifras-v1; asistente:claude, sin ",
                "verificar).")))
}

# Versiones de una misma emisión (regla:version-emision-v1; sin verificar):
# mismo canal, mismo día, título igual
# una vez quitadas las etiquetas de versión («lengua de signos», «LSE»,
# «subtitulado», «audiodescripción») y duración de la transcripción ±1 %.
# La principal es la versión sin etiqueta; si ninguna la lleva, la que más
# contraste tiene (después, el id menor). Las demás se pliegan bajo ella:
# no salen como ficha aparte (su transcripción y sus afirmaciones se conservan
# en la base). Devuelve sec, princ, motivo.
.HX_VERSION_RX <- paste0("(?i)\\s*[-–|(]?\\s*(lengua de signos( ",
    "espa[nñ]ola)?|\\bLSE\\b|subtitulad[oa]s?|con subt[ií]tulos|",
    "audiodescripci[oó]n|audiodescrit[oa])\\s*\\)?\\s*")
.hx_versiones <- function(con, p) {
    vacio <- data.frame(sec = character(0), princ = character(0),
        motivo = character(0), stringsAsFactors = FALSE)
    if (nrow(p) < 2 || is.null(p$dur_t)) return(vacio)
    tag <- grepl(.HX_VERSION_RX, p$titulo, perl = TRUE)
    base <- trimws(gsub("[^[:alnum:]]+", " ",
        tolower(gsub(.HX_VERSION_RX, " ", p$titulo, perl = TRUE))))
    gr <- split(seq_len(nrow(p)),
        paste(p$canal_id, substr(p$publicado_en, 1, 10), base))
    out <- list()
    for (k in gr[lengths(gr) > 1]) {
        k <- k[!is.na(p$dur_t[k])]
        if (length(k) < 2) next
        con_c <- function(i) { tid <- p$transcripcion_id[i]
            DBI::dbGetQuery(con,
                "SELECT count(*) n
                    FROM afirmacion
                    WHERE origen_tipo = 'transcripcion' AND origen_id >= ? AND
                        origen_id < ? AND estado IN ('coincide', 'no_coincide',
                        'otra_magnitud', 'coincide_prensa',
                        'no_coincide_prensa', 'coincide_fuente_citada',
                        'no_coincide_fuente_citada')",
                params = list(paste0(tid, "#"), paste0(tid, "$")))$n }
        cc <- if (length(unique(tag[k])) == 1) vapply(k, con_c, 0) else rep(0,
            length(k))
        k <- k[order(tag[k], -cc, p$id[k])]
        pr <- k[1]
        ya <- pr
        for (j in k[-1]) if (abs(p$dur_t[j] / p$dur_t[pr] - 1) <= 0.01 &&
                p$id[j] != p$id[pr]) {
            out[[length(out) + 1L]] <- data.frame(sec = p$id[j],
                princ = p$id[pr], stringsAsFactors = FALSE,
                motivo = if (tag[j] &&
                        !tag[
                            pr]) "lengua de signos o subtitulado" else paste0(
                                "misma ",
                                "emisión"))
        }
    }
    if (length(out)) do.call(rbind, out) else vacio
}

# nivel = "publico" (por defecto): regla:publicacion-v1, íntegras solo de actos
# institucionales y tramos del resto.
# nivel = "completo" (posible web privada; sin probar): todas las
# íntegras; se siguen tapando teléfonos y nombres de oyentes.
# Registro de correcciones (modelo/correcciones/correcciones.csv):
# las afirmaciones (id afi_…) o fichas (id pie_…) corregidas salen con
# `correcciones` (fecha, antes, ahora, porque, fuente, autor) y la web pinta
# «Corregido el DD-MM-AAAA» con el detalle en tooltip.
.hx_corr_leer <- function(ruta = "modelo/correcciones/correcciones.csv") {
    if (!file.exists(ruta)) return(NULL)
    z <- tryCatch(utils::read.csv(ruta, colClasses = "character",
        encoding = "UTF-8", na.strings = character(0)),
        error = function(e) NULL)
    if (is.null(z) || !nrow(z)) return(NULL)
    z[z$pieza_o_ficha != "-" & nzchar(z$pieza_o_ficha), , drop = FALSE]
}
.hx_corr_de <- function(tab, ids) {
    if (is.null(tab)) return(NULL)
    z <- tab[tab$pieza_o_ficha %in% ids, , drop = FALSE]
    if (!nrow(z)) return(NULL)
    z <- z[order(z$fecha), ]
    lapply(seq_len(nrow(z)),
        function(j) as.list(z[j,
            c("fecha", "antes", "ahora", "porque", "fuente", "autor")]))
}

#' Exportar las fichas de HECHOS
#' @export
hechos_exportar <- function(con, dir = "web/datos/hechos", solo = NULL,
        nivel = c("publico", "completo"), trozo = NULL) {
    # sin hablantes excluidos (regla:hablantes-excluidos-v1,
    # R/publicar_filtros.R): al salir, solo reescribe los JSON que
    # los citen
    t_excl <- Sys.time() - 1
    on.exit(.excluir_en_salida(con, dir, t_excl), add = TRUE)
    # trozo = c(k, n): solo procesa las fichas i con (i - 1) %% n == k - 1
    # (exportación en paralelo; lo global se calcula entero en cada proceso;
    # sin mítines ni retirada de huérfanas; escribe un indice.json parcial que
    # se une aparte).
    nivel <- match.arg(nivel)
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    # aviso: medios activos sin revisión legal (salen como «solo citas» hasta
    # tener fila en tdm.csv)
    sf <- tryCatch(tdm_sin_fila(), error = function(e) character(0))
    if (length(sf)) message("tdm.csv: ", length(sf),
        " canales de medios activos sin fila (solo citas hasta revisar): ",
        paste(utils::head(sf, 10), collapse = ", "), if (length(sf) > 10) " …")
    # cronómetro por fase y contadores de ficheros: una línea por
    # pasada en data/registros/medios/exportar_hechos.log
    est <- new.env()
    est$escritos <- 0L
    est$iguales <- 0L
    est$borrados <- 0L
    .t_ini <- Sys.time()
    .t_ult <- .t_ini
    fases <- numeric(0)
    marca <- function(n) { ahora <- Sys.time()
        fases[n] <<- round(as.numeric(difftime(ahora, .t_ult, units = "secs")),
            1)
        .t_ult <<- ahora }
    re_pub <- grep("^\\s*(#|$)",
        readLines("modelo/hechos/publicidad.txt", warn = FALSE,
            encoding = "UTF-8"), value = TRUE, invert = TRUE)
    # indicador oficial que casa con cada dato: el mismo emparejado que el
    # triaje (.triaje_clasificar); la vista pliega los que no tienen
    # (regla:plegado-v1, 2026-12-21)
    nc_tab <- utils::read.csv("modelo/afirmaciones/no_comprobable.csv",
        encoding = "UTF-8", stringsAsFactors = FALSE)
    ind_tab <- utils::read.csv("modelo/afirmaciones/indicadores.csv",
        encoding = "UTF-8", stringsAsFactors = FALSE)
    # rango sobre el índice (el LIKE recorría la tabla entera por
    # transcripción: 45 s)
    # un mitin analizado sale con ficha aunque no case ninguna regla
    # (Matute); otra lengua: la ficha sale aunque tenga
    # 0 afirmaciones
    p <- DBI::dbGetQuery(con, "
        SELECT p.id, p.url, p.titulo, p.descripcion, p.tipo_pieza,
            p.publicado_en, p.duracion_s, p.canal_id, c.nombre AS canal,
            c.plataforma, c.propio AS canal_propio, f.id AS fuente_id,
            f.sha256, f.fecha_captura, t.id AS transcripcion_id, t.duracion_s
            AS dur_t, t.modelo, t.diarizada, COALESCE(NULLIF(t.idioma, ''),
            'es') AS idioma
        FROM pieza p
        JOIN canal c ON c.id = p.canal_id
        JOIN fuente f ON f.id = p.fuente_id
        JOIN transcripcion t ON t.fuente_id = f.id
        WHERE EXISTS (SELECT 1 FROM afirmacion a WHERE a.origen_tipo =
            'transcripcion' AND a.origen_id >= t.id || '#' AND a.origen_id <
            t.id || '$') OR COALESCE(NULLIF(t.idioma, ''), 'es') <> 'es' OR
            p.tipo_pieza = 'mitin'")
    # `solo`: rehacer solo esas fichas (parche); el índice se completa con el
    # que ya hay (mítines)
    if (!is.null(solo)) p <- p[p$id %in% solo, ]
    if (!nrow(p)) { message("HECHOS: ninguna pieza con afirmaciones")
        return(invisible(0L)) }
    p$yt <- .yt_id(p$url)
    p$titulo <- .hx_texto(p$titulo)
    # qué se publica de cada medio (modelo/medios/tdm.csv): lo retirado y lo
    # oculto no tienen ficha, tramos ni índice (lo que hubiera
    # de antes sale como ficha huérfana y se borra); «solo_citas», ficha con
    # afirmaciones, contraste y enlace al minuto, sin t/
    dec <- .medio_decision(p$canal_id, nivel)
    fuera <- dec %in% c("retirar", "oculto")
    if (any(dec == "retirar")) message("HECHOS: ", sum(dec == "retirar"),
        " piezas retiradas por reserva de minería (modelo/medios/tdm.csv)")
    if (any(dec == "oculto")) message("HECHOS: ", sum(dec == "oculto"),
        paste0(" piezas analizadas sin mostrar (falta autorización; ",
            "modelo/medios/tdm.csv)"))
    p <- p[!fuera, , drop = FALSE]
    dec <- dec[!fuera]
    if (!nrow(p)) { message("HECHOS: ninguna pieza publicable")
        return(invisible(0L)) }
    # versiones de una misma emisión (regla:version-emision-v1): la
    # secundaria no tiene ficha propia; la principal la enlaza y el índice la
    # lista en `plegadas`
    vd <- .hx_versiones(con, p)
    ver_de <- list()
    plegadas <- list()
    if (nrow(vd)) {
        message("HECHOS: ", nrow(vd),
            " versiones de una misma emisi\u00f3n plegadas bajo su principal (",
            paste(vd$sec, "→", vd$princ, collapse = ", "), ")")
        for (r in seq_len(nrow(vd))) { s <- p[match(vd$sec[r], p$id), ]
            v <- list(id = s$id, titulo = s$titulo, url = s$url,
                motivo = vd$motivo[r])
            ver_de[[vd$princ[r]]] <- c(ver_de[[vd$princ[r]]], list(v))
            plegadas[[s$id]] <- c(v[c("url", "motivo")],
                list(principal = vd$princ[r])) }
        keep <- !p$id %in% vd$sec
        p <- p[keep, , drop = FALSE]
        dec <- dec[keep]
    }
    # el resto, íntegro o por tramos (regla:publicacion-v1,
    # modelo/hechos/publicacion.csv; la beta, íntegro) y tapado de oyentes
    # (regla:oyentes-v1)
    reglas_pub <- .hx_publicacion_reglas()
    oy <- .hx_oyentes(con)
    corr_tab <- .hx_corr_leer()
    p$modo <- if (nivel == "completo") rep("integra", nrow(p)) else
        vapply(seq_len(nrow(p)),
            function(i) .hx_modo_publicacion(p$tipo_pieza[i], p$canal_id[i],
                p$canal_propio[i], reglas_pub), "")
    p$modo[dec == "solo_citas"] <- "solo_citas"
    nom <- .nombres_titulo(p$titulo)
    doc <- DBI::dbGetQuery(con,
        "SELECT d.id, d.organismo, d.titulo, d.url, d.pagina, d.tipo_fuente,
                d.disponible, d.comprobado_en, f.sha256, f.fecha_captura,
                f.ruta_archivo
            FROM acervo_documento d
            LEFT JOIN fuente f ON f.id = d.fuente_id")
    # la copia propia solo se publica si la descarga oficial ya no responde
    dir_copia <- file.path(dirname(dir), "acervo")
    # también con 0 documentos
    doc$copia <- rep(NA_character_, nrow(doc))
    for (k in which(doc$disponible %in% 0L &
        file.exists(doc$ruta_archivo %||% ""))) {
        dir.create(dir_copia, recursive = TRUE, showWarnings = FALSE)
        nom <- paste0(doc$sha256[k], ".", tools::file_ext(doc$ruta_archivo[k]))
        file.copy(doc$ruta_archivo[k], file.path(dir_copia, nom),
            overwrite = TRUE)
        doc$copia[k] <- paste0("datos/acervo/", nom)
    }
    org <- acervo_reglas()
    doc_de <- function(id) { k <- match(id, doc$id)
        if (is.na(k)) NULL else {
            d <- as.list(doc[k,
                c("organismo", "titulo", "url", "pagina", "tipo_fuente",
                    "disponible", "comprobado_en", "sha256", "fecha_captura",
                    "copia")])
            # página legible del organismo (R/url_consulta.R,
            # regla:url-consulta-v1): la ficha enlaza «web» a ella y
            # «datos» a la descarga
            cq <- url_consulta(d$url, d$pagina, series = list())
            if (!is.na(cq)) d$consulta <- cq
            d } }
    cm_dir <- "fuentes/REDES/youtube/casos"
    cms <- do.call(rbind,
        lapply(list.files(cm_dir, "comentarios\\.csv$", recursive = TRUE,
            full.names = TRUE),
            function(f) utils::read.csv(f, stringsAsFactors = FALSE,
                encoding = "UTF-8")))
    claves <- medios_claves(con, alias = "modelo/medios/alias.csv")
    vacias <- c(readLines("modelo/hoy/palabras_vacias.txt", warn = FALSE,
        encoding = "UTF-8"),
        grep("^#",
            readLines("modelo/hechos/vacias_habla.txt", warn = FALSE,
                encoding = "UTF-8"), value = TRUE, invert = TRUE))
    familias <- utils::read.csv("modelo/hoy/familias.csv",
        colClasses = "character", encoding = "UTF-8", comment.char = "#")
    # términos de cada transcripción y en cuántas sale cada uno (para el peso
    # TF-IDF)
    marca("carga")
    # paralelo: mismo resultado que en serie (cada
    # hijo abre su conexión de solo lectura)
    segs <- .hx_paralelo(seq_len(nrow(p)), function(i, bd) {
        s <- .hx_segmentos(bd, p$transcripcion_id[i])
        s$texto <- .hx_correcciones(s$texto, p$idioma[i])
        s }, con = con)
    marca("segs")
    tms <- .hx_terminos(segs, p$transcripcion_id, vacias, familias,
        guardar = is.null(solo) && is.null(trozo))
    docs <- table(unlist(lapply(tms, function(t) unique(unlist(t)))))
    marca("terminos")
    # rendimiento: subconjunto de un `table` enorme por nombre era
    # lento; mismo valor
    docs <- stats::setNames(as.integer(docs), names(docs))
    # «De qué trata», para todas las fichas antes de escribirlas: cada parte
    # enlazada lleva el suyo
    # paralelo: cada proceso hijo abre su propia
    # conexión de solo lectura (`bd`); el resultado es idéntico al serie
    #  personas con caché por pieza (.hx_personas) y `docs` como
    # entorno (hash): ver .hx_de_que
    pers <- .hx_personas(segs, p$transcripcion_id, claves,
        completo = is.null(solo) && is.null(trozo))
    docs_e <- list2env(as.list(docs))
    dqs <- .hx_paralelo(seq_len(nrow(p)),
        function(i, bd) .hx_de_que(bd, segs[[i]], tms[[i]], docs_e, length(tms),
            p$canal_id[i],
            substr(p$publicado_en[i], 1, 10), claves, vacias, familias,
            tid = p$transcripcion_id[i], per = pers[[i]]), con = con)
    marca("de_que")
    # a quién se entrevista (regla:entrevistado-v1, R/entrevistas.R; sin
    # verificar):
    # piezas de tipo entrevista o con «entrevista» en el título, todos los
    # pasos; el resto (programas,
    # tertulias), solo «entrevista a X» en la descripción y el saludo en antena
    # en cualquier minuto
    en_ambito <- p$tipo_pieza %in% "entrevista" |
        grepl("(?i)\\bentrevista\\b", p$titulo, perl = TRUE)
    k_ent <- .ent_claves(con, claves)
    # con caché por pieza solo en la pasada completa (incremental)
    ident <- .hx_entrevistado(con, cbind(p, ambito = en_ambito), k_ent,
        cache = if (is.null(solo) && is.null(trozo)) "entrevistado")
    # protagonista de un acto (regla:protagonista-v1: «Desayuno informativo con
    # X», «Comparecencia de X»…)
    prota <- .hx_protagonista(con, p, k_ent)
    protagonista_de <- function(i) { j <- match(p$id[i], prota$id)
        if (is.na(j)) return(NULL)
        list(nombre = prota$nombre[j], ente_id = prota$ente_id[j],
            cargo = if (is.na(prota$cargo[j])) NULL else prota$cargo[j],
            forma = prota$forma[j], coloquio = prota$coloquio[j],
            t = if (is.na(prota$t[j])) NULL else prota$t[j],
            voz = if (is.na(prota$voz_n[j])) NULL else paste("voz",
                prota$voz_n[j]), regla = .PROTA_REGLA,
            autor = "asistente:claude", verificado = FALSE) }
    # nombres oídos que solo se parecen a alguien de la base, sin respaldo
    # escrito: no se publican; lista para revisar a mano
    pos <- attr(ident, "posibles")
    if (is.null(solo) && !is.null(pos) && nrow(pos)) utils::write.csv(pos,
        "data/medios/entrevistas_posibles.csv", row.names = FALSE,
        fileEncoding = "UTF-8")
    # cortes localizados sin nombre en el título: el invitado, por la
    # descripción del propio corte
    # («Hablamos con Isabel Castro Latorre, autora de…»): solo «entrevista a /
    # hablamos con X» (la descripción
    # de un corte de noticias nombra a otros: «el presidente Donald Trump…»)
    sin_nom <- unique(unlist(lapply(dqs,
        function(dq) vapply(Filter(function(e) is.null(e$invitado),
            dq$entrevistas %||% list()), `[[`, "", "id"))))
    if (length(sin_nom)) {
        pc <- DBI::dbGetQuery(con,
            sprintf(
                "SELECT p.id, p.canal_id, c.nombre AS canal, p.titulo,
                        p.descripcion, p.publicado_en
                    FROM pieza p
                    JOIN canal c ON c.id = p.canal_id
                    WHERE p.id IN (%s)", .lista_sql(sin_nom)))
        pc$tipo_pieza <- "corte"
        pc$transcripcion_id <- NA_character_
        pc$ambito <- FALSE
        ic <- .hx_entrevistado(con, pc, k_ent)
        ic <- ic[!is.na(ic$nombre) & !duplicated(ic$id), ]
        if (nrow(ic)) dqs <- lapply(dqs, function(dq) {
            if (length(dq$entrevistas)) dq$entrevistas <- lapply(dq$entrevistas,
                function(e) {
                    j <- match(e$id, ic$id)
                    if (is.null(e$invitado) &&
                            !is.na(j)) e$invitado <- ic$nombre[j]
                    e })
            dq })
    }
    # invitados de corte que salen 4 días o más en un canal: colaboradores
    # fijos, no entrevistas
    frec <- DBI::dbGetQuery(con,
        "SELECT p.canal_id, pt.invitado
            FROM pieza_tramo pt
            JOIN pieza p ON p.id = pt.pieza_id
            WHERE pt.invitado IS NOT NULL
            GROUP BY 1, 2
            HAVING count(DISTINCT substr(p.publicado_en, 1, 10)) >= 4")
    # regla:entrevistado-v3 (sin verificar): arriba de la ficha NO van las
    # secciones
    # fijas de
    # colaboradores (todo lo marcado `tipo: seccion`, p. ej. José Carlos Díez en
    # Más de uno) ni el invitado que es un colaborador recurrente del
    # canal (lista pública y editable `modelo/hechos/colaboradores_fijos.csv`:
    # mismo nombre en ≥ 3 emisiones distintas en 60 días; `fuente` auto,
    # conocido
    # o no = vetado). Las entrevistas puntuales siguen arriba, esté o no la
    # persona en la base. Lo quitado va a `seccion_menor` (no se muestra) y
    # sigue en la transcripción.
    fijos <- if (file.exists("modelo/hechos/colaboradores_fijos.csv")) {
        cf <- utils::read.csv("modelo/hechos/colaboradores_fijos.csv",
            colClasses = "character", encoding = "UTF-8")
        paste(cf$canal_id, .ent_sin(cf$nombre))[cf$fuente !=
            "no"] } else character(0)
    quitar <- function(z, canal_id, todo = FALSE) {
        if (is.null(z)) return(list(z = NULL, menor = NULL))
        k <- if (todo) rep(TRUE, length(z$invitados)) else vapply(z$invitados,
            function(e) paste(canal_id, .ent_sin(e$nombre)) %in% fijos, NA)
        if (!any(k)) return(list(z = z, menor = NULL))
        m <- z
        m$invitados <- z$invitados[k]
        m$regla <- "regla:entrevistado-v3"
        if (all(k)) return(list(z = NULL, menor = m))
        z$invitados <- z$invitados[!k]
        z$regla <- "regla:entrevistado-v3"
        list(z = z, menor = m)
    }
    entrevista_de <- function(i) .hx_entrevista_de(ident[ident$id %in% p$id[i],
        , drop = FALSE], dqs[[i]]$entrevistas, en_ambito[i],
        canal = p$canal[i],
        frecuentes = frec$invitado[frec$canal_id == p$canal_id[i]],
        es_presentador = function(n) .ent_es_presentador(con, n, p$canal_id[i]),
        es_colab = function(n) .ent_es_presentador(con, n, p$canal_id[i],
            "modelo/hechos/colaboradores.csv"))
    # temas de la ficha (sin las personas nombradas, que van en su propia línea)
    resumen_de <- function(dq) {
        sin <- function(x) tolower(iconv(x, "UTF-8", "ASCII//TRANSLIT"))
        per <- lapply(dq$personas,
            function(p) strsplit(sin(p$nombre), "\\s+")[[1]])
        te <- vapply(dq$temas, `[[`, "", "termino")
        es_persona <- vapply(te,
            function(t) any(vapply(per,
                function(n) all(strsplit(sin(t), "\\s+")[[1]] %in% n), NA)), NA)
        utils::head(unique(te[!es_persona]), 8)
    }
    # día de emisión: el del título («21:00H | 02 NOV 2026»), si lo da; si no,
    # el de publicación
    emision <- .hx_dia_titulo(p$titulo, substr(p$publicado_en, 1, 10))
    # el nombre del programa no es una persona en común
    nom <- Map(function(n, canal) setdiff(n, .nombres_titulo(canal)[[1]]), nom,
        p$canal)
    por_horas <- grepl("^\\s*\\d{1,2}:\\d{2}\\s*H\\b", p$titulo, perl = TRUE,
        ignore.case = TRUE)
    # rendimiento: `origen_id LIKE ?` no usa índice (recorría las
    # 88.000 afirmaciones por ficha): se leen una vez y se reparten
    af_all <- DBI::dbGetQuery(con,
        "SELECT id AS afid, origen_id, t_inicio, quien_literal, tipo, literal,
                cifras, marcas, nucleo, estado, nota_contraste, documento_id,
                contrastado_por, verificado_por
            FROM afirmacion
            WHERE origen_tipo = 'transcripcion'
            ORDER BY t_inicio, rowid")
    af_all <- af_all[sub("#.*$", "", af_all$origen_id) %in%
        p$transcripcion_id, ]
    # propuestas del verificador local (verificador_lote(),
    # data/verificador/propuestas.jsonl): candidatas, sin verificar
    vf_prop <- .hx_propuestas_verificador()
    # frases partidas en partes atómicas
    px_all <- .hx_partes(con)
    cc_all <- .hx_contraste_cifra(con)
    # misma frase ya contrastada en otra emisión (el verificador local «hereda
    # el veredicto», metodo «memoria…»): se dibuja la tarjeta de la original
    lit_cc <- tryCatch(DBI::dbGetQuery(con,
        paste0("SELECT id, literal FROM afirmacion WHERE id IN (SELECT ",
            "DISTINCT afirmacion_id FROM contraste_cifra)")),
        error = function(e) NULL)
    norm_l <- function(x) gsub("[^[:alnum:]]+", " ", tolower(x))
    cc_lit <- if (!is.null(lit_cc) && nrow(lit_cc)) stats::setNames(lit_cc$id,
        # contraste de cada cifra en datos estructurados (tabla contraste_cifra,
        # 066)
        norm_l(lit_cc$literal)) else character(0)
    # magnitud del modelo local, sin verificar (propuesta «b»)
    mq_all <- .hx_magnitudes_qwen()
    # contrastes en cifras relativas (R/contraste_relativo.R,
    # regla:relativo-v1).
    # Se enganchan por transcripcion y segundo
    # (origen «tra_X@segundos»), no por afirmacion: la frase sin cifra no crea
    # fila en `afirmacion`. Ultima linea por id.
    rel_all <- tryCatch(relativo_exportar(), error = function(e) list())
    #  la transcripción de cada fila se calcula una vez, no en cada
    # ficha (recorría todas las filas por ficha); mismo resultado
    rel_o <- vapply(rel_all,
        function(z) sub("@.*$", "", sub("\\s.*$", "", z$origen %||% "")), "")
    rel_de <- function(tids) {
        r <- rel_all[rel_o %in% tids]
        if (!length(r)) return(NULL)
        lapply(r, function(z) {
            z$t_inicio <- suppressWarnings(
                as.numeric(sub("^.*@(\\d+(?:\\.\\d+)?).*$", "\\1", z$origen,
                    perl = TRUE)))
            G <- tryCatch(.rel_csv("modelo/contraste/gobiernos.csv"),
                error = function(e) NULL)
            z$gobiernos_aludidos <- as.list(
                if (!is.null(G)) G$gobierno[G$presidente %in%
                    z$gobierno_aludido] else character(0))
            z })
    }
    af_por <- split(af_all,
        factor(sub("#.*$", "", af_all$origen_id),
            levels = unique(p$transcripcion_id)))
    ci_all <- DBI::dbGetQuery(con,
        paste0("SELECT origen_id, organismo, quien_literal, t_inicio, ",
            "literal FROM acervo_cita ORDER BY t_inicio, rowid"))
    ci_all <- ci_all[sub("#.*$", "", ci_all$origen_id) %in%
        p$transcripcion_id, ]
    ci_por <- split(ci_all,
        factor(sub("#.*$", "", ci_all$origen_id),
            levels = unique(p$transcripcion_id)))
    # rendimiento: piezas del mismo canal y día de emisión (antes se comparaba
    # cada ficha con las 4.401)
    grupo_ed <- split(seq_len(nrow(p)), paste(p$canal_id, emision))
    indice <- list()
    marca("entrevistas_y_datos")
    # Caché por ficha (incremental; usuario vía el principal): una
    # ficha se rehace solo si cambió algo de lo que la alimenta. La clave de
    # cada una (`fz`) resume sus entradas (pieza, transcripción, afirmaciones,
    # citas, contrastes, voces, correcciones, partes, «de qué trata»,
    # entrevistado, documentos que cita…) y la de todas, lo común a ellas
    # (`kg`: código, reglas, organismos, cadenas, oyentes). Si coincide y los
    # JSON existen, no se
    # calcula ni se escribe. Se desactiva con HECHOS_COMPLETO=1 y se ignora (se
    # rehace todo y se guarda) con HECHOS_SIN_FICHAS=1.
    fcache <- NULL
    if (is.null(solo) && is.null(trozo) && .hx_cache_activa()) {
        # (código y reglas: solo los que alcanza hechos_exportar sin los
        # mítines, que van aparte; ver .hx_deps() en hechos_firma.R)
        kg <- digest::digest(list(
            nivel, org, oy,
            DBI::dbGetQuery(con,
                "SELECT id, COALESCE(ente_id, id) AS cadena FROM canal")))
        # (un archivo de caché por carpeta de salida: si no, una pasada a otra
        # carpeta daría por buenos ficheros de antes)
        fcache <- list(ver = .hx_cache_version(kg, "hechos_exportar",
            c("mitines_exportar", "hechos_atribuidas_exportar")),
            nombre = paste0("fichas_", substr(digest::digest(
                normalizePath(dir)), 1, 8)), ant = list())
        if (Sys.getenv("HECHOS_SIN_FICHAS") != "1") fcache$ant <-
            .hx_cache_leer(fcache$nombre, fcache$ver)
    }
    # Una ficha por llamada, repartidas entre procesos hijos con .hx_paralelo
    # (HECHOS_NUCLEOS=1: en serie).
    # Cada una lee con su conexión de solo lectura (`bd`), escribe su propio
    # fichero y devuelve su entrada del índice y sus contadores.
    ficha_i <- function(i, bd) {
        est_i <- new.env()
        est_i$escritos <- 0L
        est_i$iguales <- 0L
        est_i$borrados <- 0L
        if (!is.null(trozo) && (i - 1) %% trozo[2] != trozo[1] - 1) return(NULL)
        x <- p[i, ]
        # programa por horas: las otras horas de esa emisión; entrevista: las
        # piezas de ese día que nombran a la misma persona
        cand <- grupo_ed[[paste(x$canal_id, emision[i])]]
        cand <- cand[cand != i]
        partes <- p[cand[p$id[cand] != x$id &
            (if (por_horas[i]) por_horas[cand] else vapply(nom[cand],
                function(n) length(intersect(n, nom[[i]])) > 0, NA))], ]
        partes <- partes[order(partes$titulo), ]
        # turnos de voz (frases seguidas de la misma voz) y cuñas publicitarias:
        # un turno con
        # alguna marca de modelo/hechos/publicidad.txt es publicidad entera
        # lo que transcripcion_publicidad() marcó (regla:publicidad-v2,
        # R/publicidad.R) sale plegado como
        # un solo tramo de publicidad, aunque cambie la voz, en vez de
        # desaparecer
        sg <- DBI::dbGetQuery(bd,
            "SELECT n, t_inicio, t_fin, texto, hablante_local, excluido
                FROM transcripcion_segmento
                WHERE transcripcion_id = ?
                ORDER BY n", params = list(x$transcripcion_id))
        tu <- list()
        pub <- data.frame(desde = numeric(0), hasta = numeric(0))
        # nombre de cada voz (regla:voz-v1, procesos/30_analizar/voces.R, tabla
        # voz_persona): solo lo publicado (aplicada = 1) y de confianza alta
        vp <- tryCatch(DBI::dbGetQuery(bd,
            "SELECT hablante_local, desde, hasta, ente_id, nombre, regla,
                    confianza, evidencia
                FROM voz_persona
                WHERE transcripcion_id = ? AND aplicada = 1 AND confianza =
                    'alta'", params = list(x$transcripcion_id)),
            error = function(e) NULL)
        clave_f <- NULL
        if (!is.null(fcache)) {
            tid0 <- x$transcripcion_id
            af0 <- af_por[[tid0]]
            ids0 <- if (is.null(af0)) character(0) else as.character(af0$afid)
            # las frases con veredicto «de memoria» miran el contraste de otra
            mem0 <- any(grepl("^memoria", vapply(ids0,
                function(a) vf_prop[[a]]$metodo %||% "", "")))
            cm0 <- if (!is.null(cms) && !is.na(x$yt)) cms[cms$video == x$yt,
                ] else NULL
            ac0 <- if (!is.null(cm0) && nrow(cm0)) DBI::dbGetQuery(bd,
                sprintf("SELECT origen_id, tipo, literal, cifras, estado,
                        nota_contraste, documento_id, contrastado_por,
                        verificado_por
                    FROM afirmacion
                    WHERE origen_tipo = 'comentario_yt' AND (%s)",
                    paste(sprintf("origen_id = '%s' OR origen_id LIKE '%s#%%'",
                        cm0$id, cm0$id), collapse = " OR ")))
            # sin «generado» de los relativos: se renueva en cada pasada
            rel0 <- lapply(rel_de(tid0), function(z) { z$generado <- NULL
                z })
            gr0 <- unique(stats::na.omit(unname(px_all$grupo[ids0])))
            cc0 <- cc_all[if (mem0) unique(c(ids0, unname(cc_lit))) else ids0]
            # documentos que publica la ficha (por id o por sha256), con su
            # «comprobado_en», y cuántos tiene cada organismo citado
            did0 <- unique(stats::na.omit(as.character(c(af0$documento_id,
                ac0$documento_id, unlist(lapply(unlist(cc0, recursive = FALSE),
                    function(r) r$documento_id))))))
            ci0 <- ci_por[[tid0]]
            clave_f <- digest::digest(list(x, partes,
                lapply(match(partes$id, p$id),
                    function(j) resumen_de(dqs[[j]])),
                por_horas[i], dqs[[i]], ident[ident$id %in% x$id, ],
                en_ambito[i], frec$invitado[frec$canal_id == x$canal_id],
                protagonista_de(i), ver_de[[x$id]], sg, vp, af0,
                ci0, rel0, cc0, if (mem0) cc_lit,
                doc[doc$id %in% did0 | doc$sha256 %in% did0, ],
                table(doc$organismo[doc$organismo %in% ci0$organismo]),
                vf_prop[ids0], mq_all[ids0], px_all$grupo[ids0],
                px_all$orden[ids0], px_all$frase[gr0],
                .hx_corr_de(corr_tab, c(x$id, ids0)), cm0, ac0))
            a0 <- fcache$ant[[x$id]]
            if (identical(a0$fz, clave_f) &&
                file.exists(file.path(dir, paste0(x$id, ".json"))) &&
                (!a0$tiene_t || file.exists(file.path(dir, "t",
                    paste0(x$id, ".json"))))) return(list(
                entrada = a0$entrada, fz = clave_f, tiene_t = a0$tiene_t,
                est = c(escritos = 0L, iguales = 1L + as.integer(a0$tiene_t),
                    borrados = 0L)))
        }
        nom_voz <- function(hl, t) {
            if (is.null(vp) || !nrow(vp) || is.na(hl)) return(NULL)
            k <- which(vp$hablante_local == hl &
                (is.na(vp$desde) | (!is.na(t) & t >= vp$desde & t <= vp$hasta)))
            if (!length(k)) return(NULL)
            k <- k[1]
            list(nombre = vp$nombre[k],
                ente_id = if (is.na(vp$ente_id[k])) NULL else vp$ente_id[k],
                regla = vp$regla[k],
                confianza = vp$confianza[k], evidencia = vp$evidencia[k])
        }
        sg$texto <- .hx_correcciones(sg$texto, x$idioma)
        # tapado de oyentes (regla:oyentes-v1): `texto` (sin tapar) solo sirve
        # para detectar cuñas, desconexiones y deportes; lo publicado sale de
        # `texto_t`.
        # En tramos solo se tapa lo que sale (los segmentos del contexto), más
        # abajo.
        excl_oy <- .hx_oyentes_excluir(x$canal_id)
        ctx_oy <- if (x$idioma == "es") .hx_oyente_contexto(sg$texto,
            oy) else rep(FALSE, nrow(sg))
        sg$texto_t <- if (x$modo == "integra") .hx_tapar(sg$texto, ctx_oy, oy,
            excl_oy) else sg$texto
        turno <- integer(0)
        # la lista de publicidad.txt es castellana: en otra lengua no se aplica
        re_pub_x <- if (x$idioma == "es") re_pub else character(0)
        if (nrow(sg)) {
            h <- ifelse(is.na(sg$hablante_local), "?", sg$hablante_local)
            h[!is.na(sg$excluido)] <- "_excluido"
            voz <- match(h, unique(h[!h %in% c("?", "_excluido")]))
            turno <- cumsum(c(TRUE, h[-1] != h[-length(h)]))
            #  marcas de publicidad: una compilación por regla y
            # ficha (sobre todos los turnos), no una por regla y turno; mismo
            # resultado
            tu_k <- split(seq_len(nrow(sg)), turno)
            tu_marca <- Reduce(`|`,
                lapply(re_pub_x, grepl,
                    x = vapply(tu_k,
                        function(k) trimws(paste(trimws(sg$texto[k]),
                            collapse = " ")), ""),
                    ignore.case = TRUE, perl = TRUE), rep(FALSE, length(tu_k)))
            tu <- Map(function(k, j) {
                txt <- trimws(paste(trimws(sg$texto[k]), collapse = " "))
                t0 <- sg$t_inicio[k[1]]
                t1 <- max(sg$t_fin[k], na.rm = TRUE)
                list(v = voz[k[1]], t = round(t0, 1), fin = round(t1, 1),
                    texto = trimws(paste(trimws(sg$texto_t[k]),
                        collapse = " ")), raw = txt,
                    voz_nombre = nom_voz(sg$hablante_local[k[1]], t0),
                    publicidad = h[k[1]] == "_excluido" ||
                    ((t1 - t0) <= 90 && tu_marca[j]))
            }, tu_k, seq_along(tu_k))
            es_pub <- vapply(tu, `[[`, NA, "publicidad")
            # bloque de cuñas: un turno corto (≤40 s) entre dos cuñas también lo
            # es
            dur <- vapply(tu, function(u) u$fin - u$t, 0)
            n_tu <- length(tu)
            if (n_tu >= 3) for (k in 2:(n_tu - 1)) if (!es_pub[k] && dur[k] <=
                    40 && es_pub[k - 1] && es_pub[k + 1]) {
                es_pub[k] <- TRUE
                tu[[k]]$publicidad <- TRUE }
            # desconexión local: las conexiones con la
            # emisora
            # local o la delegación no son parte del programa. Turnos en otra
            # lengua
            # (catalán) en un programa en castellano, la sintonía local («Onda
            # Cero
            # Barcelona») y lo que quede entre ellos (≤3 min): se pliegan y no
            # cuentan.
            desc <- if (.hx_canal_castellano(x$canal_id)) vapply(tu,
                function(u) .hx_otra_lengua(u$raw) ||
                ((u$fin - u$t) <= 15 &&
                    grepl(.HX_SINTONIA_LOCAL, u$raw, perl = TRUE)),
                NA) else rep(FALSE, n_tu)
            if (any(desc)) {
                w <- which(desc)
                for (j in seq_len(length(w) - 1)) if (w[j + 1] - w[j] > 1 &&
                        tu[[w[j + 1]]]$t - tu[[w[j]]]$fin <=
                        180) desc[w[j]:w[j + 1]] <- TRUE
                for (k in which(desc & !es_pub)) tu[[k]]$desconexion <- TRUE
            }
            es_pub <- es_pub | desc
            # bloques de deportes: se pliegan y no cuentan
            dep <- .hx_deporte(vapply(tu, `[[`, "", "raw"), x$idioma) & !es_pub
            for (k in which(dep)) tu[[k]]$deportes <- TRUE
            es_pub <- es_pub | dep
            pub <- data.frame(desde = vapply(tu[es_pub], `[[`, 0, "t"),
                hasta = vapply(tu[es_pub], `[[`, 0, "fin"))
            # cuña dentro de un turno largo (la separación de voces junta a
            # veces el anuncio con
            # quien habla antes o después): la frase con marca y 20 s a cada
            # lado
            fr <- which(Reduce(`|`,
                lapply(re_pub_x, grepl, x = sg$texto, ignore.case = TRUE,
                    # vectorizado: una compilación por regla y
                    # ficha, mismo resultado
                    perl = TRUE), rep(FALSE, length(sg$texto))))
            if (length(fr)) pub <- rbind(pub,
                data.frame(desde = pmax(0, sg$t_inicio[fr] - 20),
                    hasta = sg$t_fin[fr] + 20))
        }
        en_pub <- function(t) vapply(t,
            function(z) any(!is.na(z) & z >= pub$desde - 0.5 & z <= pub$hasta +
                0.5), NA)
        af <- af_por[[x$transcripcion_id]]
        if (is.null(af)) af <- af_all[0, ]
        af$origen_id <- as.character(af$origen_id)
        af <- af[!en_pub(af$t_inicio), ]
        # regla:limpieza-v1 (R/acervo.R): apartadas, no se publican
        af <- af[!af$estado %in% "descartada", ]
        af$literal <- .hx_correcciones(af$literal, x$idioma)
        # sin rutas internas en lo publicado: el triaje
        # antiguo guardó «… de modelo/afirmaciones/indicadores.csv …»
        af$nota_contraste <- sub(
            paste0("^Triaje: No casa con ningún indicador oficial de ",
                "modelo/afirmaciones/indicadores\\.csv; se revisa al añadir ",
                "fuentes\\."),
            paste0("Triaje: sin serie oficial reconocible; ninguna de las ",
                "series del proyecto mide esto, se revisa al añadir fuentes."),
            af$nota_contraste, perl = TRUE)
        af$nota_contraste <- gsub(
            "\\s*(?:de |con |en )?modelo/[[:alnum:]_/.-]+", "",
            af$nota_contraste, perl = TRUE)
        # fuera lo que el triaje marcó como cuña, deporte, cifras sin unidad o
        # suceso sin alcance
        af <- af[!(af$contrastado_por %in% "regla:triaje-v1" &
            grepl(.HX_TRIAJE_FUERA, af$nota_contraste %||% "")), ]
        # (una afirmación con filas propias en contraste_cifra, p.
        # ej. regla:periodo-v1, nunca se funde con su vecina)
        # datos seguidos de la misma voz (≤ 25 s) forman una sola afirmación
        # :
        # «Este fin de semana cerca de 1.300. Por tanto, 5.000 en lo que
        # llevamos de mes»
        # partes de una misma frase (R/afirmaciones_partir.R): juntas y en
        # orden; la frase completa va en la primera; no se fusionan entre sí
        af$grupo <- if (is.null(px_all)) rep(NA_character_,
            nrow(af)) else unname(px_all$grupo[af$afid])
        # rep: una pieza sin afirmaciones (0 filas) no debe fallar
        af$frase <- rep(NA_character_, nrow(af))
        if (any(!is.na(af$grupo))) {
            key <- ifelse(is.na(af$grupo), af$afid, af$grupo)
            kp <- stats::ave(seq_len(nrow(af)), key, FUN = min)
            af <- af[order(af$t_inicio, kp, unname(px_all$orden[af$afid]),
                na.last = FALSE), ]
            rownames(af) <- NULL
            g <- af$grupo
            af$parte <- stats::ave(seq_along(g), ifelse(is.na(g), "-", g),
                FUN = seq_along)
            af$parte[is.na(g)] <- NA_integer_
            for (gg in unique(g[!is.na(g)])) { k <- which(g == gg)
                if (length(k) <
                        2) af$grupo[
                            k] <- NA_character_ else af$frase[
                                k[1]] <- unname(px_all$frase[gg]) }
            af$parte[is.na(af$grupo)] <- NA_integer_
            kf <- which(!is.na(af$frase))
            af$frase[kf] <- .hx_correcciones(af$frase[kf], x$idioma)
        }
        # ids de todas las afirmaciones fundidas en cada fila (para
        # contraste_cifra)
        af$afids <- as.list(af$afid)
        if (nrow(af) > 1) {
            k <- 2
            while (k <= nrow(af)) {
                j <- k - 1
                # regla:autorrespuesta-v1 (propuesta
                # 20261122-234010-375081 «el número es una autorrespuesta a la
                # pregunta previa»):
                # un fragmento de ≤ 4 palabras con cifra que el triaje dio por
                # vago, dicho por la misma voz a ≤ 10 s de una frase que acaba
                # en «?»,
                # es la respuesta a esa pregunta: se une a ella («¿Cuánto ha
                # entregado? 540.») y la frase conserva su estado
                if (af$tipo[k] == "dato" && af$estado[k] == "no_comprobable" &&
                        af$contrastado_por[k] %in% "regla:triaje-v1" &&
                        grepl("Demasiado vaga", af$nota_contraste[k] %||% "") &&
                        lengths(strsplit(trimws(af$literal[k]), "\\s+")) <= 4 &&
                        grepl("\\d", af$literal[k]) &&
                        af$tipo[j] %in% c("dato", "hecho") &&
                        is.na(af$grupo[k]) && is.na(af$grupo[j]) &&
                        grepl("\\?\\W*$", af$literal[j]) &&
                        identical(af$quien_literal[k], af$quien_literal[j]) &&
                        !is.na(af$t_inicio[k]) && !is.na(af$t_inicio[j]) &&
                        af$t_inicio[k] - af$t_inicio[j] <= 10) {
                    af$literal[j] <- paste(af$literal[j], af$literal[k])
                    af$afids[[j]] <- c(af$afids[[j]], af$afids[[k]])
                    af$cifras[
                        j] <- paste(
                            unique(
                                unlist(strsplit(stats::na.omit(c(af$cifras[j],
                                    af$cifras[k])), ";\\s*"))), collapse = "; ")
                    af <- af[-k, ]
                    next
                }
                if (af$tipo[k] == "dato" && af$tipo[j] == "dato" &&
                        is.na(af$grupo[k]) && is.na(af$grupo[j]) &&
                        !any(c(af$afids[[k]], af$afids[[j]]) %in%
                            names(cc_all)) &&
                        identical(af$quien_literal[k], af$quien_literal[j]) &&
                        !is.na(af$t_inicio[k]) && !is.na(af$t_inicio[j]) &&
                        af$t_inicio[k] - af$t_inicio[j] <= 25) {
                    af$literal[j] <- paste(af$literal[j], af$literal[k])
                    af$afids[[j]] <- c(af$afids[[j]], af$afids[[k]])
                    af$cifras[
                        j] <- paste(
                            unique(
                                unlist(strsplit(stats::na.omit(c(af$cifras[j],
                                    # sin repetir
                                    af$cifras[k])), ";\\s*"))), collapse = "; ")
                    if (is.null(vf_prop[[af$afid[j]]]) &&
                            !is.null(vf_prop[[af$afid[k]]])) af$afid[
                                j] <- af$afid[k]
                    if ((af$estado[j] == "pendiente" ||
                        (af$estado[j] == "no_comprobable" &&
                            af$contrastado_por[j] %in%
                            c("regla:triaje-v1", "regla:contexto-qwen-v1") &&
                            is.na(af$verificado_por[j]))) &&
                            (af$estado[k] != "pendiente" || af$estado[j] ==
                                "no_comprobable") &&
                            !(af$estado[k] == "no_comprobable" &&
                                # «276.000.» (vago) + su frase
                                # contrastada
                                af$estado[j] == "no_comprobable"))
                                    af[j,
                                        c("estado", "nota_contraste",
                                            "documento_id", "contrastado_por",
                                            "verificado_por")] <-
                                        af[k,
                                            c("estado", "nota_contraste",
                                                "documento_id",
                                                "contrastado_por",
                                                "verificado_por")]
                    af <- af[-k, ]
                } else k <- k + 1
            }
        }
        # estado de la frase a partir de sus cifras
        # (regla:estado-por-cifras-v1): la nota original se conserva
        af$estado_nota <- rep(NA_character_, nrow(af))
        af$porque_cifras <- rep(NA_character_, nrow(af))
        # regla:promesa-v1 (propuesta
        # 20261122-234010-375081: «es una propuesta», «no sería más una
        # propuesta?»): un «dato» que el asistente
        # dejó «no comprobable» porque era una promesa («es una promesa futura»,
        # «una propuesta (promesa, no hecho)») y que las reglas de propuesta
        # reconocen
        # («se lo vamos a rebajar», «mi compromiso es que por ley…») se publica
        # como propuesta, pendiente; la nota se conserva. No se escribe en la
        # base.
        ip <- which(af$tipo == "dato" & af$estado == "no_comprobable" &
            af$contrastado_por %in% "asistente:claude" &
            is.na(af$verificado_por) &
            grepl(
                paste0("promesa futura|es una promesa|propuesta \\(promesa|",
                    "promesa, no hecho"), af$nota_contraste %||% ""))
        if (length(ip)) {
            rp <- .tipo_clasificar(af$literal[ip], afirmacion_reglas())
            ip <- ip[rp$tipo %in% "propuesta"]
            if (length(ip)) { af$tipo[ip] <- "propuesta"
                af$estado[ip] <- "pendiente" }
        }
        # regla:falta-serie-v1 (propuesta
        # 20261122-234010-375081: «es comprobable»): un «no comprobable» escrito
        # por el asistente
        # cuya nota dice que FALTA la serie, el documento o el acceso («Falta…»,
        # «solo a mano», «bloqueado al robot») es comprobable: lo que falta es
        # la fuente.
        # Se publica como «sin dato oficial» con la nota intacta y el estado
        # anterior en estado_nota. No toca las verificadas ni las que explican
        # que no se
        # contrastan (dato personal de un tercero). No se escribe en la base.
        for (k in which(af$tipo %in% c("dato", "hecho") & af$estado ==
            "no_comprobable" & af$contrastado_por %in% "asistente:claude" &
            is.na(af$verificado_por) &
            grepl(
                paste0("\\bFalta\\b|solo a mano|no se ha localizado|bloquead|",
                    "devuelve 40[34]|403 al robot"), af$nota_contraste %||%
                "") &
            !grepl("no se publica ni se contrasta|dato patrimonial",
                af$nota_contraste %||% ""))) {
            af$estado_nota[k] <- "no_comprobable"
            af$estado[k] <- "sin_dato_oficial"
            af$porque_cifras[
                k] <- paste0("Antes figuraba como «no comprobable»: sí se ",
                    "puede comprobar; lo que falta es la serie o el documento ",
                    "oficial (ver la nota). Regla pública falta-serie-v1.")
        }
        for (k in which(af$estado %in% c("coincide", "no_coincide"))) {
            fz <- unlist(lapply(af$afids[[k]], function(a) cc_all[[a]]),
                recursive = FALSE)
            r <- .hx_estado_por_cifras(fz, af$estado[k], af$verificado_por[k])
            if (is.null(r)) next
            af$estado_nota[k] <- af$estado[k]
            af$estado[k] <- r$estado
            af$porque_cifras[k] <- r$porque }
        ci <- ci_por[[x$transcripcion_id]]
        if (is.null(ci)) ci <- ci_all[0, ]
        ci <- ci[, c("organismo", "quien_literal", "t_inicio", "literal")]
        ci <- ci[!en_pub(ci$t_inicio), ]
        ci$literal <- .hx_correcciones(ci$literal, x$idioma)
        # tapado de oyentes también en las frases citadas (teléfonos siempre;
        # nombres según el tramo de llamada)
        # fila del segmento que contiene el minuto t (segmentos sin tiempo
        # fuera; ordenados por t_inicio)
        ord_t <- order(sg$t_inicio, na.last = NA)
        ti_o <- sg$t_inicio[ord_t]
        fila_en <- function(t) {
            k <- if (length(ord_t)) findInterval(t, ti_o) else rep(NA_integer_,
                length(t))
            ord_t[pmax(1L, k)][seq_along(t)] }
        ctx_en <- function(t) {
            r <- if (nrow(sg) &&
                    length(ord_t)) ctx_oy[fila_en(t)] else rep(FALSE, length(t))
            r[is.na(r)] <- FALSE
            r }
        if (nrow(af)) {
            af$literal <- .hx_tapar(af$literal, ctx_en(af$t_inicio), oy,
                excl_oy)
            if (!is.null(af$nucleo)) af$nucleo <- .hx_tapar(af$nucleo,
                ctx_en(af$t_inicio), oy, excl_oy)
            af$frase <- .hx_tapar(af$frase, ctx_en(af$t_inicio), oy, excl_oy)
            af$frase[!nzchar(af$frase)] <- NA_character_ }
        # magnitud del modelo local (asistente:qwen3:8b, sin verificar): solo
        # datos sin contraste de serie; texto tapado como la frase;
        # lugar y periodo solo si aparecen en la cita o en la frase (el modelo a
        # veces los infiere)
        mag_af <- vector("list", nrow(af))
        if (nrow(af) && length(mq_all)) {
            mk <- which(af$tipo == "dato" & af$estado %in%
                c("pendiente", "no_comprobable", "sin_dato_oficial") &
                af$afid %in% names(mq_all))
            if (length(mk)) {
                m <- mq_all[af$afid[mk]]
                cx <- ctx_en(af$t_inicio[mk])
                g <- function(campo) vapply(m, function(z) z[[campo]], "")
                tp <- function(v) .hx_tapar(v, cx, oy, excl_oy)
                que <- tp(g("que"))
                ref <- tp(g("referente"))
                cita <- tp(.hx_correcciones(g("cita"), x$idioma))
                porque <- tp(g("porque"))
                txt <- tolower(paste(cita, af$literal[mk]))
                for (
                        j in seq_along(mk)) mag_af[[mk[j]]] <- Filter(
                            Negate(is.null), list(
                                que = que[j],
                                referente = if (nzchar(ref[j])) ref[j],
                                valor = if (nzchar(m[[j]]$valor)) m[[j]]$valor,
                                lugar = if (.hx_aparece(m[[j]]$lugar,
                                    txt[j])) m[[j]]$lugar,
                                periodo = if (.hx_aparece(m[[j]]$periodo,
                                    txt[j])) m[[j]]$periodo,
                                cita = cita[j], porque = porque[j],
                                autor = "asistente:qwen3:8b",
                                verificado = FALSE))
            }
        }
        if (nrow(ci)) ci$literal <- .hx_tapar(ci$literal, ctx_en(ci$t_inicio),
            oy, excl_oy)
        # TRAMOS: cada afirmación o cita con ≈1 min de contexto a cada lado; los
        # solapes se fusionan (regla:publicacion-v1)
        tramos <- NULL
        if (x$modo == "tramos" && nrow(sg) && length(tu)) {
            t_a <- c(af$t_inicio, ci$t_inicio)
            t_a <- t_a[!is.na(t_a)]
            if (length(t_a)) {
                t_f <- vapply(t_a, function(t) { j <- fila_en(t)
                    max(sg$t_fin[j], t, na.rm = TRUE) }, 0)
                o_v <- order(t_a)
                d <- pmax(0, t_a[o_v] - .HX_TRAMO_CONTEXTO_S)
                h <- t_f[o_v] + .HX_TRAMO_CONTEXTO_S
                tr_d <- d[1]
                tr_h <- h[1]
                for (j in seq_along(d)[-1]) if (d[j] <=
                        tr_h[length(tr_h)]) tr_h[
                            length(tr_h)] <- max(tr_h[length(tr_h)],
                                h[j]) else { tr_d <- c(tr_d, d[j])
                                    tr_h <- c(tr_h, h[j]) }
                tr_de <- vapply(seq_len(nrow(sg)), function(r) {
                    k <- which(sg$t_fin[r] >= tr_d & sg$t_inicio[r] <= tr_h)
                    if (length(k)) k[1] else NA_integer_ }, 0L)
                kr <- which(!is.na(tr_de))
                sg$texto_t[kr] <- .hx_tapar(sg$texto[kr], ctx_oy[kr], oy,
                    excl_oy)
                key <- factor(paste(turno[kr], tr_de[kr]),
                    levels = unique(paste(turno[kr], tr_de[kr])))
                tu_t <- lapply(split(kr, key), function(rr) {
                    u <- tu[[as.character(turno[rr[1]])]]
                    u$t <- round(sg$t_inicio[rr[1]], 1)
                    u$fin <- round(max(sg$t_fin[rr], na.rm = TRUE), 1)
                    u$texto <- trimws(paste(trimws(sg$texto_t[rr]),
                        collapse = " "))
                    u$tr <- tr_de[rr[1]]
                    if (isTRUE(u$publicidad) || isTRUE(u$deportes) ||
                            # plegado: no sale el texto
                            isTRUE(u$desconexion)) u$texto <- ""
                    u })
                tu <- unname(tu_t)
                tramos <- lapply(seq_along(tr_d), function(j) {
                    uu <- Filter(function(u) identical(u$tr, j), tu)
                    list(desde = min(vapply(uu, `[[`, 0, "t")),
                        hasta = max(vapply(uu, `[[`, 0, "fin"))) })
            } else tu <- list()
        }
        # sin transcripción ni tramos: no se escribe t/
        if (x$modo == "solo_citas") tu <- list()
        tu <- lapply(tu, function(u) { u$raw <- NULL
            u })
        # comentarios del vídeo: cuántos hay, cuántos dan cifras y su contraste
        cm <- if (!is.null(cms) && !is.na(x$yt)) cms[cms$video ==
            x$yt, ] else NULL
        if (!is.null(cm) && !nrow(cm)) cm <- NULL
        ac <- if (!is.null(cm) && nrow(cm)) DBI::dbGetQuery(bd, sprintf(
            "SELECT origen_id, tipo, literal, cifras, estado, nota_contraste,
                    documento_id, contrastado_por, verificado_por
                FROM afirmacion
                WHERE origen_tipo = 'comentario_yt' AND (%s)",
            paste(sprintf("origen_id = '%s' OR origen_id LIKE '%s#%%'", cm$id,
                cm$id), collapse = " OR "))) else NULL
        dq <- dqs[[i]]
        evs <- entrevista_de(i)
        sb <- quitar(evs$sec, x$canal_id, todo = TRUE)
        eb <- if (en_ambito[i]) list(z = evs$ent,
            menor = NULL) else quitar(evs$ent, x$canal_id)
        ev <- eb$z
        sc <- sb$z
        sc_menor <- if (is.null(sb$menor) &&
                is.null(eb$menor)) NULL else list(seccion = sb$menor,
                    entrevista = eb$menor)
        pg <- protagonista_de(i)
        # la voz de cada afirmación: hablante del primer segmento (origen_id
        # «tra#n1-n2») y su nombre, si lo hay
        hl_seg <- DBI::dbGetQuery(bd,
            paste0("SELECT n, hablante_local FROM transcripcion_segmento ",
                "WHERE transcripcion_id = ?"),
            params = list(x$transcripcion_id))
        af_hl <- hl_seg$hablante_local[
            match(suppressWarnings(as.integer(sub("^[^#]*#(\\d+)-.*$", "\\1",
                af$origen_id))), hl_seg$n)]
        af_nv <- lapply(seq_len(nrow(af)),
            function(k) nom_voz(af_hl[k], af$t_inicio[k]))
        # lo que dice la voz del protagonista va a su nombre («dicho por»), sin
        # verificar
        dicho <- if (!is.null(pg$voz)) af$quien_literal %in%
            pg$voz else rep(FALSE, nrow(af))
        corr_af <- lapply(seq_len(nrow(af)),
            function(k) .hx_corr_de(corr_tab, af$afids[[k]]))
        af_ind <- if (nrow(af)) .triaje_clasificar(af$literal, af$cifras,
            nc_tab, ind_tab, re_pub)$indicador else character(0)
        ficha <- list(por_horas = por_horas[i], resumen = resumen_de(dq),
            entrevista = ev, seccion = sc, seccion_menor = sc_menor,
            protagonista = pg, correcciones = .hx_corr_de(corr_tab, x$id),
            id = x$id, url = x$url, titulo = x$titulo, canal = x$canal,
            plataforma = x$plataforma, de_que = dq,
            publicado = x$publicado_en, duracion_s = x$duracion_s,
            publicidad = if (nrow(pub)) pub else NULL,
            archivo = list(sha256 = x$sha256, capturado = x$fecha_captura),
            transcripcion = list(modelo = x$modelo,
                voces = as.logical(x$diarizada), idioma = x$idioma,
                # «integra» (acto institucional) o «tramos» (afirmaciones con ≈1
                # min de contexto y enlace al original); regla:publicacion-v1
                publicacion = x$modo,
                tramos = if (x$modo == "tramos") length(tramos) else NULL,
                # regla de afirmaciones de esa lengua; null = sin reglas (no se
                # extraen)
                reglas_afirmaciones = if (x$idioma == "es") paste0("regla:",
                    .ACERVO_REGLAS) else if (!is.null(.reglas_idioma(x$idioma)))
                paste0("regla:", .ACERVO_REGLAS_IDIOMA[[x$idioma]]) else NULL,
                nota = paste0("Transcripción automática (Whisper), por ",
                    "frases; candidata hasta su verificación.")),
            versiones = ver_de[[x$id]],
            partes = lapply(seq_len(nrow(partes)),
                function(k) list(id = partes$id[k], url = partes$url[k],
                    titulo = partes$titulo[k],
                    publicado = partes$publicado_en[k],
                    resumen = resumen_de(dqs[[match(partes$id[k], p$id)]]))),
            relativos = rel_de(x$transcripcion_id),
            # con indicador calculado: la vista ya puede plegar los sin serie
            indicadores = TRUE,
            afirmaciones = lapply(seq_len(nrow(af)),
                function(k) c(as.list(af[k,
                    c("t_inicio", "quien_literal", "tipo", "literal", "cifras",
                        "marcas", "nucleo", "estado", "nota_contraste",
                        "contrastado_por", "verificado_por")]),
                    if (
                            is.null(corr_af[[k]])) NULL else list(
                                correcciones = corr_af[[k]]),
                    if (
                            is.na(af$porque_cifras[k])) NULL else list(
                                estado_nota = af$estado_nota[k],
                                porque_cifras = af$porque_cifras[k]),
                    if (is.na(af$grupo[k])) NULL else list(grupo = af$grupo[k],
                        parte = af$parte[k],
                        frase = if (is.na(af$frase[k])) NULL else af$frase[k]),
                    if (is.na(af_ind[k])) NULL else list(
                        indicador = af_ind[k]),
                    list(documento = doc_de(af$documento_id[k]),
                        dicho_por = if (dicho[k]) list(nombre = pg$nombre,
                            ente_id = pg$ente_id,
                            regla = .PROTA_REGLA) else NULL,
                        voz_nombre = af_nv[[k]], magnitud = mag_af[[k]],
                        cifras_c = {
                            cc <- .hx_cifras_de(cc_all, af$afids[[k]], doc,
                                doc_de)
                            if (is.null(cc) && length(cc_lit) &&
                                    grepl("^memoria",
                                        vf_prop[[af$afid[k]]]$metodo %||% "")) {
                                o <- unname(
                                    cc_lit[norm_l(sub("^[0-9.,]+\\.\\s+",
                                        # sin «276.000.» delante
                                        "", af$literal[k]))])
                                if (
                                        is.na(o)) o <- unname(
                                            cc_lit[norm_l(af$literal[k])])
                                if (!is.na(o)) cc <- .hx_cifras_de(cc_all, o,
                                    doc,
                                    doc_de) }
                            cc },
                        # solo si la regla fija no ha resuelto ya la frase
                        verificacion = if (af$estado[k] %in%
                                c("pendiente", "no_comprobable",
                                    "sin_dato_oficial")) vf_prop[[af$afid[
                                        k]]] else NULL))),
            citas = lapply(seq_len(nrow(ci)), function(k) {
                o <- org[org$organismo == ci$organismo[k], ]
                list(organismo = ci$organismo[k],
                    tipo_fuente = o$tipo_fuente[1], web = o$url[1],
                    quien = ci$quien_literal[k],
                    t_inicio = ci$t_inicio[k], literal = ci$literal[k],
                    # solo los documentos que usó el contraste de esta ficha;
                    # del resto, cuántos hay en el acervo
                    documentos = lapply(which(doc$organismo == ci$organismo[k] &
                        doc$id %in% c(af$documento_id, ac$documento_id)),
                        function(j) doc_de(doc$id[j])),
                    n_documentos = sum(doc$organismo == ci$organismo[k]))
            }),
            comentarios = if (is.null(cm)) NULL else list(
                total = nrow(cm),
                con_dato = length(unique(sub("#f\\d+$", "",
                    ac$origen_id[ac$tipo == "dato"]))),
                consultados = substr(max(cm$fecha %||% ""), 1, 10),
                datos = lapply(seq_len(NROW(ac)), function(k) {
                    cid <- sub("#f\\d+$", "", ac$origen_id[k])
                    c(as.list(ac[k,
                        c("tipo", "literal", "cifras", "estado",
                            "nota_contraste", "contrastado_por",
                            "verificado_por")]),
                        list(
                            enlace = sprintf(
                                "https://www.youtube.com/watch?v=%s&lc=%s",
                                x$yt, cid),
                            documento = doc_de(ac$documento_id[k])))
                })))
        .hx_escribir(ficha, file.path(dir, paste0(x$id, ".json")), est_i,
            ignorar_generado = TRUE, auto_unbox = TRUE, null = "null",
            na = "null", digits = NA)
        # transcripción completa (acto institucional) o solo los tramos
        # analizados, por turnos de voz, en su propio archivo: la página la
        # carga aparte.
        # Una pieza que pasa a tramos pierde su íntegra de web/datos (queda en
        # fuentes y en la base).
        if (!length(tu) &&
                file.exists(file.path(dir, "t", paste0(x$id, ".json")))) {
            unlink(file.path(dir, "t", paste0(x$id, ".json")))
            est_i$borrados <- est_i$borrados + 1L }
        if (length(tu)) {
            dir.create(file.path(dir, "t"), showWarnings = FALSE)
            .hx_escribir(c(list(modo = x$modo),
                if (x$modo == "tramos") list(tramos = tramos),
                list(voces = length(unique(stats::na.omit(vapply(tu,
                    function(u) u$v %||% NA_integer_, 0L)))),
                    publicidad_s = round(sum(pub$hasta - pub$desde)),
                    turnos = unname(tu))),
                file.path(dir, "t", paste0(x$id, ".json")), est_i,
                auto_unbox = TRUE, null = "null", na = "null", digits = NA)
        }
        entrada <- list(id = x$id, url = x$url, yt = x$yt, titulo = x$titulo,
            canal = x$canal, tipo = x$tipo_pieza,
            publicado = x$publicado_en, afirmaciones = nrow(af),
            versiones = ver_de[[x$id]],
            idioma = if (x$idioma == "es") NULL else x$idioma,
            personas = vapply(utils::head(dq$personas, 3), `[[`, "", "nombre"),
            resumen = resumen_de(dq),
            # entrevistas localizadas dentro (título del corte con su minuto):
            # para el buscador de HOY
            entrevistas = lapply(dq$entrevistas,
                function(e) list(titulo = e$titulo, t = e$t)),
            # a quién se entrevista y de dónde sale (regla:entrevistado-v1):
            # portada y buscador de HOY
            entrevista = if (is.null(ev)) NULL else ev[intersect(c("origen",
                "en_programa", "invitados"), names(ev))],
            seccion = if (is.null(sc)) NULL else sc[intersect(c("origen",
                "en_programa", "invitados", "tipo"), names(sc))],
            # regla:entrevistado-v2: lo que no va en la cabecera (colaboradores
            # e invitados sin ficha); no se muestra, pero cuenta como candidato
            # a colaborador
            seccion_menor = if (is.null(sc_menor)) NULL else lapply(sc_menor,
                function(z) if (is.null(z)) NULL else z[intersect(c("origen",
                    "en_programa", "invitados"), names(z))]),
            protagonista = if (is.null(pg)) NULL else pg[intersect(c("nombre",
                "cargo", "forma", "coloquio"), names(pg))],
            contrastadas = sum(af$estado %in%
                # antes contaba también no_comprobable (solo
                # triaje), que no es contraste
                c("coincide", "no_coincide", "otra_magnitud")))
        list(entrada = entrada, fz = clave_f, tiene_t = length(tu) > 0,
            est = c(escritos = est_i$escritos, iguales = est_i$iguales,
                borrados = est_i$borrados))
    }
    res <- Filter(Negate(is.null),
        .hx_paralelo(seq_len(nrow(p)), ficha_i, con = con))
    indice <- lapply(res, `[[`, "entrada")
    for (n in c("escritos", "iguales", "borrados")) est[[n]] <- est[[n]] +
        sum(vapply(res, function(z) z$est[[n]], 0L))
    if (!is.null(fcache)) {
        nf <- stats::setNames(lapply(res, function(z) z[c("fz", "entrada",
            "tiene_t")]), vapply(res, function(z) z$entrada$id, ""))
        message("HECHOS: fichas rehechas ", sum(!vapply(names(nf),
            function(n) identical(fcache$ant[[n]]$fz, nf[[n]]$fz), NA)),
            " de ", length(nf), " (el resto, de la caché)")
        if (!identical(lapply(fcache$ant, `[[`, "fz"), lapply(nf, `[[`, "fz")))
            .hx_cache_guardar(fcache$nombre, fcache$ver, nf)
    }
    marca("fichas")
    # canales del catálogo: solo se pueden pedir fichas de recursos suyos
    #  un canal en pausa (estado «pendiente», p. ej. la SER por el
    # robots.txt de su servidor de audio) sigue
    # en el catálogo, marcado sin captura automática: pausar la captura no
    # esconde lo archivado
    can <- DBI::dbGetQuery(con,
        "SELECT id, nombre, plataforma, url, estado = 'activo' AS captura
            FROM canal
            WHERE estado <> 'baja' AND comprobado_via IS NOT NULL
            ORDER BY plataforma, nombre")
    can$captura <- as.logical(can$captura)
    #  los canales retirados u ocultos
    # (modelo/medios/tdm.csv) siguen en la lista, marcados retirado = "tdm"
    # (con medio y grupo: «Cadena SER (PRISA)») o "sin_mostrar", sin captura ni
    # enlace al contenido: la web los muestra aparte
    dec <- .medio_decision(can$id, nivel)
    td <- .tdm()[.tdm_fila(can$id), ]
    canales <- lapply(seq_len(nrow(can)), function(i) switch(dec[i],
        oculto = list(nombre = can$nombre[i], plataforma = can$plataforma[i],
            retirado = "sin_mostrar", medio = td$medio[i],
            comprobado = td$comprobado[i]),
        retirar = list(nombre = can$nombre[i], plataforma = can$plataforma[i],
            retirado = "tdm", medio = sub("\\s*\\(.*$", "", td$medio[i]),
            grupo = if (grepl("(", td$medio[i],
                fixed = TRUE)) sub("^.*\\((.*)\\)$", "\\1",
                    td$medio[i]) else NA_character_,
            comprobado = td$comprobado[i]),
        list(nombre = can$nombre[i], plataforma = can$plataforma[i],
            url = can$url[i], captura = can$captura[i])))
    # marcas del día de HOY (término que más irrumpe en titulares) e hitos, para
    # la
    # línea de tiempo de arriba: de cuándo es la pieza frente a lo que pasaba
    hoy_json <- file.path(dirname(dir), "hoy.json")
    hoy <- if (file.exists(hoy_json)) tryCatch(jsonlite::fromJSON(hoy_json,
        simplifyVector = FALSE), error = function(e) NULL)
    # fichas que ya no tienen afirmaciones (p. ej. una transcripción rehecha que
    # ahora da otras o ninguna): se quitan en vez de
    # dejar publicada la antigua (mitin de Feijóo en Valencia: la
    # ficha siguió con 13 frases sin puntuar)
    idx_f <- file.path(dir, "indice.json")
    prev_ids <- if (
            file.exists(idx_f)) tryCatch(vapply(jsonlite::fromJSON(idx_f,
                simplifyVector = FALSE)$fichas, `[[`, "", "id"),
                error = function(e) character(0)) else character(0)
    ids_nuevos <- vapply(indice, `[[`, "", "id")
    huerfanas <- if (is.null(solo)) setdiff(prev_ids,
        ids_nuevos) else intersect(setdiff(solo, ids_nuevos), prev_ids)
    est$borrados <- est$borrados + length(huerfanas)
    for (h in huerfanas) unlink(c(file.path(dir, paste0(h, ".json")),
        file.path(dir, "t", paste0(h, ".json"))))
    if (length(huerfanas)) message("HECHOS: ", length(huerfanas),
        " fichas sin afirmaciones retiradas")
    # transcripciones en web/datos que ya no corresponden a una ficha publicada
    # (p. ej. íntegras de piezas que pasaron a tramos sin afirmaciones)
    if (is.null(solo) && dir.exists(file.path(dir, "t"))) {
        tf <- list.files(file.path(dir, "t"), pattern = "\\.json$")
        sob <- tf[!sub("\\.json$", "", tf) %in% ids_nuevos]
        if (length(sob)) { est$borrados <- est$borrados + length(sob)
            unlink(file.path(dir, "t", sob))
            message("HECHOS: ", length(sob),
                " transcripciones sin ficha retiradas de t/") }
    }
    if (!is.null(solo) && file.exists(file.path(dir, "indice.json"))) {
        prev <- jsonlite::fromJSON(file.path(dir, "indice.json"),
            simplifyVector = FALSE)$fichas
        prev <- prev[!vapply(prev, `[[`, "", "id") %in% huerfanas]
        ids <- vapply(indice, `[[`, "", "id")
        pid <- vapply(prev, `[[`, "", "id")
        # las rehechas, en su sitio; las nuevas, al final
        prev[pid %in% ids] <- indice[match(pid[pid %in% ids], ids)]
        indice <- c(prev, indice[!ids %in% pid])
    }
    if (!is.null(solo) &&
            file.exists(idx_f)) plegadas <- utils::modifyList(
                tryCatch(jsonlite::fromJSON(idx_f,
                    simplifyVector = FALSE)$plegadas,
                    error = function(e) NULL) %||% list(), plegadas)
    .hx_escribir(list(generado = .ahora(), fichas = indice,
        plegadas = if (length(plegadas)) plegadas else NULL, canales = canales,
        marcas = hoy$marcas %||% list(), hitos = hoy$hitos %||% list()),
        file.path(dir, "indice.json"), est, ignorar_generado = TRUE,
        auto_unbox = TRUE, null = "null", na = "null", dataframe = "rows")
    marca("indice")
    message(sprintf("HECHOS: %d fichas · %d canales en el catálogo",
        length(indice), nrow(can)))
    # mítines de campaña (regla:mitin-v1, R/mitines.R): campana.json y
    # m/<pieza>.json, archivos aparte
    if (is.null(trozo)) tryCatch(mitines_exportar(con, dir, k = k_ent),
        error = function(e) message("Mítines: ", conditionMessage(e)))
    marca("mitines")
    # frases atribuidas por persona (R/hechos_atribuidas.R): dicho/*.json
    if (is.null(trozo) && is.null(solo)) tryCatch(
        hechos_atribuidas_exportar(con, dir, est),
        error = function(e) message("Atribuidas: ", conditionMessage(e)))
    marca("atribuidas")
    tryCatch(
        cat(
            sprintf(
                paste0("%s total=%.0fs %s | escritos=%d sin_cambios=%d ",
                    "borrados=%d | nucleos=%s%s\n"),
                format(.t_ini, "%Y-%m-%d %H:%M:%S"),
                as.numeric(difftime(Sys.time(), .t_ini, units = "secs")),
                paste0(names(fases), "=", fases, "s", collapse = " "),
                est$escritos, est$iguales, est$borrados,
                Sys.getenv("HECHOS_NUCLEOS", "8"),
                if (!is.null(solo)) " solo" else ""),
            file = "data/registros/medios/exportar_hechos.log", append = TRUE),
        error = function(e) NULL)
    invisible(length(indice))
}

#' Tipos de pieza que se analizan en HECHOS (regla pública)
#'
#' Lee `modelo/hechos/tipos_analizados.csv` (columna `analizar` = 1). Las
#' tertulias
#' quedan fuera: se transcriben solo para Activos.
#' @export
hechos_tipos_analizados <- function() {
    f <- "modelo/hechos/tipos_analizados.csv"
    if (!file.exists(f)) return(c("programa", "entrevista", "mitin",
        "rueda_prensa", "debate"))
    d <- utils::read.csv(f, stringsAsFactors = FALSE, encoding = "UTF-8")
    d$tipo_pieza[as.character(d$analizar) == "1"]
}

#' Detectar afirmaciones y fuentes citadas en las transcripciones nuevas
#'
#' Para las transcripciones con voces separadas de programas y entrevistas que
#' aún no se han analizado. En un programa completo la voz que más habla es la
#' del presentador: las voces quedan como «voz 1», «voz 2»… sin nombre hasta
#' que una regla o una persona las identifique. Todo por reglas fijas
#' (`modelo/afirmaciones/tipo.csv`, `modelo/acervo/organismos.csv`), sin LLM.
#' @export
hechos_procesar_nuevas <- function(con, tipos = hechos_tipos_analizados()) {
    t <- DBI::dbGetQuery(con,
        sprintf(
            # solo los tipos de tipos_analizados.csv;
            # las piezas sin tipo ya no se analizan (el 11-12 se analizaban
            # 228; se tipificaron con reglas por canal)
            "SELECT t.id
                FROM transcripcion t
                JOIN pieza p ON p.fuente_id = t.fuente_id
                WHERE t.diarizada = 1 AND p.tipo_pieza IN (%s) AND NOT EXISTS
                    (SELECT 1 FROM historial h WHERE h.tabla = 'transcripcion'
                    AND h.registro_id = t.id AND h.accion =
                    'hechos_analizada')",
            .lista_sql(tipos)))$id
    ra <- acervo_reglas()
    rf <- afirmacion_reglas()
    n_c <- n_a <- 0L
    for (tid in t) {
        h <- DBI::dbGetQuery(con,
            "SELECT hablante_local h, SUM(t_fin - t_inicio) s
                FROM transcripcion_segmento
                WHERE transcripcion_id = ? AND hablante_local IS NOT NULL
                GROUP BY 1
                ORDER BY MIN(t_inicio)",
            params = list(tid))$h
        if (!length(h)) {
            .historial(con, "transcripcion", tid, "hechos_analizada",
                list(version = .ACERVO_REGLAS, sin_segmentos = TRUE))
            next }  # clips de segundos sin texto
        voces <- stats::setNames(lapply(seq_along(h),
            function(k) list(literal = paste("voz", k))), h)
        tx <- acervo_textos_transcripcion(con, tid, voces)
        # citas a organismos: patrones castellanos, solo `es`; afirmaciones:
        # cada idioma con sus reglas
        if (identical(.idioma_de_origen(con, paste0(tid, "#"))[1],
            "es")) n_c <- n_c + acervo_detectar(con, tx, ra)
        n_a <- n_a + afirmaciones_detectar(con, tx, rf)
        .historial(con, "transcripcion", tid, "hechos_analizada",
            list(version = .ACERVO_REGLAS))
    }
    message(
        sprintf(
            paste0("HECHOS: %d transcripciones analizadas · %d citas · %d ",
                    "afirmaciones"), length(t), n_c, n_a))
    invisible(length(t))
}

# transcripcion_publicidad() vive en R/publicidad.R
# (regla:publicidad-v2).
