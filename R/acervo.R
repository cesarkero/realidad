# =============================================================================
# acervo.R  —  Acervo de fuentes citadas y afirmaciones (notas/plan_cifras.md)
#
# 1. Citas: cuando alguien cita un organismo, un informe o una estadística
#    como fuente de un dato («tengo los contratos firmados de Incasòl»), se
#    guarda quién, dónde y el literal (modelo/acervo/organismos.csv). El
#    documento o la serie se archiva una vez (acervo_registrar) y sirve para
#    contrastar esa y cualquier otra afirmación.
# 2. Afirmaciones: frases con un dato, una predicción o un mensaje político
#    (modelo/afirmaciones/tipo.csv, la regla de menor orden manda). Un mensaje
#    se guarda con sus marcas retóricas y, si trae cifras, con su núcleo de
#    hecho comprobable. Nada de modelos de lenguaje: solo reglas.
#
# Fuentes de texto: segmentos de una transcripción (con la voz asignada a una
# persona), intervenciones de los Diarios de Sesiones y comentarios de
# YouTube archivados.
#
# API pública:
#   acervo_reglas(), afirmacion_reglas()
#   acervo_textos_transcripcion()  →  textos de una transcripción por voz
#   acervo_detectar()              →  citas a organismos → acervo_cita
#   afirmaciones_detectar() → datos, predicciones y mensajes → afirmacion
#   acervo_registrar()             →  descarga y archiva un documento o serie
# =============================================================================

# Las reglas de tipo.csv son castellanas y solo se aplican a «es». Para otra
# lengua se busca modelo/afirmaciones/tipo_<idioma>.csv; sin ese archivo, la
# pieza se marca «transcrita en <lengua>; afirmaciones no extraídas por
# reglas» y no se inventa nada.
.ACERVO_REGLAS_IDIOMA <- c(ca = "acervo-ca-v1", eu = "acervo-eu-v1")
.reglas_idioma <- function(idioma) {
    f <- file.path("modelo/afirmaciones", paste0("tipo_", idioma, ".csv"))
    if (!file.exists(f)) return(NULL)
    r <- utils::read.csv(f, encoding = "UTF-8", stringsAsFactors = FALSE)
    if (is.null(r$excepto)) r$excepto <- ""
    r$excepto[is.na(r$excepto)] <- ""
    r[order(r$orden), c("orden", "tipo", "patron", "nota", "excepto")]
}
# Idioma de la transcripción de cada origen_id («<tid>#n-m»); lo que no es
# transcripción se toma como castellano.
.idioma_de_origen <- function(con, origen_id) {
    tid <- sub("#.*$", "", origen_id)
    u <- unique(tid[grepl("^tra", tid)])
    if (!length(u)) return(rep("es", length(origen_id)))
    d <- DBI::dbGetQuery(con,
        sprintf("SELECT id, idioma FROM transcripcion WHERE id IN (%s)",
            .lista_sql(u)))
    i <- d$idioma[match(tid, d$id)]
    i[is.na(i) | !nzchar(i)] <- "es"
    i
}

# Versión vigente de las reglas de afirmaciones (tipo.csv, tipo_propuesta.csv,
# uso_fuente.csv). La llevan las afirmaciones nuevas (version_reglas), el
# historial y las fichas de HECHOS; se reaplican con
# afirmaciones_excepciones(). Qué cambió en cada versión: notas/plan_hechos.md.
.ACERVO_REGLAS <- "acervo-v15"

#' Reglas de organismos citados
#' @export
acervo_reglas <- function(ruta = "modelo/acervo/organismos.csv")
    utils::read.csv(ruta, encoding = "UTF-8", stringsAsFactors = FALSE)


#' Reglas de «uso como fuente» de una cita a un organismo
#' @export
acervo_uso_fuente <- function(ruta = "modelo/acervo/uso_fuente.csv") {
    r <- utils::read.csv(ruta, encoding = "UTF-8", stringsAsFactors = FALSE)
    stats::setNames(r$patron, r$clave)
}

#' ¿Se usa el organismo como fuente de un dato? (regla:acervo-fuente-v1)
#'
#' Cuenta si, en alguna aparición del nombre que no vaya tras un cargo u
#' homónimo («ministro del Interior», «Producto Interior Bruto»), hay una marca
#' de fuente justo antes («según», «datos de», «el informe de», «como
#' publica») o un verbo de decir o publicar justo después («el INE publica»).
#' Nombrar al organismo como actor no cuenta. Vectorizada sobre `literal`;
#' `patron` es el del organismo.
#' @export
acervo_es_fuente <- function(literal, patron, uso = acervo_uso_fuente()) {
    mapply(function(txt, pat) {
        m <- gregexpr(pat, txt, perl = TRUE, ignore.case = TRUE)[[1]]
        if (m[1] < 0) return(FALSE)
        L <- attr(m, "match.length")
        for (i in seq_along(m)) {
            nom <- substr(txt, m[i], m[i] + L[i] - 1)
            if (grepl(uso[["cargo"]], substr(txt, max(1, m[i] - 40), m[i] - 1),
                perl = TRUE) &&
                    !grepl("^Ministerio", nom)) next
            if (grepl(uso[["antes"]], substr(txt, max(1, m[i] - 80), m[i] - 1),
                perl = TRUE) ||
                    grepl(uso[["despues"]],
                        substr(txt, m[i] + L[i], m[i] + L[i] + 60),
                        perl = TRUE)) return(TRUE)
        }
        FALSE
    }, literal, patron, USE.NAMES = FALSE)
}

#' Reglas de tipo de afirmación
#' @export
afirmacion_reglas <- function(ruta = "modelo/afirmaciones/tipo.csv",
        extra = "modelo/afirmaciones/tipo_propuesta.csv") {
    lee <- function(f) {
        r <- utils::read.csv(f, encoding = "UTF-8", stringsAsFactors = FALSE)
        if (is.null(r$excepto)) r$excepto <- ""
        r$excepto[is.na(r$excepto)] <- ""
        r[, c("orden", "tipo", "patron", "nota", "excepto")] }
    r <- lee(ruta)
    # las propuestas tienen su propio archivo de reglas; de él solo entran los
    # tipos que no estén ya en tipo.csv
    for (f in extra) if (!is.na(f) && file.exists(f))
        r <- rbind(r, lee(f)[!lee(f)$tipo %in% r$tipo, ])
    r[order(r$orden), ]
}

# Tipos que admite el CHECK de afirmacion.tipo en esta base: una regla de un
# tipo no admitido se salta (si no, INSERT OR IGNORE perdería la frase entera)
.afirmacion_tipos <- function(con) {
    sql <- DBI::dbGetQuery(con,
        paste0("SELECT sql FROM sqlite_master WHERE type = 'table' AND name = ",
            "'afirmacion'"))$sql
    if (!length(sql)) return(c("dato", "prediccion", "mensaje"))
    ch <- regmatches(sql,
        regexpr(paste0("tipo\\s+TEXT\\s+NOT\\s+NULL\\s+CHECK\\s*\\(tipo IN ",
                        "\\([^)]*\\)"), sql, perl = TRUE))
    # sin CHECK: todo vale
    if (!length(ch)) return(c("dato", "prediccion", "mensaje", "propuesta"))
    gsub("'", "", regmatches(ch, gregexpr("'[a-z_]+'", ch))[[1]])
}
.reglas_admitidas <- function(con, reglas) {
    ok <- reglas$tipo %in% .afirmacion_tipos(con)
    if (any(!ok))
        message("Reglas de tipo sin migración en la base (se saltan): ",
            paste(unique(reglas$tipo[!ok]), collapse = ", "))
    reglas[ok, ]
}

# Whisper inventa texto sobre el silencio o el ruido final («A55», «Abs
# цionais»): segmentos con probabilidad media muy baja o de menos de 0,2 s
.tra_inventado <- function(s) s$prob_media < 0.3 | (s$t_fin - s$t_inicio) < 0.2

#' Textos de una transcripción, con la persona de cada voz
#'
#' @param voces Lista con nombre: voz local → list(ente_id, literal), p. ej.
#'   `list(SPEAKER_00 = list(literal = "Ada Colau"))`. Las voces sin asignar
#'   quedan sin quién.
#' @export
acervo_textos_transcripcion <- function(con, transcripcion_id, voces = list()) {
    s <- DBI::dbGetQuery(con, "SELECT s.n, s.t_inicio, s.t_fin, s.prob_media,
            s.hablante_local, s.texto, t.fuente_id
        FROM transcripcion_segmento s
        JOIN transcripcion t ON t.id = s.transcripcion_id
        WHERE s.transcripcion_id = ? AND s.excluido IS NULL
        ORDER BY s.n", params = list(transcripcion_id))
    s <- s[!.tra_inventado(s), ]
    s$hablante_local[is.na(s$hablante_local)] <- ""
    # frases: segmentos seguidos de la misma voz, hasta el que acaba en . ? o !
    g <- integer(nrow(s))
    k <- 1L
    for (i in seq_len(nrow(s))) {
        if (i > 1 &&
                (s$hablante_local[i] != s$hablante_local[i - 1] ||
                    grepl("[.?!…]\\s*$", s$texto[i - 1]))) k <- k + 1L
        g[i] <- k
    }
    f <- do.call(rbind, lapply(split(s, g), function(x) data.frame(
        n = sprintf("%d-%d", min(x$n), max(x$n)), t_inicio = min(x$t_inicio),
        h = x$hablante_local[1],
        texto = trimws(paste(trimws(x$texto), collapse = " ")),
        fuente_id = x$fuente_id[1])))
    f <- f[order(f$t_inicio), ]
    v <- function(h, campo)
        vapply(h, function(x) (voces[[x]] %||% list())[[campo]] %||%
            NA_character_, "")
    data.frame(origen_tipo = "transcripcion",
        origen_id = paste0(transcripcion_id, "#", f$n), fuente_id = f$fuente_id,
        quien_ente_id = v(f$h, "ente_id"), quien_literal = v(f$h, "literal"),
        t_inicio = f$t_inicio, texto = f$texto, stringsAsFactors = FALSE)
}

# Textos largos (intervenciones de un Diario, comentarios): una fila por
# frase, para que el literal guardado sea la frase y no el texto entero
.en_frases <- function(textos, largo = 400) {
    if (!nrow(textos) || all(nchar(textos$texto) <= largo)) return(textos)
    do.call(rbind, lapply(seq_len(nrow(textos)), function(i) {
        x <- textos[i, ]
        if (nchar(x$texto) <= largo) return(x)
        f <- trimws(unlist(strsplit(x$texto, "(?<=[.?!])\\s+(?=[\\p{Lu}¿¡«\"])",
            perl = TRUE)))
        f <- f[nchar(f) > 0]
        y <- x[rep(1, length(f)), ]
        y$texto <- f
        y$origen_id <- paste0(x$origen_id, "#f", seq_along(f))
        y
    }))
}

#' Voz de la persona invitada en una entrevista
#'
#' Regla fija: la voz con más tiempo de habla es la de la persona invitada;
#' las demás, de quien entrevista.
#' @export
voz_invitada <- function(con, transcripcion_id) {
    s <- DBI::dbGetQuery(con, "SELECT hablante_local h, SUM(t_fin - t_inicio) t
        FROM transcripcion_segmento
        WHERE transcripcion_id = ? AND hablante_local IS NOT NULL
        GROUP BY 1
        ORDER BY 2 DESC",
        params = list(transcripcion_id))
    s$h[1]
}

#' Retirar de `acervo_cita` las citas que la regla actual ya no reconoce
#'
#' Una cita es obsoleta si su organismo ya no está en `organismos.csv` o si su
#' frase ya no casa con el patrón de ese organismo. Idempotente: no toca nada
#' que siga casando, ni las filas ya enlazadas a un documento (`documento_id`),
#' que son trabajo posterior a la detección. `acervo_detectar()` la llama para
#' las piezas que reanaliza; `simular = TRUE` (por defecto) solo cuenta.
#' @param ambito Vector de origen_id base (sin «#…») para limitarse a esas
#' piezas; NULL = todo.
#' @return data.frame organismo, n (lo retirado o, en simulación, lo que se
#' retiraría); con atributo `ids`.
#' @export
acervo_depurar <- function(con, reglas = acervo_reglas(), simular = TRUE,
        ambito = NULL) {
    d <- DBI::dbGetQuery(con,
        paste0("SELECT id, organismo, origen_id, literal FROM acervo_cita ",
            "WHERE documento_id IS NULL"))
    if (!is.null(ambito)) d <- d[sub("#.*$", "", d$origen_id) %in% ambito, ]
    pat <- stats::setNames(reglas$patron, reglas$organismo)
    obs <- vapply(seq_len(nrow(d)), function(i) { p <- pat[d$organismo[i]]
        is.na(p) || !nzchar(p) || !grepl(p, d$literal[i], perl = TRUE) }, NA)
    # tampoco cuenta si el organismo se nombra como actor y no como fuente
    if (nrow(d) && file.exists("modelo/acervo/uso_fuente.csv")) {
        k <- which(!obs)
        obs[k] <- !acervo_es_fuente(d$literal[k], unname(pat[d$organismo[k]]))
    }
    x <- d[obs, , drop = FALSE]
    res <- if (nrow(x))
        as.data.frame(table(organismo = x$organismo),
            responseName = "n") else data.frame(organismo = character(),
                n = integer())
    if (nrow(x) && !simular) {
        .transaccion(con,
            for (ch in split(x$id, ceiling(seq_along(x$id) / 500)))
            DBI::dbExecute(con,
                sprintf("DELETE FROM acervo_cita WHERE id IN (%s)",
                    .lista_sql(ch))))
        message(sprintf(paste0("Acervo: %d citas retiradas (ya no casan con ",
            "la regla) · %s"), nrow(x),
            paste(res$organismo, res$n, collapse = ", ")))
    }
    attr(res, "ids") <- x$id
    res
}

#' Detectar citas a organismos y guardarlas en el acervo
#'
#' @param textos data.frame de [acervo_textos_transcripcion()] (u otro con las
#'   mismas columnas).
#' @return Invisible: número de citas nuevas.
#' @export
acervo_detectar <- function(con, textos, reglas = acervo_reglas()) {
    textos <- .en_frases(textos)
    # citas ya guardadas de estas mismas piezas que la regla actual no reconoce:
    # se retiran
    if (nrow(textos))
        acervo_depurar(con, reglas, simular = FALSE,
            ambito = unique(sub("#.*$", "", textos$origen_id)))
    filas <- list()
    for (k in seq_len(nrow(reglas))) {
        m <- which(grepl(reglas$patron[k], textos$texto, perl = TRUE))
        if (length(m))
            filas[[length(filas) + 1]] <- cbind(textos[m, ],
                organismo = reglas$organismo[k])
    }
    if (!length(filas)) return(invisible(0L))
    d <- do.call(rbind, filas)
    # solo el organismo usado como fuente de un dato
    # (modelo/acervo/uso_fuente.csv)
    if (file.exists("modelo/acervo/uso_fuente.csv"))
        d <- d[acervo_es_fuente(d$texto,
            reglas$patron[match(d$organismo, reglas$organismo)]), ,
            drop = FALSE]
    if (!nrow(d)) return(invisible(0L))
    n <- 0L
    .transaccion(con, for (i in seq_len(nrow(d))) {
        n <- n + DBI::dbExecute(con, "INSERT OR IGNORE INTO acervo_cita (id,
                organismo, origen_tipo, origen_id, fuente_id, quien_ente_id,
                quien_literal, t_inicio, literal, version_reglas, creado_en)
            VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
            params = list(nuevo_id("aci"), d$organismo[i], d$origen_tipo[i],
                d$origen_id[i], d$fuente_id[i],
                d$quien_ente_id[i], d$quien_literal[i], d$t_inicio[i],
                d$texto[i],
                .ACERVO_REGLAS, .ahora()))
    })
    message(sprintf("Acervo: %d citas a organismos (%d nuevas) · %s", nrow(d),
        n,
        paste(names(table(d$organismo)), table(d$organismo), collapse = ", ")))
    invisible(n)
}

# Números citados con la palabra que los sigue: «13 fondos», «100.000
# viviendas», «un 30 %», «6 millones de euros»
.cifras_en <- function(x) {
    # también números en palabras («un millón», «medio
    # millón de viviendas», «dos mil») y proporciones («6 de cada 10 euros»)
    num <-
        paste0("(?:medio|un|uno|una|dos|tres|cuatro|cinco|seis|siete|ocho|",
                "nueve|diez|once|doce|quince|veinte|treinta|cuarenta|",
                "cincuenta|sesenta|setenta|ochenta|noventa|cien|cientos)")
    re <- paste0("\\d[\\d.,]*\\s+de cada\\s+(?:\\d+|", num,
        ")\\b(?:\\s+\\p{L}+)?",
        "|(?<![\\p{L}\\d])", num, "\\s+de cada\\s+(?:\\d+|", num,
        ")\\b(?:\\s+\\p{L}+)?",
        "|(?<![\\p{L}\\d])", num,
        paste0("\\s+mill(?:[óo]n|ones)\\b(?:\\s+y ",
            "medio)?(?:\\s+de)?(?:\\s+\\p{L}+)?"),
        # centenas delante («ciento cuarenta mil millones») y de sesenta a
        # noventa
        "|(?<![\\p{L}\\d])(?:(?:ciento|doscientos|trescientos|cuatrocientos|",
        "quinientos|seiscientos|setecientos|ochocientos|novecientos)\\s+)?",
        "(?:dos|tres|cuatro|cinco|seis|siete|ocho|nueve|diez|",
        "veinte|treinta|cuarenta|cincuenta|sesenta|setenta|ochenta|noventa|",
        "cien)\\s+mil\\b(?:\\s+de)?(?:\\s+\\p{L}+)?",
        # «el año 23» es un periodo, no una cifra
        # ni «Yak-42», «Alvia-04» (cifra pegada a una sigla con
        # guion) ni «11-M» o «11 m» (fecha de un atentado) son cifras
        paste0("|(?<![\\d.,])(?<!\\baño\\s)(?<!\\p{L}-)\\d[\\d.]*(?:,\\d+)?\\s*(%|por ",
            "ciento|mil(lones)?( de)?)?\\s*\\p{L}*"))
    # «80 000», «6 278 000»: espacio como separador de miles (contraste_puerta.R)
    x <- .norm_miles(x)
    # «11-M», «11 m», «15M»: fechas de sucesos, no cifras
    x <- gsub("(?<![\\d.,])[0-3]?\\d[- ]?[mM](?![\\p{L}€$%\\d])", " ", x,
              perl = TRUE)
    r <- regmatches(x, gregexpr(re, x, perl = TRUE, ignore.case = TRUE))
    # palabra que sigue a la cifra y no es su unidad (pronombres, verbos y
    # nexos): fuera («184.000 usted», «2018 estaban»)
    vacias <-
        paste0("\\s+(?:para|no|y|e|o|u|del?|en|que|con|por|est[áa]n?|estaban|",
               "estamos|m[áa]s|a|al|se|es|son|era|eran|fue|fueron|ha|han|hay|",
               "hab[íi]a|tiene|tienen|usted|ustedes|yo|t[úu]|nosotros|ellos|",
               "hoy|ahora|ya|tambi[ée]n|pero|como|porque|cuando|si|sin|sobre|",
               "entre|desde|hasta|le|les|me|nos|lo|la|el|los|las|un|una|unos|",
               "unas|esto|eso|esa|ese|esos|esas|aqu[íi]|all[íi]|as[íi]|bien|",
               "muy|solo|s[óo]lo)$")
    solo_anio <- "^(?:19|20)\\d{2}$"
    vapply(r, function(v) { v <- trimws(v)
        for (k in 1:3) v <- sub(vacias, "", v, perl = TRUE, ignore.case = TRUE)
        # un año suelto es un periodo
        v <- sub("[.,]+$", "", v)
        v <- v[!grepl(solo_anio, v) & nzchar(v) &
                   !grepl("^(?:[0-3]?\\d)[- ]?m$", v, perl = TRUE,
                          ignore.case = TRUE)]
        if (length(v)) paste(unique(v), collapse = "; ") else NA_character_ },
        "")
}

#' Detectar afirmaciones (dato, predicción o mensaje político)
#'
#' Cada texto toma el tipo de la primera regla que casa (por orden). En un
#' mensaje, el núcleo comprobable son las cifras que trae, si las hay.
#' @return Invisible: número de afirmaciones nuevas.
#' @export
afirmaciones_detectar <- function(con, textos, reglas = afirmacion_reglas(),
        idioma = NULL) {
    if (is.null(idioma)) {
        # cada transcripción con las reglas de su idioma: `reglas`
        # son las castellanas
        idi <- .idioma_de_origen(con, textos$origen_id)
        if (any(idi != "es")) {
            n_otros <- 0L
            for (l in setdiff(unique(idi), "es")) {
                rl <- .reglas_idioma(l)
                if (!is.null(rl)) n_otros <- n_otros +
                    afirmaciones_detectar(con, textos[idi == l, , drop = FALSE],
                        rl, idioma = l)
            }
            textos <- textos[idi == "es", , drop = FALSE]
            if (!nrow(textos)) return(invisible(n_otros))
            return(invisible(n_otros +
                afirmaciones_detectar(con, textos, reglas, idioma = "es")))
        }
        idioma <- "es"
    }
    ver <- if (idioma == "es")
        .ACERVO_REGLAS else (.ACERVO_REGLAS_IDIOMA[[idioma]] %||%
            paste0("acervo-", idioma))
    reglas <- .reglas_admitidas(con, reglas)
    textos <- .en_frases(textos)
    tipo <- rep(NA_character_, nrow(textos))
    marcas <- rep(NA_character_, nrow(textos))
    for (k in rev(seq_len(nrow(reglas)))) {
        m <- regmatches(textos$texto,
            gregexpr(reglas$patron[k], textos$texto, perl = TRUE,
                ignore.case = TRUE))
        hay <- lengths(m) > 0
        # «excepto»: la regla no se aplica a esas frases (pasan a la siguiente
        # que case)
        if (nzchar(reglas$excepto[k] %||% "")) hay <- hay &
            !grepl(reglas$excepto[k], textos$texto, perl = TRUE,
                ignore.case = TRUE)
        tipo[hay] <- reglas$tipo[k]
        # las cifras van en su columna: aquí solo las palabras que deciden el
        # tipo
        marcas[hay] <- vapply(m[hay], function(v) {
            v <- unique(tolower(trimws(v)))
            v <- v[!grepl("^[\\d.,%]+$", v, perl = TRUE)]
            if (length(v)) paste(v, collapse = "; ") else NA_character_ }, "")
    }
    d <- cbind(textos, tipo = tipo, marcas = marcas)[!is.na(tipo), ]
    if (!nrow(d)) return(invisible(0L))
    d$cifras <- .cifras_en(d$texto)
    # núcleo de un mensaje: los incisos (entre comas) que traen una cifra o un
    # hecho concreto; el resto es el marco retórico
    d$nucleo <- vapply(seq_len(nrow(d)), function(i) {
        if (d$tipo[i] != "mensaje") return(NA_character_)
        inc <- trimws(strsplit(d$texto[i], "[,;]")[[1]])
        inc <- inc[grepl("\\d|\\b(millones?|mil|dinero p[úu]blico)\\b", inc,
            perl = TRUE)]
        if (length(inc)) paste(inc, collapse = " … ") else NA_character_ }, "")
    d$estado <- ifelse(d$tipo == "prediccion", "no_comprobable", "pendiente")
    # frases ya partidas en afirmaciones atómicas (R/afirmaciones_partir.R):
    # un reanálisis no las vuelve a insertar enteras
    ya_o <- tryCatch(DBI::dbGetQuery(con,
        paste0("SELECT DISTINCT json_extract(datos, '$.origen_id') o FROM ",
            "historial WHERE tabla = 'afirmacion' AND accion = 'partir'"))$o,
        error = function(e) character(0))
    d <- d[!paste(d$origen_tipo, d$origen_id) %in% ya_o, , drop = FALSE]
    if (!nrow(d)) return(invisible(0L))
    n <- 0L
    nuevos <- character(0)
    .transaccion(con, for (i in seq_len(nrow(d))) {
        nid <- nuevo_id("afi")
        n1 <- DBI::dbExecute(con, "INSERT OR IGNORE INTO afirmacion (id,
                origen_tipo, origen_id, fuente_id, quien_ente_id,
                quien_literal, t_inicio, literal, tipo, cifras, marcas, nucleo,
                estado, version_reglas, creado_en, contrastado_por)
            VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
            params = list(nid, d$origen_tipo[i], d$origen_id[i], d$fuente_id[i],
                d$quien_ente_id[i],
                d$quien_literal[i], d$t_inicio[i], d$texto[i], d$tipo[i],
                d$cifras[i],
                d$marcas[i], d$nucleo[i], d$estado[i], ver, .ahora(),
                if (d$tipo[i] == "propuesta") "regla:propuesta-v4"
                else if (d$estado[i] == "pendiente")
                NA_character_ else paste0("regla:", ver)))
        if (n1 > 0L) { n <- n + n1
            nuevos <- c(nuevos, nid) }
    })
    # frases con varias afirmaciones: se parten en atómicas (regla:partir-v1);
    # un fallo aquí no pierde lo detectado
    if (idioma == "es" && length(nuevos))
        tryCatch(afirmaciones_partir(con, seco = FALSE, ids = nuevos),
            error = function(e) message("Partir: ", conditionMessage(e)))
    message(sprintf("Afirmaciones [%s]: %d (%d nuevas) · %s", idioma, nrow(d),
        n, paste(names(table(d$tipo)), table(d$tipo), collapse = ", ")))
    invisible(n)
}

#' Descargar y archivar un documento o una serie del acervo
#'
#' Se archiva con su sha256 como fuente (`documento_oficial` si el organismo
#' es oficial; `texto` si no) y queda en `acervo_documento`. Si ya está, no se
#' vuelve a descargar.
#' @param tipo_fuente oficial, estudio o privada.
#' @export
acervo_registrar <- function(con, organismo, url, titulo, serie = NA,
        tipo_fuente = "oficial", notas = NA,
        dir = "fuentes/ACERVO", ext = NULL, pagina = NA) {
    ya <- DBI::dbGetQuery(con, "SELECT id FROM acervo_documento WHERE url = ?",
        params = list(url))
    if (nrow(ya)) return(invisible(ya$id))
    d <- file.path(dir, gsub("[^A-Za-z0-9]+", "_", organismo))
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
    ext <- ext %||% {
        e <- tolower(sub("^.*\\.([A-Za-z0-9]{2,5})(\\?.*)?$", "\\1", url))
        if (nchar(e) <= 5 && e != tolower(url)) e else "bin" }
    ruta <- file.path(d, paste0(digest::digest(url, algo = "md5"), ".", ext))
    # Descarga atómica (2026-12-05): si la petición falla a media descarga
    # (el 5-12 el INE dio error de certificado), httr2 deja el archivo
    # creado y vacío; la llamada siguiente veía `file.exists()`, no volvía a
    # descargar y archivaba un documento de 0 bytes como si fuera bueno.
    # Ahora se baja a un «.parte» y solo se mueve al sitio si trae bytes.
    if (!file.exists(ruta) || file.size(ruta) == 0) {
        if (file.exists(ruta)) unlink(ruta)
        parte <- paste0(ruta, ".parte")
        on.exit(if (file.exists(parte)) unlink(parte), add = TRUE)
        # req_ca(): almacén del sistema más los intermedios que algunos
        # servidores oficiales no envían (R/certificados.R; el INE, sin ir
        # más lejos). La verificación sigue activa.
        req_ca(url) |>
            httr2::req_user_agent(.UA_PROYECTO) |>
            httr2::req_timeout(300) |> httr2::req_retry(max_tries = 3) |>
            httr2::req_perform(path = parte)
        if (!file.exists(parte) || file.size(parte) == 0)
            stop("Acervo: la descarga de ", url, " no trajo nada; no se ",
                "archiva nada.")
        file.rename(parte, ruta)
    }
    sha <- digest::digest(file = ruta, algo = "sha256")
    fu <- fuente_por_url(con, url)
    if (is.na(fu))
        fu <- alta_fuente(con, if (tipo_fuente == "oficial")
            "documento_oficial" else "texto", url,
            descubierto_via = "acervo", titulo = titulo,
            fecha_captura = .ahora(),
            sha256 = sha, ruta_archivo = normalizePath(ruta),
            notas = paste0("Acervo: ", organismo, if (!is.na(serie))
                paste0(" · ", serie)))
    id <- nuevo_id("aco")
    .insertar(con, "acervo_documento",
        c(list(id = id, organismo = organismo, titulo = titulo, serie = serie,
            url = url, tipo_fuente = tipo_fuente, fuente_id = fu, notas = notas,
            pagina = pagina,
            disponible = 1L, comprobado_en = .ahora()), .firma()))
    message("Acervo: archivado ", organismo, " · ", titulo, " (sha256 ",
        substr(sha, 1, 12), "…)")
    invisible(id)
}

#' Comprobar si la descarga oficial de cada documento del acervo sigue
#' disponible
#'
#' La web enlaza a la fuente oficial (su página y su descarga). Solo cuando la
#' descarga oficial deja de responder se ofrece la copia archivada, que es la
#' misma por su sha256. Una petición por documento y una pausa entre ellas.
#' @export
acervo_comprobar <- function(con, pausa = 2) {
    d <- DBI::dbGetQuery(con, "SELECT id, url FROM acervo_documento")
    for (i in seq_len(nrow(d))) {
        r <- tryCatch(httr2::request(d$url[i]) |> httr2::req_method("HEAD") |>
            httr2::req_user_agent(.UA_PROYECTO) |>
            httr2::req_timeout(60) |>
            httr2::req_error(is_error = function(r) FALSE) |>
            httr2::req_perform(),
            error = function(e) NULL)
        ok <- !is.null(r) && httr2::resp_status(r) < 400
        DBI::dbExecute(con,
            paste0("UPDATE acervo_documento SET disponible = ?, comprobado_en ",
                "= ? WHERE id = ?"),
            params = list(as.integer(ok), .ahora(), d$id[i]))
        Sys.sleep(pausa)
    }
    n <- DBI::dbGetQuery(con,
        "SELECT SUM(disponible) ok, COUNT(*) n FROM acervo_documento")
    message(sprintf("Acervo: %d de %d descargas oficiales disponibles", n$ok,
        n$n))
    invisible(n)
}

# ¿Está ya guardado exactamente este contraste? Compara estado, documento, nota
# y autor de la afirmación y,
# si vienen cifras, su veredicto y valor oficial con las filas de
# `contraste_cifra`.
.contraste_igual <- function(con, id, estado, documento_id, nota, autor,
        cifras) {
    a <- DBI::dbGetQuery(con,
        paste0("SELECT estado, documento_id, nota_contraste, contrastado_por ",
            "FROM afirmacion WHERE id = ?"), params = list(id))
    mismo <- function(x, y) (is.na(x) && is.na(y)) ||
        (!is.na(x) && !is.na(y) && as.character(x) == as.character(y))
    if (!(mismo(a$estado, estado) && mismo(a$documento_id, documento_id) &&
        mismo(a$nota_contraste, nota) && mismo(a$contrastado_por, autor)))
        return(FALSE)
    g <- DBI::dbGetQuery(con,
        paste0("SELECT veredicto, valor_oficial FROM contraste_cifra WHERE ",
            "afirmacion_id = ? ORDER BY orden"), params = list(id))
    if (is.null(cifras)) return(nrow(g) > 0 || grepl("^regla:triaje", autor))
    if (is.data.frame(cifras))
        cifras <- lapply(seq_len(nrow(cifras)), function(i)
            as.list(cifras[i, , drop = FALSE]))
    ver <- vapply(cifras, function(f) as.character(f$veredicto %||% NA), "")
    ofi <- vapply(cifras, function(f) as.numeric(f$valor_oficial %||% NA), 0)
    nrow(g) == length(cifras) &&
        identical(as.character(g$veredicto), unname(ver)) &&
        isTRUE(all.equal(as.numeric(g$valor_oficial), unname(ofi)))
}

#' Apuntar el contraste de una afirmación con un documento del acervo
#'
#' @param estado coincide, no_coincide, otra_magnitud, sin_dato_oficial o
#' no_comprobable.
#' @param nota Qué se comparó: la cifra del documento, la página o la fila, y el
#' cálculo.
#' @param autor Quién propone el contraste: una persona, «regla:<versión>» o
#'   «asistente:claude». Si no es una persona, es una propuesta hasta que una
#'   persona lo verifique con [afirmacion_verificar()].
#' @export
afirmacion_contrastar <- function(con, id, estado, documento_id = NA, nota,
        autor = usuario_actual(), cifras = NULL) {
    stopifnot(estado %in%
        c("coincide", "no_coincide", "otra_magnitud", "sin_dato_oficial",
            "no_comprobable"), nzchar(nota))
    if (length(id) != 1 || is.na(id) ||
            !nrow(DBI::dbGetQuery(con, "SELECT 1 FROM afirmacion WHERE id = ?",
                params = list(id))))
        stop("No hay afirmación con id ", id)
    # si el contraste no cambia (estado, documento, nota, autor y cifras), no se
    # reescribe: no se repite en cada posproceso y una verificación humana se
    # conserva
    # puerta común (R/contraste_puerta.R): cita de terceros o ironía → no se
    # contrasta como propia; miles con espacio que la regla no lee → no escribe
    pu <- .puerta_contraste(con, id, estado, autor)
    if (!is.null(pu)) {
        if (pu$accion == "saltar") return(invisible(id))
        estado <- pu$estado %||% "no_comprobable"; nota <- pu$nota
        autor <- pu$autor
        documento_id <- NA; cifras <- NULL
    }
    if (.contraste_igual(con, id, estado, documento_id, nota, autor, cifras))
        return(invisible(id))
    # un contraste nuevo deja de estar verificado hasta que una persona lo
    # revise
    DBI::dbExecute(con, "UPDATE afirmacion
        SET estado = ?, documento_id = ?, nota_contraste = ?, contrastado_por =
            ?, verificado_por = NULL, verificado_en = NULL
        WHERE id = ?",
        params = list(estado, documento_id, nota, autor, id))
    .historial(con, "afirmacion", id, "contraste",
        list(estado = estado, documento_id = documento_id, nota = nota,
            autor = autor))
    # contraste estructurado: filas de `contraste_cifra` para que DICEN dibuje
    # dicho frente a oficial
    # un contraste nuevo sustituye a las filas anteriores (de cualquier autor);
    # sin `cifras`, deja al menos una fila mínima
    tryCatch({
        DBI::dbExecute(con,
            "DELETE FROM contraste_cifra WHERE afirmacion_id = ?",
            params = list(id))
        if (!is.null(cifras))
            contraste_cifra_escribir(con, id, cifras, autor = autor,
                documento_id = documento_id)
        else if (!grepl("^regla:triaje", autor))
            contraste_cifra_minimas(con, id = id)
    }, error = function(e) NULL)
    invisible(id)
}

#' Escribir el contraste estructurado de una afirmación (tabla
#' `contraste_cifra`)
#'
#' Una fila por cifra y medida oficial. Sustituye las filas anteriores de esa
#' afirmación con el mismo autor. `filas`: lista de listas (o data.frame) con
#' los campos de la tabla: cifra_dicha, valor_dicho, unidad, magnitud,
#' periodo_dicho, serie, medida, periodo, valor_oficial, valor_inicio,
#' valor_fin, diferencia_pct, constantes_pct, pct_pib_inicio, pct_pib_fin,
#' por_habitante, tendencia (JSON o lista de pares), veredicto, seguridad,
#' porque, documento_id. Si falta `diferencia_pct` se calcula con dicho y
#' oficial. Si falta `orden`, es la posición.
#' @export
contraste_cifra_escribir <- function(con, afirmacion_id, filas, autor,
        documento_id = NA) {
    if (is.data.frame(filas))
        filas <- lapply(seq_len(nrow(filas)), function(i)
            as.list(filas[i, , drop = FALSE]))
    cols <- c("cifra_dicha", "valor_dicho", "unidad", "magnitud",
        "periodo_dicho", "serie", "medida", "periodo", "valor_oficial",
        "valor_inicio", "valor_fin", "diferencia_pct", "constantes_pct",
        "pct_pib_inicio", "pct_pib_fin", "por_habitante",
        "tendencia", "veredicto", "seguridad", "porque", "documento_id")
    DBI::dbExecute(con,
        "DELETE FROM contraste_cifra WHERE afirmacion_id = ? AND autor = ?",
        params = list(afirmacion_id, autor))
    for (k in seq_along(filas)) {
        f <- filas[[k]]
        if (is.null(f$documento_id) || is.na(f$documento_id))
            f$documento_id <- documento_id
        if (is.null(f$diferencia_pct) && !is.null(f$valor_dicho) &&
                !is.null(f$valor_oficial) &&
                isTRUE(is.finite(f$valor_oficial)) && f$valor_oficial != 0)
            f$diferencia_pct <- round(100 * (f$valor_dicho - f$valor_oficial) /
                abs(f$valor_oficial), 1)
        if (!is.null(f$tendencia) && !is.character(f$tendencia))
            f$tendencia <-
            as.character(jsonlite::toJSON(unname(lapply(f$tendencia,
                function(p) list(p[[1]], p[[2]]))), auto_unbox = TRUE,
                digits = 8))
        v <- lapply(cols, function(cn) { x <- f[[cn]]
            if (is.null(x) || length(x) == 0 || (length(x) == 1 && is.na(x)))
                NA else x })
        stopifnot(!is.na(v[[1]]))
        DBI::dbExecute(con,
            paste0("INSERT INTO contraste_cifra (afirmacion_id, orden, ",
                paste(cols, collapse = ", "), ", autor) VALUES (",
                paste(rep("?", length(cols) + 3), collapse = ", "), ")"),
            params = c(list(afirmacion_id, as.integer(f$orden %||% k)), v,
                list(autor)))
    }
    invisible(length(filas))
}

#' Verificar (una persona) un contraste propuesto
#'
#' Quien verifica ha revisado la cifra en el documento archivado. Puede
#' cambiar el estado o la nota; si no, confirma los que había.
#' @export
afirmacion_verificar <- function(con, id, verificador = usuario_actual(),
        estado = NULL, nota = NULL) {
    if (grepl("^(asistente|regla):", verificador))
        stop("Verificar es cosa de una persona.")
    a <- DBI::dbGetQuery(con,
        "SELECT estado, nota_contraste FROM afirmacion WHERE id = ?",
        params = list(id))
    if (!nrow(a)) stop("No hay afirmación con id ", id)
    DBI::dbExecute(con,
        paste0("UPDATE afirmacion SET estado = ?, nota_contraste = ?, ",
            "verificado_por = ?, verificado_en = ? WHERE id = ?"),
        params = list(estado %||% a$estado, nota %||% a$nota_contraste,
            verificador, .ahora(), id))
    .historial(con, "afirmacion", id, "verificacion",
        list(estado = estado %||% a$estado, verificador = verificador))
    invisible(id)
}

#' Triaje de los datos pendientes: qué se puede contrastar y con qué
#'
#' Reglas públicas (modelo/afirmaciones/no_comprobable.csv e indicadores.csv):
#' un dato pasa a «no comprobable», con su motivo, si es publicidad, una frase
#' mal cortada, cifras sin magnitud, «100 %» suelto, encuesta o estimación de
#' voto, deporte o espectáculo, datos de otro país
#' (sin nombrar a España) o no casa con ningún indicador oficial reconocido.
#' Los que casan con un indicador siguen pendientes. Es reversible: se rehace
#' entero en cada pasada (autor «regla:triaje-v1») y no toca los contrastes de
#' personas ni del asistente.
#' @return data.frame con el recuento por motivo e indicador.
#' @export
afirmaciones_triaje <- function(con,
        no_comprobable = "modelo/afirmaciones/no_comprobable.csv",
        indicadores = "modelo/afirmaciones/indicadores.csv",
        publicidad = "modelo/hechos/publicidad.txt", autor = "regla:triaje-v1",
        contexto_qwen = "modelo/afirmaciones/contexto_qwen.csv",
        autor_qwen = "regla:contexto-qwen-v1") {
    nc <- utils::read.csv(no_comprobable, encoding = "UTF-8",
        stringsAsFactors = FALSE)
    ind <- utils::read.csv(indicadores, encoding = "UTF-8",
        stringsAsFactors = FALSE)
    re_pub <- grep("^\\s*(#|$)",
        readLines(publicidad, warn = FALSE, encoding = "UTF-8"), value = TRUE,
        invert = TRUE)
    # se rehace entero: lo que dejó la pasada anterior vuelve a pendiente en la
    # misma transacción que el triaje nuevo; si algo falla, la base se queda
    # como estaba
    a <- DBI::dbGetQuery(con, "SELECT id, literal, cifras
        FROM afirmacion
        WHERE tipo IN ('dato', 'hecho') AND origen_tipo != 'comentario_yt' AND
            ((estado = 'pendiente' AND contrastado_por IS NULL) OR
            (contrastado_por IN (?, ?) AND verificado_por IS NULL))",
        params = list(autor, autor_qwen))
    # comprobable por defecto; la lógica vive en .triaje_clasificar()
    # (R/afirmaciones_tipo.R). «Sin indicador oficial reconocible» no aparta:
    # la frase queda pendiente de fuente (series, prensa). La lista de qwen no
    # se aplica. Clasificación por trozos en paralelo (vectorizada, no depende
    # de otras frases); la escritura sigue en serie, en una transacción
    nuc <- max(1L,
        min(10L, parallel::detectCores() - 2L, ceiling(nrow(a) / 2000)))
    trozos <- split(seq_len(nrow(a)),
        cut(seq_len(nrow(a)), nuc, labels = FALSE))
    tz <- if (nuc > 1L)
        do.call(rbind,
            parallel::mclapply(trozos, function(i)
                .triaje_clasificar(a$literal[i], a$cifras[i], nc, ind, re_pub),
                mc.cores = nuc, mc.preschedule = FALSE))
    else .triaje_clasificar(a$literal, a$cifras, nc, ind, re_pub)
    # por si algún hijo falla
    if (nrow(tz) != nrow(a))
        tz <- .triaje_clasificar(a$literal, a$cifras, nc, ind, re_pub)
    motivo <- tz$motivo
    indicador <- tz$indicador
    qw <- data.frame(id = character(), por_que = character())
    es_qw <- rep(FALSE, nrow(a))
    nota <- c("publicidad" = "Cuña publicitaria.",
        "frase mal cortada" = paste0("Frase mal cortada en la transcripción: ",
            "no se sabe a qué se refiere la cifra."),
        "sin magnitud" = paste0("Cifras sin unidad ni porcentaje: no hay qué ",
            "contrastar."),
        "100 % suelto" = paste0("Cifras sin unidad contrastable: «100 %» ",
            "usado como «totalmente», sin nada a lo que se refiera."),
        "deporte o espectáculo" = paste0("Deporte o espectáculo: fuera del ",
            "alcance de las fuentes oficiales del proyecto."),
        "otro país" = paste0("Dato de otro país: no se contrasta con fuentes ",
            "oficiales españolas."),
        "suceso sin alcance" = paste0("Suceso sin alcance: recuento de un ",
            "suceso concreto, no un dato de interés público contrastable."),
        # las encuestas cambian sin parar: no se contrastan (como mucho, con el
        # resultado tras las elecciones)
        "encuesta/estimación de voto" = paste0("Encuesta o estimación de ",
            "voto: es un sondeo que cambia de una semana a otra, no un dato ",
            "oficial que contrastar."),
        "sin indicador oficial reconocible" = paste0("Sin serie oficial ",
            "reconocible: ninguna de las series del proyecto mide esto; se ",
            "revisa al añadir fuentes."),
        "demasiado vago" = paste0("Demasiado vaga para comprobarla: no ",
            "identifica qué magnitud o hecho se afirma (fragmento sin cifra, ",
            "sin hecho concreto)."))
    fuera <- which(!is.na(motivo))
    nota_qw <-
        paste0(paste0("Triaje: sin serie oficial reconocible según el modelo ",
            "local qwen3:8b (sin verificar): "), qw$por_que[match(a$id, qw$id)])
    # motivo nuevo en el CSV sin frase corta aquí: se usa su nota del CSV
    # (antes, error a mitad de pasada)
    nota_de <- function(m) if (m %in% names(nota))
        nota[[m]] else paste0(m, ": ", nc$nota[match(m, nc$motivo)])
    .transaccion(con, {
        DBI::dbExecute(con, "UPDATE afirmacion
            SET estado = 'pendiente', nota_contraste = NULL, contrastado_por =
                NULL
            WHERE contrastado_por IN (?, ?) AND verificado_por IS NULL",
            params = list(autor, autor_qwen))
    # UPDATE por lotes: tabla temporal + UPDATE … FROM
        if (length(fuera)) {
            tmp <- data.frame(id = a$id[fuera],
                nota = ifelse(es_qw[fuera], nota_qw[fuera],
                    paste0("Triaje: ", vapply(motivo[fuera], nota_de, ""))),
                por = ifelse(es_qw[fuera], autor_qwen, autor),
                stringsAsFactors = FALSE)
            DBI::dbExecute(con,
                paste0("CREATE TEMP TABLE IF NOT EXISTS _triaje (id TEXT ",
                    "PRIMARY KEY, nota TEXT, por TEXT)"))
            DBI::dbExecute(con, "DELETE FROM _triaje")
            DBI::dbAppendTable(con, "_triaje", tmp)
            DBI::dbExecute(con, "UPDATE afirmacion
                SET estado = 'no_comprobable', nota_contraste = t.nota,
                    contrastado_por = t.por
                FROM _triaje t
                WHERE afirmacion.id = t.id")
            DBI::dbExecute(con, "DROP TABLE _triaje")
        }
    })
    r <- as.data.frame(table(ifelse(is.na(motivo),
        paste0("pendiente · ", indicador),
        paste0("no comprobable · ", motivo))), stringsAsFactors = FALSE)
    names(r) <- c("resultado", "n")
    r <- r[order(-r$n), ]
    message(sprintf(paste0("Triaje: %d datos · %d siguen pendientes con ",
        "indicador · %d no comprobables"), nrow(a), sum(is.na(motivo)),
        length(fuera)))
    invisible(r)
}

#' Agrupar los datos pendientes que repiten la misma cifra
#'
#' Mismo indicador (modelo/afirmaciones/indicadores.csv), mismas cifras (sin
#' puntos de millar ni mayúsculas, en cualquier orden) y mismo mes de emisión:
#' es el mismo dato dicho en varias horas o programas, y se contrasta una vez.
#' Guarda la tabla afirmacion_grupo (afirmacion_id, grupo, indicador, mes).
#' @export
afirmaciones_agrupar <- function(con,
        indicadores = "modelo/afirmaciones/indicadores.csv") {
    ind <- utils::read.csv(indicadores, encoding = "UTF-8",
        stringsAsFactors = FALSE)
    a <- DBI::dbGetQuery(con, "
        SELECT a.id, a.literal, a.cifras, substr(COALESCE(p.publicado_en,
                a.fecha_dicho,
            a.creado_en), 1, 7) AS mes
        FROM afirmacion a
        LEFT JOIN transcripcion t ON t.id = substr(a.origen_id, 1,
            instr(a.origen_id, '#') - 1)
        LEFT JOIN pieza p ON p.fuente_id = t.fuente_id
        WHERE a.tipo = 'dato' AND a.estado != 'no_comprobable' AND
            a.origen_tipo != 'comentario_yt'")
    # también los ya contrastados: las reglas los devuelven a pendiente al
    # repasarlos y deben seguir en su grupo
    a <- a[!duplicated(a$id), ]
    casa <- function(p, x) grepl(p, x, ignore.case = TRUE, perl = TRUE)
    indicador <- rep("cita a un organismo", nrow(a))
    for (k in rev(seq_len(nrow(ind)))) if (nzchar(ind$patron[k] %||% ""))
        indicador[casa(ind$patron[k], a$literal)] <- ind$indicador[k]
    norma <- function(x)
        vapply(strsplit(tolower(ifelse(is.na(x), "", x)), ";\\s*"), function(t)
            paste(sort(unique(gsub("(?<=\\d)\\.(?=\\d{3})", "", trimws(t),
                perl = TRUE))), collapse = "|"), "")
    clave <- paste(indicador, norma(a$cifras), a$mes, sep = " · ")
    g <- data.frame(afirmacion_id = a$id,
        grupo = paste0("grp_",
            substr(vapply(clave, digest::digest, "", algo = "md5",
                serialize = FALSE), 1, 12)),
        indicador = indicador, mes = a$mes)
    .transaccion(con, {
        DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS afirmacion_grupo
                (afirmacion_id TEXT PRIMARY KEY REFERENCES afirmacion(id),
                grupo TEXT NOT NULL, indicador TEXT, mes TEXT)")
        DBI::dbExecute(con, "DELETE FROM afirmacion_grupo")
        DBI::dbAppendTable(con, "afirmacion_grupo", g)
    })
    r <- as.data.frame(tapply(g$grupo, g$indicador, function(x)
        c(datos = length(x), distintos = length(unique(x)))))
    message(sprintf(paste0("Agrupación: %d datos comprobables (pendientes o ",
        "ya contrastados) en %d datos distintos"), nrow(g),
        length(unique(g$grupo))))
    invisible(g)
}

#' Reaplicar las reglas de tipo a las afirmaciones ya guardadas
#'
#' Las predicciones, los mensajes y las propuestas guardados se vuelven a
#' clasificar con las reglas actuales (patrón y «excepto»), cada uno con las
#' de su idioma (las lenguas sin tipo_<idioma>.csv quedan fuera). Si cambian
#' de tipo: a dato (pendiente) o a predicción (no comprobable) se actualizan,
#' con sus marcas; si ya no casa ninguna regla, se quitan (son salida de
#' reglas, se rehacen con ellas). Nunca toca las verificadas ni las
#' contrastadas por una persona. Devuelve las filas tocadas.
#' @param datos Si TRUE, también los datos sin contraste propio (pendientes o
#'   apartados por el triaje, sin verificar) que casan con la regla de
#'   propuesta pasan a propuesta. Un dato que no es propuesta no se toca.
#' @export
afirmaciones_excepciones <- function(con, reglas = afirmacion_reglas(),
        seco = TRUE, datos = FALSE) {
    # en seco no se escribe: se mide también lo que aún no admite la base
    if (!seco) reglas <- .reglas_admitidas(con, reglas)
    # nunca se tocan las verificadas ni las contrastadas por una persona
    a <- DBI::dbGetQuery(con, paste("SELECT *
        FROM afirmacion
        WHERE ((tipo IN ('prediccion', 'mensaje', 'propuesta') AND
            verificado_por IS NULL AND (contrastado_por IS NULL OR
            contrastado_por LIKE 'regla:%'))",
        if (datos && "propuesta" %in% reglas$tipo) "OR (tipo = 'dato' AND
                estado IN ('pendiente', 'no_comprobable') AND verificado_por IS
                NULL AND (contrastado_por IS NULL OR contrastado_por LIKE
                'regla:%'))" else "", ")"))
    # cada afirmación se reaplica con las reglas de su idioma (castellano:
    # `reglas`; otras lenguas: modelo/afirmaciones/tipo_<idioma>.csv vía
    # .reglas_idioma()). Una lengua sin archivo queda fuera: no se le aplican
    # las castellanas.
    a$idioma <- if (nrow(a))
        .idioma_de_origen(con, a$origen_id) else character()
    nuevo <- rep(NA_character_, nrow(a))
    marcas <- rep(NA_character_, nrow(a))
    aplicable <- rep(FALSE, nrow(a))
    for (l in unique(a$idioma)) {
        rl <- if (l == "es") reglas else .reglas_idioma(l)
        if (is.null(rl)) next
        if (l != "es" && !seco) rl <- .reglas_admitidas(con, rl)
        en <- which(a$idioma == l)
        aplicable[en] <- TRUE
        for (k in rev(seq_len(nrow(rl)))) {
            m <- regmatches(a$literal[en],
                gregexpr(rl$patron[k], a$literal[en], perl = TRUE,
                    ignore.case = TRUE))
            hay <- lengths(m) > 0
            if (nzchar(rl$excepto[k] %||% "")) hay <- hay &
                !grepl(rl$excepto[k], a$literal[en], perl = TRUE,
                    ignore.case = TRUE)
            nuevo[en[hay]] <- rl$tipo[k]
            marcas[en[hay]] <- vapply(m[hay], function(v) {
                v <- unique(tolower(trimws(v)))
                v <- v[!grepl("^[\\d.,%]+$", v, perl = TRUE)]
                if (length(v)) paste(v, collapse = "; ") else NA_character_ },
                "")
        }
    }
    a <- a[aplicable, , drop = FALSE]
    nuevo <- nuevo[aplicable]
    marcas <- marcas[aplicable]
    a$nuevo <- ifelse(is.na(nuevo), "quitar", nuevo)
    a$marcas_nuevas <- marcas
    # de los datos solo se toman los que pasan a propuesta
    a <- a[a$tipo != "dato" | a$nuevo == "propuesta", ]
    fuera <- a[a$nuevo != a$tipo, ]
    if (!seco && nrow(fuera)) .transaccion(con, {
        for (i in seq_len(nrow(fuera))) {
            if (fuera$nuevo[i] == "quitar")
                DBI::dbExecute(con, "DELETE FROM afirmacion WHERE id = ?",
                    params = list(fuera$id[i]))
            else DBI::dbExecute(con, "UPDATE afirmacion
                SET tipo = ?, estado = ?, contrastado_por = ?, nota_contraste =
                    NULL, marcas = ?, nucleo = NULL, version_reglas = ?
                WHERE id = ?",
                params = list(fuera$nuevo[i],
                    if (fuera$nuevo[i] == "prediccion")
                    "no_comprobable" else "pendiente",
                    if (fuera$nuevo[i] == "prediccion")
                    paste0("regla:", if (fuera$idioma[i] == "es")
                        .ACERVO_REGLAS else (.ACERVO_REGLAS_IDIOMA[[
                            fuera$idioma[i]]] %||% .ACERVO_REGLAS))
                    else if (fuera$nuevo[i] == "propuesta")
                    "regla:propuesta-v4" else NA_character_,
                    fuera$marcas_nuevas[i], if (fuera$idioma[i] == "es")
                    .ACERVO_REGLAS else (.ACERVO_REGLAS_IDIOMA[[fuera$idioma[
                        i]]] %||% .ACERVO_REGLAS), fuera$id[i]))
        }
        .historial(con, "afirmacion", "*", "excepciones_tipo",
            list(version = .ACERVO_REGLAS, a_dato = sum(fuera$nuevo == "dato"),
                a_prediccion = sum(fuera$nuevo == "prediccion"),
                a_propuesta = sum(fuera$nuevo == "propuesta"),
                quitadas = sum(fuera$nuevo == "quitar")))
    })
    message(sprintf(paste0("Reglas de tipo%s: %d afirmaciones cambian (%d ",
        "pasan a dato, %d a predicción, %d a propuesta, %d se quitan)"),
        if (seco) " (en seco)" else "", nrow(fuera), sum(fuera$nuevo == "dato"),
        sum(fuera$nuevo == "prediccion"), sum(fuera$nuevo == "propuesta"),
        sum(fuera$nuevo == "quitar")))
    invisible(fuera)
}

# -----------------------------------------------------------------------------
# Limpieza local (regla:limpieza-v1)
# Pasa a estado 'descartada' (con motivo) lo que no aporta: publicidad, deporte
# y espectáculo, encuestas de voto, sucesos sin alcance, cifras sin magnitud,
# fragmentos sin enunciado y repeticiones exactas dentro de una misma
# transcripción. No borra nada: la afirmación sigue en la base, plegada u
# oculta en la web y fuera de la API; la transcripción y la fuente no se tocan.
# Reglas públicas en modelo/afirmaciones/limpieza.csv (columna `activa`). Solo
# toca lo que salió de reglas (pendiente o no comprobable sin contraste propio,
# sin verificar) y solo afirmaciones de transcripciones. Las frases mal
# cortadas no se descartan: se rehacen con la repuntuación.
# Deshacer: afirmaciones_limpiar_deshacer(); el triaje reasigna el motivo en su
# siguiente pasada.
# -----------------------------------------------------------------------------
.LIMPIEZA_AUTOR <- "regla:limpieza-v1"

#' Descartar lo que no aporta (limpiar sin borrar)
#' @param aplicar FALSE (defecto): solo cuenta y devuelve la lista; TRUE:
#' escribe estado 'descartada'.
#' @return data.frame (invisible) con id, motivo, nota y estado anterior; el
#' recuento por motivo se imprime.
#' @export
afirmaciones_limpiar <- function(con,
        reglas = "modelo/afirmaciones/limpieza.csv",
        publicidad = "modelo/hechos/publicidad.txt",
        aplicar = FALSE, irrelevante = "modelo/afirmaciones/irrelevante.csv") {
    r <- utils::read.csv(reglas, encoding = "UTF-8", stringsAsFactors = FALSE,
        colClasses = "character")
    r <- r[r$activa == "1", ]
    r <- r[order(as.integer(r$orden)), ]
    re_pub <- grep("^\\s*(#|$)",
        readLines(publicidad, warn = FALSE, encoding = "UTF-8"), value = TRUE,
        invert = TRUE)
    a <- DBI::dbGetQuery(con, "SELECT a.id, a.origen_id, a.t_inicio, a.literal,
            a.tipo, a.estado, a.nota_contraste, a.contrastado_por, a.cifras,
            a.quien_ente_id, a.nucleo, f.titulo
        FROM afirmacion a LEFT JOIN fuente f ON f.id = a.fuente_id
        WHERE origen_tipo = 'transcripcion' AND verificado_por IS NULL AND
            ((estado = 'pendiente' AND contrastado_por IS NULL) OR (estado =
            'no_comprobable' AND (contrastado_por IS NULL OR contrastado_por
            LIKE 'regla:%')))")
    a$motivo <- NA_character_
    a$detalle <- NA_character_
    norm <- function(x) trimws(gsub("[^[:alnum:]áéíóúüñ]+", " ", tolower(x)))
    for (k in seq_len(nrow(r))) {
        tipos <- strsplit(r$tipos[k], "\\|")[[1]]
        libre <- is.na(a$motivo) & a$tipo %in% tipos
        m <- switch(r$senal[k],
            publicidad_txt = libre &
            Reduce(`|`, lapply(re_pub, function(p)
                grepl(p, a$literal, ignore.case = TRUE, perl = TRUE)), FALSE),
            triaje = libre & a$contrastado_por %in% "regla:triaje-v1" &
            grepl(r$patron[k], a$nota_contraste %||% "", ignore.case = TRUE),
            deporte_hx = libre & .hx_deporte(a$literal),
            # regla:seccion-ocio-v1: sección de cultura u ocio (libros, cine,
            # música, viajes…) por el título de la fuente, y hablante sin
            # identificar («voz N»); lo de personas identificadas se conserva
            seccion_ocio = libre & is.na(a$quien_ente_id) &
                grepl(r$patron[k], a$titulo %||% "", ignore.case = TRUE, perl = TRUE),
            # regla:voz-vacia-v1: mensaje de voz sin identificar, sin cifras,
            # sin núcleo (la consulta ya excluye lo contrastado o verificado)
            voz_sin_id = libre & is.na(a$quien_ente_id) &
                (is.na(a$cifras) | !nzchar(a$cifras)) &
                (is.na(a$nucleo) | !nzchar(a$nucleo)),
            # preguntas, hipótesis, anécdotas, horas, edades, teléfonos,
            # anuncios sueltos y deporte de un término
            # (modelo/afirmaciones/irrelevante.csv; las mismas reglas excluyen
            # textos de la API, procesos/30_analizar/api_clasificar.py).
            # Solo frases de 70 palabras o menos (en las largas la cifra puede
            # ser de otra frase).
            irrelevante_csv = {
                m <- rep(FALSE, nrow(a))
                if (file.exists(irrelevante)) {
                    ir <- utils::read.csv(irrelevante, encoding = "UTF-8",
                        stringsAsFactors = FALSE, colClasses = "character")
                    ir <- ir[ir$activa == "1", ]
                    ir <- ir[order(as.integer(ir$orden)), ]
                    corta <- libre &
                        lengths(strsplit(trimws(a$literal), "\\s+")) <= 70
                    for (j in seq_len(nrow(ir))) {
                        # columna opcional «tipos»: por defecto solo dato;
                        # «prediccion|mensaje» para las reglas de frases
                        # vacías
                        tj <- if ("tipos" %in% names(ir) && nzchar(ir$tipos[j]))
                            strsplit(ir$tipos[j], "\\|")[[1]] else "dato"
                        h <- corta & !m & a$tipo %in% tj &
                            grepl(ir$patron[j], a$literal, ignore.case = TRUE,
                                perl = TRUE)
                        if (nzchar(ir$excepto[j])) h <- h &
                            !grepl(ir$excepto[j], a$literal, ignore.case = TRUE,
                                perl = TRUE)
                        a$detalle[h] <- ir$motivo[j]
                        m <- m | h
                    }
                }
                m
            },
            # regla:limpieza-v2: la misma cifra a ≤ 60 s en otra afirmación
            # más larga de la misma transcripción.
            # patron «fragmento»: la afirmación es solo la cifra con su unidad
            # (≤ 1 palabra más) y la otra tiene ≥ 5 palabras y ≥ 3 más que ella;
            # patron «contenida»: la otra contiene ≥ 70 % de las palabras de más
            # de 3 letras de esta (mínimo 4 palabras). Se queda la más completa.
            cifra_cercana = {
                m <- rep(FALSE, nrow(a))
                pal <- function(x)
                    regmatches(tolower(x),
                        gregexpr("[[:alnum:]áéíóúüñàèòïç·]+", tolower(x),
                            perl = TRUE))
                P <- pal(a$literal)
                nP <- lengths(P)
                ci <- tolower(trimws(a$cifras))
                tid <- sub("#.*$", "", a$origen_id)
                idx <- which(libre & !is.na(ci) & nzchar(ci) &
                    !is.na(a$t_inicio))
                for (g in split(idx, paste(tid[idx], ci[idx]))) {
                    if (length(g) < 2) next
                    for (i in g) for (j in g) {
                        if (i == j || m[i] ||
                                abs(a$t_inicio[j] - a$t_inicio[i]) > 60 ||
                                nP[j] <= nP[i]) next
                        ok <- if (r$patron[k] == "fragmento") {
                            tc <- strsplit(tolower(trimws(a$cifras[i])),
                                "[^[:alnum:]áéíóúüñ.,%]+")[[1]]
                            nP[j] >= 5 && nP[i] <= nP[j] - 3 &&
                                sum(!grepl("^[0-9.,]+$", P[[i]])) <=
                                sum(!grepl("^[0-9.,%]+$", tc)) + 1
                        } else {
                            ai <- P[[i]][nchar(P[[i]]) > 3]
                            nP[i] >= 4 && length(ai) > 0 &&
                                mean(ai %in% P[[j]]) >= 0.7
                        }
                        if (ok) { m[i] <- TRUE
                            a$detalle[i] <- paste("repite", a$id[j]) }
                    }
                }
                m
            },
            palabras_max = libre &
            lengths(strsplit(trimws(a$literal), "\\s+")) <=
            as.integer(r$patron[k]),
            repeticion = {
                tid <- sub("#.*$", "", a$origen_id)
                key <- paste(tid, norm(a$literal))
                o <- order(tid, a$t_inicio, a$id)
                primero <- !duplicated(key[o])
                dup <- logical(nrow(a))
                dup[o] <- !primero
                ref <- stats::setNames(a$id[o][primero], key[o][primero])
                a$detalle[dup & libre] <- paste("repite", ref[key[dup & libre]])
                libre & dup
            },
            rep(FALSE, nrow(a)))
        a$motivo[m] <- r$motivo[k]
    }
    # una repetición exacta también puede serlo de algo ya publicado como
    # pendiente: solo cuenta entre las candidatas arriba
    d <- a[!is.na(a$motivo),
        c("id", "motivo", "detalle", "estado", "nota_contraste",
            "contrastado_por", "tipo")]
    tb <- table(d$motivo, d$tipo)
    message(sprintf(paste0("Limpieza%s: %d de %d afirmaciones de reglas pasan ",
        "a 'descartada' (%.1f %%)"), if (aplicar) "" else " (en seco)", nrow(d),
        nrow(a), 100 * nrow(d) / max(1, nrow(a))))
    print(addmargins(tb))
    if (aplicar && nrow(d)) {
        .transaccion(con, {
            hoy <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S")
            for (ch in split(seq_len(nrow(d)),
                ceiling(seq_len(nrow(d)) / 500))) {
                DBI::dbExecute(con, paste("UPDATE afirmacion
                    SET estado = 'descartada', contrastado_por = ?,
                        nota_contraste = ?
                    WHERE id = ?"),
                    params = list(rep(.LIMPIEZA_AUTOR, length(ch)),
                        paste0("Limpieza: ", d$motivo[ch],
                            if_else_na(d$detalle[ch]), " (antes: ",
                            d$estado[ch], if_else_na2(d$nota_contraste[ch]),
                            ")"), d$id[ch]))
            }
            .historial(con, "afirmacion", "lote", "limpieza",
                list(regla = .LIMPIEZA_AUTOR, descartadas = nrow(d),
                    fecha = hoy, autor = "asistente:claude"))
        })
    }
    invisible(d)
}
if_else_na <- function(x) ifelse(is.na(x), "", paste0(" · ", x))
if_else_na2 <- function(x)
    ifelse(is.na(x) | !nzchar(x), "", paste0("; ", substr(x, 1, 120)))

#' Deshacer la limpieza: vuelve a pendiente lo descartado por regla:limpieza-v1
#' (el triaje lo reasigna después)
#' @export
afirmaciones_limpiar_deshacer <- function(con) {
    n <- DBI::dbExecute(con, "UPDATE afirmacion
        SET estado = 'pendiente', contrastado_por = NULL, nota_contraste = NULL
        WHERE estado = 'descartada' AND contrastado_por = ?",
        params = list(.LIMPIEZA_AUTOR))
    message("Limpieza deshecha: ", n,
        paste0(" afirmaciones vuelven a pendiente (lanza ",
            "afirmaciones_triaje() para recuperar el motivo del triaje)"))
    invisible(n)
}
