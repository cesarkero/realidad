# =============================================================================
# contraste_anuncio.R  —  Candidatas de contraste: ANUNCIADO vs VOTADO
#
# 1. Turnos del Pleno con texto oficial y una sola iniciativa.
# 2. Frases con un anuncio de voto explícito (modelo/contraste/anuncio_voto.csv)
#    que no casen con ninguna regla de bloqueo (anuncio_bloqueo.csv: negación,
#    condicional, pregunta, voto de otros, voto pasado). Si un mismo turno
#    anuncia votos distintos (p. ej. por puntos) se salta entero: es ambiguo.
#    Se guarda un anuncio por turno, el primero.
# 3. La iniciativa se enlaza con sus votaciones por el texto oficial (quitando
#    el grupo autor, que solo figura en el título de la votación, y el
#    «Votación del dictamen de…») y la fecha: el primer día con votación entre
#    la sesión y `ventana` días después. regla:anuncio-mismo-dia-v1: si esa
#    votación es el mismo día de la sesión («hoy votaremos…»)
#    no es una promesa y no se guarda (ni cumple ni incumple): hace falta una
#    votación al menos al día siguiente.
# 4. Objeto del anuncio: la iniciativa entera (conjunto) o las enmiendas a la
#    totalidad. Si la frase habla de una parte (enmiendas, puntos, «algunas»)
#    o es un debate de totalidad o de enmiendas del Senado sin decir de qué,
#    no se puede saber con qué votación compararla: queda «indeterminado».
# 5. Se compara con el voto nominal de quien habla solo en las votaciones de
#    ese objeto. Un voto distinto tampoco se da por bueno si es distinto del de
#    su propio grupo (posible error de voto) o si en el turno se habla de una
#    transaccional (el texto votado pudo cambiar).
#
# Se guardan todos los anuncios, coherentes o no: son el corpus sistemático.
# contraste_auto() convierte sin intervención humana los coherentes y los
# distintos cuya frase pasa la verificación literal automática: declaración
# de nivel 1 y relación verificada («cumplimiento» o «contradiccion») firmada
# auto:anuncio-v1, cuyo hecho es la votación oficial. El resto (mixto,
# indeterminado, sin voto, literal que no pasa) queda en el limbo con su motivo.
#
# API pública:
#   anuncio_reglas()               →  reglas de anuncio y de bloqueo
#   contraste_anunciado_votado()   →  detecta y guarda candidatas
#   contraste_auto()               →  convierte automáticamente las determinadas
#   contraste_convertir()          →  candidata → declaración + relación
#   contraste_descartar()          →  descarta una candidata
#   retirar_contraste()            →  una persona retira una relación automática
# =============================================================================

#' Leer las reglas de anuncio de voto
#'
#' @param dir Carpeta con `anuncio_voto.csv` y `anuncio_bloqueo.csv`.
#' @return Lista `voto`, `bloqueo` y `version` (sha256 corto de ambos ficheros).
#' @export
anuncio_reglas <- function(dir = "modelo/contraste") {
    # La versión incluye la del código del determinador: si cambia, las
    # pendientes se regeneran
    f <- file.path(dir, c("anuncio_voto.csv", "anuncio_bloqueo.csv"))
    leer <- function(x) utils::read.csv(x, stringsAsFactors = FALSE,
        encoding = "UTF-8")
    list(voto = leer(f[1]), bloqueo = leer(f[2]),
        version = substr(digest::digest(paste(c(.VERSION_DETERMINADOR,
            vapply(f, function(x) paste(readLines(x, warn = FALSE),
                collapse = "\n"),
            character(1))), collapse = "\n"), algo = "sha256"), 1, 12))
}

.VERSION_DETERMINADOR <- "objeto-v6"
.FIRMA_ANUNCIO <- "auto:anuncio-v1"

# Clave de enlace iniciativa ↔ votación: sin grupo autor ni «(Sr. X)» ni
# «Votación del dictamen de…», en minúsculas y sin puntuación.
.clave_iniciativa <- function(s) {
    s <-
        sub(
            paste0("^Votación (del [Dd]ictamen|de conjunto)( del texto)? ",
                "(del|de la|de los|de las|de) "), "", s)
    s <- gsub("\\s+(del|de los) (Grupos? Parlamentarios?|Gobierno)[^,]*,\\s*",
        " ", s)
    s <- gsub("\\s*\\((Sr|Sra)\\.[^)]*\\)", "", s)
    tolower(gsub("[^[:alnum:]]+", " ", trimws(s)))
}

# Clase de cada votación: conjunto (la iniciativa entera), totalidad
# (enmiendas a la totalidad), parte (enmiendas, puntos, transaccionales,
# enmiendas del Senado) u otra (avocación).
.clase_votacion <- function(v) {
    sg <- paste(ifelse(is.na(v$titulo_subgrupo), "", v$titulo_subgrupo),
        ifelse(is.na(v$texto_subgrupo), "", v$texto_subgrupo))
    ifelse(grepl("avocación", paste(v$titulo, v$texto_expediente, sg),
        ignore.case = TRUE), "otra",
    ifelse(grepl("totalidad", paste(v$titulo, v$texto_expediente, sg),
        ignore.case = TRUE), "totalidad",
    ifelse(grepl("^Enmiendas del Senado", v$titulo), "parte",
        ifelse(!nzchar(trimws(sg)) |
            grepl("conjunto|dictamen", sg, ignore.case = TRUE), "conjunto",
        "parte"))))
}

# Objeto de un anuncio: list(objeto, motivo). objeto NA = no determinable.
.objeto_anuncio <- function(frase, fase) {
    f <- tolower(frase)
    fase <- if (is.na(fase)) "" else tolower(fase)
    if (grepl("totalidad|devoluci[óo]n", f)) {
        if (grepl("\\b(iniciativa|ley|proyecto|proposición|texto|reforma)\\b",
            sub(".*totalidad", "", f), perl = TRUE) ||
            grepl("\\b(iniciativa|ley|proyecto|proposición|reforma)\\b",
                sub("enmiendas? a la totalidad.*", "", f), perl = TRUE))
            return(list(objeto = NA_character_,
                motivo = paste0("el anuncio nombra la iniciativa y las ",
                    "enmiendas a la totalidad: no se sabe a cuál se refiere")))
        return(list(objeto = "totalidad", motivo = NA_character_))
    }
    if (
        grepl(
            paste0("\\b(enmiendas?|emendas?|esmenes|esmena|transaccional\\w*|",
                    "puntos?|apartados?|propuestas de resolución|algun[oa]s|",
                    "aquell[oa]s|unas|otras|el resto|la mayor parte|la ",
                    "mayoría de)\\b"), f, perl = TRUE))
        return(list(objeto = NA_character_,
            motivo = paste0("el anuncio se refiere a una parte (enmiendas, ",
                "puntos…), no a la iniciativa entera")))
    if (grepl("totalidad", fase))
        return(list(objeto = NA_character_,
            motivo = paste0("en un debate de totalidad se votan las enmiendas ",
                "a la totalidad y el anuncio no lo dice")))
    if (grepl("senado", fase))
        return(list(objeto = NA_character_,
            motivo = paste0("se votan las enmiendas del Senado y el anuncio ",
                "no dice cuáles")))
    list(objeto = "conjunto", motivo = NA_character_)
}

# El turno habla de la iniciativa: comparte al menos una raíz distintiva
# (las 6 primeras letras de una palabra de 6 o más, sin las de trámite) con
# su título. Los turnos de menos de 800 caracteres (solo el anuncio) no se
# juzgan. El enlace turno ↔ iniciativa del Congreso a veces está cruzado.
.PALABRAS_TRAMITE <- c("proposición", "proyecto", "gobierno", "instar", "insta",
    "medidas", "grupo", "parlamentario",
    "realizar", "desarrollo", "relativa", "relativo", "sobre", "mediante",
    "modificación",
    "reforma", "orgánica", "general", "españa", "español", "española",
    "nacional", "estado",
    "congreso", "diputados", "socialista", "popular", "plurinacional",
    "republicano", "conjunto",
    "política", "políticas", "decreto", "sistema", "integral", "urgente",
    "urgentes", "interpelación",
    "consecuencia", "adoptan", "establece", "aprueba", "diciembre", "noviembre",
    "octubre",
    "septiembre", "agosto", "julio", "junio", "mayo", "abril", "marzo",
    "febrero", "enero")
.tema_ok <- function(texto, titulo) {
    if (nchar(texto) < 800) return(TRUE)
    p <- unique(tolower(regmatches(titulo,
        gregexpr("[[:alpha:]]{6,}", titulo))[[1]]))
    p <- unique(substr(setdiff(p, .PALABRAS_TRAMITE), 1, 6))
    if (!length(p)) return(TRUE)
    t <- tolower(texto)
    any(vapply(p, function(w) grepl(w, t, fixed = TRUE), logical(1)))
}

# Anuncios de un texto: data.frame frase, regla, voto (sin las bloqueadas).
.anuncios <- function(texto, reglas) {
    fr <- unique(.frases(gsub("\\s+", " ", texto)))
    fr <- fr[grepl("vot|absten", fr, ignore.case = TRUE)]
    out <- list()
    for (f in fr) {
        hit <- vapply(reglas$voto$patron,
            function(p) grepl(paste0("(?i)", p), f, perl = TRUE), logical(1))
        if (!any(hit)) next
        votos <- unique(reglas$voto$voto[hit])
        if (length(votos) != 1) next
        if (any(vapply(reglas$bloqueo$patron,
            function(p) grepl(paste0("(?i)", p), f, perl = TRUE),
            logical(1)))) next
        out[[length(out) + 1]] <- data.frame(frase = f,
            regla = reglas$voto$id[which(hit)[1]], voto = votos)
    }
    do.call(rbind, out)
}

#' Detectar candidatas «anunciado vs votado»
#'
#' Idempotente: las frases ya guardadas no se duplican. Las candidatas aún
#' pendientes de una versión anterior de las reglas se borran y se vuelven a
#' detectar; las convertidas o descartadas se conservan.
#'
#' @param ventana Días tras la sesión en que se busca la votación.
#' @param nucleos Núcleos para trocear los turnos en frases.
#' @return data.frame resumen por resultado (invisible) y mensaje.
#' @export
contraste_anunciado_votado <- function(con, reglas = anuncio_reglas(),
    ventana = 10,
    nucleos = max(1L,
        parallel::detectCores() - 4L)) {
    q <- function(sql, ...) DBI::dbGetQuery(con, sql, ...)
    x <- q(paste0(
        "SELECT x.id, x.hablante_id, x.sesion, x.texto, ii.num_expediente, ",
        "ii.fase, ii.objeto_iniciativa
            FROM intervencion x JOIN intervencion_iniciativa ii ON ",
        "ii.intervencion_id = x.id
            WHERE x.organo = 'Pleno' AND x.texto IS NOT NULL AND ",
        "x.hablante_id IS NOT NULL
              AND (SELECT COUNT(*) FROM intervencion_iniciativa i2 WHERE ",
        "i2.intervencion_id = x.id) = 1
              AND (x.texto LIKE '%votar%' OR x.texto LIKE '%voto%' OR x.texto ",
        "LIKE '%absten%')"))
    vt <-
        q(
            paste0("SELECT id, fecha, titulo, texto_expediente, ",
                "titulo_subgrupo, texto_subgrupo FROM votacion"))
    vt$k <- .clave_iniciativa(vt$texto_expediente)
    vt$clase <- .clase_votacion(vt)
    n_viejas <- DBI::dbExecute(con,
        paste0("DELETE FROM contraste_candidato WHERE estado = 'pendiente' ",
            "AND version_reglas <> ?"),
        params = list(reglas$version))
    if (n_viejas) message(n_viejas,
        " candidatas pendientes de reglas anteriores, regeneradas")
    ya <-
        q(
            paste0("SELECT intervencion_id || '|' || frase AS k FROM ",
                "contraste_candidato"))$k

    # Filtro vectorizado: solo los turnos donde casa algún patrón de anuncio;
    # el troceo en frases, en paralelo
    hay <- Reduce(`|`,
        lapply(reglas$voto$patron,
            function(p) grepl(paste0("(?i)", p), x$texto, perl = TRUE)))
    x <- x[hay, ]
    anuncios <- parallel::mclapply(x$texto, .anuncios, reglas = reglas,
        mc.cores = nucleos)

    filas <- list()
    n_ambiguos <- 0L
    n_sin_votacion <- 0L
    n_mismo_dia <- 0L
    for (i in seq_len(nrow(x))) {
        a <- anuncios[[i]]
        if (is.null(a)) next
        if (length(unique(a$voto)) > 1) { n_ambiguos <- n_ambiguos + 1L
            next }
        # un anuncio por turno (el Diario repite traducciones): la unidad es el
        # turno
        a <- a[1, ]
        dias <- as.numeric(as.Date(vt$fecha) - as.Date(x$sesion[i]))
        v <- vt[vt$k == .clave_iniciativa(x$objeto_iniciativa[i]) & dias >= 0 &
            dias <= ventana, ]
        if (!nrow(v)) { n_sin_votacion <- n_sin_votacion + 1L
            next }
        v <- v[v$fecha == min(v$fecha), ]
        # regla:anuncio-mismo-dia-v1: el anuncio de una votación del mismo día
        # no es una promesa
        if (as.Date(v$fecha[1]) <=
            as.Date(x$sesion[i])) { n_mismo_dia <- n_mismo_dia + 1L
            next }
        ob <- .objeto_anuncio(a$frase, x$fase[i])
        motivo <- ob$motivo
        if (is.na(motivo) && !.tema_ok(x$texto[i], x$objeto_iniciativa[i]))
            motivo <-
                paste0("el turno no habla de la iniciativa a la que el ",
                    "Congreso lo asocia (enlace dudoso)")
        if (!is.na(ob$objeto)) {
            if (any(v$clase == ob$objeto)) v <- v[v$clase == ob$objeto, ]
            else motivo <- sprintf("no hay votación de %s ese día",
                if (ob$objeto ==
                    "conjunto") "la iniciativa entera" else
                    "enmiendas a la totalidad")
        }
        # La posición del grupo, en consulta aparte: unida con JOIN, SQLite
        # agrupa la tabla de votos entera en cada turno
        vo <- q(sprintf(
            paste0("SELECT votacion_id, voto, grupo FROM voto WHERE ente_id = ",
                "? AND votacion_id IN (%s)"),
            .lista_sql(v$id)), params = list(x$hablante_id[i]))
        pg <- q(sprintf(
            paste0("SELECT votacion_id, grupo, posicion FROM v_posicion_grupo ",
                "WHERE votacion_id IN (%s)"),
            .lista_sql(v$id)))
        vo$posicion <- pg$posicion[match(paste(vo$votacion_id, vo$grupo),
            paste(pg$votacion_id, pg$grupo))]
        vo <- vo[match(v$id, vo$votacion_id), ]
        votos <- ifelse(is.na(vo$voto), "sin dato", vo$voto)
        validos <- votos[votos %in% c("Sí", "No", "Abstención")]
        pos <- vo$posicion[votos %in% c("Sí", "No", "Abstención")]
        for (j in seq_len(nrow(a))) {
            if (paste(x$id[i], a$frase[j], sep = "|") %in% ya) next
            res <- if (!is.na(motivo)) "indeterminado"
            else if (!length(validos)) "sin_voto"
            else if (all(validos == a$voto[j])) "coherente"
            else if (all(validos != a$voto[j]) &&
                length(unique(validos)) == 1) "distinto"
            else "mixto"
            if (res == "sin_voto") motivo <- "no consta su voto"
            if (res == "mixto") motivo <-
                "votos distintos en las votaciones del mismo objeto"
            if (res == "distinto") {
                if (any(!is.na(pos) & nzchar(pos) & pos != validos)) {
                    res <- "indeterminado"
                    motivo <-
                        paste0("votó distinto que su propio grupo: puede ser ",
                            "un error de voto")
                } else if (grepl("transaccional|autoenmienda|in voce",
                    x$texto[i], ignore.case = TRUE)) {
                    res <- "indeterminado"
                    motivo <-
                        paste0("en el turno se habla de una transaccional: el ",
                            "texto votado pudo cambiar")
                }
            }
            filas[[length(filas) + 1]] <- data.frame(
                id = nuevo_id("cco"), tipo = "anunciado_votado",
                intervencion_id = x$id[i], hablante_id = x$hablante_id[i],
                num_expediente = x$num_expediente[i], fase = x$fase[i],
                frase = a$frase[j], regla = a$regla[j], anunciado = a$voto[j],
                objeto = ob$objeto, votacion_ids = paste(v$id, collapse = ";"),
                votos = paste(votos, collapse = ";"),
                posiciones_grupo = paste(ifelse(is.na(vo$posicion), "",
                    vo$posicion), collapse = ";"),
                resultado = res, motivo = motivo,
                version_reglas = reglas$version, estado = "pendiente",
                creado_en = .ahora())
        }
    }
    nuevas <- do.call(rbind, filas)
    if (!is.null(nuevas)) .transaccion(con, {
        DBI::dbAppendTable(con, "contraste_candidato", nuevas)
        .historial(con, "contraste_candidato", reglas$version, "deteccion",
            list(nuevas = nrow(nuevas), turnos_ambiguos = n_ambiguos,
                sin_votacion = n_sin_votacion, mismo_dia = n_mismo_dia))
    })
    message(sprintf(
        paste0("Anunciado vs votado: %d nuevas · %d turnos ambiguos saltados ",
            "· %d sin votación enlazada · %d de votación el mismo día (no son ",
            "promesa)"),
        if (is.null(nuevas)) 0L else nrow(nuevas), n_ambiguos, n_sin_votacion,
        n_mismo_dia))
    invisible(q(
        paste0("SELECT resultado, COUNT(*) AS n FROM contraste_candidato ",
            "GROUP BY resultado")))
}

#' Convertir una candidata en declaración y relación
#'
#' La declaración es la frase literal del anuncio, creada con
#' [declaracion_desde_intervencion()] (verificación literal automática si
#' pasa). Si el resultado es `coherente` se crea una relación `cumplimiento`;
#' si es `distinto`, una `contradiccion`. El hecho es la votación oficial y la
#' descripción sale de una plantilla fija. La relación queda candidata: la
#' verifica una persona o [contraste_auto()].
#' @param min_palabras Longitud mínima de la frase para la verificación
#'   literal automática (ver [comprobar_contexto()]).
#' @export
contraste_convertir <- function(con, id, verificador = usuario_actual(),
    min_palabras = 8) {
    cc <- DBI::dbGetQuery(con, "SELECT * FROM contraste_candidato WHERE id = ?",
        params = list(id))
    if (nrow(cc) != 1 ||
        cc$estado != "pendiente") stop("No hay candidata pendiente con id ", id)
    dec <- declaracion_desde_intervencion(con, cc$intervencion_id, cc$frase,
        min_palabras = min_palabras)
    rel <- NA_character_
    if (cc$resultado %in% c("coherente", "distinto")) {
        v1 <- strsplit(cc$votacion_ids, ";")[[1]][1]
        v <- DBI::dbGetQuery(con,
            paste0("SELECT fuente_id, sesion, numero, fecha FROM votacion ",
                "WHERE id = ?"), params = list(v1))
        votos <- unique(strsplit(cc$votos, ";")[[1]])
        rel <- alta_relacion(con,
            if (cc$resultado ==
                "coherente") "cumplimiento" else "contradiccion", dec,
            sprintf(
                paste0("Anuncia «%s» en el debate (%s); en la votación %s/%s ",
                    "del %s su voto fue «%s»."),
                cc$anunciado, cc$num_expediente, v$sesion, v$numero, v$fecha,
                paste(votos[votos %in% c("Sí", "No", "Abstención")],
                    collapse = "», «")),
            fuente_hecho_id = v$fuente_id)
    }
    DBI::dbExecute(con,
        paste0("UPDATE contraste_candidato SET estado = 'convertida', ",
            "declaracion_id = ?, relacion_id = ?,
                         revisado_por = ?, revisado_en = ? WHERE id = ?"),
        params = list(dec, rel, verificador, .ahora(), id))
    .historial(con, "contraste_candidato", id, "convertida",
        list(declaracion_id = dec, relacion_id = rel))
    invisible(list(declaracion = dec, relacion = rel))
}

#' Conversión automática de los anuncios determinados
#'
#' Toma las candidatas pendientes con resultado `coherente` o `distinto` y,
#' si la frase pasa la verificación literal automática (texto del PDF oficial,
#' hablante del turno, sha256 del PDF, reglas de contexto), crea la
#' declaración de nivel 1 y la relación, que queda verificada con la firma
#' `auto:anuncio-v1`. Las que no pasan siguen pendientes con el motivo.
#'
#' La frase puede ser corta («Votaremos en contra.»): su sentido lo fija la
#' regla de anuncio y el contexto se publica con ella; por eso basta con
#' `min_palabras` = 3. Se detiene si la auditoría ha suspendido lo automático.
#' @return data.frame `id`, `ok`, `motivo` (invisible).
#' @export
contraste_auto <- function(con, reglas = contexto_reglas(), min_palabras = 3) {
    if (auditoria_auto(con)$suspendida) {
        warning(
            paste0("Verificación automática suspendida por la auditoría: no ",
                "se convierte nada."))
        return(invisible(NULL))
    }
    cc <- DBI::dbGetQuery(con,
        paste0(
            "SELECT c.id, c.frase, c.hablante_id, x.hablante_id AS ",
            "hablante_turno, x.texto,
                                       x.texto_origen, x.fuente_id
                                FROM contraste_candidato c JOIN intervencion ",
            "x ON x.id = c.intervencion_id
                                WHERE c.estado = 'pendiente' AND c.resultado ",
            "IN ('coherente', 'distinto')"))
    if (!nrow(cc)) {
        message("Contraste automático: no hay candidatas pendientes")
        return(invisible(data.frame(id = character(), ok = logical(),
            motivo = character()))) }
    out <- data.frame(id = cc$id, ok = FALSE, motivo = NA_character_)
    for (i in seq_len(nrow(cc))) {
        x <- cc[i, ]
        m <- comprobar_contexto(x$texto, x$frase, reglas,
            min_palabras = min_palabras)$motivos
        if (is.na(x$texto_origen) || x$texto_origen != "pdf_oficial") m <- c(m,
            "literal: el texto no es del PDF oficial")
        if (is.na(x$hablante_turno) ||
            x$hablante_turno != x$hablante_id) m <- c(m,
            "atribucion: hablante no coincide con el turno")
        if (!.integridad_ok(con, x$fuente_id)) m <- c(m,
            "integridad: el PDF archivado no coincide con su sha256")
        if (length(m)) {
            out$motivo[i] <- paste(m, collapse = "; ")
            DBI::dbExecute(con,
                "UPDATE contraste_candidato SET motivo = ? WHERE id = ?",
                params = list(out$motivo[i], x$id))
            next
        }
        r <- contraste_convertir(con, x$id, verificador = .FIRMA_ANUNCIO,
            min_palabras = min_palabras)
        d <- DBI::dbGetQuery(con,
            "SELECT estado, comprobacion FROM declaracion WHERE id = ?",
            params = list(r$declaracion))
        if (d$estado == "verificada") {
            .cambiar_estado(con, "relacion", r$relacion, "verificada",
                .FIRMA_ANUNCIO)
            out$ok[i] <- TRUE
        } else out$motivo[i] <- d$comprobacion
    }
    message(sprintf(
        paste0("Contrastes automáticos: %d convertidos · %d siguen pendientes ",
            "por la verificación literal"),
        sum(out$ok), sum(!out$ok)))
    invisible(out)
}

#' Retirar una relación verificada automáticamente (cuenta en la auditoría)
#' @param motivo Por qué no vale (queda en el historial).
#' @export
retirar_contraste <- function(con, id, motivo, verificador = usuario_actual()) {
    .transaccion(con, {
        n <- DBI::dbExecute(con,
            paste0(
                "UPDATE relacion SET estado = 'descartada', verificado_por = ",
                "?, verificado_en = ?
                                  WHERE id = ? AND estado = 'verificada' AND ",
                "verificado_por LIKE 'auto:%'"),
            params = list(verificador, .ahora(), id))
        if (n != 1) stop("La relación ", id,
            " no es una verificación automática vigente.")
        .historial(con, "relacion", id, "retirada_auto",
            list(verificado_por = verificador, motivo = motivo))
    })
    invisible(id)
}

#' Descartar una candidata de contraste
#' @param motivo Por qué no vale (queda en el historial).
#' @export
contraste_descartar <- function(con, id, motivo,
    verificador = usuario_actual()) {
    n <- DBI::dbExecute(con,
        paste0("UPDATE contraste_candidato SET estado = 'descartada', ",
            "revisado_por = ?, revisado_en = ?
                              WHERE id = ? AND estado = 'pendiente'"),
        params = list(verificador, .ahora(), id))
    if (n != 1) stop("No hay candidata pendiente con id ", id)
    .historial(con, "contraste_candidato", id, "descartada",
        list(motivo = motivo))
    invisible(id)
}

#' Retirar los anuncios de voto del mismo día (regla:anuncio-mismo-dia-v1)
#'
#' Un anuncio hecho el mismo día de la votación («hoy votaremos en contra») no
#' es una promesa. Las candidatas ya convertidas cuya votación es de la misma
#' sesión pasan a `descartada` junto con su relación (firma de regla, sin
#' contar como error de la auditoría automática) y se desenlazan; sus datos
#' quedan en el historial. Idempotente.
#' @return data.frame de las retiradas (invisible).
#' @export
contraste_anuncio_mismo_dia <- function(con,
    firma = "regla:anuncio-mismo-dia-v1") {
    cc <- DBI::dbGetQuery(con,
        paste0(
            "SELECT c.id, c.hablante_id, c.relacion_id, c.frase, ",
            "c.votacion_ids, c.resultado, x.sesion,
        (SELECT substr(t.fecha, 1, 10) FROM votacion t WHERE t.id = ",
            "substr(c.votacion_ids, 1, instr(c.votacion_ids || ';', ';') - ",
            "1)) AS ",
            "fecha_voto
        FROM contraste_candidato c JOIN intervencion x ON x.id = ",
            "c.intervencion_id
        WHERE c.estado = 'convertida'"))
    cc <- cc[!is.na(cc$fecha_voto) &
        as.Date(cc$fecha_voto) <= as.Date(substr(cc$sesion, 1, 10)), ]
    for (i in seq_len(nrow(cc))) {
        .transaccion(con, {
            if (!is.na(cc$relacion_id[i])) .cambiar_estado(con, "relacion",
                cc$relacion_id[i], "descartada", firma)
            DBI::dbExecute(con,
                paste0(
                    "UPDATE contraste_candidato SET estado = 'descartada', ",
                    "relacion_id = NULL, revisado_por = ?, revisado_en = ?,
                                 motivo = 'anuncio de voto el mismo día de la ",
                    "votación: no es una promesa ",
                    "(regla:anuncio-mismo-dia-v1)' ",
                    "WHERE id = ?"),
                params = list(firma, .ahora(), cc$id[i]))
            .historial(con, "contraste_candidato", cc$id[i], "descartada",
                list(regla = firma, relacion_id = cc$relacion_id[i],
                    resultado = cc$resultado[i], sesion = cc$sesion[i]))
        })
    }
    message(nrow(cc),
        " anuncios convertidos del mismo día de la votación, retirados")
    invisible(cc)
}
