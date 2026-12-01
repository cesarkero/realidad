# =============================================================================
# rehacer.R  —  Volver a transcribir una fuente sin romper lo que cuelga de ella
#               (notas/experimento_asr_2026-11-10.md)
#
# Whisper con el contexto previo activado caía a veces en frases cortas sin
# puntuación y lo arrastraba el resto del audio. Corregido en
# procesos/20_transcribir/transcribir.py (condition_on_previous_text = FALSE);
# aquí se rehacen las ya transcritas.
#
# Se conserva el MISMO id de transcripción: pieza_tramo, las afirmaciones
# («<tid>#<n>-<m>»), el acervo y las fichas siguen colgando de él. Pasos:
#   1. Whisper y voces sobre el audio archivado, a archivos nuevos
#      (<audio>.<modelo>.r<AAAAMMDD>.transcripcion[.voces].json): los JSON
#      antiguos no se tocan y la base no cambia hasta tener los dos.
#   2. Copia de lo antiguo en data/medios/rehacer/<tid>/<marca>/: los JSON
#      (gzip), y en filas.rds la fila de transcripción, sus segmentos (con la
#      publicidad marcada), afirmaciones, citas al acervo, tramos y grupos.
#      Historial «rehecha» con las rutas y los sha256.
#   3. En una transacción: segmentos nuevos (ya con voces), fila de la
#      transcripción al día, fuera los tramos y las citas al acervo, y fuera
#      las afirmaciones que solo salen de reglas (pendiente / no comprobable sin
#      contraste propio). Se CONSERVAN las contrastadas (coincide, no_coincide,
#      otra_magnitud, sin_dato_oficial), las verificadas y las que contrastó
#      una persona o el asistente.
#   4. Publicidad (regla vigente), afirmaciones y citas con las reglas
#      vigentes, y las conservadas se vuelven a casar con la frase nueva (por
#      tiempo ±90 s, palabras en común y sus cifras). Si casan, toman la
#      posición nueva (y el literal nuevo, salvo las verificadas por una
#      persona) y su gemela regenerada se quita. Si no casan, se quedan con su
#      literal y una nota «transcripción rehecha el …». Nunca se borran.
#   5. Tramos de los cortes de esa emisión, otra vez (cortes_localizar()).
# Reanudable: si se corta entre 3 y 5, transcripcion_rehacer_terminar() acaba.
# Deshacer: transcripcion_rehacer_deshacer(con, tid).
# Todo sigue siendo candidato.
# =============================================================================

.REHACER_DIR <- "data/medios/rehacer"
.REHACER_CONSERVAR <- "(estado IN ('coincide', 'no_coincide', 'otra_magnitud',
        'sin_dato_oficial') OR verificado_por IS NOT NULL OR (contrastado_por
        IS NOT NULL AND contrastado_por NOT LIKE 'regla:%'))"

# Porcentaje de texto sin puntuar (métrica del experimento del 2026-11-10):
# palabras en turnos de voz de 40 palabras o más con menos de 3 signos (. , ? !)
# por cada 100 palabras, sobre el total, sin la publicidad marcada
.rehacer_sin_puntuar <- function(con, tid) {
    s <- DBI::dbGetQuery(con, "SELECT hablante_local h, texto, excluido
        FROM transcripcion_segmento
        WHERE transcripcion_id = ?
        ORDER BY n", params = list(tid))
    if (!nrow(s)) return(NA_real_)
    h <- ifelse(!is.na(s$excluido), "_exc", ifelse(is.na(s$h), "?", s$h))
    tu <- cumsum(c(TRUE, h[-1] != h[-length(h)]))
    x <- tapply(seq_len(nrow(s)), tu, function(k) {
        if (h[k[1]] == "_exc") return(c(0, 0))
        txt <- paste(trimws(s$texto[k]), collapse = " ")
        w <- length(strsplit(trimws(txt), "\\s+")[[1]])
        g <- lengths(regmatches(txt, gregexpr("[.,?!]", txt)))
        c(w, if (w >= 40 && 100 * g / w < 3) w else 0)
    })
    m <- do.call(rbind, x)
    round(100 * sum(m[, 2]) / max(1, sum(m[, 1])), 1)
}

.rehacer_palabras <- function(x) {
    x <- stringi::stri_trans_general(tolower(x), "Latin-ASCII")
    lapply(regmatches(x, gregexpr("[a-z0-9]{3,}", x)), unique)
}
.rehacer_numeros <- function(x) {
    lapply(regmatches(x, gregexpr("\\d[\\d.,]*", x, perl = TRUE)),
           function(v) unique(gsub("[.,]", "", v)))
}

#' Volver a transcribir una fuente ya transcrita, conservando lo contrastado
#'
#' @param fuente_id Fuente con una (y solo una) transcripción.
#' @param fecha Fecha que va en la nota de las afirmaciones que no casan.
#' @param forzar Rehacer aunque el JSON ya diga
#' `condition_on_previous_text = FALSE`.
#' @param previo Whisper y voces ya lanzados en segundo plano con
#' [.rehacer_gpu_lanzar()]
#'   (procesos/20_transcribir/rehacer_asr.R los adelanta mientras se posprocesa
#'   la fuente anterior).
#' @return Lista con las cifras de antes y después (invisible).
#' @export
transcripcion_rehacer <- function(con, fuente_id, fecha = format(Sys.Date()),
                                  dir = .REHACER_DIR, forzar = FALSE,
                                  previo = NULL,
                                  motivo = paste0("condition_on_previous_text=",
                                                  "FALSE (notas/experimento_as",
                                                  "r_2026-11-10.md)")) {
    t <- DBI::dbGetQuery(con, "SELECT t.*, f.ruta_archivo
        FROM transcripcion t
        JOIN fuente f ON f.id = t.fuente_id
        WHERE t.fuente_id = ?", params = list(fuente_id))
    if (nrow(t) != 1) stop("La fuente ", fuente_id, " tiene ", nrow(t),
                           " transcripciones: se deja a mano.")
    tid <- t$id
    if (!file.exists(t$ruta_archivo)) stop("Falta el audio de ", fuente_id)
    if (!.hf_token())
        stop("Falta HF_TOKEN en .env: sin voces no se puede rehacer.")
    if (DBI::dbGetQuery(con,
                        paste0("SELECT COUNT(*) n FROM nube_lote WHERE ",
                               "fuente_id = ? AND estado = 'subida'"),
                                   params = list(fuente_id))$n)
        stop("La fuente está en un lote de la nube: se deja.")
    viejo <- if (file.exists(t$ruta_json)) jsonlite::fromJSON(t$ruta_json,
        simplifyVector = FALSE) else list()
    if (!forzar && identical(viejo$condition_on_previous_text, FALSE))
        stop("Ya transcrita sin contexto previo: ", tid)

    # 1. Whisper y voces a archivos nuevos (la GPU la fija CUDA_VISIBLE_DEVICES
    #   de quien llama)
    marca <- format(Sys.time(), "%Y%m%dT%H%M%S")
    t0 <- Sys.time()
    g <- previo %||% do.call(.rehacer_gpu_lanzar,
                             c(list(t$ruta_archivo),
                               idioma_fuente(con,
                                             fuente_id)[c("modelo", "idioma",
                                             "lenguas")]))
    g <- .rehacer_gpu_esperar(g)
    if (!identical(g$estado, 0L) ||
        !file.exists(g$voces))
        stop("Whisper o la separación de voces fallaron para ", fuente_id, " (",
             g$estado, ")")
    sal <- g$sal; voces <- g$voces
    t1 <- t2 <- Sys.time()
    j <- jsonlite::fromJSON(voces, simplifyVector = FALSE)
    sg <- j$segmentos
    if (length(sg) < 10) stop("Transcripción nueva casi vacía (", length(sg),
                              " segmentos): no se sustituye ", tid)

    # 2. Copia de lo antiguo
    antes <- list(sin_puntuar = .rehacer_sin_puntuar(con, tid),
                  afirmaciones = DBI::dbGetQuery(con,
                                                 paste0("SELECT COUNT(*) n ",
                                                        "FROM afirmacion ",
                                                        "WHERE origen_id LIKE ",
                                                        "?"),
                                                    params = list(paste0(tid,
                                                        "#%")))$n,
                  conservadas = DBI::dbGetQuery(con,
                                                paste(
                                                    paste0("SELECT COUNT(*) n ",
                                                           "FROM afirmacion ",
                                                           "WHERE origen_id ",
                                                           "LIKE ? AND"),
                                                           .REHACER_CONSERVAR),
                                                params = list(paste0(tid,
                                                    "#%")))$n,
                  segmentos = DBI::dbGetQuery(con,
                                              paste0("SELECT COUNT(*) n FROM ",
                                                     "transcripcion_segmento ",
                                                     "WHERE transcripcion_id ",
                                                     "= ?"),
                                                         params = list(tid))$n,
                  publicidad = DBI::dbGetQuery(con,
                                               paste0("SELECT COUNT(*) n FROM ",
                                                      "transcripcion_segmento ",
                                                      "WHERE transcripcion_id ",
                                                      "= ? AND excluido IS ",
                                                      "NOT NULL"),
                                                          params = list(tid))$n,
                  tramos = DBI::dbGetQuery(con,
                                           paste0("SELECT COUNT(*) n FROM ",
                                                  "pieza_tramo WHERE ",
                                                  "transcripcion_id = ?"),
                                                      params = list(tid))$n)
    d <- file.path(dir, tid, marca)
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
    base_json <- sub("\\.voces\\.json$", ".json", t$ruta_json)
    copias <- character(0)
    for (f in unique(c(t$ruta_json, base_json))) if (file.exists(f)) {
        dst <- file.path(d, paste0(basename(f), ".gz"))
        zz <- gzfile(dst, "wb"); writeBin(readBin(f, "raw", file.size(f)), zz)
        close(zz)
        copias <- c(copias, normalizePath(dst))
    }
    pat <- paste0(tid, "#%")
    filas <- list(
        transcripcion = DBI::dbGetQuery(con,
                                        paste0("SELECT * FROM transcripcion ",
                                               "WHERE id = ?"),
                                                   params = list(tid)),
        segmentos = DBI::dbGetQuery(con,
                                    paste0("SELECT * FROM transcripcion_segmen",
                                           "to WHERE transcripcion_id = ? ",
                                           "ORDER BY n"), params = list(tid)),
        afirmaciones = DBI::dbGetQuery(con,
                                       paste0("SELECT * FROM afirmacion WHERE ",
                                              "origen_id LIKE ?"),
                                                  params = list(pat)),
        grupos = DBI::dbGetQuery(con,
                                 paste0("SELECT g.* FROM afirmacion_grupo g ",
                                        "JOIN afirmacion a ON a.id = ",
                                        "g.afirmacion_id WHERE a.origen_id ",
                                        "LIKE ?"), params = list(pat)),
        acervo = DBI::dbGetQuery(con,
                                 paste0("SELECT * FROM acervo_cita WHERE ",
                                        "origen_id LIKE ?"),
                                            params = list(pat)),
        tramos = DBI::dbGetQuery(con,
                                 paste0("SELECT * FROM pieza_tramo WHERE ",
                                        "transcripcion_id = ?"),
                                            params = list(tid)),
        analizada = DBI::dbGetQuery(con,
                                    paste0("SELECT * FROM historial WHERE ",
                                           "tabla = 'transcripcion' AND ",
                                           "registro_id = ? AND accion = ",
                                           "'hechos_analizada'"),
                                               params = list(tid)))
    saveRDS(filas, file.path(d, "filas.rds"))
    if (nrow(filas$segmentos) != antes$segmentos)
        stop("La copia de los segmentos no cuadra: no se sustituye ", tid)

    # 3. Sustitución en una transacción
    .transaccion(con, {
        DBI::dbExecute(con,
                       paste0("DELETE FROM transcripcion_segmento WHERE ",
                              "transcripcion_id = ?"), params = list(tid))
        DBI::dbAppendTable(con, "transcripcion_segmento", data.frame(
            transcripcion_id = tid, n = seq_along(sg),
            t_inicio = vapply(sg, function(s) s$inicio, 0),
                t_fin = vapply(sg, function(s) s$fin, 0),
            texto = vapply(sg, function(s) s$texto, ""),
            hablante_local = vapply(sg,
                                    function(s) s$hablante %||% NA_character_,
                                    ""),
            prob_media = vapply(sg, function(s) s$prob_media, 0),
                excluido = NA_character_))
        DBI::dbExecute(con, "UPDATE transcripcion
            SET modelo = ?, herramienta = ?, idioma = ?, diarizada = 1,
                ruta_json = ?, sha256_json = ?, duracion_s = ?
            WHERE id = ?",
                       params = list(j$modelo, j$herramienta, j$idioma,
                                     normalizePath(voces),
                                     digest::digest(file = voces,
                                                    algo = "sha256"),
                                                    j$duracion_s, tid))
        DBI::dbExecute(con,
                       "DELETE FROM pieza_tramo WHERE transcripcion_id = ?",
                       params = list(tid))
        DBI::dbExecute(con, "DELETE FROM acervo_cita WHERE origen_id LIKE ?",
                       params = list(pat))
        quitar <- DBI::dbGetQuery(con,
                                  paste(paste0("SELECT id FROM afirmacion ",
                                           "WHERE origen_id LIKE ? AND NOT"),
                                               .REHACER_CONSERVAR),
                                               params = list(pat))$id
        if (length(quitar)) {
            DBI::dbExecute(con,
                           sprintf(paste0("DELETE FROM afirmacion_grupo WHERE ",
                                          "afirmacion_id IN (%s)"),
                                              .lista_sql(quitar)))
            DBI::dbExecute(con,
                           sprintf("DELETE FROM afirmacion WHERE id IN (%s)",
                                   .lista_sql(quitar)))
        }
        .historial(con, "transcripcion", tid, "rehecha", list(
            fecha = fecha, copia = normalizePath(d),
                json_anterior = t$ruta_json, sha256_anterior = t$sha256_json,
            modelo_anterior = t$modelo, json_nuevo = normalizePath(voces),
                copias_json = copias,
            motivo = motivo, idioma = j$idioma, idiomas = j$idiomas,
            antes = antes, afirmaciones_quitadas = length(quitar),
                autor = "asistente:claude",
            segundos = list(gpu = g$segundos,
                            espera = round(as.numeric(difftime(t1, t0,
                            units = "secs"))), adelantado = !is.null(previo))))
    })
    despues <- transcripcion_rehacer_terminar(con, tid, fecha)
    r <- list(transcripcion_id = tid, fuente_id = fuente_id, antes = antes,
              despues = despues, copia = d,
        segundos = round(as.numeric(difftime(Sys.time(), t0, units = "secs"))),
            audio_min = round((j$duracion_s %||% 0) / 60, 1))
    message(sprintf(paste0("Rehecha %s (%s, %.0f min de audio en %.0f s): sin ",
                           "puntuar %.1f %% → %.1f %% · afirmaciones %d → %d ",
                           "· conservadas %d (casadas %d) · publicidad %d → ",
                           "%d segmentos · tramos %d → %d"),
                    tid, fuente_id, r$audio_min, r$segundos, antes$sin_puntuar,
                        despues$sin_puntuar, antes$afirmaciones,
                        despues$afirmaciones,
                    antes$conservadas, despues$casadas, antes$publicidad,
                        despues$publicidad, antes$tramos, despues$tramos))
    invisible(r)
}

# Whisper + voces en segundo plano (un proceso bash: transcribir.py y
# diarizar.py seguidos). Al acabar escribe <voces>.fin con el código de salida y
# los segundos. La GPU, la de CUDA_VISIBLE_DEVICES en el momento de lanzar.
# Modelo y lengua: los de la fuente (idioma_fuente()); por defecto,
# large-v3-turbo y «es» como siempre.
.rehacer_gpu_lanzar <- function(ruta_audio, modelo = "large-v3-turbo",
                                idioma = "es", lenguas = "") {
    sal <- sub("\\.[^.]+$",
               sprintf(".%s.r%s.transcripcion.json",
                       gsub("[^A-Za-z0-9.-]", "_", modelo),
                       format(Sys.Date(), "%Y%m%d")), ruta_audio)
    voces <- sub("\\.json$", ".voces.json", sal); fin <- paste0(voces, ".fin")
    unlink(c(fin, voces))
    py <- shQuote(.venv_bin("python"))
    cmd <-
        sprintf(paste0("t0=$(date +%%s); %s -I %s %s %s --modelo %s --idioma ",
                       "%s%s && %s -I %s %s %s %s; e=$?; echo \"$e $(( $(date ",
                       "+%%s) - t0 ))\" > %s.tmp && mv %s.tmp %s"),
                   py,
                       shQuote(file.path(.raiz(), "procesos", "20_transcribir",
                                         "transcribir.py")),
                                         shQuote(ruta_audio), shQuote(sal),
                                         shQuote(modelo), shQuote(idioma),
                   if (idioma == "auto" && nzchar(lenguas)) paste(" --lenguas",
                       shQuote(lenguas)) else "",
                   py,
                       shQuote(file.path(.raiz(), "procesos", "20_transcribir",
                                         "diarizar.py")), shQuote(ruta_audio),
                                         shQuote(sal), shQuote(voces),
                   shQuote(fin), shQuote(fin), shQuote(fin))
    system2("bash", c("-c", shQuote(cmd)), wait = FALSE, stdout = FALSE,
            stderr = FALSE)
    list(audio = ruta_audio, sal = sal, voces = voces, fin = fin,
         desde = Sys.time())
}
.rehacer_gpu_esperar <- function(g, max_h = 6) {
    while (!file.exists(g$fin)) {
        if (difftime(Sys.time(), g$desde,
                     units = "hours") > max_h) { g$estado <- NA_integer_
                                                 return(g) }
        Sys.sleep(5)
    }
    x <- scan(g$fin, quiet = TRUE)
    g$estado <- as.integer(x[1]); g$segundos <- x[2]
    g
}
# ¿Se puede rehacer? Devuelve la ruta del audio o un error (lo mismo que
# comprueba transcripcion_rehacer())
.rehacer_apto <- function(con, fuente_id, forzar = FALSE) {
    t <- DBI::dbGetQuery(con, "SELECT t.ruta_json, f.ruta_archivo
        FROM transcripcion t
        JOIN fuente f ON f.id = t.fuente_id
        WHERE t.fuente_id = ?", params = list(fuente_id))
    if (nrow(t) != 1) stop(nrow(t), " transcripciones")
    if (!file.exists(t$ruta_archivo)) stop("falta el audio")
    if (!forzar && file.exists(t$ruta_json) &&
        grepl('"condition_on_previous_text": false',
              readChar(t$ruta_json, 400, useBytes = TRUE), fixed = TRUE))
        stop("ya transcrita sin contexto previo")
    t$ruta_archivo
}

#' Acabar una transcripción rehecha (pasos 4 y 5), también si se cortó
#'
#' Publicidad, afirmaciones y citas con las reglas vigentes, casar las
#' conservadas y volver a localizar los cortes. Se puede repetir.
#' @export
transcripcion_rehacer_terminar <- function(con, tid,
                                           fecha = format(Sys.Date())) {
    pat <- paste0(tid, "#%")
    tipo <- DBI::dbGetQuery(con, "SELECT p.tipo_pieza, substr(p.publicado_en,
            1, 10) dia
        FROM transcripcion t
        JOIN pieza p ON p.fuente_id = t.fuente_id
        WHERE t.id = ?", params = list(tid))
    transcripcion_publicidad(con, tid)
    casadas <- 0L; sueltas <- 0L
    # lista pública modelo/hechos/tipos_analizados.csv
    if (nrow(tipo) && tipo$tipo_pieza[1] %in% hechos_tipos_analizados()) {
        # lo mismo que hechos_procesar_nuevas() para una transcripción
        h <- DBI::dbGetQuery(con, "SELECT hablante_local h
            FROM transcripcion_segmento
            WHERE transcripcion_id = ? AND hablante_local IS NOT NULL
            GROUP BY 1
            ORDER BY MIN(t_inicio)",
                             params = list(tid))$h
        vz <- stats::setNames(lapply(seq_along(h),
                                     function(k) list(literal = paste("voz",
                                     k))), h)
        tx <- acervo_textos_transcripcion(con, tid, vz)
        acervo_detectar(con, tx, acervo_reglas())
        afirmaciones_detectar(con, tx, afirmacion_reglas())
        cs <- .rehacer_casar(con, tid, .en_frases(tx), fecha)
        casadas <- cs[1]; sueltas <- cs[2]
        .historial(con, "transcripcion", tid, "hechos_analizada",
                   list(version = .ACERVO_REGLAS, rehecha = fecha))
    }
    # tramos de los cortes de ese día (los de esta emisión se quitaron al
    # sustituir) isTRUE: piezas sin tipo (NULL) daban «valor ausente donde
    # TRUE/FALSE es necesario»
    if (nrow(tipo) && isTRUE(tipo$tipo_pieza[1] == "programa") &&
        !is.na(tipo$dia[1]))
        tryCatch(cortes_localizar(con, desde = tipo$dia[1],
                                  hasta = format(as.Date(tipo$dia[1]) + 2)),
                 error = function(e) message("Cortes: ", conditionMessage(e)))
    d <- list(sin_puntuar = .rehacer_sin_puntuar(con, tid),
              afirmaciones = DBI::dbGetQuery(con,
                                             paste0("SELECT COUNT(*) n FROM ",
                                                    "afirmacion WHERE ",
                                                    "origen_id LIKE ?"),
                                                        params = list(pat))$n,
              conservadas = DBI::dbGetQuery(con,
                                            paste(
                                                paste0("SELECT COUNT(*) n ",
                                                       "FROM afirmacion WHERE ",
                                                       "origen_id LIKE ? AND"),
                                                           .REHACER_CONSERVAR),
                                            params = list(pat))$n,
              casadas = casadas, sin_casar = sueltas,
              segmentos = DBI::dbGetQuery(con,
                                          paste0("SELECT COUNT(*) n FROM ",
                                                 "transcripcion_segmento ",
                                                 "WHERE transcripcion_id = ?"),
                                                     params = list(tid))$n,
              publicidad = DBI::dbGetQuery(con,
                                           paste0("SELECT COUNT(*) n FROM ",
                                                  "transcripcion_segmento ",
                                                  "WHERE transcripcion_id = ? ",
                                                  "AND excluido IS NOT NULL"),
                                                      params = list(tid))$n,
              tramos = DBI::dbGetQuery(con,
                                       paste0("SELECT COUNT(*) n FROM ",
                                              "pieza_tramo WHERE ",
                                              "transcripcion_id = ?"),
                                                  params = list(tid))$n)
    .historial(con, "transcripcion", tid, "rehecha_fin",
               c(list(fecha = fecha), d))
    d
}

# Casar las afirmaciones conservadas (aún con el origen antiguo) con las frases
# nuevas. Devuelve c(casadas, sin casar).
.rehacer_casar <- function(con, tid, fr, fecha) {
    pat <- paste0(tid, "#%")
    # conservadas cuyo origen aún no apunta a la transcripción nueva: las que no
    # tienen historial «rehecha_casada» de esta pasada
    a <- DBI::dbGetQuery(con, paste(
        "SELECT a.* FROM afirmacion a WHERE a.origen_id LIKE ? AND",
        .REHACER_CONSERVAR,
        "
        AND a.origen_id NOT LIKE '%#rehecha:%' AND NOT EXISTS (SELECT 1 FROM
            historial h WHERE h.tabla = 'afirmacion' AND h.registro_id = a.id
            AND h.accion IN ('rehecha_casada', 'rehecha_sin_casar') AND
            h.momento >= (SELECT MAX(momento) FROM historial WHERE tabla =
            'transcripcion' AND registro_id = ? AND accion = 'rehecha'))"),
                         params = list(pat, tid))
    if (!nrow(a) || !nrow(fr)) return(c(0L, nrow(a)))
    wf <- .rehacer_palabras(fr$texto); nf <- .rehacer_numeros(fr$texto)
    wa <- .rehacer_palabras(a$literal); na <- .rehacer_numeros(a$literal)
    usadas <- character(0); cas <- 0L; sue <- 0L
    for (i in seq_len(nrow(a))) {
        cerca <- which(abs(fr$t_inicio - ifelse(is.na(a$t_inicio[i]), -1e9,
                                                a$t_inicio[i])) <= 90 &
                       !fr$origen_id %in% usadas)
        mejor <- NA_integer_; pm <- 0
        for (k in cerca) {
            comun <- length(intersect(wf[[k]], wa[[i]]))
            p <- max(comun / max(1, length(wf[[k]])) * (length(wf[[k]]) >= 5),
                     comun / max(1, length(wa[[i]])))
            # las cifras del dato tienen que estar
            if (length(na[[i]]) && !length(intersect(na[[i]], nf[[k]]))) p <- 0
            # a igualdad, la más cercana
            p <- p - abs(fr$t_inicio[k] - a$t_inicio[i]) / 9000
            if (p > pm) { pm <- p; mejor <- k }
        }
        .transaccion(con, if (!is.na(mejor) && pm >= 0.7) {
            k <- mejor; usadas <- c(usadas, fr$origen_id[k])
            gem <- DBI::dbGetQuery(con,
                                   paste0("SELECT id FROM afirmacion WHERE ",
                                          "origen_id = ? AND id <> ?"),
                                              params = list(fr$origen_id[k],
                                              a$id[i]))$id
            if (length(gem)) {
                DBI::dbExecute(con,
                               sprintf(paste0("DELETE FROM afirmacion_grupo ",
                                              "WHERE afirmacion_id IN (%s)"),
                                                  .lista_sql(gem)))
                DBI::dbExecute(con,
                               sprintf(paste0("DELETE FROM afirmacion WHERE ",
                                              "id IN (%s)"), .lista_sql(gem)))
            }
            # el literal verificado por una persona no se cambia; el resto toma
            # la frase nueva
            lit <- if (!is.na(a$verificado_por[i]))
                a$literal[i] else fr$texto[k]
            DBI::dbExecute(con,
                           paste0("UPDATE afirmacion SET origen_id = ?, ",
                                  "t_inicio = ?, quien_literal = ?, literal = ",
                                  "? WHERE id = ?"),
                           params = list(fr$origen_id[k], fr$t_inicio[k],
                                         fr$quien_literal[k], lit, a$id[i]))
            .historial(con, "afirmacion", a$id[i], "rehecha_casada", list(
                fecha = fecha, origen_anterior = a$origen_id[i],
                    t_anterior = a$t_inicio[i], literal_anterior = a$literal[i],
                quien_anterior = a$quien_literal[i], parecido = round(pm, 3),
                    gemela_quitada = gem, autor = "asistente:claude"))
            cas <- cas + 1L
        } else {
            nota <-
                sprintf(paste0("[Transcripción rehecha el %s: esta frase no ",
                               "se ha vuelto a encontrar en la transcripción ",
                               "nueva; se conserva con el texto anterior.]"),
                                   fecha)
            DBI::dbExecute(con,
                           paste0("UPDATE afirmacion SET origen_id = ?, ",
                                  "nota_contraste = trim(COALESCE(",
                                  "nota_contraste, '') || ' ' || ?) WHERE id ",
                                  "= ?"),
                           params = list(paste0(tid, "#rehecha:",
                                                sub("^[^#]*#", "",
                                                    a$origen_id[i])), nota,
                                         a$id[i]))
            .historial(con, "afirmacion", a$id[i], "rehecha_sin_casar",
                       list(fecha = fecha, origen_anterior = a$origen_id[i],
                           parecido = round(pm, 3), autor = "asistente:claude"))
            sue <- sue + 1L
        })
    }
    c(cas, sue)
}

#' Deshacer una transcripción rehecha (vuelve a la copia guardada)
#'
#' Restaura la fila de la transcripción, sus segmentos (con su publicidad),
#' tramos, citas al acervo y afirmaciones tal como estaban. Las afirmaciones
#' conservadas vuelven a su posición y nota anteriores; las regeneradas se
#' quitan. Los JSON nuevos se quedan en disco.
#' @param copia Carpeta de la copia; por defecto, la última.
#' @export
transcripcion_rehacer_deshacer <- function(con, tid, copia = NULL,
                                           dir = .REHACER_DIR) {
    copia <- copia %||% utils::tail(sort(list.dirs(file.path(dir, tid),
                                                   recursive = FALSE)), 1)
    if (!length(copia) ||
        !file.exists(file.path(copia, "filas.rds"))) stop("No hay copia de ",
        tid)
    x <- readRDS(file.path(copia, "filas.rds"))
    pat <- paste0(tid, "#%")
    .transaccion(con, {
        ids <- DBI::dbGetQuery(con,
                               paste0("SELECT id FROM afirmacion WHERE ",
                                      "origen_id LIKE ?"),
                                          params = list(pat))$id
        if (length(ids)) {
            DBI::dbExecute(con,
                           sprintf(paste0("DELETE FROM afirmacion_grupo WHERE ",
                                          "afirmacion_id IN (%s)"),
                                              .lista_sql(ids)))
            DBI::dbExecute(con,
                           sprintf("DELETE FROM afirmacion WHERE id IN (%s)",
                                   .lista_sql(ids)))
        }
        DBI::dbExecute(con, "DELETE FROM acervo_cita WHERE origen_id LIKE ?",
                       params = list(pat))
        DBI::dbExecute(con,
                       "DELETE FROM pieza_tramo WHERE transcripcion_id = ?",
                       params = list(tid))
        DBI::dbExecute(con,
                       paste0("DELETE FROM transcripcion_segmento WHERE ",
                              "transcripcion_id = ?"), params = list(tid))
        DBI::dbExecute(con, "DELETE FROM transcripcion WHERE id = ?",
                       params = list(tid))
        DBI::dbAppendTable(con, "transcripcion", x$transcripcion)
        DBI::dbAppendTable(con, "transcripcion_segmento", x$segmentos)
        if (nrow(x$afirmaciones)) DBI::dbAppendTable(con, "afirmacion",
            x$afirmaciones)
        if (nrow(x$grupos)) DBI::dbAppendTable(con, "afirmacion_grupo",
                                           x$grupos[!x$grupos$afirmacion_id %in%
            DBI::dbGetQuery(con,
                 "SELECT afirmacion_id FROM afirmacion_grupo")$afirmacion_id, ])
        if (nrow(x$acervo)) DBI::dbAppendTable(con, "acervo_cita", x$acervo)
        # un corte pudo localizarse luego en otra emisión: se respeta lo que
        # haya
        tr <- x$tramos[!x$tramos$pieza_id %in% DBI::dbGetQuery(con,
            "SELECT pieza_id FROM pieza_tramo")$pieza_id, ]
        if (nrow(tr)) DBI::dbAppendTable(con, "pieza_tramo", tr)
        .historial(con, "transcripcion", tid, "rehecha_deshecha",
                   list(copia = normalizePath(copia),
                        autor = "asistente:claude"))
    })
    message("Deshecha ", tid, " (copia ", copia,
            "). Falta afirmaciones_agrupar() y hechos_exportar().")
    invisible(tid)
}
