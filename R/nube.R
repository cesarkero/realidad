# =============================================================================
# nube.R  —  Transcripción por lotes en Google Cloud
#
# La nube solo transcribe: la captura (con sus pausas y su robots.txt) y la base
# siguen en el ordenador. Un lote:
#   1. nube_lote_preparar(): toma piezas de la cola por el FINAL de la prioridad
#      (programas atrasados; la cola local va por el principio: lo reciente y
#      las entrevistas), las captura aquí, sube su audio al bucket privado y las
#      apunta en nube_lote como «subida» para que la cola local las salte.
#   2. procesos/20_transcribir/nube/crear_vm.sh: la máquina transcribe y se
#      apaga sola.
#   3. nube_recoger(): baja los JSON, los carga como si se hubieran transcrito
#      aquí (transcribir_fuente(json = …), diarizar_transcripcion(json = …)) y
#      sigue la cadena de siempre: audio a calidad de voz, publicidad y HECHOS.
# Guía y registro: procesos/20_transcribir/nube/LEEME.md. Sin claves: gcloud usa
# la sesión del usuario y la máquina, su cuenta de servicio.
# =============================================================================

.nube_bucket <- function() {
    p <- system2(
        "gcloud", c("config", "get-value", "project"), stdout = TRUE,
        stderr = FALSE
    )
    paste0("gs://", trimws(p[length(p)]), "-transcribir")
}

.gs <- function(...) {
    st <- system2("gcloud", c("storage", shQuote(c(...))), stdout = TRUE,
        stderr = TRUE)
    if (!is.null(attr(st, "status")) && attr(st, "status") != 0)
        stop("gcloud storage: ", paste(utils::tail(st, 3), collapse = " "))
    st
}

# Regla pública de la nube por canal (modelo/medios/nube.csv: canal, trato =
# primero | fuera, nota); sin archivo, ninguna
.nube_canales <- function() {
    f <- file.path(.raiz(), "modelo", "medios", "nube.csv")
    if (!file.exists(f))
        return(data.frame(canal = character(0), trato = character(0)))
    x <- utils::read.csv(f, colClasses = "character", encoding = "UTF-8")
    x[x$trato %in% c("primero", "fuera"), c("canal", "trato")]
}

#' Preparar un lote para la nube
#'
#' @param horas Horas de audio aproximadas del lote (con la duración conocida
#'   o, si falta, 50 min por pieza).
#' @param canales_fuera Canales que no entran (p. ej. los que el usuario no
#'   quiere transcribir).
#' @return data.frame con lo subido (invisible).
#' @export
nube_lote_preparar <- function(
  con, horas = 80, lote = format(Sys.time(), "L%Y%m%d%H%M"),
  canales_fuera = character(0), dir = "fuentes/MEDIOS"
) {
    b <- .nube_bucket()
    # ya capturadas sin transcribir (no reservadas) y, si no llega, de la cola
    # de captura, en ambos casos por el final de la prioridad: lo antiguo y los
    # canales con trato «primero» en modelo/medios/nube.csv van delante de
    # todo; los de trato «fuera» no se suben (regla pública)
    reg <- .nube_canales()
    pri <- reg$canal[reg$trato == "primero"]
    canales_fuera <- unique(c(canales_fuera, reg$canal[reg$trato == "fuera"]))
    prim <- if (length(pri))
        sprintf("p.canal_id IN (%s) DESC,", .lista_sql(pri)) else ""
    orden <- paste(prim, "COALESCE(p.publicado_en, '') <
            strftime('%Y-%m-%dT%H:%M:%SZ', 'now', '-3 days') DESC, CASE
            p.tipo_pieza WHEN 'tertulia' THEN 2 WHEN 'programa' THEN 1 ELSE 0
            END DESC, p.publicado_en ASC")
    # la nube transcribe con large-v3-turbo y «es»
    # (procesos/20_transcribir/nube/trabajador.py): fuera los canales que no son
    # solo castellano (modelo/transcripcion/idioma_canal.csv;
    # notas/experimento_asr_cooficiales.md)
    ic <- .idioma_tabla(.IDIOMA_CANAL)
    if (!is.null(ic))
        canales_fuera <- unique(c(canales_fuera, ic$canal[ic$idioma != "es"]))
    fuera <- if (length(canales_fuera))
        sprintf("AND p.canal_id NOT IN (%s)", .lista_sql(canales_fuera)) else ""
    cap <- DBI::dbGetQuery(con, sprintf("SELECT f.id AS fuente_id, p.id AS
            pieza_id, p.canal_id, p.titulo, p.duracion_s, f.ruta_archivo
        FROM fuente f
        JOIN pieza p ON p.fuente_id = f.id
        JOIN canal c ON c.id = p.canal_id
        WHERE p.tipo_pieza IS NOT NULL AND c.estado = 'activo' %s AND NOT
            EXISTS (SELECT 1 FROM transcripcion t WHERE t.fuente_id = f.id) AND
            NOT EXISTS (SELECT 1 FROM nube_lote n WHERE n.fuente_id = f.id) AND
            p.publicado_en < strftime('%%Y-%%m-%%dT%%H:%%M:%%SZ', 'now',
            '-3 days')
        ORDER BY %s", fuera, orden))
    cola <- DBI::dbGetQuery(con, sprintf("SELECT p.id AS pieza_id, p.canal_id,
            p.titulo, p.duracion_s
        FROM pieza p
        JOIN canal c ON c.id = p.canal_id
        WHERE p.estado = 'capturar' AND p.tipo_pieza IS NOT NULL AND c.estado =
            'activo' %s AND p.url NOT LIKE '%%youtube.com/%%' AND p.url NOT
            LIKE '%%youtu.be/%%' AND p.publicado_en <
            strftime('%%Y-%%m-%%dT%%H:%%M:%%SZ', 'now', '-3 days')
        ORDER BY %s", fuera, orden))
    meta <- horas * 3600
    dur <- function(d) ifelse(is.na(d) | d <= 0, 3000, d)
    hecho <- list()
    acum <- 0
    subir <- function(fid, pid, canal, titulo, d, ruta) {
        ext <- tools::file_ext(ruta)
        .gs(
            "cp", "-q", ruta,
            sprintf("%s/pendiente/%s.%s", b, fid, ext)
        )
        DBI::dbExecute(
            con,
            paste0(
                "INSERT OR REPLACE INTO nube_lote (fuente_id, lote, estado, ",
                "duracion_s, subido_en) VALUES (?, ?, 'subida', ?, ?)"
            ),
            params = list(fid, lote, d, .ahora())
        )
        hecho[[length(hecho) + 1]] <<- data.frame(
            fuente_id = fid, pieza_id = pid, canal_id = canal, titulo = titulo,
            duracion_s = d
        )
        acum <<- acum + dur(d)
    }
    for (i in seq_len(nrow(cap))) {
        if (acum >= meta) break
        if (!file.exists(cap$ruta_archivo[i])) next
        subir(
            cap$fuente_id[i], cap$pieza_id[i], cap$canal_id[i], cap$titulo[i],
            cap$duracion_s[i], cap$ruta_archivo[i]
        )
    }
    for (i in seq_len(nrow(cola))) {
        if (acum >= meta) break
        ok <- tryCatch(
            {
                pieza_capturar(con, cola$pieza_id[i], dir, wayback = FALSE)
                TRUE
            },
            error = function(e) {
                message(cola$pieza_id[i], ": ", conditionMessage(e))
                FALSE
            }
        )
        if (!ok) next
        f <- DBI::dbGetQuery(
            con,
            paste0(
                "SELECT f.id, f.ruta_archivo, p.duracion_s FROM pieza p JOIN ",
                "fuente f ON f.id = p.fuente_id WHERE p.id = ?"
            ),
            params = list(cola$pieza_id[i])
        )
        if (nrow(f) == 1 && file.exists(f$ruta_archivo))
            subir(
                f$id, cola$pieza_id[i], cola$canal_id[i], cola$titulo[i],
                f$duracion_s, f$ruta_archivo
            )
        Sys.sleep(2) # pausa entre descargas, como la captura local
    }
    x <- do.call(rbind, hecho)
    if (is.null(x)) {
        message("NUBE: nada que subir")
        return(invisible(NULL))
    }
    .historial(
        con, "nube_lote", lote, "subida",
        list(fuentes = nrow(x), horas = round(acum / 3600, 1))
    )
    message(sprintf(
        "NUBE: lote %s · %d piezas · %.1f h de audio · %s", lote, nrow(x),
        acum / 3600,
        paste(
            names(sort(table(x$canal_id), decreasing = TRUE)),
            sort(table(x$canal_id), decreasing = TRUE), collapse = ", "
        )
    ))
    invisible(x)
}

#' Recoger lo transcrito en la nube y cargarlo
#'
#' @return Número de transcripciones cargadas (invisible).
#' @export
nube_recoger <- function(con, dir_tmp = tempfile("nube_")) {
    b <- .nube_bucket()
    ls <- tryCatch(
        .gs("ls", paste0(b, "/hecho/")), error = function(e) character(0)
    )
    js <- grep("\\.json$", ls, value = TRUE)
    js <- js[!grepl("\\.voces\\.json$", js)]
    if (!length(js)) {
        message("NUBE: nada que recoger")
        return(invisible(0L))
    }
    dir.create(dir_tmp, showWarnings = FALSE)
    n <- 0L
    for (u in js) {
        fid <- sub("\\.json$", "", basename(u))
        ok <- tryCatch(
            {
                .gs("cp", "-q", u, file.path(dir_tmp, basename(u)))
                v <- sub("\\.json$", ".voces.json", u)
                hay_v <- any(ls == v)
                if (hay_v) .gs("cp", "-q", v, file.path(dir_tmp, basename(v)))
                tid <- DBI::dbGetQuery(
                    con, "SELECT id FROM transcripcion WHERE fuente_id = ?",
                    params = list(fid)
                )$id
                if (!length(tid))
                    tid <- transcribir_fuente(
                        con, fid, json = file.path(dir_tmp, basename(u))
                    )
                if (hay_v)
                    diarizar_transcripcion(
                        con, tid[1], json = file.path(dir_tmp, basename(v))
                    )
                fuente_a_voz(con, fid)
                transcripcion_publicidad(con, tid[1])
                j <- jsonlite::fromJSON(
                    file.path(dir_tmp, basename(u)), simplifyVector = FALSE
                )$nube
                .historial(con, "transcripcion", tid[1], "nube", j)
                DBI::dbExecute(
                    con,
                    paste0(
                        "UPDATE nube_lote SET estado = 'recogida', ",
                        "recogido_en = ? WHERE fuente_id = ?"
                    ),
                    params = list(.ahora(), fid)
                )
                .gs("rm", "-q", u)
                if (hay_v) .gs("rm", "-q", v)
                TRUE
            },
            error = function(e) {
                message(fid, ": ", conditionMessage(e))
                DBI::dbExecute(
                    con,
                    paste0(
                        "UPDATE nube_lote SET estado = 'error', nota = ? ",
                        "WHERE fuente_id = ?"
                    ),
                    params = list(conditionMessage(e), fid)
                )
                FALSE
            }
        )
        n <- n + ok
    }
    hechos_procesar_nuevas(con)
    message(sprintf("NUBE: %d de %d transcripciones cargadas", n, length(js)))
    invisible(n)
}
