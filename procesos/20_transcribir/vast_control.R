# =============================================================================
# vast_control.R  —  Origen y reversión en bloque de lo retranscrito en vast.ai
#                    (2026-11-11, asistente:claude; requisito del usuario)
#
#   Rscript procesos/20_transcribir/vast_control.R <orden> [instancia]
#
#   marcar                origen en el historial («origen_vast») de lo ya
#                         cargado que aún no lo tenga (con los controles a
#                         posteriori)
#   revertir <instancia>  deshace todo lo cargado de esa máquina
#   recuperar <instancia> vuelve a cargar lo revertido de esa máquina desde su
#                         copia en condenadas/<instancia>/ (salvo las piezas
#                         que fallaron su comprobación)
#   guardar               copia en condenadas/<instancia>/ los JSON de todo lo
#                         ya revertido
#   posteriori            aplica data/vast/control_posteriori.json (de
#                         procesos/20_transcribir/vast_validar.py posteriori):
#                         revierte lo que falló y marca el origen del resto
#
# Qué es «de vast»: cada <voces>.vast.json (procedencia que deja
# procesos/20_transcribir/vast_rehacer.py junto al JSON) y la fila de
# transcripción cuya ruta_json es ese <voces>. Revertir =
# transcripcion_rehacer_deshacer() (vuelve a la copia guardada) + historial
# «origen_vast_revertida»; la fuente vuelve a la lista
# (procesos/20_transcribir/rehacer_vast.R mira «rehecha_deshecha»). Después
# hacen falta afirmaciones_agrupar() y hechos_exportar() (los hace la cola).
# =============================================================================

source("procesos/_params.R")
devtools::load_all(ROOT, quiet = TRUE)
Sys.setenv(REALIDAD_USUARIO = "asistente:claude")
a <- commandArgs(TRUE)
orden <- if (length(a)) a[1] else "marcar"
log <- file(file.path(ROOT, "data", "vast", "control_R.log"), open = "a")
sink(log, type = "message"); sink(log)
msg <- function(...) message(format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                             " [vast_control ", orden, "] ", ...)
con <- db_conectar(DB_SQLITE)
invisible(DBI::dbExecute(con, "PRAGMA busy_timeout = 300000"))

procedencias <- function() {
    p <- list.files(file.path(ROOT, "fuentes", "MEDIOS"),
                    "\\.transcripcion\\.voces\\.json\\.vast\\.json$",
                    recursive = TRUE, full.names = TRUE)
    do.call(rbind, lapply(p, function(x) { d <- jsonlite::fromJSON(x)
        data.frame(prov = normalizePath(x),
                   voces = normalizePath(sub("\\.vast\\.json$", "", x)),
                   instancia = as.character(d$instancia),
                   gpu = d$gpu %||% NA_character_, stringsAsFactors = FALSE) }))
}
tid_de <- function(voces) DBI::dbGetQuery(con,
                                          paste0("SELECT id FROM transcripcion",
                                                 " WHERE ruta_json = ?"),
                                                     params = list(voces))$id
tiene_origen <- function(tid) DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM historial WHERE tabla = 'transcripcion' AND registro_id = ?
                                                    AND accion = 'origen_vast'", params = list(tid))$n > 0

# Lo revertido se guarda aparte (2026-11-11): JSON de Whisper y
# voces, procedencia y meta.json en
# data/vast/condenadas/<instancia>/revertida-<pieza>/, para recuperarlo si el
# fallo resulta ser del audio (volver a cargarlo: transcripcion_rehacer(con,
# fuente, previo = list(sal=, voces=, fin=, estado=0)) con esas rutas).
guardar_copia <- function(v, motivo, tid = NA_character_) {
    prov <- paste0(v, ".vast.json")
    inst <- if (file.exists(prov))
        as.character(jsonlite::fromJSON(prov)$instancia) else "sin_instancia"
    d <- file.path(ROOT, "data", "vast", "condenadas", inst,
                   paste0("revertida-", sub("\\..*$", "", basename(v))))
    if (dir.exists(d)) return(invisible(d))
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
    sal <- sub("\\.transcripcion\\.voces\\.json$", ".transcripcion.json", v)
    for (f in c(v, sal, prov)) if (file.exists(f)) file.copy(f,
        file.path(d, basename(f)))
    jsonlite::write_json(list(transcripcion_id = tid, voces = v, sal = sal,
                              instancia = inst, motivo = motivo,
                              momento = format(Sys.time(), "%Y-%m-%dT%H:%M:%S"),
                                  autor = "asistente:claude"),
                         file.path(d, "meta.json"), auto_unbox = TRUE)
    invisible(d)
}

revertir <- function(voces, motivo) {
    n <- 0L
    for (v in voces) {
        tid <- tid_de(v)
        # no se llegó a cargar (o ya revertida)
        if (!length(tid)) next
        guardar_copia(v, motivo, tid)
        # voz_persona apunta a la transcripción (FK) y deshacer borra y vuelve a
        # meter la fila: se apartan y se devuelven tal cual (son de las reglas
        # de voces sobre la versión anterior, la que vuelve)
        vp <- DBI::dbGetQuery(con,
                              paste0("SELECT * FROM voz_persona WHERE ",
                                     "transcripcion_id = ?"),
                                         params = list(tid))
        if (nrow(vp)) DBI::dbExecute(con,
                                     paste0("DELETE FROM voz_persona WHERE ",
                                            "transcripcion_id = ?"),
                                                params = list(tid))
        ok <- tryCatch({ transcripcion_rehacer_deshacer(con, tid)
                         .historial(con, "transcripcion", tid,
                                    "origen_vast_revertida",
                                    list(json = v, motivo = motivo,
                                         voz_persona = nrow(vp),
                                         autor = "asistente:claude"))
                         TRUE },
                             error = function(e) { msg(tid, ": ",
                             conditionMessage(e)); FALSE })
        if (nrow(vp)) DBI::dbAppendTable(con, "voz_persona", vp)
        if (ok) { n <- n + 1L
                  msg("revertida ", tid, " (", basename(v), "): ", motivo) }
    }
    n
}

marcar <- function(ctrl = NULL) {
    pr <- procedencias(); n <- 0L
    for (k in seq_len(nrow(pr))) {
        tid <- tid_de(pr$voces[k])
        if (!length(tid) || tiene_origen(tid)) next
        d <- jsonlite::fromJSON(pr$prov[k])
        c0 <- if (!is.null(ctrl)) ctrl[[pr$instancia[k]]] else NULL
        com <- if (!is.null(c0) &&
                   length(c0$comprobadas))
                   c0$comprobadas[c0$comprobadas$voces ==
                                  pr$voces[k], , drop = FALSE] else NULL
        extra <- if (!is.null(c0)) list(
            controles = "a posteriori (cargada antes de los controles)",
            validacion = if (pr$voces[k] %in% c0$invalidas$voces)
                "falla" else "ok",
            muestra = !is.null(com) && nrow(com) > 0,
                parecido_local = if (!is.null(com) &&
                                     nrow(com)) com$parecido[1] else NA,
            maquina_aprobada = !isTRUE(c0$falla))
            else list(controles = if (!is.null(d$validacion))
                      "en línea (orquestador); origen anotado después"
                      else "sin controles registrados")
        d[c(names(extra), "json", "autor", "marcado_por")] <- NULL
        .historial(con, "transcripcion", tid, "origen_vast",
                   c(d, extra,
                     list(json = pr$voces[k], marcado_por = "vast_control.R",
                          autor = "asistente:claude")))
        n <- n + 1L
    }
    msg(n, " transcripciones marcadas con su origen")
}

if (orden == "revertir") {
    inst <- a[2]; stopifnot(grepl("^[0-9]+$", inst))
    pr <- procedencias(); v <- pr$voces[pr$instancia == inst]
    msg(length(v), " piezas de la instancia ", inst, " · revertidas ",
        revertir(v, paste("máquina", inst, "no pasó la comprobación al azar")))
} else if (orden == "recuperar") {
    inst <- a[2]; stopifnot(grepl("^[0-9]+$", inst))
    fall <- utils::read.csv(file.path(ROOT, "data", "vast", "control.csv"),
                            stringsAsFactors = FALSE)
    # fue_… o pie_…
    fall <- sub("\\..*$", "",
                fall$fuente[grepl("^muestra", fall$tipo) &
                            fall$resultado == "falla"])
    n <- 0L; saltadas <- 0L; apartadas <- 0L
    COOFICIALES <-
        paste0("catradio|^3cat|rac1|tv3|catalunya|eitb|euskadi|crtvg|galega|",
               "galicia|ib3|apunt|apunt|aragon_tv_cat")
    for (d in list.dirs(file.path(ROOT, "data", "vast", "condenadas", inst),
                        recursive = FALSE)) {
        if (!grepl("^revertida-", basename(d)) ||
            !file.exists(file.path(d, "meta.json"))) next
        m <- jsonlite::fromJSON(file.path(d, "meta.json"))
        f <- DBI::dbGetQuery(con,
                             "SELECT fuente_id FROM transcripcion WHERE id = ?",
                             params = list(m$transcripcion_id))$fuente_id
        pie <- sub("\\..*$", "", basename(m$voces))
        if (!length(f) || f %in% fall || pie %in% fall) { saltadas <- saltadas +
            1L; next }
        # lenguas cooficiales: no se recuperan (se rehacen con un modelo de
        # catalán/gallego/euskera; 2026-11-11)
        if (grepl(COOFICIALES, basename(dirname(m$voces)),
                  ignore.case = TRUE)) {
            cat(f, basename(dirname(m$voces)), inst, "\n",
                file = file.path(ROOT, "data", "vast",
                                 "apartadas_cooficiales.txt"), append = TRUE)
            apartadas <- apartadas + 1L; next }
        ult <- DBI::dbGetQuery(con, "SELECT accion FROM historial WHERE tabla = 'transcripcion' AND registro_id = ?
                                     AND accion IN ('rehecha_fin', 'rehecha_deshecha') ORDER BY momento DESC LIMIT 1", params = list(m$transcripcion_id))$accion
        # ya rehecha otra vez (o nunca revertida)
        if (!identical(ult, "rehecha_deshecha")) { saltadas <- saltadas + 1L
                                                   next }
        for (x in c("voces", "sal")) { dst <- m[[x]]
                                       src <- file.path(d, basename(dst))
            if (file.exists(src)) file.copy(src, dst, overwrite = TRUE) }
        fin <- tempfile(fileext = ".fin"); writeLines("0 0", fin)
        g <- list(audio = NA, sal = m$sal, voces = m$voces, fin = fin,
                  desde = Sys.time())
        ok <- tryCatch({ x <- transcripcion_rehacer(con, f, previo = g)
                         pr <- if (file.exists(file.path(d,
                             paste0(basename(m$voces), ".vast.json"))))
                                    jsonlite::fromJSON(file.path(d,
                                    paste0(basename(m$voces),
                                           ".vast.json"))) else list()
                         pr[c("json", "autor")] <- NULL
                         .historial(con, "transcripcion", x$transcripcion_id,
                                    "origen_vast",
                                    c(pr, list(json = normalizePath(m$voces),
                             controles = paste0("recuperada tras cambiar la ",
                                                "regla de condena (mayoría, ",
                                                "2026-11-11)"),
                                                autor = "asistente:claude")))
                         TRUE },
                             error = function(e) { msg(f, ": ",
                             conditionMessage(e)); FALSE })
        unlink(fin)
        if (ok) n <- n + 1L
    }
    msg("instancia ", inst, ": recuperadas ", n,
        " · apartadas por lengua cooficial ", apartadas, " · saltadas ",
        saltadas, " (fallaron su comprobación o ya no están revertidas)")
} else if (orden == "guardar") {
    # todo lo revertido hasta ahora (historial «origen_vast_revertida»), si su
    # JSON sigue en disco
    r <- DBI::dbGetQuery(con,
                         paste0("SELECT registro_id, datos FROM historial ",
                                "WHERE accion = 'origen_vast_revertida'"))
    n <- 0L
    for (k in seq_len(nrow(r))) { d <- jsonlite::fromJSON(r$datos[k])
        if (!is.null(d$json) &&
            file.exists(d$json)) { guardar_copia(d$json,
                                                 d$motivo %||% "revertida",
                                                 r$registro_id[k])
                                                 n <- n + 1L } }
    msg(n, " de ", nrow(r), " revertidas guardadas en condenadas/<instancia>/")
} else if (orden == "posteriori") {
    ctrl <- jsonlite::fromJSON(file.path(ROOT, "data", "vast",
                                         "control_posteriori.json"))$instancias
    for (i in names(ctrl)) if (length(ctrl[[i]]$revertir))
        msg("instancia ", i, ": revertidas ",
            revertir(ctrl[[i]]$revertir,
                     if (isTRUE(ctrl[[i]]$falla))
         "comprobación al azar a posteriori" else "validación a posteriori"))
    marcar(ctrl)
} else marcar()
DBI::dbDisconnect(con)
