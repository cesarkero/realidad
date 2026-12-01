# =============================================================================
# rehacer_vast.R  —  Retranscripción con las GPU de vast.ai (2026-11-11,
#                    asistente:claude)
#
#   systemd-run --user --collect --unit=realidad-tarea-rehacer-vast \
#       procesos/20_transcribir/rehacer_vast.sh [trabajador=v1]
#       [en_vuelo=12] [max=0]
#   (o Rscript procesos/20_transcribir/rehacer_vast.R <trabajador> <en_vuelo>
#   <max> [lista.csv])
#
# El mismo trabajo que procesos/20_transcribir/rehacer_asr.R, pero la GPU está
# fuera:
#   - misma lista (la que se pase o la lista_*.csv más reciente), mismos filtros
#     (pct > 15 y código viejo) y mismas reservas
#     (data/.rehacer_reservas/<fuente> con el PID de este proceso): los
#     trabajadores 1 y 2 no tocan lo que se manda fuera, y esto no toca lo suyo;
#     lo ya rehecho se salta (historial «rehecha_fin»).
#   - en vez de .rehacer_gpu_lanzar(), deja el trabajo en data/vast/cola/
#     <fuente>.json con las rutas EXACTAS que usaría el local (<audio>.large-v3-
#     turbo.rAAAAMMDD.transcripcion[.voces].json y su «.fin»);
#     procesos/20_transcribir/vast_rehacer.py lo procesa en una máquina y deja
#     ahí los JSON y el «.fin».
#   - al llegar el «.fin», transcripcion_rehacer(previo = g): copia de lo
#     antiguo, sustitución, publicidad, afirmaciones, citas, casado y cortes,
#     igual que en local (R/rehacer.R). Deshacer:
#     transcripcion_rehacer_deshacer().
# Solo encola si el orquestador está vivo y aceptando (data/vast/cola/.latido
# de menos de 3 min). Si deja de aceptar, retira lo que no se ha empezado y
# suelta sus reservas; si muere (latido de más de 10 min), suelta también lo
# empezado. Varios cargadores a la vez (v1, v2…) si la base no da abasto:
# comparten la cola. Controles (requisito del usuario, 2026-11-11): el
# orquestador solo deja el «.fin» 0 cuando el par de JSON ha pasado la
# validación (y, si toca, la comprobación en local); con 2 o 3 no se carga.
# Antes de cargar se mira data/vast/condenadas/<instancia>; al cargar se anota
# el origen en el historial («origen_vast»: instancia, GPU, validación,
# comprobación, sha256), para revertir en bloque con
# procesos/20_transcribir/vast_control.R. Parada: touch procesos/PARAR_REHACER
# (todos) o procesos/PARAR_REHACER.<trabajador>. Registro:
# data/medios/rehacer/rehacer.log (líneas con [t<trabajador>]).
# =============================================================================

source("procesos/_params.R")
devtools::load_all(ROOT, quiet = TRUE)
Sys.setenv(REALIDAD_USUARIO = "asistente:claude")
a <- commandArgs(TRUE)
TRAB     <- if (length(a) >= 1 && nzchar(a[1])) a[1] else "v1"
EN_VUELO <- as.integer(if (length(a) >= 2 && nzchar(a[2])) a[2] else 12)
# 0: sin límite (para pruebas, p. ej. 3)
MAXF     <- as.integer(if (length(a) >= 3 && nzchar(a[3])) a[3] else 0)
LISTA <- if (length(a) >= 4 && nzchar(a[4])) a[4] else {
    ls <- list.files(file.path(ROOT, "data", "medios", "rehacer"),
                     "^lista_.*\\.csv$", full.names = TRUE)
    ls[which.max(file.mtime(ls))] }
PARAR      <- file.path(ROOT, "procesos",
                        c("PARAR_REHACER", paste0("PARAR_REHACER.", TRAB)))
RESERVAS   <- file.path(ROOT, "data", ".rehacer_reservas")
COLA       <- file.path(ROOT, "data", "vast", "cola")
EN_CURSO   <- file.path(COLA, "en_curso")
LATIDO     <- file.path(COLA, ".latido")
MIN_LIBRE_GB <- 50
UMBRAL     <- 15
MAX_H_TRABAJO <- 8   # un trabajo sin «.fin» tanto tiempo se abandona
dir.create(RESERVAS, showWarnings = FALSE)
dir.create(EN_CURSO, recursive = TRUE, showWarnings = FALSE)

log <- file(file.path(ROOT, "data", "medios", "rehacer", "rehacer.log"),
            open = "a")
sink(log, type = "message")
msg <- function(...) message("[t", TRAB, "] ", ...)
msg("--- rehacer_vast ", format(Sys.time()), " · en vuelo ", EN_VUELO,
    if (MAXF > 0) paste0(" · máximo ", MAXF), " ---")
con <- db_conectar(DB_SQLITE)
invisible(DBI::dbExecute(con, "PRAGMA busy_timeout = 300000"))

# --- reservas: lo mismo que procesos/20_transcribir/rehacer_asr.R
# ---------------------------
parar <- function() any(file.exists(PARAR))
vivo <- function(pid) !is.na(pid) && dir.exists(file.path("/proc", pid))
reservar <- function(f) {
    d <- file.path(RESERVAS, f)
    if (!dir.create(d, showWarnings = FALSE)) {
        pid <- suppressWarnings(as.integer(readLines(file.path(d, "pid"),
            warn = FALSE)[1]))
        if (vivo(pid)) return(FALSE)
    }
    writeLines(as.character(Sys.getpid()), file.path(d, "pid"))
    TRUE
}
liberar <- function(f) unlink(file.path(RESERVAS, f), recursive = TRUE)
reservada_viva <- function(f) { p <- file.path(RESERVAS, f, "pid")
    file.exists(p) &&
        vivo(suppressWarnings(as.integer(readLines(p, warn = FALSE)[1]))) }
# hecha = tiene «rehecha_fin» posterior a cualquier «rehecha_deshecha» (lo
# revertido por un control vuelve a la lista)
hecho <- function(f) DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM historial h JOIN transcripcion t ON t.id = h.registro_id
                                           WHERE h.tabla = 'transcripcion' AND h.accion = 'rehecha_fin' AND t.fuente_id = ?
                                             AND h.momento > COALESCE((SELECT MAX(d.momento) FROM historial d WHERE d.tabla = 'transcripcion'
                                                                      AND d.registro_id = t.id AND d.accion = 'rehecha_deshecha'), '')",
                                     params = list(f))$n > 0
CONDENADAS <- file.path(ROOT, "data", "vast", "condenadas")
# condenada = marca CONDENADA dentro de condenadas/<instancia>/ (desde
# 2026-11-11 ~18:00 la carpeta guarda también piezas apartadas por un fallo
# aislado, que no condenan); las marcas antiguas eran un fichero suelto
condenada <- function(i) { p <- file.path(CONDENADAS, i)
    file.exists(file.path(p, "CONDENADA")) ||
        (file.exists(p) && !dir.exists(p)) }
# Catalunya Ràdio no va a vast (2026-11-11 ~18:00): Whisper forzado a «es» sobre
# audio en catalán no es estable entre GPU (5 de 7 comprobaciones fallidas del
# día eran de este canal) y castigaba máquinas sanas; lo hacen los locales
CANALES_FUERA <- c("pod_catradio_mati")
# y todo canal que no sea solo castellano (idioma distinto de «es» en
# modelo/transcripcion/idioma_canal.csv; 2026-11-11,
# notas/experimento_asr_cooficiales.md): procesos/20_transcribir/vast_rehacer.py
# transcribe siempre con large-v3-turbo y «es»; esos los hacen los locales con
# su modelo y su lengua (y solo cuando apartar = 0)
CANALES_FUERA <- unique(c(CANALES_FUERA, local({
    ic <- utils::read.csv(file.path(ROOT, "modelo", "transcripcion",
                                    "idioma_canal.csv"),
                          stringsAsFactors = FALSE)
    ic$canal[ic$idioma != "es" | ic$apartar %in% 1] })))
procedencia <- function(g) { p <- paste0(g$voces, ".vast.json")
    if (file.exists(p)) tryCatch(jsonlite::fromJSON(p),
                                 error = function(e) NULL) else NULL }
libre_gb <- function() as.numeric(gsub("[^0-9]", "",
                                       system2("df",
                                               c("-BG", "--output=avail",
                                                 shQuote(DIR_RAW)),
                                               stdout = TRUE)[2]))

# --- orquestador remoto -------------------------------------------------------
latido <- function() {
    if (!file.exists(LATIDO)) return(list(edad = Inf, aceptando = FALSE))
    x <- tryCatch(jsonlite::fromJSON(LATIDO), error = function(e) NULL)
    # a medio escribir: la próxima vez
    if (is.null(x)) return(list(edad = 0, aceptando = FALSE))
    list(edad = as.numeric(Sys.time()) - x$t, aceptando = isTRUE(x$aceptando))
}
trabajo <- function(f) file.path(COLA, paste0(f, ".json"))
# retirar uno no empezado (rename atómico: si el orquestador ya lo tomó, falla y
# se espera)
retirar <- function(f) { r <- file.path(COLA, paste0(".retirado_", f))
                         ok <- file.rename(trabajo(f), r); unlink(r); ok }
abandonar <- function(f) unlink(c(trabajo(f),
                                  file.path(EN_CURSO, paste0(f, ".json"))))

# lo que se cortó entre la sustitución y el final (salvo si otro trabajador vivo
# lo tiene reservado)
a_medias <- DBI::dbGetQuery(con, "SELECT h.registro_id, t.fuente_id FROM historial h JOIN transcripcion t ON t.id = h.registro_id
    WHERE h.tabla = 'transcripcion' AND h.accion = 'rehecha'
      AND NOT EXISTS (SELECT 1 FROM historial g WHERE g.tabla = 'transcripcion' AND g.registro_id = h.registro_id
                      AND g.accion = 'rehecha_fin' AND g.momento >= h.momento)")
for (k in seq_len(nrow(a_medias))) if (reservar(a_medias$fuente_id[k])) {
    tryCatch(transcripcion_rehacer_terminar(con, a_medias$registro_id[k]),
             error = function(e) msg(a_medias$registro_id[k], ": ",
                                     conditionMessage(e)))
    liberar(a_medias$fuente_id[k])
}

l <- utils::read.csv(LISTA, stringsAsFactors = FALSE)
l <- l[l$pct > UMBRAL, ]
if (!is.null(l$codigo_nuevo)) l <- l[l$codigo_nuevo %in% 0, ]
if (!is.null(l$canal) && any(l$canal %in% CANALES_FUERA)) {
    msg("Fuera de vast (canales ", paste(CANALES_FUERA, collapse = ", "), "): ",
        sum(l$canal %in% CANALES_FUERA), " fuentes")
    l <- l[!l$canal %in% CANALES_FUERA, ] }
msg("Lista: ", LISTA, " · ", nrow(l), " fuentes")

# fuentes que ya fallaron por sí mismas (audio casi vacío, error de pyannote en
# vast): no se vuelven a mandar
saltar <- local({
    x <- readLines(file.path(ROOT, "data", "medios", "rehacer", "rehacer.log"),
                   warn = FALSE)
    x <- grep("casi vacía|falló en vast", x, value = TRUE)
    unique(regmatches(x, regexpr("fue_[0-9a-f]+", x)))
})
# mientras exista data/vast/RECUPERAR_PENDIENTE, no se rehace lo revertido que
# tiene copia en condenadas/ (se puede recuperar con
# procesos/20_transcribir/vast_control.R recuperar <instancia>); al borrar la
# marca, vuelve a la lista
if (file.exists(file.path(ROOT, "data", "vast", "RECUPERAR_PENDIENTE"))) {
    metas <- Sys.glob(file.path(CONDENADAS, "*", "revertida-*", "meta.json"))
    tids <- vapply(metas,
                   function(x)
                   as.character(jsonlite::fromJSON(x)$transcripcion_id %||% NA),
                   "")
    fr <- if (length(tids)) DBI::dbGetQuery(con,
                                            sprintf(
                                                paste0("SELECT fuente_id FROM ",
                                                       "transcripcion WHERE ",
                                                       "id IN (%s)"),
        paste(sprintf("'%s'", gsub("'", "", tids[!is.na(tids)])),
              collapse = ",")))$fuente_id else character(0)
    saltar <- unique(c(saltar, fr))
    msg("RECUPERAR_PENDIENTE: se dejan ", length(fr),
        " fuentes revertidas con copia en condenadas/")
}
# piezas en lengua cooficial revertidas y no recuperadas (2026-11-11 ~18:20): se
# rehacen con un modelo de su lengua, nunca en esta cola en español
# (data/vast/apartadas_cooficiales.txt, lo escribe vast_control.R recuperar)
ap <- file.path(ROOT, "data", "vast", "apartadas_cooficiales.txt")
if (file.exists(ap)) saltar <- unique(c(saltar,
                                        sub(" .*$", "",
                                            readLines(ap, warn = FALSE))))
if (length(saltar)) { l <- l[!l$fuente_id %in% saltar, ]
                      msg("Se saltan ", length(saltar),
                          " fuentes que ya fallaron solas: ",
                          paste(saltar, collapse = ", ")) }
pos <- 0L; encoladas <- 0L
siguiente <- function() {
    while (pos < nrow(l)) {
        pos <<- pos + 1L
        f <- l$fuente_id[pos]
        if (reservada_viva(f) || hecho(f)) next
        if (!reservar(f)) next
        if (hecho(f)) { liberar(f); next }
        ok <- tryCatch({ .rehacer_apto(con, f)
                         TRUE },
                       error = function(e) { msg(f, ": ", conditionMessage(e))
                                             FALSE })
        if (!ok) { liberar(f); next }
        return(list(f = f, i = pos))
    }
    NULL
}
# las mismas rutas que .rehacer_gpu_lanzar() (R/rehacer.R)
encolar <- function(x) {
    audio <- .rehacer_apto(con, x$f)
    sal <- sub("\\.[^.]+$",
               sprintf(".%s.r%s.transcripcion.json", "large-v3-turbo",
                       format(Sys.Date(), "%Y%m%d")), audio)
    voces <- sub("\\.json$", ".voces.json", sal); fin <- paste0(voces, ".fin")
    unlink(c(fin, voces))
    tmp <- file.path(COLA, paste0(".", x$f, ".tmp"))
    jsonlite::write_json(list(fuente = x$f, audio = normalizePath(audio),
                              sal = sal, voces = voces, fin = fin,
                              trabajador = TRAB, pid = Sys.getpid(),
                                  momento = format(Sys.time(),
                                                   "%Y-%m-%dT%H:%M:%S")),
                         tmp, auto_unbox = TRUE)
    if (!file.rename(tmp, trabajo(x$f)))
                     stop("no se pudo dejar el trabajo en la cola")
    msg(format(Sys.time()), " [", x$i, "/", nrow(l), " · grupo ", l$grupo[x$i],
        " · ", l$pct[x$i], " %] ", x$f, " → vast")
    list(f = x$f, i = x$i,
         g = list(audio = audio, sal = sal, voces = voces, fin = fin,
                  desde = Sys.time()))
}

vuelo <- list(); n <- 0L; fallidas <- 0L; fin_lista <- FALSE; parado <- FALSE
t_inicio <- Sys.time()
rellenar <- function() {
    if (fin_lista || parado ||
        (MAXF > 0 && encoladas >= MAXF)) return(invisible())
    lt <- latido()
    if (lt$edad > 180 || !lt$aceptando) return(invisible())
    if (libre_gb() < MIN_LIBRE_GB) { msg("Disco por debajo de ", MIN_LIBRE_GB,
                                         " GB: no se encola más.")
                                         parado <<- TRUE; return(invisible()) }
    while (length(vuelo) < EN_VUELO && !(MAXF > 0 && encoladas >= MAXF)) {
        x <- siguiente()
        if (is.null(x)) { fin_lista <<- TRUE
                          msg("Lista acabada (para este cargador)."); break }
        v <- tryCatch(encolar(x),
                      error = function(e) { msg(x$f, ": ", conditionMessage(e))
                                            liberar(x$f); NULL })
        if (!is.null(v)) { vuelo[[x$f]] <<- v; encoladas <<- encoladas + 1L }
    }
}
soltar <- function(f, por) { abandonar(f); liberar(f); vuelo[[f]] <<- NULL
                             msg(f, ": se suelta (", por, ")") }

repeat {
    if (!parado && parar()) { parado <- TRUE
                              msg(paste0("Parada pedida: no se encola más; se ",
                                         "cargan los que lleguen.")) }
    # 1. cargar en la base lo que ya volvió
    for (f in names(vuelo)) {
        g <- vuelo[[f]]$g
        if (!file.exists(g$fin)) next
        g <- .rehacer_gpu_esperar(g)
        pr <- if (identical(g$estado, 0L)) procedencia(g) else NULL
        r <- if (identical(g$estado, 0L) &&
                 (is.null(pr) || is.null(pr$instancia))) { msg(f,
                 ": sin procedencia de vast: no se carga"); NULL }
             else if (identical(g$estado, 0L) && condenada(pr$instancia)) {
                 msg(f, ": su máquina (", pr$instancia,
                     paste0(") no pasó la comprobación: descartada, vuelve a ",
                            "la lista")); NULL }
             else if (identical(g$estado, 0L)) tryCatch({
                 x <- transcripcion_rehacer(con, f, previo = g)
                 .historial(con, "transcripcion", x$transcripcion_id,
                            "origen_vast",
                            c(pr,
                              list(json = normalizePath(g$voces),
                                   cargador = TRAB)))
                 x }, error = function(e) { msg(f, ": ", conditionMessage(e))
                                            NULL })
             else if (g$estado %in% c(2L, 3L)) { msg(f,
                 ": descartada por los controles de vast (código ", g$estado,
                 "); vuelve a la lista"); NULL }
             else { msg(f, ": falló en vast (código ", g$estado,
                        "); queda para los trabajadores locales"); NULL }
        abandonar(f); liberar(f); vuelo[[f]] <- NULL
        if (!is.null(r)) n <- n + 1L else fallidas <- fallidas + 1L
        if (!is.null(r) && n %% 10 == 0) tryCatch(afirmaciones_triaje(con),
                                                  error = function(e)
                                                  msg("Triaje: ",
                                                  conditionMessage(e)))
        rellenar()   # que la cola no se vacíe mientras se carga el resto
    }
    # 2. orquestador: si deja de aceptar, se retira lo no empezado; si muere, se
    #   suelta todo
    lt <- latido()
    if (length(vuelo) && (!lt$aceptando || parado) && lt$edad <= 600)
        for (f in names(vuelo)) if (file.exists(trabajo(f)) &&
                                    retirar(f)) { liberar(f)
                                                  vuelo[[f]] <- NULL
                                                  msg(f,
                                                  ": retirado de la cola") }
    if (length(vuelo) && lt$edad > 600)
        for (f in names(vuelo)) if (!file.exists(vuelo[[f]]$g$fin)) soltar(f,
            "orquestador sin latido")
    for (f in names(vuelo)) if (!file.exists(vuelo[[f]]$g$fin) &&
                                difftime(Sys.time(), vuelo[[f]]$g$desde,
                                         units = "hours") >
                                         MAX_H_TRABAJO) soltar(f,
                                         "demasiado tiempo")
    # 3. rellenar la cola
    rellenar()
    # 4. salir: nada en vuelo y (lista acabada, parada, máximo o el orquestador
    #   ya no acepta)
    if (!length(vuelo)) {
        if (fin_lista || parado || (MAXF > 0 && encoladas >= MAXF)) break
        if (lt$edad > 600 &&
            difftime(Sys.time(), t_inicio,
                     units = "mins") > 15) { msg("Sin orquestador vivo: fin.")
                                             break }
        if (lt$edad <= 180 &&
            !lt$aceptando) { msg("El orquestador ya no acepta: fin."); break }
    }
    Sys.sleep(5)
}
tryCatch({ afirmaciones_triaje(con)
           afirmaciones_agrupar(con) },
         error = function(e) msg("HECHOS: ", conditionMessage(e)))
msg("--- fin rehacer_vast ", format(Sys.time()), " · ", n, " rehechas · ",
    fallidas, " fallidas ---")
DBI::dbDisconnect(con)
