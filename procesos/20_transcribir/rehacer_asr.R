# =============================================================================
# rehacer_asr.R  —  Retranscripción de lo que salió sin puntuar (2026-11-10)
#
#   procesos/90_mantener/arrancar_systemd.sh rehacer1 rehacer2   (unidades;
#   el vigía las relanza si aparece una lista nueva), o a mano
#   procesos/20_transcribir/rehacer_asr.sh [trabajador] [gpu]
#   (o Rscript procesos/20_transcribir/rehacer_asr.R <trabajador> <gpu|"">
#   [lista.csv])
#
# Recorre la lista (la que se pase o la data/medios/rehacer/lista_*.csv más
# reciente: entrevistas y actos, programas de los últimos 7 días, el resto;
# dentro,
# de peor a mejor; solo > 15 % sin puntuar y con el código viejo) y rehace cada
# fuente con transcripcion_rehacer() (R/rehacer.R). Reanudable: lo ya rehecho se
# salta (historial «rehecha_fin») y lo que se cortó a medias se acaba.
#
# Varios trabajadores (2026-11-10, aprobado por el usuario): cada uno con su
# cerrojo (data/.rehacer.lock.<n>, en el .sh) y su GPU (o la más libre); cada
# fuente se reserva con un directorio en data/.rehacer_reservas/<fuente> (con el
# PID dentro: si el proceso ya no existe, la reserva se puede tomar).
# Prioridad para la cola local (procesar.R): esta solo toma fuentes SIN
# transcripción y aquí solo se tocan las YA transcritas. El trabajador 1 solo
# espera a que la GPU tenga MIN_GPU_MB libres; los demás, además, solo toman una
# fuente nueva si la cola no tiene nada capturado por transcribir (su consulta
# PENDIENTES): si le llega audio, acaban lo que tienen y esperan.
# Solape: en cuanto acaba la GPU con una fuente se lanza la siguiente y,
# mientras,
# se hace el posproceso (base, publicidad, afirmaciones, cortes) de la anterior.
# Parada: touch procesos/PARAR_REHACER (todos) o procesos/PARAR_REHACER.<n>
# (uno).
# Registro: data/medios/rehacer/rehacer.log (cada línea con [t<n>]).
# Lengua (2026-11-11, notas/experimento_asr_cooficiales.md): cada fuente con el
# modelo y la lengua de su canal
# (idioma_fuente(), modelo/transcripcion/idioma_canal.csv); los canales con
# apartar = 1 no se tocan. Una lista con
# columnas «forzar» (1: rehacer aunque ya esté sin contexto previo) y «motivo»
# sirve para retranscribir por lengua.
# =============================================================================

source("procesos/_params.R")
devtools::load_all(ROOT, quiet = TRUE)
Sys.setenv(REALIDAD_USUARIO = "asistente:claude")
a <- commandArgs(TRUE)
TRAB <- as.integer(if (length(a) >= 1 && nzchar(a[1])) a[1] else 1)
GPU <- if (length(a) >= 2 && nzchar(a[2])) a[2] else NA_character_
LISTA <- if (length(a) >= 3 && nzchar(a[3])) a[3] else {
    ls <- list.files(
        file.path(ROOT, "data", "medios", "rehacer"), "^lista_.*\\.csv$",
        full.names = TRUE
    )
    ls[which.max(file.mtime(ls))]
}
PARAR <- file.path(
    ROOT, "procesos", c("PARAR_REHACER", paste0("PARAR_REHACER.", TRAB))
)
RESERVAS <- file.path(ROOT, "data", ".rehacer_reservas")
MIN_GPU_MB <- 6000
MIN_LIBRE_GB <- 50
UMBRAL <- 15
dir.create(RESERVAS, showWarnings = FALSE)

log <- file(
    file.path(ROOT, "data", "medios", "rehacer", "rehacer.log"), open = "a"
)
sink(log, type = "message")
msg <- function(...) message("[t", TRAB, "] ", ...)
msg(
    "--- rehacer_asr ", format(Sys.time()), " · GPU ",
    if (is.na(GPU)) "la más libre" else GPU, " ---"
)
con <- db_conectar(DB_SQLITE)
invisible(DBI::dbExecute(con, "PRAGMA busy_timeout = 300000"))

parar <- function() any(file.exists(PARAR))
vivo <- function(pid) !is.na(pid) && dir.exists(file.path("/proc", pid))
reservar <- function(f) {
    d <- file.path(RESERVAS, f)
    if (!dir.create(d, showWarnings = FALSE)) {
        pid <- suppressWarnings(
            as.integer(readLines(file.path(d, "pid"), warn = FALSE)[1])
        )
        if (vivo(pid)) return(FALSE)
    }
    writeLines(as.character(Sys.getpid()), file.path(d, "pid"))
    TRUE
}
liberar <- function(f) unlink(file.path(RESERVAS, f), recursive = TRUE)
reservada_viva <- function(f) {
    p <- file.path(RESERVAS, f, "pid")
    file.exists(p) && vivo(
        suppressWarnings(as.integer(readLines(p, warn = FALSE)[1]))
    )
}
# 2026-11-13: con forzar = 1 solo cuenta lo rehecho DESPUÉS de crear la lista
# (antes saltaba 124 de Catalunya Ràdio y 18 de
# Bildu rehechas por la mañana del 11-11 con «es», antes del cambio de lengua).
# desde = fecha del archivo de la lista, en UTC.
hecho <- function(f, forzar = FALSE) DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM historial h JOIN transcripcion t ON t.id = h.registro_id
                                           WHERE h.tabla = 'transcripcion' AND h.accion = 'rehecha_fin' AND t.fuente_id = ?
                                             AND (? = 0 OR h.momento >= ?)",
    params = list(f, as.integer(forzar), DESDE_FORZAR)
)$n > 0
# lo que la cola local tiene capturado y sin transcribir (la consulta PENDIENTES
# de procesar.R, sin reservar)
cola_con_audio <- function() DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM fuente f JOIN pieza p ON p.fuente_id = f.id
    WHERE NOT EXISTS (SELECT 1 FROM transcripcion t WHERE t.fuente_id = f.id) AND p.tipo_pieza IS NOT NULL
      AND NOT EXISTS (SELECT 1 FROM nube_lote n WHERE n.fuente_id = f.id AND n.estado = 'subida')")$n > 0
libre_mb <- function() suppressWarnings(as.numeric(system2(
    "nvidia-smi", c("--query-gpu=memory.free", "--format=csv,noheader,nounits"),
    stdout = TRUE
)))
# ¿Se puede lanzar ya otra fuente en la GPU? Si sí, fija CUDA_VISIBLE_DEVICES
puerta <- function() {
    # con el servidor ASR de su GPU ya no hace falta ceder ante la cola: dentro
    # del servidor lo nuevo pasa delante (2026-11-11)
    servidor <- !is.na(GPU) && file.exists(
        file.path(ROOT, "data", paste0(".asr_gpu", GPU, ".whisper.sock"))
    ) &&
        !file.exists(file.path(ROOT, "procesos", "PARAR_ASR")) && !file.exists(
        file.path(ROOT, "procesos", paste0("PARAR_ASR.", GPU))
    )
    if (TRAB > 1 && !servidor && cola_con_audio()) return(FALSE)
    l <- libre_mb()
    g <- if (is.na(GPU)) which.max(l) - 1L else as.integer(GPU)
    if (is.na(l[g + 1L]) || l[g + 1L] < MIN_GPU_MB) return(FALSE)
    Sys.setenv(CUDA_VISIBLE_DEVICES = g)
    TRUE
}
libre_gb <- function() as.numeric(gsub(
    "[^0-9]", "",
    system2("df", c("-BG", "--output=avail", shQuote(DIR_RAW)), stdout = TRUE)[
        2
    ]
))
cola_viva <- function() system2(
    "flock", c("-n", file.path(ROOT, "data", ".cron.lock"), "true")
) != 0
# fichas de HECHOS en un proceso aparte (tarda más de media hora): la GPU no
# espera; nunca dos a la vez
exportar <- function() system2("flock", c(
    "-n", file.path(
        ROOT, "data", ".hechos_exportar.lock"
    ), "nice", "-n", "10", "Rscript", "-e",
    shQuote(sprintf(
        paste0(
            "setwd('%s'); suppressMessages(devtools::load_all(quiet ",
            "= TRUE)); con <- db_conectar('%s'); ", "hechos_exportar(con, '%s')"
        ),
        ROOT, DB_SQLITE, file.path(DIR_EXPORT, "hechos")
    ))
), wait = FALSE, stdout = FALSE, stderr = FALSE)

# lo que se cortó entre la sustitución y el final (salvo si otro trabajador vivo
# lo tiene reservado)
a_medias <- DBI::dbGetQuery(con, "SELECT h.registro_id, t.fuente_id FROM historial h JOIN transcripcion t ON t.id = h.registro_id
    WHERE h.tabla = 'transcripcion' AND h.accion = 'rehecha'
      AND NOT EXISTS (SELECT 1 FROM historial g WHERE g.tabla = 'transcripcion' AND g.registro_id = h.registro_id
                      AND g.accion = 'rehecha_fin' AND g.momento >= h.momento)")
for (k in seq_len(nrow(a_medias))) if (reservar(a_medias$fuente_id[k])) {
    tryCatch(
        transcripcion_rehacer_terminar(con, a_medias$registro_id[k]),
        error = function(e) msg(
            a_medias$registro_id[k], ": ", conditionMessage(e)
        )
    )
    liberar(a_medias$fuente_id[k])
}

l <- utils::read.csv(LISTA, stringsAsFactors = FALSE)
DESDE_FORZAR <- format(file.mtime(LISTA), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
if (is.null(l$forzar)) l$forzar <- 0L
if (is.null(l$motivo)) l$motivo <- NA_character_
l <- l[l$pct > UMBRAL | l$forzar %in% 1, ]
# ya transcritas con el código nuevo: rehacer no las mejora (mismos parámetros);
# se dejan
if (!is.null(l$codigo_nuevo)) l <- l[l$codigo_nuevo %in% 0 | l$forzar %in% 1, ]
# lengua cooficial: fuera hasta tener modelo (apartar = 1 en
# modelo/transcripcion/idioma_canal.csv; 2026-11-11,
# notas/experimento_asr_cooficiales.md); Whisper forzado a «es» sobre catalán,
# gallego o euskera es GPU perdida
IDIOMA_FUERA <- local({
    ic <- utils::read.csv(
        file.path(ROOT, "modelo", "transcripcion", "idioma_canal.csv"),
        stringsAsFactors = FALSE
    )
    ic$canal[ic$apartar %in% 1]
})
# (salvo en una lista hecha para retranscribir por lengua: filas con forzar = 1)
if (!is.null(l$canal) && any(l$canal %in% IDIOMA_FUERA & !l$forzar %in% 1)) {
    msg(
        "Fuera por lengua cooficial (idioma_canal.csv): ",
        sum(l$canal %in% IDIOMA_FUERA & !l$forzar %in% 1), " fuentes"
    )
    l <- l[!l$canal %in% IDIOMA_FUERA | l$forzar %in% 1, ]
}
msg("Lista: ", LISTA, " · ", nrow(l), " fuentes")

pos <- 0L
# siguiente fuente libre, apta y reservada (o NULL si se acabó la lista)
siguiente <- function() {
    while (pos < nrow(l)) {
        pos <<- pos + 1L
        f <- l$fuente_id[pos]
        fz <- l$forzar[pos] %in% 1
        if (reservada_viva(f) || hecho(f, fz)) next
        if (!reservar(f)) next
        if (hecho(f, fz)) {
            liberar(f)
            next
        }
        ok <- tryCatch(
            {
                .rehacer_apto(con, f, l$forzar[pos] %in% 1)
                TRUE
            },
            error = function(e) {
                msg(f, ": ", conditionMessage(e))
                FALSE
            }
        )
        if (!ok) {
            liberar(f)
            next
        }
        return(list(f = f, i = pos))
    }
    NULL
}
lanzar <- function(x) {
    msg(
        format(Sys.time()), " [", x$i, "/", nrow(l), " · grupo ", l$grupo[
            x$i
        ], " · ", l$pct[x$i], " %] ", x$f,
        " GPU ", Sys.getenv("CUDA_VISIBLE_DEVICES")
    )
    li <- idioma_fuente(con, x$f)
    x$g <- .rehacer_gpu_lanzar(
        .rehacer_apto(con, x$f, l$forzar[x$i] %in% 1), li$modelo, li$idioma,
        li$lenguas
    )
    x
}

ultima_ficha <- Sys.time()
n <- 0L
actual <- NULL
esperando <- FALSE
repeat {
    if (is.null(actual)) {
        if (parar()) {
            msg("Parada pedida.")
            break
        }
        if (libre_gb() < MIN_LIBRE_GB) {
            msg("Disco por debajo de ", MIN_LIBRE_GB, " GB: parada.")
            break
        }
        if (!puerta()) {
            if (!esperando) msg(
                "Esperando GPU libre", if (TRAB > 1) " y cola sin audio" else ""
            )
            esperando <- TRUE
            Sys.sleep(60)
            next
        }
        esperando <- FALSE
        x <- siguiente()
        if (is.null(x)) break
        actual <- tryCatch(lanzar(x), error = function(e) {
            msg(x$f, ": ", conditionMessage(e))
            liberar(x$f)
            NULL
        })
        next
    }
    # la GPU acaba con la actual → se lanza ya la siguiente y, mientras, el
    # posproceso de la actual
    actual$g <- .rehacer_gpu_esperar(actual$g)
    prox <- NULL
    if (!parar() && libre_gb() >= MIN_LIBRE_GB && puerta()) {
        x <- siguiente()
        if (!is.null(x)) prox <- tryCatch(lanzar(x), error = function(e) {
            msg(x$f, ": ", conditionMessage(e))
            liberar(x$f)
            NULL
        })
    }
    r <- tryCatch(transcripcion_rehacer(con, actual$f,
        previo = actual$g, forzar = l$forzar[actual$i] %in% 1,
        motivo = if (is.na(l$motivo[actual$i])) formals(
            transcripcion_rehacer
        )$motivo else l$motivo[actual$i]
    ), error = function(e) {
        msg(actual$f, ": ", conditionMessage(e))
        NULL
    })
    liberar(actual$f)
    actual <- prox
    if (!is.null(r)) n <- n + 1L
    # triaje cada 10 rehechas (las afirmaciones nuevas nacen «pendiente») y,
    # solo el trabajador 1, fichas cada
    # 30 min si la cola no está exportando (su tanda exporta cada 15 min)
    if (!is.null(r) && n %% 10 == 0) tryCatch(
        afirmaciones_triaje(con),
        error = function(e) msg("Triaje: ", conditionMessage(e))
    )
    if (
        TRAB == 1 &&
            difftime(Sys.time(), ultima_ficha, units = "mins") > 30 &&
            !cola_viva()
    ) {
        tryCatch(
            {
                afirmaciones_triaje(con)
                afirmaciones_agrupar(con)
            },
            error = function(e) msg("HECHOS: ", conditionMessage(e))
        )
        exportar()
        ultima_ficha <- Sys.time()
    }
}
tryCatch(
    {
        afirmaciones_triaje(con)
        afirmaciones_agrupar(con)
        if (TRAB == 1) {
            for (g in list(
                contraste_ipc, contraste_afiliacion, contraste_smi,
                contraste_municipios, contraste_epa, contrastes_oficiales
            ))
                tryCatch(
                    g(con),
                    error = function(e) msg("Contraste: ", conditionMessage(e))
                )
            if (!cola_viva()) exportar()
        }
    },
    error = function(e) msg("HECHOS: ", conditionMessage(e))
)
msg("--- fin rehacer_asr ", format(Sys.time()), " · ", n, " rehechas ---")
DBI::dbDisconnect(con)
