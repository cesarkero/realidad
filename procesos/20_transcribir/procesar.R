# =============================================================================
# procesar.R  —  Cebado: cola automática → captura → transcripción
#
#   Rscript procesos/20_transcribir/procesar.R [máximo de piezas, por defecto
#   200] [sin_yt]
#
# `sin_yt`: tandas extra (fines de semana) que no tocan YouTube en absoluto.
#
# YouTube, con prudencia (sin cookies ni cuenta): como mucho MAX_YT vídeos por
# ejecución, con pausa aleatoria entre descargas. Si pide «confirmar que no eres
# un bot», yt_pausa() lo anota y no se vuelve a tocar YouTube en una semana.
#
# 1. cola_automatica(): reglas públicas de modelo/medios/captura_auto.csv
# 2. pieza_capturar(): audio original + sha256 (Wayback, aparte:
#    wayback_pendientes() en diario.R)
# 3. transcribir_fuente(): Whisper local (candidato), lo más reciente primero
# 4. diarizar_transcripcion(): voces, solo si hay HF_TOKEN
# 5. posproceso.R, aparte y sin esperar: afirmaciones, triaje, voces,
#    contrastes, verificador y
#    exportación de HECHOS (exportar_hechos.R, con cerrojo propio)
#
# Las GPU trabajan a la vez que se descarga: un proceso por tarjeta gráfica
# (CUDA_VISIBLE_DEVICES) toma lo capturado y pendiente; cada pieza se reserva
# con un directorio en data/.gpu_reservas para que no la hagan dos.
#
# Se detiene si el disco de fuentes baja de MIN_LIBRE_GB. Reanudable: lo ya
# capturado o transcrito no se repite. Registro en
# data/registros/medios/registro.log.
# =============================================================================

source("procesos/_params.R")
devtools::load_all(ROOT, quiet = TRUE)
MIN_LIBRE_GB <- 50
MAX_YT <- 10 # vídeos de YouTube por ejecución
PAUSA_YT <- c(60, 180) # segundos entre descargas de YouTube
FECHAR_MAX <- 50 # consultas de fecha a YouTube por ejecución
# segundos mínimos entre dos piezas del mismo dominio (cortesía; YouTube tiene
# la suya)
PAUSA_DOMINIO <- 3
max_piezas <- as.integer(commandArgs(TRUE)[1] %||% 200)

libre_gb <- function() {
    x <- system2(
        "df", c("-BG", "--output=avail", shQuote(DIR_RAW)), stdout = TRUE
    )
    as.numeric(gsub("[^0-9]", "", x[2]))
}

# Fichas de HECHOS en un proceso aparte (2026-11-11): en el bucle paraban la
# captura de 58 a 114 min cada vez. Proceso nuevo y no fork (no se hace fork
# con la conexión SQLite abierta), con su propia conexión y un cerrojo para
# que no haya dos a la vez. `esperar = FALSE`: se lanza y se sigue; si ya hay
# una en curso, no se lanza otra. `esperar = TRUE`: espera su turno (hasta
# 2 h) y la hace; es la exportación final de la tanda.
CERROJO_HECHOS <- file.path(ROOT, "data", ".hechos_exportar.lock")
LOG_HECHOS <- file.path(DIR_DATA, "registros", "medios", "exportar_hechos.log")
# El registro se abre en modo añadir (>>): con system2(stdout = ) un intento
# fallido por cerrojo truncaría el registro de la exportación en curso.
exportar_hechos_aparte <- function(esperar = FALSE) {
    st <- system(
        sprintf(
            "flock %s %s Rscript %s >> %s 2>&1", if (
                esperar
            ) "-w 7200" else "-n", shQuote(CERROJO_HECHOS),
            shQuote(file.path(
                DIR_PROCESOS, "40_publicar", "exportar_hechos.R"
            )), shQuote(LOG_HECHOS)
        ),
        wait = esperar
    )
    if (esperar && st != 0) message(
        "HECHOS: la exportación final salió con estado ", st, " (ver ",
        LOG_HECHOS, ")"
    )
    invisible(st)
}

log <- file(
    file.path(DIR_DATA, "registros", "medios", "registro.log"), open = "a"
)
sink(log, type = "message")
message("--- procesar ", format(Sys.time()), " ---")

con <- db_conectar(DB_SQLITE)
db_migrar(con)
sin_yt <- "sin_yt" %in% commandArgs(TRUE)
yt_bloqueado <- sin_yt || yt_pausa()
if (yt_bloqueado) message(if (
    sin_yt
) "Tanda sin YouTube." else "YouTube en pausa tras un bloqueo: se omite.")
if (!yt_bloqueado) medios_fechar(
    con, reglas = file.path(DIR_MODELO, "medios", "captura_auto.csv"),
    max = FECHAR_MAX
)
cola_automatica(
    con, reglas = file.path(DIR_MODELO, "medios", "captura_auto.csv")
)

# primero lo puesto en cola a mano (no por la regla automática: p. ej. las
# piezas de un activo), después lo de los últimos 3 días (HECHOS al día) y,
# del resto, entrevistas y actos antes que programas, y las tertulias al final
# (prioridad del usuario, 2026-11-09); dentro de cada grupo, lo más reciente.
# Los mítines, detrás de las entrevistas y delante de los programas
# (2026-11-10).
PRIORIDAD <- "COALESCE(revisado_por, '') LIKE 'auto:%', COALESCE(publicado_en, '') < strftime('%Y-%m-%dT%H:%M:%SZ', 'now', '-3 days'),
              CASE tipo_pieza WHEN 'tertulia' THEN 3 WHEN 'programa' THEN 2 WHEN 'mitin' THEN 1 ELSE 0 END, publicado_en IS NULL, publicado_en DESC"
cola <- DBI::dbGetQuery(con, paste("SELECT id, (url LIKE '%youtube.com/%' OR url LIKE '%youtu.be/%') AS yt, COALESCE(tipo_pieza, '') AS tipo,
                                     COALESCE(url_media, url) AS url_pedida FROM pieza WHERE estado = 'capturar'
                              ORDER BY", PRIORIDAD))
# 2026-11-30: fuera la prioridad por subtítulos automáticos
# (data/medios/subs_prioridad.csv): el piloto subs_localizar se archivó en
# procesos/99_archivo/10_recoger/.
# YouTube corta por IP si se le piden muchos vídeos seguidos: tope por
# ejecución, pausa entre descargas y, ante el primer bloqueo, pausa larga
# (las piezas siguen en cola).
# Los mítines de YouTube no van por aquí: los baja
# procesos/10_recoger/mitines_yt.R, con su propio ritmo y presupuesto. El resto
# de YouTube sí, como mucho MAX_YT vídeos por tanda; los dos procesos respetan
# el mismo marcador de pausa (yt_pausa()).
cola <- rbind(
    utils::head(
        cola[cola$yt == 1 & cola$tipo != "mitin", ],
        if (yt_bloqueado) 0 else MAX_YT
    ),
    cola[cola$yt == 0, ]
)
# Trabajadores de GPU: transcriben lo capturado mientras sigue la descarga y,
# al acabar, separan voces. Entrevistas, ruedas de prensa, debates, mítines y
# tertulias (estas desde 2026-11-02: dicen quién se sienta en la mesa y qué
# opina, para los contertulios y OPINIÓN). Los programas enteros sin tipo se
# archivan sin transcribir.
PENDIENTES <- "SELECT f.id FROM fuente f JOIN pieza p ON p.fuente_id = f.id
               WHERE NOT EXISTS (SELECT 1 FROM transcripcion t WHERE t.fuente_id = f.id)
                 AND p.tipo_pieza IS NOT NULL
                 -- las subidas a la nube las transcribe la máquina de Google (R/nube.R, 2026-11-09)
                 AND NOT EXISTS (SELECT 1 FROM nube_lote n WHERE n.fuente_id = f.id AND n.estado = 'subida')
               ORDER BY COALESCE(p.revisado_por, '') LIKE 'auto:%',
                        -- mítines de las generales del 29-11-2026 primero (usuario, 2026-11-10)
                        NOT (p.tipo_pieza = 'mitin' AND COALESCE(p.publicado_en, '') >= '2026-10-06'),
                        COALESCE(p.publicado_en, '') < strftime('%Y-%m-%dT%H:%M:%SZ', 'now', '-3 days'),
                        CASE p.tipo_pieza WHEN 'tertulia' THEN 3 WHEN 'programa' THEN 2 WHEN 'mitin' THEN 1 ELSE 0 END, p.publicado_en DESC"
reservas <- file.path(ROOT, "data", ".gpu_reservas")
unlink(reservas, recursive = TRUE)
dir.create(reservas)
captura_viva <- file.path(reservas, "captura_viva")
file.create(captura_viva)
reservar <- function(id) dir.create(
    file.path(reservas, id), showWarnings = FALSE
)
gpus <- length(grep("^GPU", system2("nvidia-smi", "-L", stdout = TRUE)))
trabajador <- function(g) {
    Sys.setenv(CUDA_VISIBLE_DEVICES = g)
    cg <- db_conectar(DB_SQLITE)
    on.exit(DBI::dbDisconnect(cg))
    repeat {
        f <- NULL
        # fuentes que fallan al transcribir COLA_MAX_FALLOS veces (una por
        # hora como mucho) salen de la cola; reintento: cola_exito(id)
        fl <- .cola_fallos_leer()
        fuera <- fl$pieza_id[nzchar(fl$marcada)]
        ids <- setdiff(DBI::dbGetQuery(cg, PENDIENTES)$id, fuera)
        for (x in ids) if (reservar(x)) {
            f <- x
            break
        }
        if (is.null(f)) {
            if (!file.exists(captura_viva)) break
            Sys.sleep(30)
            next
        }
        # cada pieza sale completa: transcripción, voces, audio en calidad de
        # voz y análisis de HECHOS
        tid <- NULL
        tryCatch(
            {
                tid <- transcribir_fuente(cg, f)
                cola_exito(f)
                if (.hf_token()) diarizar_transcripcion(cg, tid)
                fuente_a_voz(cg, f)
                transcripcion_publicidad(cg, tid)
                hechos_procesar_nuevas(cg)
            },
            error = function(e) {
                message(f, ": ", conditionMessage(e))
                # solo cuenta el fallo de la transcripción (pie_81a5e6a7…,
                # 13-12: 657 reintentos); el UPDATE de pieza no toca nada
                # shortcut: dos trabajadores pueden pisarse fallos.csv; a lo
                # sumo se pierde un fallo y tarda una hora más en marcarse
                if (is.null(tid)) tryCatch(
                    cola_fallo(cg, f, conditionMessage(e)),
                    error = function(e2) message("cola_fallo: ",
                        conditionMessage(e2))
                )
            }
        )
    }
    if (.hf_token()) for (t in DBI::dbGetQuery(
        cg, "SELECT id FROM transcripcion WHERE diarizada = 0"
    )$id)
        if (reservar(t)) tryCatch(
            diarizar_transcripcion(cg, t),
            error = function(e) message(t, ": ", conditionMessage(e))
        )
    # el audio pasa a calidad de voz solo cuando ya está transcrito (y con
    # voces, si hay HF_TOKEN):
    # así la detección se hace sobre el original (prueba del 2026-11-03)
    hechas <- DBI::dbGetQuery(cg, sprintf(
        "SELECT DISTINCT t.fuente_id FROM transcripcion t JOIN fuente f ON f.id = t.fuente_id
                                           WHERE f.ruta_archivo NOT LIKE '%%.voz.opus' %s",
        if (.hf_token()) "AND t.diarizada = 1" else ""
    ))$fuente_id
    for (f in hechas) if (reservar(paste0("voz_", f))) tryCatch(
        fuente_a_voz(cg, f),
        error = function(e) message(f, ": ", conditionMessage(e))
    )
    TRUE
}
# Un trabajador por GPU y otro más si a esa GPU le quedan más de 7 GB libres
# al empezar (la GPU espera entre descarga, transcripción y voces; con dos
# trabajadores no se queda parada). La memoria la puede ocupar otro proceso
# (p. ej. el clasificador de SOCIAL-LAB en Ollama).
libre_mb <- as.numeric(system2(
    "nvidia-smi", c("--query-gpu=memory.free", "--format=csv,noheader,nounits"),
    stdout = TRUE
))
por_gpu <- ifelse(
    is.na(libre_mb[seq_len(gpus)]), 1L, 1L + (libre_mb[seq_len(gpus)] > 7000)
)
# la conexión del proceso padre no cruza el fork (SQLite lo desaconseja: los
# hijos heredan su estado de cerrojos); cada trabajador abre la suya y el
# padre vuelve a abrir la propia después
DBI::dbDisconnect(con)
trabajadores <- lapply(
    rep(seq_len(gpus) - 1L, por_gpu),
    function(g) parallel::mcparallel(trabajador(g))
)
con <- db_conectar(DB_SQLITE)
message(
    "Trabajadores de GPU: ", length(trabajadores), " (",
    paste(por_gpu, collapse = " + "), ")"
)

# Pausa de cortesía por dominio (2026-11-11): sin Wayback en la captura, COPE
# iría a una pieza cada ~4 s; se deja al menos PAUSA_DOMINIO s entre el final
# de una descarga y el comienzo de la siguiente del mismo dominio.
dominio <- function(u) {
    h <- tolower(sub("^[A-Za-z]+://([^/:?#]+).*$", "\\1", u))
    paste(utils::tail(strsplit(h, ".", fixed = TRUE)[[1]], 2), collapse = ".")
}
ultimo_dominio <- new.env()
ultima_ficha <- Sys.time()
for (k in seq_len(min(nrow(cola), max_piezas))) {
    i <- cola$id[k]
    # fichas de HECHOS al día durante la tanda, cada 15 minutos, en un proceso
    # aparte (no espera)
    if (difftime(Sys.time(), ultima_ficha, units = "mins") > 15) {
        tryCatch(
            exportar_hechos_aparte(esperar = FALSE),
            error = function(e) message("HECHOS: ", conditionMessage(e))
        )
        ultima_ficha <- Sys.time()
    }
    if (libre_gb() < MIN_LIBRE_GB) {
        message("Disco por debajo de ", MIN_LIBRE_GB, " GB: parada.")
        break
    }
    if (cola$yt[k] == 1) {
        if (yt_bloqueado) next
        Sys.sleep(stats::runif(1, PAUSA_YT[1], PAUSA_YT[2]))
    }
    dom <- if (cola$yt[k] == 1) NA_character_ else dominio(cola$url_pedida[k])
    # 2026-11-12: url vacía tumbaba la tanda (exists(""))
    if (length(dom) != 1 || !nzchar(dom) || dom %in% "na") dom <- NA_character_
    if (!is.na(dom) && exists(dom, envir = ultimo_dominio, inherits = FALSE)) {
        espera <- PAUSA_DOMINIO - as.numeric(difftime(
            Sys.time(), get(dom, envir = ultimo_dominio), units = "secs"
        ))
        if (espera > 0) Sys.sleep(espera)
    }
    # Wayback, aparte (2026-11-11): wayback_pendientes() en diario.R, cada hora
    f <- tryCatch(
        pieza_capturar(
            con, i, dir = file.path(DIR_RAW, "MEDIOS"), wayback = FALSE
        ),
        error = function(e) {
            message(i, ": ", conditionMessage(e))
            # tras COLA_MAX_FALLOS fallos seguidos, la pieza sale de la cola
            # (2026-12-02; R/cola_fallidas.R)
            if (!startsWith(conditionMessage(e), "BLOQUEO_YT")) tryCatch(
                if (cola_fallo(con, i, conditionMessage(e)))
                    message(i, ": marcada como no descargable"),
                error = function(e2) message("cola_fallo: ", conditionMessage(e2))
            )
            if (startsWith(conditionMessage(e), "BLOQUEO_YT")) {
                yt_bloqueado <<- TRUE
                yt_pausa(bloquear = TRUE)
                message("YouTube pide verificación: pausa de una semana.")
            }
            NULL
        }
    )
    if (!is.null(f)) tryCatch(cola_exito(i), error = function(e) NULL)
    if (!is.na(dom)) assign(dom, Sys.time(), envir = ultimo_dominio)
}

file.remove(captura_viva)
# mientras las GPU acaban, fichas de HECHOS al día cada 15 minutos (proceso
# aparte, no espera)
res <- list()
pendientes <- trabajadores
while (length(pendientes)) {
    r <- parallel::mccollect(pendientes, wait = FALSE, timeout = 900)
    if (!is.null(r)) {
        res <- c(res, r)
        pendientes <- Filter(
            function(j) !as.character(j$pid) %in% names(r), pendientes
        )
    }
    tryCatch(
        exportar_hechos_aparte(esperar = FALSE),
        error = function(e) message("HECHOS: ", conditionMessage(e))
    )
}
for (r in res) if (inherits(r, "try-error")) message("GPU: ", r)

# Pasos de CPU de HECHOS (afirmaciones, cortes, triaje, limpieza, agrupación,
# voces, contrastes, verificador y
# exportación): en un proceso aparte que no se espera (2026-11-16, usuario,
# propuesta de `optimizacion`; antes
# alargaban la tanda ~45 min con las GPU sin trabajo). flock -n: si ya hay uno
# en curso, no se lanza otro.
tryCatch(
    system(
        sprintf(
            "flock -n %s Rscript %s >> %s 2>&1", shQuote(
                file.path(ROOT, "data", ".posproceso.lock")
            ),
            shQuote(file.path(
                DIR_PROCESOS, "30_analizar", "posproceso.R"
            )), shQuote(
                file.path(DIR_DATA, "registros", "medios", "posproceso.log")
            )
        ),
        wait = FALSE
    ),
    error = function(e) message("Posproceso: ", conditionMessage(e))
)

DBI::dbDisconnect(con)
sink(type = "message")
close(log)
