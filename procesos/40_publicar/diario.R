# =============================================================================
# diario.R  —  Lectura diaria de fuentes y refrescos de cada hora
#
#   Rscript procesos/40_publicar/diario.R          lectura completa: feeds de
#       todos los canales, Bluesky, comentarios de YouTube (SOCIAL-LAB),
#       Congreso, Senado, La Moncloa, BNE y exportaciones del día
#   Rscript procesos/40_publicar/diario.R mensual  además, rastreo de canales
#       (Wikidata + webs oficiales) e histórico de los nuevos
#   Rscript procesos/40_publicar/diario.R hora     refresco ligero de AHORA
#       (pódcast, webs, Bluesky)
#   Rscript procesos/40_publicar/diario.R wayback  copias pendientes en Wayback
#
# Quién lo lanza: `hora` y `wayback`, procesos/40_publicar/tarea_hora.sh (cron
# en el minuto 5 y al encender), antes y después de publicar; la lectura
# completa, el cron a las 7-23:15, que sale enseguida si hoy ya se hizo
# (cerrojo data/.diario.lock). Así la lectura completa, que tarda horas, no
# retrasa AHORA, y se recupera sola si el ordenador estuvo apagado. El rastreo
# mensual va en la primera lectura del mes (o al pedir `mensual`) y solo AÑADE
# filas a modelo/medios/canales.csv (revisar el diff); el estado de los canales
# existentes es siempre decisión humana.
# Marcas en data/medios/.hecho_diario, .hecho_mensual y .hecho_podcast.
# Registro de cada ejecución en data/registros/medios/registro.log.
# =============================================================================

source("procesos/_params.R")
devtools::load_all(ROOT, quiet = TRUE)
dm  <- file.path(DIR_MODELO, "medios")

# marcas de estado, en data/medios
marca <- function(f) file.path(DIR_DATA, "medios", f)
leer_marca <- function(f) if (file.exists(marca(f)))
    readLines(marca(f), warn = FALSE)[1] else ""
# Script aparte: system2() no da error si el script falla, devuelve su código.
# Un código distinto de 0 deja «[lanzar] FALLO» en registro.log (lo vigila
# procesos/90_mantener/vigia.py) y no para el diario. Devuelve el código.
lanzar <- function(etiqueta, cmd, args = character()) {
    s <- tryCatch(system2(cmd, args), error = function(e) {
        message(etiqueta, ": ", conditionMessage(e))
        NA_integer_
    })
    if (is.na(s) || s != 0)
        message("[lanzar] FALLO ", etiqueta, ": código ", s)
    invisible(s)
}
# modos: `hora` (refresco ligero de AHORA) y `wayback`; sin ninguno, la
# lectura completa
solo_podcast <- "hora" %in% commandArgs(TRUE)
solo_wayback <- "wayback" %in% commandArgs(TRUE)
# YouTube: si está en pausa, prueba con un solo vídeo y yt-dlp (cada 3 h como
# mínimo) y levanta la pausa si funciona. En `hora` (así también de noche) y
# en la lectura completa, antes de decidir si toca el rastreo mensual (que no
# corre con YouTube en pausa); no en `wayback`. Ya con el registro, para que
# un fallo llegue al vigía
log <- file(file.path(DIR_DATA, "registros", "medios", "registro.log"),
    open = "a")
sink(log, type = "message")
if (!solo_wayback)
    lanzar("Prueba de YouTube", "procesos/10_recoger/yt_probar.sh")
hoy <- format(Sys.Date())
mes <- format(Sys.Date(), "%Y-%m")
toca_diario  <- leer_marca(".hecho_diario") != hoy
toca_mensual <- ("mensual" %in% commandArgs(TRUE) ||
    leer_marca(".hecho_mensual") != mes) && !yt_pausa()
if (!solo_podcast && !solo_wayback && !toca_diario && !toca_mensual)
    quit(save = "no")
# refresco de AHORA hecho hace menos de 45 min: no se repite. La marca se
# pone al acabar y de día el refresco tarda ~5 min: con 55 min, la tanda
# siguiente se saltaba y AHORA salía cada 2 h
if (solo_podcast) {
    ult <- suppressWarnings(as.numeric(leer_marca(".hecho_podcast")))
    if (!is.na(ult) && as.numeric(Sys.time()) - ult < 2700) quit(save = "no")
}
message("--- ", format(Sys.time()), if (solo_wayback)
    " (solo Wayback)" else if (solo_podcast) " (hora)", " ---")

con <- db_conectar(DB_SQLITE)
# Cronómetro por fase: cada fase("…") apunta en registro.log los segundos
# desde la anterior (grep "\[fase\]" data/registros/medios/registro.log)
t_fase <- Sys.time()
fase <- function(nombre) {
    message(sprintf("[fase] %-28s %6.0f s", nombre,
        as.numeric(difftime(Sys.time(), t_fase, units = "secs"))))
    t_fase <<- Sys.time() }
# Wayback diferido (la captura no lo espera): cada hora, en su propio paso
# después de publicar AHORA, hasta 30 copias pendientes, con pausa y parada al
# primer 429
if (solo_wayback) {
    tryCatch(wayback_pendientes(con, max = 30, pausa = 20), error = function(e)
        message("Wayback: ", conditionMessage(e)))
    fase("wayback")
    DBI::dbDisconnect(con)
    sink(type = "message")
    close(log)
    quit(save = "no")
}
db_migrar(con)
# fichas para los políticos que la prensa nombra y aún no la tenían
# (regla:personas-prensa-v1), cada hora y antes de leer las claves: así entran
# en AHORA en la misma hora (~2 s)
tryCatch(personas_prensa(con,
    excluir = file.path(dm, "personas_prensa_excluir.csv")),
    error = function(e) message("personas-prensa: ", conditionMessage(e)))
claves <- medios_claves(con, alias = file.path(dm, "alias.csv"))
reglas <- utils::read.csv(file.path(dm, "tipo_pieza.csv"),
    colClasses = "character", encoding = "UTF-8")
if (solo_podcast) {
    canales_sincronizar(con, file.path(dm, "canales.csv"))
    # también las webs (titulares) y Bluesky, y AHORA se reexporta: la fecha
    # bajo AHORA queda al día
    pod <- DBI::dbGetQuery(con,
        paste0("SELECT id FROM canal WHERE estado <> 'baja' AND url_feed IS ",
            "NOT NULL AND plataforma IN ('podcast', 'web')"))$id
    message("Refresco ligero: ", length(pod), " feeds de pódcast y webs")
    medios_descubrir(con, canales = pod, claves = claves, reglas = reglas)
    fase("feeds ligeros")
    tryCatch(redes_bluesky(con, dir = file.path(DIR_RAW, "REDES"),
        claves = claves), error = function(e)
        message("Bluesky: ", conditionMessage(e)))
    fase("bluesky")
    tryCatch(hoy_exportar(con, DIR_EXPORT,
        vacias = file.path(DIR_MODELO, "hoy", "palabras_vacias.txt"),
        familias = file.path(DIR_MODELO, "hoy", "familias.csv"),
        alias = file.path(dm, "alias.csv")),
        error = function(e) message("AHORA: ", conditionMessage(e)))
    fase("hoy")
    # resultados electorales (cargados a mano en modelo/hechos/resultados_*.csv)
    tryCatch(resultados_exportar(DIR_EXPORT), error = function(e)
        message("Resultados: ", conditionMessage(e)))
    writeLines(format(as.numeric(Sys.time()), scientific = FALSE),
        marca(".hecho_podcast"))
    DBI::dbDisconnect(con)
    sink(type = "message")
    close(log)
    quit(save = "no")
}

# Tras un bloqueo de YouTube no se le pide nada (ver yt_pausa()): ni feeds, ni
# rastreo de canales, ni histórico. El rastreo mensual se pospone entero.
yt_bloqueado <- yt_pausa()
if (yt_bloqueado)
    message("YouTube en pausa tras un bloqueo: se omiten sus canales.")

if (leer_marca(".hecho_mensual") != mes && yt_bloqueado)
    message("Rastreo mensual pospuesto (YouTube en pausa).")
if (toca_mensual) {
    antes <- DBI::dbGetQuery(con, "SELECT id FROM canal")$id
    r <- canales_rastrear(con, clases = file.path(dm, "clases_wikidata.csv"),
        dir = file.path(dm, "rastreo"))
    canales_incorporar(con, r, ruta = file.path(dm, "canales.csv"),
        excluidos = file.path(dm, "excluidos.csv"))
    canales_sincronizar(con, file.path(dm, "canales.csv"))
    nuevos <- setdiff(DBI::dbGetQuery(con, "SELECT id FROM canal")$id, antes)
    if (length(nuevos))
        medios_historico(con, canales = nuevos,
            dir = file.path(DIR_RAW, "MEDIOS", "listados"),
            claves = claves, reglas = reglas)
}

canales_sincronizar(con, file.path(dm, "canales.csv"))
canales <- DBI::dbGetQuery(con, "SELECT id FROM canal WHERE estado <> 'baja' AND url_feed IS NOT NULL
                                  AND (plataforma <> 'youtube' OR ?)", params = list(!yt_bloqueado))$id
yt_canales <- intersect(canales,
    DBI::dbGetQuery(con,
        "SELECT id FROM canal WHERE plataforma = 'youtube'")$id)
medios_descubrir(con, canales = setdiff(canales, yt_canales), claves = claves,
    reglas = reglas)
# los feeds de YouTube, espaciados: en ráfaga coincidían con la reapertura de
# las 07:15
if (length(yt_canales))
    medios_descubrir(con, canales = yt_canales, claves = claves,
        reglas = reglas, pausa = 4)
fase("mensual + feeds youtube")
redes_bluesky(con, dir = file.path(DIR_RAW, "REDES"), claves = claves)
fase("bluesky")
# Clips de las webs de laSexta y Antena 3 (sitemaps de vídeo del mes en curso y
# el anterior): la mesa de cada día
medios_sitemaps_video(con, desde = format(Sys.Date() - 31, "%Y-%m"),
    dir = file.path(DIR_RAW, "MEDIOS", "sitemaps"), claves = claves,
    reglas = reglas)
fase("sitemaps de video")
# AHORA se regenera con lo recién leído (la web lo publica en la siguiente
# publicación)
hoy_exportar(con, DIR_EXPORT,
    vacias = file.path(DIR_MODELO, "hoy", "palabras_vacias.txt"),
    familias = file.path(DIR_MODELO, "hoy", "familias.csv"),
    alias = file.path(dm, "alias.csv"))
fase("hoy")
# SOCIAL-LAB: comentarios y perfiles de YouTube (API oficial con clave, no
# yt-dlp; tope de 5.000 de las 10.000 unidades diarias gratuitas)
youtube_diario(con, dir = file.path(DIR_RAW, "REDES", "youtube"),
    cuota_max = 5000, hoy = file.path(DIR_EXPORT, "hoy.json"),
    # canales y personas polarizadores elegidos por el usuario (panel dirigido)
    dirigido = file.path(DIR_MODELO, "botlab", "panel_dirigido.csv"))
fase("youtube comentarios")
# SOCIAL-LAB: canales añadidos para reducir el sesgo de la muestra
# (modelo/botlab/canales_recogida.csv).
# Cada canal se lista como mucho una vez por semana; comparte el tope de 5.000
# unidades con youtube_diario().
lanzar("SOCIAL-LAB canales nuevos", "Rscript",
    c("procesos/10_recoger/botlab_canales_nuevos.R", "5000"))
fase("botlab canales nuevos")
# SOCIAL-LAB: una muestra diaria de X sobre la idea que irrumpe en AHORA (pago
# por uso: tope mensual comprobado antes de cada llamada; una vez al día)
# Medios principales por la API oficial de YouTube (no descarga ni usa yt-dlp:
# va también con YouTube en pausa).
# Primero lo de los últimos días; después, un tramo hacia atrás hasta el inicio
# de la XV (reanudable).
medios_descubrir_api(con, desde = format(Sys.Date() - 3), presupuesto = 600,
    dir = file.path(DIR_RAW, "MEDIOS", "listados_api"),
    claves = claves, reglas = reglas)
medios_descubrir_api(con, desde = "2023-08-17", presupuesto = 2500,
    historico = TRUE, dir = file.path(DIR_RAW, "MEDIOS", "listados_api"),
    claves = claves, reglas = reglas)
# X de cargos (2026-12-01, usuario: «gratis + 20 cuentas de X»; reparto de los
# 5 USD desde el 2026-12-05: ~3 cargos, ~2 SOCIAL-LAB, antes 12 y 10 de 22):
# antes que SOCIAL-LAB, con subtope propio
# (procesos/10_recoger/x_cargos.R, modelo/fuentes/x_cargos.csv)
tryCatch({
    source(file.path("procesos", "10_recoger", "x_cargos.R"))
    x_cargos(con, real = TRUE, dir = file.path(DIR_RAW, "REDES", "x"))
}, error = function(e) message("X cargos: ", conditionMessage(e)))
fase("x cargos")
# SOCIAL-LAB: un medio al día en vez de dos para dejar sitio a los cargos
x_diario(con, hoy = file.path(DIR_EXPORT, "hoy.json"),
    dir = file.path(DIR_RAW, "REDES", "x"), n_medios = 1)
fase("api youtube + x diario")
# SOCIAL-LAB: primero, las cuentas que pidieron su propio análisis y el usuario
# aprobó en el panel de propuestas
# (data/botlab/solicitantes.txt, por orden de llegada, lo
# escribe procesos/80_atender/peticiones.py). Mismos topes.
if (file.exists("data/botlab/solicitantes.txt"))
    tryCatch(botlab_interes(con, archivo = "data/botlab/solicitantes.txt",
        dir_x = file.path(DIR_RAW, "REDES", "x"),
        dir_yt = file.path(DIR_RAW, "REDES", "youtube")),
        error = function(e)
        message("SOCIAL-LAB solicitantes: ", conditionMessage(e)))
# SOCIAL-LAB: perfiles que el usuario anotó como raros
# (modelo/botlab/interes.txt): líneas de tiempo de X (2 al día, 8 USD al mes
# como mucho) y perfil de YouTube
botlab_interes(con, archivo = file.path(DIR_MODELO, "botlab", "interes.txt"),
    dir_x = file.path(DIR_RAW, "REDES", "x"),
    dir_yt = file.path(DIR_RAW, "REDES", "youtube"))
fase("botlab interes")
# índice de perfiles (buscador de SOCIAL-LAB, con X) y reconsulta de
# cuentas a 30-90-180 días (tope 3 USD/mes, desde el 3-12)
# Seudónimos de SOCIAL-LAB antes de exportar (decisión jurídica 3): sin la
# tabla el exportador para y deja lo anterior. R/botlab_seudonimos.R, en un
# Rscript aparte por la memoria
lanzar("SOCIAL-LAB seudónimos", "Rscript",
    "procesos/40_publicar/botlab_seudonimos.R")
fase("botlab seudonimos")
# SOCIESCORE, cada día en la lectura completa: peso de tono por mensaje con el
# clasificador local, escritura cuidada de cada mensaje
# (procesos/30_analizar/botlab_lenguaje.R, R + hunspell, ~2,5 min) y mapa de
# ecosistemas y Amplitud (procesos/30_analizar/botlab_amplitud.R, R + igraph,
# ~20 s), antes de la exportación de perfiles
lanzar("SOCIAL-LAB peso_cpu", file.path(".venv", "bin", "python"),
    c("-I", "procesos/30_analizar/tono_local.py", "peso_cpu"))
fase("botlab peso_cpu")
lanzar("SOCIAL-LAB lenguaje", "Rscript",
    "procesos/30_analizar/botlab_lenguaje.R")
fase("botlab lenguaje")
f_amp <- "data/botlab/amplitud/hecho.txt"
if (!file.exists(f_amp) || Sys.Date() - as.Date(readLines(f_amp, 1)) >= 1)
    lanzar("SOCIAL-LAB amplitud", "Rscript",
        "procesos/30_analizar/botlab_amplitud.R")
fase("botlab amplitud")
tryCatch(botlab_exportar_perfiles(con, dir = file.path(DIR_EXPORT, "botlab")),
    error = function(e) message("SOCIAL-LAB perfiles: ", conditionMessage(e)))
fase("botlab perfiles")
tryCatch(if (Sys.Date() >= .calendario("x_reconsulta_desde"))
    x_reconsultar(con, ejecutar = TRUE), error = function(e)
    message("X reconsulta: ", conditionMessage(e)))
fase("x reconsulta")
# Barra «en construcción» de cada sección
progreso_exportar(con, DIR_EXPORT,
    hitos = file.path(DIR_MODELO, "progreso", "hitos.csv"))
fase("progreso")
# Congreso: diputados, intervenciones, texto de los Diarios y votaciones
# recientes
congreso_actualizar(con, dir = file.path(DIR_RAW, "CONGRESO"),
    legislatura = LEGISLATURA,
    reglas_trayectoria = file.path(DIR_MODELO, "trayectoria", "reglas.csv"))
fase("congreso")
# Senado (senadores y Diarios de Sesiones nuevos): fuera del diario, porque su
# robots.txt pide Crawl-delay 60 y visitas de 02:00 a 06:00; corre de noche en
# procesos/10_recoger/senado_noche.sh
# VERDAD: anuncios de voto frente al voto nominal; los determinados se publican
# solos
contraste_anunciado_votado(con,
    anuncio_reglas(file.path(DIR_MODELO, "contraste")))
# regla:anuncio-mismo-dia-v1: el anuncio del mismo día no cuenta
contraste_anuncio_mismo_dia(con)
contraste_auto(con,
    contexto_reglas(file.path(DIR_MODELO, "verificacion", "contexto.csv")))
fase("contrastes de voto")
# VERDAD: promesas (todas las personas) y su comprobación con el BOE y el
# Congreso (Gobierno)
boe_indice(con, desde = format(Sys.Date() - 7),
    dir = file.path(DIR_RAW, "BOE", "sumarios"))
# solo baja el fichero si cambió
congreso_iniciativas(con, dir = file.path(DIR_RAW, "CONGRESO", "iniciativas"))
promesas_detectar(con, promesa_reglas(file.path(DIR_MODELO, "promesas")))
promesas_comprobar(con)
fase("boe y promesas")
# La Moncloa: transcripciones oficiales de las ruedas de prensa (mes en curso y
# anterior)
moncloa_transcripciones(con,
    desde = format(seq(Sys.Date(), length.out = 2, by = "-1 month")[2],
        "%Y-%m"),
    dir = file.path(DIR_RAW, "MONCLOA"))
fase("moncloa transcripciones")
# Datos abiertos y fichas de HACEN (parquet, p/, personas.json, LEEME):
# tras los contrastes, las promesas y La Moncloa, que entran en las fichas;
# con los filtros de la revisión jurídica 18 (R/publicar_filtros.R). Un
# fallo no para el diario
tryCatch(exportar_publico(con, DIR_EXPORT,
    reglas = file.path(DIR_MODELO, "trayectoria", "reglas.csv"),
    formacion = file.path(DIR_MODELO, "trayectoria", "formacion.csv"),
    biografias = file.path(DIR_RAW, "CONGRESO", "diputados")),
    error = function(e) message("Datos abiertos: ", conditionMessage(e)))
fase("datos abiertos")
# METAPOLÍTICA y calendario de legislaturas para las fichas
metapolitica_exportar(con, DIR_EXPORT,
    familias = file.path(DIR_MODELO, "metapolitica", "familias.csv"),
    formacion = file.path(DIR_MODELO, "trayectoria", "formacion.csv"),
    biografias = file.path(DIR_RAW, "CONGRESO", "diputados"))
fase("metapolitica")
# Población de referencia de RATIOS (METAPOLÍTICA): una vez al mes,
# tras metapolitica_exportar() (lee su calendario). Series del INE (EPA y ECP)
# archivadas en fuentes/POBLACION/: si ya hay copia, se reutiliza.
if (leer_marca(".hecho_poblacion") != mes) {
    tryCatch({
        poblacion_ratios(
            dir = DIR_EXPORT,
            mapa = file.path(DIR_MODELO, "ratios", "poblacion_estudios.csv"),
            fuentes = file.path(DIR_RAW, "POBLACION")
        )
        writeLines(mes, marca(".hecho_poblacion"))
    }, error = function(e) {
        message("Población de RATIOS: ", conditionMessage(e))
    })
    fase("poblacion ratios")
}
# Ratios de enseñanza (pública/privada): siempre tras cambios en datos y fichas
tryCatch(estudios_ratios(con, DIR_EXPORT), error = function(e)
    message("Ratios de enseñanza: ", conditionMessage(e)))
fase("ratios")
# Presencia en las votaciones nominales: por diputado (VERDAD) y por grupo
# (METAPOLÍTICA)
tryCatch(presencia_exportar(con, DIR_EXPORT), error = function(e)
    message("Presencia: ", conditionMessage(e)))
fase("presencia")
# Contertulios habituales de cada medio y quiénes fueron diputados o senadores
# fotos de Wikidata (extracto local, sin red) para contertulios sin foto; un
# fallo no para el diario
lanzar("Fotos contertulios", "procesos/10_recoger/contertulios_fotos.sh")
fase("fotos contertulios")
tertulias_exportar(con, DIR_EXPORT,
    familias = file.path(DIR_MODELO, "metapolitica", "familias.csv"))
fase("tertulias")
opinion_exportar(con, DIR_EXPORT,
    familias = file.path(DIR_MODELO, "metapolitica", "familias.csv"))
fase("opinion")
# catálogo y fichas de medios (Activos, activos.html?medio=<id>) →
# datos/medios.json, para todos los espacios
tryCatch({ medios_exportar(DIR_EXPORT)
    if (dir.exists("web/_site/datos"))
        file.copy(file.path(DIR_EXPORT, "medios.json"),
            "web/_site/datos/medios.json", overwrite = TRUE) },
    error = function(e) message("Medios: ", conditionMessage(e)))
fase("medios")
# Bibliografía única de fuentes (página Fuentes)
tryCatch(fuentes_exportar(con), error = function(e)
    message("Fuentes: ", conditionMessage(e)))
fase("fuentes")
# Columnas y tribunas de opinión firmadas por personas de la base
obra_columnas(con, feeds = file.path(DIR_MODELO, "obra", "columnas_feeds.csv"),
    dir = file.path(DIR_RAW, "OBRA", "prensa"))
# OPINIÓN: todas las piezas de opinión de los feeds archivados, con las personas
# que nombran
opinion_columnas(con,
    feeds = file.path(DIR_MODELO, "obra", "columnas_feeds.csv"),
    dir = file.path(DIR_RAW, "OBRA", "prensa"))
fase("columnas")
# Currículum oficial de los miembros del Gobierno (La Moncloa)
moncloa_biografias(con, dir = file.path(DIR_RAW, "MONCLOA"),
    reglas = file.path(DIR_MODELO, "trayectoria", "reglas.csv"))
fase("moncloa biografias")
# Obra en la BNE de las personas aún no consultadas (reanudable, sin coste)
obra_bne(con, dir = file.path(DIR_RAW, "OBRA", "bne"))
fase("bne")
# Obra en fuentes abiertas: Wikidata (antes, porque da los ORCID) y OpenAlex
# (cupo diario gratuito; reanudable)
# extracto del volcado de Wikidata (fuentes/WIKIDATA/extracto)
obra_wikidata(con)
obra_openalex(con, dir = file.path(DIR_RAW, "OBRA", "openalex"),
    lote_nombres = 25)
fase("wikidata + openalex")
# Títulos académicos: TESEO y RUCT, solo personas nuevas (una vez al mes)
if (toca_mensual) {
    titulos_teseo(con, dir = file.path(DIR_RAW, "TITULOS", "teseo"))
    titulos_ruct(con, dir = file.path(DIR_RAW, "TITULOS", "ruct"))
    # Cooperación internacional (METAPOLÍTICA): reexporta desde lo
    # archivado en fuentes/COOPERACION
    tryCatch(cooperacion_exportar(DIR_EXPORT), error = function(e)
        message("Cooperación: ", conditionMessage(e)))
    tryCatch(cooperacion_contexto_exportar(DIR_EXPORT), error = function(e)
        message("Cooperación contexto: ", conditionMessage(e)))
    fase("mensual (titulos, cooperacion)")
}
# Prensa por persona (VERDAD): sitemaps de noticias (últimas ~48 h,
# robots.txt, pausa 5 s) y enlace con fichas
# prensa local y comarcal: recoge la pasada del mini PC y lanza la
# siguiente; luego enlaza
# Cooperación viva: BOE (concesión directa), Consejo de
# Ministros e IATI cada día; rastros de
# ejecución (GDELT y webs, con pausa) los domingos. Reexporta cooperacion*.json.
lanzar("Cooperación (vigilar)", "Rscript",
    c("procesos/10_recoger/cooperacion_vigilar.R",
        if (format(Sys.Date(), "%u") == "7") "--ejecucion"))
fase("cooperacion vigilar")
lanzar("Prensa local", "bash", "procesos/10_recoger/prensa_local.sh")
fase("prensa local")
# prensa_sitemaps() y prensa_persona(), en un proceso aparte: prensa_persona()
# ocupa unos 3 GB de memoria
lanzar("Prensa", "Rscript", c("-e", shQuote(paste(
    "suppressMessages(devtools::load_all(quiet = TRUE));",
    "for (f in c('prensa_sitemaps', 'prensa_persona'))",
    "tryCatch(get(f)(), error = function(e)",
    "message('Prensa: ', conditionMessage(e)))"))))
fase("prensa sitemaps y persona")
# plano oficial del hemiciclo del Congreso: avisa y archiva cuando se publique
# el de la nueva legislatura (R/hemiciclo_plano.R; 1-2 peticiones a Wayback)
tryCatch(hemiciclo_plano_vigilar(), error = function(e)
    message("Hemiciclo: ", conditionMessage(e)))
fase("hemiciclo plano")
# programas electorales del 29-N: busca los nuevos en las webs de los partidos,
# archiva y extrae promesas (R/programas_vigilar.R; hasta el día de la votación)
tryCatch(if (Sys.Date() < .calendario("programas_vigilar_fin"))
    programas_vigilar(con), error = function(e)
    message("Programas: ", conditionMessage(e)))
fase("programas vigilar")
# estado de los partidos sin programa cargado (foto a mano en
# modelo/programas/estado_29n.csv) → datos/programas/estado_29n.json
# para programas.qmd
tryCatch({ e <- utils::read.csv(file.path(DIR_MODELO, "programas",
    "estado_29n.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
    for (d in c(DIR_EXPORT, file.path(ROOT, "web", "_site", "datos")))
        if (dir.exists(file.path(d, "programas")))
        jsonlite::write_json(e, file.path(d, "programas", "estado_29n.json"),
            auto_unbox = TRUE, na = "null") },
    error = function(e) message("Programas (estado): ", conditionMessage(e)))
# etiquetas medible/inmedible de cada programa (R/programas_medible.R,
# regla:programa-medible-v1) → datos/programas/etiquetas/
tryCatch({ programas_etiquetas_exportar(DIR_EXPORT,
    file.path(DIR_MODELO, "programas"))
    s <- file.path(ROOT, "web", "_site", "datos", "programas")
    if (dir.exists(s))
        file.copy(file.path(DIR_EXPORT, "programas", "etiquetas"), s,
            recursive = TRUE, overwrite = TRUE) },
    error = function(e) message("Programas (etiquetas): ", conditionMessage(e)))
fase("programas estado y etiquetas")
# glosario común: modelo/glosario/terminos.csv →
# about/glosario.md y datos/glosario.json
lanzar("Glosario", "Rscript",
    file.path(ROOT, "procesos", "40_publicar", "glosario_generar.R"))
# registro de correcciones de About (modelo/correcciones/correcciones.csv →
# about/correcciones.md)
lanzar("Correcciones", "Rscript",
    file.path(ROOT, "procesos", "40_publicar", "correcciones_generar.R"))
# fichas de las carpetas de fuentes/:
# modelo/fuentes/carpetas.csv → fuentes/*/LEEME.md; avisa de carpetas sin ficha
tryCatch(fuentes_leeme(), error = function(e)
    message("fuentes_leeme: ", conditionMessage(e)))
# esquemas del README: procesos/LEEME.md y
# docs/esquemas/carpetas.csv → docs/img/esquema_*.svg; avisa de scripts sin
# documentar
tryCatch(esquemas_generar(), error = function(e)
    message("esquemas: ", conditionMessage(e)))
fase("glosario")
# índice de cumplimiento de programas con su cobertura (R/programas_indice.R →
# web/datos/programas_indice.json)
tryCatch(programas_indice(con), error = function(e)
    message("Índice programas: ", conditionMessage(e)))
fase("programas indice")
# compromisos declarados y su desenlace por acto oficial («todo esto debería
# contarse como incumplimiento»)
tryCatch({ compromisos_calcular(con)
    compromisos_exportar(con)
    if (dir.exists("web/_site/datos"))
        lanzar("Compromisos (copia)", "rsync",
            c("-a", "web/datos/compromisos/",
                "web/_site/datos/compromisos/")) },
    error = function(e) message("Compromisos: ", conditionMessage(e)))
fase("compromisos")
# SOCIAL-LAB, menciones (quién cita a quién): una vez por semana, unos 15 min
# (procesos/30_analizar/botlab_menciones.py)
semana <- format(Sys.Date(), "%G-%V")
if (leer_marca(".hecho_menciones") != semana) tryCatch({
    ok <- all(vapply(c("detectar", "embeber", "semantica", "exportar"),
        function(et)
        system2(file.path(".venv", "bin", "python"),
            c("-I", "procesos/30_analizar/botlab_menciones.py", et)) == 0,
        logical(1)))
    if (ok) { writeLines(semana, marca(".hecho_menciones"))
        if (dir.exists("web/_site/datos"))
            lanzar("Menciones (copia)", "rsync",
                c("-a", "web/datos/botlab/menciones/",
                    "web/_site/datos/botlab/menciones/")) }
    else message("[lanzar] FALLO Menciones: alguna etapa falló")
}, error = function(e) message("Menciones: ", conditionMessage(e)))
fase("menciones")
# vigilancia de la fuente oficial («hay que estar siempre
# pendiente por si encontramos la fuente oficial del dato»):
# una vez cada 7 días reintenta el contraste oficial de lo contrastado por
# prensa o fuente citada y de lo pendiente (R/contraste_prensa.R)
tryCatch(vigilancia_oficial_semanal(con), error = function(e)
    message("Vigilancia oficial: ", conditionMessage(e)))
fase("vigilancia oficial")
# limpieza local con el clasificador destilado de las etiquetas pagadas (solo lo
# nuevo; procesos/30_analizar/limpieza_local.py)
lanzar("Limpieza local", file.path(".venv", "bin", "python"),
    c("-I", "procesos/30_analizar/limpieza_local.py", "--aplicar"))
fase("limpieza local")
# copias previas de más de 7 días fuera (CLAUDE.md: las de código se
# guardan 7 días; la fecha va en el nombre de la carpeta)
copias <- list.dirs("procesos/90_mantener/_copias", recursive = FALSE)
f_copia <- as.Date(substr(basename(copias), 1, 10), optional = TRUE)
unlink(copias[!is.na(f_copia) & f_copia < Sys.Date() - 7], recursive = TRUE)
fase("copias previas")
# El goteo diario de la API está apagado (archivado en
# procesos/99_archivo/30_analizar/api_goteo.sh):
# sin más clasificación con LLM
writeLines(hoy, marca(".hecho_diario"))
if (toca_mensual) writeLines(mes, marca(".hecho_mensual"))

# estadísticas del planificador al día (notas/plan_base.md):
# aproximadas, segundos, sin retener el cerrojo
tryCatch({DBI::dbExecute(con, "PRAGMA analysis_limit = 1000")
    DBI::dbExecute(con, "PRAGMA optimize")},
    error = function(e) message("PRAGMA optimize: ", conditionMessage(e)))

DBI::dbDisconnect(con)
sink(type = "message")
close(log)
