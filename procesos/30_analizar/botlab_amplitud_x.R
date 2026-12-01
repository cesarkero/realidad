# Diagnóstico de la Amplitud de las cuentas de X (2026-11-19, pedido del
# usuario; asistente:claude, sin verificar). SOLO MIRA: no puntúa ni escribe en
# la base.
# Pregunta: ¿hay datos de X para medir la Amplitud con el mapa de ecosistemas de
# YouTube (vía a) o para construir un mapa propio (vía b)?
#   Rscript procesos/30_analizar/botlab_amplitud_x.R (desde la raíz; unos 40 s;
#   escribe data/botlab/amplitud/x_diagnostico.json)
# Datos: cada respuesta de X guarda `in_reply_to_user_id` (autor de la
# publicación a la que responde) en fuentes/REDES/x/*.json.gz; los ids se pasan
# a usuario con las cuentas conocidas (perfil_red y los `users` incluidos en
# cada respuesta de la API). La vía (a) usa modelo/botlab/x_medios_canales.csv
# (usuario de X → canal de YouTube del mismo medio, propuesto por el asistente)
# y `data/botlab/amplitud/ecosistemas.json` (ecosistema de cada canal). Mínimo
# para publicar: `min_cuentas` cuentas con `k_min` respuestas o más a medios
# con canal (el mismo mínimo de 100 cuentas que exige el percentil de X).
suppressMessages({library(data.table)
    library(DBI)
    library(jsonlite)})
k_min <- 3L
min_cuentas <- 100L
`%||%` <- function(a, b) if (is.null(a)) b else a
con <- dbConnect(RSQLite::SQLite(), "data/realidad.sqlite",
    flags = RSQLite::SQLITE_RO)
on.exit(dbDisconnect(con))
fs <- list.files("fuentes/REDES/x", pattern = "json.gz$", recursive = TRUE,
    full.names = TRUE)
tw <- list()
us <- list()
for (f in fs) {
    j <- tryCatch(fromJSON(gzfile(f), simplifyVector = FALSE),
        error = function(e) NULL)
    if (is.null(j)) next
    for (d in j$data) if (!is.null(d$conversation_id))
        tw[[length(tw) + 1L]] <- data.table(id = d$id, autor = d$author_id,
            objetivo = d$in_reply_to_user_id %||% NA_character_,
            resp = any(vapply(d$referenced_tweets %||% list(),
                function(r) identical(r$type, "replied_to"), NA)))
    for (u in j$includes$users) us[[length(us) + 1L]] <- data.table(id = u$id,
        usuario = tolower(u$username)) }
tw <- unique(rbindlist(tw, fill = TRUE), by = "id")
rp <- tw[resp == TRUE & !is.na(objetivo) & autor != objetivo]
px <- as.data.table(dbGetQuery(con,
    paste0("SELECT id_red id, lower(replace(usuario, '@', '')) usuario FROM ",
        "perfil_red WHERE red = 'x' AND usuario IS NOT NULL")))
idu <- unique(rbind(px, rbindlist(us, fill = TRUE)), by = "id")
med <- fread("modelo/botlab/x_medios_canales.csv", encoding = "UTF-8")
eco <- rbindlist(lapply(fromJSON("data/botlab/amplitud/ecosistemas.json",
    simplifyVector = FALSE)$ecosistemas,
    function(e) data.table(canal_yt = unlist(e$canales_ids), eco = e$id)))
rp[, usuario := idu$usuario[match(objetivo, idu$id)]]
rp[, canal_yt := med$canal_yt[match(usuario, med$usuario_x)]]
rp[, eco := eco$eco[match(canal_yt, eco$canal_yt)]]
# solo cuentas puntuadas de X: autores con respuestas en la base (perfil_red de
# X) que no son los propios medios mapeados
propios <- idu$id[idu$usuario %in% med$usuario_x]
a <- rp[!is.na(eco) & !autor %in% propios,
    .(k = .N, medios = uniqueN(canal_yt), ecos = uniqueN(eco)), by = autor]
res <- list(generado = format(Sys.time(), "%Y-%m-%dT%H:%M:%S"),
    respuestas_x = nrow(rp), autores_con_respuestas = uniqueN(rp$autor),
    autores_con_k_min_a_cualquiera = sum(rp[, .N, by = autor]$N >= k_min),
    objetivos_distintos = uniqueN(rp$objetivo),
    objetivos_con_usuario = uniqueN(rp$objetivo[!is.na(rp$usuario)]),
    respuestas_a_medios_con_canal = sum(!is.na(rp$eco)),
    medios_con_canal_mapeados = uniqueN(rp$canal_yt[!is.na(rp$eco)]),
    cuentas_con_alguna_respuesta_a_medio = nrow(a),
    cuentas_con_k_min_o_mas = sum(a$k >= k_min),
    cuentas_con_k_min_y_2_ecosistemas = sum(a$k >= k_min & a$ecos >= 2),
    cuentas_con_5_o_mas = sum(a$k >= 5L),
    k_min = k_min, minimo_para_publicar = min_cuentas,
    publicable = sum(a$k >= k_min) >= min_cuentas,
    factor_que_falta = round(min_cuentas / max(1, sum(a$k >= k_min)), 1))
write_json(res, "data/botlab/amplitud/x_diagnostico.json", auto_unbox = TRUE,
    pretty = TRUE)
message(toJSON(res, auto_unbox = TRUE, pretty = TRUE))
