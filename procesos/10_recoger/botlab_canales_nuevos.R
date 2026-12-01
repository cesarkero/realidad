# =============================================================================
# botlab_canales_nuevos.R — SOCIAL-LAB: recogida de los canales de
# modelo/botlab/canales_recogida.csv (2026-11-19, asistente:claude, sin
# verificar). API oficial de YouTube con clave (la de youtube_diario(); sin
# yt-dlp ni cookies), con el mismo tope de cuota diario que el resto: la
# cuenta es la de consulta_api, compartida con youtube_diario(). El diario
# (procesos/40_publicar/diario.R) lo llama con cuota_max = 5.000 de las 10.000
# unidades; sin argumento, 3.000.
#
#   Rscript procesos/10_recoger/botlab_canales_nuevos.R [cuota_max]
#   [max_comentarios_por_video]
#
# Por canal: lista sus subidas de los últimos 30 días y completa, como en
# youtube_elegir_videos(), 2 vídeos más comentados + 2 al azar + 2 pequeños
# (mínimo 5 comentarios), con reglas «botlab-yt-v1 (canales nuevos ...)».
# Un canal ya listado hace menos de 7 días se salta (marca
# fuentes/REDES/youtube/.canales_nuevos.tsv), así que se puede lanzar cada
# día: solo repone lo que falta y reanuda donde se cortó por la cuota. Después
# hace la primera visita a los comentarios de los vídeos elegidos (las
# segundas, a la semana, las hace youtube_diario() con su cola de pendientes)
# y lee los perfiles de los autores nuevos. NO recalcula ecosistemas ni
# Amplitud.
# =============================================================================
args <- commandArgs(TRUE)
cuota_max <- if (length(args) >= 1) as.integer(args[1]) else 3000L
max_com <- if (length(args) >= 2) as.integer(args[2]) else 1500L
source("procesos/_params.R")
suppressMessages(devtools::load_all(ROOT, quiet = TRUE))
con <- db_conectar()
on.exit(DBI::dbDisconnect(con))
if (!.clave("YT_API_KEY")) stop("Falta YT_API_KEY en .env.")
dir <- file.path(DIR_RAW, "REDES", "youtube")
lista <- utils::read.csv(
    "modelo/botlab/canales_recogida.csv", comment.char = "#",
    stringsAsFactors = FALSE, encoding = "UTF-8"
)
marca <- file.path(dir, ".canales_nuevos.tsv")
hechos <- if (file.exists(marca)) utils::read.delim(
    marca, stringsAsFactors = FALSE
) else data.frame(canal_yt = character(0), fecha = character(0))
k_canal <- c(mas_comentado = 2, azar = 2, pequeno = 2)
dias <- 30
min_com <- 5
desde <- Sys.time() - dias * 86400
reglas <- sprintf(
    "%s (canales nuevos 2026-11-19; por canal %s; %d días)", .YT_REGLAS,
    paste(k_canal, collapse = "/"), dias
)
message(sprintf(
    "Cuota gastada hoy: %d de %d", youtube_cuota_hoy(con), cuota_max
))
nuevos <- character(0)
parada <- FALSE
for (i in seq_len(nrow(lista))) {
    yt <- lista$canal_yt[i]
    f <- hechos$fecha[match(yt, hechos$canal_yt)]
    if (!is.na(f) && as.Date(f) > Sys.Date() - 7) next
    r <- tryCatch(
        {
            ids <- character(0)
            token <- NULL
            for (pag in 1:4) {
                j <- .yt_get(con, "playlistItems", list(
                    part = "contentDetails", maxResults = 50, pageToken = token,
                    playlistId = sub("^UC", "UU", yt)
                ), 1, dir, cuota_max,
                tolerar = c("playlistNotFound", "notFound")
                )
                if (!length(j$items)) break
                fe <- vapply(
                    j$items,
                    function(x) x$contentDetails$videoPublishedAt %||% NA_character_,
                    ""
                )
                ids <- c(
                    ids,
                    vapply(j$items, function(x) x$contentDetails$videoId, "")
                )
                token <- j$nextPageToken
                if (
                    is.null(token) ||
                        any(
                            as.POSIXct(
                                fe, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"
                            ) < desde,
                            na.rm = TRUE
                        )
                ) break
            }
            v <- if (length(ids)) .yt_videos(con, unique(
                ids
            ), dir, cuota_max) else NULL
            if (!is.null(v)) {
                v$t <- as.POSIXct(
                    v$publicado_en, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"
                )
                v <- v[
                    !is.na(v$t) &
                        v$t >= desde &
                        !is.na(v$comentarios_n) &
                        v$comentarios_n >= min_com,
                ]
                ya <- DBI::dbGetQuery(con, sprintf(
                    paste0(
                        "SELECT id, estrato FROM yt_video ",
                        "WHERE id IN (%s) OR (canal_yt ",
                        "= ? AND publicado_en >= ?)"
                    ),
                    .lista_sql(v$id)
                ), params = list(
                    yt, format(desde, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
                ))
                libres <- v[!v$id %in% ya$id, ]
                falta <- k_canal - table(
                    factor(ya$estrato, levels = names(k_canal))
                )[names(k_canal)]
                set.seed(.yt_semilla(yt, Sys.Date()))
                elegir <- list()
                tomar <- function(cand, k, estrato) {
                    cand <- cand[
                        !cand$id %in%
                            unlist(lapply(elegir, `[[`, "id")),
                    ]
                    if (k <= 0 || !nrow(cand)) return(NULL)
                    x <- utils::head(cand, k)
                    x$estrato <- estrato
                    x
                }
                elegir$mas_comentado <- tomar(
                    libres[order(-libres$comentarios_n), ],
                    falta[["mas_comentado"]], "mas_comentado"
                )
                peq <- libres[
                    libres$comentarios_n <=
                        stats::quantile(v$comentarios_n, 0.25),
                ]
                elegir$pequeno <- tomar(
                    peq[sample(nrow(peq)), ], falta[["pequeno"]], "pequeno"
                )
                elegir$azar <- tomar(
                    libres[sample(nrow(libres)), ], falta[["azar"]], "azar"
                )
                x <- do.call(rbind, elegir)
                if (!is.null(x) && nrow(x)) {
                    x$canal_id <- NA_character_
                    x$termino <- NA_character_
                    x$elegido_en <- .ahora()
                    x$reglas <- reglas
                    DBI::dbAppendTable(con, "yt_video", x[, c(
                        "id", "canal_id", "canal_yt", "canal_nombre", "titulo",
                        "publicado_en", "comentarios_n", "vistas", "me_gusta",
                        "estrato", "termino", "elegido_en", "reglas"
                    )])
                    nuevos <- c(nuevos, x$id)
                }
                message(sprintf(
                    "%-26s %d subidas en %d días, %d elegidas",
                    lista$canal_nombre[i], length(unique(ids)), dias, NROW(x)
                ))
            } else message(sprintf("%-26s sin subidas", lista$canal_nombre[i]))
            TRUE
        },
        error = function(e) {
            message("PARADA: ", conditionMessage(e))
            FALSE
        }
    )
    if (!r) {
        parada <- TRUE
        break
    }
    hechos <- rbind(
        hechos[hechos$canal_yt != yt, ],
        data.frame(canal_yt = yt, fecha = format(Sys.Date()))
    )
    utils::write.table(
        hechos, marca, sep = "\t", row.names = FALSE, quote = FALSE
    )
}
# primera visita a los comentarios de los vídeos elegidos (pendientes de esta
# recogida, primero los más comentados)
pend <- .yt_pendientes(con)$id
pend <- pend[
    pend %in%
        DBI::dbGetQuery(
            con, "SELECT id FROM yt_video WHERE reglas LIKE '%canales nuevos%'"
        )$id
]
message(sprintf("Vídeos pendientes de visita: %d", length(pend)))
vis <- 0L
com <- 0L
if (!parada) tryCatch(
    {
        for (v in pend) {
            r <- youtube_comentarios(
                con, v, dir, max = max_com, cuota_max = cuota_max
            )
            vis <- vis + 1L
            com <- com + r$comentarios
        }
        tryCatch(
            youtube_perfiles(con, dir, cuota_max = cuota_max),
            error = function(e) message("Perfiles: ", conditionMessage(e))
        )
    },
    error = function(e) message("PARADA en visitas: ", conditionMessage(e))
)
message(sprintf(
    "Hecho: %d vídeos nuevos, %d visitas, %d comentarios · cuota hoy %d de %d",
    length(nuevos), vis, com, youtube_cuota_hoy(con), cuota_max
))
