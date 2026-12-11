# =============================================================================
# progreso.R  —  Cuánto está hecho de cada sección (barra «en construcción»)
#
# Mezcla recuentos reales de la base (lo hecho frente a lo que hay que hacer)
# con hitos sí/no de modelo/progreso/hitos.csv. El porcentaje de una sección
# es la media de sus partes. Lo pinta web/estilo/progreso.html en cada página.
#
# API pública:
#   progreso_exportar()  →  web/datos/progreso.json
# =============================================================================

#' Exportar el progreso de cada sección de la web
#' @export
progreso_exportar <- function(
  con, dir = "web/datos", hitos = "modelo/progreso/hitos.csv"
) {
    n <- function(sql) {
        if (
            !all(
                vapply(
                    regmatches(sql, gregexpr("FROM ([a-z_]+)", sql))[[1]],
                    function(t) DBI::dbExistsTable(con, sub("FROM ", "", t)), NA
                )
            )) return(NA_real_)
        as.numeric(DBI::dbGetQuery(con, sql)[[1]])
    }
    .SIN_CONTRASTE <- "('pendiente', 'descartada', 'no_comprobable')"
    medida <- function(seccion, parte, hecho, total, unidad = "")
        data.frame(
            seccion = seccion, parte = parte, hecho = hecho, total = total,
            unidad = unidad
        )
    pers <- n("SELECT COUNT(*) FROM ente WHERE tipo = 'persona'")
    dip <- n(
        paste0(
            "SELECT COUNT(DISTINCT ente_id) FROM ente_identificador WHERE ",
            "sistema = 'congreso_diputado'"
        )
    )
    m <- rbind(
        medida(
            "verdad", "Personas con identificador de Wikidata verificado",
            n(
                paste0(
                    "SELECT COUNT(*) FROM ente WHERE tipo = 'persona' AND ",
                    "wikidata_qid IS NOT NULL"
                )
            ),
            pers, "personas"
        ),
        medida(
            "verdad", "Diputados con biografía oficial troceada",
            n("SELECT COUNT(DISTINCT ente_id) FROM trayectoria"), dip,
            "diputados"
        ),
        medida(
            "verdad", "Títulos buscados en el BOE",
            n("SELECT COUNT(*) FROM titulo_boe_consulta"),
            length(
                unique(
                    DBI::dbGetQuery(
                        con,
                        paste0(
                            "SELECT ente_id, texto_literal FROM trayectoria ",
                            "WHERE ambito <> 'personal'"
                        )
                    )
                    |>
                        (
                            \(t)
                            t$ente_id[
                                grepl(
                                    .CON_TITULO, t$texto_literal, perl = TRUE,
                                    ignore.case = TRUE
                                )
                            ])()
                )
            ), "personas"
        ),
        medida(
            "verdad", "Declaraciones de intereses leídas",
            n(
                paste0(
                    "SELECT COUNT(*) FROM interes_declaracion WHERE ocr_en IS ",
                    "NOT NULL"
                )
            ),
            n("SELECT COUNT(*) FROM interes_declaracion"), "declaraciones"
        ),
        medida(
            "botlab", "Perfiles de YouTube leídos",
            n("SELECT COUNT(*) FROM perfil_red WHERE red = 'youtube'"),
            n("SELECT COUNT(DISTINCT autor_yt) FROM yt_comentario"), "perfiles"
        ),
        medida(
            "botlab", "Días con muestra de X en el mes de facturación",
            n(
                sprintf(
                    paste0(
                        "SELECT COUNT(DISTINCT substr(hecha_en, 1, 10)) FROM ",
                        "consulta_api WHERE red = 'x' AND endpoint = 'tweets/",
                        "search/recent' AND hecha_en >= '%s'"
                    ),
                    .x_mes()
                )
            ),
            as.numeric(Sys.Date() - as.Date(substr(.x_mes(), 1, 10))) +
                1, "días"
        ),
        # DICEN (2026-12-01): transcripción de lo capturado y afirmaciones
        # resueltas de las comprobables (sin descartadas ni no comprobables)
        medida(
            "dicen", "Piezas capturadas con transcripción",
            n(paste0(
                "SELECT COUNT(*) FROM pieza p WHERE p.tipo_pieza IS NOT ",
                "NULL AND EXISTS (SELECT 1 FROM transcripcion t WHERE ",
                "t.fuente_id = p.fuente_id)"
            )),
            n(paste0(
                "SELECT COUNT(*) FROM pieza WHERE tipo_pieza IS NOT NULL ",
                "AND estado IN ('capturada', 'capturar')"
            )),
            "piezas"
        ),
        # solo datos, por tramos (2026-12-11, usuario): mensajes, hechos y
        # propuestas no se contrastan con series. Indicador concreto =
        # afirmacion_grupo distinto del cajón «cita a un organismo»
        medida(
            "dicen", "Datos con serie oficial ya contrastados",
            n(paste0("SELECT COUNT(*) FROM afirmacion WHERE tipo = 'dato' ",
                "AND estado NOT IN ", .SIN_CONTRASTE)),
            n(paste0("SELECT COUNT(*) FROM afirmacion a WHERE tipo = ",
                "'dato' AND (estado NOT IN ", .SIN_CONTRASTE, " OR (estado = ",
                "'pendiente' AND EXISTS (SELECT 1 FROM afirmacion_grupo g ",
                "WHERE g.afirmacion_id = a.id AND g.indicador <> ",
                "'cita a un organismo')))")),
            "datos"
        ),
        medida(
            "dicen", "Datos con destino de triaje",
            n(paste0("SELECT COUNT(*) FROM afirmacion a WHERE tipo = ",
                "'dato' AND (estado <> 'pendiente' OR EXISTS (SELECT 1 ",
                "FROM afirmacion_grupo g WHERE g.afirmacion_id = a.id AND ",
                "g.indicador <> 'cita a un organismo'))")),
            n("SELECT COUNT(*) FROM afirmacion WHERE tipo = 'dato'"),
            "datos"
        ),
        medida(
            "metapolitica",
            "Parentescos: personas con identificador verificado",
            n(
                paste0(
                    "SELECT COUNT(*) FROM ente WHERE tipo = 'persona' AND ",
                    "wikidata_qid IS NOT NULL"
                )
            ),
            pers, "personas"
        )
    )
    m <- m[!is.na(m$hecho) & !is.na(m$total) & m$total > 0, ]
    h <- utils::read.csv(hitos, encoding = "UTF-8", stringsAsFactors = FALSE)
    h <- data.frame(
        seccion = h$seccion, parte = h$hito, hecho = h$hecho, total = 1,
        unidad = "hito", nota = h$nota
    )
    m$nota <- ""
    todo <- rbind(m, h)
    todo$frac <- pmin(1, todo$hecho / todo$total)
    secs <- lapply(split(todo, todo$seccion), function(x) list(
        pct = round(100 * mean(x$frac)),
        partes = lapply(seq_len(nrow(x)), function(i) list(
            parte = x$parte[i], hecho = x$hecho[i], total = x$total[i],
            unidad = x$unidad[i], nota = if (nzchar(x$nota[i] %||% ""))
                x$nota[i]
        ))
    ))
    res <- list(
        generado = .ahora(),
        total = round(100 * mean(vapply(secs, `[[`, 0, "pct")) / 100),
        secciones = secs,
        diario = progreso_diario(con), metricas = progreso_metricas(con, dir)
    )
    jsonlite::write_json(
        res, file.path(dir, "progreso.json"), auto_unbox = TRUE, null = "null"
    )
    message(
        "PROGRESO: ",
        paste(
            names(secs),
            vapply(secs, `[[`, 0, "pct"),
            sep = " ", collapse = " % · "
        ),
        " %"
    )
    invisible(res)
}

# Registros nuevos en la base, día a día (los últimos `dias`), por tipo: el
# minigráfico de la barra «en construcción». Solo recuentos, sin contenido.
.PROGRESO_TABLAS <- data.frame(
    tabla = c(
        "pieza", "publicacion", "obra", "fuente", "transcripcion",
        "intervencion", "declaracion", "afirmacion", "acervo_cita",
        "trayectoria", "ente", "ente_vinculo", "consulta_api"
    ),
    columna = c(
        "descubierto_en", "descubierto_en", "descubierto_en", "creado_en",
        "creado_en", "creado_en", "creado_en", "creado_en", "creado_en",
        "creado_en", "creado_en", "creado_en", "hecha_en"
    ),
    nombre = c(
        "piezas de medios", "publicaciones en redes", "obras",
        "fuentes archivadas", "transcripciones", "intervenciones",
        "declaraciones", "afirmaciones", "citas a organismos",
        "entradas de trayectoria", "personas y entidades",
        "vínculos", "consultas a API"
    )
)
progreso_diario <- function(con, dias = 30) {
    desde <- format(Sys.Date() - dias + 1)
    x <- do.call(rbind, lapply(seq_len(nrow(.PROGRESO_TABLAS)), function(i) {
        t <- .PROGRESO_TABLAS[i, ]
        if (
            !DBI::dbExistsTable(con, t$tabla) || !t$columna %in%
                DBI::dbListFields(con, t$tabla)) return(NULL)
        r <- DBI::dbGetQuery(con, sprintf(
            paste0(
                "SELECT substr(%s, 1, 10) dia, COUNT(*) n FROM %s WHERE %s >= ",
                "? GROUP BY 1"
            ),
            t$columna, t$tabla, t$columna
        ), params = list(desde))
        if (nrow(r)) cbind(r, nombre = t$nombre)
    }))
    lapply(format(seq(as.Date(desde), Sys.Date(), by = "day")), function(d) {
        y <- x[x$dia == d, ]
        list(
            dia = d, total = sum(y$n),
            partes = stats::setNames(as.list(y$n), y$nombre)
        )
    })
}

# Cifras de la web junto a la barra: perfiles publicados en VERDAD
# (fichas en datos/p/), horas de audio transcritas (cada fuente una vez) y
# registros en la base (todas las tablas menos copias de seguridad e historial).
progreso_metricas <- function(con, dir = "web/datos") {
    tablas <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT name FROM sqlite_master WHERE type = 'table' AND name NOT ",
            "LIKE 'sqlite_%'"
        )
    )$name
    tablas <- tablas[!grepl("_bak|_antes|^historial$", tablas)]
    datos <- sum(
        vapply(
            tablas, function(t)
                as.numeric(
                    DBI::dbGetQuery(
                        con, sprintf('SELECT COUNT(*) FROM "%s"', t)
                    )[[1]]
                ),
            0
        )
    )
    horas <- if (DBI::dbExistsTable(con, "transcripcion"))
        as.numeric(
            DBI::dbGetQuery(
                con,
                paste0(
                    "SELECT COALESCE(SUM(d), 0) / 3600.0 FROM (SELECT ",
                    "fuente_id, MAX(duracion_s) d FROM transcripcion GROUP BY ",
                    "fuente_id)"
                )
            )[[1]]
        )
    else 0
    list(
        perfiles =
            length(list.files(file.path(dir, "p"), pattern = "\\.json$")),
        horas_audio = round(horas), datos = datos
    )
}
