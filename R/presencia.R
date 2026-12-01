# =============================================================================
# presencia.R  —  Votaciones sin voto registrado: por diputado y por grupo
#
# Un marcador de presencialidad que no
# juzgue (no sabemos por qué falta nadie: viajes oficiales, bajas, cargos de
# Gobierno…) y, en METAPOLÍTICA, comparar grupos por días, semanas y momento
# de la jornada.
#
# Fuente: votaciones nominales del Congreso (tabla voto, datos abiertos). Se
# mide «sin voto registrado» («No vota»): desde 2020 el voto telemático cuenta
# como voto, así que es no votar de ninguna forma. Los datos abiertos no dicen
# si un voto fue telemático ni la hora de la votación: en lugar de la hora se
# usa el orden de la votación dentro de la jornada (primer, segundo y último
# tercio). Las votaciones secretas (sin votos nominales) no cuentan.
#
# Voto telemático: los datos abiertos no lo nombran, pero los
# votos emitidos sin escaño («asiento» -1) siguen exactamente sus periodos:
# 87 % en mayo de 2020, 100 % en enero de 2022 (ómicron), 3-6 % en tiempos
# normales, y casi ninguno antes de 2020 (solo bajas). Se toma como indicio de
# voto telemático: deducido, no documentado por el Congreso.
#
# Votaciones ajustadas: aquellas en que los votos sin emitir igualan o superan
# la diferencia entre síes y noes (no se sabe qué habrían votado).
#
#   - días sin votar: jornadas con votaciones en las que no votó ninguna;
#   - votos sueltos: votaciones sin voto en jornadas en las que sí votó otras;
#   - votaciones clave (por el título y el texto del expediente): presupuestos,
#     enmiendas a la totalidad, leyes orgánicas y convalidación de decretos-ley.
#
# API pública: presencia_exportar()
# =============================================================================

.PRESENCIA_CLAVE <- c(
    presupuestos = "presupuestos generales del estado", totalidad = "totalidad",
    organica = "org[aá]nica", decreto = "real decreto-ley|convalidaci[oó]n",
    conjunto = "votaci[oó]n de conjunto|votaci[oó]n final",
    senado = paste0("enmiendas? (aprobadas )?(por|del) el ",
        "senado|enmiendas del senado|veto"),
    toma = "toma en consideraci[oó]n",
    pnl = "proposici[oó]n no de ley|proposiciones no de ley",
    mocion = "moci[oó]n")

.cero <- function(x) if (is.null(x) || is.na(x)) 0L else as.integer(x)

#' Exportar la presencialidad (votaciones sin voto registrado)
#'
#' Escribe `<dir>/presencia/<ente>.json` (una por diputado: por legislatura,
#' totales, días sin votar, votos sueltos, votaciones clave y meses) y
#' `<dir>/presencia_grupos.json` (por legislatura y grupo: tasa general, por
#' día de la semana, por tercio de la jornada, por votación clave y por mes;
#' con la de toda la cámara de referencia).
#' @export
presencia_exportar <- function(con, dir = "web/datos",
    temas = "modelo/presencia/temas_cap.csv") {
    # sin hablantes excluidos (regla:hablantes-excluidos-v1,
    # R/publicar_filtros.R): al salir, solo reescribe los JSON que
    # los citen
    t_excl <- Sys.time() - 1
    on.exit(.excluir_en_salida(con, c(file.path(dir, "presencia"),
        file.path(dir, "presencia_grupos.json")), t_excl), add = TRUE)
    vt <- data.table::as.data.table(DBI::dbGetQuery(con,
        paste0(
            "SELECT id, legislatura, fecha, sesion, numero, a_favor, ",
            "en_contra, titulo, texto_expediente,
                lower(coalesce(titulo, '') || ' ' || ",
            "coalesce(texto_expediente, '')) AS txt
         FROM votacion WHERE EXISTS (SELECT 1 FROM voto WHERE ",
            "voto.votacion_id = votacion.id)")))
    for (k in names(.PRESENCIA_CLAVE)) data.table::set(vt, j = k,
        value = grepl(.PRESENCIA_CLAVE[[k]], vt$txt, perl = TRUE))
    # temas mayores del Comparative Agendas Project (CAP), por reglas públicas
    # (modelo/presencia/temas_cap.csv, asistente:claude); una votación puede
    # tener varios
    tm <- utils::read.csv(file.path(.raiz(), temas), colClasses = "character",
        encoding = "UTF-8")
    tm_col <- paste0("cap_", tm$codigo_cap)
    for (i in seq_len(nrow(tm))) data.table::set(vt, j = tm_col[i],
        value = grepl(tm$patron[i], vt$txt, perl = TRUE))
    vt[, txt := NULL]
    # orden dentro de la jornada, en tercios (los datos no traen la hora)
    vt[, orden := data.table::frank(numero, ties.method = "first") / .N,
        by = fecha]
    vt[, tercio := ifelse(orden <= 1 / 3, 1L, ifelse(orden <= 2 / 3, 2L, 3L))]
    vt[, dia_semana := as.integer(format(as.Date(fecha), "%u"))]
    vt[, mes := substr(fecha, 1, 7)]
    vo <- data.table::as.data.table(DBI::dbGetQuery(con,
        paste0("SELECT votacion_id, ente_id, grupo, voto = 'No vota' AS nv,
                                                              voto <> 'No ",
            "vota' AND asiento = '-1' AS tele FROM voto")))
    vo <- vt[, !c("titulo", "texto_expediente", "a_favor", "en_contra")][vo,
        on = c(id = "votacion_id")]
    vo[grupo == "", grupo := "(sin grupo)"]
    # jornadas: sin votar ninguna = día sin votar
    dia <- vo[, .(n = .N, nv = sum(nv)), by = .(ente_id, legislatura, fecha)]
    dia[, ausente := nv == n]
    vo <- dia[, .(ente_id, legislatura, fecha, ausente)][vo,
        on = c("ente_id", "legislatura", "fecha")]

    # --- por diputado ---------------------------------------------------------
    pd <- vo[, .(grupo = names(sort(table(grupo), decreasing = TRUE))[1],
        votaciones = .N, sin_voto = sum(nv),
        jornadas = data.table::uniqueN(fecha),
        dias_sin_votar = data.table::uniqueN(fecha[ausente]),
        sueltos = sum(nv & !ausente), telematico = sum(tele),
        desde = min(fecha), hasta = max(fecha)), by = .(ente_id, legislatura)]
    for (k in names(.PRESENCIA_CLAVE)) {
        ck <- vo[get(k) == TRUE, .(v = .N, s = sum(nv)),
            by = .(ente_id, legislatura)]
        data.table::setnames(ck, c("v", "s"), paste0(k, c("_v", "_s")))
        pd <- ck[pd, on = c("ente_id", "legislatura")]
    }
    # mediana de la cámara y del grupo, por legislatura (tasa de sin voto)
    pd[, tasa := sin_voto / votaciones]
    pd[, mediana_camara := stats::median(tasa[votaciones >= 100]),
        by = legislatura]
    pd[, mediana_grupo := stats::median(tasa[votaciones >= 100]),
        by = .(legislatura, grupo)]
    meses <- vo[, .(votaciones = .N, sin_voto = sum(nv)), by = .(ente_id, mes)]
    # contexto: cargos de Gobierno o de la Mesa según la trayectoria oficial
    # (líneas cortas que empiezan por el cargo, con sus años); cobertura parcial
    cargos <- DBI::dbGetQuery(con,
        paste0("SELECT ente_id, texto_literal AS texto, anios FROM trayectoria
        WHERE length(texto_literal) < 160 AND (texto_literal LIKE 'President_ ",
            "del Gobierno%' OR texto_literal LIKE 'Ministr%'
           OR texto_literal LIKE 'Vicepresident%del Gobierno%' OR ",
            "texto_literal LIKE 'President_ del Congreso%')"))
    d_p <- file.path(dir, "presencia")
    dir.create(d_p, recursive = TRUE, showWarnings = FALSE)
    orden_leg <- c("X", "XI", "XII", "XIII", "XIV", "XV")
    for (e in unique(pd$ente_id)) {
        x <- pd[ente_id == e][order(match(legislatura, orden_leg))]
        m <- meses[ente_id == e][order(mes)]
        jsonlite::write_json(list(
            legislaturas = lapply(seq_len(nrow(x)), function(i) {
                r <- x[i]
                c(as.list(r[,
                    .(legislatura, grupo, votaciones, sin_voto, jornadas,
                        dias_sin_votar, sueltos, telematico, desde, hasta)]),
                list(tasa = round(r$tasa, 4),
                    tasa_tele = round(r$telematico / max(1, r$votaciones -
                        r$sin_voto), 4),
                    mediana_camara = round(r$mediana_camara, 4),
                    mediana_grupo = round(r$mediana_grupo, 4),
                    clave = lapply(stats::setNames(names(.PRESENCIA_CLAVE),
                        names(.PRESENCIA_CLAVE)),
                    function(k) list(votaciones = .cero(r[[paste0(k,
                        "_v")]]), sin_voto = .cero(r[[paste0(k, "_s")]])))))
            }),
            meses = list(mes = m$mes, votaciones = m$votaciones,
                sin_voto = m$sin_voto),
            cargos = cargos[cargos$ente_id == e, c("texto", "anios")]),
        file.path(d_p, paste0(e, ".json")), auto_unbox = TRUE, digits = NA,
        na = "null", dataframe = "rows")
    }

    # --- por grupo ------------------------------------------------------------
    tasa <- function(d, por) d[,
        .(votaciones = .N, sin_voto = sum(nv), tasa = round(sum(nv) / .N, 4),
            telematico = sum(tele),
            tasa_tele = round(sum(tele) / max(1, sum(!nv)), 4),
            # parte de TODOS los votos: sin voto + a distancia = no presencial
            tasa_tel = round(sum(tele) / .N, 4),
            tasa_np = round((sum(nv) + sum(tele)) / .N, 4),
            dias_persona = data.table::uniqueN(paste(ente_id, fecha)),
            dias_sin_votar = data.table::uniqueN(paste(ente_id,
                fecha)[ausente])),
        by = por]
    g_tot <- tasa(vo, c("legislatura", "grupo"))
    c_tot <- tasa(vo, "legislatura")[, grupo := "Cámara"]
    g_dia <- tasa(vo, c("legislatura", "grupo", "dia_semana"))
    c_dia <- tasa(vo, c("legislatura", "dia_semana"))[, grupo := "Cámara"]
    g_ter <- tasa(vo, c("legislatura", "grupo", "tercio"))
    c_ter <- tasa(vo, c("legislatura", "tercio"))[, grupo := "Cámara"]
    g_mes <- tasa(vo, c("legislatura", "grupo", "mes"))
    c_mes <- tasa(vo, c("legislatura", "mes"))[, grupo := "Cámara"]
    clave <- data.table::rbindlist(lapply(names(.PRESENCIA_CLAVE), function(k) {
        d <- vo[get(k) == TRUE]
        rbind(tasa(d, c("legislatura", "grupo")),
            tasa(d, "legislatura")[, grupo := "Cámara"], fill = TRUE)[,
            clave := k]
    }), fill = TRUE)
    # por bloque temático (simplificar): una votación
    # cuenta en un bloque si casa con alguno de sus temas CAP; los bloques, en
    # el orden en que aparecen en el CSV
    bloques <- unique(tm$bloque)
    tema <- data.table::rbindlist(lapply(seq_along(bloques), function(i) {
        cols <- tm_col[tm$bloque == bloques[i]]
        d <- vo[Reduce(`|`, lapply(cols, function(cl) get(cl)))]
        rbind(tasa(d, c("legislatura", "grupo")),
            tasa(d, "legislatura")[, grupo := "Cámara"], fill = TRUE)[,
            `:=`(cap = as.character(i), tema = bloques[i])]
    }), fill = TRUE)
    # votaciones ajustadas: votos sin emitir ≥ diferencia entre síes y noes
    nvg <- vo[, .(nv = sum(nv)), by = .(id, grupo)]
    aj <- vt[, .(id, legislatura, fecha, titulo, texto_expediente, a_favor,
        en_contra, margen = abs(a_favor - en_contra))]
    aj <- nvg[, .(nv_total = sum(nv)), by = id][aj, on = "id"]
    aj <- aj[!is.na(margen) & nv_total >= margen]
    g_aj <- nvg[aj[, .(id, legislatura, margen)], on = "id"][nv > 0,
        .(ajustadas = .N, ajustadas_supera = sum(nv >= margen)),
        by = .(legislatura, grupo)]
    c_aj <- aj[, .(ajustadas = .N), by = legislatura][, grupo := "Cámara"]
    lista_aj <- aj[order(-as.integer(as.Date(fecha)))][, head(.SD, 60),
        by = legislatura]
    lista_aj <- lapply(seq_len(nrow(lista_aj)), function(i) {
        r <- lista_aj[i]
        g <- nvg[id == r$id & nv > 0][order(-nv)]
        list(legislatura = r$legislatura, fecha = r$fecha, titulo = r$titulo,
            texto = substr(r$texto_expediente %||% "", 1, 220),
            a_favor = r$a_favor, en_contra = r$en_contra, margen = r$margen,
            sin_voto = r$nv_total,
            grupos = stats::setNames(as.list(g$nv), g$grupo))
    })
    # diputados por grupo y legislatura (para no comparar grupos de 3 con grupos
    # de 120)
    n_dip <- vo[, .(diputados = data.table::uniqueN(ente_id)),
        by = .(legislatura, grupo)]
    jsonlite::write_json(list(
        generado = .ahora(),
        nota = paste(
            "Votaciones sin voto registrado («No vota») en las votaciones",
            "nominales del Congreso.",
            "Desde 2020 el voto telemático cuenta como voto. Sin hora en los",
            "datos: tercio de la jornada por orden de votación."),
        legislaturas = intersect(orden_leg, unique(vo$legislatura)),
        total = n_dip[rbind(g_tot, c_tot, fill = TRUE),
            on = c("legislatura", "grupo")],
        dia_semana = rbind(g_dia, c_dia, fill = TRUE),
        tercio = rbind(g_ter, c_ter, fill = TRUE),
        mes = rbind(g_mes, c_mes, fill = TRUE), clave = clave, tema = tema,
        temas = data.frame(codigo_cap = as.character(seq_along(bloques)),
            tema = bloques,
            incluye = vapply(bloques,
                function(b) paste(tm$tema[tm$bloque == b], collapse = ", "),
                "")),
        ajustadas = rbind(g_aj, c_aj, fill = TRUE), ajustadas_lista = lista_aj),
    file.path(dir, "presencia_grupos.json"), dataframe = "rows",
    auto_unbox = TRUE, na = "null", digits = NA)
    message(sprintf(
        "Presencia: %d diputados · %d votaciones · %d grupos-legislatura",
        data.table::uniqueN(pd$ente_id), nrow(vt), nrow(g_tot)))
    invisible(nrow(pd))
}
