# =============================================================================
# promesas_hechos.R — Promesas y datos dichos en mítines y entrevistas (HECHOS)
#
# regla:promesa-hechos-v1 (sin verificar): para el contador de la ficha valen
# programas atribuibles, mítines y entrevistas. Nada se guarda en la base: se
# calcula al exportar las
# fichas (exportar_publico) a partir de `afirmacion` y de las reglas públicas.
#
# 1. Hablante seguro (una «voz N» sin identificar no cuenta):
#      mitin       orador con persona de la base en el JSON del mitin
#                  (protagonista o presentado: R/mitines.R) o protagonista del
#                  título de la pieza (regla:protagonista-v1)
#      entrevista  pieza tipo «entrevista» con protagonista en el título, o
#                  tramo localizado en un programa (pieza_tramo) cuyo invitado
#                  casa con una persona de la base; no cuentan los presentadores
#                  ni colaboradores fijos de la cadena
# 2. Afirmaciones de esas voces (tabla afirmacion):
#      promesa candidata   propuesta (regla:propuesta-v3); o predicción o
#                          mensaje con un compromiso de modelo/promesas/
#                          compromiso.csv y plazo explícito u objeto de
#                          objeto.csv.
#                          Todas pasan por modelo/promesas/bloqueo.csv
#                          (negación,
#                          condicional, cita, hipótesis; los anuncios de voto
#                          van a regla:anuncio-mismo-dia-v1, no son promesas)
#      dato                solo los que el contraste con series oficiales da por
#                          «coincide» (cierto). Lo que el triaje marca «no
#                          comprobable» no entra.
#    Sin comprobación todavía: la promesa sale «en_plazo» (no hay regla para
#    decidir su cumplimiento fuera del Gobierno). Cada una cuenta una vez por
#    persona y frase.
# =============================================================================

.PROMESA_HECHOS <- "regla:promesa-hechos-v1"

#' Promesas y datos de mítines y entrevistas de HECHOS
#'
#' @param mitin_dir Carpeta de los JSON de mítines exportados (orador y su
#'   persona).
#' @return Lista: `promesas` (ente_id, fecha, frase, origen
#'   «mitin»/«entrevista», tipo,
#'   objeto_tipo, plazo, plazo_literal, estado, regla, pieza_id, url, t, titulo,
#'   via)
#'   y `datos` (ente_id, fecha, frase, origen, resultado, pieza_id, url, t,
#'   titulo, via).
#' @noRd
promesas_hechos <- function(con, reglas = promesa_reglas(),
    mitin_dir = "web/datos/hechos/m") {
    q <- function(s, ...) DBI::dbGetQuery(con, s, ...)
    k <- .ent_claves(con)
    conocidos <- .ent_sin(medios_claves(con,
        alias = "modelo/medios/alias.csv")$clave)
    pz <- q("SELECT p.id, p.url, p.titulo, p.tipo_pieza, p.canal_id,
            substr(p.publicado_en, 1, 10) AS fecha, t.id AS transcripcion_id
        FROM pieza p
        JOIN transcripcion t ON t.fuente_id = p.fuente_id")
    # «voz N»: orden de primera aparición en la transcripción (como en las
    # afirmaciones)
    voz_n <- function(tid, h) {
        s <- q("SELECT t_inicio, hablante_local h
            FROM transcripcion_segmento
            WHERE transcripcion_id = ? AND hablante_local IS NOT NULL
            ORDER BY t_inicio", params = list(tid))
        match(h, unique(s$h))
    }
    H <- list()
    add <- function(...) H[[length(H) + 1]] <<- data.frame(...,
        stringsAsFactors = FALSE)
    # a) protagonista del título (mítines y entrevistas)
    pe <- pz[pz$tipo_pieza %in% c("mitin", "entrevista"), ]
    pr <- .hx_protagonista(con, pe, k)
    pr <- pr[!is.na(pr$voz_n), ]
    for (i in seq_len(nrow(pr))) {
        j <- match(pr$id[i], pe$id)
        add(
            tid = pe$transcripcion_id[j], voz = pr$voz_n[i],
            ente_id = pr$ente_id[i], desde = 0, hasta = Inf,
            pieza_id = pe$id[j], origen = pe$tipo_pieza[j],
            via = "protagonista del título (regla:protagonista-v1)"
        )
    }
    # b) oradores del mitin con persona de la base (R/mitines.R: presentación o
    # protagonista)
    for (f in list.files(mitin_dir, "\\.json$", full.names = TRUE)) {
        m <- jsonlite::read_json(f, simplifyVector = FALSE)
        j <- match(m$id, pz$id)
        if (is.na(j)) next
        for (o in m$oradores) if (!is.null(o$ente_id) &&
            grepl("^voz [0-9]+$", o$voz %||% ""))
            add(
                tid = pz$transcripcion_id[j],
                voz = as.integer(sub("voz ", "", o$voz)), ente_id = o$ente_id,
                desde = 0, hasta = Inf, pieza_id = m$id, origen = "mitin",
                via = if (identical(o$rol,
                    "protagonista")) "protagonista del mitin" else
                        "presentado en el mitin"
            )
    }
    # c) tramos de entrevista localizados en un programa (pieza_tramo): invitado
    # de la base, no presentador ni colaborador fijo
    tr <- q("SELECT pt.pieza_id, pt.transcripcion_id, pt.t_inicio, pt.t_fin,
            pt.hablante_local, pt.invitado, c.canal_id AS canal_corte
        FROM pieza_tramo pt
        JOIN pieza c ON c.id = pt.pieza_id
        WHERE pt.invitado IS NOT NULL AND pt.hablante_local IS NOT NULL")
    frec <- q("SELECT p.canal_id, pt.invitado
        FROM pieza_tramo pt
        JOIN pieza p ON p.id = pt.pieza_id
        WHERE pt.invitado IS NOT NULL
        GROUP BY 1, 2
        HAVING count(DISTINCT substr(p.publicado_en, 1, 10)) >= 4")
    for (i in seq_len(nrow(tr))) {
        db <- .ent_cotejar(tr$invitado[i], k)
        if (is.null(db)) next
        # seguro: nombre con tres palabras o más, o nombre que ya usa el casado
        # de medios (no «José Luis», «Pedro Fernández»)
        if (lengths(strsplit(.ent_sin(tr$invitado[i]), " ")) < 3 &&
            !.ent_sin(tr$invitado[i]) %in% conocidos) next
        if (tr$invitado[i] %in%
            frec$invitado[frec$canal_id == tr$canal_corte[i]] ||
            .ent_es_presentador(con, db$nombre, tr$canal_corte[i]) ||
            .ent_es_presentador(con, db$nombre, tr$canal_corte[i],
                "modelo/hechos/colaboradores.csv")) next
        vn <- voz_n(tr$transcripcion_id[i], tr$hablante_local[i])
        if (is.na(vn)) next
        add(
            tid = tr$transcripcion_id[i], voz = vn, ente_id = db$ente_id,
            desde = tr$t_inicio[i], hasta = tr$t_fin[i],
            pieza_id = tr$pieza_id[i], origen = "entrevista",
            via = "tramo localizado en el programa (cortes_localizar)"
        )
    }
    if (!length(H)) return(list(promesas = NULL, datos = NULL, otras = NULL))
    H <- do.call(rbind, H)
    H <- H[!duplicated(H[, c("tid", "voz", "ente_id", "desde", "hasta")]), ]
    # afirmaciones de esas voces
    a <- q(sprintf("SELECT id, substr(origen_id, 1, instr(origen_id, '#') - 1)
            AS tid, t_inicio, quien_literal, literal, tipo, estado,
            contrastado_por
        FROM afirmacion
        WHERE origen_tipo = 'transcripcion' AND substr(origen_id, 1,
            instr(origen_id, '#') - 1) IN (%s) AND tipo IN ('propuesta',
            'prediccion', 'mensaje', 'dato')", .lista_sql(unique(H$tid))))
    a$vn <- suppressWarnings(as.integer(sub("^voz ", "", a$quien_literal)))
    a <- a[!is.na(a$vn), ]
    j <- lapply(seq_len(nrow(a)),
        function(i) which(H$tid == a$tid[i] & H$voz == a$vn[i] & H$desde <=
            a$t_inicio[i] & H$hasta >= a$t_inicio[i]))
    a <- a[lengths(j) > 0, ]
    hj <- H[vapply(j[lengths(j) > 0], `[`, 0L, 1), ]
    x <- cbind(a, hj[, c("ente_id", "pieza_id", "origen", "via")])
    # la pieza con el vídeo: la del programa (tramos) o la propia
    pv <- pz[match(x$tid, pz$transcripcion_id), ]
    x$url <- pv$url
    x$titulo <- pv$titulo
    x$fecha <- pv$fecha
    x$pieza_hechos <- pv$id
    x$t <- round(x$t_inicio)
    # datos que confirma una serie oficial
    dt <- x[x$tipo == "dato" & x$estado == "coincide", ]
    datos <- if (nrow(dt)) data.frame(
        ente_id = dt$ente_id, fecha = dt$fecha, frase = dt$literal,
        origen = dt$origen, resultado = "cierto",
        pieza_id = dt$pieza_hechos, url = dt$url, t = dt$t, titulo = dt$titulo,
        via = dt$via, stringsAsFactors = FALSE
    )
    # el resto de lo dicho por voces identificadas (mensajes, predicciones,
    # datos aún sin contrastar): cuentan como «sin determinar»
    # (el triaje deja fuera lo no comprobable de los datos)
    otras <- x[x$tipo != "dato" | (x$estado == "pendiente"), ]
    # promesas candidatas
    x <- x[x$tipo != "dato" &
        !(x$estado == "no_comprobable" & x$contrastado_por %in%
            "regla:triaje-v1"), ]
    x <- x[lengths(strsplit(trimws(x$literal), "\\s+")) <= 70, ]
    ok <- logical(nrow(x))
    resto <- x$literal
    for (i in seq_len(nrow(x))) {
        if (any(.casa(reglas$bloqueo$patron, x$literal[i]))) next
        if (x$tipo[i] == "propuesta") {
            ok[i] <- TRUE
            next
        }
        cc <- .compromisos(x$literal[i], reglas)
        if (is.null(cc)) next
        resto[i] <- cc$resto[1]
        ok[i] <- TRUE
    }
    x <- x[ok, ]
    resto <- resto[ok]
    ot <- vapply(seq_len(nrow(x)), function(i) {
        o <- reglas$objeto$tipo[.casa(reglas$objeto$patron, resto[i])][1]
        if (is.na(o)) "otro" else o
    }, "")
    pl <- lapply(seq_len(nrow(x)), function(i) .plazo(x$literal[i], x$fecha[i]))
    plazo <- vapply(pl, function(p) p$plazo, NA_character_)
    plazo_l <- vapply(pl, function(p) p$literal, NA_character_)
    # predicciones y mensajes: hace falta plazo u objeto comprobable; las
    # propuestas ya traen su objeto (propuesta-v3)
    s <- x$tipo == "propuesta" | !is.na(plazo) | ot != "otro"
    x <- x[s, ]
    ot <- ot[s]
    plazo <- plazo[s]
    plazo_l <- plazo_l[s]
    out <- data.frame(
        ente_id = x$ente_id, fecha = x$fecha, frase = x$literal,
        origen = x$origen, tipo = x$tipo,
        objeto_tipo = ot, plazo = plazo, plazo_literal = plazo_l,
        estado = "en_plazo", regla = .PROMESA_HECHOS,
        pieza_id = x$pieza_hechos, url = x$url, t = x$t, titulo = x$titulo,
        via = x$via, stringsAsFactors = FALSE
    )
    if (nrow(out)) {
        out <- out[order(out$fecha), ]
        out <- out[!duplicated(paste(out$ente_id,
            gsub("[^a-z0-9 ]", "", .sin_tildes(out$frase)))), ]
    }
    otras <- otras[!otras$id %in% x$id[match(out$frase, x$literal)], ]
    otras <- if (nrow(otras)) data.frame(ente_id = otras$ente_id,
        origen = otras$origen, tipo = otras$tipo, stringsAsFactors = FALSE)
    list(promesas = out, datos = datos, otras = otras)
}
