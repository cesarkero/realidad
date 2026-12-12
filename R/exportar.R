# =============================================================================
# exportar.R  —  Exportación de lo publicable para la web estática
#
# Solo lee vistas v_publico_*:
#   - declaraciones y relaciones VERIFICADAS
#   - datos oficiales estructurados: vínculos (cargos, grupos),
#     intervenciones (metadatos, vídeo y página del Diario; sin texto) y
#     trayectoria de la biografía oficial (sin lo personal), votaciones
#     nominales y el voto de cada diputado con la posición de su grupo
#   - referencia (Wikidata/Commons, solo QID verificados): foto con autoría y
#     licencia, enlaces a perfiles públicos, año de nacimiento (solo el año:
#     minimización, R6 de notas/plan_juridico.md) y trayectoria
#   - por persona, un resumen para la cabecera de su ficha: declaraciones
#     verificadas, contrastes verificados por tipo, promesas por estado y
#     años por ámbito (ver trayectoria_resumen()) y recuento de votos
# Escribe:
#   - <dir>/*.parquet: conjuntos completos, descargables (datos abiertos),
#     con los filtros de R/publicar_filtros.R, su LEEME_datos.md y la fecha
#     en actualizado.txt (R/datos_abiertos.R)
#   - <dir>/personas.json + <dir>/p/<id>.json: índice ligero y una ficha por
#     persona, que la web carga bajo demanda (sin motor de consultas en el
#     navegador: una página estática debe abrir rápido)
#
# API pública:
#   exportar_publico()
# =============================================================================

# Referencias para las cifras de la cabecera de cada ficha: cómo se reparten
# entre los diputados los años en el Congreso y las votaciones nominales
# (mínimo, cuartiles, máximo), para situar a cada persona en una barra.
.exportar_referencias_ficha <- function(dir) {
    fs <- list.files(file.path(dir, "p"), pattern = "\\.json$",
        full.names = TRUE)
    r <- lapply(fs, function(f)
        jsonlite::fromJSON(f, simplifyVector = FALSE)$resumen)
    an <- vapply(r, function(x) as.numeric(x$anios_congreso %||% NA), 0)
    vt <- vapply(r, function(x) as.numeric(x$votos$total %||% NA), 0)
    q <- function(x) { x <- x[!is.na(x) & x > 0]
        list(n = length(x), min = min(x), q1 = unname(stats::quantile(x, .25)),
            mediana = stats::median(x), q3 = unname(stats::quantile(x, .75)),
            max = max(x)) }
    ap <- vapply(r, function(x) as.numeric(x$anios_parlamentario %||% NA), 0)
    jsonlite::write_json(list(anios_congreso = q(an),
        anios_parlamentario = q(ap), votos = q(vt)),
        file.path(dir, "ficha_referencias.json"), auto_unbox = TRUE, digits = 4)
}

# Filtro común de contacto: ningún correo electrónico
# llega a lo publicado.
.sin_correos <- function(x)
    gsub("[A-Za-z0-9._%+-]+@[A-Za-z0-9-]+(\\.[A-Za-z0-9-]+)*\\.[A-Za-z]{2,}",
        "[correo retirado]", x, perl = TRUE)

#' Exportar las vistas públicas a Parquet
#'
#' @param con Conexión DBI.
#' @param dir Carpeta de salida (la web lee de `web/datos`).
#' @param incluir_ejemplos Si `FALSE`, excluye entes y fuentes marcados como
#'   ejemplo (`es_ejemplo = 1`).
#' @param idiomas Reglas públicas de idiomas (`modelo/trayectoria/idiomas.csv`).
#' @param biografias Carpeta con los datos abiertos de diputados de cada
#'   legislatura, para el historial de la biografía oficial.
#' @param reglas,formacion Reglas públicas de trayectoria y de nivel de
#'   formación: la web enseña con qué regla se clasificó cada entrada.
#' @return Invisible: rutas escritas.
#' @export
exportar_publico <- function(con, dir = "web/datos", incluir_ejemplos = FALSE,
        reglas = "modelo/trayectoria/reglas.csv",
        formacion = "modelo/trayectoria/formacion.csv",
        idiomas = "modelo/trayectoria/idiomas.csv",
        biografias = "fuentes/CONGRESO/diputados") {
    if (!requireNamespace("arrow", quietly = TRUE))
        stop("Falta el paquete arrow.")
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    q <- function(sql) DBI::dbGetQuery(con, sql)

    dec <- q(paste0("SELECT * FROM v_publico_declaracion",
        if (!incluir_ejemplos)
        " WHERE fuente_id IN (SELECT id FROM fuente WHERE es_ejemplo = 0)"))
    # página oficial donde se ve la fuente (texto íntegro, vídeo de la
    # intervención); el archivo descargable solo si no hay página
    pag <- q(sprintf("SELECT d.id, i.url_texto, i.url_diferido
        FROM declaracion d
        JOIN intervencion i ON i.id = d.intervencion_id
        WHERE d.id IN (%s)", .lista_sql(dec$id)))
    dec$url_pagina <- pag$url_texto[match(dec$id, pag$id)]
    dec$url_video <- pag$url_diferido[match(dec$id, pag$id)]
    rel <- q("SELECT * FROM v_publico_relacion")
    rel <- rel[rel$declaracion_a %in% dec$id &
        (is.na(rel$declaracion_b) | rel$declaracion_b %in% dec$id), ]
    # Quién lo determinó (regla automática o persona) y enlace al hecho oficial
    rv <-
        q("SELECT id, verificado_por FROM relacion WHERE estado = 'verificada'")
    rel$automatico <- startsWith(rv$verificado_por[match(rel$id, rv$id)],
        "auto:")
    fh <- q(sprintf("SELECT id, url_original FROM fuente WHERE id IN (%s)",
        .lista_sql(unique(stats::na.omit(rel$fuente_hecho_id)))))
    rel$url_hecho <- fh$url_original[match(rel$fuente_hecho_id, fh$id)]
    # Quién lo determinó, en claro: la regla (las automáticas) y «sin
    # verificar» hasta que lo revise una persona
    vp <- rv$verificado_por[match(rel$id, rv$id)]
    rel$regla <- ifelse(rel$automatico, sub("^auto:", "regla:", vp),
        NA_character_)
    rel$verificacion <- ifelse(rel$automatico, "sin verificar",
        "verificada por una persona")
    ids_dec <- .lista_sql(dec$id)

    # Lista blanca de tipos de vínculo (también en la vista, migración 071):
    # nunca un parentesco
    vin <- q("SELECT * FROM v_publico_vinculo")
    vin <- vin[vin$tipo %in% .VINCULO_TIPOS, ]
    int <- q("SELECT * FROM v_publico_intervencion")
    # sin fecha de nacimiento completa, estado civil, hijos ni domicilio
    # (regla:trayectoria-personal-v2, modelo/publicar/trayectoria_excluir.csv)
    pat_personal <- .trayectoria_patron()
    tra <- q("SELECT * FROM v_publico_trayectoria")
    tra <- tra[!.es_personal(tra$texto_literal, pat_personal), ]
    img <- q("SELECT * FROM v_publico_imagen")
    enl <- q("SELECT * FROM v_publico_enlace")
    wdt <- q("SELECT * FROM v_publico_wd_trayectoria")
    wdd <- q("SELECT * FROM v_publico_wd_dato")
    # Nacimiento (P569): solo el año (minimización, R6 de
    # notas/plan_juridico.md)
    n <- wdd$propiedad == "P569"
    wdd$valor[n] <- substr(wdd$valor[n], 1, 4)
    pro <-
        q(sprintf(paste0("SELECT declaracion_id, plazo, estado FROM promesa ",
            "WHERE declaracion_id IN (%s)"), ids_dec))
    vtc <- q("SELECT * FROM v_publico_votacion")
    # Expediente de la iniciativa votada (para enlazar el asunto a su ficha
    # oficial):
    # texto del expediente de la votación == objeto de una iniciativa, casado
    # solo si el texto normalizado (>= 40 caracteres) lleva a un único
    # expediente.
    vtc$expediente <- .votacion_expediente(con, vtc)
    vto <- q("SELECT * FROM v_publico_voto")

    # Entes: todo el que aparece en algo publicado
    # y los «activos» de VERDAD (modelo/verdad/activos.csv), aunque aún no
    # tengan nada propio publicado
    act <- if (file.exists("modelo/verdad/activos.csv"))
        utils::read.csv("modelo/verdad/activos.csv",
            encoding = "UTF-8")$nombre else character(0)
    ids_act <- if (length(act))
        q(sprintf(paste0("SELECT id FROM ente WHERE tipo = 'persona' AND ",
            "nombre IN (%s)"), .lista_sql(act)))$id else character(0)
    ids_ente <- unique(c(dec$hablante_id, vin$ente_a, vin$ente_b,
        int$hablante_id, tra$ente_id, ids_act,
        # Altas de electos, Senado y Activos: ficha aunque aún no tengan nada
        q(paste0("SELECT ente_id FROM ente_identificador WHERE sistema IN ",
            "('candidato_2026', 'activos_tertulia')"))$ente_id,
        q(sprintf(paste0("SELECT ente_id FROM declaracion_sobre WHERE ",
            "declaracion_id IN (%s)"), ids_dec))$ente_id))
    entes <-
        q(sprintf(paste0("SELECT id, tipo, nombre, wikidata_qid, es_ejemplo ",
            "FROM ente WHERE id IN (%s)"),
            .lista_sql(ids_ente)))
    if (!incluir_ejemplos) entes <- entes[entes$es_ejemplo == 0, ]
    entes$es_ejemplo <- NULL
    vin <- vin[vin$ente_a %in% entes$id & vin$ente_b %in% entes$id, ]
    tra <- tra[tra$ente_id %in% entes$id, ]

    tablas <- list(
        declaraciones  = dec, relaciones     = rel, entes          = entes,
        vinculos       = vin, intervenciones = int, trayectoria    = tra,
        imagenes       = img,
        # ruta_local se usa para copiar las fotos; no se escribe en el parquet
        fotos_oficiales = if (DBI::dbExistsTable(con, "persona_foto"))
        q("SELECT * FROM v_publico_foto_oficial") else NULL,
        enlaces        = enl, wd_trayectoria = wdt, wd_datos       = wdd,
        promesas       = pro, votaciones     = vtc, votos          = vto,
        # Obra (BNE): sin descartadas ni ambiguas (homónimos), ni registros en
        # los que solo es destinatario u homenajeado (tratan de la persona, no
        # son suyos)
        obra = if (DBI::dbExistsTable(con, "obra"))
        q("SELECT ente_id, fuente, tipo, titulo, anio, fecha, editorial, lugar,
                isbn, rol, coincidencia, estado, url
            FROM obra
            WHERE estado <> 'descartada' AND coincidencia <> 'ambiguo' AND
                coalesce(rol, '') NOT IN ('destinatario', 'homenajeado')")
        else data.frame(ente_id = character(0)),
        # «activos»: las piezas de los medios que los nombran (título, medio,
        # fecha, enlace)
        # medios ocultos fuera, y los retirados por reserva de minería
        # (modelo/medios/tdm.csv), ni contenido ni enlace
        medios_activos = if (length(ids_act)) {
            m <- q(sprintf(
                "SELECT pe.ente_id, p.titulo, COALESCE(m.nombre, c.nombre) AS
                    medio, c.nombre AS programa, substr(p.publicado_en, 1, 10)
                    AS fecha, p.url, pe.campo, EXISTS (SELECT 1 FROM
                    transcripcion t WHERE t.fuente_id = p.fuente_id) AS
                    transcrita, p.canal_id
                FROM pieza_ente pe
                JOIN pieza p ON p.id = pe.pieza_id
                JOIN canal c ON c.id = p.canal_id
                LEFT JOIN ente m ON m.id = c.ente_id
                WHERE pe.ente_id IN (%s)%s
                ORDER BY p.publicado_en DESC",
                .lista_sql(ids_act), .sql_mostrable(con, "p.canal_id")))
            m <- m[.medio_decision(m$canal_id) != "retirar", ]
            m$canal_id <- NULL
            m
        } else data.frame(ente_id = character(0)),
        temas = q(sprintf("SELECT dt.declaracion_id, t.id AS tema_id, t.nombre,
                t.codigo_cap
            FROM declaracion_tema dt
            JOIN tema t ON t.id = dt.tema_id
            WHERE dt.declaracion_id IN (%s)", ids_dec)),
        sobre = q(sprintf("SELECT declaracion_id, ente_id FROM declaracion_sobre
                           WHERE declaracion_id IN (%s)", ids_dec)))
    # Hablantes excluidos (posibles menores, particulares sin cargo) y
    # retiradas: fuera de toda tabla y ficha; su nombre, sustituido donde lo
    # cite otra fila (regla:hablantes-excluidos-v1, R/publicar_filtros.R)
    ex <- hablantes_excluidos(con)
    tablas <- .aplicar_retiradas(.aplicar_exclusion(tablas, ex),
        .retiradas_leer())
    tablas$relaciones <- tablas$relaciones[tablas$relaciones$declaracion_a %in%
        tablas$declaraciones$id, ]

    # Parquet descargables: obra solo por ORCID o QID, redes personales solo
    # con cargo vigente, sin tablas vacías (R/publicar_filtros.R); sin rutas
    # internas ni correos. Un parquet que hoy no se escribe se borra.
    desc <- .tablas_descarga(tablas)
    unlink(file.path(dir, paste0(setdiff(names(tablas), names(desc)),
        ".parquet")))
    rutas <- file.path(dir, paste0(names(desc), ".parquet"))
    for (i in seq_along(desc)) { x <- desc[[i]]
        x <- x[setdiff(names(x), "ruta_local")]
        x[] <- lapply(x, function(v) if (is.character(v))
            .sin_correos(v) else v)
        arrow::write_parquet(x, rutas[i]) }
    # Historial de la biografía oficial (versiones por legislatura)
    ids <- DBI::dbGetQuery(con,
        paste0("SELECT valor, ente_id FROM ente_identificador WHERE sistema = ",
            "'congreso_diputado'"))
    bv <- if (dir.exists(biografias)) biografia_versiones(biografias) else NULL
    hist <- if (!is.null(bv)) {
        bv$ente_id <- ids$ente_id[match(bv$nombre, ids$valor)]
        rg <- trayectoria_reglas(reglas)
        # con enlace y sha256 de las dos versiones archivadas que se comparan
        # (fuentes de los datos abiertos de diputados)
        fu_bio <- DBI::dbGetQuery(con,
            paste0("SELECT url_original, sha256 FROM fuente WHERE ",
                "url_original LIKE '%opendata/diputados/%'"))
        lapply(split(bv[!is.na(bv$ente_id), ], bv$ente_id[!is.na(bv$ente_id)]),
            function(x) biografia_enlazar(biografia_historial(x, reglas = rg),
                x, fu_bio))
    } else list()
    hist <- .filtrar_historial(hist, pat_personal)
    # Títulos académicos: tesis en TESEO y cotejo con el RUCT (R/titulos.R)
    tit <- if (DBI::dbExistsTable(con, "titulo_teseo_consulta")) list(
        teseo = q(paste0("SELECT ente_id, motivo, textos, nombre_consulta, ",
            "resultado, nota, consultado_en FROM titulo_teseo_consulta")),
        tesis = q("SELECT t.ente_id, t.codigo, t.coincidencia,
                t.autor_registro, t.titulo, t.universidad, t.centro,
                t.departamento, t.programa, t.fecha_lectura, t.anio,
                t.directores, t.tribunal, t.calificacion, t.campo,
                t.universidad_coincide, t.edad_lectura, t.url, f.sha256
            FROM titulo_tesis t
            JOIN fuente f ON f.id = t.fuente_id
            WHERE t.estado <> 'descartada'
            ORDER BY t.anio"),
        ruct = q("SELECT ente_id, segmento, nivel, denominacion,
                universidad_declarada, anio_declarado, resultado, parecido,
                ruct_codigo, ruct_denominacion, ruct_estado,
                fecha_verificacion, fecha_extincion, creditos, url
            FROM titulo_ruct
            ORDER BY segmento"),
        # BOE: extravío de su título, funcionario de carrera o ejercicio en un
        # cuerpo (R/titulos_boe.R)
        boe = if (DBI::dbExistsTable(con, "titulo_boe")) q(
            "SELECT t.ente_id, t.tipo, t.fecha, t.titulo_doc,
                t.titulo_academico, t.cuerpo, t.exige, t.literal, t.url,
                f.sha256
            FROM titulo_boe t
            LEFT JOIN fuente f ON f.id = t.fuente_id
            WHERE t.estado = 'documentado'
            ORDER BY t.fecha") else NULL) else NULL
    # Promesas del Gobierno comprobadas con reglas (R/promesas.R): la frase es
    # literal del Diario de Sesiones o de la transcripción de La Moncloa
    # regla:programa-comprobar-v2: ausencia de norma ≠
    # incumplimiento; el CHECK de la tabla no admite el valor nuevo (migración
    # 059 propuesta)
    prom <- if (DBI::dbExistsTable(con, "promesa_candidata")) q("
        SELECT p.hablante_id AS ente_id, p.fecha, p.frase, p.objeto_tipo,
            p.plazo, p.plazo_literal, CASE WHEN p.estado = 'vencida' THEN
            'sin_evidencia' ELSE p.estado END AS estado, p.motivo,
            p.evidencia_tipo, p.evidencia_titulo, p.evidencia_fecha,
            p.evidencia_url, p.origen, COALESCE(f.url_original, o.url) AS
            fuente_url
        FROM promesa_candidata p
        LEFT JOIN intervencion x ON x.id = p.intervencion_id
        LEFT JOIN fuente f ON f.id = x.fuente_id
        LEFT JOIN transcripcion_oficial o ON o.id = p.transcripcion_id
        WHERE p.hablante_id IS NOT NULL AND p.estado IN ('cumplida',
            'en_curso', 'vencida', 'pendiente')
        ORDER BY p.fecha DESC") else NULL
    # Acervo de falsedades (R/falsedades.R): afirmación literal y pruebas
    # archivadas
    fal <- if (DBI::dbExistsTable(con, "falsedad")) {
        f <-
            q(paste0("SELECT id, ente_id, tema, afirmacion, ",
                "afirmacion_fuente, afirmacion_fecha, estado FROM falsedad"))
        p <-
            q(paste0("SELECT falsedad_id, tipo, literal, quien, medio, fecha, ",
                "url, sha256 FROM falsedad_prueba ORDER BY fecha"))
        if (nrow(f)) {
            f$pruebas <- lapply(f$id, function(i)
                p[p$falsedad_id == i, setdiff(names(p), "falsedad_id")])
            f } else NULL
    } else NULL
    # Declaraciones detectadas por regla, por tipo y resultado
    # (notas/plan_decisiones_previas.md):
    # anuncios de voto (contraste_candidato), promesas (promesa_candidata) y
    # datos afirmados (falsedad)
    det <- list(
        anuncios = if (DBI::dbExistsTable(con, "contraste_candidato")) q(
            "SELECT c.hablante_id ente_id, CASE WHEN c.estado = 'pendiente'
                    THEN 'pendiente' WHEN r.tipo = 'cumplimiento' THEN
                    'coherente' WHEN r.tipo = 'contradiccion' THEN 'contradice'
                    ELSE 'sin_determinar' END resultado
                FROM contraste_candidato c
                LEFT JOIN relacion r ON r.id = c.relacion_id
                WHERE c.hablante_id IS NOT NULL AND c.estado <>
                    'descartada'") else NULL,
        promesas = if (DBI::dbExistsTable(con, "promesa_candidata")) q(
            "SELECT hablante_id ente_id, CASE estado WHEN 'cumplida' THEN
                'cumplida' WHEN 'vencida' THEN 'sin_evidencia' WHEN
                'indeterminada' THEN 'sin_determinar' ELSE 'en_plazo' END
                resultado, CASE origen WHEN 'moncloa' THEN 'moncloa' ELSE
                'congreso' END origen
            FROM promesa_candidata
            WHERE hablante_id IS NOT NULL") else NULL,
        datos = if (DBI::dbExistsTable(con, "falsedad")) q(
            "SELECT ente_id, 'falso' resultado
            FROM falsedad
            WHERE estado IN ('reconocida', 'probada', 'senalada')") else NULL)
    # Mítines y entrevistas de HECHOS con hablante identificado
    # (regla:promesa-hechos-v1, R/promesas_hechos.R): sus promesas candidatas
    # (en plazo) y datos ciertos
    # suman a los contadores de arriba;
    # el resto de lo dicho por voces identificadas va a det$hechos$otras («sin
    # determinar»)
    ph <- tryCatch(promesas_hechos(con), error = function(e) {
        message("promesas_hechos: ", conditionMessage(e))
        NULL })
    if (!is.null(ph)) {
        if (NROW(ph$promesas))
            det$promesas <- rbind(det$promesas,
                data.frame(ente_id = ph$promesas$ente_id,
                    resultado = ph$promesas$estado,
                    origen = ph$promesas$origen))
        if (NROW(ph$datos))
            det$datos <- rbind(det$datos,
                data.frame(ente_id = ph$datos$ente_id,
                    resultado = ph$datos$resultado))
        det$hechos <- ph
    }
    # Programas electorales atribuidos (regla:programa-grupo-v1)
    prg <- .programa_atribucion(con)
    # El programa entero (también lo «sin determinar»), un fichero por programa:
    # la ficha lo carga
    # a demanda en «ver todo el programa»
    if (!is.null(prg)) {
        dir.create(file.path(dir, "programas"), showWarnings = FALSE)
        for (g in split(prg$pp, paste(prg$pp$legislatura, prg$pp$siglas)))
            jsonlite::write_json(list(legislatura = g$legislatura[1],
                siglas = g$siglas[1], programa = g$programa[1],
                programa_url = g$programa_url[1],
                promesas = g[order(g$pagina),
                    intersect(c("frase", "pagina", "estado", "motivo", "nota",
                        "tipo_d", "desenlace", "motivo_d", "cuenta_desenlace",
                        "ev_id", "ev_titulo", "ev_fecha", "ev_url", "plazo"),
                        names(g))]),
                file.path(dir, "programas",
                    sprintf("%s_%s.json", g$legislatura[1],
                        gsub("[^A-Za-z0-9]+", "_", g$siglas[1]))),
                na = "null", dataframe = "rows", auto_unbox = TRUE)
        # índice de programas publicados para la página Programas
        jsonlite::write_json(sort(sub("\\.json$", "",
            setdiff(list.files(file.path(dir, "programas"), "\\.json$"),
                c("indice.json", "estado_29n.json")))),
            file.path(dir, "programas", "indice.json"))
        # y los programas de partidos que no gobernaron
        # (R/programas_publicar.R); rehace indice.json
        tryCatch(programas_exportar_resto(con), error = function(e)
            message("Programas sin Gobierno: ", conditionMessage(e)))
    }
    # Estudios por etapa con la titularidad del centro (persona_estudio)
    est <- .estudios_fichas(con)
    # sin el colegio de la infancia ni lo personal (mismas reglas que la
    # trayectoria, regla:trayectoria-personal-v2)
    if (!is.null(est)) est <- lapply(est, function(e)
        e[!.es_personal(e$literal, pat_personal), , drop = FALSE])
    .exportar_fichas(con, dir, .tablas_publicables(tablas), reglas, formacion,
        idiomas, hist, tit, prom, fal, det, prg, est, nombres_fuera = ex$nombres)
    .exportar_referencias_ficha(dir)
    # fecha de exportación (también en el LEEME del paquete descargable)
    fecha <- .ahora()
    writeLines(fecha, file.path(dir, "actualizado.txt"))
    datos_abiertos_documentar(desc, dir, fecha)
    message("Exportado: ", paste(sprintf("%s (%d)", names(desc),
        vapply(desc, nrow, integer(1))), collapse = ", "))
    invisible(rutas)
}

# Índice de personas con algo publicado y una ficha JSON por persona.
# `con` como argumento, no de la sesión global, para que funcione fuera de
# diario.R (p. ej. en la minibase de demostración)
.exportar_fichas <- function(con, dir, t, reglas, formacion, idiomas,
        hist = list(), tit = NULL, prom = NULL, fal = NULL, det = NULL,
        prg = NULL, est = NULL, nombres_fuera = character(0)) {
    pat_fuera <- .nombres_patron(nombres_fuera)
    # se escriben aparte y se cambian de golpe al final: la publicación de
    # cada hora, que copia p/ en espejo, nunca ve la carpeta a medias
    # («_zz_*» no se publica, procesos/40_publicar/excluir.txt)
    dir_fin <- file.path(dir, "p")
    dir_p <- file.path(dir, "_zz_p_nuevo")
    unlink(dir_p, recursive = TRUE)
    dir.create(dir_p)
    n_int <- table(t$intervenciones$hablante_id)
    n_dec <- table(t$declaraciones$hablante_id)
    per <- t$entes[t$entes$tipo == "persona", ]
    per$intervenciones <- as.integer(n_int[per$id])
    per$intervenciones[is.na(per$intervenciones)] <- 0L
    per$declaraciones  <- as.integer(n_dec[per$id])
    per$declaraciones[is.na(per$declaraciones)] <- 0L
    # Ámbito para el buscador: estatal (escaño en las Cortes) y autonomías
    # cuyo parlamento cita su biografía oficial
    # (modelo/autonomias/parlamentos.csv).
    # xv: diputado/a de la legislatura estatal en curso (la persona al azar)
    v <- t$vinculos
    per$estado <- per$id %in% v$ente_a[v$tipo %in% c("diputado", "senador")]
    per$xv <- per$id %in%
        v$ente_a[v$tipo == "diputado" & grepl("^Leg\\. XV( |$)", v$detalle)]
    pa <- utils::read.csv("modelo/autonomias/parlamentos.csv",
        encoding = "UTF-8", stringsAsFactors = FALSE)
    tr <- t$trayectoria[t$trayectoria$ambito != "personal",
        c("ente_id", "texto_literal")]
    aut <- lapply(seq_len(nrow(pa)), function(i)
        unique(tr$ente_id[grepl(pa$patron[i], tr$texto_literal,
            ignore.case = TRUE, perl = TRUE)]))
    per$autonomias <- lapply(per$id, function(id)
        pa$comunidad[vapply(aut, function(a) id %in% a, NA)])
    # activos: personas sin cargo con gran altavoz (modelo/verdad/activos.csv)
    act <- if (file.exists("modelo/verdad/activos.csv"))
        tolower(utils::read.csv("modelo/verdad/activos.csv",
            encoding = "UTF-8")$nombre) else character(0)
    per$activo <- tolower(per$nombre) %in% act
    per <- per[order(per$nombre),
        c("id", "nombre", "wikidata_qid", "intervenciones", "declaraciones",
            "estado", "xv", "autonomias", "activo")]
    jsonlite::write_json(per, file.path(dir, "personas.json"), na = "null",
        dataframe = "rows")

    nombre <- setNames(t$entes$nombre, t$entes$id)
    vin <- t$vinculos
    vin$entidad <- unname(nombre[vin$ente_b])
    int <- t$intervenciones[order(t$intervenciones$sesion,
        t$intervenciones$hora_inicio, decreasing = TRUE), ]
    dec <- t$declaraciones
    tra <- t$trayectoria[order(t$trayectoria$orden), ]
    # mandatos de Infoelectoral en la trayectoria (R/trayectoria_mandatos.R,
    # regla:infoelectoral-*); las fichas sin mandatos llevan regla NA
    tra$regla <- NA_character_
    tra$sha256 <- NA_character_
    mand <- trayectoria_mandatos(con, per$id, vin)
    if (nrow(mand)) tra <- rbind(tra, mand[, names(tra)])
    # Contrastes: relaciones verificadas cuya declaración de partida es de la
    # persona
    rel <- t$relaciones
    rel$hablante_id <- dec$hablante_id[match(rel$declaracion_a, dec$id)]
    pro <- t$promesas
    pro$hablante_id <- dec$hablante_id[match(pro$declaracion_id, dec$id)]
    por <- function(df, col) split(df, factor(df[[col]], levels = per$id))
    v_p <- por(vin, "ente_a")
    i_p <- por(int, "hablante_id")
    d_p <- por(dec, "hablante_id")
    t_p <- por(tra, "ente_id")
    r_p <- por(rel, "hablante_id")
    p_p <- por(pro, "hablante_id")
    w_p <- por(t$wd_trayectoria[order(t$wd_trayectoria$desde), ], "ente_id")
    ob <- t$obra[t$obra$ente_id %in% per$id, , drop = FALSE]
    if (nrow(ob)) ob <- ob[order(ob$anio, decreasing = TRUE, na.last = TRUE), ]
    ob_p <- por(ob, "ente_id")
    l_p <- por(t$enlaces, "ente_id")
    img <- t$imagenes[!duplicated(t$imagenes$ente_id), ]
    # copia propia de la foto de Commons, sin cookies de terceros
    # (R/fotos_commons.R)
    img$url_miniatura <- .foto_local(img$url_miniatura, img$autor, img$licencia,
        img$url_pagina)
    # Foto oficial (Congreso, Senado o La Moncloa, con reutilización permitida):
    # se sirve una copia sin alterar desde datos/fotos/
    fo <- t$fotos_oficiales
    if (!is.null(fo) && nrow(fo)) {
        fo <- fo[!duplicated(fo$ente_id) & fo$ente_id %in% per$id &
            file.exists(fo$ruta_local), ]
        dir.create(file.path(dir, "fotos"), showWarnings = FALSE)
        fo$src <- sprintf("datos/fotos/%s.%s", fo$ente_id,
            tools::file_ext(fo$ruta_local))
        destino <- file.path(dir, "fotos", basename(fo$src))
        nueva <- !file.exists(destino)
        file.copy(fo$ruta_local[nueva], destino[nueva])
    }
    fecha <- function(p) { x <- t$wd_datos[t$wd_datos$propiedad == p, ]
        x <- x[!duplicated(x$ente_id), ]
        setNames(x$valor, x$ente_id) }
    nac <- fecha("P569")
    def <- fecha("P570")
    ti_p <- if (!is.null(tit)) lapply(tit, por, "ente_id")
    # Declaraciones de Intereses Económicos (R/intereses.R): PDF y filas
    # legibles por OCR
    int_d <- if (DBI::dbExistsTable(con, "interes_declaracion"))
        por(DBI::dbGetQuery(con,
        "SELECT ente_id, id, legislatura, url, fecha, ocr_estado, EXISTS
            (SELECT 1 FROM interes_actividad a WHERE a.declaracion_id = d.id)
            con_filas
        FROM interes_declaracion d
        ORDER BY fecha DESC"), "ente_id")
    int_a <- if (DBI::dbExistsTable(con, "interes_actividad"))
        por(DBI::dbGetQuery(con,
        "SELECT a.ente_id, a.declaracion_id, a.periodo, a.empleador, a.sector,
            a.descripcion, a.confianza
        FROM interes_actividad a
        ORDER BY a.declaracion_id, a.fila"), "ente_id")
    # Cargos en sociedades del BORME (R/borme.R: borme_exportar, regla
    # borme-cruce-v6), ya filtrados para publicar
    merc <- if (file.exists("data/borme/publicable.json"))
        jsonlite::fromJSON("data/borme/publicable.json",
            simplifyVector = FALSE)$personas else list()
    intereses_de <- function(id) {
        d <- int_d[[id]]
        if (is.null(d) || !nrow(d)) return(NULL)
        a <- int_a[[id]]
        list(declaraciones = d[,
            c("id", "legislatura", "url", "fecha", "ocr_estado", "con_filas")],
            actividades = if (!is.null(a) && nrow(a))
            a[, setdiff(names(a), "ente_id")] else NULL)
    }
    titulos_de <- function(id) {
        if (is.null(ti_p)) return(NULL)
        te <- ti_p$teseo[[id]]
        ts <- ti_p$tesis[[id]]
        ru <- ti_p$ruct[[id]]
        bo <- if (!is.null(ti_p$boe)) ti_p$boe[[id]] else NULL
        if (!nrow(te) && !nrow(ts) && !nrow(ru) && !NROW(bo)) return(NULL)
        list(teseo = if (nrow(te))
            c(as.list(te[1, setdiff(names(te), c("ente_id", "textos"))]),
                list(textos = jsonlite::fromJSON(te$textos[1]))) else NULL,
            tesis = ts[, setdiff(names(ts), "ente_id"), drop = FALSE],
            ruct = ru[, setdiff(names(ru), "ente_id"), drop = FALSE],
            boe = if (NROW(bo))
            bo[, setdiff(names(bo), "ente_id"), drop = FALSE] else NULL)
    }
    # Votos: cada uno con su votación; «distinto» = Sí/No/Abstención distinto
    # de la posición mayoritaria de su grupo en esa votación
    vt <- t$votaciones
    vo <- t$votos[t$votos$ente_id %in% per$id, ]
    k <- match(vo$votacion_id, vt$id)
    vo$fecha <- vt$fecha[k]
    vo$fuente_url <- vt$fuente_url[k]
    vo$asunto <- ifelse(is.na(vt$texto_expediente[k]), vt$titulo[k],
        vt$texto_expediente[k])
    vo$votacion <- sprintf("%s/%s", vt$sesion[k], vt$numero[k])
    vo$expediente <- vt$expediente[k]
    vo$legislatura <- vt$legislatura[k]
    vo$parte <- trimws(paste(ifelse(is.na(vt$titulo_subgrupo[k]), "",
        vt$titulo_subgrupo[k]),
        ifelse(is.na(vt$texto_subgrupo[k]), "", vt$texto_subgrupo[k])))
    vo$distinto <- !is.na(vo$posicion_grupo) & vo$voto != "No vota" & vo$voto !=
        vo$posicion_grupo
    vo <- vo[order(vo$fecha, decreasing = TRUE), ]
    o_p <- por(vo, "ente_id")
    col_voto <- c("fecha", "votacion", "parte", "asunto", "voto", "grupo",
        "posicion_grupo", "fuente_url", "expediente", "legislatura")
    cuenta <- function(x, niveles) as.list(table(factor(x, niveles)))
    reglas_f <- trayectoria_reglas_formacion(formacion)
    reglas_i <- trayectoria_reglas_idiomas(idiomas)
    reglas_s <- trayectoria_reglas_sector()
    # sector de cada entrada profesional (sector.csv); el resto, sin sector
    con_sector <- function(t) {
        if (is.null(t)) return(t)
        s <- if (nrow(t)) trayectoria_sector(t$texto_literal, reglas_s)
        else data.frame(sector = character(0), vinculo = character(0),
            situacion = character(0), organismo = character(0))
        s[t$ambito != "profesional", ] <- NA
        cbind(t, s)
    }
    # Grupo parlamentario → partido (regla:partido-por-grupo-v1)
    gp <- utils::read.csv("modelo/metapolitica/grupos_partido.csv",
        colClasses = "character", encoding = "UTF-8")
    jsonlite::write_json(gp[, c("patron", "familia")],
        file.path(dir, "grupos_partido.json"), dataframe = "rows")
    # Insignias de partido: formaciones por las que salió elegido/a (Congreso
    # y Senado), con el color de su familia (modelo/metapolitica/familias.csv)
    fam <- utils::read.csv("modelo/metapolitica/familias.csv",
        colClasses = "character", encoding = "UTF-8")
    partidos_de <- function(v) {
        e <- v[v$tipo == "electo_por" & !is.na(v$entidad), ]
        if (!nrow(e)) return(NULL)
        # una insignia por familia (PSOE, PSE-EE-PSOE y PSC son la misma); las
        # formaciones fuera de las familias, cada una la suya
        e$familia <- .familia_de(e$entidad, fam)
        e$clave <- ifelse(e$familia == "Otros", e$entidad, e$familia)
        g <- do.call(rbind, lapply(split(e, e$clave), function(x) data.frame(
            sigla = x$clave[1], familia = x$familia[1],
            variantes = paste(unique(x$entidad), collapse = " · "),
            desde = min(x$desde, na.rm = TRUE), hasta = if (any(is.na(x$hasta)))
            NA_character_ else max(x$hasta))))
        g$color <- fam$color[match(g$familia, fam$familia)]
        g[order(g$desde), ]
    }
    # Militancia según Wikidata (P102, referencia): partido y años, del extracto
    # del volcado; para la línea de cargos fuera de las Cortes
    mil <- tryCatch({
        d <- .wd_personas_decl()
        d <- d[d$prop == "P102" & d$qid %in% stats::na.omit(per$wikidata_qid), ]
        eti <- .wd_etiquetas(unique(d$valor))
        data.frame(qid = d$qid,
            partido = ifelse(is.na(eti[d$valor]), d$valor,
                unname(eti[d$valor])), partido_qid = d$valor,
            desde = substr(d$inicio, 1, 4), hasta = substr(d$fin, 1, 4))
    }, error = function(e) data.frame(qid = character(0)))
    # no son partidos: independiente (Q327591), «nada» (Q154242) y Q58454946
    mil <- mil[!mil$partido_qid %in% c("Q327591", "Q154242", "Q58454946"), ]
    m_p <- split(mil,
        factor(mil$qid, levels = unique(stats::na.omit(per$wikidata_qid))))
    for (id in per$id) {
        v <- v_p[[id]]
        resumen <- c(list(
            declaraciones = nrow(d_p[[id]]),
            declaraciones_auto = sum(d_p[[id]]$nivel == 1, na.rm = TRUE),
            contrastes = cuenta(r_p[[id]]$tipo,
                c("contradiccion", "incumplimiento",
                    "cumplimiento", "rectificacion")),
            promesas = cuenta(p_p[[id]]$estado,
                c("sin_evaluar", "en_curso", "paralizada",
                    "cumplida", "parcial", "incumplida"))),
            trayectoria_resumen(t_p[[id]],
                v[v$tipo == "diputado", c("desde", "hasta")],
                w_p[[id]], nac[id], def[id], senador = v[v$tipo == "senador",
                    c("desde", "hasta")],
                # actividades de la Declaración de Intereses con la fecha de su
                # declaración
                die = if (!is.null(int_a[[id]]) && nrow(int_a[[id]]))
                transform(int_a[[id]],
                    fecha = int_d[[id]]$fecha[match(int_a[[id]]$declaracion_id,
                        int_d[[id]]$id)])))
        # un título que es una falsedad reconocida o probada no cuenta
        tf <- t_p[[id]]
        if (!is.null(fal) && !is.null(tf)) tf <- tf[!tf$texto_literal %in%
            fal$afirmacion[fal$ente_id == id & fal$tema == "titulo" &
                fal$estado %in% c("reconocida", "probada")], ]
        resumen$formacion <- trayectoria_formacion(tf, reglas_f)
        if (!is.null(det)) {
            k <- function(x, niveles) { r <- x$resultado[x$ente_id == id]
                as.list(stats::setNames(vapply(niveles, function(n) sum(r == n),
                    0L), niveles)) }
            resumen$detectadas <- list(
                anuncios = k(det$anuncios,
                    c("coherente", "contradice", "sin_determinar",
                        "pendiente")),
                promesas = k(det$promesas,
                    c("cumplida", "incumplida", "sin_determinar", "en_plazo",
                        "sin_evidencia")),
                datos = k(det$datos, c("cierto", "falso")),
                rectifica = sum(r_p[[id]]$tipo == "rectificacion",
                    na.rm = TRUE))
            # Origen de lo detectado: Congreso (anuncios
            # de voto y promesas del Diario), La Moncloa, mitin y
            # entrevista (HECHOS, regla:promesa-hechos-v1: promesas, datos
            # ciertos y otras afirmaciones de voces identificadas);
            # el programa se cuenta aparte (más abajo, programa$*)
            h <- det$hechos
            hn <- function(df, o) if (is.null(df))
                0L else sum(df$ente_id == id & df$origen == o)
            ho <- function(o)
                list(promesas = hn(h$promesas, o), datos = hn(h$datos, o),
                    otras = hn(h$otras, o))
            pc <- function(o) if (is.null(det$promesas))
                0L else sum(det$promesas$ente_id == id & det$promesas$origen ==
                    o)
            resumen$detectadas$origen <- list(
                congreso = sum(unlist(resumen$detectadas$anuncios)) +
                pc("congreso"), moncloa = pc("moncloa"),
                mitin = sum(unlist(ho("mitin"))),
                entrevista = sum(unlist(ho("entrevista"))))
            resumen$detectadas$hechos <- list(mitin = ho("mitin"),
                entrevista = ho("entrevista"))
        }
        # Programa electoral de su grupo o de su Gobierno
        # (regla:programa-grupo-v1): «vencida» (solo objetivos medidos con
        # indicador
        # oficial y no alcanzados) cuenta como incumplida; «sin_evidencia»
        # (ausencia de norma con ese nombre en el BOE)
        # NO es incumplida: va aparte, en gris; «sin_gobierno» no se exporta
        # (quien no gobernó no podía completarlo)
        programa_de <- NULL
        # mandato en vigor (para que la web sepa si una promesa dicha sigue en
        # plazo)
        if (!is.null(prg))
            resumen$mandato <- list(vigente = prg$vigente,
                disolucion = prg$disolucion)
        if (!is.null(prg)) {
            a <- prg$atrib[prg$atrib$ente_id == id, ]
            if (nrow(a)) {
                x <- merge(a, prg$pp, by = c("legislatura", "siglas"))
                n <- function(e) sum(x$estado %in% e)
                resumen$detectadas$programa <- list(cumplida = n("cumplida"),
                    incumplida = n("vencida"),
                    sin_determinar = n("indeterminada"),
                    en_plazo = n("en_plazo"),
                    sin_evidencia = n("sin_evidencia"),
                    cumplida_propuesta = n("cumplida_propuesta"))
                # solo lo que tiene resultado o plazo (las «sin determinar» son
                # cientos por persona y taparían lo demás)
                resumen$detectadas$origen$programa <-
                    resumen$detectadas$programa$cumplida +
                    resumen$detectadas$programa$incumplida +
                    resumen$detectadas$programa$en_plazo
                # desenlace por tipo: lo que cuenta en cumple /
                # incumple es solo lo que pasa el umbral de su tipo
                if ("desenlace" %in% names(x)) {
                    dd <- function(e, cuenta = TRUE)
                        sum(x$desenlace %in% e &
                            (!cuenta | x$cuenta_desenlace %in% 1), na.rm = TRUE)
                    resumen$detectadas$programa_d <-
                        list(cumplida = dd("cumplida"),
                            incumplida = dd("incumplida"),
                            parcial = dd("parcial"),
                            vencida = dd("vencida", FALSE),
                            en_plazo = dd("en_plazo", FALSE),
                            no_medible = dd("no_medible", FALSE),
                            sin_acto = dd("sin_acto", FALSE),
                            sin_cuenta = sum(x$desenlace %in%
                                c("cumplida", "incumplida", "parcial") &
                                !(x$cuenta_desenlace %in% 1), na.rm = TRUE))
                    resumen$detectadas$origen$programa <-
                        with(resumen$detectadas$programa_d, cumplida +
                            incumplida + parcial + vencida + en_plazo)
                }
                pr_r <- do.call(rbind,
                    lapply(split(x, paste(x$legislatura, x$siglas, x$papel)),
                        function(g) data.frame(
                            legislatura = g$legislatura[1],
                            siglas = g$siglas[1],
                            papel = g$papel[1], etiqueta = g$etiqueta[1],
                            programa = g$programa[1],
                            programa_url = g$programa_url[1],
                            cumplida = sum(g$estado == "cumplida"),
                            incumplida = sum(g$estado == "vencida"),
                            sin_determinar = sum(g$estado == "indeterminada"),
                            en_plazo = sum(g$estado == "en_plazo"),
                            sin_evidencia = sum(g$estado == "sin_evidencia"),
                            cumplida_propuesta = sum(g$estado ==
                                "cumplida_propuesta"),
                            d_cumplida = if ("desenlace" %in% names(g))
                            sum(g$desenlace %in% "cumplida" &
                                g$cuenta_desenlace %in% 1) else NA,
                            d_incumplida = if ("desenlace" %in% names(g))
                            sum(g$desenlace %in% "incumplida" &
                                g$cuenta_desenlace %in% 1) else NA,
                            d_parcial = if ("desenlace" %in% names(g))
                            sum(g$desenlace %in% "parcial" &
                                g$cuenta_desenlace %in%
                                1) else NA,
                            d_vencida = if ("desenlace" %in% names(g))
                            sum(g$desenlace %in% "vencida") else NA,
                            d_en_plazo = if ("desenlace" %in% names(g))
                            sum(g$desenlace %in% "en_plazo") else NA,
                            d_no_medible = if ("desenlace" %in% names(g))
                            sum(g$desenlace %in% "no_medible") else NA,
                            d_sin_acto = if ("desenlace" %in% names(g))
                            sum(g$desenlace %in% "sin_acto") else NA)))
                con_d <- "desenlace" %in% names(x)
                pl <- x[if (con_d) x$desenlace %in%
                    c("cumplida", "incumplida", "parcial", "vencida",
                        "en_plazo", "sin_acto") else
                    x$estado != "indeterminada",
                    c("legislatura", "siglas", "papel", "etiqueta", "frase",
                        "pagina", "estado", "motivo", "nota",
                        "evidencia_url", "evidencia_titulo", "evidencia_fecha",
                        "programa", "programa_url",
                        if (con_d) c("tipo_d", "desenlace", "motivo_d",
                            "expl_d", "cuenta_desenlace", "ev_id", "ev_titulo",
                            "ev_fecha", "ev_url", "plazo"))]
                programa_de <- list(resumen = pr_r[order(match(pr_r$legislatura,
                    .LEGISLATURAS), decreasing = TRUE), ],
                    promesas = pl[order(if (con_d)
                        !(pl$desenlace %in% "incumplida") else pl$estado !=
                        "vencida", -match(pl$legislatura, .LEGISLATURAS)), ])
            }
        }
        estudios_de <- if (!is.null(est)) est[[id]] else NULL
        if (NROW(estudios_de))
            resumen$estudios <- as.list(table(estudios_de$titularidad))
        resumen$idiomas <- trayectoria_idiomas(t_p[[id]], reglas_i)
        ts <- con_sector(t_p[[id]])
        if (!is.null(ts) && any(ts$ambito == "profesional")) {
            pr <- ts[ts$ambito == "profesional", ]
            # años por sector: solo entradas con fechas; la excedencia no es
            # trabajo
            an <- function(k)
                sort(.anios_vector(pr$anios[k & is.na(pr$situacion)]))
            fp <- pr[pr$vinculo %in%
                c("funcionario", "interino", "juez_fiscal",
                    "personal_laboral"), ]
            resumen$sector <- list(
                n = as.list(table(factor(pr$sector,
                    c("publico", "privado", "no_consta")))),
                anios = list(publico = I(an(pr$sector == "publico")),
                    privado = I(an(pr$sector == "privado")),
                    no_consta = I(an(pr$sector == "no_consta"))),
                funcion_publica = if (nrow(fp))
                list(vinculo = fp$vinculo[1],
                    situacion = fp$situacion[!is.na(fp$situacion)][1] %||% NA,
                    texto = fp$texto_literal[1]) else NULL)
        }
        o <- o_p[[id]]
        resumen$votos <- c(list(total = nrow(o),
            con_posicion = sum(!is.na(o$posicion_grupo) & o$voto != "No vota"),
            distintos = sum(o$distinto)),
            cuenta(o$voto, c("Sí", "No", "Abstención", "No vota")))
        im <- img[img$ente_id == id,
            c("qid", "url_miniatura", "url_pagina", "autor", "licencia",
                "licencia_url")]
        jsonlite::write_json(list(
            resumen = resumen, imagen = if (nrow(im)) as.list(im) else NULL,
            foto_oficial = if (!is.null(fo) && any(fo$ente_id == id))
            as.list(fo[fo$ente_id == id,
                c("src", "sistema", "url", "url_pagina", "autor", "condiciones",
                    "condiciones_url", "capturado_en",
                    "actualizado_fuente")][1, ]),
            nacimiento = unname(substr(nac[id], 1, 4)),
            defuncion = unname(def[id]),
            enlaces = l_p[[id]][, c("tipo", "url", "propiedad")],
            wikidata = w_p[[id]][,
                c("propiedad", "item_qid", "etiqueta", "desde", "hasta",
                    "ambito", "referencias")],
            militancia = { q <- per$wikidata_qid[per$id == id]
                if (!is.na(q) && NROW(m_p[[q]]))
                    m_p[[q]][, c("partido", "partido_qid", "desde", "hasta")] },
            cargos = v[order(v$desde, decreasing = TRUE),
                c("tipo", "entidad", "desde", "hasta", "detalle",
                    "fuente_url")],
            trayectoria = if (!is.null(t_p[[id]]))
            transform(con_sector(t_p[[id]])[,
                c("texto_literal", "anios", "ambito", "regla_orden",
                    "fuente_url", "regla", "sha256",
                    "sector", "vinculo", "situacion", "organismo")],
                prueba = trayectoria_prueba(t_p[[id]])),
            biografia_historial = hist[[id]], titulos = titulos_de(id),
            intereses = intereses_de(id),
            mercantil = merc[[id]],
            declaraciones = d_p[[id]][,
                c("texto_literal", "contexto_antes", "contexto_despues",
                    "nivel",
                    "url_original", "url_pagina", "url_video", "url_wayback",
                    "t_inicio",
                    "pagina", "fecha_publicacion", "fuente_titulo")],
            contrastes = if (!is.null(r_p[[id]]) && nrow(r_p[[id]])) {
                r <- r_p[[id]]
                k <- match(r$declaracion_a, dec$id)
                r$texto_literal <- dec$texto_literal[k]
                r$contexto_antes <- dec$contexto_antes[k]
                r$fecha <- dec$fecha_publicacion[k]
                r$url_original <- ifelse(is.na(dec$url_pagina[k]),
                    dec$url_original[k], dec$url_pagina[k])
                r <- r[order(r$tipo != "contradiccion", r$fecha,
                    decreasing = c(FALSE, TRUE), method = "radix"), ]
                r[, c("tipo", "descripcion", "texto_literal", "contexto_antes",
                    "fecha", "url_original", "url_hecho", "automatico")]
            },
            partidos = if (!is.null(v) && nrow(v)) partidos_de(v),
            falsedades = if (!is.null(fal) && any(fal$ente_id == id))
            fal[fal$ente_id == id, setdiff(names(fal), c("ente_id", "id"))],
            programa = programa_de,
            estudios = if (NROW(estudios_de)) estudios_de,
            promesas_comprobadas = if (!is.null(prom) &&
                    any(prom$ente_id == id))
            prom[prom$ente_id == id, setdiff(names(prom), "ente_id")],
            # dichas en mítines y entrevistas (regla:promesa-hechos-v1): minuto
            # en HECHOS (url del vídeo + t)
            promesas_hechos = if (!is.null(det$hechos$promesas) &&
                    any(det$hechos$promesas$ente_id == id))
            det$hechos$promesas[det$hechos$promesas$ente_id == id,
                setdiff(names(det$hechos$promesas), "ente_id")],
            votos_distintos = o[o$distinto, col_voto],
            votos_recientes = utils::head(o[, col_voto], 10),
            medios = if (!is.null(t$medios_activos) &&
                    any(t$medios_activos$ente_id == id))
            t$medios_activos[t$medios_activos$ente_id == id,
                setdiff(names(t$medios_activos), "ente_id")],
            obra = if (nrow(ob))
            ob_p[[id]][,
                c("fuente", "tipo", "titulo", "anio", "fecha", "editorial",
                    "lugar", "isbn",
                    "rol", "coincidencia", "estado", "url")],
            intervenciones = i_p[[id]][,
                c("sesion", "organo", "cargo", "asunto", "n_iniciativas",
                    "url_video", "url_pdf")]),
            file.path(dir_p, paste0(id, ".json")), na = "null", null = "null",
            dataframe = "rows", auto_unbox = TRUE)
        .f <- file.path(dir_p, paste0(id, ".json"))
        .l <- readLines(.f, warn = FALSE, encoding = "UTF-8")
        # ni correos ni nombres de hablantes excluidos (red de seguridad)
        if (any(grepl("@", .l, fixed = TRUE)) || (!is.null(pat_fuera) &&
                any(grepl(pat_fuera, .l, ignore.case = TRUE, perl = TRUE))))
            writeLines(.retirar_nombres(.sin_correos(.l), nombres_fuera), .f,
                useBytes = TRUE)
    }
    unlink(dir_fin, recursive = TRUE)
    if (!file.rename(dir_p, dir_fin))
        stop("No se pudo mover ", dir_p, " a ", dir_fin)
    message("Fichas: ", nrow(per), " personas")
}

# Valores → lista SQL literal para IN (...). Recibe también URL y cuentas de
# fuera: las comillas simples se doblan (2026-11-30).
.lista_sql <- function(ids) {
    if (!length(ids)) return("NULL")
    ids <- gsub("'", "''", as.character(ids), fixed = TRUE)
    paste0("'", ids, "'", collapse = ", ")
}


# Une el texto del expediente de cada votación con el objeto de una iniciativa
# (iniciativa_legislativa, intervencion_iniciativa). Devuelve «tipo/número»
# (p. ej. 121/000001) o NA si no casa o es ambiguo.
# Estudios por etapa para las fichas (tabla persona_estudio, migración 052):
# sin duplicados por centro (QID o nombre) y etapa, con prioridad a la capa
# primaria (biografía oficial) sobre la de referencia (Wikidata); de primaria
# a posgrado y por fecha.
.estudios_fichas <- function(con) {
    if (!DBI::dbExistsTable(con, "persona_estudio")) return(NULL)
    e <- DBI::dbGetQuery(con, "SELECT ente_id, etapa, centro, centro_qid,
            titularidad, titularidad_via AS via, desde, hasta, titulo, literal,
            url AS fuente, capa
        FROM persona_estudio")
    if (!nrow(e)) return(NULL)
    orden <- c("primaria", "secundaria", "escolar", "bachillerato", "fp",
        "universidad", "posgrado", "otra")
    e <- e[order(e$ente_id, e$capa != "primaria"), ]
    nom <- tolower(gsub("[^a-z0-9]", "",
        iconv(e$centro, "UTF-8", "ASCII//TRANSLIT")))
    qid <- ifelse(is.na(e$centro_qid) | !nzchar(e$centro_qid), NA, e$centro_qid)
    e <- e[!duplicated(paste(e$ente_id, nom, e$etapa)) &
        (is.na(qid) | !duplicated(paste(e$ente_id, qid, e$etapa))), ]
    e <- e[order(e$ente_id, match(e$etapa, orden, nomatch = length(orden)),
        e$desde, na.last = TRUE), ]
    split(e[, setdiff(names(e), "ente_id")], factor(e$ente_id))
}

# Programa electoral atribuido a cada persona (regla:programa-grupo-v1): solo
# programas comprobados (partidos que gobernaron; programas_comprobar). Al
# presidente (y al socio de coalición), el de su Gobierno
# (modelo/programas/gobiernos.csv); a cada diputado, el del partido con que
# concurrió su grupo en esa legislatura (modelo/programas/grupos.csv): grupo
# de la mayoría de sus votos nominales o, sin votos (IX), su vínculo
# miembro_grupo.
.programa_atribucion <- function(con,
        gobiernos = "modelo/programas/gobiernos.csv",
        grupos = "modelo/programas/grupos.csv") {
    if (!DBI::dbExistsTable(con, "programa_promesa")) return(NULL)
    q <- function(s, ...) DBI::dbGetQuery(con, s, ...)
    pp <- q("SELECT q.id AS promesa_id, q.frase, q.pagina, q.estado, q.motivo,
            q.evidencia_url, q.evidencia_titulo, q.evidencia_fecha,
            q.objeto_tipo, q.objeto_texto, p.legislatura, p.siglas, p.titulo AS
            programa, COALESCE(f.url_wayback, f.url_original) AS programa_url
        FROM programa_promesa q
        JOIN programa_electoral p ON p.id = q.programa_id
        LEFT JOIN fuente f ON f.id = p.fuente_id
        WHERE q.estado IN ('cumplida', 'en_curso', 'vencida', 'sin_evidencia',
            'cumplida_propuesta', 'pendiente', 'indeterminada')")
    if (!nrow(pp)) return(NULL)
    # un partido archiva a veces varias versiones del mismo programa: cada frase
    # cuenta una vez
    pp <- pp[!duplicated(pp[, c("legislatura", "siglas", "frase")]), ]
    # «En plazo»: en la legislatura en curso (la más
    # reciente con programas)
    # nada incumple todavía; lo que no consta cumplido está en plazo («sin
    # determinar» sigue
    # aparte: la regla no puede decidirlo). En una legislatura terminada, lo no
    # completado
    # incumple aunque el mismo partido siga gobernando y lo repita en su
    # programa siguiente;
    # si se aprueba después, sigue siendo incumplida en su legislatura, con
    # nota.
    # Una legislatura está en curso hasta que el BOE publica su disolución
    # (p. ej. la XV terminó con el RD 806/2026 de 6-10-2026; el Gobierno en
    # funciones no
    # amplía el plazo)
    ult <- .LEGISLATURAS[max(match(pp$legislatura, .LEGISLATURAS))]
    el <-
        q(paste0("SELECT MIN(fecha_eleccion) f FROM programa_electoral WHERE ",
            "legislatura = ?"), params = list(ult))$f
    dis <- q("SELECT identificador, fecha
        FROM boe_disposicion
        WHERE rango = 'Real Decreto' AND titulo LIKE
            '%disolución del Congreso de los Diputados%' AND fecha > ?
        ORDER BY fecha
        LIMIT 1", params = list(el))
    en_curso <- if (nrow(dis)) NA_character_ else ult
    pp$nota <- NA_character_
    k <- !is.na(en_curso) & pp$legislatura == en_curso & pp$estado %in%
        c("vencida", "en_curso", "pendiente")
    pp$nota[k & pp$estado == "vencida"] <- "legislatura en curso: aún en plazo"
    pp$estado[k] <- "en_plazo"
    pp$estado[pp$estado %in% c("en_curso", "pendiente")] <- "en_plazo"
    # cumplida después: ley con el nombre prometido en el BOE tras acabar su
    # periodo de gobierno
    v <- which(pp$estado == "vencida" & pp$objeto_tipo %in%
        c("ley", "real_decreto"))
    if (length(v)) {
        gb <- tryCatch(programas_gobiernos(con), error = function(e) NULL)
        boe <- q("SELECT identificador, fecha, rango, titulo, url_html
            FROM boe_disposicion
            WHERE (rango IN ('Ley', 'Ley Orgánica') AND departamento =
                'JEFATURA DEL ESTADO') OR (rango IN ('Real Decreto-ley',
                'Real Decreto') AND departamento NOT LIKE 'COMUNI%' AND
                departamento NOT LIKE 'CIUDAD%')")
        rg <- list(ley = c("Ley", "Ley Orgánica"),
            real_decreto = c("Real Decreto-ley", "Real Decreto"))
        for (i in v) {
            hasta <- gb$hasta[gb$legislatura == pp$legislatura[i] & gb$siglas ==
                pp$siglas[i] & !is.na(gb$hasta)]
            nn <- .nombre_norma(paste(pp$objeto_texto[i], pp$frase[i]),
                pp$objeto_tipo[i])
            # solo normas nuevas con ese nombre en la cabeza del título (no
            # reformas ni derogaciones:
            # ahí el parecido de palabras da falsos positivos)
            if (!length(hasta) || is.null(nn) || .es_reforma(pp$frase[i]) ||
                    grepl("(?i)\\bderog", pp$frase[i], perl = TRUE)) next
            b <- boe[boe$rango %in% rg[[pp$objeto_tipo[i]]] & boe$fecha >
                max(hasta) &
                .contiene_todas(.cabeza_titulo(boe$titulo), nn$raices) &
                !grepl("(?i)modific|complementaria", boe$titulo, perl = TRUE), ]
            if (nrow(b)) { b <- b[order(b$fecha), ][1, ]
                pp$nota[i] <- sprintf("cumplida después: %s (%s, %s)", b$titulo,
                    b$fecha, b$identificador) }
        }
    }
    # Desenlace unificado por tipo (R/promesas_desenlace.R, tabla
    # promesa_desenlace): cumplida / incumplida / parcial /
    # vencida / en_plazo / no_medible / sin_acto. Solo cuenta en la
    # ficha lo que pasa el umbral (cuenta_desenlace); el resto se
    # muestra sin sumar.
    if (DBI::dbExistsTable(con, "promesa_desenlace")) {
        d <- q("SELECT promesa_id, tipo AS tipo_d, desenlace, motivo AS
                motivo_d, explicacion AS expl_d, cuenta_desenlace, evidencia_id
                AS ev_id, evidencia_titulo AS ev_titulo, evidencia_fecha AS
                ev_fecha, evidencia_url AS ev_url
            FROM promesa_desenlace
            WHERE promesa_origen = 'programa'")
        k <- match(pp$promesa_id, d$promesa_id)
        for (cl in setdiff(names(d), "promesa_id")) pp[[cl]] <- d[[cl]][k]
        gb2 <- tryCatch(programas_gobiernos(con), error = function(e) NULL)
        pp$plazo <- NA_character_
        if (!is.null(gb2)) {
            h <- tapply(ifelse(is.na(gb2$hasta), "9999", gb2$hasta),
                paste(gb2$legislatura, gb2$siglas), max)
            hh <- as.character(unname(h[paste(pp$legislatura, pp$siglas)]))
            pp$plazo <- ifelse(is.na(hh), NA,
                ifelse(hh == "9999", "legislatura en curso",
                    paste("fin del Gobierno:", hh)))
        }
    }
    pp$objeto_tipo <- pp$objeto_texto <- NULL
    progs <- unique(pp[, c("legislatura", "siglas")])
    gob <- utils::read.csv(gobiernos, stringsAsFactors = FALSE,
        encoding = "UTF-8")
    eq <- utils::read.csv(grupos, stringsAsFactors = FALSE, encoding = "UTF-8")
    per <- q("SELECT id, nombre FROM ente WHERE tipo = 'persona'")
    a1 <- do.call(rbind, lapply(seq_len(nrow(gob)), function(i) {
        e <- per$id[grepl(gob$presidente[i], per$nombre, fixed = TRUE)]
        if (length(e) != 1) return(NULL)
        data.frame(ente_id = e, legislatura = gob$legislatura[i],
            siglas = gob$siglas[i], papel = if (gob$papel[i] == "socio")
            "gobierno_socio" else "gobierno")
    }))
    legs <- .lista_sql(unique(progs$legislatura))
    v <- q(sprintf("SELECT v.ente_id, t.legislatura, v.grupo, COUNT(*) n
        FROM v_publico_voto v
        JOIN votacion t ON t.id = v.votacion_id
        WHERE v.grupo IS NOT NULL AND t.legislatura IN (%s)
        GROUP BY 1, 2, 3", legs))
    v <- v[order(v$ente_id, v$legislatura, -v$n), ]
    v <- v[!duplicated(v[, c("ente_id", "legislatura")]),
        c("ente_id", "legislatura", "grupo")]
    mg <- q("SELECT v.ente_a AS ente_id, v.detalle, e.nombre AS grupo
        FROM ente_vinculo v
        JOIN ente e ON e.id = v.ente_b
        WHERE v.tipo = 'miembro_grupo'")
    mg$legislatura <- sub("^Leg\\. ([XVI]+).*$", "\\1", mg$detalle)
    mg <- mg[!paste(mg$ente_id, mg$legislatura) %in%
        paste(v$ente_id, v$legislatura), c("ente_id", "legislatura", "grupo")]
    a2 <- merge(unique(rbind(v, mg)), eq[, c("legislatura", "siglas", "grupo")],
        by = c("legislatura", "grupo"))
    a2 <- data.frame(ente_id = a2$ente_id, legislatura = a2$legislatura,
        siglas = a2$siglas, papel = rep("grupo", nrow(a2)))
    a <- rbind(a1, a2)
    a <- a[paste(a$legislatura, a$siglas) %in%
        paste(progs$legislatura, progs$siglas), ]
    # quien presidió el Gobierno lo lleva como «de su Gobierno», no también como
    # «de su grupo»
    a <- unique(a[!(a$papel == "grupo" &
        paste(a$ente_id, a$legislatura, a$siglas) %in%
        paste(a1$ente_id, a1$legislatura, a1$siglas)), ])
    a$etiqueta <- unname(c(gobierno = "programa de su Gobierno",
        gobierno_socio = "programa del socio de su Gobierno",
        grupo = "programa de su grupo, no personal")[a$papel])
    list(pp = pp, atrib = a,
        vigente = if (!is.na(en_curso))
        list(legislatura = en_curso, desde = el), disolucion = if (nrow(dis))
        list(legislatura = ult, fecha = dis$fecha, boe = dis$identificador))
}

.votacion_expediente <- function(con, vt) {
    out <- rep(NA_character_, nrow(vt))
    # 1) Diario de Sesiones del Pleno (tabla votacion_iniciativa,
    #    regla:diario-sumario-v1),
    #    casado por legislatura y sesión (VERDAD)
    if (DBI::dbExistsTable(con, "votacion_iniciativa")) {
        vi <- DBI::dbGetQuery(con,
            paste0("SELECT votacion_id, legislatura, num_expediente FROM ",
                "votacion_iniciativa"))
        k <- match(vt$id, vi$votacion_id)
        ok <- !is.na(k) & vi$legislatura[k] == vt$legislatura
        out[ok] <- vi$num_expediente[k[ok]]
    }
    # 2) texto idéntico al objeto de una iniciativa del Congreso de la MISMA
    #    legislatura
    norm <- function(x) { x <- tolower(trimws(gsub("\\s+", " ", x)))
        sub("[.;: ]+$", "", x) }
    leg_num <- function(x)
        .LEGISLATURAS[suppressWarnings(as.integer(sub("^Leg\\.?\\s*", "", x))) +
            1]
    # las intervenciones con iniciativa son de la legislatura de su fecha
    leg_fecha <- function(f) {
        ini <- c(X = "2011-12-13", XI = "2016-01-13", XII = "2016-07-19",
            XIII = "2019-05-21",
            XIV = "2019-12-03", XV = "2023-08-17")
        i <- findInterval(as.Date(substr(f, 1, 10)), as.Date(ini))
        ifelse(i > 0, names(ini)[pmax(i, 1)], NA_character_) }
    ini <- rbind(
        if (DBI::dbExistsTable(con, "iniciativa_legislativa")) {
            x <- DBI::dbGetQuery(con,
                paste0("SELECT num_expediente AS e, objeto AS o, legislatura ",
                    "AS l FROM iniciativa_legislativa WHERE objeto IS NOT ",
                    "NULL"))
            x$l <- leg_num(x$l)
            x },
        if (DBI::dbExistsTable(con, "intervencion_iniciativa")) {
            # 6xx: expedientes del Senado
            x <- DBI::dbGetQuery(con, "SELECT DISTINCT ii.num_expediente AS e,
                    ii.objeto_iniciativa AS o, i.sesion AS l
                FROM intervencion_iniciativa ii
                JOIN intervencion i ON i.id = ii.intervencion_id
                WHERE ii.objeto_iniciativa IS NOT NULL AND ii.num_expediente
                    GLOB '[0-4][0-9][0-9]/[0-9]*'")
            x$l <- leg_fecha(x$l)
            x })
    if (is.null(ini) || !nrow(ini)) return(out)
    ini$e <- sub("^(\\d{3}/\\d{6}).*$", "\\1", ini$e)
    ini <- ini[grepl("^\\d{3}/\\d{6}$", ini$e) & !is.na(ini$l), ]
    ini$k <- paste(ini$l, norm(ini$o))
    ini <- unique(ini[nchar(ini$k) >= 44, c("k", "e")])
    n <- table(ini$k)
    ini <- ini[ini$k %in% names(n)[n == 1], ]
    t2 <- ini$e[match(paste(vt$legislatura, norm(vt$texto_expediente)), ini$k)]
    ifelse(is.na(out), t2, out)
}
