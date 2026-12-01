# =============================================================================
# verificador.R  —  Capa 1 del verificador local (servicio en
# VERIFICADOR_PUERTO)
#
# Una afirmación suelta (texto + fecha + quién) se pasa por las MISMAS reglas de
# contraste que usa la cola (contraste_ipc, afiliacion, smi, municipios, epa y
# contrastes_oficiales), sin duplicar código: se mete en una base mínima
# (data/verificador/mini.sqlite: mismas tablas, copia de acervo_documento y
# fuente, una sola afirmación) y se lee lo que la regla escribe. La base real no
# se toca salvo para registrar en el acervo documentos nuevos que la regla
# descargue (misma ruta que la cola: fuentes/ACERVO, sha256).
#
#   vf_capa1(texto, fecha, quien)  →  lista(estado, autor, nota, documento, ...)
#   vf_trabajador()                →  bucle JSON-lines por stdin/stdout (lo
#   lanza procesos/30_analizar/verificador.py)
#
# Todo veredicto es «regla:<serie>-vN», sin verificar. Mismos datos, mismo
# resultado.
# =============================================================================

.vf_dir <- function() file.path(.raiz(), "data/verificador")

# Base mínima: DDL de la base real, filas de fuente/acervo_documento
# sincronizadas
.vf_mini <- function(real = file.path(.raiz(), "data/realidad.sqlite")) {
    dir.create(.vf_dir(), showWarnings = FALSE, recursive = TRUE)
    ruta <- file.path(.vf_dir(), "mini.sqlite")
    nuevo <- !file.exists(ruta)
    mini <- DBI::dbConnect(RSQLite::SQLite(), ruta)
    DBI::dbExecute(mini, "PRAGMA busy_timeout=300000")
    r <- db_conectar(real, solo_lectura = TRUE)
    DBI::dbExecute(r, "PRAGMA busy_timeout=300000")
    on.exit(DBI::dbDisconnect(r))
    if (nuevo) {
        ddl <- DBI::dbGetQuery(r,
            "SELECT name, sql
                FROM sqlite_master
                WHERE type='table' AND name IN
                    ('fuente', 'acervo_documento', 'afirmacion',
                    'afirmacion_grupo', 'historial', 'transcripcion', 'pieza',
                    'ente', 'contraste_candidato')")
        for (s in ddl$sql) DBI::dbExecute(mini, s)
    }
    for (t in c("fuente", "acervo_documento")) {
        x <- DBI::dbGetQuery(r,
            sprintf("SELECT * FROM %s%s", t,
                if (t == "fuente")
                    " WHERE id IN (SELECT fuente_id FROM acervo_documento)" else
                    ""))
        ya <- DBI::dbGetQuery(mini, sprintf("SELECT id FROM %s", t))$id
        x <- x[!x$id %in% ya, , drop = FALSE]
        if (nrow(x)) DBI::dbAppendTable(mini, t, x)
    }
    mini
}

# Lo que la regla archivó en la base mínima y la real aún no tiene (misma url)
# se registra en la real
.vf_sincronizar <- function(mini,
    real = file.path(.raiz(), "data/realidad.sqlite")) {
    r <- db_conectar(real)
    on.exit(DBI::dbDisconnect(r))
    DBI::dbExecute(r, "PRAGMA busy_timeout=300000")
    d <- DBI::dbGetQuery(mini, "SELECT * FROM acervo_documento")
    en <- DBI::dbGetQuery(r, "SELECT url FROM acervo_documento")$url
    d <- d[!d$url %in% en, , drop = FALSE]
    if (!nrow(d)) return(0L)
    f <- DBI::dbGetQuery(mini,
        sprintf("SELECT * FROM fuente WHERE id IN (%s)",
            .lista_sql(d$fuente_id)))
    fr <- DBI::dbGetQuery(r, "SELECT id FROM fuente")$id
    DBI::dbBegin(r)
    tryCatch({ f <- f[!f$id %in% fr, , drop = FALSE]
        if (nrow(f)) DBI::dbAppendTable(r, "fuente", f)
        DBI::dbAppendTable(r, "acervo_documento", d)
        DBI::dbCommit(r) },
    error = function(e) { DBI::dbRollback(r)
        message("Sincronizar acervo: ", conditionMessage(e)) })
    nrow(d)
}

.vf_indicador <- function(txt,
    indicadores = file.path(.raiz(), "modelo/afirmaciones/indicadores.csv")) {
    ind <- utils::read.csv(indicadores, encoding = "UTF-8",
        stringsAsFactors = FALSE)
    out <- NA_character_
    for (k in rev(seq_len(nrow(ind)))) if (nzchar(ind$patron[k] %||% "") &&
        grepl(ind$patron[k], txt, ignore.case = TRUE,
            perl = TRUE)) out <- ind$indicador[k]
    list(indicador = out, serie = { s <- ind$serie[ind$indicador %in% out]
        if (length(s)) s[1] else NA_character_ })
}

# Qué reglas se prueban según el indicador
# (modelo/afirmaciones/indicadores.csv): las lentas (EPA, demanda) solo si les
# toca. Sin indicador reconocido: solo las baratas que no dependen del grupo. Se
# para en la primera que resuelve.
.vf_reglas <- function(indicador = NA_character_) {
    barata <- list(contraste_pib, contraste_vivienda, contraste_crecimiento,
        contraste_poblacion, contraste_deficit_vivienda)
    L <- switch(indicador %||% "",
        "IPC e inflación" = list(contraste_ipc, contraste_ipc_acumulado),
        "afiliados por provincia o comunidad (Seguridad Social)" = list(
            contraste_afiliacion_provincia),
        "IPC alimentos (subida de precios)" = list(contraste_ipc_acumulado,
            contraste_ipc_alimentos),
        "afiliación a la Seguridad Social" = list(contraste_afiliacion),
        "salario mínimo" = list(contraste_smi),
        "paro EPA" = list(contraste_epa, contraste_epa_territorial,
            contraste_epa_edad),
        "paro registrado" = list(contraste_epa),
        "población y migración" = list(contraste_municipios,
            contraste_padron_ampliado, contraste_poblacion,
            contrastes_mercados),
        "PIB y crecimiento" = list(contraste_pib, contraste_crecimiento),
        "deuda y déficit" = list(contraste_pib),
        "vivienda" = list(contraste_vivienda, contraste_deficit_vivienda,
            contraste_ipv_acumulado),
        "euríbor" = list(contrastes_mercados),
        "carburantes" = list(contrastes_mercados),
        "precio de la electricidad" = list(contrastes_mercados),
        "alquiler (variación anual)" = list(contrastes_demanda,
            contraste_ipv_acumulado),
        "coste laboral y salarial" = list(contrastes_demanda),
        "esperanza de vida y natalidad" = list(contrastes_demanda),
        "generación eléctrica (renovables y otras)" = list(contrastes_demanda),
        "resultados de elecciones generales" = list(contrastes_demanda),
        "proyecciones de población" = list(contraste_proyecciones),
        "población de origen extranjero" = list(contraste_origen_extranjero,
            contraste_municipios, contrastes_mercados),
        "absentismo (horas no trabajadas)" = list(contraste_absentismo),
        "gasto público por función y presión fiscal (% del PIB)" = list(
            contraste_cofog),
        "emisiones de gases de efecto invernadero" = list(contraste_cofog),
        "pensión media y número de pensiones" = list(contraste_pensiones),
        "deuda de las comunidades autónomas" = list(contraste_deuda_ccaa),
        "recaudación tributaria" = list(contraste_recaudacion),
        "tipos generales del IVA y de Sociedades" = list(contraste_tipos),
        list())
    L
}

# Las reglas de un indicador y, si no resuelven, las baratas (un texto puede
# caer en otro indicador por el orden de los patrones: «déficit de 750.000
# viviendas» cae en «deuda y déficit»). La EPA (lenta, descarga) solo si el
# texto habla de trimestre, paro u ocupados.
.vf_reglas_texto <- function(indicador, texto) {
    base <- .vf_reglas(indicador)
    extra <- list(contraste_pib, contraste_vivienda, contraste_crecimiento,
        contraste_poblacion, contraste_deficit_vivienda, contrastes_mercados)
    if (grepl("\\b(epa|encuesta de poblaci[óo]n activa|trimestre)\\b", texto,
        ignore.case = TRUE) &&
        grepl(
            paste0("\\b(paro|desempleo|parad[oa]s|ocupad[oa]s|ocupaci[óo]n|",
                    "empleos?)\\b"), texto, ignore.case = TRUE))
                        extra <- c(list(contraste_epa), extra)
    # Reglas fijas: se prueban por el texto, sin depender del
    # orden de los indicadores
    por_texto <- list(
        list(paste0("(paro|desempleo|parad|ocupad|empleados).*(j[óo]venes|",
            "juvenil|menores de \\d\\d|pandemia|covid|2019)"),
            contraste_epa_edad),
        list("(vivienda|alquiler).*(sub[ií]|encarec|dispar|aument)",
            contraste_ipv_acumulado),
        list("pensi[óo]n|jubilad|jubilaci", contraste_pensiones),
        list("deuda", contraste_deuda_ccaa),
        list("recaud|ingresos (tributarios|fiscales)", contraste_recaudacion),
        list("\\biva\\b|sociedades", contraste_tipos),
        list("del pib|por ciento del pib|emisiones|i\\+d", contraste_cofog),
        list("absentismo", contraste_absentismo),
        list("en \\d{1,2} a[ñn]os|dentro de \\d|\\b20[3-7]\\d\\b|proyecci",
            contraste_proyecciones),
        list("origen extranjero|nacid\\w+ (en el extranjero|fuera)",
            contraste_origen_extranjero))
    pt <- lapply(por_texto[vapply(por_texto,
        function(z) grepl(z[[1]], texto, ignore.case = TRUE, perl = TRUE), NA)],
    `[[`, 2)
    extra <- c(pt, extra)
    c(base, extra[!vapply(extra,
        function(f) any(vapply(base, identical, NA, f)), NA)])
}

#' Capa 1: reglas de contraste con series oficiales sobre una afirmación suelta
#' @param texto frase tal como se dijo
#' @param fecha fecha de emisión (AAAA-MM-DD; por defecto hoy)
#' @param quien quién lo dijo (solo se devuelve; las reglas no lo usan)
#' @return lista con estado (coincide, no_coincide, otra_magnitud, pendiente…),
#'   autor, nota, documento (url, sha256, organismo)
#' @export
vf_capa1 <- function(texto, fecha = format(Sys.Date()), quien = NA_character_) {
    t0 <- Sys.time()
    mini <- .vf_mini()
    on.exit(DBI::dbDisconnect(mini))
    id <- paste0("vf_",
        substr(digest::digest(paste(texto, fecha), algo = "md5"), 1, 12))
    DBI::dbExecute(mini, "DELETE FROM afirmacion")
    DBI::dbExecute(mini, "DELETE FROM afirmacion_grupo")
    cif <- regmatches(texto,
        gregexpr("\\d[\\d.,]*\\s*(%|por ciento|euros|millones|mil)?", texto,
            perl = TRUE))[[1]]
    # pieza y transcripción ficticias solo para que las reglas lean la fecha de
    # emisión como con una pieza real
    DBI::dbExecute(mini, "DELETE FROM pieza")
    DBI::dbExecute(mini, "DELETE FROM transcripcion")
    DBI::dbExecute(mini, "DELETE FROM fuente WHERE id LIKE 'vf_%'")
    f <- paste0("vf_f_", id)
    tr <- paste0("vf_t_", id)
    ahora <- paste0(substr(fecha, 1, 10), "T12:00:00")
    DBI::dbExecute(mini,
        paste0("INSERT INTO fuente (id, tipo, url_original, descubierto_via, ",
            "creado_por, creado_en) VALUES (?, 'texto', ?, 'verificador', ",
            "'regla:verificador-v1', ?)"),
        params = list(f, paste0("vf://", id), ahora))
    DBI::dbExecute(mini,
        paste0("INSERT INTO transcripcion (id, fuente_id, modelo, ",
            "herramienta, ruta_json, sha256_json, creado_por, creado_en) ",
            "VALUES (?, ?, 'ninguno', 'verificador', '-', '-', ",
            "'regla:verificador-v1', ?)"), params = list(tr, f, ahora))
    DBI::dbExecute(mini,
        paste0("INSERT INTO pieza (id, canal_id, url, publicado_en, estado, ",
            "fuente_id, descubierto_en) VALUES (?, 'vf', ?, ?, 'capturada', ",
            "?, ?)"), params = list(paste0("vf_p_", id), paste0("vf://", id),
            ahora, f, ahora))
    DBI::dbExecute(mini,
        paste0(
            "INSERT INTO afirmacion (id, origen_tipo, origen_id, literal, ",
            "tipo, cifras, estado, version_reglas, creado_en)
                          VALUES (?, 'transcripcion', ?, ?, 'dato', ?, ",
            "'pendiente', 'vf-1', ?)"),
        params = list(id, paste0(tr, "#1"), texto,
            paste(trimws(cif), collapse = "; "), ahora))
    ind <- .vf_indicador(texto)
    DBI::dbExecute(mini,
        paste0("INSERT INTO afirmacion_grupo (afirmacion_id, grupo, ",
            "indicador, mes) VALUES (?, ?, ?, ?)"),
        params = list(id, paste0("grp_", id), ind$indicador %||%
            "cita a un organismo", substr(fecha, 1, 7)))
    .CD$log <- NULL
    for (f in .vf_reglas_texto(ind$indicador, texto)) {
        suppressMessages(tryCatch(f(mini),
            error = function(e) message("capa1: ", conditionMessage(e))))
        if (DBI::dbGetQuery(mini, "SELECT estado FROM afirmacion WHERE id = ?",
            params = list(id))$estado != "pendiente") break
    }
    a <- DBI::dbGetQuery(mini,
        paste0("SELECT estado, nota_contraste, contrastado_por, documento_id ",
            "FROM afirmacion WHERE id = ?"), params = list(id))
    # Una regla fija que dice «no coincide» no escribe (solo se escribe
    # «coincide»): se devuelve como propuesta con su nota y su documento
    if (a$estado == "pendiente" && !is.null(.CD$log)) {
        l <- .CD$log[.CD$log$id == id & .CD$log$estado == "no_coincide", ,
            drop = FALSE]
        if (nrow(l)) { a$estado <- "no_coincide"
            a$nota_contraste <- l$nota[1]
            a$contrastado_por <- paste0("regla:", l$regla[1], "-v1")
            a$documento_id <- l$doc[1] }
    }
    doc <- if (!is.na(a$documento_id)) DBI::dbGetQuery(mini,
        paste0("SELECT d.organismo, d.titulo, d.url, d.pagina, f.sha256 FROM ",
            "acervo_documento d LEFT JOIN fuente f ON f.id = d.fuente_id ",
            "WHERE d.id = ?"), params = list(a$documento_id)) else NULL
    nuevos <- .vf_sincronizar(mini)
    resuelto <- !is.na(a$contrastado_por) && a$estado != "pendiente"
    list(capa = 1L, estado = if (resuelto) a$estado else "pendiente",
        autor = if (resuelto) a$contrastado_por else NA_character_,
        nota = if (resuelto) a$nota_contraste else NA_character_,
        indicador = ind$indicador, serie = ind$serie,
        documento = if (!is.null(doc) && nrow(doc)) as.list(doc[1, ]) else NULL,
        documentos_nuevos = nuevos,
        segundos = round(as.numeric(difftime(Sys.time(), t0, units = "secs")),
            1))
}

#' Bucle del trabajador: una línea JSON por petición {texto, fecha, quien};
#' responde una línea «@@{json}»
#' @export
vf_trabajador <- function() {
    con <- file("stdin")
    open(con)
    cat("@@{\"listo\":true}\n")
    flush(stdout())
    while (length(l <- readLines(con, n = 1L, warn = FALSE))) {
        if (!nzchar(l)) next
        r <- tryCatch({ q <- jsonlite::fromJSON(l)
            vf_capa1(q$texto, q$fecha %||% format(Sys.Date()), q$quien %||%
                NA_character_) },
        error = function(e) list(capa = 1L, estado = "pendiente",
            error = conditionMessage(e)))
        cat("@@", as.character(jsonlite::toJSON(r, auto_unbox = TRUE,
            null = "null", na = "null")), "\n", sep = "")
        flush(stdout())
    }
}
