# =============================================================================
# registro.R  —  Altas, verificación y auditoría
#
# Toda escritura en la base pasa por estas funciones para garantizar:
#   - IDs y marcas de tiempo homogéneos (nuevo_id(), .ahora())
#   - una fila en historial por cada alta o cambio de estado
#   - la regla de contenido: las declaraciones y relaciones entran como
#     'candidata'; solo verificar_*() las pasa a 'verificada', con nombre
#     de quien verifica. Lo no verificado nunca llega a las vistas públicas.
#
# Usuario: variable de entorno REALIDAD_USUARIO (por defecto, el del sistema).
#
# API pública:
#   alta_ente(), alta_fuente(), alta_tema()
#   alta_declaracion(), asignar_tema(), asignar_sobre()
#   alta_promesa(), alta_relacion()
#   verificar_declaracion(), verificar_relacion(), descartar()
#   nuevo_id(), usuario_actual()
# =============================================================================

#' Generar un identificador
#'
#' @param prefijo Prefijo legible por tabla (p.ej. `"ent"`, `"dec"`).
#' @return Texto `prefijo_xxxxxxxxxxxxxxxx` (16 hexadecimales).
#' @details No usa el generador de números aleatorios de R: un `set.seed()`
#'   (muestras reproducibles) no puede hacer que se repitan identificadores.
#' @export
nuevo_id <- function(prefijo) {
    .estado$n_id <- (.estado$n_id %||% 0) + 1
    semilla <- paste(format(Sys.time(), "%Y%m%d%H%M%OS6"), Sys.getpid(),
        .estado$n_id, .estado$sal_id)
    paste0(prefijo, "_",
        substr(digest::digest(semilla, algo = "sha256"), 1, 16))
}

#' Usuario que firma las escrituras
#' @export
usuario_actual <- function()
    Sys.getenv("REALIDAD_USUARIO", Sys.info()[["user"]])

# Inserta una fila (lista con nombre) y deja rastro en historial, en una
# misma transacción. Devuelve el id.
.insertar <- function(con, tabla, fila, id_campo = "id") {
    fila <- fila[!vapply(fila, is.null, logical(1))]
    sql  <- sprintf("INSERT INTO %s (%s) VALUES (%s)", tabla,
        paste(names(fila), collapse = ", "),
        paste(rep("?", length(fila)), collapse = ", "))
    .transaccion(con, {
        DBI::dbExecute(con, sql, params = unname(fila))
        .historial(con, tabla, fila[[id_campo]], "alta", fila)
    })
    fila[[id_campo]]
}

.historial <- function(con, tabla, registro_id, accion, datos = NULL) {
    DBI::dbExecute(con,
        "INSERT INTO historial (id, tabla, registro_id, accion, datos, usuario,
                momento)
            VALUES (?, ?, ?, ?, ?, ?, ?)",
        params = list(nuevo_id("his"), tabla, registro_id, accion,
            if (is.null(datos)) NA_character_
            else as.character(jsonlite::toJSON(datos, auto_unbox = TRUE,
                null = "null", na = "null")),
            usuario_actual(), .ahora()))
}

# Campos de firma comunes a casi todas las tablas
.firma <- function() list(creado_por = usuario_actual(), creado_en = .ahora())

# --- Entes, fuentes, temas ---------------------------------------------------

#' Alta de un ente
#'
#' @param tipo Uno de persona, partido, empresa, institucion,
#' grupo_parlamentario,
#'   medio, obra, otro.
#' @param nombre Nombre canónico.
#' @param wikidata_qid Identificador de Wikidata (p.ej. `"Q42"`), si existe.
#' @param alias Vector de nombres alternativos.
#' @param es_ejemplo `TRUE` para datos ficticios de prueba.
#' @export
alta_ente <- function(con, tipo, nombre, wikidata_qid = NULL,
        descripcion = NULL,
        alias = character(0), es_ejemplo = FALSE) {
    id <- .insertar(con, "ente", c(list(
        id = nuevo_id("ent"), tipo = tipo, nombre = nombre,
        wikidata_qid = wikidata_qid, descripcion = descripcion,
        es_ejemplo = as.integer(es_ejemplo)), .firma()))
    for (a in alias)
        DBI::dbExecute(con,
            "INSERT INTO ente_alias (ente_id, alias) VALUES (?, ?)",
            params = list(id, a))
    id
}

#' Alta de una fuente primaria
#'
#' @param url_original Enlace al original (único en la base).
#' @param descubierto_via Cómo se llegó a la fuente: `"manual"`,
#'   `"rss:<canal>"`, `"maldita:<url>"`...
#' @param origen_id Origen del catálogo del que sale la fuente.
#' @param descubierto_origen_id Origen que la descubrió, si es otro
#'   (p.ej. un verificador que enlazaba al original).
#' @export
alta_fuente <- function(con, tipo, url_original, descubierto_via, titulo = NULL,
        medio_id = NULL, fecha_publicacion = NULL, fecha_captura = NULL,
        sha256 = NULL, ruta_archivo = NULL, url_wayback = NULL,
        licencia = NULL, notas = NULL, es_ejemplo = FALSE,
        origen_id = NULL, descubierto_origen_id = NULL) {
    .insertar(con, "fuente", c(list(
        id = nuevo_id("fue"), tipo = tipo, titulo = titulo, medio_id = medio_id,
        origen_id = origen_id, descubierto_origen_id = descubierto_origen_id,
        url_original = url_original, fecha_publicacion = fecha_publicacion,
        fecha_captura = fecha_captura, sha256 = sha256,
        ruta_archivo = ruta_archivo,
        url_wayback = url_wayback, descubierto_via = descubierto_via,
        licencia = licencia, notas = notas,
        es_ejemplo = as.integer(es_ejemplo)),
        .firma()))
}

#' Alta de un tema
#' @export
alta_tema <- function(con, nombre, codigo_cap = NULL, padre_id = NULL) {
    id <- nuevo_id("tem")
    DBI::dbExecute(con,
        paste0("INSERT INTO tema (id, nombre, codigo_cap, padre_id) VALUES ",
            "(?, ?, ?, ?)"),
        params = list(id, nombre, codigo_cap %||% NA_character_, padre_id %||%
            NA_character_))
    .historial(con, "tema", id, "alta",
        list(nombre = nombre, codigo_cap = codigo_cap))
    id
}

# --- Declaraciones -----------------------------------------------------------

#' Alta de una declaración (siempre como candidata)
#'
#' @param t_inicio,t_fin Segundos dentro del audio/vídeo.
#' @param pagina Página, para documentos.
#' @param origen_texto manual, whisper, subtitulos o documento.
#' @param intervencion_id Intervención de la que sale, si aplica.
#' @export
alta_declaracion <- function(con, fuente_id, hablante_id, texto_literal,
        origen_texto = "manual", t_inicio = NULL, t_fin = NULL,
        pagina = NULL, intervencion_id = NULL) {
    .insertar(con, "declaracion", c(list(
        id = nuevo_id("dec"), fuente_id = fuente_id, hablante_id = hablante_id,
        intervencion_id = intervencion_id,
        t_inicio = t_inicio, t_fin = t_fin, pagina = pagina,
        texto_literal = texto_literal, origen_texto = origen_texto,
        estado = "candidata"), .firma()))
}

#' Asignar temas a una declaración
#' @export
asignar_tema <- function(con, declaracion_id, tema_id) {
    for (t in tema_id)
        DBI::dbExecute(con,
            paste0("INSERT INTO declaracion_tema (declaracion_id, tema_id) ",
                "VALUES (?, ?)"),
            params = list(declaracion_id, t))
    invisible(declaracion_id)
}

#' Indicar sobre qué entes trata una declaración (OPINIÓN)
#' @export
asignar_sobre <- function(con, declaracion_id, ente_id) {
    for (e in ente_id)
        DBI::dbExecute(con,
            paste0("INSERT INTO declaracion_sobre (declaracion_id, ente_id) ",
                "VALUES (?, ?)"),
            params = list(declaracion_id, e))
    invisible(declaracion_id)
}

#' Marcar una declaración como promesa
#' @export
alta_promesa <- function(con, declaracion_id, plazo = NULL,
        estado = "sin_evaluar") {
    .insertar(con, "promesa", list(
        id = nuevo_id("pro"), declaracion_id = declaracion_id, plazo = plazo,
        estado = estado, actualizado_en = .ahora()))
}

#' Alta de una relación entre declaraciones (o con un hecho documentado)
#'
#' @param tipo contradiccion, incumplimiento, cumplimiento o rectificacion.
#' @param descripcion Texto neutro, sin adjetivos valorativos.
#' @export
alta_relacion <- function(con, tipo, declaracion_a, descripcion,
        declaracion_b = NULL, fuente_hecho_id = NULL) {
    .insertar(con, "relacion", c(list(
        id = nuevo_id("rel"), tipo = tipo, declaracion_a = declaracion_a,
        declaracion_b = declaracion_b, fuente_hecho_id = fuente_hecho_id,
        descripcion = descripcion, estado = "candidata"), .firma()))
}

# --- Verificación ------------------------------------------------------------

.cambiar_estado <- function(con, tabla, id, estado, verificador) {
    n <- .transaccion(con, {
        n <- DBI::dbExecute(con, sprintf(
            paste0("UPDATE %s SET estado = ?, verificado_por = ?, ",
                "verificado_en = ? WHERE id = ?"), tabla),
            params = list(estado, verificador, .ahora(), id))
        if (n == 1) .historial(con, tabla, id, estado,
            list(verificado_por = verificador))
        n
    })
    if (n != 1) stop("No existe ", tabla, " con id ", id)
    invisible(id)
}

#' Verificar una declaración contra su fuente original
#'
#' Quien verifica confirma haber comprobado el texto literal, el hablante y
#' la localización (minuto o página) contra la fuente primaria.
#' @export
verificar_declaracion <- function(con, id, verificador = usuario_actual()) {
    if (startsWith(verificador, "auto:"))
        stop("Las firmas auto: solo las pone verificar_literal_auto().")
    .cambiar_estado(con, "declaracion", id, "verificada", verificador)
    DBI::dbExecute(con, "UPDATE declaracion SET nivel = 2 WHERE id = ?",
        params = list(id))
    invisible(id)
}

#' Verificar una relación
#' @export
verificar_relacion <- function(con, id, verificador = usuario_actual()) {
    .cambiar_estado(con, "relacion", id, "verificada", verificador)
}

#' Descartar una declaración o relación candidata
#' @param tabla `"declaracion"` o `"relacion"`.
#' @export
descartar <- function(con, tabla = c("declaracion", "relacion"), id,
        verificador = usuario_actual()) {
    .cambiar_estado(con, match.arg(tabla), id, "descartada", verificador)
}

`%||%` <- function(x, y) if (is.null(x)) y else x
