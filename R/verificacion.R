# =============================================================================
# verificacion.R  —  De intervención a declaración, y la app de verificación
#
# Una declaración publicable es un fragmento LITERAL de una intervención
# oficial: declaracion_desde_intervencion() rechaza cualquier texto que no
# aparezca tal cual (salvo espacios) en el texto extraído del Diario. Así el
# contenido nunca lo escribe nadie: solo se selecciona.
#
# La fuente de la declaración es el vídeo oficial de la intervención (con
# t_inicio / t_fin en segundos) y, si no hay vídeo, el PDF del Diario con su
# página.
#
# API pública:
#   declaracion_desde_intervencion()  →  declaración candidata, automática
#   (nivel 1) o verificada (nivel 2)
#   verificador()                      →  abre la app Shiny de verificación
# =============================================================================

#' Crear una declaración a partir de un fragmento de una intervención
#'
#' @param intervencion_id Intervención con texto extraído.
#' @param fragmento Texto seleccionado; debe aparecer literal en la
#'   intervención.
#' @param t_inicio,t_fin Segundos dentro del vídeo de la intervención.
#' @param temas Vector de ids de tema.
#' @param sobre Vector de ids de ente de los que trata (OPINIÓN).
#' @param verificar Si `TRUE`, quien la crea declara haberla comprobado contra
#'   el vídeo o el PDF y queda verificada a su nombre (nivel 2).
#' @param auto Si `verificar` es `FALSE`, intenta la verificación automática
#'   de nivel 1 ([verificar_literal_auto()]). Si no pasa, queda candidata con
#'   los motivos en `comprobacion`. El contexto se guarda siempre.
#' @param min_palabras Longitud mínima para la verificación automática.
#' @return id de la declaración.
#' @export
declaracion_desde_intervencion <- function(con, intervencion_id, fragmento,
    t_inicio = NULL, t_fin = NULL, temas = character(0), sobre = character(0),
    verificar = FALSE, auto = TRUE, verificador = usuario_actual(),
    min_palabras = 8) {
    x <- DBI::dbGetQuery(con,
        "SELECT x.*, f.url_original AS url_pdf FROM intervencion x
         JOIN fuente f ON f.id = x.fuente_id WHERE x.id = ?",
        params = list(intervencion_id))
    if (nrow(x) != 1) stop("No existe la intervención ", intervencion_id)
    if (is.na(x$texto)) stop("La intervención no tiene texto extraído.")

    norm <- function(s) gsub("\\s+", " ", trimws(s))
    fragmento <- norm(fragmento)
    if (nchar(fragmento) < 10) stop("El fragmento es demasiado corto.")
    if (!grepl(fragmento, norm(x$texto), fixed = TRUE))
        stop(
            paste0("El fragmento no aparece literal en la intervención. ",
                "Cópialo tal cual del texto oficial."))

    .transaccion(con, {
        if (!is.na(x$url_video)) {
            fuente <- fuente_por_url(con, x$url_video)
            if (is.na(fuente))
                fuente <- alta_fuente(con, "video", x$url_video,
                    descubierto_via = paste0("intervencion:", intervencion_id),
                    titulo = sprintf("Vídeo, Congreso: %s (%s, %s)",
                        x$orador_literal, x$organo, x$sesion),
                    fecha_publicacion = x$sesion,
                    origen_id = "congreso_opendata",
                    medio_id = .congreso_ente(con),
                    licencia = "Congreso de los Diputados")
        } else fuente <- x$fuente_id

        id <- alta_declaracion(con, fuente, x$hablante_id, fragmento,
            origen_texto = "documento",
            t_inicio = t_inicio, t_fin = t_fin, pagina = x$pagina,
            intervencion_id = intervencion_id)
        if (length(temas)) asignar_tema(con, id, temas)
        if (length(sobre)) asignar_sobre(con, id, sobre)
        id
    })
    # Contexto y comprobaciones siempre; verificación automática solo si procede
    verificar_literal_auto(con, id, aplicar = auto && !verificar,
        min_palabras = min_palabras)
    if (verificar) verificar_declaracion(con, id, verificador)
    id
}

#' Abrir la app de verificación
#'
#' @param db Ruta de la base SQLite.
#' @param usuario Nombre con el que se firman las verificaciones.
#' @export
verificador <- function(db = "data/realidad.sqlite", usuario = usuario_actual(),
    ...) {
    for (p in c("shiny", "bslib", "DT"))
        if (!requireNamespace(p, quietly = TRUE)) stop("Falta el paquete ", p)
    shiny::shinyOptions(realidad.db = normalizePath(db),
        realidad.usuario = usuario)
    options(realidad.contexto = normalizePath(file.path("modelo",
        "verificacion", "contexto.csv")),
    realidad.raiz = getOption("realidad.raiz", normalizePath(".")))
    shiny::runApp(system.file("shiny", "verificador", package = "realidad"),
        ...)
}
