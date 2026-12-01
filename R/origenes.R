# =============================================================================
# origenes.R  —  Catálogo de orígenes de datos
#
# Fuente de verdad: modelo/origenes/origenes.csv (versionado en git, así queda
# historial público de cuándo entra o sale cada origen).
#   - origenes_sincronizar() lo vuelca a las tablas origen / origen_pestana
#   - origenes_espejo_md() genera modelo/origenes/origenes.md, que la página
#     About de la web incluye tal cual
#
# Columnas del CSV: ver .ORIGEN_COLUMNAS. Varios valores en una celda se
# separan con "|" (pestanas, acceso). requiere_clave: si / no / vacío.
# Si `ente` tiene valor, el origen se enlaza al ente con ese nombre (se crea
# con tipo `ente_tipo` si no existe): un medio es a la vez ente y origen.
#
# API pública:
#   origenes_leer()          →  data.frame validado
#   origenes_sincronizar() → CSV → base de datos (altas y cambios, con
#   historial)
#   origenes_espejo_md() → CSV → Markdown agrupado por rol (sin las primarias)
# =============================================================================

.ORIGEN_COLUMNAS <- c("id", "nombre", "url", "tipo", "plataforma", "rol",
    "pestanas", "acceso", "requiere_clave", "coste", "cuota", "terminos_url",
    "conector", "ente", "ente_tipo", "descripcion", "uso", "estado",
    "integracion", "comprobado_en", "referencias", "notas")

.ORIGEN_VALORES <- list(
    tipo        = c("red_social", "medio", "institucion", "partido",
        "verificador",
        "agregador", "archivo", "dataset", "investigacion", "herramienta"),
    rol         = c("primaria", "descubridor", "referencia", "respaldo"),
    estado      = c("activo", "congelado", "historico", "desconocido"),
    integracion = c("referencia", "prevista", "conectada", "descartada"),
    pestana     = c("VERDAD", "OPINION", "BOT-LAB")
)

# Títulos del espejo para About. Las fuentes primarias no van ahí: su
# bibliografía
# completa, con archivos y sha256, está en la página Fuentes (fuentes.qmd).
.ROL_TITULO <- c(
    "descubridor" = "Descubridores: llevan a la fuente primaria",
    "referencia"  = "Referencias: método y proyectos parecidos",
    "respaldo"    = "Respaldo: copias independientes"
)

#' Leer y validar el catálogo de orígenes
#'
#' @param ruta Ruta de `origenes.csv`.
#' @return data.frame con todas las columnas como texto (vacío = `""`).
#' @export
origenes_leer <- function(ruta = "modelo/origenes/origenes.csv") {
    df <- utils::read.csv(ruta, colClasses = "character",
        na.strings = character(0),
        encoding = "UTF-8", check.names = FALSE)

    faltan <- setdiff(.ORIGEN_COLUMNAS, names(df))
    if (length(faltan)) stop("Faltan columnas en ", ruta, ": ",
        paste(faltan, collapse = ", "))

    errores <- character(0)
    if (anyDuplicated(df$id))
        errores <- c(errores,
            paste("id duplicado:",
                paste(unique(df$id[duplicated(df$id)]), collapse = ", ")))
    malos <- df$id[!grepl("^[a-z0-9_]+$", df$id)]
    if (length(malos)) errores <- c(errores,
        paste("id con caracteres no válidos:", paste(malos, collapse = ", ")))
    for (campo in c("tipo", "rol", "estado", "integracion")) {
        malos <- df$id[!df[[campo]] %in% .ORIGEN_VALORES[[campo]]]
        if (length(malos)) errores <- c(errores,
            sprintf("%s no válido en: %s", campo,
                paste(malos, collapse = ", ")))
    }
    pest <- strsplit(df$pestanas, "|", fixed = TRUE)
    malos <- df$id[!vapply(pest, function(p) length(p) > 0 &&
        all(p %in% .ORIGEN_VALORES$pestana), logical(1))]
    if (length(malos)) errores <- c(errores,
        paste("pestanas no válidas en:", paste(malos, collapse = ", ")))
    malos <- df$id[!df$requiere_clave %in% c("si", "no", "")]
    if (length(malos)) errores <- c(errores,
        paste("requiere_clave debe ser si/no/vacío en:",
            paste(malos, collapse = ", ")))
    malos <- df$id[nzchar(df$ente) & !df$ente_tipo %in%
        c("persona", "partido", "empresa", "institucion", "grupo_parlamentario",
            "medio", "obra", "otro")]
    if (length(malos)) errores <- c(errores,
        paste("ente sin ente_tipo válido en:", paste(malos, collapse = ", ")))
    malos <- df$id[nzchar(df$comprobado_en) &
        !grepl("^\\d{4}-\\d{2}-\\d{2}$", df$comprobado_en)]
    if (length(malos)) errores <- c(errores,
        paste("comprobado_en no es AAAA-MM-DD en:",
            paste(malos, collapse = ", ")))

    if (length(errores)) stop("Catálogo de orígenes no válido:\n- ",
        paste(errores, collapse = "\n- "))
    df
}

#' Sincronizar el catálogo con la base de datos
#'
#' Da de alta los orígenes nuevos y actualiza los que cambiaron, dejando
#' rastro en `historial`. No borra: los orígenes que ya no están en el CSV
#' se avisan (puede haber fuentes que los referencian).
#'
#' @param con Conexión DBI.
#' @param ruta Ruta de `origenes.csv`.
#' @return Invisible: data.frame `id`, `accion` (alta, cambio, igual).
#' @export
origenes_sincronizar <- function(con, ruta = "modelo/origenes/origenes.csv") {
    df  <- origenes_leer(ruta)
    vac <- function(x) if (nzchar(x)) x else NA_character_
    campos <- c("nombre", "url", "tipo", "plataforma", "rol", "acceso",
        "requiere_clave",
        "coste", "cuota", "terminos_url", "conector", "ente_id", "descripcion",
        "uso", "estado", "integracion", "comprobado_en", "referencias", "notas")

    acciones <- character(nrow(df))
    .transaccion(con, for (i in seq_len(nrow(df))) {
        r <- df[i, ]
        fila <- list(
            nombre = r$nombre, url = vac(r$url), tipo = r$tipo,
            plataforma = vac(r$plataforma), rol = r$rol, acceso = vac(r$acceso),
            requiere_clave = switch(r$requiere_clave, si = 1L, no = 0L,
                NA_integer_),
            coste = vac(r$coste), cuota = vac(r$cuota),
            terminos_url = vac(r$terminos_url), conector = vac(r$conector),
            ente_id = .origen_ente(con, r$ente, r$ente_tipo),
            descripcion = vac(r$descripcion), uso = vac(r$uso),
            estado = r$estado,
            integracion = r$integracion, comprobado_en = vac(r$comprobado_en),
            referencias = vac(r$referencias), notas = vac(r$notas))

        previo <- DBI::dbGetQuery(con, "SELECT * FROM origen WHERE id = ?",
            params = list(r$id))

        if (!nrow(previo)) {
            .insertar(con, "origen",
                c(list(id = r$id), fila, list(sincronizado_en = .ahora())))
            acciones[i] <- "alta"
        } else {
            cambiados <- campos[!mapply(identical,
                lapply(fila[campos],
                    function(x) if (is.na(x)) NA else as.character(x)),
                lapply(previo[1, campos],
                    function(x) if (is.na(x)) NA else as.character(x)))]
            if (length(cambiados)) {
                .transaccion(con, {
                    DBI::dbExecute(con,
                        sprintf(
                            paste0("UPDATE origen SET %s, sincronizado_en = ",
                                "? WHERE id = ?"),
                            paste0(cambiados, " = ?", collapse = ", ")),
                        params = c(unname(fila[cambiados]),
                            list(.ahora(), r$id)))
                    .historial(con, "origen", r$id, "cambio", fila[cambiados])
                })
                acciones[i] <- "cambio"
            } else acciones[i] <- "igual"
        }

        DBI::dbExecute(con, "DELETE FROM origen_pestana WHERE origen_id = ?",
            params = list(r$id))
        for (p in strsplit(r$pestanas, "|", fixed = TRUE)[[1]])
            DBI::dbExecute(con,
                "INSERT INTO origen_pestana (origen_id, pestana) VALUES (?, ?)",
                params = list(r$id, p))
    })

    sobran <- setdiff(DBI::dbGetQuery(con, "SELECT id FROM origen")$id, df$id)
    if (length(sobran))
        warning(
            "Orígenes en la base que ya no están en el CSV (no se borran): ",
            paste(sobran, collapse = ", "))

    res <- data.frame(id = df$id, accion = acciones)
    message("Orígenes: ",
        paste(sprintf("%s %d", names(table(acciones)), table(acciones)),
            collapse = ", "))
    invisible(res)
}

# Busca el ente por nombre exacto; si no existe lo crea. "" → NA.
.origen_ente <- function(con, nombre, tipo) {
    if (!nzchar(nombre)) return(NA_character_)
    ids <- DBI::dbGetQuery(con, "SELECT id FROM ente WHERE nombre = ?",
        params = list(nombre))$id
    # desambiguar por tipo del CSV
    if (length(ids) > 1 && nzchar(tipo)) {
        ids <- DBI::dbGetQuery(con,
            "SELECT id FROM ente WHERE nombre = ? AND tipo = ?",
            params = list(nombre, tipo))$id
    }
    if (length(ids) > 1) stop("Hay varios entes llamados '", nombre,
        "': desambiguar en el CSV.")
    if (length(ids) == 1) return(ids)
    alta_ente(con, tipo, nombre)
}

#' Generar el espejo Markdown del catálogo
#'
#' Una tabla por rol, sin las fuentes primarias (van en la página Fuentes). La
#' página About de la web lo incluye tal cual, así que hay que regenerarlo cada
#' vez que cambia el CSV.
#'
#' @param ruta_csv,ruta_md Rutas de entrada y salida.
#' @export
origenes_espejo_md <- function(ruta_csv = "modelo/origenes/origenes.csv",
        ruta_md  = "modelo/origenes/origenes.md") {
    df <- origenes_leer(ruta_csv)
    celda <- function(x) gsub("|", "\\|", gsub("\n", " ", x), fixed = TRUE)
    md <- c(
        paste0("<!-- Generado por origenes_espejo_md() desde origenes.csv. ",
            "No editar a mano. -->"), "")
    for (rol in names(.ROL_TITULO)) {
        sel <- which(df$rol == rol)
        sel <- sel[order(df$nombre[sel])]
        md <- c(md, paste("###", .ROL_TITULO[[rol]]), "",
            "| Origen | Estado | Qué es | Uso en el proyecto |",
            "|---|---|---|---|")
        for (i in sel) {
            r <- df[i, ]
            origen <- if (nzchar(r$url)) sprintf("[%s](%s)", r$nombre,
                r$url) else r$nombre
            estado <- paste0(r$estado, if (nzchar(r$comprobado_en))
                paste0(" · comprobado ",
                    r$comprobado_en) else " · *(no comprobado)*")
            md <- c(md,
                paste0("| ",
                    paste(celda(c(origen, estado, r$descripcion, r$uso)),
                        collapse = " | "), " |"))
        }
        md <- c(md, "")
    }
    writeLines(md, ruta_md, useBytes = TRUE)
    message("Espejo escrito: ", ruta_md, " (", nrow(df), " orígenes)")
    invisible(ruta_md)
}
