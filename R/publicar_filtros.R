# =============================================================================
# publicar_filtros.R  —  Lo que nunca sale en los datos abiertos
#
# Filtros que exportar_publico() aplica antes de escribir los parquet y las
# fichas (revisión jurídica 18, notas/plan_juridico.md). No se borra nada de
# la base: solo deja de publicarse.
#   - hablantes excluidos (regla:hablantes-excluidos-v1): posibles menores y
#     particulares sin cargo, por su cargo en el Diario de Sesiones
#     (modelo/publicar/hablantes_excluidos.csv); su nombre se sustituye por
#     «[nombre retirado]» donde lo cite otra fila (asunto de la comparecencia)
#   - retiradas (modelo/publicar/retiradas.csv y, para las peticiones de
#     personas, <privado>/publicar/retiradas.csv): filas de una tabla o una
#     persona entera (tabla «*», columna ente_id)
#   - vínculos: lista blanca de tipos (también en la vista v_publico_vinculo)
#   - trayectoria (regla:trayectoria-personal-v2): fecha de nacimiento
#     completa, estado civil, hijos, domicilio, residencia y colegio de la
#     infancia
#     (modelo/publicar/trayectoria_excluir.csv)
#   - descarga y fichas: obra emparejada por ORCID o QID
#     (regla:obra-descarga-v1) y redes personales (Facebook, Instagram,
#     LinkedIn) solo de quien tiene cargo vigente o lo dejó hace menos de un
#     año (regla:enlaces-cargo-vigente-v1); las tablas vacías no se escriben
#   - en lo que escriben otros exportadores (AHORA, DICEN, METAPOLÍTICA):
#     .excluir_en_salida() quita a los excluidos de los JSON recién escritos
# =============================================================================

.MARCA_NOMBRE <- "[nombre retirado]"

# Tipos de vínculo publicables: nunca un parentesco
.VINCULO_TIPOS <- c("cargo", "diputado", "electo_por", "miembro_grupo",
    "senador")

.csv_publicar <- function(f) if (file.exists(f)) utils::read.csv(f,
    colClasses = "character", encoding = "UTF-8") else NULL

# Reglas públicas de exclusión de hablantes. Columnas: campo (cargo |
# ente_id), patron, motivo, regla, desde, autor.
.excluidos_reglas <- function(
        ruta = "modelo/publicar/hablantes_excluidos.csv") {
    r <- .csv_publicar(ruta)
    if (is.null(r)) return(data.frame(campo = character(0),
        patron = character(0)))
    r[r$campo %in% c("cargo", "ente_id") & nzchar(r$patron), ]
}

# Retiradas: públicas (modelo/) y privadas (peticiones de personas, fuera del
# repositorio). Columnas: tabla («*» = todas), columna, valor, motivo, fecha,
# autor.
.retiradas_leer <- function(ruta = "modelo/publicar/retiradas.csv",
        privado = file.path(.dir_privado(), "publicar", "retiradas.csv")) {
    r <- rbind(.csv_publicar(ruta), .csv_publicar(privado))
    if (is.null(r)) return(data.frame(tabla = character(0),
        columna = character(0), valor = character(0)))
    r[nzchar(r$tabla) & nzchar(r$columna) & nzchar(r$valor), ]
}

#' Hablantes que no se publican (regla:hablantes-excluidos-v1)
#'
#' Por el cargo con que constan en alguna intervención (patrón, sin
#' distinguir mayúsculas), por su `ente_id` o por una retirada de la persona
#' entera.
#' @param con Conexión DBI.
#' @param reglas data.frame de `.excluidos_reglas()`.
#' @param retiradas data.frame de `.retiradas_leer()`.
#' @return list(ids, nombres): ids de ente y formas de su nombre (para
#'   sustituirlas donde las cite otra fila), de la más larga a la más corta.
#' @export
hablantes_excluidos <- function(con, reglas = .excluidos_reglas(),
        retiradas = .retiradas_leer()) {
    ids <- c(reglas$patron[reglas$campo == "ente_id"],
        retiradas$valor[retiradas$tabla == "*" &
            retiradas$columna == "ente_id"])
    cg <- reglas$patron[reglas$campo == "cargo"]
    if (length(cg)) {
        x <- DBI::dbGetQuery(con, "SELECT DISTINCT hablante_id, cargo
            FROM intervencion
            WHERE hablante_id IS NOT NULL AND cargo IS NOT NULL")
        si <- Reduce(`|`, lapply(cg, function(p)
            grepl(p, x$cargo, ignore.case = TRUE, perl = TRUE)))
        ids <- c(ids, x$hablante_id[si])
    }
    ids <- unique(ids)
    if (!length(ids)) return(list(ids = character(0),
        nombres = character(0)))
    nm <- DBI::dbGetQuery(con, sprintf(
        "SELECT nombre FROM ente WHERE id IN (%s)", .lista_sql(ids)))$nombre
    ol <- DBI::dbGetQuery(con, sprintf(
        "SELECT DISTINCT orador_literal FROM intervencion
        WHERE hablante_id IN (%s)", .lista_sql(ids)))$orador_literal
    # «Apellidos, Nombre» → «Nombre Apellidos» y los apellidos solos (si son
    # dos palabras o más: un apellido suelto no se sustituye)
    ap <- trimws(sub(",.*$", "", ol[grepl(",", ol)]))
    nombres <- unique(trimws(c(nm, ol,
        sub("^([^,]+),\\s*(.+)$", "\\2 \\1", ol),
        ap[grepl("\\s", ap)])))
    nombres <- nombres[nchar(nombres) >= 8]
    list(ids = ids, nombres = nombres[order(-nchar(nombres))])
}

# Expresión que casa cualquiera de los nombres (sin distinguir mayúsculas)
.nombres_patron <- function(nombres) {
    if (!length(nombres)) return(NULL)
    esc <- gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", nombres)
    paste0("(", paste(esc, collapse = "|"), ")")
}

# Texto con cada nombre excluido sustituido por «[nombre retirado]»
.retirar_nombres <- function(x, nombres) {
    p <- .nombres_patron(nombres)
    if (is.null(p) || !is.character(x)) return(x)
    gsub(p, .MARCA_NOMBRE, x, ignore.case = TRUE, perl = TRUE)
}

# Quita de cada tabla las filas de los hablantes excluidos (por cualquier
# columna de ente) y sustituye sus nombres en el texto de las demás
.aplicar_exclusion <- function(tablas, ex) {
    cols <- c("ente_id", "hablante_id", "ente_a", "ente_b")
    lapply(stats::setNames(names(tablas), names(tablas)), function(n) {
        x <- tablas[[n]]
        if (!is.data.frame(x) || !nrow(x)) return(x)
        cc <- c(intersect(cols, names(x)), if (n == "entes") "id")
        fuera <- Reduce(`|`, lapply(cc, function(k) x[[k]] %in% ex$ids),
            rep(FALSE, nrow(x)))
        x <- x[!fuera, , drop = FALSE]
        x[] <- lapply(x, .retirar_nombres, ex$nombres)
        x
    })
}

# Filas retiradas de una tabla concreta (tabla, columna, valor)
.aplicar_retiradas <- function(tablas, ret) {
    ret <- ret[ret$tabla != "*", , drop = FALSE]
    for (i in seq_len(nrow(ret))) {
        x <- tablas[[ret$tabla[i]]]
        if (!is.data.frame(x) || !ret$columna[i] %in% names(x)) next
        tablas[[ret$tabla[i]]] <-
            x[!x[[ret$columna[i]]] %in% ret$valor[i], , drop = FALSE]
    }
    tablas
}

# Reglas de lo personal en la trayectoria (regla:trayectoria-personal-v2):
# cada fila, un patrón y, si lo hay, un «salvo» que deja la línea (p. ej.
# el colegio, si la línea cita también formación universitaria)
.trayectoria_patron <- function(
        ruta = "modelo/publicar/trayectoria_excluir.csv") {
    r <- .csv_publicar(ruta)
    if (is.null(r) || !nrow(r)) return(NULL)
    if (is.null(r$salvo)) r$salvo <- ""
    r$salvo[is.na(r$salvo)] <- ""
    r[, c("patron", "salvo")]
}

.es_personal <- function(x, reglas) {
    si <- rep(FALSE, length(x))
    if (is.null(reglas) || !length(x)) return(si)
    casa <- function(p) !is.na(x) &
        grepl(paste0("(*UCP)(", p, ")"), x, ignore.case = TRUE, perl = TRUE)
    for (i in seq_len(nrow(reglas))) si <- si | (casa(reglas$patron[i]) &
        !(nzchar(reglas$salvo[i]) & casa(reglas$salvo[i])))
    si
}

# Historial de la biografía oficial sin las entradas personales
.filtrar_historial <- function(hist, patron) {
    if (is.null(patron)) return(hist)
    lapply(hist, function(h) {
        if (is.null(h$entradas)) return(h)
        h$entradas <- Filter(function(e)
            !any(.es_personal(unlist(e$textos), patron)), h$entradas)
        h
    })
}

# Recorte común a los parquet descargables y a las fichas (2026-11-30):
# obra solo por ORCID o QID (o con estado verificado a mano) y redes
# personales solo con cargo vigente
.tablas_publicables <- function(tablas, hoy = Sys.Date()) {
    ob <- tablas$obra
    if (is.data.frame(ob) && "coincidencia" %in% names(ob))
        tablas$obra <- ob[ob$coincidencia %in% c("orcid", "qid") |
            ob$estado %in% c("verificada", "verificado"), , drop = FALSE]
    en <- tablas$enlaces
    v <- tablas$vinculos
    if (is.data.frame(en) && nrow(en) && is.data.frame(v)) {
        hasta <- as.Date(substr(v$hasta, 1, 10), optional = TRUE)
        vig <- v$ente_a[v$tipo %in% c("cargo", "diputado", "senador") &
            (is.na(hasta) | hasta >= hoy - 365)]
        tablas$enlaces <- en[!(en$tipo %in%
            c("facebook", "instagram", "linkedin") & !en$ente_id %in% vig), ,
            drop = FALSE]
    }
    tablas
}

# Lo que solo se recorta en los parquet descargables: lo anterior y sin las
# tablas vacías (no se escriben)
.tablas_descarga <- function(tablas, hoy = Sys.Date())
    Filter(function(x) is.data.frame(x) && nrow(x) > 0,
        .tablas_publicables(tablas, hoy))

# Objeto JSON (lista de jsonlite con simplifyVector = FALSE) sin los objetos
# de un excluido (por id, ente_id, hablante_id, persona_id o ente), sin las
# claves que son su id y sin su id suelto en un array
.json_sin_ids <- function(x, ids, claves = c("id", "ente_id", "hablante_id",
        "persona_id", "ente")) {
    fuera <- structure(list(), class = "excluido")
    es_id <- function(v) is.character(v) && length(v) == 1 && v %in% ids
    if (es_id(x)) return(fuera)
    if (!is.list(x)) return(x)
    nm <- names(x)
    if (!is.null(nm) && any(vapply(intersect(claves, nm), function(k)
        es_id(x[[k]]), NA))) return(fuera)
    y <- lapply(x, .json_sin_ids, ids, claves)
    quita <- vapply(y, inherits, NA, "excluido")
    if (!is.null(nm)) quita <- quita | nm %in% ids
    y[!quita]
}

#' Quitar a los hablantes excluidos de lo que escribe un exportador
#'
#' Red común de AHORA, DICEN, OPINAN, METAPOLÍTICA y SOCIAL-LAB
#' (regla:hablantes-excluidos-v1 y regla:victimas-v1): revisa los JSON
#' escritos desde `desde` y solo reescribe los que citan a un excluido (por id
#' o por nombre) o nombran a una víctima (`.tapar_victimas()`); los demás
#' quedan intactos. Falla cerrado:
#' un error para la subida (`.publicar_freno()`), no al exportador.
#' @param con Conexión DBI.
#' @param rutas Archivos o carpetas.
#' @param desde Solo los archivos modificados desde entonces (NULL: todos).
#'   Si los excluidos o las reglas cambiaron desde la última pasada, se
#'   miran todos.
#' @param recursivo Mirar dentro de las subcarpetas.
#' @return Invisible: archivos limpiados (NA si falló).
.excluir_en_salida <- function(con, rutas, desde = NULL, recursivo = TRUE) {
    clave <- gsub("[^A-Za-z0-9]+", "_", paste(rutas, collapse = "+"))
    tryCatch({
        ex <- hablantes_excluidos(con)
        .publicar_freno(clave)
        fs <- unlist(lapply(rutas, function(r) if (dir.exists(r))
            list.files(r, "[.]json$", recursive = recursivo,
                full.names = TRUE) else if (file.exists(r)) r))
        # con excluidos o reglas nuevas se mira todo: un JSON que el
        # exportador escribe igual no se reescribe y conserva su fecha vieja
        ruta_h <- file.path("data/cache/publicar", paste0(clave, ".rds"))
        huella <- list(ex$ids, ex$nombres, "regla:victimas-v1")
        if (!identical(if (file.exists(ruta_h)) tryCatch(readRDS(ruta_h),
            error = function(e) NULL),
            huella)) desde <- NULL
        if (!is.null(desde)) fs <- fs[file.mtime(fs) >= desde]
        pn <- .nombres_patron(ex$nombres)
        n <- 0L
        for (f in fs) {
            if (any(vapply(ex$ids, grepl, NA, basename(f), fixed = TRUE))) {
                unlink(f)
                n <- n + 1L
                next
            }
            txt <- readChar(f, file.size(f), useBytes = TRUE)
            Encoding(txt) <- "UTF-8"
            vic <- .tapar_victimas(txt)
            if (!any(vapply(ex$ids, grepl, NA, txt, fixed = TRUE)) &&
                (is.null(pn) ||
                    !grepl(pn, txt, ignore.case = TRUE, perl = TRUE))) {
                if (!identical(vic, txt)) {
                    writeChar(vic, f, eos = NULL, useBytes = TRUE)
                    n <- n + 1L
                }
                next
            }
            x <- .json_sin_ids(jsonlite::fromJSON(vic,
                simplifyVector = FALSE), ex$ids)
            out <- if (inherits(x, "excluido")) "null" else
                jsonlite::toJSON(x, auto_unbox = TRUE, null = "null",
                    na = "null", digits = NA)
            writeLines(.retirar_nombres(out, ex$nombres), f, useBytes = TRUE)
            n <- n + 1L
        }
        dir.create(dirname(ruta_h), showWarnings = FALSE, recursive = TRUE)
        saveRDS(huella, ruta_h)
        if (n) message("Excluidos y víctimas: ", n, " archivos limpiados")
        invisible(n)
    }, error = function(e) {
        .publicar_freno(clave, e)
        message("Hablantes excluidos (sin limpiar, subida parada): ",
            conditionMessage(e))
        invisible(NA)
    })
}

# Víctimas de violencia machista con nombre (regla:victimas-v1, 2026-12-09):
# en cualquier JSON publicado (transcripciones, columnas, comentarios), el
# nombre, o la lista de nombres con su lugar, tras «asesinato de», «la
# víctima,», «en recuerdo de», «seres queridos de»… o antes de «fue
# asesinada» se tapa si a menos de `ventana` caracteres se habla de violencia
# machista. Sin excepción para nombres de personas públicas: «María José» o
# «Carmen Ortiz» coinciden con fichas, y vale más tapar de más. Va sobre el
# JSON en bruto: un nombre no lleva comillas ni barras, así que sigue siendo
# válido.
.tapar_victimas <- function(txt, ventana = 600L) {
    vio <- paste0(.RE_VIOLENCIA, "|asesinad[ao]s?(?:\\s+y\\s+\\w+)?\\s+",
        "(?:por|a manos de)\\s+su\\s+(?:ex)?pareja|a manos de su (?:ex)?pareja")
    if (!grepl(vio, txt, perl = TRUE)) return(txt)
    nm <- "[A-ZÁÉÍÓÚÑ][a-záéíóúñü]+(?:\\s+[A-ZÁÉÍÓÚÑ][a-záéíóúñü]+){0,2}"
    lugar <- paste0("(?:\\s+(?:también\\s+)?de\\s+[A-ZÁÉÍÓÚÑ][a-záéíóúñü]+",
        "(?:\\s+(?:de\\s+)?[A-ZÁÉÍÓÚÑ][a-záéíóúñü]+){0,2})?")
    it <- paste0(nm, lugar)
    lista <- paste0(it, "(?:\\s*,\\s*", it, ")*(?:\\s+y\\s+(?:de\\s+)?",
        it, ")?")
    re <- paste0("(?:(?:asesinato de|asesinada,?|asesinadas?:|v[íi]ctima,|",
        "memoria de|recuerdo de|seres queridos de|familiares de|",
        "familia de|allegados de)\\s+\\K", lista, ")|",
        "(?!(?:Cuando|Pero|Hoy|Ayer|Así|Que|Si|Y)\\b)", nm,
        "(?=\\s+(?:fue|ha sido)\\s+asesinada)")
    m <- gregexpr(re, txt, perl = TRUE)
    p <- m[[1]]
    if (p[1] < 0) return(txt)
    z <- regmatches(txt, m)[[1]]
    tapa <- vapply(seq_along(p), function(i) grepl(vio, substr(txt,
        max(1L, p[i] - ventana), p[i] + nchar(z[i]) + ventana), perl = TRUE),
        NA)
    regmatches(txt, m) <- list(ifelse(tapa, .MARCA_NOMBRE, z))
    txt
}

# Freno de publicación (falla cerrado): si un filtro de privacidad falla,
# deja data/.publicar_parado/<clave> con el error y publicar_minipc.sh no
# sube nada hasta que ese mismo filtro vuelva a pasar (entonces se llama sin
# `error` y quita su marca). No para al exportador: la marca basta.
.publicar_freno <- function(clave, error = NULL) {
    f <- file.path("data/.publicar_parado", clave)
    if (is.null(error)) return(invisible(unlink(f)))
    dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE)
    writeLines(c(format(Sys.time()), conditionMessage(error)), f)
}
