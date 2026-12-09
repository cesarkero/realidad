# =============================================================================
# Afirmaciones atribuidas en DICEN (2026-12-01, usuario; asistente:claude, sin
# verificar). Lo que dijo cada persona, con el orador identificado por la
# fuente oficial (regla:atribucion-v1, R/afirmaciones_atribuidas.R): Diario de
# Sesiones del Congreso y del Senado, documentos de La Moncloa y publicaciones
# de canales propios. Sin descartadas.
#
#   hechos_atribuidas_exportar(con, dir) →
#       <dir>/dicho/indice.json      una fila por persona (conteos por tipo)
#       <dir>/dicho/<ente_id>.json   las frases de una persona, a demanda
#
# Revisión jurídica 21 (notas/plan_juridico.md, 2026-12-01):
#   - sin veredictos: ni estado, ni «porque», ni autor del contraste
#   - solo cargos públicos (regla:dicho-quien-v1): personas con vínculo de
#     diputado, senador o cargo, o con un cargo público en alguna
#     intervención (patrones en modelo/publicar/dicho_cargos.csv); sin
#     partidos ni comparecientes sin cargo público
#   - terceros: se tapan direcciones con número, listas de víctimas y los
#     particulares con nombre (edad, residencia o situación personal;
#     regla:retirar-nombres-v2, modelo/publicar/nombres_particulares.csv)
#     (.dicho_tapar()); retiradas por frase (retiradas.csv, tabla
#     «afirmacion», columna «id»)
#   - La Moncloa: sin el camino «cercanos» (cargo en ±60 días); lo deducido
#     por el cargo del documento se marca en cada frase (`ded`)
#
# Formato (arrays para pesar poco; las columnas, en `cols`):
#   persona: a = [fecha, tipo, literal, fuente, ded]
#            fuente es un índice (de 0) a `fuentes` de la misma ficha o null;
#            ded = 1 si el orador se dedujo por el cargo, si no null.
#            `ficha` = true si la persona tiene ficha en HACEN.
# Nada de porcentajes, estados ni puntuaciones por persona.
# Lo llama hechos_exportar() al final; no la usan las fichas ni su caché.
# =============================================================================

.DICHO_TIPOS <- c("dato", "hecho", "mensaje", "prediccion", "propuesta")
# Fuente primaria de cada fila: una por intervención, documento o publicación.
# Devuelve data.frame(k, t, u, h, p, o): clave, título, enlace, sha256, página,
# órgano (o red).
.dicho_fuentes <- function(con) {
    # origen_id «int_…#fN»; «tof_…#n#fN»; «pub_…»
    base <- "substr(origen_id, 1, instr(origen_id || '#', '#') - 1)"
    cortes <- DBI::dbGetQuery(con, sprintf(
        "SELECT i.id AS k, f.titulo AS t, f.url_original AS u,
            f.sha256 AS h, i.pagina AS p, i.organo AS o
        FROM intervencion i JOIN fuente f ON f.id = i.fuente_id
        WHERE i.id IN (SELECT DISTINCT %s FROM afirmacion
            WHERE atribucion LIKE 'intervencion:%%')", base))
    monc <- DBI::dbGetQuery(con, sprintf(
        "SELECT o.id AS k, o.titulo AS t, o.url AS u, o.sha256_html AS h,
            NULL AS p, 'La Moncloa' AS o
        FROM transcripcion_oficial o
        WHERE o.id IN (SELECT DISTINCT %s FROM afirmacion
            WHERE atribucion LIKE 'moncloa:%%')
            OR 'tof_' || o.id IN (SELECT DISTINCT %s FROM afirmacion
            WHERE atribucion LIKE 'moncloa:%%')", base, base))
    monc$k <- ifelse(startsWith(monc$k, "tof_"), monc$k,
        paste0("tof_", monc$k))
    pub <- DBI::dbGetQuery(con, sprintf(
        "SELECT p.id AS k, p.red || ' · ' || p.autor_red AS t, p.url AS u,
            p.sha256_json AS h, NULL AS p, p.red AS o
        FROM publicacion p
        WHERE p.id IN (SELECT DISTINCT %s FROM afirmacion
            WHERE atribucion LIKE 'canal:%%')", base))
    rbind(cortes, monc, pub)
}

# Redacciones de terceros que se tapan en los literales: direcciones con
# número (calle Valverde 42), y listas de nombres de víctimas de violencia
# machista (tras «:») o sus allegados citados por el nombre.
.RE_DIRECCION <- paste0("\\b(?:[Cc]alle|C/|[Aa]venida|[Aa]vda\\.?|[Pp]laza|",
    "[Pp]aseo|[Cc]arrer|[Cc]amino|[Tt]ravesía|[Rr]onda|[Cc]arretera)\\s+",
    "(?:de(?:l| la| los| las)?\\s+)?[A-ZÁÉÍÓÚÑ][\\wáéíóúñ'’-]+",
    "(?:\\s+[A-ZÁÉÍÓÚÑ][\\wáéíóúñ'’-]+){0,3},?\\s+",
    "(?:n[úu]mero\\s+|n[.º]+\\s*|núm\\.?\\s*)?\\d{1,3}\\b",
    "(?!\\s*(?:%|familias|personas|viviendas|euros|pisos|casas|hogares|",
    "por ciento|millones|mil\\b))")
.TAPAR_NOMBRE <- paste0("[A-ZÁÉÍÓÚÑ][a-záéíóúñü]+(?:\\s+(?:de la|del|de)\\s+",
    "[A-ZÁÉÍÓÚÑ][a-záéíóúñü]+|\\s+[A-ZÁÉÍÓÚÑ][a-záéíóúñü]+)?")
.TAPAR_LISTA <- paste0("(?<=:\\s)", .TAPAR_NOMBRE, "(?:\\s*[,;]\\s*",
    .TAPAR_NOMBRE, "){1,}(?:\\s+y\\s+", .TAPAR_NOMBRE, ")")
.RE_ALLEGADOS <- paste0("(?:seres queridos|familiares|familia|allegados)",
    "\\s+(?:de|del)\\s+\\K(?=[A-ZÁÉÍÓÚÑ]).+?(?=\\s*,?\\s*(?:y,?\\s+(?:por supuesto,?\\s+)?",
    "(?:de|con|hacia)\\s+(?:todas|todos|los|las)|así como|y también|;|\\.|$))")
.RE_VIOLENCIA <- paste0("(?i)violencia (machista|de género|vicaria)|",
    "asesinatos? machistas?|mujeres asesinadas|arrebatado la vida")

# Particulares con nombre (regla:retirar-nombres-v2,
# modelo/publicar/nombres_particulares.csv): un nombre propio que va con su
# edad, su residencia o una situación personal (desahucio, víctima,
# condena) se sustituye por «[nombre retirado]». En el patrón, {NM} es un
# nombre propio de 1 a 3 palabras ({NM0}: también a principio de frase) y
# \K marca dónde empieza lo que se tapa.
# Se salta lo que es una persona pública de la base (nombre con 2 palabras o
# más contenido en el de un ente persona).
.RE_NM0 <- paste0("[A-ZÁÉÍÓÚÑ][a-záéíóúñü]{2,}(?:\\s+(?:de la|del|de|i)\\s+",
    "[A-ZÁÉÍÓÚÑ][a-záéíóúñü]+|\\s+[A-ZÁÉÍÓÚÑ][a-záéíóúñü]+){0,2}")
.RE_NM <- paste0("(?<![.¿¡?!:]\\s)(?<!^)", .RE_NM0)

.dicho_norm_tokens <- function(x) {
    t <- strsplit(tolower(iconv(x, to = "ASCII//TRANSLIT")), "[^a-z]+")
    lapply(t, function(z) z[nzchar(z) & !z %in% c("de", "la", "del", "i")])
}

.dicho_publicos <- function(con) .dicho_norm_tokens(DBI::dbGetQuery(con,
    "SELECT nombre FROM ente WHERE tipo = 'persona'")$nombre)

# Dos archivos con la misma cabecera: el público (patrones genéricos) y el
# privado ($REALIDAD_PRIVADO/publicar/, con nombres literales; no va en git)
# (el público va primero: así los patrones tapan el nombre completo, con
# apellidos, antes de que el literal tape solo el nombre de pila)
.nombres_part_rutas <- function() c(
    "modelo/publicar/nombres_particulares.csv",
    file.path(.dir_privado(), "publicar", "nombres_particulares.csv"))

.dicho_particulares_reglas <- function(rutas = .nombres_part_rutas()) {
    r <- do.call(rbind, Filter(Negate(is.null), lapply(rutas,
        .csv_publicar)))
    if (is.null(r)) return(character(0))
    p <- gsub("{NM0}", .RE_NM0, r$patron[nzchar(r$patron)], fixed = TRUE)
    gsub("{NM}", .RE_NM, p, fixed = TRUE)
}

.dicho_tapar_particulares <- function(x, patrones, publicos) {
    pub <- function(s) { t <- .dicho_norm_tokens(s)[[1]]
        length(t) >= 2 && any(vapply(publicos, function(e) all(t %in% e),
            NA)) }
    for (re in patrones) {
        k <- grepl(re, x, perl = TRUE)
        x[k] <- vapply(x[k], function(s) {
            g <- gregexpr(re, s, perl = TRUE)
            z <- regmatches(s, g)[[1]]
            regmatches(s, g) <- list(ifelse(vapply(z, pub, NA), z,
                .MARCA_NOMBRE))
            s }, "", USE.NAMES = FALSE)
    }
    x
}

.dicho_tapar <- function(x, patrones = character(0), publicos = list()) {
    m <- .MARCA_NOMBRE
    dir <- grepl(.RE_DIRECCION, x, perl = TRUE)
    x <- gsub(.RE_DIRECCION, "[dirección retirada]", x, perl = TRUE)
    # con un domicilio, también el nombre de pila tras «la señora» o «doña»
    x[dir] <- gsub(paste0("\\b(la señora|doña)\\s+", .TAPAR_NOMBRE),
        paste0("\\1 ", m), x[dir], perl = TRUE)
    vio <- grepl(.RE_VIOLENCIA, x, perl = TRUE)
    for (re in c(.TAPAR_LISTA, .RE_ALLEGADOS)) {
        k <- vio & grepl(re, x, perl = TRUE)
        x[k] <- vapply(x[k], function(s) {
            p <- gregexpr(re, s, perl = TRUE)
            regmatches(s, p) <- lapply(regmatches(s, p), function(z)
                gsub(.TAPAR_NOMBRE, m, z, perl = TRUE))
            s }, "", USE.NAMES = FALSE)
    }
    if (length(patrones)) x <- .dicho_tapar_particulares(x, patrones,
        publicos)
    x
}

# La persona se dedujo del cargo (no la nombra la fuente en ese turno):
# La Moncloa «documento» (cargo en el mismo documento) y «presidente»
.DICHO_DEDUCIDO <- c("moncloa:documento", "moncloa:presidente")

# Reglas públicas de quién entra (regla:dicho-quien-v1). Columnas: patron,
# motivo, regla, desde, autor.
.dicho_cargos_reglas <- function(
        ruta = "modelo/publicar/dicho_cargos.csv") {
    r <- .csv_publicar(ruta)
    if (is.null(r)) return(character(0))
    r$patron[nzchar(r$patron)]
}

#' Quién entra en la vista «Lo que dicen» (regla:dicho-quien-v1)
#'
#' Solo personas con vínculo de diputado, senador o cargo, o con un cargo
#' público en alguna intervención (patrones de `dicho_cargos.csv`, sin
#' distinguir mayúsculas).
#' @param con Conexión DBI.
#' @param ids ids de ente de tipo persona entre los que elegir.
#' @param patrones patrones de cargo público.
#' @return ids que entran.
#' @export
dicho_quien_entran <- function(con, ids, patrones = .dicho_cargos_reglas()) {
    vin <- DBI::dbGetQuery(con, "SELECT DISTINCT ente_a AS id FROM
        ente_vinculo WHERE tipo IN ('diputado', 'senador', 'cargo')")$id
    x <- DBI::dbGetQuery(con, "SELECT DISTINCT hablante_id, cargo
        FROM intervencion
        WHERE hablante_id IS NOT NULL AND cargo IS NOT NULL")
    si <- rep(FALSE, nrow(x))
    for (p in patrones) si <- si | grepl(p, x$cargo, ignore.case = TRUE,
        perl = TRUE)
    intersect(ids, unique(c(vin, x$hablante_id[si])))
}

.dicho_datos <- function(con, retiradas = .retiradas_leer()) {
    d <- DBI::dbGetQuery(con, "SELECT a.id, a.quien_ente_id AS ente, e.nombre,
            e.tipo AS clase, a.literal, a.fecha_dicho AS fecha, a.tipo,
            a.atribucion, a.origen_id
        FROM afirmacion a JOIN ente e ON e.id = a.quien_ente_id
        WHERE a.atribucion IS NOT NULL AND a.estado != 'descartada'
            AND a.fecha_dicho IS NOT NULL AND a.equivale_a IS NULL
            AND a.atribucion != 'moncloa:cercanos' AND e.tipo = 'persona'")
    # retiradas por frase (tabla afirmacion, columna id)
    fr <- retiradas$valor[retiradas$tabla == "afirmacion" &
        retiradas$columna == "id"]
    d <- d[!d$id %in% fr, ]
    d$ded <- ifelse(d$atribucion %in% .DICHO_DEDUCIDO, 1L, NA_integer_)
    d$literal <- .dicho_tapar(d$literal, .dicho_particulares_reglas(),
        .dicho_publicos(con))
    d$k <- sub("#.*$", "", d$origen_id)
    d$k <- ifelse(grepl("^int_|^pub_", d$k), d$k, paste0("tof_",
        sub("^tof_", "", d$k)))
    d$origen_id <- NULL
    d[order(d$fecha, decreasing = TRUE), ]
}

# Una persona: ficha con sus frases y su tabla de fuentes
.dicho_persona <- function(d, fu, generado, ficha = FALSE) {
    ks <- unique(d$k)
    f <- fu[match(ks, fu$k), , drop = FALSE]
    fuentes <- lapply(seq_along(ks), function(i) {
        x <- as.list(f[i, c("t", "u", "h", "p", "o")])
        x[!vapply(x, function(z) length(z) == 1 && !is.na(z), NA)] <- NULL
        x })
    fi <- match(d$k, ks) - 1L
    fi[is.na(f$u[match(d$k, ks)])] <- NA
    a <- lapply(seq_len(nrow(d)), function(i) list(d$fecha[i], d$tipo[i],
        d$literal[i], fi[i], d$ded[i]))
    list(generado = generado, id = d$ente[1], nombre = d$nombre[1],
        clase = d$clase[1], atribucion = "regla:atribucion-v1",
        regla_quien = "regla:dicho-quien-v1", ficha = ficha,
        cols = c("fecha", "tipo", "literal", "fuente", "ded"),
        fuentes = fuentes, a = a)
}

# Fila del índice: conteos por tipo (sin porcentajes ni estados) y fechas
.dicho_indice_fila <- function(d) {
    list(d$ente[1], d$nombre[1], d$clase[1], nrow(d), min(d$fecha),
        max(d$fecha),
        unname(vapply(.DICHO_TIPOS, function(t) sum(d$tipo == t), 1L)))
}

# Firma de lo que se exporta: si no cambió (ni el código ni las filas ni los
# nombres ni los excluidos) y los ficheros existen, no se rehace (≈35 s)
.dicho_firma <- function(con, ex, ret) {
    q <- function(s) DBI::dbGetQuery(con, s)
    digest::digest(list(unname(tools::md5sum("R/hechos_atribuidas.R")),
        unname(tools::md5sum("modelo/publicar/dicho_cargos.csv")),
        unname(tools::md5sum(Filter(file.exists,
            .nombres_part_rutas()))),
        ex, ret,
        q("SELECT atribucion, count(*) AS n, max(rowid) AS m,
                total(length(literal)) AS c, total(equivale_a IS NOT NULL)
                AS e
            FROM afirmacion WHERE atribucion IS NOT NULL
                AND estado != 'descartada' GROUP BY atribucion"),
        q("SELECT count(*) AS n, total(length(nombre)) AS l FROM ente
            WHERE id IN (SELECT quien_ente_id FROM afirmacion
                WHERE atribucion IS NOT NULL)"),
        q("SELECT count(*) AS n, max(rowid) AS m FROM intervencion"),
        q("SELECT count(*) AS n, max(rowid) AS m FROM ente_vinculo
            WHERE tipo IN ('diputado', 'senador', 'cargo')")))
}

hechos_atribuidas_exportar <- function(con, dir = "web/datos/hechos",
        est = new.env(), forzar = FALSE) {
    est$escritos <- est$escritos %||% 0L
    est$iguales <- est$iguales %||% 0L
    est$borrados <- est$borrados %||% 0L
    sub_dir <- file.path(dir, "dicho")
    dir.create(sub_dir, recursive = TRUE, showWarnings = FALSE)
    ex <- tryCatch(hablantes_excluidos(con)$ids, error = function(e) {
        .publicar_freno("hechos_dicho", e)
        stop(e)
    })
    .publicar_freno("hechos_dicho")
    ret <- .retiradas_leer()
    ruta_f <- "data/cache/hechos/dicho_firma.rds"
    firma <- .dicho_firma(con, ex, ret)
    if (!forzar && file.exists(file.path(sub_dir, "indice.json")) &&
            file.exists(ruta_f) && identical(tryCatch(readRDS(ruta_f),
                error = function(e) NULL), firma)) return(invisible(0L))
    d <- .dicho_datos(con, ret)
    d <- d[!d$ente %in% ex, ]
    d <- d[d$ente %in% dicho_quien_entran(con, unique(d$ente)), ]
    fu <- .dicho_fuentes(con)
    gen <- .ahora()
    por <- split(d, d$ente)
    dir_p <- file.path(dirname(dir), "p")
    for (p in por) .hx_escribir(.dicho_persona(p, fu, gen,
        file.exists(file.path(dir_p, paste0(p$ente[1], ".json")))),
        file.path(sub_dir, paste0(p$ente[1], ".json")), est,
        ignorar_generado = TRUE, auto_unbox = TRUE, null = "null",
        na = "null", digits = NA)
    filas <- lapply(por, .dicho_indice_fila)
    filas <- unname(filas[order(-vapply(filas, `[[`, 1L, 4L))])
    .hx_escribir(list(generado = gen, atribucion = "regla:atribucion-v1",
        regla_quien = "regla:dicho-quien-v1",
        cols = c("id", "nombre", "clase", "n", "desde", "ultima", "tipos"),
        tipos = .DICHO_TIPOS, p = filas),
        file.path(sub_dir, "indice.json"), est, ignorar_generado = TRUE,
        auto_unbox = TRUE, null = "null", na = "null", digits = NA)
    # personas que ya no están (excluidas o sin frases)
    sob <- setdiff(list.files(sub_dir, "^ent_.*\\.json$"),
        paste0(names(por), ".json"))
    if (length(sob)) { unlink(file.path(sub_dir, sob))
        est$borrados <- est$borrados + length(sob) }
    dir.create(dirname(ruta_f), recursive = TRUE, showWarnings = FALSE)
    saveRDS(firma, ruta_f)
    message(sprintf("HECHOS: %d frases atribuidas de %d personas",
        nrow(d), length(por)))
    invisible(length(por))
}
