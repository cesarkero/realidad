# =============================================================================
# db.R  —  Conexión y migraciones de la base de datos
#
# Fase de prototipo: SQLite local (data/realidad.sqlite).
# Más adelante: PostgreSQL en el servidor Ubuntu (docker). El esquema en
# inst/sql/ es SQL portable, así que el cambio es solo de conexión.
#
# Migraciones: inst/sql/NNN_*.sql, aplicadas en orden numérico. La versión
# aplicada se guarda en la tabla esquema_version.
#
# API pública:
#   db_conectar()   →  abre la conexión (SQLite o PostgreSQL)
#   db_migrar()     →  aplica las migraciones pendientes
#   db_version()    →  última migración aplicada (0 si ninguna)
# =============================================================================

#' Conectar a la base de datos
#'
#' @param ruta Ruta del fichero SQLite. Ignorado si `motor = "postgres"`.
#' @param motor `"sqlite"` (por defecto) o `"postgres"`. Para PostgreSQL se
#'   leen las variables de entorno `REALIDAD_PG_*` (en `.env`).
#' @param solo_lectura `TRUE` abre el SQLite en solo lectura: sin crear la
#'   carpeta ni cambiar el modo del diario (WAL); el resto, igual.
#' @return Conexión DBI.
#' @export
db_conectar <- function(ruta = "data/realidad.sqlite",
    motor = c("sqlite", "postgres"), solo_lectura = FALSE) {
    motor <- match.arg(motor)

    if (motor == "postgres") {
        if (!requireNamespace("RPostgres", quietly = TRUE))
            stop("Falta el paquete RPostgres.")
        return(DBI::dbConnect(
            RPostgres::Postgres(), host     = Sys.getenv("REALIDAD_PG_HOST"),
            port     = as.integer(Sys.getenv("REALIDAD_PG_PORT", "5432")),
            dbname   = Sys.getenv("REALIDAD_PG_DB"),
            user     = Sys.getenv("REALIDAD_PG_USER"),
            password = Sys.getenv("REALIDAD_PG_PASSWORD")
        ))
    }

    if (solo_lectura) {
        con <- DBI::dbConnect(RSQLite::SQLite(), ruta,
            flags = RSQLite::SQLITE_RO)
    } else {
        dir.create(dirname(ruta), showWarnings = FALSE, recursive = TRUE)
        con <- DBI::dbConnect(RSQLite::SQLite(), ruta)
    }
    # SQLite no comprueba claves foráneas salvo que se active por conexión
    DBI::dbExecute(con, "PRAGMA foreign_keys = ON")
    # WAL + synchronous NORMAL: las cargas hacen miles de transacciones pequeñas
    if (!solo_lectura) {
        DBI::dbExecute(con, "PRAGMA journal_mode = WAL")
        DBI::dbExecute(con, "PRAGMA synchronous = NORMAL")
    }
    # Si otro proceso escribe (p.ej. una extracción en segundo plano), esperar
    # hasta 2 minutos en vez de fallar con "database is locked".
    DBI::dbExecute(con, "PRAGMA busy_timeout = 120000")
    # lectura más rápida (medidas en notas/plan_base.md):
    # 256 MB de caché por conexión, la base
    # leída por memoria (mmap, hasta 8 GB; el sistema comparte esas páginas
    # entre procesos) y tablas temporales en RAM.
    # No cambian los datos; deshacer = quitar estas tres líneas.
    DBI::dbExecute(con, "PRAGMA cache_size = -262144")
    DBI::dbExecute(con, "PRAGMA mmap_size = 8589934592")
    DBI::dbExecute(con, "PRAGMA temp_store = MEMORY")
    con
}

#' Versión de esquema aplicada
#'
#' @param con Conexión DBI.
#' @return Entero: número de la última migración aplicada (0 si ninguna).
#' @export
db_version <- function(con) {
    if (!DBI::dbExistsTable(con, "esquema_version")) return(0L)
    v <- DBI::dbGetQuery(con, "SELECT MAX(version) AS v FROM esquema_version")$v
    if (is.na(v)) 0L else as.integer(v)
}

#' Aplicar migraciones pendientes
#'
#' Ejecuta, en orden y dentro de una transacción cada una, los ficheros
#' `inst/sql/NNN_*.sql` cuyo número sea mayor que la versión actual.
#'
#' @param con Conexión DBI.
#' @return Invisible: versiones aplicadas en esta llamada.
#' @export
db_migrar <- function(con) {
    if (!DBI::dbExistsTable(con, "esquema_version"))
        DBI::dbExecute(con, "CREATE TABLE esquema_version (
                                 version     INTEGER PRIMARY KEY,
                                 fichero     TEXT NOT NULL,
                                 aplicada_en TEXT NOT NULL)")

    ficheros <- sort(list.files(system.file("sql", package = "realidad"),
        pattern = "^[0-9]{3}_.*\\.sql$", full.names = TRUE
    ))
    # Se aplica toda migración que no conste en esquema_version, aunque su
    # número sea menor que el de otra ya aplicada (ficheros creados en paralelo)
    hechas <- DBI::dbGetQuery(con,
        "SELECT version FROM esquema_version")$version
    aplicadas <- integer(0)

    for (f in ficheros) {
        v <- as.integer(substr(basename(f), 1, 3))
        if (v %in% hechas) next

        DBI::dbWithTransaction(con, {
            for (sentencia in .sql_sentencias(f)) DBI::dbExecute(con, sentencia)
            DBI::dbExecute(con,
                paste0("INSERT INTO esquema_version (version, fichero, ",
                    "aplicada_en) VALUES (?, ?, ?)"),
                params = list(v, basename(f), .ahora())
            )
        })
        message("Migración aplicada: ", basename(f))
        aplicadas <- c(aplicadas, v)
    }
    if (!length(aplicadas)) message("Esquema al día (versión ", db_version(con),
        ").")
    invisible(aplicadas)
}

# Parte un fichero SQL en sentencias: quita comentarios de línea completa
# y corta en ";" a final de línea (convención de inst/sql/).
.sql_sentencias <- function(fichero) {
    lineas <- readLines(fichero, encoding = "UTF-8", warn = FALSE)
    lineas <- lineas[!grepl("^\\s*--", lineas)]
    texto <- paste(lineas, collapse = "\n")
    partes <- trimws(strsplit(texto, ";\\s*(\n|$)")[[1]])
    partes[nzchar(partes)]
}

# Transacción reentrante: si ya hay una abierta (p.ej. un conector agrupa
# todo un fichero en una sola), el código se suma a ella en vez de abrir otra.
# Una sola transacción por fichero acelera mucho las cargas en disco lento.
.estado <- new.env(parent = emptyenv())
# sal de la sesión para nuevo_id(): distinta en cada proceso aunque coincidan
# hora y pid
.estado$sal_id <- paste(sample.int(.Machine$integer.max, 2), collapse = "-")

.transaccion <- function(con, code) {
    if (isTRUE(.estado$en_transaccion)) return(force(code))
    .estado$en_transaccion <- TRUE
    on.exit(.estado$en_transaccion <- FALSE, add = TRUE)
    DBI::dbWithTransaction(con, code)
}

# Marca de tiempo ISO 8601 en UTC (formato único en toda la base).
.ahora <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

# Fecha de corte de modelo/calendario.csv (clave,fecha,nota): cuándo empieza o
# deja de correr algo, en un solo sitio
.calendario <- function(clave) {
    c <- utils::read.csv(file.path(.raiz(), "modelo", "calendario.csv"),
        colClasses = "character", encoding = "UTF-8")
    f <- c$fecha[c$clave == clave]
    if (length(f) != 1) stop("modelo/calendario.csv: falta la clave ", clave)
    as.Date(f)
}
