# =============================================================================
# verificacion_auto.R  —  Nivel 1: literal comprobado por máquina
#
# Una declaración sacada del Diario de Sesiones se publica sin firma humana
# solo si pasa TODAS estas comprobaciones fijas (sin modelos de lenguaje):
#
#   literal      el fragmento aparece tal cual en el turno oficial
#   atribucion   el turno tiene hablante identificado y coincide
#   integridad   el PDF archivado sigue teniendo el sha256 registrado
#   frases       empieza y acaba en límite de frase (no corta frases)
#   longitud     al menos 8 palabras
#   comillas     no está dentro de unas comillas abiertas (cita ajena)
#   contexto     ninguna regla de modelo/verificacion/contexto.csv bloquea
#                (cita de otra persona, pregunta, hipótesis, risas, réplica…)
#
# Lo que no pasa se queda como candidata, con los motivos guardados, para
# revisión humana. El contexto (frases antes y después, literales del mismo
# turno) se guarda y se publica siempre con la declaración.
#
# Auditoría: una muestra al azar de las automáticas se revisa a mano
# (ratificar o retirar). Si con 20 o más revisadas se retira más del 5 %,
# la verificación automática se suspende hasta corregir las reglas.
#
# API pública:
#   contexto_reglas()           →  lee el CSV de reglas de contexto
#   comprobar_contexto()        →  comprobaciones de texto + contexto
#   verificar_literal_auto()    →  aplica el nivel 1 a candidatas
#   ratificar_declaracion()     →  una persona confirma una automática (nivel 2)
#   retirar_declaracion()       →  una persona retira una automática
#   auditoria_auto()            →  resumen de la auditoría
#   auditoria_muestra()         →  muestra al azar para revisar
# =============================================================================

.VERSION_AUTO   <- "auto:literal-v1"
.AUDIT_MIN      <- 20
.AUDIT_MAX_TASA <- 0.05
.ABREVIATURAS   <- c("sr", "sra", "srs", "sres", "art", "arts", "núm", "pág",
    "etc", "ee", "uu", "d", "dña", "excmo", "excma")

#' Leer las reglas de contexto
#'
#' @param ruta CSV con columnas `id`, `zona` (`fragmento`, `antes_cerca`,
#'   `despues_cerca`), `patron` (regex PCRE, sin distinguir mayúsculas) y
#'   `motivo`.
#' @export
contexto_reglas <- function(ruta = getOption("realidad.contexto",
    "modelo/verificacion/contexto.csv")) {
    r <- utils::read.csv(ruta, stringsAsFactors = FALSE, encoding = "UTF-8")
    stopifnot(all(c("id", "zona", "patron", "motivo") %in% names(r)),
        all(r$zona %in% c("fragmento", "antes_cerca", "despues_cerca")))
    r
}

# Troceo en frases: corta tras . ! ? … seguido de espacio y mayúscula, signo
# de apertura o paréntesis, salvo abreviaturas.
.frases <- function(s) {
    if (!nzchar(s)) return(character(0))
    p <- strsplit(s, "(?<=[.!?…])\\s+(?=[A-ZÁÉÍÓÚÑ¿¡«\"(—])", perl = TRUE)[[1]]
    out <- character(0)
    for (x in p) {
        ult <- tolower(sub(".*?([[:alpha:]]+)\\.$", "\\1",
            if (length(out)) out[length(out)] else ""))
        if (length(out) && ult %in%
                .ABREVIATURAS) out[length(out)] <- paste(out[length(out)], x)
        else out <- c(out, x)
    }
    out
}

.recorta <- function(s, max, desde_final) {
    if (nchar(s) <= max) return(s)
    if (desde_final) paste0("…", substr(s, nchar(s) - max + 1, nchar(s)))
    else paste0(substr(s, 1, max), "…")
}

#' Comprobaciones de texto y contexto de un fragmento
#'
#' @param texto Texto oficial completo del turno.
#' @param fragmento Fragmento seleccionado.
#' @param reglas Salida de [contexto_reglas()].
#' @param min_palabras Longitud mínima del fragmento.
#' @return Lista: `ok`, `motivos` (vector), `antes`, `despues` (contexto
#' literal).
#' @export
comprobar_contexto <- function(texto, fragmento, reglas = contexto_reglas(),
        min_palabras = 8) {
    norm <- function(s) gsub("\\s+", " ", trimws(s))
    texto <- norm(texto)
    fragmento <- norm(fragmento)
    pos <- regexpr(fragmento, texto, fixed = TRUE)[1]
    if (pos <
            0) return(list(ok = FALSE,
                motivos = "literal: no aparece en el turno", antes = NA,
                despues = NA))

    previo <- trimws(substr(texto, 1, pos - 1))
    tras   <- trimws(substr(texto, pos + nchar(fragmento), nchar(texto)))
    f_ant <- .frases(previo)
    f_des <- .frases(tras)
    antes   <- if (length(f_ant)) .recorta(paste(utils::tail(f_ant, 2),
        collapse = " "), 400, TRUE) else ""
    despues <- if (length(f_des)) .recorta(paste(utils::head(f_des, 2),
        collapse = " "), 400, FALSE) else ""

    motivos <- character(0)
    ult_palabra <- tolower(sub(".*?([[:alpha:]]+)\\.$", "\\1", previo))
    empieza <- !nzchar(previo) ||
        (grepl("[.!?…:;)]$", previo) &&
            !(grepl("\\.$", previo) && ult_palabra %in% .ABREVIATURAS))
    acaba <- !nzchar(tras) || grepl("[.!?…][»\")]?$", fragmento)
    if (!empieza) motivos <- c(motivos, "frases: empieza a mitad de frase")
    if (!acaba)   motivos <- c(motivos, "frases: acaba a mitad de frase")
    if (lengths(strsplit(fragmento, "\\s+")) < min_palabras)
        motivos <- c(motivos,
            sprintf("longitud: menos de %d palabras", min_palabras))

    cuenta <- function(patron) lengths(regmatches(previo,
        gregexpr(patron, previo, perl = TRUE)))
    if (cuenta("«") > cuenta("»") || cuenta("“") > cuenta("”") ||
            cuenta("\"") %% 2 == 1)
                motivos <- c(motivos,
                    "comillas: está dentro de una cita entre comillas")

    zonas <- list(fragmento = fragmento,
        antes_cerca = if (length(f_ant)) f_ant[length(f_ant)] else "",
        despues_cerca = if (length(f_des)) f_des[1] else "")
    for (i in seq_len(nrow(reglas)))
        if (grepl(paste0("(?i)", reglas$patron[i]), zonas[[reglas$zona[i]]],
            perl = TRUE))
                motivos <- c(motivos,
                    sprintf("contexto/%s: %s", reglas$id[i], reglas$motivo[i]))

    list(ok = !length(motivos), motivos = motivos, antes = antes,
        despues = despues)
}

# El PDF archivado sigue siendo el registrado (sha256). Caché por fuente.
.integridad_cache <- new.env()
.integridad_ok <- function(con, fuente_id) {
    if (
            !is.null(.integridad_cache[[fuente_id]])) return(
                .integridad_cache[[fuente_id]])
    f <- DBI::dbGetQuery(con,
        "SELECT sha256, ruta_archivo FROM fuente WHERE id = ?",
        params = list(fuente_id))
    ok <- nrow(f) == 1 && !is.na(f$sha256) && !is.na(f$ruta_archivo) &&
        file.exists(f$ruta_archivo) &&
        identical(digest::digest(file = f$ruta_archivo, algo = "sha256"),
            f$sha256)
    assign(fuente_id, ok, envir = .integridad_cache)
    ok
}

#' Resumen de la auditoría de las verificaciones automáticas
#'
#' @return data.frame con `automaticas` (vigentes de nivel 1), `revisadas`,
#'   `ratificadas`, `retiradas`, `tasa_retirada` y `suspendida`.
#' @export
auditoria_auto <- function(con) {
    h <- DBI::dbGetQuery(con, "SELECT accion, COUNT(*) AS n
        FROM historial
        WHERE tabla IN ('declaracion', 'relacion') AND accion IN
            ('ratificada_auto', 'retirada_auto')
        GROUP BY accion")
    n <- function(a) if (a %in% h$accion) h$n[h$accion == a] else 0L
    rat <- n("ratificada_auto")
    ret <- n("retirada_auto")
    rev <- rat + ret
    tasa <- if (rev) ret / rev else NA_real_
    data.frame(
        automaticas = DBI::dbGetQuery(con,
            "SELECT COUNT(*) AS n
                FROM declaracion
                WHERE estado = 'verificada' AND nivel = 1")$n +
        DBI::dbGetQuery(con, "SELECT COUNT(*) AS n
            FROM relacion
            WHERE estado = 'verificada' AND verificado_por LIKE 'auto:%'")$n,
        revisadas = rev, ratificadas = rat, retiradas = ret,
        tasa_retirada = tasa,
        suspendida = rev >= .AUDIT_MIN && tasa > .AUDIT_MAX_TASA)
}

#' Muestra al azar de declaraciones automáticas aún no revisadas
#' @export
auditoria_muestra <- function(con, n = 20) {
    DBI::dbGetQuery(con, "SELECT d.id, d.texto_literal FROM declaracion d
                          WHERE d.estado = 'verificada' AND d.nivel = 1
                          ORDER BY RANDOM() LIMIT ?", params = list(n))
}

#' Verificación automática de nivel 1
#'
#' Aplica las comprobaciones a declaraciones candidatas que salen de una
#' intervención con texto oficial. Guarda siempre el contexto y el resultado;
#' solo las que pasan todo quedan verificadas, firmadas `auto:literal-v1`.
#'
#' @param ids Declaraciones a comprobar; `NULL` = todas las candidatas con
#' intervención.
#' @param aplicar Si `FALSE`, solo guarda contexto y comprobaciones, sin
#' verificar.
#' @param min_palabras Longitud mínima (8; los anuncios de voto usan 3).
#' @return data.frame `id`, `ok`, `comprobacion`.
#' @export
verificar_literal_auto <- function(con, ids = NULL, reglas = contexto_reglas(),
        aplicar = TRUE, min_palabras = 8) {
    au <- auditoria_auto(con)
    suspendida <- au$suspendida
    if (
            suspendida) warning(
                sprintf(
                    paste0("Verificación automática suspendida: %d de %d ",
                        "revisadas retiradas (%.0f %%). "),
                    au$retiradas, au$revisadas, 100 * au$tasa_retirada),
                "Se guarda el contexto pero nada se verifica.")
    d <- DBI::dbGetQuery(con, paste(
        "SELECT d.id, d.texto_literal, d.hablante_id, x.hablante_id AS
                hablante_turno, x.texto, x.texto_origen, x.fuente_id AS
                fuente_turno
            FROM declaracion d
            JOIN intervencion x ON x.id = d.intervencion_id
            WHERE d.estado = 'candidata'",
        if (!is.null(ids)) sprintf("AND d.id IN (%s)", .lista_sql(ids))))
    out <- data.frame(id = d$id, ok = FALSE, comprobacion = NA_character_)
    for (i in seq_len(nrow(d))) {
        x <- d[i, ]
        cx <- comprobar_contexto(x$texto, x$texto_literal, reglas, min_palabras)
        m <- cx$motivos
        if (is.na(x$texto_origen) || x$texto_origen != "pdf_oficial") m <- c(m,
            "literal: el texto no es del PDF oficial")
        if (is.na(x$hablante_turno) || x$hablante_turno !=
                x$hablante_id) m <- c(m,
                    "atribucion: hablante no coincide con el turno")
        if (!.integridad_ok(con, x$fuente_turno)) m <- c(m,
            "integridad: el PDF archivado no coincide con su sha256")
        if (suspendida) m <- c(m,
            "auditoria: verificación automática suspendida")
        ok <- !length(m)
        out$ok[i] <- ok
        out$comprobacion[i] <- if (ok) "ok" else paste(m, collapse = "; ")
        .transaccion(con, {
            DBI::dbExecute(con,
                "UPDATE declaracion
                    SET contexto_antes = ?, contexto_despues = ?, comprobacion
                        = ?
                    WHERE id = ?",
                    params = list(cx$antes, cx$despues, out$comprobacion[i],
                        x$id))
            if (ok && aplicar) {
                DBI::dbExecute(con,
                    "UPDATE declaracion
                        SET estado = 'verificada', nivel = 1, verificado_por =
                            ?, verificado_en = ?
                        WHERE id = ?",
                    params = list(.VERSION_AUTO, .ahora(), x$id))
                .historial(con, "declaracion", x$id, "verificada",
                    list(verificado_por = .VERSION_AUTO, nivel = 1))
            }
        })
    }
    out
}

# Una persona revisa una automática: ratificar (pasa a nivel 2) o retirar.
.revisar_auto <- function(con, id, accion, verificador) {
    .transaccion(con, {
        d <- DBI::dbGetQuery(con,
            "SELECT nivel, estado FROM declaracion WHERE id = ?",
            params = list(id))
        if (nrow(d) != 1 || is.na(d$nivel) || d$nivel != 1 || d$estado !=
                "verificada")
                    stop("La declaración ", id,
                        " no es una verificación automática vigente.")
        if (accion == "ratificada_auto")
            DBI::dbExecute(con,
                paste0("UPDATE declaracion SET nivel = 2, verificado_por = ",
                    "?, verificado_en = ? WHERE id = ?"),
                params = list(verificador, .ahora(), id))
        else
            DBI::dbExecute(con,
                "UPDATE declaracion
                    SET estado = 'descartada', nivel = NULL, verificado_por =
                        ?, verificado_en = ?
                    WHERE id = ?",
                params = list(verificador, .ahora(), id))
        .historial(con, "declaracion", id, accion,
            list(verificado_por = verificador))
    })
    invisible(id)
}

#' Ratificar una declaración verificada automáticamente (pasa a nivel 2)
#' @export
ratificar_declaracion <- function(con, id, verificador = usuario_actual())
    .revisar_auto(con, id, "ratificada_auto", verificador)

#' Retirar una declaración verificada automáticamente (cuenta en la auditoría)
#' @export
retirar_declaracion <- function(con, id, verificador = usuario_actual())
    .revisar_auto(con, id, "retirada_auto", verificador)
