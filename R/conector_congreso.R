# =============================================================================
# conector_congreso.R  —  Datos abiertos del Congreso de los Diputados
#
# Origen: congreso_opendata (modelo/origenes/origenes.csv).
#   https://www.congreso.es/es/opendata/diputados
#   https://www.congreso.es/es/opendata/intervenciones
#
# Los ficheros se regeneran a diario con la fecha en el nombre
# (DiputadosActivos__AAAAMMDDhhmmss.json), así que se localizan leyendo la
# página. Cada descarga se archiva en fuentes/CONGRESO/ y se registra como
# fuente (documento_oficial, con sha256).
#
# Diputados
#   - Legislatura en curso: DiputadosActivos + DiputadosDeBaja. Solo traen el
#     ÚLTIMO grupo de cada persona (el historial de grupos se pierde).
#     Tras la disolución (06/10/2026) "activos" = Diputación Permanente
#     (previsiblemente), no la cámara entera.
#   - Legislaturas cerradas: odsDiputados00 (Constituyente) … odsDiputados14
#     (XIV). Una fila por paso por un grupo, así que sí conservan el historial.
#   - La persona se identifica por el literal "Apellidos, Nombre" del
#     Congreso (sistema congreso_diputado). Posibles homónimos entre
#     legislaturas lejanas: se resuelven con Wikidata (conector_wikidata.R).
#   - No se cargan las biografías (datos personales sin uso en el proyecto).
#
# Intervenciones (legislatura en curso)
#   - Índice oficial: orador, órgano, iniciativa, hora, página del Diario de
#     Sesiones y vídeo (mp4). Se cargan los turnos de palabra en la tabla
#     intervencion; las votaciones (sin orador) se excluyen.
#   - Texto: se extrae del PDF del Diario de Sesiones con reglas fijas
#     (cabeceras "El señor APELLIDOS:" / "La señora CARGO (Apellidos):") y se
#     asigna a cada intervención del índice por orden, página y apellidos.
#
# API pública:
#   congreso_descargar_diputados(), congreso_cargar_diputados()
#   congreso_descargar_intervenciones(), congreso_cargar_intervenciones()
#   congreso_extraer_texto_diario()
# =============================================================================

.CONGRESO_BASE <- "https://www.congreso.es"
.CONGRESO_PAG <- c(diputados = "https://www.congreso.es/es/opendata/diputados",
    intervenciones = "https://www.congreso.es/es/opendata/intervenciones")
.LEGISLATURAS <- c("Constituyente", "I", "II", "III", "IV", "V", "VI", "VII",
    "VIII",
    "IX", "X", "XI", "XII", "XIII", "XIV", "XV")

# --- Descarga ----------------------------------------------------------------

#' Descargar ficheros de diputados
#'
#' @param dir Carpeta de archivo (p.ej. `fuentes/CONGRESO/diputados`).
#' @param conjuntos Prefijos de fichero: `"DiputadosActivos"`,
#'   `"DiputadosDeBaja"` (legislatura en curso) u `"odsDiputados00"` …
#'   `"odsDiputados14"` (legislaturas cerradas).
#' @return data.frame `conjunto`, `legislatura`, `url`, `ruta`, `sha256`,
#'   `fecha_captura`.
#' @export
congreso_descargar_diputados <- function(dir,
    conjuntos = c("DiputadosActivos", "DiputadosDeBaja")) {
    d <- .congreso_descargar(dir, "diputados", conjuntos)
    d$legislatura <- ifelse(grepl("^odsDiputados", d$conjunto),
        .LEGISLATURAS[as.integer(sub("odsDiputados", "", d$conjunto)) + 1],
        "XV")
    d
}

#' Descargar el índice cronológico de intervenciones (legislatura en curso)
#' @inheritParams congreso_descargar_diputados
#' @export
congreso_descargar_intervenciones <- function(dir) {
    .congreso_descargar(dir, "intervenciones", "IntervencionesCronologicamente")
}

.congreso_descargar <- function(dir, seccion, conjuntos) {
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    # si la página falla (403 el 27 y 28-11-2026 con la firma antigua), se
    # usa el último JSON guardado (a mano, ver R/congreso_manual.R)
    html <- tryCatch(.congreso_get(.CONGRESO_PAG[[seccion]]),
        error = function(e) {
            message("Congreso (", seccion, "): ", conditionMessage(e),
                " Se usa la última copia guardada.")
            NULL
        })

    filas <- lapply(conjuntos, function(cj) {
        rel <- if (is.null(html)) {
            sprintf("/webpublica/opendata/%s/%s", seccion,
                .congreso_local(dir, cj))
        } else unique(regmatches(html, gregexpr(
            sprintf("/webpublica/opendata/%s/%s__[0-9]+\\.json", seccion, cj),
            html))[[1]])
        if (length(rel) != 1) stop("No se encuentra un único JSON de ", cj,
            " en la página.")
        url <- paste0(.CONGRESO_BASE, rel)
        ruta <- file.path(dir, basename(rel))
        if (!file.exists(ruta)) .congreso_get(url, ruta)
        data.frame(conjunto = cj, url = url, ruta = ruta,
            sha256 = digest::digest(file = ruta, algo = "sha256"),
            fecha_captura = format(file.mtime(ruta), "%Y-%m-%dT%H:%M:%SZ",
                tz = "UTC"))
    })
    do.call(rbind, filas)
}

# GET; con `ruta` guarda el cuerpo en disco (binario), sin ella devuelve texto.
.congreso_get <- function(url, ruta = NULL) {
    req <- httr2::request(url) |>
        httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_retry(max_tries = 3) |>
        httr2::req_timeout(300)
    if (!is.null(ruta)) return(invisible(httr2::req_perform(req, path = ruta)))
    httr2::resp_body_string(httr2::req_perform(req), encoding = "UTF-8")
}

# Registra el fichero descargado como fuente (o recupera la existente).
.congreso_fuente <- function(con, d, titulo) {
    fuente <- fuente_por_url(con, d$url)
    if (!is.na(fuente)) return(fuente)
    alta_fuente(con, "documento_oficial", d$url,
        descubierto_via = "conector:congreso_opendata", titulo = titulo,
        fecha_publicacion = .congreso_fecha_fichero(d$url),
        fecha_captura = d$fecha_captura, sha256 = d$sha256,
        ruta_archivo = d$ruta,
        origen_id = "congreso_opendata", medio_id = .congreso_ente(con),
        licencia = "Datos abiertos del Congreso")
}

.congreso_ente <- function(con) {
    id <- DBI::dbGetQuery(con,
        "SELECT ente_id FROM origen WHERE id = 'congreso_opendata'")$ente_id
    if (!length(id) || is.na(id))
        stop(
            paste0("El origen congreso_opendata no está sincronizado o no ",
                "tiene ente: ejecuta origenes_sincronizar()."))
    id
}

# Firma las escrituras del conector. Uso:
#   previo <- .como_conector("x"); on.exit(.restaurar_usuario(previo), add =
#   TRUE)
.como_conector <- function(nombre) {
    previo <- Sys.getenv("REALIDAD_USUARIO", NA)
    Sys.setenv(REALIDAD_USUARIO = paste0("conector:", nombre))
    previo
}

.restaurar_usuario <- function(previo) {
    if (is.na(previo)) Sys.unsetenv("REALIDAD_USUARIO") else
        Sys.setenv(REALIDAD_USUARIO = previo)
}

# --- Diputados ---------------------------------------------------------------

#' Cargar diputados en la base de datos
#'
#' Crea (si no existen) personas, formaciones electorales y grupos
#' parlamentarios, y los vínculos con fechas:
#'   - persona `diputado` Congreso (alta–baja; detalle: legislatura y
#'   circunscripción)
#'   - persona `miembro_grupo` grupo (alta–baja en el grupo)
#'   - persona `electo_por` formación (fecha de alta; detalle: circunscripción)
#'
#' @param descargas Salida de `congreso_descargar_diputados()`.
#' @return Invisible: registros por conjunto.
#' @export
congreso_cargar_diputados <- function(con, descargas) {
    previo <- .como_conector("congreso_opendata")
    on.exit(.restaurar_usuario(previo), add = TRUE)
    congreso <- .congreso_ente(con)

    resumen <- list()
    for (i in seq_len(nrow(descargas))) {
        d <- descargas[i, ]
        leg <- d$legislatura
        fuente <- .congreso_fuente(con, d,
            sprintf("Congreso, datos abiertos: %s (Leg. %s)", d$conjunto, leg))

        dip <- jsonlite::fromJSON(d$ruta, simplifyVector = TRUE)
        .transaccion(con, for (j in seq_len(nrow(dip))) {
            x <- as.list(dip[j, ])
            g <- function(campo) if (!is.null(x[[campo]]) &&
                !is.na(x[[campo]]) &&
                nzchar(x[[campo]])) x[[campo]] else NA_character_

            persona <- ente_por_identificador(con, "congreso_diputado",
                x$NOMBRE, "persona",
                .congreso_nombre_natural(x$NOMBRE))
            vincular(con, persona, congreso, "diputado",
                desde = .congreso_iso(g("FECHAALTA")),
                hasta = .congreso_iso(g("FECHABAJA")),
                detalle = sprintf("Leg. %s · %s", leg, x$CIRCUNSCRIPCION),
                fuente_id = fuente)

            if (!is.na(g("FORMACIONELECTORAL"))) {
                formacion <- ente_por_identificador(con, "congreso_formacion",
                    x$FORMACIONELECTORAL,
                    "partido", x$FORMACIONELECTORAL)
                vincular(con, persona, formacion, "electo_por",
                    desde = .congreso_iso(g("FECHAALTA")),
                    detalle = sprintf("Leg. %s · %s", leg, x$CIRCUNSCRIPCION),
                    fuente_id = fuente)
            }
            if (!is.na(g("GRUPOPARLAMENTARIO"))) {
                grupo <- ente_por_identificador(con, "congreso_grupo",
                    x$GRUPOPARLAMENTARIO,
                    "grupo_parlamentario", x$GRUPOPARLAMENTARIO)
                vincular(con, persona, grupo, "miembro_grupo",
                    desde = .congreso_iso(g("FECHAALTAENGRUPOPARLAMENTARIO")),
                    hasta = .congreso_iso(g("FECHABAJAENGRUPOPARLAMENTARIO")),
                    detalle = sprintf("Leg. %s", leg), fuente_id = fuente)
            }
        })
        resumen[[d$conjunto]] <- nrow(dip)
        message(d$conjunto, " (Leg. ", leg, "): ", nrow(dip), " registros")
    }
    invisible(resumen)
}

# --- Intervenciones ----------------------------------------------------------

#' Cargar el índice de intervenciones
#'
#' Cada Diario de Sesiones citado se registra como fuente (sin descargar
#' todavía el PDF). Los oradores se enlazan a su ente de diputado si existe;
#' si no (miembros del Gobierno que no son diputados, comparecientes…), se
#' crea una persona con identificador `congreso_orador`. Carga en bloque e
#' idempotente: solo inserta las intervenciones que no estaban.
#'
#' @param descarga Fila de `congreso_descargar_intervenciones()`.
#' @return Invisible: número de intervenciones nuevas.
#' @export
congreso_cargar_intervenciones <- function(con, descarga) {
    previo <- .como_conector("congreso_opendata")
    on.exit(.restaurar_usuario(previo), add = TRUE)
    fuente_indice <- .congreso_fuente(con, descarga,
        "Congreso, datos abiertos: intervenciones (Leg. XV)")

    x <- jsonlite::fromJSON(descarga$ruta, simplifyVector = TRUE)
    col <- function(n) if (n %in% names(x)) ifelse(is.na(x[[n]]) |
        !nzchar(x[[n]]), NA_character_, x[[n]]) else NA_character_

    pdf <- sub("#.*$", "", col("ENLACEPDF"))
    # Algunas filas traen el enlace truncado (".../public_oficiales/L15/"):
    # sin PDF no hay fuente primaria, así que se descartan y se avisa.
    pdf[!grepl("\\.pdf$", pdf, ignore.case = TRUE)] <- NA_character_
    pagina <- suppressWarnings(as.integer(sub(".*#page=", "",
        col("ENLACEPDF"))))
    orador <- .congreso_sin_grupo(col("ORADOR"))
    clave <- vapply(paste(col("ORADOR"), col("SESION"), col("ORGANO"),
        col("INICIOINTERVENCION"),
        col("FININTERVENCION"), col("ENLACEPDF"), col("ENLACEDIFERIDO"),
        sep = "|"),
    digest::digest, character(1), algo = "sha1", serialize = FALSE)

    existentes <- DBI::dbGetQuery(con,
        "SELECT clave_externa FROM intervencion")$clave_externa
    # Las votaciones vienen en el mismo índice pero sin orador: no son turnos
    # de palabra (tendrán su propio conector, opendata/votaciones).
    nuevas <- which(!clave %in% existentes & !is.na(pdf) & !is.na(orador) &
        nzchar(orador))
    sin_pdf <- sum(!clave %in% existentes & is.na(pdf) & !is.na(orador))
    if (sin_pdf)
        message(
            "Filas con orador pero sin enlace válido al Diario (descartadas): ",
            sin_pdf)
    if (!length(nuevas)) { message("Intervenciones: nada nuevo.")
        return(invisible(0L)) }

    # Fuentes: un Diario de Sesiones por PDF
    pdfs <- unique(pdf[nuevas])
    fuente_pdf <- .transaccion(con, setNames(vapply(pdfs, function(u) {
        f <- fuente_por_url(con, u)
        if (!is.na(f)) return(f)
        sesiones <- .congreso_iso(min(col("SESION")[pdf == u], na.rm = TRUE))
        alta_fuente(con, "documento_oficial", u,
            descubierto_via = paste0("indice:", fuente_indice),
            titulo = paste("Diario de Sesiones",
                sub("\\.PDF$", "", basename(u), ignore.case = TRUE)),
            fecha_publicacion = sesiones, origen_id = "congreso_opendata",
            descubierto_origen_id = "congreso_opendata",
            medio_id = .congreso_ente(con),
            licencia = "Diario de Sesiones del Congreso")
    }, character(1)), pdfs))

    # Oradores
    nombres <- unique(orador[nuevas])
    hablante <- .transaccion(con, setNames(vapply(nombres, function(n) {
        id <- DBI::dbGetQuery(con,
            paste0("SELECT ente_id FROM ente_identificador
                                    WHERE sistema IN ('congreso_diputado', ",
                "'congreso_orador') AND valor = ?"),
            params = list(n))$ente_id
        if (length(id)) return(id[1])
        ente_por_identificador(con, "congreso_orador", n, "persona",
            .congreso_nombre_natural(n))
    }, character(1)), nombres))

    # Una fila por turno de palabra (la primera de cada clave) …
    unicas <- nuevas[!duplicated(clave[nuevas])]
    ids <- setNames(vapply(unicas, function(i) nuevo_id("int"), character(1)),
        clave[unicas])
    plano <- function(v) gsub("\\s*\n\\s*", " ", v)
    filas <- data.frame(
        id = unname(ids), clave_externa = clave[unicas],
        fuente_id = unname(fuente_pdf[pdf[unicas]]),
        hablante_id = unname(hablante[orador[unicas]]),
        orador_literal = col("ORADOR")[unicas],
        cargo = plano(col("CARGOORADOR")[unicas]),
        organo = plano(col("ORGANO")[unicas]),
        sesion = vapply(col("SESION")[unicas], .congreso_iso, character(1)),
        hora_inicio = col("INICIOINTERVENCION")[unicas],
        hora_fin = col("FININTERVENCION")[unicas], pagina = pagina[unicas],
        tipo_intervencion = col("TIPOINTERVENCION")[unicas],
        url_video = col("ENLACEDESCARGADIRECTA")[unicas],
        url_diferido = col("ENLACEDIFERIDO")[unicas],
        url_texto = col("ENLACETEXTOINTEGRO")[unicas],
        creado_por = usuario_actual(), creado_en = .ahora(), row.names = NULL)

    # … y sus iniciativas (debates acumulados: varias por turno)
    inis <- data.frame(
        intervencion_id = unname(ids[clave[nuevas]]),
        num_expediente = ifelse(is.na(col("NUMEXPEDIENTE")[nuevas]),
            "sin_expediente", col("NUMEXPEDIENTE")[nuevas]),
        supertipo = plano(col("SUPERTIPOINICIATIVA")[nuevas]),
        tipo_iniciativa = col("TIPOINICIATIVA")[nuevas],
        objeto_iniciativa = plano(col("OBJETOINICIATIVA")[nuevas]),
        autor = plano(col("AUTOR")[nuevas]),
        fase = col("FASE")[nuevas], row.names = NULL)
    inis <- inis[!duplicated(inis[, c("intervencion_id", "num_expediente")]), ]

    .transaccion(con, {
        DBI::dbAppendTable(con, "intervencion", filas)
        DBI::dbAppendTable(con, "intervencion_iniciativa", inis)
        .historial(con, "intervencion", fuente_indice, "carga_masiva",
            list(nuevas = nrow(filas), iniciativas = nrow(inis),
                fuente_indice = fuente_indice))
    })
    message("Intervenciones nuevas: ", nrow(filas), " (", nrow(inis),
        " enlaces a iniciativas, ",
        length(pdfs), " diarios, ", length(nombres), " oradores)")
    invisible(nrow(filas))
}

# --- Texto de los Diarios de Sesiones ----------------------------------------

#' Extraer el texto de un Diario de Sesiones y asignarlo a sus intervenciones
#'
#' Descarga y archiva el PDF (sha256 en la fuente), lo convierte a texto con
#' `pdftotext`, lo parte en turnos de palabra por las cabeceras oficiales y
#' asigna cada turno a la intervención del índice correspondiente (mismo
#' orden, misma página o siguiente, mismos apellidos). Lo que no casa se
#' deja sin texto: nunca se inventa ni se completa.
#'
#' @param fuente_id Fuente del Diario (creada por
#'   `congreso_cargar_intervenciones()`).
#' @param dir Carpeta de archivo de PDFs.
#' @return Invisible: `c(intervenciones, con_texto, turnos)`.
#' @export
congreso_extraer_texto_diario <- function(con, fuente_id, dir) {
    previo <- .como_conector("congreso_opendata")
    on.exit(.restaurar_usuario(previo), add = TRUE)
    f <- DBI::dbGetQuery(con,
        "SELECT url_original, sha256 FROM fuente WHERE id = ?",
        params = list(fuente_id))
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    ruta <- file.path(dir, .nombre_archivo(f$url_original))
    if (!file.exists(ruta)) .congreso_get(f$url_original, ruta)

    sha <- digest::digest(file = ruta, algo = "sha256")
    if (is.na(f$sha256) || f$sha256 != sha) {
        DBI::dbExecute(con,
            paste0("UPDATE fuente SET sha256 = ?, ruta_archivo = ?, ",
                "fecha_captura = ? WHERE id = ?"),
            params = list(sha, ruta, .ahora(), fuente_id))
        .historial(con, "fuente", fuente_id, "captura",
            list(sha256 = sha, ruta_archivo = ruta))
    }

    turnos <- .diario_turnos(ruta)
    ints <- DBI::dbGetQuery(con,
        paste0("SELECT id, orador_literal, pagina, hora_inicio FROM intervencion
                                  WHERE fuente_id = ? ORDER BY pagina, ",
            "hora_inicio"), params = list(fuente_id))
    clave_int <- .clave_apellidos(sub(",.*$", "",
        .congreso_sin_grupo(ints$orador_literal)))

    asignado <- rep(NA_integer_, nrow(ints))
    puntero <- 1L
    for (i in seq_len(nrow(ints))) {
        # El índice puede saltarse tramos del Diario: se busca desde la página
        # que indica (o la anterior), nunca hacia atrás.
        desde <- max(puntero, which(turnos$pagina >= ints$pagina[i] - 1L)[1],
            na.rm = TRUE)
        if (is.na(desde) || desde > nrow(turnos)) next
        ventana <- desde:min(nrow(turnos), desde + 40L)
        ok <- ventana[turnos$clave[ventana] == clave_int[i] &
            turnos$pagina[ventana] >= (ints$pagina[i] - 1L)]
        if (length(ok)) { asignado[i] <- ok[1]
            puntero <- ok[1] + 1L }
    }

    con_texto <- which(!is.na(asignado))
    .transaccion(con, {
        for (i in con_texto)
            DBI::dbExecute(con,
                paste0("UPDATE intervencion SET texto = ?, texto_origen = ",
                    "'pdf_oficial',
                                 texto_extraido_en = ? WHERE id = ?"),
                params = list(turnos$texto[asignado[i]], .ahora(), ints$id[i]))
        .historial(con, "fuente", fuente_id, "extraccion_texto",
            list(intervenciones = nrow(ints), con_texto = length(con_texto),
                turnos = nrow(turnos)))
    })
    res <- c(intervenciones = nrow(ints), con_texto = length(con_texto),
        turnos = nrow(turnos))
    message(basename(ruta), ": ", res[["con_texto"]], "/",
        res[["intervenciones"]],
        " intervenciones con texto (", res[["turnos"]], " turnos en el PDF)")
    invisible(res)
}

# PDF → data.frame(pagina, cabecera, clave, texto), un turno de palabra por
# fila.
.diario_turnos <- function(pdf, antiguo = FALSE) {
    # -raw respeta el orden del documento; el modo por defecto recoloca bloques
    # al final de la página y atribuye texto al turno equivocado.
    lineas <- system2("pdftotext",
        c("-raw", "-enc", "UTF-8", shQuote(pdf), "-"), stdout = TRUE)
    pagina <- cumsum(grepl("\f", lineas, fixed = TRUE)) + 1L
    lineas <- gsub("\f", "", lineas, fixed = TRUE)

    # Cabecera y pie de página repetidos en cada página
    ruido <- grepl(
        paste0(
            "^DIARIO DE SESIONES DEL CONGRESO|^PLENO Y DIPUTACIÓN ",
            "PERMANENTE$|^COMISIONES$", "|^Núm\\. [0-9]+ .*Pág\\. ",
            "[0-9]+$|^cve:|^DSCD-[0-9]+-[A-Z]+-[0-9]+$"),
        trimws(lineas))
    if (antiguo) {
        # Diarios de la Leg. X: «Congreso 22 de mayo de 2012.—Núm. 33» y, en la
        # línea siguiente, el número de página (ver congreso_diarios_pdf.R)
        enc <- grepl(
            paste0("^Congreso [0-9]{1,2} de [a-z]+ de [0-9]{4}\\.—Núm\\. ",
                "[0-9]+( [0-9]+)?$"), trimws(lineas))
        ruido <- ruido | enc |
            (c(FALSE, enc[-length(enc)]) &
                grepl("^[0-9]{1,3}$", trimws(lineas)))
    }
    lineas <- lineas[!ruido]
    pagina <- pagina[!ruido]
    # Guion de fin de línea: «Constitu-\ncional» → «Constitucional» (solo
    # diarios antiguos)
    if (antiguo) {
        un <- grepl("[a-záéíóúñü]-$", lineas)
        ok <- un & c(grepl("^[a-záéíóúñü]", lineas[-1]), FALSE)
        for (i in rev(which(ok))) { lineas[i] <- paste0(sub("-$", "",
            lineas[i]), lineas[i + 1L])
        lineas[i + 1L] <- NA }
        pagina <- pagina[!is.na(lineas)]
        lineas <- lineas[!is.na(lineas)]
    }

    texto <- paste(lineas, collapse = "\n")
    inicio_linea <- c(1L, cumsum(nchar(lineas) + 1L)[-length(lineas)] + 1L)

    may <- "A-ZÁÉÍÓÚÑÜÇÀÈÒÏ"
    # Palabras en mayúsculas (cargo o apellidos; admite cifras: "AGENDA 2030"
    # y guiones Unicode: el Diario usa U+2011 en "RUIZ‑CLAVIJO"),
    # separadas por espacio, salto de línea o coma, y nombre opcional entre
    # paréntesis.
    patron <- sprintf(
        paste0("(?m)^(El señor|La señora) ([%1$s][%1$s0-9'’·.\\-‐‑‒–—]*(?:[ ",
            "\\n,]+[%1$s0-9][%1$s0-9'’·.\\-‐‑‒–—]*)*)(?:[ ",
            "\\n]*\\(([^)]+)\\))?:"),
        may)
    m <- gregexpr(patron, texto, perl = TRUE)[[1]]
    if (m[1] == -1) return(data.frame(pagina = integer(0),
        cabecera = character(0),
        clave = character(0), texto = character(0)))
    ini <- as.integer(m)
    fin <- ini + attr(m, "match.length")
    cap <- attr(m, "capture.start")
    capl <- attr(m, "capture.length")
    cargo <- substring(texto, cap[, 2], cap[, 2] + capl[, 2] - 1L)
    nombre <- ifelse(capl[, 3] > 0,
        substring(texto, cap[, 3], cap[, 3] + capl[, 3] - 1L), "")

    cuerpo <- substring(texto, fin, c(ini[-1] - 1L, nchar(texto)))
    cuerpo <- trimws(gsub("\\s*\n\\s*", " ", cuerpo))
    data.frame(
        pagina   = pagina[findInterval(ini, inicio_linea)],
        cabecera = gsub("\\s*\n\\s*", " ", substring(texto, ini, fin - 2L)),
        clave    = .clave_apellidos(ifelse(nzchar(nombre), nombre, cargo)),
        texto    = cuerpo)
}

# Apellidos normalizados para comparar: mayúsculas, sin tildes, sin
# partículas ("DE OLANO VELA" = "Olano Vela, … de") y sin espacios
# ni guiones ("RUIZ- CLAVIJO" partido en dos líneas = "Ruiz-Clavijo").
.clave_apellidos <- function(x) {
    x <- toupper(gsub("\\s+", " ", trimws(x)))
    x <- chartr("ÁÉÍÓÚÜÑÇÀÈÒÏ", "AEIOUUNCAEOI", x)
    x <- trimws(gsub("[^A-Z ]", " ", x))
    # Partículas en cualquier posición: "MICÓ I MICÓ" (catalán) = "Micó Micó"
    x <- gsub("\\b(DE|DEL|LA|LAS|LOS|I|Y)\\b", " ", gsub("\\s+", " ", x),
        perl = TRUE)
    gsub(" ", "", x)
}

# --- Utilidades --------------------------------------------------------------

# Quita el sufijo de grupo del orador, con paréntesis anidados incluidos:
# "Esteban Bravo, Aitor (GV (EAJ-PNV))" → "Esteban Bravo, Aitor"
.congreso_sin_grupo <- function(x) {
    trimws(sub("\\s*\\((?:[^()]|\\([^()]*\\))*\\)\\s*$", "", x, perl = TRUE))
}

# "Abascal Conde, Santiago" → "Santiago Abascal Conde"
.congreso_nombre_natural <- function(x) {
    p <- trimws(strsplit(x, ",", fixed = TRUE)[[1]])
    if (length(p) == 2) paste(p[2], p[1]) else x
}

# "17/08/2023" → "2023-08-17"; NA o vacío → NA
.congreso_iso <- function(x) {
    if (is.na(x) || !nzchar(x)) return(NA_character_)
    format(as.Date(x, "%d/%m/%Y"))
}

# Fecha de generación en el nombre del fichero (…__20261028050009.json)
.congreso_fecha_fichero <- function(url) {
    m <- regmatches(url, regexpr("[0-9]{14}", url))
    if (!length(m)) return(NA_character_)
    format(as.Date(substr(m, 1, 8), "%Y%m%d"))
}


# Ficha pública de una iniciativa en congreso.es (2026-12-21): es el enlace
# de prueba para el lector; el JSON de datos abiertos archivado (con sha256)
# sigue en iniciativa_legislativa.fuente_url. Misma URL que web/hacen.qmd.
# `legislatura` como en la base («Leg.15»), en romanos («XV») o número.
congreso_iniciativa_url <- function(expediente, legislatura) {
    n <- suppressWarnings(as.integer(sub("^\\D*", "", legislatura)))
    leg <- ifelse(is.na(n), legislatura, as.character(utils::as.roman(n)))
    ifelse(is.na(expediente) | is.na(leg), NA_character_, paste0(
        "https://www.congreso.es/es/busqueda-de-iniciativas?p_p_id=",
        "iniciativas&p_p_lifecycle=0&p_p_state=normal&p_p_mode=view&",
        "_iniciativas_mode=mostrarDetalle&_iniciativas_legislatura=", leg,
        "&_iniciativas_id=", gsub("/", "%2F", expediente, fixed = TRUE)))
}
