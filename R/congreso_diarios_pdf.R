# =============================================================================
# congreso_diarios_pdf.R — Diarios de Sesiones SIN índice oficial (Leg. X-XIV…)
#
# El índice de intervenciones de datos abiertos solo cubre la legislatura en
# curso (XV). Para las anteriores solo está el PDF del Diario de Pleno, así
# que aquí cada turno de palabra se saca directamente del PDF (mismas
# cabeceras que `.diario_turnos()`), con estas reglas fijas:
#
# regla:congreso_cabecera-v1
#   - Cabecera «El señor|La señora CARGO (Apellidos):» o «… APELLIDOS:». El
#     apellido sale del paréntesis si existe (ministros: «MINISTRA DE IGUALDAD
#     (Montero Gil)», «… EN FUNCIONES (apellido)») y si no, de la propia
#     cabecera.
#   - Se enlaza con la persona por la clave de apellidos (`.clave_apellidos`):
#     1.º diputado de esa legislatura; 2.º, solo si la cabecera es de Gobierno,
#     un único orador no diputado conocido. Ambiguo o sin candidato: sin enlace
#     (queda el literal de cabecera; nunca se adivina).
#   - Se descartan los turnos de la Presidencia de la Cámara sin nombre
#     («La señora PRESIDENTA:»): no aportan declaraciones.
#   - Fecha: la de la cabecera de página del Diario (los plenos de varios días
#     la cambian). Hora: no consta (NA). Órgano: Pleno.
#   Firma: `regla:congreso_cabecera-v1` (creado_por).
#
# API: congreso_cargar_diario_pdf(con, ruta, tabla_oradores)
#      congreso_oradores_tabla(con)
# =============================================================================

.REGLA_CABECERA <- "regla:congreso_cabecera-v1"

# Órgano del Diario: PL = Pleno; CO / CI = nombre de la comisión, que el PDF
# trae en la portada entre «COMISIONES[ DE INVESTIGACIÓN]» y «PRESIDENCIA…».
.diario_organo <- function(ruta) {
    tipo <- strsplit(basename(ruta), "-")[[1]][3]
    if (tipo == "PL") return("Pleno")
    if (!tipo %in% c("CO", "CI")) return(tipo)
    l <- trimws(system2("pdftotext",
        c("-f", "1", "-l", "1", "-raw", "-enc", "UTF-8", shQuote(ruta), "-"),
        stdout = TRUE))
    i <- grep("^COMISIONES", l)[1]
    j <- grep("^PRESIDENCIA|^Sesión núm|^celebrada", l)[1]
    nom <- if (!is.na(i) && !is.na(j) && j > i + 1)
        paste(l[(i + 1):(j - 1)][!grepl("^Año |^Núm", l[(i + 1):(j - 1)])],
            collapse = " ") else ""
    nom <- trimws(gsub("\\s+", " ", nom))
    paste0(if (tipo == "CI") "Comisión de investigación: " else "Comisión: ",
        if (nzchar(nom)) nom else "sin nombre")
}

.MESES_ES <- c(enero = 1, febrero = 2, marzo = 3, abril = 4, mayo = 5,
    junio = 6, julio = 7,
    agosto = 8, septiembre = 9, setiembre = 9, octubre = 10, noviembre = 11,
    diciembre = 12)

# URL oficial a partir del nombre de fichero DSCD-<leg>-<PL|CO|..>-<n>.PDF
.diario_url_oficial <- function(ruta) {
    p <- strsplit(sub("\\.pdf$", "", basename(ruta), ignore.case = TRUE),
        "-")[[1]]
    sprintf("https://www.congreso.es/public_oficiales/L%s/CONG/DS/%s/%s", p[2],
        p[3], basename(ruta))
}

# Fecha ISO de cada página del PDF ("Núm. 10 19 de febrero de 2020 Pág. 2")
.diario_fechas_pagina <- function(pdf) {
    lin <- system2("pdftotext", c("-raw", "-enc", "UTF-8", shQuote(pdf), "-"),
        stdout = TRUE)
    pag <- cumsum(grepl("\f", lin, fixed = TRUE)) + 1L
    m <- regmatches(lin,
        regexec(paste0("Núm\\. [0-9]+ ([0-9]{1,2}) de ([a-z]+) de ([0-9]{4}) ",
            "Pág\\. [0-9]+"), lin))
    # Leg. X: «Congreso 22 de mayo de 2012.—Núm. 33»
    m2 <- regmatches(lin,
        regexec(paste0("^\f?Congreso ([0-9]{1,2}) de ([a-z]+) de ",
            "([0-9]{4})\\.—Núm\\. [0-9]+"), lin))
    m[lengths(m2) == 4] <- m2[lengths(m2) == 4]
    ok <- lengths(m) == 4
    f <- rep(NA_character_, max(pag))
    for (i in which(ok)) {
        mes <- .MESES_ES[[m[[i]][3]]]
        if (!is.null(mes))
            f[pag[i]] <- sprintf("%s-%02d-%02d", m[[i]][4], mes,
                as.integer(m[[i]][2]))
    }
    # relleno: la portada hereda la fecha de la página siguiente
    for (i in rev(seq_along(f))[-1]) if (is.na(f[i])) f[i] <- f[i + 1L]
    for (i in seq_along(f)[-1]) if (is.na(f[i])) f[i] <- f[i - 1L]
    f
}

#' Tabla de oradores conocidos para enlazar cabeceras
#'
#' Una fila por (clave de apellidos, ente, legislatura en que fue diputado).
#' @export
congreso_oradores_tabla <- function(con) {
    d <- DBI::dbGetQuery(con, "
        SELECT i.ente_id, i.sistema, i.valor, v.detalle
        FROM ente_identificador i
        LEFT JOIN ente_vinculo v ON v.ente_a = i.ente_id AND v.tipo = 'diputado'
        WHERE i.sistema IN ('congreso_diputado', 'congreso_orador')")
    d$clave <- .clave_apellidos(sub(",.*$", "", d$valor))
    d$leg <- ifelse(is.na(d$detalle), NA_character_,
        sub("^Leg\\. ([A-Za-z]+) .*$", "\\1", d$detalle))
    d
}

# Cabecera → c(cargo, nombre entre paréntesis | apellidos)
.cabecera_partes <- function(cab) {
    x <- sub("^(El señor|La señora) ", "", cab)
    nom <- ifelse(grepl("\\(.*\\)$", x), sub("^.*\\((.*)\\)$", "\\1", x),
        NA_character_)
    cargo <- trimws(sub("\\s*\\(.*\\)$", "", x))
    data.frame(cargo = cargo, nombre = nom, stringsAsFactors = FALSE)
}

# Enlace de una cabecera con un ente (NA si no hay candidato único)
.cabecera_enlazar <- function(cargo, nombre, leg, tabla) {
    # El paréntesis a veces es un rol («RAJOY BREY (Candidato a la Presidencia
    # del Gobierno)»): si no da candidato, se prueba con el texto del cargo.
    if (!is.na(nombre)) {
        r <- .cabecera_enlazar1(cargo, nombre, leg, tabla)
        if (!is.na(r[1])) return(r)
    }
    .cabecera_enlazar1(cargo, NA_character_, leg, tabla)
}

.cabecera_enlazar1 <- function(cargo, nombre, leg, tabla) {
    k <- .clave_apellidos(if (!is.na(nombre)) nombre else cargo)
    if (!nzchar(k)) return(c(NA_character_, NA_character_))
    t <- tabla[tabla$clave == k, , drop = FALSE]
    if (!nrow(t)) return(c(NA_character_, NA_character_))
    dl <- unique(t[!is.na(t$leg) & t$leg == leg, c("ente_id", "valor")])
    if (nrow(dl) == 1) return(c(dl$ente_id, dl$valor))
    if (nrow(dl) > 1) {
        # Entes duplicados de la misma persona (grafía distinta de un apellido):
        # mismo nombre de pila = misma persona; si no, ambiguo.
        pila <- .clave_apellidos(sub("^[^,]*,", "", dl$valor))
        if (length(unique(pila)) == 1) return(c(dl$ente_id[1], dl$valor[1]))
        return(c(NA_character_, NA_character_))
    }
    gob <- grepl("MINISTR|GOBIERNO|VICEPRESIDENT", cargo)
    ot <- unique(t[t$sistema == "congreso_orador", c("ente_id", "valor")])
    if (gob && nrow(ot) == 1) return(c(ot$ente_id, ot$valor))
    c(NA_character_, NA_character_)
}

#' Cargar un Diario de Sesiones (PDF local) sin índice oficial
#'
#' Idempotente: si la fuente ya tiene intervenciones, no hace nada. Una
#' transacción corta por PDF.
#' @param ruta PDF local `DSCD-<leg>-PL-<n>.PDF`.
#' @param tabla_oradores Salida de `congreso_oradores_tabla()`.
#' @return Invisible: `c(turnos, enlazados)` (NULL si ya estaba cargado).
#' @export
congreso_cargar_diario_pdf <- function(con, ruta, tabla_oradores) {
    previo <- Sys.getenv("REALIDAD_USUARIO", NA)
    Sys.setenv(REALIDAD_USUARIO = .REGLA_CABECERA)
    on.exit(.restaurar_usuario(previo), add = TRUE)
    url <- .diario_url_oficial(ruta)
    leg <- as.character(utils::as.roman(as.integer(strsplit(basename(ruta),
        "-")[[1]][2])))
    f <- fuente_por_url(con, url)
    if (!is.na(f) &&
            DBI::dbGetQuery(con,
                "SELECT COUNT(*) n FROM intervencion WHERE fuente_id = ?",
                params = list(f))$n > 0) return(invisible(NULL))

    organo <- .diario_organo(ruta)
    turnos <- .diario_turnos(ruta, antiguo = grepl("^DSCD-10-", basename(ruta)))
    fechas <- .diario_fechas_pagina(ruta)
    sha <- digest::digest(file = ruta, algo = "sha256")
    if (!nrow(turnos)) { message(basename(ruta), ": sin turnos")
        return(invisible(c(turnos = 0, enlazados = 0))) }

    p <- .cabecera_partes(turnos$cabecera)
    sin_nombre_pres <- is.na(p$nombre) & grepl("^PRESIDENT[EA]$", p$cargo)
    turnos <- turnos[!sin_nombre_pres, , drop = FALSE]
    p <- p[!sin_nombre_pres, , drop = FALSE]
    if (!nrow(turnos)) return(invisible(c(turnos = 0, enlazados = 0)))
    enl <- t(vapply(seq_len(nrow(p)), function(i)
        .cabecera_enlazar(p$cargo[i], p$nombre[i], leg, tabla_oradores),
        character(2)))
    sesion <- fechas[pmin(turnos$pagina, length(fechas))]

    .transaccion(con, {
        if (is.na(f))
            f <- alta_fuente(con, "documento_oficial", url,
                descubierto_via = paste0("regla:",
                    sub("^regla:", "", .REGLA_CABECERA)),
                titulo = paste("Diario de Sesiones",
                    sub("\\.PDF$", "", basename(ruta), ignore.case = TRUE)),
                fecha_publicacion = min(sesion, na.rm = TRUE),
                fecha_captura = format(file.mtime(ruta),
                    "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                sha256 = sha, ruta_archivo = ruta,
                origen_id = "congreso_opendata",
                descubierto_origen_id = "congreso_opendata",
                medio_id = .congreso_ente(con),
                licencia = "Diario de Sesiones del Congreso")
        clave <- vapply(paste("diariopdf", url, seq_len(nrow(turnos)),
            turnos$cabecera, substr(turnos$texto, 1, 60), sep = "|"),
            digest::digest, character(1), algo = "sha1", serialize = FALSE)
        filas <- data.frame(
            id = vapply(seq_len(nrow(turnos)), function(i) nuevo_id("int"),
                character(1)),
            clave_externa = unname(clave), fuente_id = f,
            hablante_id = enl[, 1],
            orador_literal = ifelse(is.na(enl[, 2]),
                sub("^(El señor|La señora) ", "", turnos$cabecera), enl[, 2]),
            cargo = p$cargo, organo = organo, sesion = sesion,
            hora_inicio = NA_character_, hora_fin = NA_character_,
            pagina = turnos$pagina, tipo_intervencion = NA_character_,
            url_video = NA_character_,
            url_diferido = NA_character_, url_texto = NA_character_,
            texto = turnos$texto,
            texto_origen = "pdf_oficial", texto_extraido_en = .ahora(),
            creado_por = usuario_actual(), creado_en = .ahora(),
            row.names = NULL)
        DBI::dbAppendTable(con, "intervencion", filas)
        .historial(con, "fuente", f, "carga_diario_pdf",
            list(regla = .REGLA_CABECERA, turnos = nrow(filas),
                enlazados = sum(!is.na(enl[, 1]))))
    })
    invisible(c(turnos = nrow(turnos), enlazados = sum(!is.na(enl[, 1]))))
}

#' Reaplicar regla:congreso_cabecera-v1 a los turnos sin enlace
#'
#' Tras ampliar `congreso_oradores_tabla()` o la regla: relee la cabecera
#' guardada en `orador_literal` y enlaza lo que ahora tenga candidato único.
#' @return Invisible: número de turnos enlazados.
#' @export
congreso_cabecera_reenlazar <- function(con) {
    tb <- congreso_oradores_tabla(con)
    x <- DBI::dbGetQuery(con, "SELECT x.id, x.cargo, x.orador_literal,
            f.url_original
        FROM intervencion x
        JOIN fuente f ON f.id = x.fuente_id
        WHERE x.creado_por = ? AND x.hablante_id IS NULL",
        params = list(.REGLA_CABECERA))
    n <- 0L
    for (i in seq_len(nrow(x))) {
        p <- .cabecera_partes(x$orador_literal[i])
        leg <- as.character(utils::as.roman(as.integer(sub("^.*/L([0-9]+)/.*$",
            "\\1", x$url_original[i]))))
        e <- .cabecera_enlazar(p$cargo, p$nombre, leg, tb)
        if (!is.na(e[1])) {
            .transaccion(con,
                DBI::dbExecute(con,
                    paste0("UPDATE intervencion SET hablante_id = ?, ",
                        "orador_literal = ? WHERE id = ?"),
                    params = list(e[1], e[2], x$id[i])))
            n <- n + 1L
        }
    }
    message(n, " turnos enlazados de ", nrow(x))
    invisible(n)
}
