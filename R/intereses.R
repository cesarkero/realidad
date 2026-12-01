# =============================================================================
# intereses.R  —  Actividades de los cinco años anteriores al mandato
#
# Fuente: la «Declaración de Intereses Económicos» de cada diputado (Código
# de Conducta de las Cortes Generales, art. 4), enlazada en su ficha de
# congreso.es desde la XIV Legislatura. Son formularios escaneados: el
# apartado I (período, empleador, sector, breve descripción) se lee por OCR
# (intereses_ocr() en R/intereses_ocr.R, tesseract en castellano, celda a
# celda)
# y cada fila se publica marcada «leída por OCR» con enlace al PDF oficial.
# Antes de la XIV el Congreso no publicaba esta declaración.
#
# API pública:
#   intereses_descargar()  →  interes_declaracion (PDF archivados)
#   intereses_cargar()     →  interes_actividad (filas del OCR)
# =============================================================================

.VERSION_INTERESES <- "intereses-ocr-v1"

#' Descargar las Declaraciones de Intereses Económicos (XIV y XV)
#'
#' Lee los enlaces `/docacteco/` de las fichas archivadas del Congreso y
#' descarga cada PDF una vez, con pausa, como fuente con su sha256.
#' @export
intereses_descargar <- function(
  con, fichas = "fuentes/CONGRESO/fichas/fichas",
  dir = "fuentes/CONGRESO/intereses", pausa = 1.5
) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    f <- DBI::dbGetQuery(con, "SELECT legislatura, cod_parlamentario, ente_id
        FROM congreso_ficha
        WHERE legislatura IN ('XIV', 'XV') AND ente_id IS NOT NULL")
    n_leg <- c(XIV = 14, XV = 15)
    ya <- DBI::dbGetQuery(con, "SELECT url FROM interes_declaracion")$url
    medio <- DBI::dbGetQuery(
        con, "SELECT ente_id FROM origen WHERE id = 'congreso_opendata'"
    )$ente_id
    n <- 0L
    for (i in seq_len(nrow(f))) {
        ruta_f <- file.path(
            fichas,
            sprintf(
                "L%02d_%s.html.gz", n_leg[[f$legislatura[i]]],
                f$cod_parlamentario[i]
            )
        )
        if (!file.exists(ruta_f)) next
        h <- paste(
            readLines(gzfile(ruta_f), warn = FALSE, encoding = "UTF-8"),
            collapse = " "
        )
        m <- regmatches(h, gregexpr('/docacteco/[^"]+\\.pdf', h))[[1]]
        for (u in unique(paste0("https://www.congreso.es", m))) {
            if (u %in% ya) next
            ruta <- file.path(dir, basename(u))
            if (!file.exists(ruta)) {
                r <- tryCatch(
                    httr2::request(u) |>
                        httr2::req_user_agent(.UA_PROYECTO) |>
                        httr2::req_retry(max_tries = 3) |>
                        httr2::req_timeout(60) |> httr2::req_perform(),
                    error = function(e) NULL
                )
                if (is.null(r)) {
                    message("No se pudo descargar: ", u)
                    next
                }
                writeBin(httr2::resp_body_raw(r), ruta)
                Sys.sleep(pausa)
            }
            sha <- digest::digest(file = ruta, algo = "sha256")
            fecha <- sub("^.*_([0-9]{8})\\.pdf$", "\\1", u)
            fecha <- if (grepl("^[0-9]{8}$", fecha))
                format(as.Date(fecha, "%Y%m%d")) else NA_character_
            .transaccion(con, {
                fu <- fuente_por_url(con, u)
                if (is.na(fu)) fu <- alta_fuente(con, "documento_oficial", u,
                    descubierto_via = "conector:congreso_intereses",
                    titulo = sprintf(
                        paste0(
                            "Congreso, Declaración de Intereses Económicos ",
                            "(Leg. %s)"
                        ),
                        f$legislatura[i]
                    ),
                    medio_id = medio, fecha_publicacion = fecha,
                    fecha_captura = .ahora(), sha256 = sha,
                    ruta_archivo = normalizePath(ruta),
                    licencia = "Datos públicos del Congreso"
                )
                DBI::dbExecute(con, "INSERT INTO interes_declaracion (id,
                        ente_id, legislatura, url, fecha, fuente_id, sha256,
                        ruta, creado_en)
                    VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)",
                    params = list(
                        nuevo_id("dei"), f$ente_id[i], f$legislatura[i], u,
                        fecha, fu, sha, normalizePath(ruta), .ahora()
                    )
                )
            })
            ya <- c(ya, u)
            n <- n + 1L
        }
    }
    message("INTERESES: ", n, " declaraciones nuevas archivadas")
    invisible(n)
}

# Una fila leída es fiable si tesseract la lee con confianza y casi todo
# son palabras (en las declaraciones manuscritas sale ruido: «AYIIJVFANPNITO»)
.int_fiable <- function(f, conf_min = 70) {
    txt <- paste(f$empleador, f$sector, f$descripcion)
    w <- strsplit(trimws(txt), "\\s+")[[1]]
    raras <- mean(
        grepl(
            "[^\\p{L}0-9.,;:()/%&'’ºª-]|\\p{L}{3,}[0-9]|^[A-ZÑ]{9,}$",
            w, perl = TRUE
        )
    )
    !is.null(f$confianza) && !is.na(f$confianza) && f$confianza >= conf_min &&
        nchar(gsub("\\s", "", txt)) >= 4 && raras < 0.25
}

#' Leer por OCR y cargar las actividades previas al mandato
#'
#' Pasa por `intereses_ocr()` las declaraciones aún no leídas (en paralelo)
#' y guarda en interes_actividad solo las filas fiables. Cada declaración
#' queda «leida» (con filas o no), «sin_tabla» o «error».
#' @param con Conexión a la base.
#' @param dir_ocr Carpeta de los JSON del OCR.
#' @param procesos Procesos en paralelo para el OCR.
#' @export
intereses_cargar <- function(
    con,
    dir_ocr = "fuentes/CONGRESO/intereses/ocr",
    procesos = max(1, parallel::detectCores() - 2)
) {
    d <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT id, ente_id, ruta FROM interes_declaracion WHERE ocr_en ",
            "IS NULL AND ruta IS NOT NULL"
        )
    )
    if (nrow(d)) intereses_ocr(d$ruta, dir_ocr, procesos)
    n <- 0L
    for (i in seq_len(nrow(d))) {
        j <- file.path(dir_ocr, paste0(basename(d$ruta[i]), ".json"))
        if (!file.exists(j)) next
        r <- jsonlite::fromJSON(j, simplifyVector = FALSE)
        ok <- Filter(.int_fiable, r$filas)
        .transaccion(con, {
            DBI::dbExecute(
                con, "DELETE FROM interes_actividad WHERE declaracion_id = ?",
                params = list(d$id[i])
            )
            if (length(ok))
                DBI::dbAppendTable(
                    con, "interes_actividad",
                    do.call(rbind, lapply(seq_along(ok), function(k) data.frame(
                        id = nuevo_id("iac"), declaracion_id = d$id[i],
                        ente_id = d$ente_id[i], fila = k,
                        periodo = ok[[k]]$periodo %||%
                            NA_character_, empleador = ok[[k]]$empleador %||%
                            NA_character_,
                        sector = ok[[k]]$sector %||%
                            NA_character_,
                        descripcion = ok[[k]]$descripcion %||%
                            NA_character_,
                        confianza = ok[[k]]$confianza,
                        version_reglas = .VERSION_INTERESES,
                        creado_en = .ahora()
                    )))
                )
            DBI::dbExecute(
                con,
                paste0(
                    "UPDATE interes_declaracion SET ocr_en = ?, ocr_estado = ",
                    "? WHERE id = ?"
                ),
                params = list(.ahora(), r$estado, d$id[i])
            )
        })
        n <- n + length(ok)
    }
    res <- DBI::dbGetQuery(con, "SELECT COUNT(*) declaraciones, COUNT(DISTINCT
            ente_id) personas, SUM(EXISTS (SELECT 1 FROM interes_actividad a
            WHERE a.declaracion_id = d.id)) con_filas
        FROM interes_declaracion d")
    message(sprintf(
        paste0(
            "INTERESES: %d filas fiables nuevas · %d declaraciones de %d ",
            "personas, %d con filas legibles"
        ),
        n, res$declaraciones, res$personas, res$con_filas
    ))
    invisible(res)
}
