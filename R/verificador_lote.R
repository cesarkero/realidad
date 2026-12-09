# =============================================================================
# verificador_lote.R  —  Pasa frases de la base por el verificador local
# (127.0.0.1:VERIFICADOR_PUERTO, de procesos/local.env.sh)
#                        y registra las ya consultadas
#
# Selección y registro en R:
#   * data/verificador/consultadas.tsv (afirmacion_id, version, resultado,
#     fecha): una línea por consulta hecha (también las «sin_nada»);
#   * solo se envían las frases sin propuesta y sin consulta con la versión
#     actual del servicio (/salud -> version). Si el servicio sube de versión,
#     se vuelve a consultar todo.
# Qué escribe (regla:verificador-lote-v1):
#   * Solo «coincide» de una regla fija (capa 1, autor regla:*) con documento
#     archivado -> UPDATE de afirmacion (estado, nota, documento,
#     contrastado_por), solo sobre filas pendiente o no_comprobable sin
#     verificado_por. El estado anterior queda en
#     data/verificador/lote_cambios.jsonl.
#   * Todo lo demás con veredicto o evidencia ->
#     data/verificador/propuestas.jsonl (una línea por afirmación; gana la
#     última). R/hechos.R la muestra como «propuesta, sin verificar».
# Nunca llama a la API de Anthropic.
#
# La ventana de `horas` filtra por la fecha de captura de la transcripción y
# no por pieza.publicado_en (en los directos de YouTube es la fecha de
# programación y dejaba fuera los debates).
# =============================================================================

#' Pasar por el verificador local las frases aún no consultadas
#'
#' @param horas ventana de captura: la transcripción (`transcripcion.creado_en`)
#'   se hizo dentro de las últimas `horas`. No usa `pieza.publicado_en`: en los
#'   directos de YouTube es la fecha de programación, no la de emisión
#' @param max_seg tope de tiempo de la pasada
#' @param modelo_si_gpu pedir también el juicio del modelo local si la GPU 1
#'   tiene memoria libre
#' @param piezas ids de pieza (en vez de la ventana de `horas`, para rehacer a
#'   mano)
#' @param rehacer volver a consultar también lo que ya tiene propuesta o
#'   consulta
#' @param seco consultar sin escribir nada
#' @return data.frame de las consultas hechas en esta pasada (invisible)
#' @export
verificador_lote <-
    function(con,
             horas = 72, max_seg = 600, modelo_si_gpu = TRUE,
             url = paste0("http://127.0.0.1:", .local_env(
                 "VERIFICADOR_PUERTO", "8006", raiz = .raiz())),
             piezas = NULL, rehacer = FALSE, seco = FALSE) {
        dir <- file.path(.raiz(), "data", "verificador")
        dir.create(dir, showWarnings = FALSE)
        reg <- file.path(dir, "consultadas.tsv")
        prop <- file.path(dir, "propuestas.jsonl")
        salud <- tryCatch(
            jsonlite::fromJSON(
                rawToChar(curl::curl_fetch_memory(paste0(url, "/salud"),
                    handle = curl::new_handle(timeout = 4)
                )$content)
            ),
            error = function(e) NULL
        )
        if (!isTRUE(salud$ok)) {
            message("Verificador: el servicio no responde (", url,
                    "); nada que hacer")
            return(invisible(NULL))
        }
        version <- salud$version
        # datos pendientes o «sin indicador», lo más reciente primero
        sel <- "SELECT a.id AS aid, a.literal AS lit, a.estado AS est,
                a.contrastado_por AS por, a.nota_contraste AS nota, pi.id AS
                pid, substr(pi.publicado_en, 1, 10) AS fecha
            FROM afirmacion a
            JOIN transcripcion t ON a.origen_id >= t.id || '#' AND a.origen_id
                < t.id || '$'
            JOIN pieza pi ON pi.fuente_id = t.fuente_id
            WHERE a.origen_tipo = 'transcripcion' AND a.tipo = 'dato' AND
                a.estado IN ('pendiente', 'no_comprobable') AND
                a.verificado_por IS NULL"
        f <- if (length(piezas)) DBI::dbGetQuery(
            con,
            paste(
                sel, "AND pi.id IN (",
                paste(rep("?", length(piezas)), collapse = ","), ")"
            ),
            params = as.list(piezas)
        )
        else DBI::dbGetQuery(con, paste(sel, "AND t.creado_en >= ? AND
                (a.estado = 'pendiente' OR a.nota_contraste LIKE
                '%No casa con ningún indicador%')
            ORDER BY t.creado_en DESC"), params = list(
            format(Sys.time() - horas * 3600, "%Y-%m-%dT%H:%M:%SZ",
                   tz = "UTC")
        ))
        f <- f[!duplicated(f$aid), ]
        # ya hechas: con propuesta (cualquier versión) o consultadas con la
        # versión actual
        ya_prop <- if (file.exists(prop)) unique(
            sub(
                '.*"afirmacion_id": *"([^"]+)".*', "\\1",
                readLines(prop, warn = FALSE, encoding = "UTF-8")
            )
        ) else character()
        cons <- if (file.exists(reg)) utils::read.delim(
            reg, colClasses = "character", quote = ""
        ) else data.frame(afirmacion_id = character(), version = character())
        ya_cons <- cons$afirmacion_id[cons$version == version]
        nuevas <- if (rehacer) f else f[!(f$aid %in% c(ya_prop, ya_cons)), ]
        message(sprintf(
            paste0(
                "Verificador: %d frases · %d con propuesta · %d ya ",
                "consultadas con %s · %d por consultar"
            ),
            nrow(f), sum(f$aid %in% ya_prop),
            sum(f$aid %in% ya_cons & !(f$aid %in% ya_prop)), version,
            nrow(nuevas)
        ))
        hechas <- data.frame(
            afirmacion_id = character(), version = character(),
            resultado = character(), fecha = character()
        )
        if (!nrow(nuevas)) return(invisible(hechas))
        modelo <- isTRUE(modelo_si_gpu) && .vf_gpu1_libre()
        ahora <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%S")
        linea <- function(x, ruta) if (!seco) cat(
            jsonlite::toJSON(
                x, auto_unbox = TRUE, null = "null", na = "null", digits = NA
            ),
            "\n", file = ruta, append = TRUE, sep = ""
        )
        t0 <- Sys.time()
        for (i in seq_len(nrow(nuevas))) {
            if (difftime(Sys.time(), t0, units = "secs") > max_seg) {
                message("Verificador: tope de tiempo")
                break
            }
            r <- lapply(nuevas[i, ], function(v) if (is.na(v)) NULL else v)
            o <- tryCatch(
                .vf_consulta(url, r$lit, r$fecha, modelo),
                error = function(e) {
                    message(
                        "Verificador: error ", r$aid, " ", conditionMessage(e)
                    )
                    NULL
                }
            )
            if (is.null(o)) next
            v <- o$veredicto
            autor <- o$autor
            capa <- o$capa
            ev <- o$evidencia
            res <- if (!is.null(v) && v == "coincide" && isTRUE(capa == 1) &&
                startsWith(autor %||% "", "regla:") && !seco) {
                sha <- if (length(ev)) ev[[1]]$sha256
                doc <- if (length(sha)) DBI::dbGetQuery(
                    con,
                    paste0(
                        "SELECT d.id FROM acervo_documento d JOIN fuente ",
                        "f ON f.id = d.fuente_id WHERE f.sha256 = ?"
                    ),
                    params = list(sha)
                )$id[1] else NA
                if (!is.na(doc %||% NA)) {
                    linea(list(
                        afirmacion_id = r$aid,
                        antes = list(
                            estado = r$est, contrastado_por = r$por,
                            nota_contraste = r$nota
                        ),
                        ts = ahora(), por = "regla:verificador-lote-v1"
                    ), file.path(dir, "lote_cambios.jsonl"))
                    DBI::dbExecute(
                        con, "UPDATE afirmacion
                            SET estado = 'coincide', documento_id = ?,
                                nota_contraste = ?, contrastado_por = ?
                            WHERE id = ? AND verificado_por IS NULL AND estado
                                IN ('pendiente', 'no_comprobable')",
                        params = list(doc, o$nota %||% NA, autor, r$aid)
                    )
                    "coincide_regla"
                }
            }
            if (is.null(res) &&
                (
                    !(
                        v %||% "None") %in% c(
                        "pendiente", "no_comprobable"
                    ) || length(ev))) {
                linea(.vf_guarda_modelo(list(
                    afirmacion_id = r$aid, pieza = r$pid, literal = r$lit,
                    veredicto = v, autor = autor %||% "regla:verificador-v1",
                    confianza = o$confianza, capa = capa, metodo = o$metodo,
                    nota = o$nota, evidencia = ev, indicador = o$indicador,
                    fuentes_sugeridas = o$fuentes_sugeridas,
                    estado_verificacion = "sin verificar",
                    verificado_por = NULL, version = o$version,
                    generado = o$generado, lote = "regla:verificador-lote-v1"
                )), prop)
                res <- paste0("propuesta:", v %||% "None")
            }
            h <- data.frame(
                afirmacion_id = r$aid, version = o$version %||% "",
                resultado = res %||% "sin_nada", fecha = ahora()
            )
            if (!seco) utils::write.table(h, reg,
                append = file.exists(reg), col.names = !file.exists(reg),
                sep = "\t", quote = FALSE,
                row.names = FALSE, fileEncoding = "UTF-8"
            )
            hechas <- rbind(hechas, h)
        }
        seg <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
        res <- table(sub(":.*", "", hechas$resultado))
        message(sprintf(
            paste0(
                "Verificador: %d consultadas en %.0f s (%.1f s/frase; %s) · ",
                "quedan %d por consultar"
            ),
            nrow(hechas), seg, seg / max(1, nrow(hechas)),
            paste(names(res), res, sep = " ", collapse = ", "),
            nrow(nuevas) - nrow(hechas)
        ))
        invisible(hechas)
    }

.vf_consulta <- function(url, texto, fecha, modelo, timeout = 300) {
    h <- curl::new_handle(
        timeout = timeout,
        postfields = jsonlite::toJSON(
            list(texto = texto, fecha = fecha, modelo = modelo),
            auto_unbox = TRUE, null = "null"
        )
    )
    curl::handle_setheaders(h, "Content-Type" = "application/json")
    r <- curl::curl_fetch_memory(paste0(url, "/verificar"), handle = h)
    if (r$status_code >= 400) stop("HTTP ", r$status_code)
    jsonlite::fromJSON(rawToChar(r$content), simplifyVector = FALSE)
}

.vf_gpu1_libre <- function(minimo_mib = 9000) {
    o <- tryCatch(
        suppressWarnings(
            system2(
                "nvidia-smi",
                c(
                    "--query-gpu=index,memory.used,memory.total",
                    "--format=csv,noheader,nounits"
                ),
                stdout = TRUE, stderr = FALSE, timeout = 10
            )
        ),
        error = function(e) character()
    )
    g <- utils::read.csv(
        text = o, header = FALSE, col.names = c("i", "usada", "total")
    )
    isTRUE(any(g$i == 1 & g$total - g$usada >= minimo_mib))
}

# --- Guardas del juicio del modelo local (regla:verificador-v1 y
# regla:verificador-magnitud-v1) ---------
# Las expresiones llevan (*UCP) para que \d, \s y \b sean Unicode, como en
# Python.

# Cifras de un texto, normalizadas: sin años sueltos; «1.400» -> «1400», «4,9»
# -> «4.9»; solo con >= 3 dígitos o decimales.
.vf_nums <- function(t) {
    m <- sub(
        "[.,]+$", "",
        regmatches(
            t %||% "", gregexpr("(*UCP)\\d[\\d.,]*", t %||% "", perl = TRUE)
        )[[1]]
    )
    m <- m[!grepl("^(19|20)\\d\\d$", m, perl = TRUE)]
    d <- ifelse(
        grepl("(*UCP)[.]\\d{3}\\b", m, perl = TRUE),
        gsub("[.,]", "", m), chartr(",", ".", m)
    )
    as.character(
        unique(
            d[nchar(
                gsub("(*UCP)\\D", "", d, perl = TRUE)
            ) >= 3 | grepl(".", d, fixed = TRUE)]
        )
    )
}

# Cifra -> palabras de escala que la siguen («millones», «%»...; "" si ninguna).
.vf_con_escala <- function(t) {
    esc <- c("millones", "millón", "miles", "mil", "billones", "%", "por")
    m <- regmatches(
        t %||% "",
        gregexpr(
            "(*UCP)(\\d[\\d.,]*)\\s*(%|[A-Za-zÁÉÍÓÚáéíóúñ]+)?", t %||% "",
            perl = TRUE
        )
    )[[1]]
    out <- list()
    for (x in m) {
        p <- regmatches(
            x,
            regexec(
                "(*UCP)^(\\d[\\d.,]*)\\s*(%|[A-Za-zÁÉÍÓÚáéíóúñ]+)?", x,
                perl = TRUE
            )
        )[[1]]
        w <- tolower(p[3])
        w <- if (w %in% esc) w else ""
        for (n in .vf_nums(p[2])) out[[n]] <- union(out[[n]], w)
    }
    out
}

# ¿Comparten una cifra con la misma escala (o la frase no le pone escala)?
.vf_comparte <- function(lit, ev) {
    a <- .vf_con_escala(lit)
    b <- .vf_con_escala(ev)
    any(
        vapply(
            names(a),
            function(n) n %in% names(b) && (
                length(
                    intersect(a[[n]], b[[n]])
                ) > 0 || all(a[[n]] == "")), logical(1)
        )
    )
}

.vf_stop <- strsplit(
    paste0(
        "para pero porque cuando como desde hasta entre sobre esto esta ",
        "este esos esas todo toda todos tiene tienen hemos hace hacen ",
        "donde mismo también tambien cuanto cuántos euros millones millón ",
        "miles años año más menos casi unos unas algo nada muy bien lado ",
        "cosa cosas"
    ),
    " "
)[[1]]

# Raíces de 5 letras de las palabras de contenido (sin tildes).
.vf_raices <- function(t) {
    t <- gsub(
        "\\p{Mn}", "", stringi::stri_trans_nfd(tolower(t %||% "")),
        perl = TRUE
    )
    w <- regmatches(t, gregexpr("[a-zñ]{5,}", t, perl = TRUE))[[1]]
    unique(substr(w[!w %in% .vf_stop], 1, 5))
}

.vf_calificadores <- c(
    "turístic", "turisti", "vacías", "vacias", "vacía", "protegid", "secundari",
    "second", "temporada", "social", "público", "publico", "nueva", "nuevas",
    "iniciad", "visado", "hipotec", "compraventa", "venta", "propiedad"
)

# regla:verificador-magnitud-v1: la cifra compartida debe aparecer
# en la evidencia en un entorno de ±150 caracteres
# que comparta la magnitud: la unidad que sigue a la cifra en la frase, >= 2
# raíces de contenido de la frase y ningún calificador
# (turística, vacía, protegida...) que la frase no lleve. Devuelve list(ok,
# motivo).
.vf_magnitud_ok <- function(lit, ev) {
    lit <- lit %||% ""
    ev <- ev %||% ""
    ce_l <- names(.vf_con_escala(lit))
    cl <- .vf_raices(lit)
    lit_l <- tolower(lit)
    g <- gregexpr("(*UCP)\\d[\\d.,]*", ev, perl = TRUE)[[1]]
    # cifra de la frase y la palabra que la sigue (su unidad)
    gu <- gregexpr(
        paste0("(*UCP)\\d[\\d.,]*\\s*(?:%|millones|millón|mil|",
                "miles)?\\s*(?:de\\s+)?([A-Za-zÁÉÍÓÚáéíóúñ]{4,})"),
        lit, perl = TRUE
    )[[1]]
    mm <- if (gu[1] > 0) data.frame(
        num = vapply(
            strsplit(regmatches(lit, list(gu))[[1]], "(*UCP)\\s+", perl = TRUE),
            `[`,
            "", 1
        ),
        uni = sub(
            "s+$", "",
            tolower(
                substring(
                    lit, attr(gu, "capture.start"),
                    attr(gu, "capture.start") + attr(gu, "capture.length") - 1
                )
            )
        )
    )
    else data.frame(num = character(), uni = character())
    for (k in seq_along(g)) {
        if (g[k] < 0) break
        nums <- .vf_nums(
            substr(ev, g[k], g[k] + attr(g, "match.length")[k] - 1)
        )
        if (!length(intersect(nums, ce_l))) next
        ven <- substr(
            ev, max(1, g[k] - 150), g[k] + attr(g, "match.length")[k] - 1 + 150
        )
        ven_l <- tolower(ven)
        # unidad: primera palabra de contenido tras la cifra en la frase
        uni <- unique(
            mm$uni[vapply(
                mm$num, function(x) length(intersect(.vf_nums(x), nums)) > 0,
                logical(1)
            )]
        )
        if (length(uni) &&
            !any(
                vapply(
                    uni,
                    function(u) grepl(
                        paste0("(*UCP)\\b", u, "e?s?\\b"), ven_l, perl = TRUE
                    ),
                    logical(1)
                )
            )) next
        if (length(intersect(cl, .vf_raices(ven))) < 2) next
        if (
            any(
                vapply(
                    .vf_calificadores,
                    function(q) grepl(
                        q, ven_l, fixed = TRUE
                    ) && !grepl(q, lit_l, fixed = TRUE),
                    logical(1)
                )
        )) next
        return(list(ok = TRUE, motivo = ""))
    }
    list(
        ok = FALSE,
        motivo = paste0(
            "la cifra aparece en la evidencia, pero no con la misma ",
            "magnitud (falta la unidad o el contexto de la frase, o lleva ",
            "un calificador que la cambia)"
        )
    )
}

# Un juicio del modelo local solo se muestra si la evidencia es un pasaje de
# documento oficial archivado (no el título de un
# verificador externo), comparte una cifra con la frase y no es una tabla (más
# del 30 % de dígitos). Si no, queda como evidencia
# sin veredicto (medido el 2026-11-14: 7 «coincide» del modelo sobre 115 datos,
# 5 falsos por evidencia ajena).
.vf_guarda_modelo <- function(reg) {
    if (!startsWith(as.character(reg$autor %||% ""), "modelo:")) return(reg)
    ok <- FALSE
    motivo <- NULL
    for (e in reg$evidencia %||% list()) {
        t <- e$texto %||% ""
        dig <- lengths(
            regmatches(t, gregexpr("(*UCP)\\d|[²³¹⁰⁴-⁹₀-₉]", t, perl = TRUE))
        ) / max(1, nchar(t))
        if (identical(e$tipo, "pasaje_acervo") && dig <= 0.30 &&
            .vf_comparte(reg$literal, t)) {
            m <- .vf_magnitud_ok(reg$literal, t)
            if (m$ok) ok <- TRUE else motivo <- m$motivo
        }
    }
    if (ok) return(reg)
    # Si el juicio se descarta, la evidencia tampoco se publica: enseñar un
    # pasaje que no comparte cifra (o que es una tabla) junto a la frase
    # desinforma más que no enseñar nada. Caso que lo motivó (2026-12-08,
    # usuario: «esto no tiene ningún sentido en dicen»): una cuña de cesta de
    # Navidad con un cuadro de la IGAE sobre inversión territorial del Estado
    # colgado como «evidencia (1)».
    util <- Filter(function(e) {
        t <- e$texto %||% ""
        dig <- lengths(regmatches(t,
            gregexpr("(*UCP)\\d|[²³¹⁰⁴-⁹₀-₉]", t, perl = TRUE))) /
            max(1, nchar(t))
        identical(e$tipo, "pasaje_acervo") && dig <= 0.30 &&
            .vf_comparte(reg$literal, t)
    }, reg$evidencia %||% list())
    reg["evidencia"] <- list(if (length(util)) util else NULL)
    reg["veredicto"] <- list("pendiente")
    reg["confianza"] <- list(NULL)
    reg["nota"] <- list(NULL)
    reg["capa"] <- list(NULL)
    reg["metodo"] <- list(paste0(
        "evidencia recuperada sin veredicto (el juicio del modelo se ",
        "descarta: ",
        motivo %||%
            paste0(
                "la evidencia no comparte cifra con la frase, no es un ",
                "pasaje oficial o es una tabla"
            ),
        ")"
    ))
    reg["autor"] <- list(
        if (is.null(motivo))
            "regla:verificador-v1" else "regla:verificador-magnitud-v1"
    )
    reg
}
