# =============================================================================
# programas_planes.R  —  Promesas de «plan» de los programas, contra el BOE
# (regla:programa-plan-boe-v1)
#
# Solo planes y estrategias con nombre propio («Plan Integral de Inclusión
# Social», «Estrategia Nacional contra la Pobreza»), prometidos con un verbo que
# los crea o aprueba (aprobar, elaborar, poner en marcha, impulsar, crear…), no
# «desplegar las medidas de la Estrategia…». Cumplida: el BOE publica durante el
# periodo de gobierno de ese partido una disposición que aprueba un plan o
# estrategia con todas sus palabras distintivas. Si no aparece, sigue «sin
# determinar»: muchos planes se aprueban por acuerdo del Consejo de Ministros
# sin publicarse en el BOE, así que su ausencia no prueba el incumplimiento.
# =============================================================================

.PLAN_GENERICAS <- c("plan", "planes", "estrategia", "nacional", "integral",
    "estatal", "especial", "general", "global",
    "nuevo", "nueva", "espanol", "espanola", "espana", "de", "del", "la", "las",
    "los", "el", "para",
    "y", "e", "contra", "sobre", "al", "a", "en", "su", "sus")
.PLAN_VERBO <-
    paste0("(?i)\\b(aprob|elabor|pondr|poner en marcha|pondremos en ",
        "marcha|impuls|cre[aá]|crear|diseñ|redact|lanz|implant|promov|",
        "desarroll(aremos|ar) un)\\w*")
.PLAN_APLICAR <-
    paste0("(?i)\\b(desplegar|desplegaremos|aplicar|aplicaremos|cumplir|",
            "cumpliremos|las medidas (incluidas|previstas|de)|en el marco ",
            "de)\\b")

# «… un Plan Integral de Inclusión Social para la erradicación…» → «Plan
# Integral de Inclusión Social»
.plan_nombre <- function(frase) {
    m <- regmatches(frase,
        regexpr(
            paste0("\\b(Plan|Estrategia)(?: ",
                "(?:[\\p{Lu}][\\p{L}-]*|de|del|la|las|los|el|para|y|e|contra|",
                "sobre|al|a|en))+"), frase, perl = TRUE))
    if (!length(m)) return(NULL)
    m <- sub("(?: (?:de|del|la|las|los|el|para|y|e|contra|sobre|al|a|en))+$",
        "", m)
    w <- strsplit(tolower(.sin_tildes(m)), "[^a-z0-9]+")[[1]]
    d <- unique(w[nchar(w) > 2 & !w %in% .PLAN_GENERICAS])
    if (length(d) < 2) return(NULL)
    list(nombre = m, palabras = d)
}

#' Comprobar las promesas de «plan» de los programas de Gobierno contra el BOE
#' @param seco Si TRUE, devuelve el resultado sin escribir.
#' @export
programas_comprobar_planes <- function(con, seco = FALSE) {
    q <- function(s, ...) DBI::dbGetQuery(con, s, ...)
    gob <- programas_gobiernos(con)
    p <-
        q(
            paste0("SELECT q.id, q.frase, q.estado, p.legislatura, p.siglas ",
                "FROM programa_promesa q JOIN programa_electoral p ON p.id = ",
                "q.programa_id
            WHERE q.objeto_tipo = 'plan' AND q.estado = 'indeterminada'"))
    boe <- q(paste0(
        "SELECT identificador, fecha, rango, titulo, url_html FROM ",
        "boe_disposicion
              WHERE (titulo LIKE '%aprueba el%Plan%' OR titulo LIKE '%aprueba ",
        "la%Estrategia%' OR titulo LIKE '%aprueban el%Plan%')
                AND departamento NOT LIKE 'COMUNI%' AND departamento NOT LIKE ",
        "'CIUDAD%'"))
    bt <- tolower(.sin_tildes(boe$titulo))
    out <- list()
    for (i in seq_len(nrow(p))) {
        x <- p[i, ]
        g <- gob[gob$legislatura == x$legislatura & gob$siglas == x$siglas &
            !is.na(gob$desde), ]
        if (!nrow(g)) next
        nn <- .plan_nombre(x$frase)
        if (is.null(nn) || !grepl(.PLAN_VERBO, x$frase, perl = TRUE) ||
            grepl(.PLAN_APLICAR, x$frase, perl = TRUE)) next
        desde <- min(g$desde)
        hasta <- max(g$hasta)
        k <- which(boe$fecha >= desde & (is.na(hasta) | boe$fecha <= hasta) &
            vapply(seq_along(bt),
                function(j) all(vapply(nn$palabras,
                    function(w) grepl(paste0("\\b",
                        substr(w, 1, max(5, nchar(w) - 2))), bt[j],
                    perl = TRUE), NA)), NA))
        periodo <- sprintf("gobernó del %s al %s", desde,
            if (is.na(hasta)) "presente" else hasta)
        r <- if (length(k)) { b <- boe[k[order(boe$fecha[k])][1], ]
            list(estado = "cumplida",
                motivo = sprintf(
                    "regla:programa-plan-boe-v1 · plan buscado: «%s» · %s",
                    nn$nombre, periodo),
                evidencia_url = b$url_html, evidencia_id = b$identificador,
                evidencia_titulo = b$titulo, evidencia_fecha = b$fecha)
        } else list(estado = "indeterminada",
            motivo = sprintf(
                paste0("regla:programa-plan-boe-v1 · ningún plan con ese ",
                    "nombre en el BOE mientras gobernó (puede haberse ",
                    "aprobado por acuerdo sin publicar) · plan buscado: «%s» ",
                    "· %s"), nn$nombre, periodo),
            evidencia_url = NA, evidencia_id = NA, evidencia_titulo = NA,
            evidencia_fecha = NA)
        out[[length(out) + 1]] <- c(list(id = x$id, legislatura = x$legislatura,
            siglas = x$siglas, frase = x$frase, plan = nn$nombre), r)
    }
    res <- do.call(rbind, lapply(out, as.data.frame))
    if (seco || is.null(res)) return(invisible(res))
    ahora <- .ahora()
    .transaccion(con, for (i in seq_len(nrow(res)))
        DBI::dbExecute(con,
            paste0(
                "UPDATE programa_promesa SET estado = ?, motivo = ?, ",
                "evidencia_url = ?, evidencia_id = ?, evidencia_titulo = ?,
                             evidencia_fecha = ?, comprobado_en = ? WHERE id ",
                "= ?"),
            params = list(res$estado[i], res$motivo[i], res$evidencia_url[i],
                res$evidencia_id[i], res$evidencia_titulo[i],
                res$evidencia_fecha[i], ahora, res$id[i])))
    .historial(con, "programa_promesa", "*", "planes_boe",
        list(comprobadas = nrow(res), cumplidas = sum(res$estado == "cumplida"),
            regla = "regla:programa-plan-boe-v1"))
    message("Planes: ", nrow(res), " con nombre propio · ",
        sum(res$estado == "cumplida"), " cumplidas")
    invisible(res)
}

# --- Empleo: objetivos de tasa de paro contra la EPA
# (regla:programa-paro-epa-v1) ---
#
# Promesas de los programas de Gobierno con un objetivo explícito de tasa de
# paro o de desempleo («reducir la tasa de desempleo hasta el entorno del 7 %»).
# Se compara con la tasa de paro de la EPA (INE, tabla 65219, ambos sexos, todas
# las edades, archivada en el acervo) del último trimestre dentro del periodo de
# gobierno. Cumple si la tasa queda en el objetivo o por debajo («en el entorno
# de»: hasta un punto por encima); si el periodo terminó sin alcanzarlo,
# incumple. Mientras el periodo siga abierto, queda en plazo.

#' Comprobar los objetivos de tasa de paro de los programas de Gobierno con la
#' EPA
#' @export
programas_comprobar_paro <- function(con, seco = FALSE,
    hoy = format(Sys.Date())) {
    q <- function(s, ...) DBI::dbGetQuery(con, s, ...)
    epa <- q(paste0(
        "SELECT d.id, d.url, f.ruta_archivo FROM acervo_documento d JOIN ",
        "fuente f ON f.id = d.fuente_id
              WHERE f.titulo LIKE 'EPA: tasas de paro%' ORDER BY d.creado_en ",
        "DESC LIMIT 1"))
    if (!nrow(epa)) stop("Falta la tabla 65219 de la EPA en el acervo")
    t <- utils::read.csv2(epa$ruta_archivo, encoding = "UTF-8",
        stringsAsFactors = FALSE, check.names = FALSE)
    names(t) <- c("edad", "sexo", "periodo", "valor")
    t <- t[t$edad == "Total" & t$sexo == "Ambos sexos", ]
    t$valor <- as.numeric(sub(",", ".", t$valor))
    trim <- function(f) sprintf("%sT%d", substr(f, 1, 4),
        (as.integer(substr(f, 6, 7)) - 1) %/% 3 + 1)
    gob <- programas_gobiernos(con)
    p <- q(paste0(
        "SELECT q.id, q.frase, q.estado, p.legislatura, p.siglas FROM ",
        "programa_promesa q JOIN programa_electoral p ON p.id = q.programa_id
            WHERE q.estado IN ('indeterminada', 'vencida', 'sin_evidencia', ",
        "'pendiente', 'en_curso') AND (q.frase LIKE '%tasa de paro%' OR ",
        "q.frase LIKE '%tasa de desempleo%')"))
    out <- list()
    for (i in seq_len(nrow(p))) {
        x <- p[i, ]
        g <- gob[gob$legislatura == x$legislatura & gob$siglas == x$siglas &
            !is.na(gob$desde), ]
        m <- regmatches(x$frase,
            regexec(
                paste0("(?i)(reduc|baj|situar)\\w*.*?tasa de ",
                    "(?:paro|desempleo).*?(entorno del?|por debajo ",
                    "del?|al|hasta el|del)\\s*(\\d+(?:,\\d+)?)\\s*(?:%|por ",
                    "ciento)"), x$frase, perl = TRUE))[[1]]
        if (!nrow(g) || length(m) < 4) next
        obj <- as.numeric(sub(",", ".", m[4]))
        tol <- if (grepl("entorno", m[3], ignore.case = TRUE)) 1 else 0
        hasta <- max(g$hasta)
        abierto <- is.na(hasta) || hasta >= hoy
        per <- max(t$periodo[t$periodo <= trim(if (abierto) hoy else hasta)])
        v <- t$valor[t$periodo == per]
        estado <- if (v <= obj +
            tol) "cumplida" else if (abierto) "en_curso" else "vencida"
        motivo <- sprintf(
            paste0("regla:programa-paro-epa-v1 · objetivo: %s %% de paro%s · ",
                "EPA %s (último trimestre del periodo de gobierno, hasta %s): ",
                "%s %%"),
            format(obj, decimal.mark = ","),
            if (tol) " (en el entorno: hasta un punto más)" else "", per,
            if (abierto) "hoy" else hasta, format(v, decimal.mark = ","))
        out[[length(out) + 1]] <- data.frame(id = x$id,
            legislatura = x$legislatura, siglas = x$siglas, frase = x$frase,
            estado = estado, motivo = motivo,
            evidencia_url = "https://www.ine.es/jaxiT3/Tabla.htm?t=65219",
            evidencia_id = epa$id,
            evidencia_titulo = sprintf(
                "EPA: tasa de paro, %s (INE, tabla 65219)", per),
            evidencia_fecha = per)
    }
    res <- do.call(rbind, out)
    if (seco || is.null(res)) return(invisible(res))
    ahora <- .ahora()
    .transaccion(con, for (i in seq_len(nrow(res)))
        DBI::dbExecute(con,
            paste0(
                "UPDATE programa_promesa SET estado = ?, motivo = ?, ",
                "evidencia_url = ?, evidencia_id = ?, evidencia_titulo = ?,
                             evidencia_fecha = ?, comprobado_en = ? WHERE id ",
                "= ?"),
            params = list(res$estado[i], res$motivo[i], res$evidencia_url[i],
                res$evidencia_id[i], res$evidencia_titulo[i],
                res$evidencia_fecha[i], ahora, res$id[i])))
    .historial(con, "programa_promesa", "*", "paro_epa",
        list(comprobadas = nrow(res), regla = "regla:programa-paro-epa-v1"))
    message("Paro (EPA): ", nrow(res), " promesas comprobadas")
    invisible(res)
}
