# =============================================================================
# promesas.R  —  Promesas («vamos a aprobar…») y su comprobación con hechos
#
# 1. Hechos oficiales, en local:
#      boe_indice()              sumarios diarios del BOE (secciones I y III),
#                                archivados con su sha256 → boe_disposicion
#      congreso_iniciativas()    proyectos y proposiciones de ley del Congreso
#                                (datos abiertos) → iniciativa_legislativa
# 2. Detección (promesas_detectar): frases con un compromiso en primera persona
#    del plural o del Gobierno, de cualquier hablante, en el Diario de Sesiones
#    (Plenos de Congreso y Senado) y en las ruedas de prensa de La Moncloa.
#    Reglas en modelo/promesas/*.csv: compromiso, bloqueo (negación,
#    condicional, pregunta, cita de otros…), objeto y plazo. Se guardan todas.
# 3. Comprobación (promesas_comprobar), solo para miembros del Gobierno y
#    objetos normativos con nombre (ley de X, presupuestos, real decreto…):
#      cumplida   norma en el BOE de ese rango con las palabras del nombre en
#                 el título, publicada después de la promesa; o, si prometió
#                 presentar o aprobar un proyecto, proyecto del Gobierno con
#                 esas palabras presentado en el Congreso después
#      en_curso   prometió una ley y el proyecto está presentado, sin aprobar
#      vencida    plazo explícito vencido sin ninguno de esos hechos
#      pendiente  plazo abierto o sin plazo, sin hecho aún
#    Lo demás queda «indeterminada» con su motivo.
#
# API pública:
#   boe_indice(), congreso_iniciativas(), promesa_reglas(),
#   promesas_detectar(), promesas_comprobar()
# =============================================================================

.RANGOS_BOE <- c(
    "Ley Orgánica", "Ley", "Real Decreto-ley", "Real Decreto Legislativo",
    "Real Decreto",
    "Orden", "Resolución", "Acuerdo", "Instrumento de ratificación",
    "Corrección", "Decreto"
)

#' Índice local del BOE
#'
#' Descarga los sumarios de los días que falten entre `desde` y `hasta`,
#' archiva cada JSON con su sha256 y guarda las disposiciones de las secciones
#' I (disposiciones generales) y III (otras disposiciones).
#' @param pausa Segundos entre peticiones.
#' @export
boe_indice <- function(con, desde = "2023-08-17", hasta = Sys.Date(),
    dir = "fuentes/BOE/sumarios", pausa = 0.5) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    dias <- format(seq(as.Date(desde), as.Date(hasta), by = "day"))
    ya <- DBI::dbGetQuery(con, "SELECT fecha FROM boe_sumario_dia")$fecha
    dias <- setdiff(dias, ya)
    n <- 0L
    for (d in dias) {
        ruta <- file.path(dir, paste0(gsub("-", "", d), ".json"))
        r <- tryCatch(httr2::request(sprintf(paste0("https:",
            "//www.boe.es/datosabiertos/api/boe/sumario/%s"),
            gsub("-", "", d))) |>
            httr2::req_headers(Accept = "application/json") |>
            httr2::req_user_agent(.UA_PROYECTO) |>
            httr2::req_retry(max_tries = 3) |>
            httr2::req_error(is_error = function(r) FALSE) |>
            httr2::req_perform(), error = function(e) NULL)
        Sys.sleep(pausa)
        if (is.null(r)) next
        if (httr2::resp_status(r) == 404) { # no hay BOE ese día
            DBI::dbExecute(con,
                "INSERT INTO boe_sumario_dia VALUES (?, NULL, NULL, 0, ?)",
                params = list(d, .ahora()))
            next
        }
        if (httr2::resp_status(r) != 200) next
        writeBin(httr2::resp_body_raw(r), ruta)
        dd <- .boe_disposiciones(jsonlite::read_json(ruta,
            simplifyVector = FALSE), d)
        dd <- dd[grepl("^(I|III)\\.", dd$seccion), , drop = FALSE]
        .transaccion(con, {
            if (nrow(dd)) DBI::dbExecute(con,
                paste0("INSERT OR IGNORE INTO boe_disposicion VALUES (?, ?, ",
                    "?, ?, ?, ?, ?, ?)"),
                params = unname(as.list(dd))
            )
            DBI::dbExecute(con,
                "INSERT INTO boe_sumario_dia VALUES (?, ?, ?, ?, ?)",
                params = list(d, normalizePath(ruta),
                    digest::digest(file = ruta, algo = "sha256"), nrow(dd),
                    .ahora())
            )
        })
        n <- n + 1L
    }
    message(sprintf("BOE: %d sumarios nuevos", n))
    invisible(n)
}

# Disposiciones de un sumario (mismo recorrido que boe_sumario()), con rango
.boe_disposiciones <- function(j, fecha) {
    filas <- list()
    recorrer <- function(o, seccion = NA, departamento = NA) {
        if (!is.list(o)) return()
        if (!is.null(o$nombre) && !is.null(o$codigo) &&
            is.null(o$identificador)) {
            if (grepl("^[0-9A-Z]+$", o$codigo) && nchar(o$codigo) <=
                3) seccion <- o$nombre
            else departamento <- o$nombre
        }
        if (!is.null(o$identificador) && !is.null(o$titulo) &&
            grepl("^BOE-A-", o$identificador))
            filas[[length(filas) + 1]] <<- c(
                o$identificador, fecha, seccion, departamento, NA, o$titulo,
                o$url_html %||% NA_character_, o$url_pdf$texto %||%
                NA_character_
            )
        for (v in o) recorrer(v, seccion, departamento)
    }
    recorrer(j$data$sumario)
    if (!length(filas)) return(data.frame(identificador = character(0),
        seccion = character(0)))
    d <- as.data.frame(do.call(rbind, filas), stringsAsFactors = FALSE)
    names(d) <- c("identificador", "fecha", "seccion", "departamento", "rango",
        "titulo", "url_html", "url_pdf")
    d <- d[!duplicated(d$identificador), ]
    d$rango <- .rango_boe(d$titulo)
    d
}

# Rango por el comienzo del título; .RANGOS_BOE se prueba de más largo a más
# corto para que «Ley» no tape a «Ley Orgánica»
.rango_boe <- function(titulo) {
    r <- rep(NA_character_, length(titulo))
    for (x in .RANGOS_BOE[order(-nchar(.RANGOS_BOE))]) r[is.na(r) &
        startsWith(titulo, x)] <- x
    r
}

#' Proyectos y proposiciones de ley del Congreso (datos abiertos)
#'
#' Lee la página de datos abiertos de iniciativas, descarga los JSON vigentes
#' de proyectos y proposiciones de ley, los archiva con su sha256 y actualiza
#' iniciativa_legislativa.
#' @export
congreso_iniciativas <- function(con, dir = "fuentes/CONGRESO/iniciativas") {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    # Firma del proyecto, sin hacerse pasar por navegador (CLAUDE.md). Si el
    # Congreso responde 403 (el 27 y 28-11-2026 con la firma antigua), es
    # «solo a mano» (R/congreso_manual.R) y se cargan los JSON de `dir`.
    ua <- .UA_PROYECTO
    pag <- tryCatch(
        httr2::request("https://www.congreso.es/es/opendata/iniciativas") |>
            httr2::req_user_agent(ua) |>
            httr2::req_perform() |>
            httr2::resp_body_string(),
        error = function(e) {
            message("Congreso (iniciativas): ", conditionMessage(e),
                " Solo a mano; se cargan los JSON ya guardados.")
            NA_character_
        })
    patron <- paste0("(ProyectosDeLey|ProposicionesDeLey)__[0-9]+\\.json")
    urls <- if (!is.na(pag)) {
        unique(regmatches(pag, gregexpr(paste0(
            "/webpublica/opendata/iniciativas/", patron), pag))[[1]])
    } else {
        loc <- sort(list.files(dir, paste0("^", patron, "$")))
        tipo <- sub("__.*", "", loc)
        loc <- loc[!duplicated(tipo, fromLast = TRUE)]
        if (length(loc)) paste0("/webpublica/opendata/iniciativas/", loc)
        else character(0)
    }
    n <- 0L
    for (u in urls) {
        ruta <- file.path(dir, basename(u))
        if (!file.exists(ruta))
            httr2::request(paste0("https://www.congreso.es", u)) |>
                httr2::req_user_agent(ua) |>
                httr2::req_perform(path = ruta)
        x <- jsonlite::fromJSON(ruta)
        f <- function(s) {
            s <- sub("^\\s*([0-9]{2})/([0-9]{2})/([0-9]{4}).*", "\\3-\\2-\\1",
                s)
            ifelse(grepl("^[0-9]{4}-", s), s, NA)
        }
        limpio <- function(s) trimws(gsub("\\s+", " ", s))
        d <- data.frame(
            num_expediente = x$NUMEXPEDIENTE, legislatura = x$LEGISLATURA,
            tipo = x$TIPO, objeto = limpio(x$OBJETO), autor = limpio(x$AUTOR),
            fecha_presentacion = f(x$FECHAPRESENTACION),
            resultado = limpio(x$RESULTADOTRAMITACION),
            situacion = limpio(x$SITUACIONACTUAL),
            fuente_url = paste0("https://www.congreso.es", u),
            sha256 = digest::digest(file = ruta, algo = "sha256"),
            actualizado_en = .ahora()
        )
        .transaccion(con,
            DBI::dbExecute(con,
                paste0("INSERT OR REPLACE INTO iniciativa_legislativa VALUES ",
                    "(?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"),
            params = unname(as.list(d))
        ))
        n <- n + nrow(d)
    }
    message(sprintf("Congreso: %d iniciativas legislativas", n))
    invisible(n)
}

#' Leer las reglas de promesas
#' @param dir Carpeta con compromiso.csv, bloqueo.csv y objeto.csv.
#' @return Lista `compromiso`, `bloqueo`, `objeto` y `version` (sha256 corto).
#' @export
promesa_reglas <- function(dir = "modelo/promesas") {
    f <- file.path(dir, c("compromiso.csv", "bloqueo.csv", "objeto.csv"))
    leer <- function(x) utils::read.csv(x, stringsAsFactors = FALSE,
        encoding = "UTF-8")
    list(
        compromiso = leer(f[1]), bloqueo = leer(f[2]), objeto = leer(f[3]),
        version = substr(digest::digest(paste(c(.VERSION_PROMESAS,
            vapply(f, function(x)
            paste(readLines(x, warn = FALSE), collapse = "\n"), character(1))),
            collapse = "\n"), algo = "sha256"), 1, 12)
    )
}
.VERSION_PROMESAS <- "promesas-v3"

.casa <- function(patrones, x) vapply(patrones,
    function(p) grepl(paste0("(?i)", p), x, perl = TRUE), logical(1))

# Compromisos de un texto: data.frame frase, regla, resto (lo que sigue al
# verbo)
.compromisos <- function(texto, reglas) {
    fr <- unique(.frases(gsub("\\s+", " ", texto)))
    out <- list()
    for (f in fr) {
        hit <- .casa(reglas$compromiso$patron, f)
        if (!any(hit) || any(.casa(reglas$bloqueo$patron, f))) next
        p <- reglas$compromiso$patron[which(hit)[1]]
        m <- regexpr(paste0("(?i)", p), f, perl = TRUE)
        out[[length(out) + 1]] <- data.frame(
            frase = f, regla = reglas$compromiso$id[which(hit)[1]],
            resto = substr(f, m + attr(m, "match.length"), nchar(f))
        )
    }
    do.call(rbind, out)
}

# .MESES: definido en R/contraste_series.R (incluye «setiembre»).
.fin_mes <- function(a,
    m) format(seq(as.Date(sprintf("%d-%02d-01", a, m)), by = "month",
        length.out = 2)[2] - 1)

# Plazo explícito en la frase → list(plazo = "AAAA-MM-DD", literal). Reglas
# fijas:
#   «este año», «antes de (que acabe) (el|este) año», «a finales de año» →
#   31-dic del año
#   «el año que viene», «el próximo año» → 31-dic del año siguiente
#   «en 20AA» (no anterior a la fecha) → 31-dic de 20AA
#   «(en|antes de|a lo largo de) (el) primer|segundo|tercer|cuarto trimestre» →
#   fin del trimestre
#   «antes del verano» → 21-jun; «en los próximos N meses» → fecha + N meses
#   «la semana que viene», «en los próximos días» → fecha + 30 días; «próximas
#   semanas» → + 60
#   «este / el próximo cuatrimestre o semestre» → fin de ese periodo natural
#   «el 29 de junio» → esa fecha, la próxima vez que llegue
#   «en|antes de|a finales de <mes> (de 20AA)» → fin (o inicio si «antes de») de
#   ese mes, el próximo
.plazo <- function(f, fecha) {
    f <- tolower(f)
    d <- as.Date(fecha)
    a <- as.integer(format(d, "%Y"))
    r <- function(p, l) list(plazo = p, literal = l)
    num <- c(un = 1, una = 1, dos = 2, tres = 3, cuatro = 4, cinco = 5,
        seis = 6, nueve = 9, doce = 12, dieciocho = 18, veinticuatro = 24)
    if (length(m <- regmatches(f,
        regexpr("\\b(el año que viene|el próximo año)\\b",
            f)))) return(r(sprintf("%d-12-31", a + 1), m))
    if (length(m <- regmatches(f,
        regexpr(paste0("\\b(primer|segundo|tercer|cuarto) trimestre( de(l)? (",
            "este año|20[0-9]{2}))?"), f)))) {
        q <- match(sub(" .*", "", m),
            c("primer", "segundo", "tercer", "cuarto"))
        y <- if (grepl("20[0-9]{2}", m)) as.integer(regmatches(m,
            regexpr("20[0-9]{2}", m))) else a
        if (!grepl("20[0-9]{2}", m) && .fin_mes(y, 3 * q) < fecha) y <- y + 1
        return(r(.fin_mes(y, 3 * q), m))
    }
    if (length(m <- regmatches(f,
        regexpr(paste0("\\b(antes de (que )?(acabe|termine|finalice) (el|",
            "este) año|antes de fin(al)? de año|a finales de (este )?año|",
            "este (mismo )?año)\\b"), f))))
        return(r(sprintf("%d-12-31", a), m))
    if (length(m <- regmatches(f,
        regexpr(paste0("\\b(la semana que viene|la próxima semana|en los ",
            "próximos días|en las próximas semanas)\\b"), f))))
        return(r(format(d + if (grepl("semanas", m)) 60 else 30), m))
    if (length(m <- regmatches(f,
        regexpr("\\b(en )?(este|el próximo) (cuatrimestre|semestre)\\b", f)))) {
        n <- if (grepl("cuatrimestre", m)) 4 else 6
        mes <- as.integer(format(d, "%m"))
        fin <- ceiling(mes / n) * n + if (grepl("próximo", m)) n else 0
        y <- a + (fin - 1) %/% 12
        fin <- (fin - 1) %% 12 + 1
        return(r(.fin_mes(y, fin), m))
    }
    pd <- paste0("\\bel (día )?([0-9]{1,2}) de (",
        paste(names(.MESES), collapse = "|"), ")\\b")
    if (length(m <- regmatches(f, regexpr(pd, f)))) {
        dd <- as.integer(sub(pd, "\\2", m))
        mes <- .MESES[[sub(pd, "\\3", m)]]
        p <- as.Date(sprintf("%d-%02d-%02d", a, mes, dd))
        if (!is.na(p) && p <
            d) p <- as.Date(sprintf("%d-%02d-%02d", a + 1, mes, dd))
        if (!is.na(p)) return(r(format(p), m))
    }
    if (length(m <- regmatches(f, regexpr("\\bantes del verano\\b", f)))) {
        y <- if (format(d, "%m-%d") > "06-21") a + 1 else a
        return(r(sprintf("%d-06-21", y), m))
    }
    if (length(m <- regmatches(f,
        regexpr(paste0("\\ben los próximos ([0-9]+|un|dos|tres|cuatro|cinco|",
            "seis|nueve|doce|dieciocho|veinticuatro) meses\\b"), f)))) {
        k <- sub(".*próximos (\\S+) meses.*", "\\1", m)
        k <- if (grepl("^[0-9]+$", k)) as.integer(k) else num[[k]]
        return(r(format(seq(d, by = "month", length.out = k + 1)[k + 1]), m))
    }
    pm <- paste0(
        paste0("\\b(en|antes de|antes de que (acabe|termine)|a finales de|a ",
            "principios de|para) (el mes de )?("),
        paste(names(.MESES), collapse = "|"), ")( de (20[0-9]{2}))?\\b"
    )
    if (length(m <- regmatches(f, regexpr(pm, f)))) {
        mes <- .MESES[[sub(pm, "\\4", m)]]
        y <- if (grepl("20[0-9]{2}", m)) as.integer(sub(".*(20[0-9]{2}).*",
            "\\1", m)) else a
        if (!grepl("20[0-9]{2}", m) && .fin_mes(y, mes) < fecha) y <- y + 1
        p <- if (grepl(paste0("^antes de (el|[a-z]+bre|enero|febrero|marzo|",
            "abril|mayo|junio|julio|agosto)"), m) &&
            !grepl("acabe|termine", m)) sprintf("%d-%02d-01", y,
                mes) else .fin_mes(y, mes)
        return(r(p, m))
    }
    if (length(m <- regmatches(f,
        regexpr(paste0("\\b(en|durante|a lo largo de|antes de que (acabe|",
            "termine) el?) (el año )?(20[0-9]{2})\\b"), f)))) {
        y <- as.integer(sub(".*(20[0-9]{2}).*", "\\1", m))
        if (y >= a) return(r(sprintf("%d-12-31", y), m))
    }
    r(NA_character_, NA_character_)
}

# Hablante de un turno de La Moncloa: «Ministra de X, Nombre Apellido» → ente,
# si el nombre es el comienzo de un único nombre completo de la base
.moncloa_hablante <- function(literal, personas) {
    n <- trimws(sub(".*,\\s*", "", literal))
    if (!grepl(" ", n) || grepl("\\(", literal)) return(NA_character_)
    k <- which(startsWith(personas$nombre_n, paste0(.sin_tildes(n), " ")) |
        personas$nombre_n == .sin_tildes(n))
    if (length(k) == 1) personas$id[k] else NA_character_
}

.CARGO_GOBIERNO <- paste0("ministr|presidente del gobierno|presidenta del ",
    "gobierno|vicepresident[ea] (primer|segund|tercer|cuart)|portavoz del ",
    "gobierno")

#' Detectar promesas
#'
#' Recorre los turnos con texto oficial del Diario de Sesiones (Plenos de
#' Congreso y Senado) y los turnos de las ruedas de prensa de La Moncloa
#' (sin las preguntas de periodistas). Guarda cada frase con un compromiso,
#' su objeto y su plazo explícito. Idempotente; las pendientes de reglas
#' anteriores se regeneran.
#' @export
promesas_detectar <- function(con, reglas = promesa_reglas(),
    nucleos = max(1L, parallel::detectCores() - 4L)) {
    q <- function(sql, ...) DBI::dbGetQuery(con, sql, ...)
    viejas <- DBI::dbExecute(con,
        paste0("DELETE FROM promesa_candidata WHERE declaracion_id IS NULL ",
            "AND version_reglas <> ?"),
        params = list(reglas$version)
    )
    if (viejas) message(viejas, " promesas de reglas anteriores, regeneradas")
    ya <- q("SELECT origen || '|' || COALESCE(intervencion_id,
            transcripcion_id) || '|' || COALESCE(turno, '') || '|' || frase AS
            k
        FROM promesa_candidata")$k
    hay <- function(t) Reduce(`|`,
        lapply(reglas$compromiso$patron,
            function(p) grepl(paste0("(?i)", p), t, perl = TRUE)))

    # Diario de Sesiones
    # sin fecha no hay plazo
    x <- q("SELECT id, hablante_id, orador_literal, cargo, sesion, texto
        FROM intervencion
        WHERE texto IS NOT NULL AND texto_origen = 'pdf_oficial' AND sesion IS
            NOT NULL")
    x <- x[hay(x$texto), ]
    x$gob <- grepl(.CARGO_GOBIERNO, x$cargo, ignore.case = TRUE) &
        !is.na(x$cargo)
    a <- data.frame(
        origen = "intervencion", intervencion_id = x$id, transcripcion_id = NA,
        turno = NA,
        hablante_id = x$hablante_id, hablante_literal = x$orador_literal,
        cargo = x$cargo,
        gobierno = as.integer(x$gob), fecha = x$sesion, texto = x$texto
    )

    # La Moncloa: «Portavoz» es quien se presenta como portavoz en esa rueda
    m <- q("SELECT t.transcripcion_oficial_id AS tid, t.n, t.hablante, t.texto,
            o.fecha
        FROM transcripcion_oficial_turno t
        JOIN transcripcion_oficial o ON o.id = t.transcripcion_oficial_id
        WHERE o.origen_id = 'lamoncloa' AND t.texto IS NOT NULL AND t.texto <>
            ''")
    porta <- tapply(m$hablante, m$tid, function(h) {
        p <- h[grepl("portavoz", h, ignore.case = TRUE) & grepl(",", h)]
        if (length(p)) p[1] else NA
    })
    m$hablante <- ifelse(trimws(m$hablante) == "Portavoz", porta[m$tid],
        m$hablante)
    m <- m[!is.na(m$hablante) & !grepl("\\(", m$hablante) & hay(m$texto), ]
    per <- q("SELECT id, nombre FROM ente WHERE tipo = 'persona'")
    per$nombre_n <- .sin_tildes(per$nombre)
    b <- data.frame(
        origen = "moncloa", intervencion_id = NA, transcripcion_id = m$tid,
        turno = m$n,
        hablante_id = vapply(m$hablante, .moncloa_hablante, "", personas = per,
            USE.NAMES = FALSE),
        hablante_literal = m$hablante, cargo = sub(",[^,]*$", "", m$hablante),
        gobierno = as.integer(grepl(.CARGO_GOBIERNO, m$hablante,
            ignore.case = TRUE)), fecha = m$fecha, texto = m$texto
    )
    t <- rbind(a, b)

    cs <- parallel::mclapply(t$texto, .compromisos, reglas = reglas,
        mc.cores = nucleos)
    filas <- list()
    for (i in seq_len(nrow(t))) {
        cc <- cs[[i]]
        if (is.null(cc)) next
        for (j in seq_len(nrow(cc))) {
            k <- paste(t$origen[i],
                if (is.na(t$intervencion_id[i])) t$transcripcion_id[
                i] else t$intervencion_id[i],
                if (is.na(t$turno[i])) "" else t$turno[i], cc$frase[j],
                sep = "|"
            )
            if (k %in% ya) next
            ot <- reglas$objeto$tipo[.casa(reglas$objeto$patron,
                cc$resto[j])][1]
            pl <- .plazo(cc$frase[j], t$fecha[i])
            filas[[length(filas) + 1]] <- data.frame(
                id = nuevo_id("pmc"), origen = t$origen[i],
                intervencion_id = t$intervencion_id[i],
                transcripcion_id = t$transcripcion_id[i], turno = t$turno[i],
                hablante_id = t$hablante_id[i],
                hablante_literal = t$hablante_literal[i], cargo = t$cargo[i],
                gobierno = t$gobierno[i],
                fecha = t$fecha[i], frase = cc$frase[j], regla = cc$regla[j],
                objeto_tipo = if (is.na(ot)) "otro" else ot,
                objeto_texto = substr(trimws(cc$resto[j]), 1, 300),
                plazo = pl$plazo, plazo_literal = pl$literal,
                estado = "pendiente", version_reglas = reglas$version,
                creado_en = .ahora()
            )
        }
    }
    nuevas <- do.call(rbind, filas)
    if (!is.null(nuevas)) .transaccion(con,
        DBI::dbAppendTable(con, "promesa_candidata", nuevas))
    message(sprintf(
        "Promesas: %d nuevas (%d de miembros del Gobierno)",
        if (is.null(nuevas)) 0L else nrow(nuevas),
        if (is.null(nuevas)) 0L else sum(nuevas$gobierno)
    ))
    invisible(nuevas)
}

# Palabras que no distinguen una norma de otra
.GENERICAS_NORMA <- c(
    "orgánica", "organica", "nueva", "integral", "general", "reforma",
    "modificación", "regula",
    "regulación", "proyecto", "anteproyecto", "decreto", "medidas", "urgentes",
    "también",
    "nuestro", "nuestra", "estado", "españa", "primera", "conjunto", "sistema",
    "derecho", "contra",
    "sobre", "todas", "todos", "nuevo", "nuevas", "nuevos", "leyes"
)

# Nombre de la norma prometida → raíces distintivas (6 letras) o NULL.
#   ley: «ley (orgánica) de|del|para|sobre|contra|que regule X» (palabras de 5
#   letras o más);
#   real decreto: «real decreto(-ley) de|del|para|sobre X», con 2 palabras o
#   más; presupuestos: fijo.
.nombre_norma <- function(texto, tipo) {
    t <- tolower(texto)
    if (tipo ==
        "presupuestos") return(list(nombre = paste0("Presupuestos Generales ",
            "del Estado"), raices = "presupuestos generales del estado"))
    pat <- switch(tipo,
        ley = paste0("\\bley(es)?( orgánica)? (de|del|para|sobre|contra|que ",
            "regule|que regula) ([^,.;:]{3,90})"),
        real_decreto = paste0("\\breal(es)? decretos?(-| )?(ley)? (de|del|",
            "para|sobre|que regule|que regula) ([^,.;:]{3,90})"),
        NULL
    )
    if (is.null(pat) ||
        !length(m <- regmatches(t, regexpr(pat, t, perl = TRUE)))) return(NULL)
    nom <- sub(paste0("\\s+\\b(que|y también|y el|y la|en el consejo|en las ",
        "próximas|antes|este|esta|lo antes|cuanto antes|porque|para que|en ",
        "lo|y a la|y la reforma|para su toma|para su debate|para su ",
        "tramitación)\\b.*$"), "", m, perl = TRUE)
    w <- regmatches(nom, gregexpr("[[:alpha:]áéíóúñü]{5,}", nom))[[1]]
    w <- setdiff(unique(w), c(.GENERICAS_NORMA, "decreto", "orgánica"))
    if (!length(w) || (tipo == "real_decreto" && length(w) < 2)) return(NULL)
    list(nombre = trimws(nom), raices = unique(w))
}

# Las palabras del nombre están en el título, enteras (con su plural), en el
# mismo orden y con 4 palabras como mucho entre una y otra; sin distinguir
# tildes
.contiene_todas <- function(titulos, palabras) {
    w <- paste0(.sin_tildes(palabras), "(s|es)?")
    grepl(paste0("\\b", paste(w, collapse = "\\b(\\W+\\w+){0,4}?\\W+"), "\\b"),
        .sin_tildes(titulos), perl = TRUE)
}

# Cabeza del título: lo que nombra la norma, sin «, por la que se modifica…»
.cabeza_titulo <- function(t) sub(paste0(",? (por (la|el|las|los) que se ",
    "modifica|y se modifica|de modificación de|y otras normas).*$"), "", t)

# La norma es el objeto directo: como mucho 6 palabras entre el verbo y ella
.objeto_directo <- function(resto) grepl(paste0("^\\s*(\\S+\\s+){0,6}?(ley|",
    "leyes|anteproyecto|proyecto|real|reales|presupuestos?)\\b"),
    tolower(resto), perl = TRUE
)

# Reforma de una norma que ya existe
.es_reforma <- function(f) grepl(paste0("\\b(reformar|reformaremos|modificar|",
    "modificaremos|reforma de la|reforma del|modificación de la|modificación ",
    "del)\\b"),
    tolower(f), perl = TRUE
)

# Quien no es del Gobierno no aprueba normas: lo comprobable es lo que su grupo
# registra. Clases de frase, en este orden:
#   voto del día      «hoy aprobaremos la ley X»: anuncio de voto de esa sesión
#                     (se contrasta con el voto en Contrastes), no una promesa
#   gobierno futuro   «cuando gobernemos, derogaremos…»: depende de gobernar
#   proposición       «presentaremos / traeremos una ley, una proposición de
#                     ley, una reforma de la Ley X»: se busca entre las
#                     proposiciones de ley de su grupo en el Congreso
#   trámite           enmiendas, mociones, PNL, preguntas, recursos: aún sin
#                     fuente
.RE_VOTO_DIA <- paste0(
    "(?i)\\b(hoy|esta tarde|esta mañana|este pleno)\\b.{0,80}\\b(aprobar|",
    "aprobaremos|aprobamos)\\b|",
    "\\b(vamos a aprobar|aprobaremos)\\b.{0,60}\\bhoy\\b|\\bque (hoy )?(",
    "vamos a aprobar|aprobaremos)\\b|",
    "\\b(vamos a aprobar|aprobaremos) (esta|este|estas|estos)\\b"
)
.RE_GOBIERNO_FUTURO <- paste0(
    "(?i)cuando (\\w+ )?(gobierne|gobernemos|lleguemos al gobierno|estemos ",
    "en el gobierno)|",
    "si (gobernamos|llegamos al gobierno)|en cuanto (gobernemos|tengamos)|un ",
    "(futuro )?gobierno (del|de) "
)
.RE_PROPOSICION <- paste0(
    "(?i)\\b(presentaremos|vamos a presentar|voy a presentar|traeremos|vamos ",
    "a traer|registraremos|",
    "vamos a registrar|llevaremos|vamos a llevar)\\b.{0,80}\\b(proposición ",
    "de ley|proposiciones de ley|",
    "texto legislativo|iniciativas? legislativas?|reforma (general )?de la ",
    "ley|reforma de la|una ley|la ley|", "un proyecto de ley|una reforma)\\b"
)
.RE_TRAMITE <- paste0("(?i)\\b(enmiendas?|moción|mociones|PNL|proposición no ",
    "de ley|pregunta|interpelación|recurso|denuncia|escrito|querella)\\b")
# Código del grupo en las votaciones → nombre del grupo autor en el Congreso
.GRUPO_AUTOR <- c(
    GP = "Popular", GS = "Socialista", GSUMAR = "SUMAR", GVOX = "VOX",
    GMx = "Mixto",
    GR = "Republicano", GJxCAT = "Junts", `GV (EAJ-PNV)` = "Vasco",
    `GEH Bildu` = "Bildu"
)

.comprobar_no_gobierno <- function(x, grupo, props, plazo, hoy) {
    r <- list(estado = "indeterminada", motivo = NA_character_)
    if (grepl(.RE_VOTO_DIA, x$frase, perl = TRUE))
        r$motivo <- paste0("anuncio de voto de esa misma sesión, no una ",
            "promesa: el voto se contrasta en Contrastes")
    else if (grepl(.RE_GOBIERNO_FUTURO, x$frase, perl = TRUE))
        r$motivo <- paste0("promesa para cuando gobierne: no se puede ",
            "comprobar mientras no gobierne")
    else if (x$objeto_tipo %in% c("presupuestos", "real_decreto"))
        r$motivo <- paste0("solo el Gobierno presenta presupuestos y reales ",
            "decretos: la frase no es un compromiso propio")
    else if (grepl(.RE_PROPOSICION, x$frase, perl = TRUE) &&
        !grepl("(?i)\\benmiendas?\\b", x$frase, perl = TRUE)) {
        if (is.na(grupo)) return(list(estado = "indeterminada",
            motivo = paste0("no consta su grupo en las votaciones del ",
                "Congreso (senadores: sus proposiciones figuran como del ",
                "Senado)")))
        pg <- props[grepl(.GRUPO_AUTOR[[grupo]], props$autor, fixed = TRUE), ]
        p <- pg[pg$fecha_presentacion >= x$fecha &
            (is.na(plazo) | pg$fecha_presentacion <= plazo), ]
        p <- p[order(p$fecha_presentacion), ]
        nn <- .nombre_norma(paste(x$objeto_texto, x$frase), "ley")
        ev <- function(k, f, m) list(
            estado = "cumplida",
            motivo = sprintf("%snombre buscado: «%s» · grupo %s", m, nn$nombre,
                grupo),
            evidencia_tipo = "congreso", evidencia_id = k$num_expediente[1],
            evidencia_titulo = k$objeto[1],
            evidencia_fecha = f, evidencia_url = k$fuente_url[1]
        )
        if (!is.null(nn)) {
            k <- p[.contiene_todas(p$objeto, nn$raices), ]
            if (nrow(k)) return(ev(k, k$fecha_presentacion[1], ""))
            # «traeremos la proposición para su toma en consideración»: ya
            # registrada antes; se cumple si el Pleno la vota después
            a <- pg[pg$fecha_presentacion < x$fecha &
                .contiene_todas(pg$objeto, nn$raices), ]
            if (nrow(a)) {
                fv <- vapply(
                    regmatches(a$resultado,
                        regexec("(\\d{2})/(\\d{2})/(\\d{4})", a$resultado)),
                    function(m) if (length(m) == 4) paste(m[4], m[3], m[2],
                        sep = "-") else NA_character_, ""
                )
                d <- which(!is.na(fv) & fv >= x$fecha & fv <= plazo)
                if (length(d)) return(ev(a[d[1], ], fv[d[1]], sprintf(
                    "registrada el %s y votada en el Pleno el %s (%s) · ",
                    a$fecha_presentacion[d[1]], fv[d[1]], a$resultado[d[1]]
                )))
                return(list(estado = "indeterminada", motivo = sprintf(
                    paste0("su grupo ya había registrado «%s» el %s; la ",
                        "frase puede referirse a su debate, sin votación en ",
                        "el plazo"),
                    substr(a$objeto[1], 1, 120), a$fecha_presentacion[1]
                )))
            }
        }
        enplazo <- p[is.na(plazo) | p$fecha_presentacion <= plazo, ]
        if (isTRUE(plazo < hoy) && !nrow(enplazo))
            r <- list(estado = "vencida", motivo = sprintf(
                paste0("su grupo (%s) no registró ninguna proposición de ley ",
                    "entre %s y %s"),
                grupo, x$fecha, plazo
            ))
        else if (isTRUE(plazo < hoy))
            r$motivo <- sprintf(
                paste0("%s su grupo (%s) registró %d proposiciones de ley en ",
                    "el plazo; si alguna es la prometida lo decide una ",
                    "persona"),
                if (is.null(nn)) paste0("la ley prometida no tiene nombre ",
                    "reconocible;") else sprintf(paste0("ninguna con «%s» en ",
                        "el título;"), nn$nombre),
                grupo, nrow(enplazo)
            )
        else r <- list(estado = "pendiente",
            motivo = if (is.na(plazo)) "legislatura en curso" else sprintf(
            "plazo hasta %s", plazo))
    } else if (grepl(.RE_TRAMITE, x$frase, perl = TRUE))
        r$motivo <- paste0("trámite parlamentario (enmiendas, moción, PNL, ",
            "pregunta o recurso): aún sin fuente para comprobarlo")
    else r$motivo <- paste0("no es miembro del Gobierno y la frase no es una ",
        "iniciativa propia comprobable")
    r
}

# Calendario de legislaturas y mandatos (regla:promesas-plazo-v2).
# Plazo por defecto de una frase = fin de la legislatura EN LA QUE SE DIJO:
# primer
# real decreto de disolución de las Cortes posterior a la fecha de la frase
# (BOE).
# Si habla el Gobierno, además se corta al cambiar el presidente
# (modelo/compromisos/periodos.csv,
# el mismo calendario que R/compromisos.R). «en la próxima legislatura» = fin de
# la siguiente.
# Si la persona cambia de cargo no cambia nada: manda la fecha de la frase.
.calendario_plazos <- function(con,
    periodos = "modelo/compromisos/periodos.csv") {
    d <- DBI::dbGetQuery(con, "SELECT fecha
        FROM boe_disposicion
        WHERE rango = 'Real Decreto' AND titulo LIKE
            '%disolución del Congreso de los Diputados%'
        ORDER BY fecha")$fecha
    pe <- if (file.exists(periodos)) utils::read.csv(periodos,
        stringsAsFactors = FALSE, encoding = "UTF-8")$desde else character(0)
    list(disolucion = d, cambio_presidente = sort(pe))
}
.plazo_defecto <- function(cal, fecha, gobierno = FALSE, proxima = FALSE) {
    d <- cal$disolucion[cal$disolucion > fecha]
    if (!length(d)) return(NA_character_)
    p <- d[if (proxima && length(d) > 1) 2 else 1]
    if (gobierno && !proxima) {
        c <- cal$cambio_presidente[cal$cambio_presidente > fecha]
        if (length(c)) p <- min(p, c[1])
    }
    p
}
.RE_PROXIMA_LEG <- "(?i)\\b(en )?la (próxima|siguiente) legislatura\\b"

#' Comprobar las promesas del Gobierno con hechos oficiales
#'
#' Solo miembros del Gobierno y objetos normativos con nombre (ley de X,
#' presupuestos, real decreto de X). Sin plazo explícito, el plazo es el fin de
#' la legislatura en que se dijo la frase (primer real decreto de disolución en
#' el
#' BOE posterior a su fecha; el Gobierno, además, hasta el cambio de
#' presidente);
#' «en la próxima legislatura», el fin de la siguiente
#' (regla:promesas-plazo-v2).
#' La norma o el proyecto solo cuentan si llegan dentro del plazo. Ver la
#' cabecera del
#' fichero para los estados.
#' @param hoy Fecha de la comprobación.
#' @export
promesas_comprobar <- function(con, hoy = format(Sys.Date())) {
    q <- function(sql, ...) DBI::dbGetQuery(con, sql, ...)
    p <- q("SELECT id, fecha, frase, regla, objeto_tipo, objeto_texto, plazo,
            gobierno, hablante_id
        FROM promesa_candidata
        WHERE declaracion_id IS NULL")
    # grupo de cada hablante: el de su voto más reciente hasta la fecha de la
    # frase
    gv <- q("SELECT DISTINCT v.ente_id, substr(vt.fecha, 1, 10) AS fecha,
            v.grupo
        FROM voto v
        JOIN votacion vt ON vt.id = v.votacion_id
        WHERE v.ente_id IN (SELECT hablante_id FROM promesa_candidata WHERE
            gobierno = 0) AND v.grupo IN (%s)" |>
        sprintf(paste0("'", names(.GRUPO_AUTOR), "'", collapse = ", ")))
    grupo_de <- function(id, f) {
        g <- gv[gv$ente_id %in% id & gv$fecha <= f, ]
        if (nrow(g)) g$grupo[order(g$fecha,
            decreasing = TRUE)][1] else NA_character_
    }
    props <- q("SELECT num_expediente, objeto, autor, fecha_presentacion,
            resultado, legislatura
        FROM iniciativa_legislativa
        WHERE tipo LIKE 'Proposición de ley de Grupos%' AND fecha_presentacion
            IS NOT NULL")
    props$fuente_url <- congreso_iniciativa_url(props$num_expediente,
        props$legislatura)  # ficha pública, no el JSON de datos abiertos
    # Solo normas del Estado: las leyes autonómicas también se publican en el
    # BOE
    boe <- q("SELECT identificador, fecha, rango, titulo, url_html
        FROM boe_disposicion
        WHERE (rango IN ('Ley', 'Ley Orgánica') AND departamento =
            'JEFATURA DEL ESTADO') OR (rango IN ('Real Decreto-ley',
            'Real Decreto') AND departamento NOT LIKE 'COMUNI%' AND
            departamento NOT LIKE 'CIUDAD%')")
    ini <- q("SELECT num_expediente, objeto, fecha_presentacion, resultado,
            legislatura
        FROM iniciativa_legislativa
        WHERE tipo = 'Proyecto de ley' AND autor = 'Gobierno'")
    ini$fuente_url <- congreso_iniciativa_url(ini$num_expediente,
        ini$legislatura)  # ficha pública, no el JSON de datos abiertos
    cal <- .calendario_plazos(con)
    plazo_de <- function(x) if (!is.na(x$plazo)) x$plazo else
        .plazo_defecto(cal, x$fecha, as.logical(x$gobierno),
            grepl(.RE_PROXIMA_LEG, x$frase, perl = TRUE))
    rango <- list(
        ley = c("Ley", "Ley Orgánica"), presupuestos = c("Ley", "Ley Orgánica"),
        real_decreto = c("Real Decreto-ley", "Real Decreto")
    )
    out <- vector("list", nrow(p))
    for (i in seq_len(nrow(p))) {
        x <- p[i, ]
        r <- list(
            estado = "indeterminada", motivo = NA_character_,
            evidencia_tipo = NA_character_, evidencia_id = NA_character_,
            evidencia_titulo = NA_character_, evidencia_fecha = NA_character_,
            evidencia_url = NA_character_
        )
        nn <- if (x$objeto_tipo %in%
            names(rango)) .nombre_norma(paste(x$objeto_texto, x$frase),
                x$objeto_tipo)
        if (!x$gobierno) r <- modifyList(r, .comprobar_no_gobierno(
            x, grupo_de(x$hablante_id, x$fecha), props, plazo_de(x), hoy
        ))
        else if (!x$objeto_tipo %in%
            names(rango)) r$motivo <- sprintf(paste0("objeto «%s»: aún sin ",
                "regla de comprobación"), x$objeto_tipo)
        else if (is.null(nn)) r$motivo <- paste0("la norma no tiene un ",
            "nombre reconocible")
        else if (grepl("DIARIO DE SESIONES",
            x$frase)) r$motivo <- paste0("la frase incluye una cabecera de ",
                "página del Diario")
        else if (!.objeto_directo(x$objeto_texto)) r$motivo <- sprintf(
            "«%s» no es el objeto directo del compromiso: solo se nombra",
            nn$nombre)
        else {
            reforma <- .es_reforma(x$frase)
            # una norma nueva se busca en la cabeza del título; la reforma de
            # una
            # existente, en todo el título («por la que se modifica la Ley X»)
            tit_b <- if (reforma) boe$titulo else .cabeza_titulo(boe$titulo)
            plazo <- plazo_de(x)
            b <- boe[boe$rango %in% rango[[x$objeto_tipo]] & boe$fecha >
                x$fecha & .contiene_todas(tit_b, nn$raices), ]
            b <- b[order(b$fecha), ]
            k <- ini[!is.na(ini$fecha_presentacion) & ini$fecha_presentacion >=
                x$fecha &
                .contiene_todas(
                if (reforma) ini$objeto else .cabeza_titulo(ini$objeto),
                    nn$raices), ]
            k <- k[order(k$fecha_presentacion), ]
            # solo cuenta lo que llega dentro del plazo; lo posterior se anota
            tarde <- if (!is.na(plazo)) {
                tt <- b[b$fecha > plazo, ]
                tt[seq_len(min(1, nrow(tt))), ]
            } else b[0, ]
            if (!is.na(plazo)) {
                b <- b[b$fecha <= plazo, ]
                k <- k[k$fecha_presentacion <= plazo, ]
            }
            presentar <- grepl("present|llev|remit|traer|traere", x$regla) ||
                grepl(paste0("\\b(presentar|presentaremos|llevar|llevaremos|",
                    "remitir|remitiremos|traer|traeremos)\\b"), x$frase,
                    ignore.case = TRUE)
            ev <- function(tipo, id, tit, f, url) list(
                evidencia_tipo = tipo, evidencia_id = id,
                evidencia_titulo = tit, evidencia_fecha = f, evidencia_url = url
            )
            if (reforma && nrow(b)) r <- c(
                list(
                    estado = "indeterminada",
                    motivo = paste0("reforma de una norma existente: hay una ",
                        "norma posterior que la modifica; si es la reforma ",
                        "prometida lo decide una persona")
                ),
                ev("boe", b$identificador[1], b$titulo[1], b$fecha[1],
                    b$url_html[1])
            )
            else if (nrow(b)) r <- c(
                list(estado = "cumplida", motivo = NA_character_),
                ev("boe", b$identificador[1], b$titulo[1], b$fecha[1],
                    b$url_html[1])
            )
            else if (nrow(k) && x$objeto_tipo != "real_decreto" && !reforma)
                r <- c(
                    list(estado = if (presentar) "cumplida" else "en_curso",
                        motivo = NA_character_),
                    ev("congreso", k$num_expediente[1], k$objeto[1],
                        k$fecha_presentacion[1], k$fuente_url[1])
                )
            else if (!is.na(plazo) && plazo < hoy)
                r$estado <- "vencida"
            else r$estado <- "pendiente"
            if (r$estado == "vencida")
                r$motivo <- sprintf(
                    paste0("%s (%s) sin %s con estas palabras en el título ",
                        "en el BOE%s"),
                    if (is.na(x$plazo)) paste0("fin de la legislatura en que ",
                        "se dijo") else "plazo vencido",
                    plazo,
                    if (x$objeto_tipo ==
                        "real_decreto") "ningún real decreto" else
                            "ninguna ley",
                    if (x$objeto_tipo ==
                        "real_decreto") "" else paste0(" ni en los proyectos ",
                            "del Gobierno en el Congreso")
                )
            if (r$estado == "vencida" && nrow(tarde))
                r$motivo <- paste0(r$motivo,
                    sprintf(" · la norma «%s» llegó el %s, después del plazo",
                        substr(tarde$titulo[1], 1, 90), tarde$fecha[1]))
            r$motivo <- if (r$estado %in%
                c("cumplida", "en_curso", "vencida", "pendiente",
                    "indeterminada"))
                paste(na.omit(c(r$motivo,
                    sprintf("nombre buscado: «%s»", nn$nombre))),
                    collapse = " · ") else r$motivo
        }
        out[[i]] <- r
    }
    .transaccion(con, for (i in seq_len(nrow(p))) {
        r <- out[[i]]
        DBI::dbExecute(con, "UPDATE promesa_candidata
            SET estado = ?, motivo = ?, evidencia_tipo = ?, evidencia_id = ?,
                evidencia_titulo = ?, evidencia_fecha = ?, evidencia_url = ?,
                comprobado_en = ?
            WHERE id = ?",
            params = list(
                r$estado, r$motivo, r$evidencia_tipo, r$evidencia_id,
                r$evidencia_titulo,
                r$evidencia_fecha, r$evidencia_url, .ahora(), p$id[i]
            )
        )
    })
    res <- q(paste0("SELECT estado, COUNT(*) AS n FROM promesa_candidata ",
        "WHERE gobierno = 1 GROUP BY estado"))
    message(
        "Promesas del Gobierno: ",
        paste(res$estado, res$n, sep = " ", collapse = " · "),
        " (plazo: regla:promesas-plazo-v2)"
    )
    res0 <- q(paste0("SELECT estado, COUNT(*) AS n FROM promesa_candidata ",
        "WHERE gobierno = 0 GROUP BY estado"))
    message("Promesas de quien no es del Gobierno: ",
        paste(res0$estado, res0$n, sep = " ", collapse = " · "))
    invisible(res)
}
