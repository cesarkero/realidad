# =============================================================================
# compromisos.R  —  Compromisos declarados en primera persona y su desenlace
#                   (regla:compromiso-v1; sin verificar)
#
# Para qué: compromisos públicos («vamos a presentar presupuestos», «no
# concederemos la amnistía», «no indultaremos…») frente a lo que se hizo
# después.
#
# Encaja en lo que ya hay: las frases positivas con objeto «presupuestos» salen
# de promesa_candidata (R/promesas.R); aquí se añaden las negativas y el
# desenlace por acto oficial. Reglas públicas en modelo/compromisos/:
#   actos.csv compromiso (patrón de la frase) y el acto del BOE que lo
#   contradice
#   periodos.csv presidente del Gobierno por periodo (el acto cuenta si es del
#   mismo)
#
# Desenlaces (solo uno con fuente oficial archivada; lo dudoso queda
# «sin_determinar»):
#   incumple un acto posterior del BOE contradice el compromiso en negativo, o
#   falta
#               el acto exigido pasado el plazo (presupuestos: art. 134.3 CE, 1
#               de octubre
#               del año anterior, o el año dicho)
#   cumple el acto exigido llega (ley de presupuestos en el BOE o proyecto en el
#   Congreso)
#   rectifica la propia persona anuncia después lo contrario, antes del acto
#   (dos fechas)
#   en_plazo    plazo abierto
#   sin_determinar sin acto contradictorio localizado o fuera de la cobertura de
#   los datos
# Un compromiso = varias citas de la misma persona sobre el mismo acto (y
# ciclo).
#
# API: compromiso_reglas(), compromisos_detectar(), compromisos_resolver(),
#      compromisos_calcular(), compromisos_exportar()
# Sin escritura en la base: lo derivado va a data/compromisos/*.csv (migración
# propuesta
# en notas/propuestas_verdad/PROPUESTA_compromiso.sql).
# =============================================================================

.VERSION_COMPROMISO <- "compromiso-v1"

#' Reglas de compromisos
#' @export
compromiso_reglas <- function(dir = "modelo/compromisos") {
    f <- file.path(dir, c("actos.csv", "periodos.csv"))
    leer <- function(x) utils::read.csv(x, stringsAsFactors = FALSE,
        encoding = "UTF-8", na.strings = character(0))
    ac <- leer(f[1])
    # (*UCP): \\w y las mayúsculas/minúsculas entienden los acentos
    for (cl in c("patron", "excluir",
        "exige_contexto")) ac[[cl]] <- ifelse(nzchar(ac[[cl]]),
            paste0("(*UCP)", ac[[cl]]), "")
    list(actos = ac, periodos = leer(f[2]),
        version = paste0(.VERSION_COMPROMISO, "-",
            substr(digest::digest(paste(vapply(f, function(x)
                paste(readLines(x, warn = FALSE), collapse = "\n"),
                character(1)),
                collapse = "\n"), algo = "sha256"), 1, 8)))
}

.cp_periodo <- function(fecha, per) {
    k <- findInterval(as.Date(fecha), as.Date(per$desde))
    ifelse(k == 0, NA_character_, per$presidente[pmax(k, 1)])
}

#' Detectar citas de compromiso (negativas, y las contrarias para la
#' rectificación)
#'
#' Turnos del Diario de Sesiones con hablante identificado que ejercía en el
#' Gobierno
#' (cargo en el turno, o dentro de su ventana de cargo) y turnos de La Moncloa.
#' @return data.frame de citas: acto_id, signo, hablante_id, fecha, frase,
#' origen, url, sha256…
#' @export
compromisos_detectar <- function(con, reglas = compromiso_reglas(),
        nucleos = max(1L, parallel::detectCores() - 4L)) {
    q <- function(sql, ...) DBI::dbGetQuery(con, sql, ...)
    ac <- reglas$actos[nzchar(reglas$actos$patron), ]
    previo <- paste0("(*UCP)",
        paste(sub("^\\(\\*UCP\\)", "", ac$patron), collapse = "|"))
    cargo_g <- paste0("ministr|presidente del gobierno|presidenta del ",
        "gobierno|vicepresident[ea]|portavoz del gobierno|candidato a la ",
        "presidencia")

    x <- q(
        "SELECT i.id, i.hablante_id, i.orador_literal, i.cargo, i.sesion AS
                fecha, i.pagina, i.texto, f.url_original AS url, f.sha256
            FROM intervencion i
            JOIN fuente f ON f.id = i.fuente_id
            WHERE i.texto IS NOT NULL AND i.texto_origen = 'pdf_oficial' AND
                i.sesion IS NOT NULL")
    x <- x[grepl(previo, x$texto, ignore.case = TRUE, perl = TRUE), ]
    # Turnos de ministros que el Diario rotula solo por cargo, «MINISTRO DE X
    # (Apellidos)»: el hablante se resuelve por los
    # apellidos entre paréntesis si son de una única persona de la base
    # (regla:compromiso-hablante-v1)
    sin <- is.na(x$hablante_id)
    if (any(sin)) {
        per0 <- q("SELECT id, nombre FROM ente WHERE tipo = 'persona'")
        per0$n <- .sin_tildes(per0$nombre)
        ap <- .sin_tildes(sub("^.*\\(([^)]+)\\)\\s*$", "\\1",
            x$orador_literal[sin]))
        ap[!grepl("\\(", x$orador_literal[sin])] <- NA
        cache <- list()
        x$hablante_id[sin] <- vapply(ap, function(a) {
            if (is.na(a) || nchar(a) < 5) return(NA_character_)
            if (is.null(cache[[a]])) {
                k <- which(endsWith(per0$n, paste0(" ", a)) |
                    grepl(paste0(" ", a, " "), per0$n, fixed = TRUE))
                cache[[a]] <<- if (length(k) ==
                        1) per0$id[k] else NA_character_ }
            cache[[a]] }, "")
    }
    x <- x[!is.na(x$hablante_id), ]
    x$gob <- !is.na(x$cargo) & grepl(cargo_g, x$cargo, ignore.case = TRUE)
    # ventana de cargo: del primer al último turno con cargo de Gobierno
    v <- stats::aggregate(fecha ~ hablante_id, x[x$gob, ],
        function(z) c(min(z), max(z)))
    ven <- stats::setNames(split(v$fecha, seq_len(nrow(v))), v$hablante_id)
    x$en_gob <- x$gob | (x$hablante_id %in% v$hablante_id &
        mapply(function(h, f) { w <- ven[[h]]
            !is.null(w) && f >= w[1] && f <= w[2] }, x$hablante_id, x$fecha))
    x <- x[x$en_gob, ]
    a <- data.frame(origen = "diario", ref = x$id, turno = NA_integer_,
        hablante_id = x$hablante_id, hablante_literal = x$orador_literal,
        cargo = x$cargo, fecha = x$fecha, pagina = x$pagina, texto = x$texto,
        url = x$url, sha256 = x$sha256)

    # La Moncloa: ruedas de prensa (turnos de ministros, presidente y portavoz)
    m <- q(
        "SELECT t.transcripcion_oficial_id AS tid, t.n, t.hablante, t.texto,
                o.fecha, o.url, o.sha256_html AS sha256, o.tipo AS tipo_doc
            FROM transcripcion_oficial_turno t
            JOIN transcripcion_oficial o ON o.id = t.transcripcion_oficial_id
            WHERE o.origen_id = 'lamoncloa' AND t.texto IS NOT NULL AND t.texto
                <> ''")
    porta <- tapply(m$hablante, m$tid, function(h) {
        p <- h[grepl("portavoz", h, ignore.case = TRUE) & grepl(",", h)]
        if (length(p)) p[1] else NA })
    m$hablante <- ifelse(trimws(m$hablante) == "Portavoz", porta[m$tid],
        m$hablante)
    # El turno de un ministro trae a veces pegada la siguiente pregunta de un
    # periodista («… P.- Quería preguntarle…»):
    # se corta en la primera marca «P.-» para no atribuirle palabras de quien
    # pregunta.
    m$texto <- sub("\\s+(P|PREGUNTA)\\s?\\.\\s?[-–].*$", "", m$texto,
        perl = TRUE)
    # Comparecencias del presidente: su turno viene como
    # «Presidente», «Presidente Sánchez»…
    # sin cargo completo; es el presidente del Gobierno del periodo
    # (periodos.csv) solo en las páginas de
    # «Intervenciones del presidente» (en las conjuntas el otro presidente va
    # con su apellido).
    es_pres <- function(h, t) !is.na(h) & t == "intervencion_presidente" &
        grepl(
            paste0("^(Presidente|Presidente del Gobierno|Presidente ",
                "S[aá]nchez|Pedro S[aá]nchez|Sr\\. S[aá]nchez|Se[nñ]or ",
                "S[aá]nchez)$"), trimws(h))
    m <- m[!is.na(m$hablante) & !grepl("\\(", m$hablante) &
        (grepl(.CARGO_GOBIERNO, m$hablante, ignore.case = TRUE) |
            es_pres(m$hablante, m$tipo_doc)) &
        grepl(previo, m$texto, ignore.case = TRUE, perl = TRUE), ]
    pres_lab <- es_pres(m$hablante, m$tipo_doc)
    per <- q("SELECT id, nombre FROM ente WHERE tipo = 'persona'")
    per$nombre_n <- .sin_tildes(per$nombre)
    pm <- .cp_periodo(m$fecha, reglas$periodos)
    pm_id <- vapply(pm, function(n) { if (is.na(n)) return(NA_character_)
        k <- which(endsWith(per$nombre_n, paste0(" ", .sin_tildes(n))))
        if (length(k) == 1) per$id[k] else NA_character_ }, "",
        USE.NAMES = FALSE)
    hid <- vapply(m$hablante, .moncloa_hablante, "", personas = per,
        USE.NAMES = FALSE)
    hid[pres_lab] <- pm_id[pres_lab]
    b <- data.frame(origen = "moncloa", ref = m$tid, turno = m$n,
        hablante_id = hid,
        hablante_literal = ifelse(pres_lab,
            paste0("Presidente del Gobierno, ", pm), m$hablante),
        cargo = ifelse(pres_lab, "Presidente del Gobierno",
            sub(",[^,]*$", "", m$hablante)), fecha = m$fecha,
        pagina = NA_integer_,
        texto = m$texto, url = m$url, sha256 = m$sha256)
    b <- b[!is.na(b$hablante_id), ]
    t <- rbind(a, b)

    trabajo <- function(i) {
        fr <- .frases(gsub("\\s+", " ", t$texto[i]))
        out <- list()
        for (j in seq_along(fr)) {
            f <- fr[j]
            if (grepl("[¿?]", f) || nchar(f) > 700) next
            ctx <- paste(if (j > 1) fr[j - 1] else "", f)
            for (k in seq_len(nrow(ac))) {
                if (!nzchar(ac$patron[k]) ||
                        !grepl(ac$patron[k], f, ignore.case = TRUE,
                            perl = TRUE)) next
                if (nzchar(ac$excluir[k]) &&
                        grepl(ac$excluir[k], f, ignore.case = TRUE,
                            perl = TRUE)) next
                if (nzchar(ac$exige_contexto[k]) &&
                        !grepl(ac$exige_contexto[k], ctx, ignore.case = TRUE,
                            perl = TRUE)) next
                out[[length(out) + 1]] <- data.frame(acto_id = ac$id[k],
                    signo = ac$signo[k], i = i, frase = f)
            }
        }
        if (length(out)) do.call(rbind, out)
    }
    r <- parallel::mclapply(seq_len(nrow(t)), trabajo, mc.cores = nucleos)
    r <- do.call(rbind, r)
    if (is.null(r)) return(data.frame())
    cit <- cbind(r[, c("acto_id", "signo", "frase")],
        t[r$i, setdiff(names(t), "texto")])
    cit <- cit[!duplicated(cit[,
        c("acto_id", "signo", "hablante_id", "fecha", "frase")]), ]
    rownames(cit) <- NULL
    cit
}

# Ciclo de unos presupuestos: año del presupuesto y plazo para presentarlos.
#   - plazo dicho en la propia frase («en diciembre», «este año»): el acto es
#   cualquier proyecto o ley dentro de él;
#   - año dicho («para 2024»);
#   - si no: el primero que aún no está en vigor al hablar (año de la frase si
#   su ley no estaba en el BOE; si no, el siguiente).
# Plazo = 31 de diciembre de ese año (art. 134 CE: el presupuesto ha de estar en
# vigor el 1 de enero; el plazo de presentación
# del art. 134.3 es el 1 de octubre anterior, más estricto: no se aplica para no
# ser injustos con un presupuesto tardío). Se corta en la disolución de las
# Cortes que siga a la frase (sin Cortes no hay proyecto).
.cp_pge_ciclo <- function(frase, fecha, plazo_dicho = NA_character_,
        leyes = data.frame(fecha = character(0), y = integer(0)),
        disol = character(0)) {
    a <- as.integer(substr(fecha, 1, 4))
    dis <- disol[disol > fecha][1]
    corta <- function(p, regla) if (!is.na(dis) && dis < p) list(plazo = dis,
        regla = paste0(regla, "; fin de la legislatura")) else list(plazo = p,
            regla = regla)
    if (!is.na(plazo_dicho)) { z <- corta(plazo_dicho, "plazo dicho")
        return(c(list(y = paste0("hasta ", plazo_dicho)), z)) }
    m <- regmatches(frase,
        regexpr(
            paste0("(?i)presupuestos( generales( del estado)?)? (de|para)( ",
                "el año| el ejercicio)? (20[0-9]{2})"), frase, perl = TRUE))
    if (length(m) && as.integer(sub(".*(20[0-9]{2}).*", "\\1", m)) >= a) {
        y <- as.integer(sub(".*(20[0-9]{2}).*", "\\1", m))
        reg <- "año dicho" }
    else { y <- if (a %in% leyes$y[leyes$fecha < fecha]) a + 1L else a
        reg <- "fin del ejercicio, art. 134 CE" }
    c(list(y = y), corta(sprintf("%d-12-31", y), reg))
}

#' Frases de presupuestos ya detectadas por promesas_detectar (objeto directo,
#' miembros del Gobierno)
#' @keywords internal
.cp_presupuestos_pos <- function(con, reglas) {
    d <- DBI::dbGetQuery(con,
        "SELECT p.id AS promesa_id, p.hablante_id, p.hablante_literal, p.cargo,
                p.fecha, p.frase, p.origen, p.plazo AS plazo_dicho,
                COALESCE(f.url_original, o.url) AS url, COALESCE(f.sha256,
                o.sha256_html) AS sha256, x.pagina
            FROM promesa_candidata p
            LEFT JOIN intervencion x ON x.id = p.intervencion_id
            LEFT JOIN fuente f ON f.id = x.fuente_id
            LEFT JOIN transcripcion_oficial o ON o.id = p.transcripcion_id
            WHERE p.hablante_id IS NOT NULL AND p.gobierno = 1 AND
                p.objeto_tipo = 'presupuestos' AND p.declaracion_id IS NULL AND
                p.estado <> 'indeterminada'")
    if (!nrow(d)) return(d)
    ra <- reglas$actos[reglas$actos$id == "presupuestos" & reglas$actos$signo ==
        "pos", ]
    d <- d[grepl(ra$patron, d$frase, ignore.case = TRUE, perl = TRUE) &
        !grepl(ra$excluir, d$frase, ignore.case = TRUE, perl = TRUE), ]
    if (!nrow(d)) return(d)
    data.frame(plazo_dicho = d$plazo_dicho, acto_id = "presupuestos",
        signo = "pos", frase = d$frase,
        origen = ifelse(d$origen == "moncloa", "moncloa", "diario"),
        ref = d$promesa_id, turno = NA_integer_, hablante_id = d$hablante_id,
        hablante_literal = d$hablante_literal,
        cargo = d$cargo, fecha = d$fecha, pagina = d$pagina, url = d$url,
        sha256 = d$sha256)
}

#' Resolver compromisos: agrupa citas y busca el desenlace en el BOE y el
#' Congreso
#' @export
compromisos_resolver <- function(con, cit, reglas = compromiso_reglas(),
        hoy = format(Sys.Date())) {
    q <- function(sql, ...) DBI::dbGetQuery(con, sql, ...)
    pp <- .cp_presupuestos_pos(con, reglas)
    cit$plazo_dicho <- NA_character_
    if (nrow(pp)) cit <- rbind(cit, pp[, names(cit)])
    cit <- cit[!duplicated(cit[,
        c("acto_id", "signo", "hablante_id", "fecha", "frase")]), ]
    boe <- q(
        "SELECT identificador, fecha, rango, titulo, url_html
            FROM boe_disposicion
            WHERE (rango IN ('Ley Orgánica', 'Ley') AND departamento =
                'JEFATURA DEL ESTADO') OR (rango = 'Real Decreto-ley' AND
                departamento NOT LIKE 'COMUNI%') OR (rango = 'Real Decreto' AND
                (titulo LIKE '%indulta a%' OR titulo LIKE
                '%disolución del Congreso%'))")
    sum_boe <- q("SELECT fecha, sha256 FROM boe_sumario_dia")
    sha_boe <- stats::setNames(sum_boe$sha256, sum_boe$fecha)
    ini <- q(
        "SELECT num_expediente, objeto, fecha_presentacion, fuente_url, sha256
            FROM iniciativa_legislativa
            WHERE tipo = 'Proyecto de ley' AND objeto LIKE
                '%Presupuestos Generales del Estado%'")
    ini_ref <- q(
        paste0("SELECT fuente_url, sha256, actualizado_en, COUNT(*) OVER () ",
            "AS n FROM iniciativa_legislativa WHERE tipo = 'Proyecto de ley' ",
            "ORDER BY actualizado_en DESC LIMIT 1"))
    # los datos abiertos del Congreso que tenemos empiezan con la XV legislatura
    COB_INI <- "2023-08-17"
    disol <- boe[boe$rango == "Real Decreto" &
        grepl("disolución del Congreso", boe$titulo), ]
    disol <- disol[order(disol$fecha), ]
    # disolución a menos de 11 meses de la anterior: automática (art. 99.5 CE)
    disol$auto <- c(FALSE, diff(as.Date(disol$fecha)) < 330)
    leyes_pge <- boe[boe$rango == "Ley" &
        grepl("Presupuestos Generales del Estado para el año [0-9]{4}",
            boe$titulo), ]
    leyes_pge <- data.frame(fecha = leyes_pge$fecha,
        y = as.integer(sub(".*para el año ([0-9]{4}).*", "\\1",
            leyes_pge$titulo)))
    cit$ciclo <- ""
    inn <- cit$acto_id == "norma"
    if (any(inn)) cit$ciclo[inn] <- vapply(which(inn), function(i) {
        n <- .nombre_norma(cit$frase[i], "ley")
        if (is.null(n)) "" else paste(n$raices, collapse = "+") }, "")
    cit <- cit[cit$acto_id != "norma" | nzchar(cit$ciclo), ]
    ip <- cit$acto_id == "presupuestos" & cit$signo == "pos"
    if (any(ip)) {
        cit$plazo_dicho[ip &
            is.na(cit$plazo_dicho)] <- vapply(which(ip &
                is.na(cit$plazo_dicho)),
                function(i) .plazo(cit$frase[i], cit$fecha[i])$plazo,
                NA_character_)
        ci <- lapply(which(ip),
            function(i) .cp_pge_ciclo(cit$frase[i], cit$fecha[i],
                cit$plazo_dicho[i], leyes_pge, disol$fecha))
        cit$ciclo[ip] <- vapply(ci, function(z) as.character(z$y), "")
        cit$plazo_c <- NA_character_
        cit$plazo_regla <- NA_character_
        cit$plazo_c[ip] <- vapply(ci, `[[`, "", "plazo")
        cit$plazo_regla[ip] <- vapply(ci, `[[`, "", "regla") }
    else { cit$plazo_c <- NA_character_
        cit$plazo_regla <- NA_character_ }


    clave <- paste(cit$hablante_id, cit$acto_id, cit$ciclo, sep = "|")
    comp <- list()
    citas_out <- list()
    for (k in unique(clave[cit$signo == "neg" |
        (cit$signo == "pos" & cit$acto_id == "presupuestos")])) {
        g <- cit[clave == k &
            !(cit$signo == "neg" & cit$acto_id == "presupuestos" & FALSE), ]
        h <- g$hablante_id[1]
        aid <- g$acto_id[1]
        base <- g[g$signo == if (aid == "presupuestos") "pos" else "neg", ]
        if (!nrow(base)) next
        base <- base[order(base$fecha), ]
        contrario <- cit[cit$hablante_id == h & cit$acto_id == aid &
            cit$signo != base$signo[1], ]
        f1 <- base$fecha[1]
        per1 <- .cp_periodo(f1, reglas$periodos)
        etq <- reglas$actos$etiqueta[reglas$actos$id == aid][1]
        r <- list(estado = "sin_determinar", motivo = NA_character_,
            tipo = NA_character_, fecha = NA_character_, ref = NA_character_,
            titulo = NA_character_, url = NA_character_, sha256 = NA_character_,
            plazo = NA_character_, plazo_regla = NA_character_)
        if (aid == "presupuestos") {
            pl <- base$plazo_c[1]
            dicho <- startsWith(base$plazo_regla[1], "plazo dicho")
            y <- if (dicho) NA_integer_ else as.integer(base$ciclo[1])
            # cualquier ley o proyecto de presupuestos entre la cita y el plazo
            # (el año exacto no importa: el acto es presentarlos)
            ley <- boe[boe$rango == "Ley" &
                grepl("Presupuestos Generales del Estado para el año",
                    boe$titulo, fixed = TRUE) & boe$fecha > f1 & boe$fecha <=
                pl, ]
            pro <- ini[!is.na(ini$fecha_presentacion) &
                ini$fecha_presentacion >= f1 & ini$fecha_presentacion <= pl, ]
            r$plazo <- pl
            r$plazo_regla <- base$plazo_regla[1]
            if (nrow(pro)) { pro <- pro[order(pro$fecha_presentacion), ]
                r <- modifyList(r,
                    list(estado = "cumple", tipo = "proyecto_congreso",
                        fecha = pro$fecha_presentacion[1],
                        ref = pro$num_expediente[1],
                        titulo = pro$objeto[1], url = pro$fuente_url[1],
                        sha256 = pro$sha256[1],
                        motivo = paste0("proyecto de ley de presupuestos ",
                            "presentado en el Congreso"))) }
            else if (nrow(ley)) { ley <- ley[order(ley$fecha), ]
                r <- modifyList(r,
                    list(estado = "cumple", tipo = "ley_boe",
                        fecha = ley$fecha[1], ref = ley$identificador[1],
                        titulo = ley$titulo[1], url = ley$url_html[1],
                        sha256 = unname(sha_boe[ley$fecha[1]]),
                        motivo = "ley de presupuestos publicada en el BOE")) }
            else if (pl < hoy && f1 >= COB_INI)
                r <- modifyList(r,
                    list(estado = "incumple", tipo = "ausencia", fecha = pl,
                        ref = sub(".*/", "", ini_ref$fuente_url),
                        titulo = sprintf(
                            paste0("Proyectos de ley del Congreso (%d, datos ",
                                "abiertos, descarga %s): ninguno de ",
                                "Presupuestos Generales del Estado; el BOE no ",
                                "publica ley de presupuestos posterior a la ",
                                "cita"),
                            ini_ref$n, substr(ini_ref$actualizado_en, 1, 10)),
                        url = ini_ref$fuente_url, sha256 = ini_ref$sha256,
                        motivo = sprintf(
                            paste0("sin proyecto de ley de Presupuestos ",
                                "Generales del Estado %s en el Congreso ni ",
                                "ley en el BOE al vencer el plazo (%s: %s)"),
                            if (dicho) "" else sprintf("para %d", y),
                            base$plazo_regla[1], pl)))
            else if (pl >= hoy) r <- modifyList(r,
                list(estado = "en_plazo",
                    motivo = sprintf("plazo hasta %s (%s)", pl,
                        base$plazo_regla[1])))
            else r$motivo <- paste0("plazo vencido, pero antes de la ",
                "cobertura de iniciativas del Congreso (2023-08-17): no se ",
                "puede comprobar la presentación del proyecto")
        } else {
            ra <- reglas$actos[reglas$actos$id == aid & reglas$actos$signo ==
                "neg", ]
            tit <- if (ra$acto_titulo == "@nombre") .contiene_todas(boe$titulo,
                strsplit(base$ciclo[1], "+", fixed = TRUE)[[1]]) else
                    grepl(ra$acto_titulo, boe$titulo, ignore.case = TRUE,
                        perl = TRUE)
            b <- boe[grepl(ra$acto_rango, boe$rango) & tit &
                (!nzchar(ra$acto_excluir) |
                    !grepl(ra$acto_excluir, boe$titulo, ignore.case = TRUE,
                        perl = TRUE)) & boe$fecha > f1, ]
            if (aid == "adelanto_electoral") b <- b[b$identificador %in%
                disol$identificador[!disol$auto], ]
            b <- b[!is.na(.cp_periodo(b$fecha, reglas$periodos)) &
                .cp_periodo(b$fecha, reglas$periodos) == per1, ]
            b <- b[order(b$fecha), ]
            if (nrow(b)) r <- modifyList(r,
                list(estado = "incumple", tipo = "acto_boe", fecha = b$fecha[1],
                    ref = b$identificador[1],
                    titulo = b$titulo[1], url = b$url_html[1],
                    sha256 = unname(sha_boe[b$fecha[1]]),
                    motivo = sprintf(
                        "acto posterior del BOE (%s) contradice lo dicho",
                        ra$etiqueta)))
            else r$motivo <- "sin acto del BOE que lo contradiga hasta hoy"
        }
        # rectifica: la propia persona anuncia lo contrario después de la
        # primera cita y antes del acto
        lim <- if (!is.na(r$fecha) && r$estado %in%
                c("incumple", "cumple")) r$fecha else hoy
        rc <- contrario[contrario$fecha > f1 & contrario$fecha <= lim, ]
        rc <- rc[order(rc$fecha), ]
        if (nrow(rc) && r$estado != "cumple") {
            r$estado <- "rectifica"
            r$motivo <- sprintf(
                paste0("la misma persona dice después lo contrario (%s) antes ",
                        "del acto"), rc$fecha[1])
        }
        id <- paste0("cmp_", substr(digest::digest(k, algo = "sha1"), 1, 14))
        comp[[length(comp) + 1]] <- data.frame(id = id, hablante_id = h,
            acto_id = aid, etiqueta = etq, ciclo = base$ciclo[1],
            primera_fecha = f1, ultima_fecha = base$fecha[nrow(base)],
            n_citas = nrow(base), estado = r$estado, motivo = r$motivo,
            desenlace_tipo = r$tipo, desenlace_fecha = r$fecha,
            desenlace_ref = r$ref, desenlace_titulo = r$titulo,
            desenlace_url = r$url, desenlace_sha256 = r$sha256, plazo = r$plazo,
            plazo_regla = r$plazo_regla,
            rectifica_fecha = if (nrow(rc)) rc$fecha[1] else NA_character_,
            rectifica_frase = if (nrow(rc)) rc$frase[1] else NA_character_,
            version_reglas = reglas$version,
            creado_por = paste0("regla:", .VERSION_COMPROMISO),
            creado_en = .ahora(), stringsAsFactors = FALSE)
        ci <- rbind(cbind(base, rol = "compromiso"),
            if (nrow(rc)) cbind(rc[1, names(base)], rol = "rectifica"))
        ci$compromiso_id <- id
        citas_out[[length(citas_out) + 1]] <- ci
    }
    list(compromisos = do.call(rbind, comp), citas = do.call(rbind, citas_out))
}

#' Detectar, resolver y guardar en data/compromisos/ (sin tocar la base)
#' @export
compromisos_calcular <- function(con, dir = "data/compromisos",
        hoy = format(Sys.Date())) {
    reglas <- compromiso_reglas()
    cit <- compromisos_detectar(con, reglas)
    res <- compromisos_resolver(con, cit, reglas, hoy)
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    utils::write.csv(res$compromisos, file.path(dir, "compromiso.csv"),
        row.names = FALSE, na = "")
    utils::write.csv(res$citas[,
        c("compromiso_id", "rol", "origen", "ref", "turno", "hablante_literal",
            "cargo", "fecha", "pagina", "frase", "url", "sha256")],
        file.path(dir, "compromiso_cita.csv"), row.names = FALSE, na = "")
    message("Compromisos: ", nrow(res$compromisos), " (",
        paste(names(table(res$compromisos$estado)),
            table(res$compromisos$estado), collapse = " · "), ")")
    invisible(res)
}

#' Exportar para la ficha: web/datos/compromisos/<ente>.json e indice.json
#' @export
compromisos_exportar <- function(con, dir = "web/datos/compromisos",
        csv = "data/compromisos") {
    cm <- utils::read.csv(file.path(csv, "compromiso.csv"),
        stringsAsFactors = FALSE, na.strings = "")
    ct <- utils::read.csv(file.path(csv, "compromiso_cita.csv"),
        stringsAsFactors = FALSE, na.strings = "")
    unlink(dir, recursive = TRUE)
    dir.create(dir, recursive = TRUE)
    idx <- list()
    for (h in unique(cm$hablante_id)) {
        g <- cm[cm$hablante_id == h, ]
        g <- g[order(match(g$estado,
            c("incumple", "rectifica", "cumple", "en_plazo", "sin_determinar")),
            g$primera_fecha), ]
        items <- lapply(seq_len(nrow(g)), function(i) {
            z <- g[i, ]
            cc <- ct[ct$compromiso_id == z$id, ]
            cc <- cc[order(cc$rol != "compromiso", cc$fecha), ]
            c(as.list(z[,
                c("id", "etiqueta", "ciclo", "primera_fecha", "ultima_fecha",
                    "n_citas", "estado", "motivo", "desenlace_tipo",
                    "desenlace_fecha",
                    "desenlace_ref", "desenlace_titulo", "desenlace_url",
                    "desenlace_sha256", "plazo", "plazo_regla",
                    "rectifica_fecha", "version_reglas")]),
                list(citas = cc[,
                    c("rol", "fecha", "frase", "origen", "url", "sha256",
                        "pagina")]))
        })
        n <- function(e) sum(g$estado == e)
        idx[[h]] <- list(cumple = n("cumple"), rectifica = n("rectifica"),
            incumple = n("incumple"), en_plazo = n("en_plazo"),
            sin_determinar = n("sin_determinar"))
        cb <- ct[ct$compromiso_id %in% g$id & ct$rol == "compromiso",
            c("fecha", "frase")]
        jsonlite::write_json(list(ente_id = h, compromisos = items,
            resumen = idx[[h]],
            # frases ya listadas en «promesas dichas»: la ficha las quita de ahí
            # para no contarlas dos veces
            cubre = cb,
            creado_por = "regla:compromiso-v1 (sin verificar)"),
            file.path(dir, paste0(h, ".json")), auto_unbox = TRUE, na = "null",
            null = "null", dataframe = "rows")
    }
    jsonlite::write_json(idx, file.path(dir, "indice.json"), auto_unbox = TRUE)
    message("Compromisos exportados: ", length(idx), " personas")
    invisible(idx)
}
