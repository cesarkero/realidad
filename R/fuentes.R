# =============================================================================
# fuentes.R  —  Bibliografía única de fuentes de toda la web
#
# No cambia cómo trabaja cada pestaña: solo LEE lo que ya está archivado y lo
# reúne en una lista común, agrupada por organismo y serie.
#
#   fuentes_registro(con)   una fila por organismo × serie, con URL, archivos,
#                           cuántos con sha256, fechas cubiertas, pestañas, uso
#                           y modo (automático, puntual, solo a mano)
#   fuentes_huecos(con)     lo que falla: sin sha256, sin URL, en disco sin
#                           registro, usado sin documentar
#   fuentes_exportar(con)   web/datos/fuentes.json → web/fuentes.qmd
#
# Qué reúne:
#   - `fuente` agrupada (no fila a fila) por descubierto_via y medio, según las
#     reglas públicas de modelo/fuentes/series.csv (via = expresión regular);
#   - tablas que archivan sus propios ficheros con sha256 (sumarios del BOE,
#     columnas, obra, TESEO, RUCT, API de redes…): columna `consulta` del CSV;
#   - acervo_documento (contraste de cifras de HECHOS), indicadores.csv con su
#     regla (modelo/fuentes/indicadores_regla.csv) y organismos.csv;
#   - modelo/programas/inventario.csv y modelo/retribuciones/*.csv;
#   - los directorios de fuentes/ (columna `dirs`), para encontrar lo que se
#     usa sin estar registrado;
#   - nombres de organismo homogéneos con modelo/fuentes/alias.csv.
# Sin red, sin escrituras en la base. Mismos datos, mismo resultado.
# =============================================================================

.fu_leer <- function(ruta) {
    if (!file.exists(ruta)) return(NULL)
    utils::read.csv(ruta, stringsAsFactors = FALSE, na.strings = c("", "NA"),
        encoding = "UTF-8", check.names = FALSE)
}

.fu_q <- function(con, sql) DBI::dbGetQuery(con, sql)

# Grupos de `fuente`: intervencion:<id> e indice:<id> se pliegan en una clave.
.fu_fuente_grupos <- function(con) {
    .fu_q(con, "
        SELECT CASE WHEN f.descubierto_via LIKE 'intervencion:%' THEN
            'intervencion' WHEN f.descubierto_via LIKE 'indice:%' THEN 'indice'
            ELSE f.descubierto_via END AS via, f.medio_id, e.nombre AS medio,
            f.tipo, count(*) AS archivos, sum(f.sha256 IS NOT NULL AND f.sha256
            <> '') AS con_sha, min(substr(coalesce(f.fecha_publicacion,
            f.fecha_captura), 1, 10)) AS desde,
            max(substr(coalesce(f.fecha_publicacion, f.fecha_captura), 1, 10))
            AS hasta
        FROM fuente f
        LEFT JOIN ente e ON e.id = f.medio_id
        WHERE f.es_ejemplo = 0
        GROUP BY 1, 2, 3, 4")
}

# Directorios de fuentes/: subdirectorios de segundo nivel; y el de primer
# nivel si guarda datos sueltos (no scripts ni registros).
.fu_dirs <- function(raiz = file.path(.raiz(), "fuentes")) {
    tops <- list.dirs(raiz, recursive = FALSE, full.names = FALSE)
    out <- character(0)
    for (t in tops) {
        subs <- list.dirs(file.path(raiz, t), recursive = FALSE,
            full.names = FALSE)
        out <- c(out, if (length(subs)) file.path(t, subs))
        sueltos <- list.files(file.path(raiz, t),
            pattern = "\\.(tsv|csv|json|html?|pdf|gz|xlsx?|xml|rds|zip)$",
            ignore.case = TRUE)
        if (length(sueltos)) out <- c(out, t)
    }
    out
}

.fu_contar <- function(d, raiz = file.path(.raiz(), "fuentes")) {
    p <- file.path(raiz, d)
    subs <- list.dirs(p, recursive = FALSE)
    # nivel 1: solo sueltos
    if (d %in% list.dirs(raiz, recursive = FALSE, full.names = FALSE) &&
            length(subs))
        return(length(list.files(p,
            pattern = "\\.(tsv|csv|json|html?|pdf|gz|xlsx?|xml|rds|zip)$",
            ignore.case = TRUE)))
    fs <- list.files(p, recursive = TRUE)
    length(fs[basename(fs) != "manifiesto_sha256.json"])
}

# sha256 anotados en manifiestos JSON (cadenas de 64 hexadecimales).
.fu_manifiesto <- function(globs) {
    if (is.na(globs) || !nzchar(globs)) return(NA_integer_)
    fs <- unlist(lapply(strsplit(globs, ";")[[1]], function(g)
        Sys.glob(file.path(.raiz(), trimws(g)))))
    if (!length(fs)) return(NA_integer_)
    sum(vapply(fs, function(f) {
        x <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"),
            collapse = "\n")
        m <- regmatches(x, gregexpr("\"[0-9a-f]{64}\"", x))[[1]]
        # uno por archivo, aunque se repita el contenido
        if (basename(f) == "manifiesto_sha256.json")
            length(m) else length(unique(m))
    }, 0L))
}

.fu_host <- function(u) sub("^(https?://[^/]+).*$", "\\1", u)

.fu_fila <- function(clave, procedencia, organismo, serie, url, pestanas, uso,
        modo,
        archivos = NA, con_sha = NA, desde = NA, hasta = NA, nota = NA) {
    data.frame(clave = clave, procedencia = procedencia, organismo = organismo,
        serie = serie, url = url, archivos = as.integer(archivos),
        con_sha = as.integer(con_sha),
        desde = as.character(desde), hasta = as.character(hasta),
        pestanas = pestanas, uso = uso, modo = modo, nota = as.character(nota),
        stringsAsFactors = FALSE)
}

#' Registro único de fuentes de la web
#'
#' Una fila por organismo y serie (o documento, en el acervo de HECHOS).
#' Solo lee: la base, los CSV de `modelo/` y la lista de directorios de
#' `fuentes/`.
#'
#' @param con Conexión a la base.
#' @param modelo Carpeta de reglas públicas.
#' @return data.frame con `organismo`, `serie`, `url`, `archivos`, `con_sha`,
#'   `desde`, `hasta`, `pestanas` (separadas por «;»), `uso`, `modo`
#'   (`automatico`, `puntual`, `a_mano`, `solo_a_mano`, `sin_conector`),
#'   `procedencia` y `nota`. Atributo `aux` con lo que usa [fuentes_huecos()].
#' @export
fuentes_registro <- function(con, modelo = file.path(.raiz(), "modelo")) {
    se <- .fu_leer(file.path(modelo, "fuentes", "series.csv"))
    fg <- .fu_fuente_grupos(con)
    fg$serie_clave <- NA_character_
    canal <- .fu_q(con, "SELECT id, url FROM canal WHERE url IS NOT NULL")
    filas <- list()

    # --- 1. series.csv: `fuente` agrupada y tablas con archivo propio --------
    for (i in seq_len(nrow(se))) {
        s <- se[i, ]
        if (!is.na(s$via))
            fg$serie_clave[is.na(fg$serie_clave) &
                grepl(s$via, fg$via, perl = TRUE)] <- s$clave
        if (s$mostrar != 1) next
        if (!is.na(s$consulta)) {
            r <- tryCatch(.fu_q(con, s$consulta), error = function(e) NULL)
            if (is.null(r) || !nrow(r)) next
            if (is.null(r$organismo)) r$organismo <- s$organismo
            for (j in seq_len(nrow(r)))
                filas[[length(filas) + 1]] <- .fu_fila(s$clave, "tabla",
                    r$organismo[j], s$serie, s$url, s$pestanas,
                    s$uso, s$modo, r$archivos[j], r$con_sha[j], r$desde[j],
                    r$hasta[j], s$nota)
        } else if (!is.na(s$via)) {
            g <- fg[fg$serie_clave %in% s$clave, ]
            if (!nrow(g)) next
            if (identical(s$organismo, "{medio}")) {
                g$medio[is.na(g$medio)] <- "(sin medio)"
                for (m in sort(unique(g$medio))) {
                    gm <- g[g$medio == m, ]
                    u <- if (s$url %in% c("por_canal", NA))
                        canal$url[match(sub("^canal:", "", sort(gm$via)[1]),
                            canal$id)] else s$url
                    if (!is.na(u) && !grepl("youtube\\.com", u))
                        u <- .fu_host(u)
                    filas[[length(filas) + 1]] <- .fu_fila(s$clave, "fuente", m,
                        s$serie, u %||% NA, s$pestanas, s$uso, s$modo,
                        sum(gm$archivos), sum(gm$con_sha),
                        min(gm$desde, na.rm = TRUE),
                        max(gm$hasta, na.rm = TRUE), s$nota)
                }
            } else {
                filas[[length(filas) + 1]] <- .fu_fila(s$clave, "fuente",
                    s$organismo, s$serie, s$url, s$pestanas, s$uso, s$modo,
                    sum(g$archivos), sum(g$con_sha),
                    suppressWarnings(min(g$desde, na.rm = TRUE)),
                    suppressWarnings(max(g$hasta, na.rm = TRUE)), s$nota)
            }
        } else {   # solo en disco (o con manifiesto)
            ds <- .fu_dirs()
            ds <- ds[grepl(s$dirs, ds, perl = TRUE)]
            n <- sum(vapply(ds, .fu_contar, 0L))
            filas[[length(filas) + 1]] <- .fu_fila(s$clave, "disco",
                s$organismo, s$serie, s$url, s$pestanas, s$uso, s$modo,
                n, .fu_manifiesto(s$manifiesto), NA, NA, s$nota)
        }
    }

    # --- 2. Acervo de HECHOS: un documento por fila --------------------------
    ac <- .fu_q(con, "
        SELECT a.id, a.organismo, a.titulo, a.serie, a.url, a.pagina,
            a.tipo_fuente, a.disponible, f.sha256,
            substr(coalesce(f.fecha_publicacion, f.fecha_captura), 1, 10) AS
            fecha, coalesce(x.veredictos, 0) AS veredictos, x.por
        FROM acervo_documento a
        LEFT JOIN fuente f ON f.id = a.fuente_id
        LEFT JOIN (SELECT documento_id, count(*) AS veredictos,
            group_concat(DISTINCT contrastado_por) AS por
            FROM afirmacion WHERE documento_id IS NOT NULL
            GROUP BY documento_id) x ON x.documento_id = a.id")
    series_regla <- unique(ac$serie[!is.na(ac$por) & grepl("regla:", ac$por)])
    for (i in seq_len(nrow(ac))) {
        a <- ac[i, ]
        reglas <- if (is.na(a$por)) character(0) else strsplit(a$por, ",")[[1]]
        # una descarga anterior de una serie que ya contrasta una regla también
        # es automática
        modo <- if (any(grepl("^regla:", reglas)) ||
                (!is.na(a$serie) && a$serie %in% series_regla))
            "automatico" else "a_mano"
        uso <- sprintf("Contraste de cifras: %d veredicto%s%s", a$veredictos,
            if (a$veredictos == 1) "" else "s", if (length(reglas))
            paste0(" (", paste(reglas, collapse = ", "), ")") else "")
        filas[[length(filas) + 1]] <- .fu_fila("acervo", "acervo", a$organismo,
            a$titulo, a$url, "HECHOS", uso, modo,
            1L, as.integer(!is.na(a$sha256) && nzchar(a$sha256)), a$fecha,
            a$fecha,
            paste0(c(if (!is.na(a$serie)) paste("Serie:", a$serie),
                if (a$tipo_fuente != "oficial") paste("Fuente", a$tipo_fuente),
                if (isTRUE(a$disponible == 0))
                "El enlace original ya no responde"), collapse = ". "))
    }

    # --- 3. Indicadores del triaje de HECHOS ---------------------------------
    ind <- .fu_leer(file.path(modelo, "afirmaciones", "indicadores.csv"))
    ir <- .fu_leer(file.path(modelo, "fuentes", "indicadores_regla.csv"))
    org <- .fu_leer(file.path(modelo, "acervo", "organismos.csv"))
    usados <- .fu_q(con, "SELECT contrastado_por, count(DISTINCT documento_id)
            docs, count(*) n
        FROM afirmacion
        WHERE contrastado_por LIKE 'regla:%' AND documento_id IS NOT NULL
        GROUP BY 1")
    for (i in seq_len(nrow(ind))) {
        k <- ind[i, ]
        r <- ir[match(k$indicador, ir$indicador), ]
        regla <- r$regla
        u <- usados[match(regla, usados$contrastado_por), ]
        url <- r$url
        if (is.na(url)) for (o in seq_len(nrow(org)))
            if (grepl(org$organismo[o], k$fuente, fixed = TRUE)) {
                url <- org$url[o]
                break }
        modo <- if (is.na(r$modo)) "sin_conector" else r$modo
        uso <- if (!is.na(regla))
            sprintf("Triaje y contraste automático (%s): %d veredictos", regla,
                as.integer(if (is.na(u$n)) 0L else u$n))
        else if (modo == "solo_a_mano")
            "Triaje; contraste solo a mano" else paste0("Triaje: identifica ",
                "la frase; sin serie conectada")
        filas[[length(filas) + 1]] <- .fu_fila("indicador", "indicador",
            k$fuente, paste0("Indicador «", k$indicador, "»"),
            url, "HECHOS", uso, modo, NA, NA, NA, NA,
            paste(c(paste0("Fuente según indicadores.csv: ", k$fuente, "."),
                k$nota, r$nota)[!is.na(c(1, k$nota, r$nota))], collapse = " "))
    }

    # --- 4. Programas electorales (inventario) -------------------------------
    inv <- .fu_leer(file.path(modelo, "programas", "inventario.csv"))
    if (!is.null(inv)) {
        pe <- .fu_q(con,
            paste0("SELECT p.url_oficial, f.sha256 FROM programa_electoral p ",
                "LEFT JOIN fuente f ON f.id = p.fuente_id"))
        inv$sha <- !is.na(pe$sha256[match(inv$url_oficial, pe$url_oficial)])
        inv$archivado <- !is.na(match(inv$url_oficial, pe$url_oficial))
        for (p in sort(unique(inv$partido))) {
            x <- inv[inv$partido == p, ]
            web <- x$url_oficial[!is.na(x$url_oficial) &
                !grepl("archive\\.org", x$url_oficial)]
            falta <- table(factor(x$estado[!x$archivado],
                levels = c("no_encontrado", "bloqueado", "oficial",
                    "solo_wayback")))
            nota <- paste(c(if (falta[["no_encontrado"]])
                sprintf("%d no encontrado%s", falta[["no_encontrado"]],
                    if (falta[["no_encontrado"]] > 1) "s" else ""),
                if (falta[["bloqueado"]])
                sprintf("%d bloqueado%s por la web", falta[["bloqueado"]],
                    if (falta[["bloqueado"]] > 1) "s" else ""),
                if (any(x$archivado & x$estado == "solo_wayback"))
                sprintf("%d solo en Wayback",
                    sum(x$archivado & x$estado == "solo_wayback"))),
                collapse = "; ")
            filas[[length(filas) + 1]] <- .fu_fila("programas", "programas",
                "Partidos políticos (programas electorales)",
                sprintf("%s (%s)", p, x$siglas[1]), if (length(web))
                .fu_host(web[1]) else if (any(!is.na(x$url_wayback)))
                "https://web.archive.org" else NA, "VERDAD",
                "Promesas de cada programa y su cumplimiento", "puntual",
                sum(x$archivado), sum(x$sha),
                min(x$fecha_eleccion), max(x$fecha_eleccion), if (nzchar(nota))
                nota else NA)
        }
    }

    # --- 5. Retribuciones -----------------------------------------------------
    boe_ids <- function(u) regmatches(u, regexpr("BOE-A-[0-9]{4}-[0-9]+", u))
    ret <- list(congreso = .fu_leer(file.path(modelo, "retribuciones",
        "congreso.csv")),
        gobierno = .fu_leer(file.path(modelo, "retribuciones", "gobierno.csv")),
        gobierno_subidas = .fu_leer(file.path(modelo, "retribuciones",
            "gobierno_subidas.csv")))
    for (nm in names(ret)) {
        x <- ret[[nm]]
        if (is.null(x)) next
        uc <- if ("fuente" %in% names(x)) x$fuente else x$url
        for (u in unique(uc[!is.na(uc)])) {
            id <- boe_ids(u)
            f <- if (length(id))
                .fu_q(con,
                    sprintf(paste0("SELECT count(*) n, sum(sha256 IS NOT ",
                        "NULL) s, ",
                        "max(substr(fecha_captura,1,10)) d FROM fuente WHERE ",
                        "url_original LIKE '%%%s%%' AND descubierto_via = ",
                        "'retribuciones_gobierno'"), id))
            else .fu_q(con,
                sprintf(paste0("SELECT count(*) n, sum(sha256 IS NOT NULL) s, ",
                    "max(substr(fecha_captura,1,10)) d FROM fuente WHERE ",
                    "url_original = '%s'"),
                    gsub("'", "''", sub("#.*$", "", u))))
            organismo <- if (grepl("boe\\.es", u))
                "Boletín Oficial del Estado" else if (grepl("congreso\\.es", u))
                "Congreso de los Diputados" else .fu_host(u)
            serie <- if (nm == "gobierno_subidas")
                x$norma[match(u, x$url)] else if (length(id))
                paste("Retribuciones de altos cargos,", id)
            else "Régimen económico y ayudas de los Diputados"
            filas[[length(filas) + 1]] <- .fu_fila("retribuciones",
                "retribuciones", organismo, serie, u, "VERDAD",
                if (nm == "congreso")
                "Lo que cobra cada diputado" else paste0("Lo que cobra ",
                    "cada miembro del Gobierno"),
                "puntual", f$n, f$s %||% 0L, f$d, f$d,
                sprintf("modelo/retribuciones/%s.csv", nm))
        }
    }

    reg <- do.call(rbind, filas)
    # nombres de organismo homogéneos (modelo/fuentes/alias.csv)
    al <- .fu_leer(file.path(modelo, "fuentes", "alias.csv"))
    if (!is.null(al)) for (i in seq_len(nrow(al)))
        reg$organismo[grepl(al$patron[i], reg$organismo,
            perl = TRUE)] <- al$organismo[i]
    reg$con_sha[is.na(reg$con_sha) & reg$procedencia %in%
        c("fuente", "tabla")] <- 0L
    reg <- reg[order(reg$organismo, reg$serie), ]
    rownames(reg) <- NULL
    attr(reg, "aux") <- list(fg = fg, series = se, org = org, ac = ac,
        inv = inv)
    reg
}

#' Huecos del registro de fuentes
#'
#' @param con Conexión a la base.
#' @param reg Resultado de [fuentes_registro()] (se calcula si falta).
#' @return data.frame `tipo`, `organismo`, `serie`, `n`, `detalle`.
#' @export
fuentes_huecos <- function(con, reg = fuentes_registro(con)) {
    aux <- attr(reg, "aux")
    h <- list()
    add <- function(tipo, organismo, serie, n, detalle)
        h[[length(h) + 1]] <<- data.frame(tipo = tipo, organismo = organismo,
            serie = serie, n = as.integer(n),
            detalle = detalle, stringsAsFactors = FALSE)
    # sin sha256 (en la base)
    x <- reg[!is.na(reg$archivos) & reg$archivos > 0 & reg$procedencia !=
        "disco" & reg$con_sha < reg$archivos, ]
    for (i in seq_len(nrow(x)))
        add("sin_sha256", x$organismo[i], x$serie[i], x$archivos[i] -
            x$con_sha[i],
            sprintf("%d de %d sin sha256", x$archivos[i] - x$con_sha[i],
                x$archivos[i]))
    # en disco sin registro en la base
    # los que tienen un sha256 por archivo en su manifiesto
    # (manifiesto_sha256(), R/manifiesto_sha256.R) ya cuentan como registrados
    x <- reg[reg$procedencia == "disco" &
        (is.na(reg$con_sha) | reg$con_sha < reg$archivos), ]
    for (i in seq_len(nrow(x)))
        add("sin_registro", x$organismo[i], x$serie[i], x$archivos[i],
            if (is.na(x$con_sha[i]))
            sprintf("%d archivos en fuentes/ sin fila en la base ni sha256",
                x$archivos[i])
            else sprintf(paste0("%d archivos en fuentes/ sin fila en la base; ",
                "%d ",
                "sha256 en su manifiesto"), x$archivos[i], x$con_sha[i]))
    x <- reg[reg$procedencia == "retribuciones" & reg$archivos == 0, ]
    for (i in seq_len(nrow(x)))
        add("sin_registro", x$organismo[i], x$serie[i], 1L,
            sprintf("Citada en %s; copia en fuentes/ pero sin fila en `fuente`",
                x$nota[i]))
    # sin URL
    x <- reg[(is.na(reg$url) | !nzchar(reg$url)) &
        !(reg$procedencia == "programas" & reg$archivos == 0), ]
    for (i in seq_len(nrow(x)))
        add("sin_url", x$organismo[i], x$serie[i], NA, "Sin URL documentada")
    # indicadores sin serie conectada
    x <- reg[reg$procedencia == "indicador" & reg$modo == "sin_conector", ]
    for (i in seq_len(nrow(x)))
        add("indicador_sin_serie", x$organismo[i], x$serie[i], NA,
            paste0("El triaje lo detecta, pero no hay serie oficial ",
                   "conectada: ",
                "las cifras quedan pendientes"))
    # registro común de fuentes: cada indicador de indicadores.csv
    # y cada organismo de organismos.csv
    # apuntan a claves de series.csv; ningún indicador sin clave, ninguna clave
    # sin fila
    claves <- aux$series$clave
    ind <- .fu_leer(file.path(.raiz(), "modelo", "afirmaciones",
        "indicadores.csv"))
    if (!is.null(ind)) {
        if (is.null(ind$serie)) ind$serie <- NA_character_
        for (i in which(is.na(ind$serie) | !nzchar(ind$serie)))
            add("indicador_sin_clave", ind$fuente[i],
                paste0("Indicador «", ind$indicador[i], "»"), NA,
                paste0("indicadores.csv sin clave `serie` de ",
                        "modelo/fuentes/series.csv"))
        for (i in seq_len(nrow(ind)))
            for (k in setdiff(trimws(strsplit(if (is.na(ind$serie[i]))
                "" else ind$serie[i], ";")[[1]]), c("", claves)))
            add("clave_sin_fila", ind$fuente[i],
                paste0("Clave «", k, "» (indicador «", ind$indicador[i], "»)"),
                NA, "La clave no tiene fila en series.csv")
    }
    if (!is.null(aux$org) && !is.null(aux$org$series))
        for (i in seq_len(nrow(aux$org)))
        for (k in setdiff(trimws(strsplit(if (is.na(aux$org$series[i]))
            "" else aux$org$series[i], ";")[[1]]), c("", claves)))
        add("clave_sin_fila", aux$org$organismo[i],
            paste0("Clave «", k, "» (organismos.csv)"), NA,
            "La clave no tiene fila en series.csv")
    # descargas del acervo en fuentes/ sin fila en `fuente` (ruta_archivo)
    dac <- file.path(.raiz(), "fuentes", "ACERVO")
    if (dir.exists(dac)) {
        ar <- normalizePath(list.files(dac, recursive = TRUE,
            full.names = TRUE), mustWork = FALSE)
        reg_ar <- normalizePath(.fu_q(con,
            paste0("SELECT ruta_archivo FROM fuente WHERE ruta_archivo LIKE ",
                "'%/fuentes/ACERVO/%'"))$ruta_archivo, mustWork = FALSE)
        sin_reg <- setdiff(ar, reg_ar)
        if (length(sin_reg))
            add("descarga_sin_registrar", NA, "fuentes/ACERVO", length(sin_reg),
                paste(utils::head(basename(sin_reg), 5), collapse = ", "))
    }
    # organismos citados sin documento archivado
    if (!is.null(aux$org))
        for (o in aux$org$organismo[!aux$org$organismo %in% aux$ac$organismo])
        add("organismo_sin_documento", o,
            "Organismo citado en HECHOS (organismos.csv)", NA,
            "Ningún documento suyo en el acervo")
    # programas sin archivo
    if (!is.null(aux$inv)) {
        x <- aux$inv[!aux$inv$archivado, ]
        for (e in unique(x$estado))
            add("programa_sin_archivo",
                "Partidos políticos (programas electorales)",
                paste("Inventario:", e), sum(x$estado == e),
                paste(sprintf("%s %s", x$siglas[x$estado == e],
                    substr(x$fecha_eleccion[x$estado == e], 1, 4)),
                    collapse = ", "))
    }
    # `fuente` usada sin documentar en series.csv
    fg <- aux$fg[is.na(aux$fg$serie_clave), ]
    if (nrow(fg)) {
        ag <- stats::aggregate(archivos ~ via + tipo, fg, sum)
        for (i in seq_len(nrow(ag)))
            add("sin_documentar", NA,
                sprintf("fuente: %s (%s)", ag$via[i], ag$tipo[i]),
                ag$archivos[i],
                "Filas de `fuente` sin regla en modelo/fuentes/series.csv")
    }
    # directorios de fuentes/ que nadie documenta
    se <- aux$series
    ds <- .fu_dirs()
    patrones <- c(se$dirs[!is.na(se$dirs)], "^ACERVO/", "^PROGRAMAS/",
        "^(CONGRESO|BOE)/retribuciones$")
    sin <- ds[!vapply(ds, function(d)
        any(vapply(patrones, function(p) grepl(p, d, perl = TRUE), NA)), NA)]
    for (d in sin) { n <- .fu_contar(d)
        if (n > 0) add("sin_documentar", NA, paste0("fuentes/", d), n,
            "Directorio archivado que no documenta ninguna serie") }
    out <- do.call(rbind, h)
    out[order(out$tipo, out$organismo, out$serie), ]
}

#' Exportar la bibliografía de fuentes
#'
#' Escribe `web/datos/fuentes.json` para `web/fuentes.qmd`.
#' @param con Conexión a la base.
#' @param dir Carpeta de datos de la web.
#' @return Ruta del JSON, invisible.
#' @export
fuentes_exportar <- function(con, dir = file.path(.raiz(), "web", "datos")) {
    reg <- fuentes_registro(con)
    hu <- fuentes_huecos(con, reg)
    attr(reg, "aux") <- NULL

    resumen <- list(organismos = length(unique(reg$organismo)),
        series = nrow(reg),
        archivos = sum(reg$archivos[reg$procedencia != "disco"], na.rm = TRUE),
        con_sha = sum(reg$con_sha[reg$procedencia != "disco"], na.rm = TRUE),
        en_disco_sin_registro = sum(pmax(0,
            reg$archivos[reg$procedencia == "disco"] -
            ifelse(is.na(reg$con_sha[reg$procedencia == "disco"]), 0,
                reg$con_sha[reg$procedencia == "disco"])), na.rm = TRUE),
        huecos = as.list(table(hu$tipo)))
    out <- list(generado = .ahora(), resumen = resumen, series = reg,
        huecos = hu,
        reglas = c("modelo/fuentes/series.csv",
            "modelo/fuentes/indicadores_regla.csv",
            "modelo/afirmaciones/indicadores.csv",
            "modelo/acervo/organismos.csv",
            "modelo/programas/inventario.csv", "modelo/retribuciones/"))
    ruta <- file.path(dir, "fuentes.json")
    jsonlite::write_json(out, ruta, auto_unbox = TRUE, na = "null",
        null = "null", dataframe = "rows", pretty = FALSE)
    invisible(ruta)
}
