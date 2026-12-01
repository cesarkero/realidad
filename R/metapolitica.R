# =============================================================================
# metapolitica.R  —  Tendencias por partido y legislatura (pestaña METAPOLÍTICA)
#
# Para cada legislatura del Congreso y cada familia de partido
# (modelo/metapolitica/familias.csv), con los diputados que lo fueron en ella:
#   estudios        nivel medio de formación (1 secundaria … 5 doctorado),
#                   solo con quienes su biografía lo indica;
#   privada/política años de empleo fuera de la política entre años de cargo
#                   público o de partido, acumulados hasta el inicio de esa
#                   legislatura (suma de unos entre suma de otros), solo de
#                   quienes fechan algún empleo fuera de la política. 1 es
#                   mitad y mitad; por debajo, más política que vida fuera;
#   mujeres/hombres por el género gramatical de su biografía oficial
#                   («diputada», «licenciado»…) y, si no lo deja claro, por su
#                   nombre de pila, cuando en la base ese nombre es casi
#                   siempre de un solo género;
#   voto distinto   votos (sí, no, abstención) distintos de la mayoría de su
#                   grupo, entre los que tienen posición de grupo;
#   programa        % cumplido de lo comprobado del programa de su grupo
#                   (regla:programa-indice-v3; sin la legislatura en curso);
#   años Cortes     mediana de años de escaño (Congreso y Senado) antes de la
#                   legislatura; años autonómico: mediana entre quienes
#                   tuvieron escaño autonómico (biografía + Wikidata P39);
#   formación acum. todos los títulos (modelo/ratios/formacion_escala.csv);
#   enseñanza púb. índice 0-1 (persona_estudio de VERDAD; en preparación);
#   padres % con padre o madre en política (Wikidata P22/P25/P40);
#   edad edad media al empezar la legislatura (nacimiento oficial según
#                   el Congreso, el Senado o La Moncloa; si no, según
#                   Wikidata: QID verificado o única propuesta, solo para
#                   medias por grupo) y brecha mujeres − hombres;
#   permanencia     legislaturas como diputado hasta esa (incluida), media de
#                   las mujeres entre media de los hombres;
#   intervenciones  intervenciones en el Pleno por diputada entre
#                   intervenciones por diputado (índice de la legislatura en
#                   curso).
# Todo con reglas fijas y públicas; se exporta también cuántas personas
# entran en cada cálculo para que se vea la cobertura.
# =============================================================================

# Calendario de legislaturas del Congreso a partir de las altas de diputados:
# empieza con la primera alta y acaba el día antes de que empiece la siguiente
#' @export
legislaturas_calendario <- function(con) {
    x <- DBI::dbGetQuery(con,
        paste0("SELECT detalle, desde, hasta FROM ente_vinculo WHERE tipo = ",
                "'diputado'"))
    x$leg <- sub("^Leg\\. ([^ ]+).*$", "\\1", x$detalle)
    x <- x[x$leg %in% .LEGISLATURAS, ]
    l <- data.frame(leg = .LEGISLATURAS[.LEGISLATURAS %in% x$leg])
    l$orden <- match(l$leg, .LEGISLATURAS)
    l$inicio <- vapply(l$leg, function(g)
        min(x$desde[x$leg == g], na.rm = TRUE), "")
    l <- l[order(l$orden), ]
    sig <- c(l$inicio[-1], NA)
    l$fin <- ifelse(is.na(sig), NA_character_, format(as.Date(sig) - 1))
    l$en_curso <- is.na(sig)
    # disolución publicada en el BOE (modelo/legislaturas/disoluciones.csv): la
    # legislatura acaba ese día aunque no haya empezado la
    # siguiente
    fd <- "modelo/legislaturas/disoluciones.csv"
    if (file.exists(fd)) {
        d <- utils::read.csv(fd, stringsAsFactors = FALSE)
        i <- match(d$leg, l$leg)
        ok <- !is.na(i) & is.na(l$fin[i])
        l$fin[i[ok]] <- d$fecha[ok]
        l$en_curso[i[ok]] <- FALSE
    }
    rownames(l) <- NULL
    l
}

.familia_de <- function(formacion, fam) {
    out <- rep("Otros", length(formacion))
    for (i in rev(seq_len(nrow(fam))))
        out[grepl(fam$patron[i], formacion, perl = TRUE)] <- fam$familia[i]
    out
}

# Cortes por fecha dentro de una familia
# (modelo/metapolitica/familias_cortes.csv):
# quien, en la legislatura `leg`, fue de `familia_origen` y pasó al `grupo` en
# la
# fecha `desde` (altas de grupo del Congreso, vínculo miembro_grupo) pasa a
# `familia_destino`. Así Podemos se separa de Sumar desde el 2023-12-05 sin
# partir
# las series anteriores.
.familia_cortes <- function(familia, ente_id, leg, con,
        cortes = "modelo/metapolitica/familias_cortes.csv") {
    if (!file.exists(cortes) || !length(familia)) return(familia)
    ct <- utils::read.csv(cortes, colClasses = "character", encoding = "UTF-8")
    for (i in seq_len(nrow(ct))) {
        g <- DBI::dbGetQuery(con, "SELECT v.ente_a AS ente_id, v.detalle
            FROM ente_vinculo v
            JOIN ente e ON e.id = v.ente_b
            WHERE v.tipo = 'miembro_grupo' AND e.nombre = ? AND v.desde = ?",
            params = list(ct$grupo[i], ct$desde[i]))
        g$leg <- sub("^Leg\\. ([^ ]+).*$", "\\1", g$detalle)
        k <- !is.na(familia) & familia == ct$familia_origen[i] & !is.na(leg) &
            leg == ct$leg[i] & paste(ente_id, leg) %in% paste(g$ente_id, g$leg)
        familia[k] <- ct$familia_destino[i]
    }
    familia
}

#' Género por la biografía oficial y, en su defecto, por el nombre de pila
#'
#' 1. Se cuentan en todas las versiones de su biografía las palabras con
#'    género gramatical («diputada», «licenciado», «casada»…). Si solo hay de
#'    un género, o uno dobla al otro, decide.
#' 2. Si no, el primer nombre de pila: si en la base, entre quienes ya tienen
#'    género por su biografía, ese nombre es de un género en el 95 % o más de
#'    al menos 5 personas.
#' @return vector con nombre (ente_id): "mujer", "hombre" o NA.
#' @export
genero_inferir <- function(con, versiones) {
    fem <-
        paste0("\\b(diputada|senadora|licenciada|graduada|diplomada|doctora|",
                "profesora|abogada|funcionaria|concejala|alcaldesa|casada|",
                "soltera|divorciada|viuda|nacida|presidenta|secretaria|",
                "consejera|ministra|delegada|asesora|directora|maestra|",
                "afiliada|elegida|nombrada|jefa|coordinadora|militante ",
                "socialista)\\b")
    mas <-
        paste0("\\b(diputado|senador|licenciado|graduado|diplomado|doctor|",
                "profesor|abogado|funcionario|alcalde|casado|soltero|",
                "divorciado|viudo|nacido|secretario|consejero|ministro|",
                "delegado|asesor|director|maestro|afiliado|elegido|nombrado|",
                "jefe|coordinador)\\b")
    tr <- DBI::dbGetQuery(con,
        "SELECT ente_id, texto_literal AS texto FROM trayectoria")
    tx <- rbind(tr, versiones[!is.na(versiones$ente_id), c("ente_id", "texto")])
    cuenta <- function(p)
        tapply(lengths(regmatches(tolower(tx$texto),
            gregexpr(p, tolower(tx$texto), perl = TRUE))), tx$ente_id, sum)
    f <- cuenta(fem)
    m <- cuenta(mas)
    g <- ifelse(f > 0 & m == 0 | (f >= 2 & f >= 2 * m), "mujer",
        ifelse(m > 0 & f == 0 | (m >= 2 & m >= 2 * f), "hombre", NA_character_))
    # nombre de pila
    id <- DBI::dbGetQuery(con, "SELECT ente_id, valor
        FROM ente_identificador
        WHERE sistema IN ('congreso_diputado', 'senado_senador')")
    id <- id[!duplicated(id$ente_id), ]
    pila <- tolower(trimws(sub("\\s.*$", "",
        trimws(sub("^[^,]*,", "", id$valor)))))
    names(pila) <- id$ente_id
    todos <- unique(c(names(g), id$ente_id))
    g <- g[todos]
    names(g) <- todos
    con_g <- !is.na(g[names(pila)])
    tab <- table(pila[con_g], g[names(pila)][con_g])
    if (!"mujer" %in% colnames(tab)) tab <- cbind(tab, mujer = 0)
    if (!"hombre" %in% colnames(tab)) tab <- cbind(tab, hombre = 0)
    n <- rowSums(tab)
    prop <- tab[, "mujer"] / n
    por_nombre <- ifelse(n >= 5 & prop >= .95, "mujer",
        ifelse(n >= 5 & prop <= .05, "hombre", NA_character_))
    falta <- is.na(g) & names(g) %in% names(pila)
    g[falta] <- unname(por_nombre[pila[names(g)[falta]]])
    g
}

# --- RATIOS ampliados
# ---------------------------------------------
# Años en las Cortes y en parlamentos autonómicos, formación acumulada, índice
# de enseñanza pública y padres en política. Reglas fijas: listas públicas en
# modelo/ratios/ y el extracto local de Wikidata copiado por
# ratios_wikidata() (R/ratios_wikidata.R) en fuentes/RATIOS/ (P39 cargos, P69
# centros de estudio).

.rt_fecha <- function(x) {
    x <- sub("-00-00$", "-07-01", x)
    x <- sub("-00$", "-15", x)
    as.Date(x, format = "%Y-%m-%d")
}

# Años (fracción) de la unión de intervalos [d, h] que caen antes de `corte`
.rt_anios_antes <- function(iv, corte) {
    if (is.null(iv) || !nrow(iv)) return(0)
    d <- as.numeric(iv$d)
    h <- pmin(as.numeric(iv$h), as.numeric(corte))
    ok <- !is.na(d) & !is.na(h) & h > d
    if (!any(ok)) return(0)
    d <- d[ok]
    h <- h[ok]
    o <- order(d)
    d <- d[o]
    h <- h[o]
    tot <- 0
    a <- d[1]
    b <- h[1]
    for (i in seq_along(d)[-1]) if (d[i] <= b) b <- max(b, h[i]) else {
        tot <- tot + b - a
        a <- d[i]
        b <- h[i] }
    (tot + b - a) / 365.25
}

# Rangos de años de la biografía («2007-2011;2015-2015») a fechas: de mitad de
# año a mitad de año (2007-2011 son 4 años); un año suelto, el año entero
.rt_rangos_fechas <- function(anios) {
    vacio <- data.frame(d = as.Date(character()), h = as.Date(character()))
    anios <- as.character(anios[!is.na(anios)])
    if (!length(anios)) return(vacio)
    r <- strsplit(unlist(strsplit(anios, ";", fixed = TRUE)), "-", fixed = TRUE)
    r <- r[lengths(r) == 2]
    if (!length(r)) return(vacio)
    a <- suppressWarnings(as.integer(vapply(r, `[`, "", 1)))
    b <- suppressWarnings(as.integer(vapply(r, `[`, "", 2)))
    ok <- !is.na(a) & !is.na(b) & b >= a & a > 1900
    if (!any(ok)) return(vacio)
    a <- a[ok]
    b <- b[ok]
    data.frame(d = as.Date(ifelse(a == b, sprintf("%d-01-01", a),
        sprintf("%d-07-01", a))),
        h = as.Date(ifelse(a == b, sprintf("%d-12-31", b),
            sprintf("%d-07-01", b))))
}

# Intervalos de Wikidata (P580/P582). Sin fin: un mandato de 4 años desde el
# inicio, sin pasar de hoy. Sin inicio: no se fecha.
.rt_wd_intervalos <- function(w, hoy = Sys.Date()) {
    d <- .rt_fecha(w$desde)
    h <- .rt_fecha(w$hasta)
    sin <- is.na(h) & !is.na(d)
    h[sin] <- pmin(d[sin] + round(4 * 365.25), hoy)
    data.frame(ente_id = w$ente_id, d = d, h = h)
}

.rt_wd_leer <- function(con, dir = "fuentes/RATIOS") {
    f <- file.path(dir, c("wd_p39_p69.tsv", "wd_items.tsv"))
    if (!all(file.exists(f))) {
        message("RATIOS: falta ", dir,
            " (ratios_wikidata(), R/ratios_wikidata.R): sin Wikidata P39/P69")
        return(NULL) }
    x <- utils::read.delim(f[1], colClasses = "character", quote = "",
        na.strings = "", encoding = "UTF-8")
    qp <- .qid_personas(con)
    x$ente_id <- qp$ente_id[match(x$qid, qp$qid)]
    list(x = x[!is.na(x$ente_id), ], qp = qp,
        it = utils::read.delim(f[2], colClasses = "character", quote = "",
            na.strings = "", encoding = "UTF-8"))
}

# Escaño autonómico en una entrada de la biografía: nombra un parlamento
# (modelo/autonomias/parlamentos.csv) y no es un empleo en él, un senador
# designado ni un procurador en las Cortes franquistas
.RT_NO_ESCANO <-
    paste0("(?i)\\b(letrad|funcionari|asesor|coordinador|gerente|t[ée]cnic|",
           "gabinete|senador|consejer|personal|",
        "administrativ|ujier|director|jef[ea]|trabaj|emplead|abogad|",
        "periodista|prensa|candidat)|",
        "procurador(a|es)? en (las )?cortes(?! de castilla)")

# Formación acumulada de una persona (modelo/ratios/formacion_escala.csv).
# Se mira la fuente con más entradas de formación (Congreso, Senado o La
# Moncloa) para no contar dos veces el mismo título; cada entrada se parte en
# frases y cada frase se clasifica con las reglas de formacion.csv.
.rt_formacion_acumulada <- function(t, pel, rf, esc) {
    if (is.na(pel)) return(NA_real_)
    base <- min(pel, 4)
    fo <- t[t$ambito == "formacion", ]
    n <- c(doctorado = 0, master = 0, carrera = 0, grado = 0)
    if (nrow(fo)) {
        fu <- names(which.max(table(fo$fuente_id)))
        tx <- unlist(strsplit(fo$texto_literal[fo$fuente_id == fu],
            paste0("(?<=[.;])\\s+|\\s+y ",
                "(?=(licenciad|graduad|diplomad|doctor|m[áa]ster|ingenier))"),
            perl = TRUE))
        tx <- unique(trimws(tx[nchar(trimws(tx)) > 3]))
        for (s in tx) {
            p <- trayectoria_formacion(data.frame(texto_literal = s,
                ambito = "formacion"), rf)$peldano %||% 0
            if (p >= 5) n["doctorado"] <- n["doctorado"] + 1
            else if (p == 4) {
                k <- if (grepl(esc$patron[esc$tipo == "master"], s, perl = TRUE,
                    ignore.case = TRUE)) "master" else "carrera"
                n[k] <- n[k] + 1
                # grado (formacion-v3): cuenta aparte si la frase no dice
                # licenciatura, ingeniería o arquitectura
                if (k == "carrera" && any(esc$tipo == "grado_solo") &&
                        grepl(esc$patron[esc$tipo == "grado_solo"], s,
                            perl = TRUE, ignore.case = TRUE) &&
                        !grepl("licenciad|licenciatura|ingenier|arquitect", s,
                            perl = TRUE, ignore.case = TRUE))
                    n["grado"] <- n["grado"] + 1
            }
        }
    }
    # doctorado deducido de una plaza
    if (pel >= 5) n["doctorado"] <- max(n["doctorado"], 1)
    s <- function(k) as.numeric(esc$suma[esc$tipo == k]) *
        max(0, n[k] - as.numeric(esc$incluidos_en_base[esc$tipo == k]))
    # grado solo (formacion-v3): todas las carreras son grados, sin
    # máster ni doctorado
    if (any(esc$tipo == "grado_solo") && base >= 4 && n["grado"] > 0 &&
            n["grado"] == n["carrera"] && n["master"] == 0 && n["doctorado"] ==
            0)
        base <- as.numeric(esc$suma[esc$tipo == "grado_solo"])
    unname(base + s("doctorado") + s("master") + s("carrera"))
}

#' Índice de enseñanza pública (0-1) por persona
#'
#' Lee la historia de estudios que documenta VERDAD: tabla `persona_estudio`
#' (centro, etapa, años, titularidad, literal, fuente) y, si la fila no trae la
#' titularidad, la lista pública modelo/ratios/centros.csv (dueño: VERDAD).
#' Índice = años en centros públicos / años con titularidad conocida. Sin años
#' en la fila, los estándar de la etapa: primaria 6, secundaria o instituto 6,
#' colegio sin etapa 12 (6 si hay también instituto), universidad 5, posgrado 1.
#' La concertada cuenta como no pública: es de titularidad privada (el índice
#' mide la elección de centro, no quién lo financia).
#' Mientras no exista la tabla, devuelve NULL y la métrica sale «en
#' preparación».
#' @return data.frame ente_id, indice, anios, colegio, universidad (o NULL)
#' @keywords internal
.rt_ensenanza_publica <- function(con, centros = "modelo/ratios/centros.csv") {
    if (!DBI::dbExistsTable(con, "persona_estudio")) return(NULL)
    x <- DBI::dbGetQuery(con, "SELECT * FROM persona_estudio")
    if (!nrow(x) || !all(c("ente_id", "etapa") %in% names(x))) return(NULL)
    if (!"titularidad" %in% names(x)) x$titularidad <- NA_character_
    if (file.exists(centros)) {
        ce <- utils::read.csv(centros, colClasses = "character",
            encoding = "UTF-8")
        clave <- intersect(c("centro_qid", "qid", "centro"), names(x))[1]
        cc <- if (!is.na(clave) && clave %in% c("centro_qid", "qid"))
            "qid" else "nombre"
        if (!is.na(clave) && cc %in% names(ce) && "titularidad" %in%
                names(ce)) {
            falta <- is.na(x$titularidad) | !nzchar(x$titularidad)
            x$titularidad[falta] <- ce$titularidad[match(x[[clave]][falta],
                ce[[cc]])]
        }
    }
    x$titularidad <- tolower(.sin_tildes(x$titularidad))
    x <- x[x$titularidad %in% c("publica", "privada", "concertada"), ]
    if (!nrow(x)) return(NULL)
    x$etapa <- tolower(.sin_tildes(x$etapa))
    esc <- c("primaria", "secundaria", "bachillerato", "instituto", "colegio")
    def <- c(primaria = 6, secundaria = 6, bachillerato = 6, instituto = 6,
        colegio = 12, universidad = 5, posgrado = 1, doctorado = 3)
    a <- if ("anios" %in% names(x))
        suppressWarnings(as.numeric(x$anios)) else rep(NA_real_, nrow(x))
    a[is.na(a)] <- def[x$etapa[is.na(a)]]
    n_esc <- tapply(x$etapa %in% esc, x$ente_id, sum)
    a[x$etapa == "colegio" &
        is.na(if ("anios" %in% names(x))
            suppressWarnings(as.numeric(x$anios)) else NA) & n_esc[x$ente_id] >=
        2] <- 6
    x$a <- a
    x <- x[!is.na(x$a) & x$a > 0, ]
    p <- split(x, x$ente_id)
    data.frame(ente_id = names(p),
        indice = vapply(p, function(g) sum(g$a[g$titularidad == "publica"]) /
            sum(g$a), 0),
        anios = vapply(p, function(g) sum(g$a), 0),
        colegio = vapply(p, function(g) any(g$etapa %in% esc), NA),
        universidad = vapply(p, function(g)
            any(g$etapa %in% c("universidad", "posgrado", "doctorado")), NA),
        row.names = NULL)
}

# Cumplidas e incumplidas del programa por legislatura y partido, con la
# misma regla que programas_indice() (v3, 2026-12-01): sobre promesa_desenlace,
# solo tipos que pasan el umbral; un programa por partido y legislatura (el
# de más promesas). Devuelve clave «legislatura siglas», cumplida, incumplida.
.programa_cuentas_v3 <- function(con) {
    p <- DBI::dbGetQuery(con, "SELECT e.id programa_id, e.legislatura,
            e.siglas, COALESCE(d.desenlace, 'sin_desenlace') desenlace,
            COALESCE(d.cuenta_desenlace, 0) cuenta, COUNT(*) n
        FROM programa_promesa q
        JOIN programa_electoral e ON e.id = q.programa_id
        LEFT JOIN promesa_desenlace d ON d.promesa_origen = 'programa' AND
            d.promesa_id = q.id
        WHERE e.ambito = 'general'
        GROUP BY 1, 2, 3, 4, 5")
    tot <- stats::aggregate(n ~ programa_id + legislatura + siglas, p, sum)
    tot <- tot[order(-tot$n), ]
    tot <- tot[!duplicated(paste(tot$legislatura, tot$siglas)), ]
    p <- p[p$programa_id %in% tot$programa_id & p$cuenta == 1, ]
    p$clave <- paste(p$legislatura, p$siglas)
    cl <- unique(paste(tot$legislatura, tot$siglas))
    s <- function(d) vapply(cl, function(k) sum(p$n[p$clave == k &
        p$desenlace %in% d]), 0)
    data.frame(clave = cl, cumplida = s(c("cumplida", "parcial")),
        incumplida = s("incumplida"), stringsAsFactors = FALSE)
}


#' Exportar las métricas de METAPOLÍTICA
#' @export
metapolitica_exportar <- function(con, dir = "web/datos",
        familias = "modelo/metapolitica/familias.csv",
        formacion = "modelo/trayectoria/formacion.csv",
        biografias = "fuentes/CONGRESO/diputados",
        escala = "modelo/ratios/formacion_escala.csv",
        parlamentos_wd = "modelo/ratios/parlamentos_autonomicos.csv",
        ratios_dir = "fuentes/RATIOS") {
    # sin hablantes excluidos (regla:hablantes-excluidos-v1,
    # R/publicar_filtros.R): al salir, solo reescribe los JSON que
    # los citen
    t_excl <- Sys.time() - 1
    on.exit(.excluir_en_salida(con, dir, t_excl, recursivo = FALSE), add = TRUE)
    fam <- utils::read.csv(familias, colClasses = "character",
        encoding = "UTF-8")
    fam <- fam[order(as.integer(fam$orden)), ]
    cal <- legislaturas_calendario(con)
    # Quién fue diputado en cada legislatura y por qué formación
    mb <- DBI::dbGetQuery(con, "SELECT v.ente_a AS ente_id, v.detalle, v.desde,
            e.nombre AS formacion
        FROM ente_vinculo v
        JOIN ente e ON e.id = v.ente_b
        WHERE v.tipo = 'electo_por'")
    mb$leg <- sub("^Leg\\. ([^ ]+).*$", "\\1", mb$detalle)
    mb <- mb[mb$leg %in% cal$leg, ]
    # solo quien fue diputado en esa legislatura (los senadores también tienen
    # «electo_por»)
    dl <- DBI::dbGetQuery(con,
        paste0("SELECT ente_a AS ente_id, detalle FROM ente_vinculo WHERE ",
            "tipo = 'diputado'"))
    dl$leg <- sub("^Leg\\. ([^ ]+).*$", "\\1", dl$detalle)
    mb <- mb[paste(mb$ente_id, mb$leg) %in% paste(dl$ente_id, dl$leg), ]
    mb <- mb[order(mb$desde), ]
    mb <- mb[!duplicated(mb[, c("ente_id", "leg")]), ]
    mb$familia <- .familia_cortes(.familia_de(mb$formacion, fam), mb$ente_id,
        mb$leg, con)

    # Formación (escalón) por persona
    tra <- DBI::dbGetQuery(con,
        paste0("SELECT ente_id, fuente_id, texto_literal, ambito, anios FROM ",
            "trayectoria"))
    # un título que es una falsedad reconocida o probada (R/falsedades.R) no
    # cuenta
    if (DBI::dbExistsTable(con, "falsedad")) {
        fa <- DBI::dbGetQuery(con,
            paste0("SELECT ente_id, afirmacion FROM falsedad WHERE tema = ",
                "'titulo' AND estado IN ('reconocida', 'probada')"))
        tra <- tra[!paste(tra$ente_id, tra$texto_literal) %in%
            paste(fa$ente_id, fa$afirmacion), ]
    }
    rf <- trayectoria_reglas_formacion(formacion)
    t_p <- split(tra, tra$ente_id)
    pel <- vapply(names(t_p), function(e)
        trayectoria_formacion(t_p[[e]], rf)$peldano %||% NA_real_, 0)
    # Formación acumulada: todos los títulos
    # (modelo/ratios/formacion_escala.csv)
    esc <- utils::read.csv(escala, colClasses = "character", encoding = "UTF-8")
    fac <- vapply(names(pel), function(e)
        .rt_formacion_acumulada(t_p[[e]], pel[[e]], rf, esc), 0)

    # Años de política y de empleo por persona (biografía + años de escaño)
    dip <- DBI::dbGetQuery(con,
        paste0("SELECT ente_a AS ente_id, desde, hasta FROM ente_vinculo ",
            "WHERE tipo = 'diputado'"))
    hoy <- format(Sys.Date(), "%Y")
    dip$r <- paste0(substr(dip$desde, 1, 4), "-",
        ifelse(is.na(dip$hasta), hoy, substr(dip$hasta, 1, 4)))
    pol <- lapply(split(c(tra$anios[tra$ambito %in% c("publico", "partido")],
        dip$r),
        c(tra$ente_id[tra$ambito %in% c("publico", "partido")], dip$ente_id)),
        .anios_vector)
    pro <- lapply(split(tra$anios[tra$ambito == "profesional"],
        tra$ente_id[tra$ambito == "profesional"]), .anios_vector)

    # Género
    bv <- if (dir.exists(biografias))
        biografia_versiones(biografias) else data.frame(nombre = character(),
            texto = character())
    ids <- DBI::dbGetQuery(con,
        paste0("SELECT valor, ente_id FROM ente_identificador WHERE sistema = ",
            "'congreso_diputado'"))
    bv$ente_id <- ids$ente_id[match(bv$nombre, ids$valor)]
    gen <- genero_inferir(con, bv)

    # Voto distinto de la mayoría del grupo (por persona y legislatura)
    vo <- DBI::dbGetQuery(con, "SELECT o.ente_id, v.legislatura AS leg, o.voto,
            o.posicion_grupo
        FROM v_publico_voto o
        JOIN votacion v ON v.id = o.votacion_id")
    vo <- vo[!is.na(vo$posicion_grupo) & vo$voto != "No vota", ]
    vo$distinto <- vo$voto != vo$posicion_grupo

    # (en VERDAD solo quedan cumple / incumple / rectifica)
    hoy_d <- Sys.Date()
    wd <- .rt_wd_leer(con, ratios_dir)
    con_qid <- if (!is.null(wd)) wd$qp$ente_id else .qid_personas(con)$ente_id

    # Años en las Cortes: escaños de diputado y senador de la base (fechas
    # oficiales) y, para el Senado, también Wikidata P39 «senador de España»
    cv <- DBI::dbGetQuery(con,
        paste0("SELECT ente_a AS ente_id, desde, hasta FROM ente_vinculo ",
            "WHERE tipo IN ('diputado', 'senador')"))
    civ <- data.frame(ente_id = cv$ente_id, d = .rt_fecha(cv$desde),
        h = .rt_fecha(ifelse(is.na(cv$hasta), format(hoy_d), cv$hasta)))
    if (!is.null(wd))
        civ <- rbind(civ,
            .rt_wd_intervalos(wd$x[wd$x$prop == "P39" & wd$x$valor ==
                "Q19323171", ], hoy_d))
    civ_p <- split(civ[, c("d", "h")], civ$ente_id)

    # Años en parlamentos autonómicos: Wikidata P39 (cargos de
    # modelo/ratios/parlamentos_autonomicos.csv) y biografía oficial (entrada de
    # cargo público que nombra un parlamento de
    # modelo/autonomias/parlamentos.csv)
    pa <- utils::read.csv("modelo/autonomias/parlamentos.csv",
        colClasses = "character", encoding = "UTF-8")
    tb <- tra[tra$ambito == "publico" &
        grepl(paste(pa$patron, collapse = "|"), tra$texto_literal,
            ignore.case = TRUE, perl = TRUE) &
        !grepl(.RT_NO_ESCANO, tra$texto_literal, perl = TRUE), ]
    aiv <- do.call(rbind,
        lapply(split(tb$anios, tb$ente_id), .rt_rangos_fechas))
    aiv <- if (!is.null(aiv) && nrow(aiv))
        data.frame(ente_id = sub("\\.[0-9]+$", "", rownames(aiv)), d = aiv$d,
            h = aiv$h) else
        data.frame(ente_id = character(), d = as.Date(character()),
            h = as.Date(character()))
    aut_algun <- unique(tb$ente_id)
    aut_bio <- aut_algun
    aut_wd <- character()
    if (!is.null(wd)) {
        pq <- utils::read.csv(parlamentos_wd, colClasses = "character",
            encoding = "UTF-8")
        aw <- wd$x[wd$x$prop == "P39" & wd$x$valor %in% pq$qid, ]
        aut_wd <- unique(aw$ente_id)
        aiv <- rbind(aiv, .rt_wd_intervalos(aw, hoy_d))
        aut_algun <- union(aut_algun, aut_wd)
    }
    aiv_p <- split(aiv[, c("d", "h")], aiv$ente_id)

    # Padre o madre en política (Wikidata P22/P25, o P40 desde el progenitor).
    # Político: en la base con escaño o cargo público o de partido en su
    # biografía, o político español de Wikidata (P106, R/parentescos.R)
    padre_doc <- padre_pol <- character()
    if (DBI::dbExistsTable(con, "parentesco") &&
            DBI::dbExistsTable(con, "parentesco_item")) {
        par <- DBI::dbGetQuery(con,
            paste0("SELECT qid_origen, propiedad, qid_destino FROM parentesco ",
                "WHERE propiedad IN ('P22', 'P25', 'P40')"))
        hp <- rbind(data.frame(h = par$qid_origen[par$propiedad != "P40"],
            p = par$qid_destino[par$propiedad != "P40"]),
            data.frame(h = par$qid_destino[par$propiedad == "P40"],
                p = par$qid_origen[par$propiedad == "P40"]))
        pit <- DBI::dbGetQuery(con,
            "SELECT qid, ente_id, politico FROM parentesco_item")
        cargo <- unique(c(cv$ente_id,
            tra$ente_id[tra$ambito %in% c("publico", "partido")]))
        qp <- .qid_personas(con)
        pol_q <- unique(c(pit$qid[(!is.na(pit$ente_id) & pit$ente_id %in%
            cargo) | pit$politico %in% 1], qp$qid[qp$ente_id %in% cargo]))
        padre_doc <- qp$ente_id[qp$qid %in% hp$h]
        padre_pol <- qp$ente_id[qp$qid %in% hp$h[hp$p %in% pol_q]]
    }

    # Programa electoral de su grupo (regla:programa-indice-v3, la misma
    # cifra que programas_indice.json): cumplida = desenlace «cumplida» o
    # «parcial»; incumplida = «incumplida»; ambas solo de tipos que pasan el
    # umbral (cuenta_desenlace = 1); «vencida» y el resto, neutros
    prg <- tryCatch(.programa_atribucion(con), error = function(e) {
        message("RATIOS: programa: ", conditionMessage(e))
        NULL })
    pc <- if (!is.null(prg)) .programa_cuentas_v3(con) else NULL
    # Una promesa solo es incumplida si la legislatura de su programa terminó
    # en la legislatura en curso todo está «en plazo»
    prog_de <- function(e, g) {
        if (is.null(pc) || isTRUE(cal$en_curso[cal$leg == g])) return(NULL)
        a <- unique(prg$atrib[prg$atrib$legislatura == g &
            prg$atrib$ente_id %in% e, c("ente_id", "siglas")])
        if (!nrow(a)) return(NULL)
        k <- pc[match(paste(g, a$siglas), pc$clave), ]
        sig <- unique(a$siglas)
        ks <- pc[match(paste(g, sig), pc$clave), ]
        list(cumplidas = sum(ks$cumplida, na.rm = TRUE),
            incumplidas = sum(ks$incumplida, na.rm = TRUE),
            siglas = sig[(ks$cumplida + ks$incumplida) > 0 & !is.na(ks$clave)],
            inc_dip = sum(k$incumplida, na.rm = TRUE) / length(e),
            cum_dip = sum(k$cumplida, na.rm = TRUE) / length(e),
            atribuidos = length(unique(a$ente_id)))
    }

    # Índice de enseñanza pública (tabla persona_estudio de VERDAD; en
    # preparación si no existe)
    ens <- .rt_ensenanza_publica(con)

    # Año de nacimiento: el oficial (ficha del Congreso o del Senado, biografía
    # de La Moncloa) y, si no hay, Wikidata (QID verificado o única propuesta).
    # Solo para medias por grupo (R/fichas_oficiales.R)
    nac <- nacimiento_anio(con)
    nac <- setNames(nac$anio, nac$ente_id)
    # Legislaturas como diputado de cada persona (orden de cada una)
    dl$orden <- match(dl$leg, .LEGISLATURAS)
    legs_p <- split(dl$orden, dl$ente_id)
    # Intervenciones en el Pleno del Congreso, con su fecha
    itv <- DBI::dbGetQuery(con,
        paste0("SELECT hablante_id AS ente_id, substr(sesion, 1, 10) AS fecha ",
            "FROM intervencion WHERE organo = 'Pleno'"))
    brecha <- function(v, ge, f = mean) {
        m <- v[ge %in% "mujer" & !is.na(v)]
        h <- v[ge %in% "hombre" & !is.na(v)]
        if (length(m) >= 3 && length(h) >= 3)
            list(m = f(m), h = f(h), nm = length(m), nh = length(h)) else NULL
    }

    metricas <- function(x, g) {
        ini <- as.integer(substr(cal$inicio[cal$leg == g], 1, 4))
        e <- unique(x$ente_id)
        p <- pel[e]
        p <- p[!is.na(p)]
        # solo quienes fechan algún empleo fuera de la política: sin fechas no
        # se puede contar (las biografías rara vez fechan los empleos)
        ef <- e[vapply(e, function(i) length(pro[[i]]) > 0, NA)]
        ap <- vapply(ef, function(i) sum(pol[[i]] < ini), 0)
        ar <- vapply(ef, function(i) sum(pro[[i]] < ini), 0)
        ge <- gen[e]
        v <- vo[vo$leg == g & vo$ente_id %in% e, ]
        cal_g <- cal[cal$leg == g, ]
        ini_d <- as.Date(cal_g$inicio)
        fa <- fac[e]
        fa <- fa[!is.na(fa)]
        cy <- vapply(e, function(i) .rt_anios_antes(civ_p[[i]], ini_d), 0)
        ay <- vapply(e, function(i) .rt_anios_antes(aiv_p[[i]], ini_d), 0)
        pr <- prog_de(e, g)
        en <- if (!is.null(ens)) ens[ens$ente_id %in% e, ] else NULL
        # edad al empezar la legislatura
        ed <- ini - nac[e]
        ed[ed < 18 | ed > 100] <- NA
        be <- brecha(ed, ge)
        # legislaturas como diputado hasta esta (incluida)
        orden_g <- match(g, .LEGISLATURAS)
        nl <- vapply(e, function(i) sum(unique(legs_p[[i]]) <= orden_g), 0)
        bl <- brecha(nl, ge)
        # intervenciones en el Pleno durante esta legislatura, por persona
        en_leg <- itv$fecha >= cal_g$inicio &
            (is.na(cal_g$fin) | itv$fecha <= cal_g$fin)
        en_leg[is.na(en_leg)] <- FALSE   # intervenciones sin fecha no cuentan
        ni <- if (any(en_leg)) {
            t <- table(factor(itv$ente_id[en_leg], levels = e))
            as.numeric(t[e]) } else rep(NA_real_, length(e))
        bi <- if (any(en_leg)) brecha(ni, ge) else NULL
        list(n = length(e),
            edad = if (sum(!is.na(ed))) mean(ed, na.rm = TRUE) else NULL,
            edad_n = sum(!is.na(ed)),
            edad_brecha = if (!is.null(be)) be$m - be$h else NULL,
            edad_brecha_n = if (!is.null(be)) be$nm + be$nh else 0L,
            edad_mujeres = be$m, edad_hombres = be$h,
            permanencia = if (!is.null(bl) && bl$h > 0) bl$m / bl$h else NULL,
            permanencia_n = if (!is.null(bl)) bl$nm + bl$nh else 0L,
            legislaturas_mujeres = bl$m, legislaturas_hombres = bl$h,
            intervenciones = if (!is.null(bi) && bi$h > 0) bi$m /
            bi$h else NULL, intervenciones_n = if (!is.null(bi)) bi$nm +
            bi$nh else 0L,
            intervenciones_mujer = bi$m, intervenciones_hombre = bi$h,
            estudios = if (length(p)) mean(p) else NULL, estudios_n = length(p),
            estudios_ic = if (length(p) >= 5) mean(p) + c(-1, 1) * 1.96 *
            stats::sd(p) / sqrt(length(p)) else NULL,
            anios_politica = sum(ap), anios_privada = sum(ar),
            ratio_pp_n = length(ef),
            ratio_pp = if (sum(ap) > 0) sum(ar) / sum(ap) else NULL,
            mujeres = sum(ge == "mujer", na.rm = TRUE),
            hombres = sum(ge == "hombre", na.rm = TRUE),
            genero_nc = sum(is.na(ge)),
            ratio_mh = if (sum(ge == "hombre", na.rm = TRUE))
            sum(ge == "mujer", na.rm = TRUE) /
            sum(ge == "hombre", na.rm = TRUE) else NULL,
            votos = nrow(v), voto_distinto = if (nrow(v))
            mean(v$distinto) else NULL,
            formacion_acum = if (length(fa)) mean(fa) else NULL,
            formacion_acum_n = length(fa),
            formacion_acum_extra = if (length(fa)) mean(fa > 4) else NULL,
            anios_cortes = stats::median(cy), anios_cortes_media = mean(cy),
            anios_cortes_n = length(e), anios_cortes_nuevos = mean(cy == 0),
            anios_autonomico = if (sum(ay > 0))
            stats::median(ay[ay > 0]) else NULL,
            anios_autonomico_n = sum(ay > 0), autonomico_pct = mean(ay > 0),
            autonomico_alguna = sum(e %in% aut_algun),
            con_qid = sum(e %in% con_qid),
            programa = if (!is.null(pr) && pr$cumplidas + pr$incumplidas > 0)
            pr$cumplidas / (pr$cumplidas + pr$incumplidas) else NULL,
            programa_n = if (!is.null(pr)) pr$cumplidas +
            pr$incumplidas else 0L, programa_cumplidas = pr$cumplidas,
            programa_incumplidas = pr$incumplidas,
            programa_inc_dip = if (!is.null(pr) && pr$cumplidas +
                    pr$incumplidas > 0) pr$inc_dip else NULL,
            programa_cum_dip = if (!is.null(pr) && pr$cumplidas +
                    pr$incumplidas > 0) pr$cum_dip else NULL,
            programa_siglas = if (!is.null(pr) && length(pr$siglas))
            I(pr$siglas) else NULL,
            ensenanza_publica = if (!is.null(en) && nrow(en))
            mean(en$indice) else NULL,
            ensenanza_publica_n = if (!is.null(en)) nrow(en) else 0L,
            ensenanza_colegio_n = if (!is.null(en)) sum(en$colegio) else 0L,
            ensenanza_universidad_n = if (!is.null(en))
            sum(en$universidad) else 0L,
            padres_politicos = mean(e %in% padre_pol),
            padres_politicos_n = sum(e %in% padre_pol),
            padres_doc = sum(e %in% padre_doc), padres_n = length(e))
    }
    # ¿Difieren los grupos entre sí? Una prueba por legislatura y métrica, con
    # los grupos de al menos 5 personas (sin «Otros», que mezcla de todo):
    #   estudios: Kruskal-Wallis sobre el escalón de cada persona;
    #   mujeres/hombres: ji cuadrado (p por simulación) de género × grupo;
    #   voto distinto: Kruskal-Wallis sobre la tasa de cada persona (sus votos
    #   no son independientes entre sí, por eso no se cuentan voto a voto).
    prueba <- function(valores, grupos, tipo) {
        ok <- !is.na(valores) & grupos != "Otros"
        v <- valores[ok]
        gr <- grupos[ok]
        n <- table(gr)
        gr_ok <- names(n)[n >= 5]
        if (length(gr_ok) < 2) return(NULL)
        k <- gr %in% gr_ok
        p <- tryCatch(if (tipo == "ji2") { set.seed(2026)
            stats::chisq.test(table(gr[k], v[k]), simulate.p.value = TRUE,
                B = 4000)$p.value }
            else stats::kruskal.test(v[k], factor(gr[k]))$p.value,
            error = function(e) NA_real_)
        if (is.na(p)) return(NULL)
        list(p = p, prueba = if (tipo == "ji2")
            "ji cuadrado" else "Kruskal-Wallis", grupos = length(gr_ok),
            personas = sum(k))
    }
    # Programa: las unidades son las promesas comprobadas (cumplida / incumplida)
    # de los programas atribuidos a cada familia; Fisher (p por simulación) con
    # las familias de al menos 5 promesas comprobadas
    prueba_programa <- function(x, g) {
        t <- do.call(rbind,
            lapply(unique(x$familia[x$familia != "Otros"]), function(f) {
                pr <- prog_de(x$ente_id[x$familia == f], g)
                if (is.null(pr) || pr$cumplidas + pr$incumplidas < 5)
                    NULL else c(cumplida = pr$cumplidas,
                        incumplida = pr$incumplidas)
            }))
        if (is.null(t) || NROW(t) < 2) return(NULL)
        set.seed(2026)
        p <- tryCatch(stats::fisher.test(t, simulate.p.value = TRUE,
            B = 4000)$p.value, error = function(e) NA_real_)
        if (is.na(p))
            NULL else list(p = p, prueba = "Fisher (promesas)",
                grupos = nrow(t), personas = sum(t))
    }
    pruebas <- list()
    filas <- list()
    for (g in cal$leg) {
        x <- mb[mb$leg == g, ]
        tasa <- tapply(vo$distinto[vo$leg == g], vo$ente_id[vo$leg == g], mean)
        pruebas[[g]] <- list(
            estudios = prueba(unname(pel[x$ente_id]), x$familia, "kw"),
            edad = { ed <- as.integer(substr(cal$inicio[cal$leg == g], 1, 4)) -
                nac[x$ente_id]
                ed[ed < 18 | ed > 100] <- NA
                prueba(unname(ed), x$familia, "kw") },
            ratio_mh = prueba(unname(gen[x$ente_id]), x$familia, "ji2"),
            voto_distinto = prueba(unname(tasa[x$ente_id]), x$familia, "kw"),
            formacion_acum = prueba(unname(fac[x$ente_id]), x$familia, "kw"),
            anios_cortes = prueba(vapply(x$ente_id, function(i)
                .rt_anios_antes(civ_p[[i]], as.Date(cal$inicio[cal$leg == g])),
                0), x$familia, "kw"),
            anios_autonomico = {
                ay <- vapply(x$ente_id, function(i)
                    .rt_anios_antes(aiv_p[[i]],
                        as.Date(cal$inicio[cal$leg == g])),
                    0)
                ay[ay == 0] <- NA
                prueba(unname(ay), x$familia, "kw") },
            ensenanza_publica = if (!is.null(ens))
            prueba(ens$indice[match(x$ente_id, ens$ente_id)], x$familia,
                "kw") else NULL,
            padres_politicos = prueba(x$ente_id %in% padre_pol, x$familia,
                "ji2"),
            programa = prueba_programa(x, g))
        filas[[length(filas) + 1]] <- c(list(leg = g, familia = "Cámara"),
            metricas(x, g))
        for (f in unique(x$familia))
            filas[[length(filas) + 1]] <- c(list(leg = g, familia = f),
                metricas(x[x$familia == f, ], g))
    }
    out <- list(generado = .ahora(),
        legislaturas = cal,
        familias = rbind(fam[, c("familia", "color", "nota")],
            data.frame(familia = "Otros", color = "#9a9a9a",
                nota = "Resto de formaciones.")),
        filas = filas, pruebas = pruebas,
        cobertura = list(personas = length(unique(mb$ente_id)),
            edad = sum(!is.na(nac[unique(mb$ente_id)])),
            genero = sum(!is.na(gen[unique(mb$ente_id)])),
            estudios = sum(!is.na(pel[unique(mb$ente_id)])),
            formacion_acum = sum(!is.na(fac[unique(mb$ente_id)])),
            wikidata = sum(unique(mb$ente_id) %in% con_qid),
            autonomico = sum(unique(mb$ente_id) %in% aut_algun),
            autonomico_wd = sum(unique(mb$ente_id) %in% aut_wd),
            autonomico_bio = sum(unique(mb$ente_id) %in% aut_bio),
            autonomico_fechado = sum(unique(mb$ente_id) %in%
                unique(aiv$ente_id[!is.na(aiv$d) & !is.na(aiv$h)])),
            padres_doc = sum(unique(mb$ente_id) %in% padre_doc),
            padres_politicos = sum(unique(mb$ente_id) %in% padre_pol),
            ensenanza = if (!is.null(ens))
            sum(unique(mb$ente_id) %in% ens$ente_id) else 0L,
            ensenanza_estado = if (is.null(ens))
            "en_preparacion" else "activa"),
        ratios_wikidata = if (file.exists(file.path(ratios_dir,
            "manifiesto.json")))
        jsonlite::read_json(file.path(ratios_dir, "manifiesto.json")) else NULL)
    # para las fichas
    jsonlite::write_json(cal, file.path(dir, "legislaturas.json"),
        dataframe = "rows", na = "null")
    # familias con su regla, para colorear la línea temporal de cargos de las
    # fichas
    jsonlite::write_json(fam[, c("familia", "color", "patron")],
        file.path(dir, "familias.json"), dataframe = "rows", na = "null")
    # Cifras de la portada (2026-11-30): así no baja tertulias, cooperación
    # y parentescos enteros. Se leen de sus JSON si existen.
    .jl <- function(n) {
        r <- file.path(dir, n)
        if (file.exists(r)) tryCatch(jsonlite::fromJSON(r,
            simplifyVector = FALSE), error = function(e) NULL)
    }
    te <- .jl("tertulias.json")
    co <- .jl("cooperacion.json")
    pa <- .jl("parentescos.json")
    out$portada <- list(
        tertulias = if (!is.null(te)) list(
            contertulios = sum(vapply(te$medios,
                function(m) m$contertulios %||% 0, 0)),
            medios = length(te$medios)),
        cooperacion = if (!is.null(co) && length(co$anios) > 1) {
            g <- co$anios[[length(co$anios) - 1]]
            list(anio = g$a, aod_eur = g$aod_eur)
        },
        parentescos = if (!is.null(pa)) list(
            familias = pa$cifras$familias %||% length(pa$familias),
            politicos = pa$cifras$politicos %||% 0))
    # firmas de OPINAN con foto, para Activos (sin bajar opinion.json)
    op <- .jl("opinion.json")
    if (!is.null(op$firmas)) jsonlite::write_json(op$firmas,
        file.path(dir, "opinion_firmas.json"), auto_unbox = TRUE,
        na = "null", null = "null")
    jsonlite::write_json(out, file.path(dir, "metapolitica.json"),
        auto_unbox = TRUE, digits = 4, na = "null", null = "null",
        dataframe = "rows")
    message(sprintf(paste0("METAPOLÍTICA: %d legislaturas, %d personas ",
        "(género %d, estudios %d)"),
        nrow(cal), out$cobertura$personas, out$cobertura$genero,
        out$cobertura$estudios))
    invisible(out)
}
