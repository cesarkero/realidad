# =============================================================================
# contraste_epa.R  —  Contraste automático con la Encuesta de Población Activa
#
# Plan: notas/plan_cifras.md. Mismo esquema que contraste_series.R:
# la serie oficial se descarga y archiva en el acervo (sha256) y una regla
# pública y fija compara la cifra dicha con la publicada. Cada contraste es una
# propuesta «regla:epa-v1» hasta que una persona lo verifica.
#
#   contraste_epa()  →  tasa de paro, parados y ocupados por trimestre (INE,
#                        tablas 65219, 65218 y 65109; EPA, total nacional)
# =============================================================================

# Descarga previa con el User-Agent del proyecto, en la misma ruta que usa
# acervo_registrar(): así acervo_registrar() no vuelve a descargar.
.acervo_bajar <- function(url, organismo, ext, dir = "fuentes/ACERVO",
    pausa = 3) {
    d <- file.path(dir, gsub("[^A-Za-z0-9]+", "_", organismo))
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
    ruta <- file.path(d, paste0(digest::digest(url, algo = "md5"), ".", ext))
    if (!file.exists(ruta)) {
        Sys.sleep(pausa)
        httr2::request(sub("#.*$", "", url)) |>
            httr2::req_user_agent(.UA_PROYECTO) |>
            httr2::req_timeout(300) |>
            httr2::req_retry(max_tries = 3) |>
            httr2::req_perform(path = ruta)
    }
    ruta
}

# Trimestre que la frase nombra («tercer trimestre», «entre julio y
# septiembre», «verano») o, si no nombra ninguno, el último publicado antes de
# la emisión. El INE publica la EPA a finales del mes siguiente al trimestre
# (abril, julio, octubre, enero). Del último trimestre se sabe el día exacto
# (`ultima`, de los metadatos del INE; el día de publicación ya cuenta, pues
# sale a las 9:00); de los anteriores, un trimestre cuenta como publicado desde
# el día 1 del mes siguiente al de publicación, y entre el 20 y el fin del mes
# de
# publicación, sin trimestre nombrado, no se sabe cuál es: NA. Un trimestre
# nombrado que aún no se había publicado (y sin año dicho) también da NA.
.trimestre_de <- function(x, emision, ultima) {
    e <- as.Date(emision)
    y <- as.integer(format(e, "%Y"))
    pub <- function(yy, q) {
        t <- sprintf("%dT%d", yy, q)
        if (t == ultima$periodo) return(ultima$fecha)
        as.Date(sprintf("%d-%02d-01", if (q == 4) yy + 1 else yy,
            c(5, 8, 11, 2)[q]))
    }
    q <- if (grepl("\\bprimer trimestre\\b|entre enero y marzo",
        x)) 1L else if (grepl("\\bsegundo trimestre\\b|entre abril y junio",
            x)) 2L else if (grepl(paste0("\\btercer trimestre\\b|entre julio ",
                "y septiembre|\\bverano\\b"),
                x)) 3L else if (grepl(paste0("\\bcuarto trimestre\\b|entre ",
                    "octubre y diciembre"), x)) 4L else NA_integer_
    if (!is.na(q)) {
        a <- regmatches(x,
            regexpr("trimestre del? (a[ñn]o )?\\K(19|20)\\d{2}", x,
                perl = TRUE))
        if (length(a)) return(sprintf("%sT%d", a, q))
        yy <- if (q == 4 && as.integer(format(e, "%m")) <= 3) y - 1L else y
        return(if (pub(yy, q) <= e) sprintf("%dT%d", yy, q) else NA_character_)
    }
    tr <- unlist(lapply(c(y, y - 1L, y - 2L),
        function(yy) sprintf("%dT%d", yy, 4:1)))
    for (t in tr) {
        yy <- as.integer(substr(t, 1, 4))
        qq <- as.integer(substr(t, 6, 6))
        if (pub(yy, qq) <= e) return(t)
        # en la ventana de publicación de un trimestre del que no se sabe el día
        # exacto
        if (t != ultima$periodo && e >= pub(yy, qq) - 12) return(NA_character_)
    }
    NA_character_
}

.trim_prev <- function(t) {
    y <- as.integer(substr(t, 1, 4))
    q <- as.integer(substr(t, 6, 6))
    if (q == 1) sprintf("%dT4", y - 1L) else sprintf("%dT%d", y, q - 1L)
}

#' Contrastar los datos de la EPA con las tablas del INE
#'
#' Descarga y archiva tres tablas de la Encuesta de Población Activa del INE
#' (total nacional, ambos sexos, todas las edades): tasa de paro (65219),
#' parados (65218) y ocupados (65109), en miles. robots.txt de ine.es lo
#' permite.
#'
#' Frases: datos pendientes que hablan de la EPA («EPA», «encuesta de población
#' activa», «tasa de paro», o «trimestre» con paro, parados, ocupados o
#' empleo), en cualquier grupo del triaje, y también los que el triaje dejó como
#' «sin indicador oficial reconocible» o «sin magnitud» (el triaje no los
#' reconoce como EPA, pero lo son). Quedan fuera las comunidades y ciudades,
#' los subgrupos (jóvenes, mujeres, extranjeros, sector público o privado…),
#' otros países, las hipótesis y las previsiones.
#'
#' Qué se compara (trimestre: el que nombra la frase o el último publicado):
#'   - tasa de paro: «al 10,2 %» (±0,05 puntos, o el valor truncado), «al 10 %»
#'     o «ronda el 10 %» (±0,5), «supera / por encima del 10 %» (mayor),
#'     «por debajo / bajó del 10 %» (menor);
#'   - variación de la tasa: «sube tres décimas», «aumenta un 0,3 hasta…»
#'     (±0,05 y el mismo signo);
#'   - variación trimestral de parados («el paro sube en 95.900 personas») y
#'     de ocupados («se crearon 73.600 empleos»): ±2 %, o ±10 % con «casi»,
#'     «unos», «más de»…; la relativa de parados («un 3,8 % más que en el
#'     trimestre anterior»), ±0,1 puntos;
#'   - totales de ocupados («22,85 millones de ocupados») y parados: redondeado
#'     o truncado a la última cifra que se dice (con «casi», una unidad más).
#' Cada cifra con «%» o de 1.000 o más de la frase debe quedar comparada; si
#' queda alguna sin comparar, la frase sigue pendiente. Coincide si todo
#' cuadra; si alguna no, no coincide.
#' @export
contraste_epa <- function(con, autor = "regla:epa-v1", aplicar = TRUE) {
    hoy <- format(Sys.Date())
    tabla <- c(tasa = "65219", parados = "65218", ocupados = "65109")
    titulo <- c(
        tasa = "EPA: tasas de paro por sexo y grupo de edad",
        parados = "EPA: parados por sexo y grupo de edad (miles)",
        ocupados = "EPA: ocupados por sexo y grupo de edad (miles)"
    )
    doc <- character()
    s <- list()
    for (k in names(tabla)) {
        url <- sprintf(paste0("https:",
            "//www.ine.es/jaxiT3/files/t/es/csv_bdsc/%s.csv#%s"), tabla[[k]],
            hoy)
        .acervo_bajar(url, "INE", "csv")
        doc[[k]] <- acervo_registrar(con, "INE", url,
            sprintf("%s (tabla %s, descargada el %s)", titulo[[k]], tabla[[k]],
                hoy),
            serie = "Encuesta de Población Activa", ext = "csv",
            pagina = sprintf("https://www.ine.es/jaxiT3/Tabla.htm?t=%s",
                tabla[[k]])
        )
        ruta <- DBI::dbGetQuery(con,
            paste0("SELECT f.ruta_archivo FROM acervo_documento d JOIN ",
                "fuente f ON f.id = d.fuente_id WHERE d.id = ?"),
            params = list(doc[[k]]))$ruta_archivo
        t <- utils::read.csv2(ruta, encoding = "UTF-8",
            stringsAsFactors = FALSE, check.names = FALSE,
            colClasses = "character")
        names(t)[1:2] <- c("edad", "sexo")
        names(t)[ncol(t) - 1:0] <- c("periodo", "valor")
        t <- t[t$edad == "Total" & t$sexo == "Ambos sexos" &
            (if ("Unidad" %in% names(t)) t$Unidad ==
                "Valor absoluto" else TRUE), ]
        v <- as.numeric(sub(",", ".", gsub("\\.", "", t$valor)))
        s[[k]] <- stats::setNames(if (k == "tasa") v else v * 1000, t$periodo)
    }
    s <- lapply(s, function(x) x[!is.na(x)])
    # día en que se publicó el último trimestre: metadatos de la tabla en la API
    # del INE (servicios.ine.es, sin robots.txt)
    ultima <- list(periodo = max(names(s$tasa)), fecha = NA)
    meta <- tryCatch(
        {
            Sys.sleep(3)
            httr2::request(paste0("https:",
                "//servicios.ine.es/wstempus/js/ES/TABLAS_OPERACION/EPA")) |>
                httr2::req_user_agent(.UA_PROYECTO) |>
                httr2::req_timeout(120) |>
                httr2::req_perform() |>
                httr2::resp_body_json(simplifyVector = TRUE)
        },
        error = function(e) NULL
    )
    # Ultima_Modificacion: milisegundos (antes) o texto «Tue Oct 27 09:00:00 CET
    # 2026» (desde 2026-11, independiente del idioma)
    if (!is.null(meta)) {
        um <- meta$Ultima_Modificacion[meta$Id ==
            as.integer(tabla[["tasa"]])][1]
        ultima$fecha <- if (is.numeric(um)) as.Date(as.POSIXct(um / 1000,
            origin = "1970-01-01", tz = "Europe/Madrid"),
            tz = "Europe/Madrid") else {
            # perl = TRUE: sin él, [\\d:] no casa en TRE y se caía siempre al
            # respaldo
            m <- regmatches(um,
                regexec(paste0("^\\w+\\s+(\\w{3})\\s+(\\d{1,2})\\s+[\\d:",
                    "]+\\s+\\S+\\s+(\\d{4})$"), trimws(um), perl = TRUE))[[1]]
            mes <- match(tolower(m[2]),
                c("jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sep",
                    "oct", "nov", "dec"))
            if (length(m) == 4 &&
                !is.na(mes)) as.Date(sprintf("%s-%02d-%02d", m[4], mes,
                    as.integer(m[3]))) else as.Date(NA)
        }
    }
    # sin metadatos (2026-12-01): no se adivina el día de publicación; con la
    # fecha por defecto, las frases dichas el día de la publicación se juzgaban
    # con el trimestre anterior («no coincide» falsos). Se deja todo como
    # estaba hasta la siguiente pasada.
    if (!length(ultima$fecha) || is.na(ultima$fecha)) {
        message("EPA: sin metadatos del INE (día de publicación); no se ",
            "recalcula")
        return(invisible(NULL))
    }
    if (FALSE) {
        yy <- as.integer(substr(ultima$periodo, 1, 4))
        q <- as.integer(substr(ultima$periodo, 6, 6))
        ultima$fecha <- as.Date(sprintf("%d-%02d-01", if (q == 4) yy +
            1 else yy, c(5, 8, 11, 2)[q]))
    }
    if (aplicar) DBI::dbExecute(con, "UPDATE afirmacion
        SET estado = 'pendiente', documento_id = NULL, nota_contraste = NULL,
            contrastado_por = NULL
        WHERE contrastado_por = ? AND verificado_por IS NULL",
        params = list(autor))
    a <- DBI::dbGetQuery(con, "
        SELECT a.id, a.literal, substr(p.publicado_en, 1, 10) AS emision
        FROM afirmacion a
        LEFT JOIN transcripcion tr ON tr.id = substr(a.origen_id, 1,
            instr(a.origen_id, '#') - 1)
        LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id
        WHERE a.tipo = 'dato' AND a.origen_tipo != 'comentario_yt' AND
            a.verificado_por IS NULL AND ((a.estado = 'pendiente' AND
            a.contrastado_por IS NULL) OR (a.contrastado_por =
            'regla:triaje-v1' AND (a.nota_contraste LIKE
            '%ningún indicador oficial%' OR a.nota_contraste LIKE
            '%sin unidad ni porcentaje%')))")
    a <- a[!duplicated(a$id), ]
    i <- function(p, x) grepl(p, x, ignore.case = TRUE, perl = TRUE)
    a <- a[i(paste0("\\b(epa|encuesta de poblaci[óo]n activa|tasa de (paro|",
        "desempleo))\\b"), a$literal) |
        (i("\\btrimestre\\b", a$literal) &
            i(paste0("\\b(paro|desempleo|desemplead[oa]s|parad[oa]s|",
                "ocupad[oa]s|ocupaci[óo]n|empleos?)\\b"), a$literal)), ]
    fuera <- paste0(
        "\\b(comunidad|regi[óo]n|provincia|auton[óo]mic|andaluc|catalu|",
        "madrid|valencia|galicia|euskadi|pa[íi]s vasco|canarias|baleares|",
        "castilla|arag[óo]n|asturias|murcia|extremadura|navarra|cantabria|",
        "rioja|ceuta|melilla|ciudad|municipio|barcelona|sevilla",
        "|juvenil|j[óo]venes|menores de|generaci[óo]n|mujeres|hombres|",
        "extranjer|inmigrant|larga duraci[óo]n|p[úu]blico|privado|hogares|",
        "fijos discontinuos|sector|servicios|industria|construcci[óo]n|",
        "agricultura",
        "|zona euro|eurozona|europa|ue|alemania|francia|italia|portugal|",
        "estados unidos|reino unido|grecia|ocde|eurostat",
        "|ser[íi]a|rondar[íi]a|podr[íi]a|prev[ée]|previsi|estima|espera|si ",
        "los|si se|ser[áa]|llegar[áa]|bajar[áa]|subir[áa]|cerrar[áa]|",
        "objetivo|(?<!esta )(?<!de esta )ma[ñn]ana|pr[óo]xim|muestra|efectivo)"
    )
    N <- "(\\d{1,3}(?:\\.\\d{3})+|\\d+(?:,\\d+)?)(?:\\s*(millones|mil)\\b)?"
    AP <- paste0("(?:(casi|unos|unas|cerca de|alrededor de|m[áa]s de|en ",
        "torno a|rozando|aproximadamente|pr[áa]cticamente)\\s+)?")
    num <- function(n, mult = "") {
        v <- as.numeric(sub(",", ".", gsub("\\.", "", n)))
        v * switch(mult, millones = 1e6, mil = 1e3, 1)
    }
    decimas <- c(una = 1, un = 1, dos = 2, tres = 3, cuatro = 4, cinco = 5,
        seis = 6, siete = 7, ocho = 8, nueve = 9)
    fmt <- function(v, d = 0) format(round(v, d), big.mark = ".",
        decimal.mark = ",", nsmall = d, trim = TRUE, scientific = FALSE)
    # una afirmación de la frase: regex (con el número en el grupo «n» y el
    # multiplicador en «m»), qué serie y cómo se compara
    claims <- list(
        rel_parados = paste0("(?:desemplead|parad|paro)(?:[^.]|\\.(?=\\d)){0,",
            "80}?un\\s+(?<n>\\d+(?:,\\d+)?)\\s*(?:%|por ciento)\\s+m[áa]s ",
            "que (?:en )?el trimestre anterior"),
        dif_tasa = paste0("(?:tasa de (?:paro|desempleo)|el paro)\\s+(?:",
            "\\w+\\s+){0,2}?(?<verbo>sub|baj|aument|ca[eyí]|repunt|crec|",
            "descend)\\w*\\s+(?:en\\s+)?(?:un\\s+)?(?<n>una|dos|tres|cuatro|",
            "cinco|seis|siete|ocho|nueve|0,\\d)\\s*(?:d[ée]cimas?|puntos?)?(",
            "?=\\s+(?:y|hasta|al|a)\\b|\\s*d[ée]cimas?)"),
        dif_parados = paste0(paste0("(?:\\bparo\\b|desempleo|parad[oa]s|",
            "desemplead[oa]s)[^.\\d]{0,60}?(?<verbo>sub|crec|aument|",
            "increment|dispar|repunt|baj|ca[eíy]|descend|redu)\\w*[^.\\d%]{0,",
            "25}?"), AP,
            paste0("(?<n>\\d{1,3}(?:\\.\\d{3})+)(?:\\s*(?<m>mil)\\b)?(?:\\s+(",
                "?:personas|parad[oa]s|desemplead[oa]s))?(?!\\s*(?:%|por ",
                "ciento|millones))")),
        dif_parados2 = paste0(AP,
            paste0("(?<n>\\d{1,3}(?:\\.\\d{3})+)(?:\\s+casi\\s+\\d{1,3}(?:",
                "\\.\\d{3})+)?\\s+(?:nuevos\\s+)?(?:parad[oa]s|",
                "desemplead[oa]s)(?:\\s+m[áa]s)?(?<=nuevos parados|nuevas ",
                "paradas|nuevos desempleados|m[áa]s)")),
        dif_ocupados = paste0(paste0("(?:(?:se\\s+)?(?:crearon|cre[óo]|han ",
            "creado|ha creado|crea|suma|sum[óo]|gan[óo]|hay)\\s+|deja\\s+)"),
            AP,
            paste0("(?<n>\\d{1,3}(?:\\.\\d{3})+)(?:\\s*(?<m>mil)\\b)?\\s+(?:",
                "nuevos\\s+)?(?:empleos|puestos de trabajo|ocupados)")),
        dif_ocupados2 = paste0(AP,
            paste0("(?<n>\\d{1,3}(?:\\.\\d{3})+)\\s+(?:empleos|ocupados|",
                "puestos de trabajo)\\s+m[áa]s")),
        total_ocupados = paste0(
            "(?:ocupados|ocupaci[óo]n|personas trabajando)[,:]?\\s+(?:de\\s+)?",
            AP,
            paste0("(?<n>\\d+(?:,\\d+)?|\\d{1,3}(?:\\.\\d{3}){2})(?:\\s*(",
                "?<m>millones))?(?!\\s*(?:%|por ciento))|"), AP,
            paste0("(?<n2>\\d+(?:,\\d+)?|\\d{1,3}(?:\\.\\d{3}){2})(?:\\s*(",
                "?<m2>millones))?\\s+(?:de\\s+)?(?:ocupados|personas ",
                "trabajando|trabajadores en activo)")
        ),
        total_parados = paste0(AP,
            paste0("(?<n>\\d+(?:,\\d+)?|\\d{1,3}(?:\\.\\d{3}){2})(?:\\s*(",
                "?<m>millones))?\\s+(?:de\\s+)?(?:parados|desempleados)(",
                "?!\\s+m[áa]s)")),
        tasa = paste0("(?:tasa de (?:paro|desempleo)|\\bel paro\\b|",
            "\\bdesempleo\\b|doble d[íi]gito|\\bepa\\b)(?<entre>[^.%]{0,90}?)",
            "(?<n>\\d+(?:,\\d+)?)\\s*(?:%|por ciento)(?!\\s*(?:m[áa]s|menos|",
            "respecto|que en))")
    )
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    ej <- list()
    motivos <- list()
    for (k in seq_len(nrow(a))) {
        x <- tolower(a$literal[k])
        sin <- function(r = "") {
            n[["sin_regla"]] <<- n[["sin_regla"]] + 1L
            motivos[[length(motivos) + 1]] <<- data.frame(id = a$id[k],
                motivo = r)
        }
        if (is.na(a$emision[k]) || i(fuera, x) ||
            lengths(strsplit(trimws(x), "\\s+")) > 70) {
            sin(if (is.na(a$emision[k])) "sin fecha" else if (i(fuera,
                x)) regmatches(x, regexpr(fuera, x, perl = TRUE)) else "larga")
            next
        }
        tri <- .trimestre_de(x, a$emision[k], ultima)
        if (is.na(tri) || is.na(s$tasa[tri]) ||
            is.na(s$tasa[.trim_prev(tri)])) {
            sin("trimestre")
            next
        }
        pv <- .trim_prev(tri)
        # cifras que deben quedar comparadas: con «%» o de 1.000 o más (los años
        # no)
        req <- gregexpr(paste0(N, "(?:\\s*(?:%|por ciento))?"), x,
            perl = TRUE)[[1]]
        rq <- data.frame(ini = as.integer(req), fin = as.integer(req) +
            attr(req, "match.length") - 1L)
        rq <- rq[rq$ini > 0, ]
        if (nrow(rq)) {
            txt <- substring(x, rq$ini, rq$fin)
            es_pc <- grepl("%|por ciento", txt)
            val <- vapply(txt, function(z) {
                m <- regmatches(z, regexec(N, z, perl = TRUE))[[1]]
                num(m[2], m[3])
            }, 0)
            anio <- grepl("^(19|20)\\d{2}$", trimws(txt))
            rq <- rq[(es_pc | val >= 1000) & !anio, ]
        }
        cubierto <- rep(FALSE, nrow(rq))
        res <- character()
        mal <- FALSE
        for (cl in names(claims)) {
            g <- gregexpr(claims[[cl]], x, perl = TRUE)[[1]]
            if (g[1] < 0) next
            cs <- attr(g, "capture.start")
            cl_len <- attr(g, "capture.length")
            for (j in seq_along(g)) {
                cap <- function(nm) {
                    if (!nm %in% colnames(cs) || cs[j, nm] < 1 ||
                        cl_len[j, nm] < 1) return(NA_character_)
                    substr(x, cs[j, nm], cs[j, nm] + cl_len[j, nm] - 1)
                }
                nn <- cap("n")
                mm <- cap("m")
                if (is.na(nn)) {
                    nn <- cap("n2")
                    mm <- cap("m2")
                }
                if (is.na(nn)) next
                pos_n <- if (!is.na(cap("n"))) cs[j, "n"] else cs[j, "n2"]
                ctx <- substr(x, g[j], g[j] + attr(g, "match.length")[j] - 1)
                ap <- grepl(paste0("^(casi|unos|unas|cerca|alrededor|m[áa]s ",
                    "de|en torno|rozando|aprox|pr[áa]ct)"),
                    sub(paste0("^.*?(casi|unos|unas|cerca de|alrededor de|",
                        "m[áa]s de|en torno a|rozando|aproximadamente|",
                        "pr[áa]cticamente)\\s+[\\d.,]+.*$"), "\\1", ctx,
                        perl = TRUE)) &&
                    grepl(paste0("\\b(casi|unos|unas|cerca de|alrededor de|",
                        "m[áa]s de|en torno a|rozando|aproximadamente|",
                        "pr[áa]cticamente)\\s+[\\d.,]+"), ctx, perl = TRUE)
                v <- if (cl == "dif_tasa" && nn %in%
                    names(decimas)) decimas[[nn]] /
                    10 else num(nn, if (is.na(mm)) "" else mm)
                ok <- NA
                que <- ""
                if (cl == "tasa") {
                    if (v < 4 || v > 40) next
                    # «se ha reducido la tasa de paro un 10 %» es una variación
                    # relativa, no un nivel
                    if (grepl(paste0("(reduc|aument|increment|baj|sub|crec|",
                        "dismin)\\w*\\s+(la\\s+)?tasa de (paro|desempleo)",
                        "\\s+(en\\s+)?un\\s"), x)) next
                    o <- s$tasa[[tri]]
                    e <- cap("entre") %||% ""
                    if (grepl(paste0("supera|superad|super[óo]|por encima|",
                        "superior|pas(a|ar|[óo]) del|m[áa]s del|salta|doble ",
                        "d[íi]gito|dos d[íi]gitos"), e)) {
                        ok <- o > v
                        que <- sprintf("tasa de paro por encima del %s %%",
                            fmt(v, 1))
                    } else if (grepl(paste0("por debajo|baj(a|ar|[óo])? del|",
                        "inferior|menos del"), e)) {
                        ok <- o < v
                        que <- sprintf("tasa de paro por debajo del %s %%",
                            fmt(v, 1))
                    } else {
                        tq <- tolerancia_cuota(v, o,
                            grepl("ronda|en torno|cerca|casi|alrededor", e))
                        ok <- tq$ok
                        que <- sprintf("tasa de paro de %s %%: %s", nn,
                            tq$texto)
                    }
                    det <- sprintf("el INE da %s %% en %s", fmt(o, 2), tri)
                } else if (cl == "dif_tasa") {
                    o <- s$tasa[[tri]] - s$tasa[[pv]]
                    sg <- if (grepl("^(baj|ca|descend)", cap("verbo"))) -
                        1 else 1
                    ok <- sign(o) == sg && abs(abs(o) - v) <= .05 + 1e-9
                    que <- sprintf("la tasa de paro %s %s puntos",
                        if (sg > 0) "sube" else "baja", fmt(v, 1))
                    det <- sprintf("el INE da %s → %s (%s%s puntos) de %s a %s",
                        fmt(s$tasa[[pv]], 2), fmt(s$tasa[[tri]], 2),
                        if (o > 0) "+" else "", fmt(o, 2), pv, tri)
                } else if (cl == "rel_parados") {
                    o <- 100 * (s$parados[[tri]] / s$parados[[pv]] - 1)
                    ok <- abs(o - v) <= .1 + 1e-9
                    que <- sprintf(paste0("parados: %s %% más que el ",
                        "trimestre anterior"), nn)
                    det <- sprintf("el INE da %s %% (%s frente a %s)",
                        fmt(o, 2), tri, pv)
                } else if (cl %in%
                    c("dif_parados", "dif_parados2", "dif_ocupados",
                        "dif_ocupados2")) {
                    ser <- if (grepl("parados", cl)) "parados" else "ocupados"
                    o <- s[[ser]][[tri]] - s[[ser]][[pv]]
                    sg <- if (cl == "dif_parados" &&
                        grepl("^(baj|ca|descend|redu)", cap("verbo"))) -1 else 1
                    ok <- sign(o) == sg && abs(abs(o) - v) / abs(o) <=
                        if (ap) .1 else .02
                    que <- sprintf("%s: %s%s en el trimestre", ser,
                        if (sg > 0) "+" else "−", fmt(v))
                    det <- sprintf("el INE da %s%s (%s frente a %s)",
                        if (o > 0) "+" else "−", fmt(abs(o)), tri, pv)
                } else {
                    ser <- if (cl == "total_ocupados") "ocupados" else "parados"
                    if (v < (if (ser == "ocupados") 1e7 else 1e6)) next
                    o <- s[[ser]][[tri]]
                    dec <- if (grepl(",", nn)) 10^(6 -
                        nchar(sub(".*,", "",
                            nn))) else if (!is.na(mm)) 1e6 else 10^(
                            nchar(sub("^.*?((0|\\.)*)$", "\\1",
                                gsub("\\.", "", nn))))
                    if (!grepl(",", nn) &&
                        is.na(mm)) dec <- 10^(nchar(gsub("\\.", "", nn)) -
                            nchar(sub("0+$", "", gsub("\\.", "", nn))))
                    ok <- abs(v - o) <= dec / 2 || (o >= v && o - v < dec) ||
                        (ap && abs(v - o) <= dec)
                    que <- sprintf("total de %s: %s", ser, fmt(v))
                    det <- sprintf("el INE da %s en %s", fmt(o), tri)
                }
                # «95.900, casi 100.000 nuevos parados»: también la segunda
                if (cl == "dif_parados2" && grepl("casi\\s+\\d", ctx)) {
                    v2 <- num(sub(".*casi\\s+([\\d.]+).*", "\\1", ctx,
                        perl = TRUE))
                    ok <- ok && abs(v2 - abs(o)) / abs(o) <= .1
                    cubierto <- cubierto |
                        (rq$ini >= g[j] & rq$fin <= g[j] +
                            attr(g, "match.length")[j] - 1)
                }
                cubierto <- cubierto | (rq$ini <= pos_n & rq$fin >= pos_n)
                res <- c(res,
                    sprintf("%s → %s (%s)", que, det,
                        if (ok) "cuadra" else "no cuadra"))
                mal <- mal || !ok
            }
        }
        if (!length(res) || !all(cubierto)) {
            sin(paste("sin cubrir:",
                if (nrow(rq)) paste(substring(x, rq$ini, rq$fin)[!cubierto],
                    collapse = " | ") else "", "· res:", length(res)))
            next
        }
        estado <- if (mal) "no_coincide" else "coincide"
        nota <- sprintf(paste0("EPA, total nacional, %s (publicado el %s): ",
            "%s. (INE, tablas 65219, 65218 y 65109.)"), tri,
            if (tri == ultima$periodo) format(ultima$fecha,
                "%d-%m-%Y") else "trimestre anterior",
            paste(unique(res), collapse = "; "))
        if (aplicar) afirmacion_contrastar(con, a$id[k], estado,
            doc[[if (any(grepl("^(parados|ocupados|total)",
                res))) if (any(grepl("ocupados",
                    res))) "ocupados" else "parados" else "tasa"]], nota,
            autor = autor)
        ej[[length(ej) + 1]] <- data.frame(id = a$id[k], estado = estado,
            literal = a$literal[k], nota = nota)
        n[[estado]] <- n[[estado]] + 1L
    }
    message(sprintf(
        paste0("EPA: %d datos de la EPA · %d coinciden · %d no coinciden · ",
            "%d sin regla (subgrupo, región, previsión, sin trimestre claro ",
            "o con cifras que no se comparan)"),
        nrow(a), n[["coincide"]], n[["no_coincide"]], n[["sin_regla"]]
    ))
    invisible(structure(n, ejemplos = do.call(rbind, ej),
        sin_regla = do.call(rbind, motivos)))
}
