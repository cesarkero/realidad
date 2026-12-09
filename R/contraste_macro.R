# =============================================================================
# contraste_macro.R  —  Crecimiento del PIB y población total
#
# Reglas fijas y públicas, sin modelo de lenguaje; mismas fuentes que el resto
# (descarga archivada con sha256 en acervo_documento; User-Agent del proyecto;
# pausa de 3 s). Autor «regla:<serie>-v1»; nunca «verificado».
#
#   contraste_crecimiento() → regla:eurostat-crecimiento-v1: «el PIB creció un X
#   %»
#                             (Eurostat namq_10_gdp y nama_10_gdp, España,
#                             volumen
#                             encadenado; coincide con la Contabilidad Nacional
#                             del INE)
#   contraste_poblacion()   → regla:ine-ecp-v2: «somos X millones de habitantes»
#                             (INE, Estadística Continua de Población, tabla
#                             56934)
#   contrastes_macro()      las lanza todas
#
# Solo hechos pasados de España con un periodo determinado. Previsiones, otros
# territorios, el PIB nominal o per cápita y las frases con varias cifras quedan
# sin regla. robots.txt: Eurostat solo veta /eurostat/SDMX/diss-web/rest/; INE
# solo /cgi-bin/ y /buscar/.
# =============================================================================

.ORD_TRIM <- c(primer = 1L, segundo = 2L, tercer = 3L, cuarto = 4L, `1er` = 1L,
    `1.er` = 1L)
.MACRO_ESPANA <- paste0("(espa[ñn]a|espa[ñn]ol|nuestro pa[íi]s|nuestra ",
    "econom|\\bine\\b|instituto nacional de estad|cuerpo|gobierno|s[áa]nchez|",
    "banco de espa[ñn]a|contabilidad nacional)")
.MACRO_OTRO <- paste0("\\b(franc|ital|alem|portug|b[ée]lgic|grecia|griego|",
    "reino unido|brit[áa]nic|eeuu|estados unidos|jap[óo]n|argentin|m[ée]xic|",
    "brasil|chin[ao]|xina|rusia|ucrania|israel|uni[óo]n europea|eurozona|",
    "zona euro|europe|europa|ocde|otan|pa[íi]ses|mundial|catal|andaluc|",
    "baleares|canarias|galicia|valencia|madrid|ceut|melilla|comunidad|",
    "ayuntamiento|aragon|murcia|navarra|vasco|cantabria|asturias|extremadura|",
    "castilla|rioja|nominal|per c[áa]pita|por habitante|por persona|",
    "corrientes|tur[íi]stic|turismo|sector|comercio|sal[aá]rios?|costes?|",
    "d[ée]ficit|deuda|inflaci)")
.MACRO_FUTURO <- paste0("(previs|prev[ée]|prevemos|estim|proyec|augura|",
    "calcula|pron[óo]stic|podr[áa]|podr[íi]a|ser[áa]n?(?!\\p{L})|crecer[áa]|",
    "subir[áa]|caer[áa]|apenas crecer|este a[ñn]o|el a[ñn]o que viene|",
    "pr[óo]ximo|objetivo|esperamos|espera|a finales de|escenario|en lo que ",
    "va|desde|entre 20|acumulad|en estos|[úu]ltimos a[ñn]os|d[ée]cada|ritmo)")

.macro_pct <- function(xl) regmatches(xl,
    gregexpr("\\d+(?:,\\d+)?\\s*(?:%|por ciento)", xl, perl = TRUE))[[1]]

#' Contrastar «el PIB creció X %» con Eurostat
#'
#' Series: crecimiento del PIB real de España, en volumen encadenado, ajustado
#' de estacionalidad y calendario: trimestral (namq_10_gdp: variación sobre el
#' trimestre anterior y sobre el mismo trimestre del año anterior) y anual
#' (nama_10_gdp). Una frase con **una** cifra, el PIB como sujeto y un verbo de
#' subida o caída se compara con el periodo que nombra: «el año pasado»/un año
#' ya publicado (desde marzo), o «el tercer trimestre» (con año explícito o el
#' último ya publicado, 30 días después de cerrarse). La variación es la
#' trimestral salvo que diga «interanual», «mismo trimestre» o «hace un año».
#' Tolerancia: ±0,15 puntos con decimales (cifras de avance y revisadas), ±0,5
#' si
#' va entera, ±1 con «casi», «unos»… Sin marca de España, con previsiones u otro
#' territorio, o sin periodo claro: sin regla.
#' @export
contraste_crecimiento <- function(con,
    autor = "regla:eurostat-crecimiento-v1") {
    pag <- "https://ec.europa.eu/eurostat/databrowser/view/"
    bajar <- function(cod, q, titulo)
        .of_doc(con, "Eurostat",
            sprintf("%s/%s?format=JSON&lang=EN&%s", .EUROSTAT, cod, q), titulo,
            "Eurostat crecimiento del PIB", "json",
            paste0(pag, cod, "/default/table"))
    d_q <- bajar(
        "namq_10_gdp",
        paste0("geo=ES&na_item=B1GQ&s_adj=SCA&unit=CLV_PCH_PRE&unit=CLV_PCH_SM",
                "&sinceTimePeriod=2015-Q1"),
        paste0("Eurostat: PIB, volumen encadenado, variación trimestral e ",
            "interanual, desestacionalizado, España (namq_10_gdp)")
    )
    d_a <- bajar(
        "nama_10_gdp",
        "geo=ES&na_item=B1GQ&unit=CLV_PCH_PRE&sinceTimePeriod=2005",
        paste0("Eurostat: PIB, volumen encadenado, variación anual, España (",
            "nama_10_gdp)")
    )
    q <- .eurostat_leer(.of_ruta(con, d_q))
    pre <- stats::setNames(q$valor[q$unit == "CLV_PCH_PRE"],
        q$time[q$unit == "CLV_PCH_PRE"])
    sm <- stats::setNames(q$valor[q$unit == "CLV_PCH_SM"],
        q$time[q$unit == "CLV_PCH_SM"])
    a <- .eurostat_leer(.of_ruta(con, d_a))
    anual <- stats::setNames(a$valor, a$time)

    .of_reiniciar(con, autor)
    c1 <- .of_candidatas(con)
    c1 <- c1[grepl("\\bpib\\b|producto interior bruto", c1$literal,
        ignore.case = TRUE, perl = TRUE), ]
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    fin_q <- function(p) as.Date(paste0(substr(p, 1, 4), "-",
        c(Q1 = "03-31", Q2 = "06-30", Q3 = "09-30",
            Q4 = "12-31")[substr(p, 6, 7)]))
    motivos <- list()
    # ámbito heredado del contexto: «España» sin que la frase lo diga
    # (R/contraste_contexto.R). Solo sirve para confirmar.
    CTX <- tryCatch({
        z <- DBI::dbGetQuery(con, paste0(
            "SELECT afirmacion_id FROM afirmacion_resolucion ",
            "WHERE ambito = 'España' AND ambito_origen IN ",
            "('vecina', 'pieza', 'indicador')"))
        z$afirmacion_id
    }, error = function(e) character(0))
    for (k in seq_len(nrow(c1))) {
        x <- c1$literal[k]
        xl <- tolower(x)
        em <- as.Date(c1$emision[k])
        sr <- function(m = NA_character_) {
            n[["sin_regla"]] <<- n[["sin_regla"]] + 1L
            if (!is.na(m)) motivos[[a$id_k]] <<- m
        }
        pc <- .macro_pct(xl)
        # con varios porcentajes, el que habla del PIB (2026-12-08; antes se
        # descartaba la frase entera: 604 de 2.360)
        pcs <- pc
        if (length(pc) > 1) {
            j <- cifra_del_tema(xl, pc, "\\bpib\\b|producto interior bruto",
                "\\d+(?:,\\d+)?\\s*(?:%|por ciento)")
            if (!is.na(j)) pc <- pc[j]
        }
        # Aquí NO se relaja el verbo (2026-12-08): «el 2 % del PIB» es un
        # peso —gasto en defensa, deuda…—, no un crecimiento, y sin verbo
        # entraban como si lo fueran. Se probó y se revirtió: dio 8 falsos
        # de 13. Ver notas/plan_contraste.md.
        laxa <- FALSE
        # guardas con nombre (R/contraste_guardas.R): misma lógica de antes,
        # pero diciendo cuál corta (2026-12-08)
        var <- paste0("crec|creci|sub[ií]|sube|suben|aument|cay|",
            "retroc|contrac|descend|se redujo|baj")
        m <- guardas_motivo(list(
            "sin porcentaje" = function() length(pc) == 0,
            "varios porcentajes sin uno claro" = function() length(pc) > 1,
            "sin verbo de variación" = function()
                !grepl(paste0("\\b(crec|creci|sub[ií]|sube|suben|aument|",
                    "cay|retroc|contrac|descend|se redujo|baj)"), xl,
                    perl = TRUE),
            "«del PIB» es un peso, no un crecimiento" = function()
                grepl(paste0("(%|por ciento)\\s*(del|de)\\s*(pib|producto ",
                    "interior bruto)"), xl, perl = TRUE),
            "el verbo no va con «PIB»" = function()
                !laxa && !grepl(paste0("(\\bpib\\b|producto interior bruto)",
                    "[^.]{0,60}\\b(", var, ")"), xl, perl = TRUE),
            "sin «PIB» en la frase" = function()
                !grepl("\\bpib\\b|producto interior bruto", xl,
                    perl = TRUE),
            "otro país" = function() grepl(.MACRO_OTRO, xl, perl = TRUE),
            "previsión o futuro" = function()
                grepl(.MACRO_FUTURO, xl, perl = TRUE),
            "no es de España" = function()
                !grepl(.MACRO_ESPANA, xl, perl = TRUE) &&
                    !(c1$id[k] %in% CTX)))
        if (!is.na(m)) {
            motivos[[c1$id[k]]] <- m
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next
        }
        cifra <- sub("\\s*(%|por ciento).*$", "", pc)
        v <- as.numeric(sub(",", ".", cifra))
        dec <- grepl(",", cifra)
        if (grepl(paste0("\\b(el doble|el triple|la mitad|d[ée]cimas?|una ",
            "d[ée]cima|puntos)\\b"), xl, perl = TRUE)) {
            sr()
            next
        }
        if (grepl("\\b(cay|retroc|contrac|descend|baj|se redujo)", xl,
            perl = TRUE) &&
            !grepl("\\b(sube|suben|sub[ií]|crec|creci|aument)", xl,
                perl = TRUE)) v <- -v
        anio_em <- as.integer(format(em, "%Y"))
        mes_em <- as.integer(format(em, "%m"))
        ordq <- regmatches(xl,
            regexpr("\\b(primer|segundo|tercer|cuarto)\\s+trimestre", xl,
                perl = TRUE))
        anios <- unique(regmatches(xl, gregexpr("\\b20[0-3]\\d\\b", xl))[[1]])
        if (length(anios) > 1 || grepl("\\b(19\\d\\d)\\b", xl)) {
            sr()
            next
        }
        if (length(ordq)) {
            qn <- .ORD_TRIM[[sub("\\s+trimestre", "", ordq)]]
            if (length(anios)) ys <- as.integer(anios) else ys <- anio_em - 0:1
            ys <- ys[fin_q(sprintf("%d-Q%d", ys, qn)) + 30 <= em]
            if (!length(ys)) {
                sr()
                next
            }
            p <- sprintf("%d-Q%d", ys[1], qn)
            # último ya publicado
            if (!length(anios) && anio_em - ys[1] == 1L &&
                !grepl("\\b(pasado|anterior)\\b", xl)) {}
            yoy <- grepl(paste0("interanual|mismo trimestre|hace un a[ñn]o|",
                "a[ñn]o anterior|a[ñn]o pasado"), xl, perl = TRUE)
            ser <- if (yoy) sm else pre
            if (is.na(ser[p])) {
                sr()
                next
            }
            o <- unname(ser[p])
            que <- sprintf(paste0("variación %s del PIB, %s (namq_10_gdp, ",
                "ajustada de estacionalidad)"),
                if (yoy) "interanual" else "trimestral", p)
            doc <- d_q
        } else {
            y <- if (length(anios)) as.integer(anios) else if (
                grepl("a[ñn]o pasado|a[ñn]o anterior|el pasado a[ñn]o",
                    xl)) anio_em - 1L else NA_integer_
            if (is.na(y) || y >= anio_em || (y == anio_em - 1L && mes_em < 3) ||
                is.na(anual[as.character(y)])) {
                sr()
                next
            }
            o <- unname(anual[as.character(y)])
            p <- as.character(y)
            que <- sprintf("variación anual del PIB, %s (nama_10_gdp)", p)
            doc <- d_a
        }
        ap <- grepl(paste0("\\b(casi|unos|unas|cerca de|alrededor de|en ",
            "torno a|aproximadamente|rozando)\\b"), xl)
        tol <- if (ap) 1 else if (dec) 0.15 else 0.5
        ok <- abs(o - v) <= tol + 1e-9
        estado <- if (ok) "coincide" else "no_coincide"
        # sin verbo de variación o con varios porcentajes, un «no coincide»
        # no es fiable: la frase puede no estar hablando de eso
        amb_ctx <- !grepl(.MACRO_ESPANA, xl, perl = TRUE)
        if (estado == "no_coincide" && (laxa || amb_ctx || length(pcs) > 1)) {
            motivos[[c1$id[k]]] <- "sin verbo claro y no cuadra"
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L; next
        }
        .mk_contrastar(con, c1$id[k], estado, doc,
            sprintf(paste0("Dice %s %% (%s). Eurostat (España): %s %%. ",
                "Tolerancia ±%s puntos."), cifra, que, .of_es(o),
                .of_es(tol, 2)),
            autor = autor
        )
        n[[estado]] <- n[[estado]] + 1L
    }
    message(sprintf(paste0("Crecimiento del PIB (Eurostat): %d frases con ",
        "PIB · %d coinciden · %d no coinciden · %d sin regla"), nrow(c1),
        n[["coincide"]], n[["no_coincide"]], n[["sin_regla"]]))
    if (length(motivos))
        tryCatch(contraste_descarte_escribir(con, autor, names(motivos),
            unlist(motivos)), error = function(e)
            message("Descartes del PIB: ", conditionMessage(e)))
    invisible(n)
}

#' Contrastar «somos X millones de habitantes» con la población del INE
#'
#' Tabla 56934 de la Estadística Continua de Población (INE, total nacional,
#' todas las edades, ambos sexos). Una frase con una sola cifra «X millones de
#' habitantes» sobre España, sin otro país ni variación
#' («5 millones más») ni pasado remoto, se compara con la última población
#' publicada (cierre del trimestre + 90 días) antes de la emisión. Tolerancia:
#' media unidad de lo que dice (0,5 millones si va entero, 0,05 con decimales)
#' más 0,25 millones por cada año de retraso de la última cifra publicada; con
#' «casi», «unos»… la unidad entera.
#' @export
contraste_poblacion <- function(con, autor = "regla:ine-ecp-v2") {
    d <- .of_doc(con, "INE",
        "https://www.ine.es/jaxiT3/files/t/es/csv_bdsc/56934.csv",
        "INE, ECP: población residente por fecha, sexo y edad (tabla 56934)",
        "Población residente (ECP)", "csv",
        "https://www.ine.es/jaxiT3/Tabla.htm?t=56934", pausa = 3
    )
    t <- .ine_csv(.of_ruta(con, d))
    t <- t[t[[1]] == "Todas las edades" & t[[2]] == "Total", ]
    mm <- c(enero = 1, abril = 4, julio = 7, octubre = 10)
    f <- regmatches(t[[3]], regexec("1 de (\\w+) de (\\d{4})", t[[3]]))
    fec <- as.Date(vapply(f,
        function(z) if (length(z) == 3) sprintf("%s-%02d-01", z[3],
            mm[[z[2]]]) else NA_character_, ""))
    pob <- stats::setNames(t[[4]], format(fec))
    pob <- pob[!is.na(fec)]
    .of_reiniciar(con, autor)
    c1 <- .of_candidatas(con)
    pat <- "\\d+(?:[.,]\\d+)?\\s*millones de habitantes"
    c1 <- c1[grepl(pat, c1$literal, ignore.case = TRUE, perl = TRUE), ]
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    for (k in seq_len(nrow(c1))) {
        x <- c1$literal[k]
        xl <- tolower(x)
        em <- as.Date(c1$emision[k])
        sr <- function() n[["sin_regla"]] <<- n[["sin_regla"]] + 1L
        cs <- regmatches(xl, gregexpr(pat, xl, perl = TRUE))[[1]]
        todas <- regmatches(xl,
            gregexpr("\\d+(?:[.,]\\d+)?\\s*millones", xl, perl = TRUE))[[1]]
        if (length(cs) != 1 || length(todas) != 1 ||
            !grepl(paste0("(\\bsomos|\\bespa[ñn]a\\b|nuestro pa[íi]s|",
                "poblaci[óo]n espa[ñn]ola)"), xl, perl = TRUE) ||
            grepl("extranjer|nacidos|migrant|inmigr|ciudad|territorio|capital",
                xl, perl = TRUE) ||
            grepl(paste0(.MACRO_OTRO,
                paste0("|\\bm[áa]s\\b|\\bmenos\\b|tendr[íi]a|tenía|hace|",
                    "entonces|llegar|alcanz|ciudad|isla|regi[óo]n|mundo|",
                    "lugar|mill[óo]n de|una espa[ñn]a de|para una|dimension|a[ñn]os (50|60|70)|subido de")),
                xl, perl = TRUE) ||
            grepl(paste0("\\b(19|20)\\d\\d\\b|\\b\\d+ a[ñn]os\\b|previst|",
                "prev[ée]|estim|proyec|podr[íi]a|ser[áa]"), xl, perl = TRUE)) {
            sr()
            next
        }
        cifra <- sub("\\s*millones.*$", "", cs)
        v <- as.numeric(sub(",", ".",
            gsub("\\.(?=\\d{3})", "", cifra, perl = TRUE))) * 1e6
        dec <- grepl("[.,]\\d", cifra)
        if (v < 3e7 || v > 7e7) {
            sr()
            next
        }
        disp <- names(pob)[as.Date(names(pob)) + 90 <= em]
        if (!length(disp)) {
            sr()
            next
        }
        p <- disp[which.max(as.Date(disp))]
        o <- unname(pob[p])
        anos <- as.numeric(em - as.Date(p)) / 365.25
        ap <- grepl(paste0("\\b(casi|unos|unas|cerca de|alrededor de|en ",
            "torno a|aproximadamente|rozando)\\b"), xl)
        tol <- v * tolerancia_rel(v, if (ap) "casi" else "") + 2.5e5 *
            max(0, anos - 0.5)
        ok <- abs(o - v) <= tol
        estado <- if (ok) "coincide" else "no_coincide"
        .mk_contrastar(con, c1$id[k], estado, d,
            sprintf(
                paste0("Dice %s. INE (ECP, tabla 56934, 1 de %s): %s ",
                    "habitantes. Tolerancia ±%s (criterio común: 5 %% de la ",
                    "cifra dicha, 10 %% con «casi/unos…», y 0,25 millones ",
                    "por año transcurrido desde la última cifra publicada)."),
                cs, format(as.Date(p), "%m/%Y"),
                format(o, big.mark = ".", decimal.mark = ","),
                format(round(tol), big.mark = ".", decimal.mark = ",")
            ),
            autor = autor
        )
        n[[estado]] <- n[[estado]] + 1L
    }
    message(sprintf(paste0("Población total (INE): %d frases · %d coinciden ",
        "· %d no coinciden · %d sin regla"), nrow(c1), n[["coincide"]],
        n[["no_coincide"]], n[["sin_regla"]]))
    invisible(n)
}

#' Lanzar los contrastes macro (PIB y población total)
#' @export
contrastes_macro <- function(con) {
    for (f in list(contraste_crecimiento, contraste_poblacion)) tryCatch(f(con),
        error = function(e) message("Contraste: ", conditionMessage(e)))
    invisible(TRUE)
}
