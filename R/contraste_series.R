# =============================================================================
# contraste_series.R  —  Contraste automático con series oficiales (HECHOS)
#
# Paso 3 del plan de contraste (notas/plan_medios.md): para los
# indicadores que más se repiten, la serie oficial se descarga y archiva en el
# acervo (sha256) y una regla pública compara la cifra dicha con la publicada.
# Cada contraste es una propuesta «regla:<serie>-v1» hasta que una persona lo
# verifica (afirmacion_verificar()).
#
#   contraste_ipc()         →  IPC general, variación anual (INE, tabla 76134)
#   contraste_afiliacion()  →  afiliados medios, total del sistema (Seguridad
#                              Social)
#   contraste_smi()         →  salario mínimo interprofesional vigente (BOE)
#   contraste_municipios()  →  «pueblo de N habitantes» (padrón, INE tabla
#                              29005)
# =============================================================================

.MESES <- c(enero = 1, febrero = 2, marzo = 3, abril = 4, mayo = 5, junio = 6,
            julio = 7, agosto = 8,
            septiembre = 9, setiembre = 9, octubre = 10, noviembre = 11,
                diciembre = 12)

# Meses nombrados en la frase, con la marca de si son de referencia
# (comparación: «que en el mes de agosto», «desde febrero de 2023», «por encima
# de la de febrero») y no el mes del dato. Los de referencia se ignoran y, si
# quedan dos meses distintos, la frase queda sin regla.
.meses_en <- function(literal, anio_em = NA_character_) {
    xl <- tolower(literal)
    m <- gregexpr(paste0("\\b(", paste(names(.MESES), collapse = "|"), ")\\b"),
                  xl)[[1]]
    if (m[1] < 0) return(data.frame(mes = character(), ref = logical()))
    nom <- regmatches(xl, list(m))[[1]]
    comp <-
        paste0("(por encima|por debajo|m[áa]s (alt|baj)\\w+|d[ée]cimas? ",
               "(m[áa]s|menos)|puntos? (m[áa]s|menos)|respecto|frente|desde|",
               "comparad|igual que|misma tasa|mismo ritmo|al que|que la ",
               "registrada|registrada en|mes anterior)")
    ref <- vapply(seq_along(nom), function(i) {
        pre <- substr(xl, max(1, m[i] - 70), m[i] - 1)
        pos <- substr(xl, m[i] + attr(m, "match.length")[i], m[i] +
                      attr(m, "match.length")[i] + 14)
        ay <- regmatches(pos,
                         regexpr("^\\s*(de |del )(a[ñn]o )?(\\d{4}|\\d{2})\\b",
                                 pos))
                                 ay <- sub(".*?(\\d+)$", "\\1", ay, perl = TRUE)
        anio_otro <- length(ay) == 1 &&
            (nchar(ay) == 2 || is.na(anio_em) || ay != anio_em)
        if (grepl(paste0("(que|respecto a|respecto al|frente a|frente ",
                         "al|desde|comparad[oa] con|igual que|misma tasa ",
                         "que)( en)?( el)?( pasado)?( mes de| mes)?\\s*$"),
                             pre)) TRUE
        else if (anio_otro) TRUE
        else if (grepl("\\ben( el)?( pasado)?( mes de)?\\s*$", pre)) FALSE
        else grepl(comp, pre)
    }, logical(1))
    # con dos meses sin marcar, el que va tras un comparador («al mismo ritmo al
    # que lo hicieron en abril») es el de referencia
    if (length(unique(nom[!ref])) > 1) {
        ref2 <- vapply(seq_along(nom), function(i) ref[i] ||
                       grepl(comp, substr(xl, max(1, m[i] - 70), m[i] - 1)), NA)
        if (length(unique(nom[!ref2])) >= 1) ref <- ref2
    }
    data.frame(mes = unname(.MESES[nom]), ref = ref)
}

# Mes al que se refiere la frase: el único que nombra como mes del dato o, si no
# nombra ninguno, el último publicado antes del día de emisión. NA si nombra dos
# meses distintos (ambigua). Con «adelantado»/«avance», el INE lo publica a
# final de mes (día 27 o después).
.mes_de <- function(literal, emision, publicado) {
    ms <- .meses_en(literal, substr(emision, 1, 4)); ms <- ms[!ms$ref, ]
    if (length(unique(ms$mes)) > 1) return(NA_character_)
    if (nrow(ms)) {
        a <- as.integer(substr(emision, 1, 4)); mm <- ms$mes[1]
        # «en diciembre» dicho en enero
        if (mm > as.integer(substr(emision, 6, 7))) a <- a - 1
        return(sprintf("%dM%02d", a, mm))
    }
    y <- as.integer(substr(emision, 1, 4))
    m <- as.integer(substr(emision, 6, 7))
    dia <- as.integer(substr(emision, 9, 10))
    flash <- grepl("adelantad|avance|avanz", literal, ignore.case = TRUE)
    # El INE da el avance (IPC) a final de mes; antes de ese día el mes de la
    # emisión aún no existe.
    if (dia < if (flash) 27L else 29L) { m <- m - 1L
                                         if (m == 0L) { y <- y - 1L
                                             m <- 12L } }
    p <- publicado[publicado <= sprintf("%dM%02d", y, m)]
    if (length(p)) max(p) else NA_character_
}

#' Contrastar los datos de IPC con la serie oficial del INE
#'
#' Descarga y archiva la tabla 76134 del INE (variación anual y mensual del
#' índice general, base ECOICOP ver.2). Para cada dato pendiente del grupo
#' «IPC e inflación» con un porcentaje: si la frase habla de variación mensual
#' («respecto al mes anterior», «mensual»), se compara con la mensual; si no,
#' con la anual. Coincide si la diferencia es de 0,1 puntos o menos; si es
#' mayor, no coincide. Sin porcentaje, queda pendiente.
#'
#' Sin propagar el contraste a las
#' «repeticiones» del grupo (el grupo es mismo indicador+cifra+mes de emisión,
#' no la misma frase: arrastraba a «mensual», a otros meses y a subgrupos);
#' tolerancia ±0,5 si la cifra va entera; el mes de referencia («desde febrero
#' de 2023», «que en agosto») no es el del dato; mensual solo con «mensual» o «N
#' % respecto al mes anterior»; fuera: ejemplos con euros, años pasados,
#' previsiones, umbrales («por encima del 3 %»), Banco Central, Bruselas, Fed,
#' la media europea, alimentación y energía.
#' @export
# Con varios porcentajes en la frase, cuál es el del IPC: el que esté más
# cerca (en caracteres) de «IPC», «inflación» o «índice de precios». Devuelve
# su posición en `pc`, o NA si no hay ninguna mención o si hay empate entre
# dos porcentajes distintos (ahí sigue sin saberse cuál es).
.ipc_pc_cercano <- function(x, pc) {
    clave <- gregexpr(
        "\\b(ipc|inflaci[óo]n|[íi]ndice de precios)", x,
        ignore.case = TRUE, perl = TRUE)[[1]]
    if (clave[1] == -1) return(NA_integer_)
    pos <- gregexpr("\\d+(,\\d+)?\\s*(%|por ciento)", x, perl = TRUE)[[1]]
    if (length(pos) != length(pc)) return(NA_integer_)
    # el porcentaje del IPC suele ir detrás de la mención («la inflación se
    # queda en el 3 %»): se mira primero hacia delante y solo si no hay
    # ninguno detrás se acepta el de antes («un 4,9 % de inflación»)
    delante <- vapply(pos, function(p) {
        k <- clave[clave <= p]
        if (length(k)) p - max(k) else Inf
    }, 0)
    d <- if (any(is.finite(delante))) delante else
        vapply(pos, function(p) min(abs(clave - p)), 0)
    i <- which(d == min(d))
    if (length(i) > 1 && length(unique(pc[i])) > 1) return(NA_integer_)
    i[1]
}

# Última copia archivada del IPC que no esté vacía: una descarga fallida
# deja registrado el documento con el archivo a 0 bytes (visto el
# 2026-12-05, con el INE dando error de certificado).
.ipc_copia_archivada <- function(con) {
    d <- DBI::dbGetQuery(con, paste0(
        "SELECT d.id, f.ruta_archivo FROM acervo_documento d ",
        "JOIN fuente f ON f.id = d.fuente_id WHERE d.titulo LIKE ",
        "'IPC: tasa de variación del índice general%' ",
        "ORDER BY d.creado_en DESC LIMIT 10"))
    ok <- !is.na(d$ruta_archivo) & file.exists(d$ruta_archivo) &
        file.size(d$ruta_archivo) > 0
    if (!any(ok)) stop("No hay ninguna copia archivada del IPC con datos.")
    d$id[ok][1]
}

contraste_ipc <- function(con, autor = "regla:ipc-v4", escribir = TRUE) {
    url <- "https://www.ine.es/jaxiT3/files/t/es/csv_bdsc/76134.csv"
    # medir sin escribir no descarga nada: usa la última copia archivada
    # (así se puede probar un cambio de reglas sin pedirle nada al INE)
    doc <- if (!escribir) .ipc_copia_archivada(con) else
    acervo_registrar(con, "INE", paste0(url, "#", format(Sys.Date())),
                            sprintf(paste0("IPC: tasa de variación del índice ",
                                           "general nacional (tabla 76134, ",
                                           "descargada el %s)"),
                                               format(Sys.Date())),
        serie = "IPC general", ext = "csv",
            pagina = "https://www.ine.es/jaxiT3/Tabla.htm?t=76134")
    ruta <- DBI::dbGetQuery(con,
                            paste0("SELECT f.ruta_archivo FROM ",
                                   "acervo_documento d JOIN fuente f ON f.id ",
                                   "= d.fuente_id WHERE d.id = ?"),
                                       params = list(doc))$ruta_archivo
    t <- utils::read.csv2(ruta, encoding = "UTF-8", stringsAsFactors = FALSE,
                          check.names = FALSE)
    names(t) <- c("tipo", "grupo", "periodo", "valor")
    t <- t[t$grupo == "Índice general", ]
    t$valor <- as.numeric(sub(",", ".", t$valor))
    serie <- list(anual = stats::setNames(t$valor[t$tipo == "Variación anual"],
                                          t$periodo[t$tipo ==
                                                    "Variación anual"]),
                  mensual = stats::setNames(t$valor[t$tipo ==
                                                    "Variación mensual"],
                                            t$periodo[t$tipo ==
                                            "Variación mensual"]))
    # se rehace entero: lo que dejó la pasada anterior de esta regla (o de la
    # versión anterior, que si no quedaría huérfana) vuelve a pendiente
    if (escribir)
        DBI::dbExecute(con, "UPDATE afirmacion
            SET estado = 'pendiente', documento_id = NULL,
                nota_contraste = NULL, contrastado_por = NULL
            WHERE contrastado_por IN (?, 'regla:ipc-v3') AND
                verificado_por IS NULL",
            params = list(autor))
    a <- DBI::dbGetQuery(con, "
        SELECT a.id, a.literal, a.cifras, substr(COALESCE(p.publicado_en,
                a.fecha_dicho,
            a.creado_en), 1, 10) AS emision
        FROM afirmacion a
        JOIN afirmacion_grupo g ON g.afirmacion_id = a.id
        LEFT JOIN transcripcion tr ON tr.id = substr(a.origen_id, 1,
            instr(a.origen_id, '#') - 1)
        LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id
        WHERE g.indicador = 'IPC e inflación' AND (
            (a.estado = 'pendiente' AND a.contrastado_por IS NULL) OR
            a.contrastado_por IN ('regla:ipc-v4', 'regla:ipc-v3'))")
    a <- a[!duplicated(a$id), ]
    # solo el IPC general: el porcentaje, a 6 palabras o menos de
    # «IPC»/«inflación», y sin subgrupos
    # ventana de proximidad: 12 palabras antes del porcentaje y 8 después
    # (2026-12-05; antes 6 y 4, que dejaba fuera un tercio de las frases)
    cerca <-
        paste0("\\b(ipc|inflaci[óo]n|[íi]ndice de precios( al ",
               "consumo)?)\\b(\\W+\\w+){0,12}?\\W+\\d+(,\\d+)?\\s*(%|por ",
               "ciento)|\\d+(,\\d+)?\\s*(%|por ciento)(\\W+\\w+){0,8}?\\W+(de ",
               ")?(ipc|inflaci[óo]n)\\b")
    # ventana estricta (la de antes del 2026-12-05): con el porcentaje lejos
    # de «IPC/inflación» solo se acepta «coincide»; un «no coincide» ahí
    # suele ser un porcentaje de otra cosa (combustible, subyacente…) y
    # acusaría en falso
    cerca_estricto <-
        paste0("\\b(ipc|inflaci[óo]n|[íi]ndice de precios( al ",
               "consumo)?)\\b(\\W+\\w+){0,6}?\\W+\\d+(,\\d+)?\\s*(%|por ",
               "ciento)|\\d+(,\\d+)?\\s*(%|por ciento)(\\W+\\w+){0,4}?\\W+(de ",
               ")?(ipc|inflaci[óo]n)\\b")
    sub_g <-
        paste0("\\b(subyacente|si excluimos|alimentos?|carburantes?|",
               "combustibles?|gasolina|gas[óo]leo|di[ée]sel|",
               "electricidad|luz|gas|",
               "vivienda|alquiler|aceite|carne|frutas?|hoteles|restaurantes|",
               "armonizad[oa]|ipca|eurozona|zona ",
               "euro|europa|europe[oa]s?|alimentari[oa]s?|alimentaci[óo]n|",
               "cesta|frescos?|sin elaborar|hortalizas?|eeuu|estados ",
               "unidos|alemania|francia|italia|argentina|ue)\\b|uni[óo]n ",
               "europea")
    # solo afirmaciones de hecho, en presente o pasado; previsiones, hipótesis y
    # comparaciones quedan pendientes
    hecho <-
        paste0("\\b(est[áa] en|se sit[úu]a|se mantiene|se queda|",
               "llega (al|a ",
               "un)|lleg[óo]|sube|subi[óo]|ha subido|baja|baj[óo]|ha ",
               "bajado|cerr[óo]|se ha llevado hasta|se dispar[óo]|se ",
               "dispara|alcanza|alcanz[óo]|es del|fue del|marca|repunta|se ",
               "modera|escala)(?!\\p{L})")
    no_hecho <-
        # cualquier verbo en futuro («repuntará», «subirán») y los de
        # estimación: sin la lista blanca de verbos de hecho, son los que
        # cuelan previsiones como si fueran datos (2026-12-08)
        paste0("\\b\\w+[aei]rán?(?!\\p{L})|\\b(estima|augura|",
               "pronostic|prev[ée]|previsi[óo]n|estimaci|podr[íi]a|si la|si ",
               "el|supere|superar[áa]|cerremos|cerrar[áa]|alcanzar[áa]|",
               "llegar[áa]|pr[óo]xim[oa]s?|quiere que|iguale|teniendo en ",
               "cuenta|menos que|m[áa]s que entonces|objetivo|deber[íi]a|",
               "esperamos|esperan|se espera|habr[áa]|salvo sorpresa|previst[oa]s?|se va ",
               "a|va a seguir|vamos a|por (encima|debajo) del? (los? ",
               ")?\\d|m[áa]s del? doble|doble|umbral|l[íi]mite|tope|",
               "revalorizaci|pensiones|prob[ae]ble|media|por (encima|debajo) ",
               "de(l)? (la )?(ipc|inflaci[óo]n)|descontand\\w+|poder ",
               "adquisitivo|rentas?|salari\\w+|sueldos?|t[ée]rminos ",
               "reales)(?!\\p{L})")
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    motivos <- rep(NA_character_, nrow(a))
    fichas <- list()
    for (k in seq_len(nrow(a))) {
        x <- a$literal[k]
        pc <- regmatches(x, gregexpr("\\d+(,\\d+)?\\s*(%|por ciento)", x))[[1]]
        # con varios porcentajes, el que esté más cerca de «IPC/inflación»
        # (2026-12-05; antes se descartaba la frase entera)
        pcs <- pc
        if (length(pc) > 1) {
            p <- .ipc_pc_cercano(x, pc)
            if (!is.na(p)) pc <- pc[p]
        }
        anio_otro <- setdiff(regmatches(x,
                                        gregexpr("\\b(19|20)\\d\\d\\b",
                                                 x))[[1]],
                             substr(a$emision[k], 1, 4))
        meses_no_ref <- .meses_en(x, substr(a$emision[k], 1, 4))
        meses_no_ref <- meses_no_ref[!meses_no_ref$ref, ]
        # sin un verbo de la lista blanca («está en», «sube», «cerró»…) la
        # frase se sigue mirando, pero solo podrá confirmar: 2026-12-08, la
        # lista dejaba fuera hechos en pasado y 386 frases se perdían
        laxa <- !grepl(hecho, x, ignore.case = TRUE, perl = TRUE)
        v <- if (length(pc) == 1)
            as.numeric(sub(",", ".", sub("\\s*(%|por ciento)", "", pc)))
            else NA_real_
        # guardas con nombre (R/contraste_guardas.R): el motivo del descarte
        # se guarda en contraste_descarte, para saber cuál sobra y cuántas
        # frases pierde cada una
        m <- guardas_motivo(list(
            "sin porcentaje" = function() length(pc) == 0,
            "varios porcentajes sin uno claro" = function() length(pc) > 1,
            # «estaba en el 2,7 % hace un año y hoy está en el 4,3 %»: con
            # dos momentos no se sabe cuál es el dato de hoy
            "compara dos momentos" = function()
                length(pcs) > 1 && grepl(paste0("hace un a[ñn]o|hace ",
                    "\\w+ a[ñn]os|y hoy|entonces|frente al|mientras que ",
                    "ahora|en aquel"), x, ignore.case = TRUE, perl = TRUE),
            # «en marzo del 22», «de junio del 24»: año abreviado, dato
            # histórico que no es el del mes de emisión
            "año abreviado de otro ejercicio" = function()
                grepl("\\b(de|del)\\s*'?\\d{2}\\b", x, perl = TRUE) &&
                    !grepl("\\bde\\s*\\d{2}\\s*(%|por ciento|euros|a[ñn]os)",
                        x, perl = TRUE),
            "el % no está cerca de «IPC/inflación»" = function()
                !grepl(cerca, x, ignore.case = TRUE, perl = TRUE),
            "subgrupo o país distinto" = function()
                grepl(sub_g, x, ignore.case = TRUE, perl = TRUE),
            "dos o más importes en euros" = function()
                lengths(regmatches(x,
                    gregexpr("\\d[\\d.,]*\\s*euros", x))) >= 2,
            "objetivo de un banco central, no dato" = function()
                grepl(paste0("\\b(bce|banco central|fed|reserva ",
                    "federal|bruselas|comisi[óo]n ",
                    "europea|lagarde|powell)\\b"), x, ignore.case = TRUE) &&
                    !is.na(v) && v <= 2.5,
            "acumulado o «en un mes»" = function()
                grepl(paste0("en un (solo )?mes|acumulad|en lo que va de|",
                    "en (estos|los|los últimos) \\w+ años|",
                    "en dos años|en tres años"), x,
                    ignore.case = TRUE, perl = TRUE),
            "año distinto al de emisión" = function()
                length(anio_otro) && !nrow(meses_no_ref) &&
                !grepl(paste0("desde (el )?(a[ñn]o )?(19|20)\\d\\d|",
                    "(19|20)\\d\\d ?\\W*$"), x),
            "previsión, hipótesis o comparación" = function()
                grepl(no_hecho, x, ignore.case = TRUE, perl = TRUE),
            # fuera de lo que puede ser el IPC general de España
            "porcentaje imposible para el IPC" = function()
                !is.na(v) && v > 15))
        if (!is.na(m)) {
            motivos[k] <- m
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L; next }
        # mensual solo si lo dice («mensual») o el porcentaje va con «respecto
        # al mes anterior»; «una décima más que el mes anterior» describe otra
        # cosa y el porcentaje sigue siendo la tasa anual
        tipo <-
            if (grepl(paste0("mensual|\\d\\s*(%|por ciento)\\s+(respecto|",
                             "frente|con respecto)\\s+(a|al)\\s+(mes ",
                             "anterior|mes pasado)"), x,
                                 ignore.case = TRUE)) "mensual" else "anual"
        mes <- .mes_de(x, a$emision[k], names(serie[[tipo]]))
        o <- serie[[tipo]][mes]
        if (is.na(mes) || is.na(o)) {
            motivos[k] <- if (is.na(mes)) "no se sabe de qué mes habla"
                else "el INE no publica ese mes"
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L; next }
        # «el 3 %» va redondeado: ±0,5; «el 3,3 %»: ±0,1 (sin error de coma
        # flotante)
        ent <- !grepl(",", pc)
        tol <- if (ent) 0.5 else 0.1
        estado <- if (round(abs(v - o), 2) <= tol) "coincide" else "no_coincide"
        # con el porcentaje lejos de la palabra clave, un «no coincide» no es
        # fiable: puede ser el precio de otra cosa (2026-12-05, medido sobre
        # 20 casos: los «coincide» acertaban 15/15 y los «no coincide», 1/5)
        if (estado == "no_coincide" && laxa) {
            motivos[k] <- "sin verbo de hecho y no cuadra"
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L; next }
        if (estado == "no_coincide" && (length(pcs) > 1 ||
                !grepl(cerca_estricto, x, ignore.case = TRUE, perl = TRUE))) {
            motivos[k] <- "el % no es claramente el del IPC y no cuadra"
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L; next }
        n[[estado]] <- n[[estado]] + 1L
        if (!escribir) {
            fichas[[length(fichas) + 1L]] <- data.frame(id = a$id[k],
                estado = estado, dicho = v, oficial = unname(o), mes = mes,
                tipo = tipo, literal = substr(x, 1, 220),
                stringsAsFactors = FALSE)
            next
        }
        afirmacion_contrastar(con, a$id[k], estado, doc,
                              sprintf(paste0("Dice %s %% (variación %s); el ",
                                             "INE publica %s %% para %s ",
                                             "(tabla 76134, índice general ",
                                             "nacional). Tolerancia ±%s ",
                                             "puntos."),
                                      format(v, decimal.mark = ","), tipo,
                                          format(o, decimal.mark = ","), mes,
                                          format(tol, decimal.mark = ",")),
                                          autor = autor)
    }
    rep <- 0L   # sin propagar al grupo (no es la misma frase)
    if (escribir)
        contraste_descarte_escribir(con, autor, a$id, motivos)
    message(sprintf(paste0("IPC: %d datos · %d coinciden · %d no coinciden · ",
                           "%d sin regla · %d repeticiones del mismo dato"),
                    nrow(a), n[["coincide"]], n[["no_coincide"]],
                        n[["sin_regla"]], rep))
    attr(n, "motivos") <- stats::setNames(motivos, a$id)
    if (length(fichas))
        attr(n, "fichas") <- do.call(rbind, fichas)
    invisible(n)
}

.PROVINCIAS <-
    paste0("Madrid|Barcelona|Valencia|Sevilla|Zaragoza|Málaga|Murcia|Alicante|",
           "Córdoba|Granada|Cádiz|Huelva|Jaén|Almería|Toledo|Ciudad ",
           "Real|Cuenca|Guadalajara|Albacete|Badajoz|Cáceres|Salamanca|Zamora|",
           "León|Burgos|Palencia|Valladolid|Segovia|Soria|Ávila|Lugo|Ourense|",
           "Pontevedra|Huesca|Teruel|Lleida|Girona|Tarragona|Castellón")

# Número dicho en español: «22,6 millones», «186.000», «casi 187.000»
.num_es_leer <- function(x) {
    m <- regmatches(x,
                    regexec(paste0("(\\d{1,3}(\\.\\d{3})+|\\d+(,\\d+)?)\\s*(",
                                   "millones|mil)?"), x))[[1]]
    if (!length(m)) return(NA_real_)
    v <- as.numeric(sub(",", ".", gsub("\\.", "", m[2])))
    v * switch(m[5], millones = 1e6, mil = 1e3, 1)
}

#' Contrastar los datos de afiliación con la serie de la Seguridad Social
#'
#' Descarga y archiva la «Serie afiliación media por regímenes (Total Sistema)»
#' de seg-social.es (robots.txt lo permite). Para cada dato pendiente del grupo
#' «afiliación a la Seguridad Social» que hable de afiliados o cotizantes del
#' sistema (no de un partido, un sindicato, extranjeros o mujeres), con una sola
#' cifra, compara:
#'   - el total («22,6 millones de afiliados»): coincide si la cifra dicha es el
#'     total redondeado a lo que dice (décimas de millón, o unidades si dice
#'     «casi 23 millones»);
#'   - la variación mensual («186.000 afiliados más en octubre»);
#'   - la interanual («en el último año», «respecto a hace un año»).
#' En las variaciones coincide si la diferencia es del 2 % o menos (10 % si dice
#' «casi», «unos», «más de»…). Sin mes en la frase, se toma el mes anterior al
#' de emisión (la afiliación de un mes se publica a primeros del siguiente).
#' Acumulados («en los nueve primeros meses») y medios millones quedan
#' pendientes.
#'
#' La cifra debe ir pegada a
#' «afiliados», «cotizantes», «ocupados»… (no «50 millones de habitantes»,
#' «166.000 contratos», «150 millones de euros»); fuera años distintos del de
#' emisión, comunidades, provincias, sectores y previsiones; sin propagar al
#' grupo; un mes de referencia («de mayo») ya no desplaza al del dato.
#' @export
contraste_afiliacion <- function(con, autor = "regla:afiliacion-v2") {
    url <-
        paste0("https://www.seg-social.es/wps/wcm/connect/wss/5ccf558a-868f-48",
               "b3-b832-04fe9f524960/19_Serie+afiliaci%C3%B3n+media+por+reg%C3",
               "%ADmenes+%28Total+Sistema%29.xlsx?MOD=AJPERES")
    doc <- acervo_registrar(con, "Seguridad Social",
                            paste0(url, "#", format(Sys.Date())),
                            sprintf(paste0("Afiliados medios en alta por ",
                                           "regímenes, total del sistema ",
                                           "(descargada el %s)"),
                                               format(Sys.Date())),
                            serie = "Afiliación media", ext = "xlsx",
                            pagina = paste0("https://www.seg-social.es/wps/por",
                                            "tal/wss/internet/EstadisticasPres",
                                            "upuestosEstudios/Estadisticas/EST",
                                            "8/EST10/EST290/EST291"))
    ruta <- DBI::dbGetQuery(con,
                            paste0("SELECT f.ruta_archivo FROM ",
                                   "acervo_documento d JOIN fuente f ON f.id ",
                                   "= d.fuente_id WHERE d.id = ?"),
                                       params = list(doc))$ruta_archivo
    d <- as.data.frame(readxl::read_excel(ruta, col_names = FALSE,
                                          .name_repair = "minimal"))
    jt <- which(trimws(unlist(d[2, ])) == "TOTAL SISTEMA")
    f <- grepl(paste0("^(", paste(names(.MESES), collapse = "|"), ") \\d{4}$"),
               tolower(trimws(d[[1]])))
    per <- tolower(trimws(d[[1]][f]))
    total <- stats::setNames(as.numeric(d[[jt]][f]),
                             sprintf("%sM%02d", sub(".* ", "", per),
                                     .MESES[sub(" .*", "", per)]))
    total <- total[!is.na(total)]
    DBI::dbExecute(con, "UPDATE afirmacion
        SET estado = 'pendiente', documento_id = NULL, nota_contraste = NULL,
            contrastado_por = NULL
        WHERE contrastado_por = ? AND verificado_por IS NULL",
        params = list(autor))
    a <- DBI::dbGetQuery(con, "
        SELECT a.id, a.literal, substr(COALESCE(p.publicado_en,
                a.fecha_dicho, a.creado_en),
            1, 10) AS emision
        FROM afirmacion a
        JOIN afirmacion_grupo g ON g.afirmacion_id = a.id
        LEFT JOIN transcripcion tr ON tr.id = substr(a.origen_id, 1,
            instr(a.origen_id, '#') - 1)
        LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id
        WHERE g.indicador = 'afiliación a la Seguridad Social' AND a.estado =
            'pendiente' AND a.contrastado_por IS NULL")
    a <- a[!duplicated(a$id), ]
    de_sistema <-
        "\\b(afiliad[oa]s|afiliaci[óo]n|cotizantes|seguridad social)\\b"
    otro <-
        paste0("\\b(partido|sindicat|cuotas?|guardias?|extranjer|inmigrant|",
               "migrant|mujeres|hombres|j[óo]venes|argentin|regularizaci|",
               "comunidad de|sector|previsi|si consideramos|primeros \\w+ ",
               "meses|desde el inicio|medio mill[óo]n|euros|habitantes|",
               "contratos|educaci[óo]n|sanidad|hosteler[íi]a|construcci[óo]n|",
               "industria|agricultura|habr[áa]|prev[ée]|esperamos|se ",
               "espera|ser[áa]n?|alcanzar[áa]|superar[áa]|vamos ",
               "a|ojal[áa]|lleguemos|asociaci|selecci[óo]n|comisiones|ccoo|",
               "ugt|cierre del mes|por debajo|todav[íi]a)")
    comunidades <- paste0("\\b(", .PROVINCIAS,
                          paste0("|andaluc[íi]a|catalu[ñn]a|galicia|asturias|",
                                 "cantabria|arag[óo]n|navarra|euskadi|pa[íi]s ",
                                 "vasco|extremadura|castilla|canarias|",
                                 "baleares|la rioja|murcia|comunidad ",
                                 "valenciana)\\b"))
    cifra <- "(\\d{1,3}(\\.\\d{3})+|\\d+(,\\d+)?)\\s*(millones|mil)?"
    aprox <-
        paste0("\\b(casi|unos|unas|cerca de|alrededor de|m[áa]s de|por encima ",
               "de|supera|rozando|en torno a)\\b")
    mes_ant <- function(e) { y <- as.integer(substr(e, 1, 4))
                             m <- as.integer(substr(e, 6, 7)) - 1L
                             if (m == 0L) { y <- y - 1L; m <- 12L }
                             sprintf("%dM%02d", y, m) }
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    for (k in seq_len(nrow(a))) {
        x <- a$literal[k]; xl <- tolower(x)
        cs <- regmatches(x, gregexpr(cifra, x, perl = TRUE))[[1]]
        # fuera porcentajes y años
        cs <- trimws(cs[!grepl("%|^\\d{4}$", cs)])
        anio_otro <- setdiff(regmatches(x,
                                        gregexpr("\\b(19|20)\\d\\d\\b",
                                                 x))[[1]],
                             substr(a$emision[k], 1, 4))
        # la cifra va pegada a quien se cuenta (afiliados, cotizantes,
        # ocupados…), no a euros, habitantes o contratos
        pegada <- length(cs) == 1 &&
            grepl(paste0("\\Q", cs,
                         paste0("\\E\\s+(\\w+\\s+){0,3}(afiliad|cotizantes|",
                                "ocupad|inscrit|personas|trabajadores|cotizan)",
                                "|(afiliad\\w+|afiliaci[óo]n|cotizantes|",
                                "ocupad\\w+)\\s+(\\w+\\s+){0,3}\\Q"), cs,
                                    "\\E"), xl, perl = TRUE)
        if (!grepl(de_sistema, xl, perl = TRUE) ||
            grepl(otro, xl, perl = TRUE) || length(cs) != 1 || grepl("%", x) ||
            length(anio_otro) ||
            !pegada || grepl(comunidades, x, ignore.case = TRUE, perl = TRUE)) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L; next }
        v <- .num_es_leer(cs)
        mes <- if (nrow(.meses_en(x, substr(a$emision[k], 1, 4)))) .mes_de(x,
            a$emision[k], names(total)) else mes_ant(a$emision[k])
        if (is.na(mes) ||
            is.na(total[mes])) { n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                                 next }
        y <- as.integer(substr(mes, 1, 4)); m <- as.integer(substr(mes, 6, 7))
        previo <- sprintf("%dM%02d", if (m == 1) y - 1 else y,
                          if (m == 1) 12 else m - 1)
        hace_un_ano <- sprintf("%dM%02d", y - 1, m)
        ap <- grepl(aprox, xl, perl = TRUE)
        if (v >= 1e7) {                                   # el total del sistema
            o <- total[[mes]]; dec <- if (grepl(",", cs)) 1e5 else 1e6
            ok <- abs(v - o) <= dec / 2 || (ap && abs(v - o) <= dec)
            que <- "total de afiliados"
        } else if (grepl(paste0("[úu]ltimo a[ñn]o|hace un ",
                                "a[ñn]o|interanual|en un a[ñn]o"), xl)) {
            if (is.na(total[hace_un_ano])) { n[["sin_regla"]] <-
                n[["sin_regla"]] + 1L; next }
            o <- total[[mes]] - total[[hace_un_ano]]
            ok <- abs(v - o) / abs(o) <= if (ap) .1 else .02
            que <- "variación interanual"
        } else if (grepl(paste0("\\bm[áa]s\\b|suma|sum[óo]|gan[aó]|nuevos|",
                                "aument|crec|cre[óo]"), xl) && v < 1e6) {
            if (is.na(total[previo])) { n[["sin_regla"]] <- n[["sin_regla"]] +
                1L; next }
            o <- total[[mes]] - total[[previo]]
            ok <- abs(v - o) / abs(o) <= if (ap) .1 else .02
            que <- "variación mensual"
        } else { n[["sin_regla"]] <- n[["sin_regla"]] + 1L; next }
        estado <- if (ok) "coincide" else "no_coincide"
        afirmacion_contrastar(con, a$id[k], estado, doc,
                              sprintf(paste0("Dice %s (%s); según la ",
                                             "Seguridad Social, %s es %s ",
                                             "afiliados medios en %s (total ",
                                             "del sistema)."),
                                      cs, que,
                                          if (que == "total de afiliados")
                                          "el total" else "la variación",
                                          format(round(o), big.mark = ".",
                                                 decimal.mark = ","), mes),
                                                 autor = autor)
        n[[estado]] <- n[[estado]] + 1L
    }
    rep <- 0L   # sin propagar al grupo (no es la misma frase)
    message(sprintf(paste0("Afiliación: %d datos · %d coinciden · %d no ",
                           "coinciden · %d sin regla · %d repeticiones del ",
                           "mismo dato"),
                    nrow(a), n[["coincide"]], n[["no_coincide"]],
                        n[["sin_regla"]], rep))
    invisible(n)
}

#' Contrastar los datos del salario mínimo con los reales decretos del BOE
#'
#' Archiva el Real Decreto 126/2026 (SMI 2026: 1.221 euros/mes en 14 pagas) y el
#' 1077/2017 (SMI 2018: 735,90 euros/mes), por su texto en boe.es
#' (diario_boe/txt.php, permitido por robots.txt; el BOE prohíbe xml.php y la
#' búsqueda). Solo frases sobre el SMI de España en vigor, dichas desde 2026:
#' las propuestas, previsiones y peticiones («piden», «recomienda»,
#' «situaría», «2027»…) quedan pendientes. Cada cantidad en euros entre 700 y
#' 2.000 debe ser el SMI vigente (±1 euro) o, si la frase habla de 2018 o de la
#' llegada de Sánchez, el de 2018; un porcentaje «desde 2018» debe ser la subida
#' real (65,9 %, ±1 punto). Una cifra que no cuadra hace «no coincide».
#'
#' Solo se juzgan las cifras
#' pegadas a «salario mínimo»/«SMI» (70 caracteres); una cifra mayor que el SMI
#' vigente es una propuesta o una cantidad distinta (1.286 para 2027, 1.240,
#' 1.400 de salario más frecuente…) y una menor del 85 % o igual a un SMI de
#' otro año (modelo/contraste/smi_boe.csv: 950, 1.184, 736 sin «2018») es
#' histórica: sin regla. Solo «no coincide» una cifra entre 1.037 y 1.221 que no
#' es de otro año (p. ej. 1.121). Cifras redondeadas («1.200», «1.250») valen
#' con ±25. Un «60 % desde 2018» que cuadra con el SMI de 2025 (60,9 %) queda
#' sin regla. Pasados al pretérito («fue a 950», «estaba en») y dichas antes de
#' marzo de 2026 (RD 126/2026 en transición): sin regla. Sin propagar al grupo.
#' @export
contraste_smi <- function(con, autor = "regla:smi-v3") {
    rd <- list(c(id = "BOE-A-2026-3815",
                 t =
                 paste0("Real Decreto 126/2026, por el que se fija el salario ",
                        "mínimo interprofesional para 2026")),
               c(id = "BOE-A-2017-15848",
                 t =
                 paste0("Real Decreto 1077/2017, por el que se fija el ",
                        "salario mínimo interprofesional para 2018")))
    doc <- vapply(rd, function(r) {
        u <- paste0("https://www.boe.es/diario_boe/txt.php?id=", r[["id"]])
        acervo_registrar(con, "BOE", u, r[["t"]],
                         serie = "Salario mínimo interprofesional",
                         ext = "html", pagina = u)
    }, character(1))
    smi <- 1221; smi18 <- 735.9; subida <- round(100 * (smi / smi18 - 1), 1)
    hist <- utils::read.csv(file.path(.raiz(), "modelo/contraste/smi_boe.csv"),
                            stringsAsFactors = FALSE, encoding = "UTF-8")
    histf <- utils::read.csv(file.path(.raiz(), "modelo/contraste/smi_boe.csv"),
                             stringsAsFactors = FALSE, encoding = "UTF-8")
    hist <- hist[hist$euros_mes != smi, ]
    smi25 <- hist$euros_mes[hist$anio == 2025]
    subida25 <- round(100 * (smi25 / smi18 - 1), 1)
    DBI::dbExecute(con, "UPDATE afirmacion
        SET estado = 'pendiente', documento_id = NULL, nota_contraste = NULL,
            contrastado_por = NULL
        WHERE contrastado_por = ? AND verificado_por IS NULL",
        params = list(autor))
    a <- DBI::dbGetQuery(con, "
        SELECT a.id, a.literal, substr(COALESCE(p.publicado_en,
                a.fecha_dicho, a.creado_en),
            1, 10) AS emision
        FROM afirmacion a
        JOIN afirmacion_grupo g ON g.afirmacion_id = a.id
        LEFT JOIN transcripcion tr ON tr.id = substr(a.origen_id, 1,
            instr(a.origen_id, '#') - 1)
        LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id
        WHERE g.indicador = 'salario mínimo' AND a.estado = 'pendiente' AND
            a.contrastado_por IS NULL")
    a <- a[!duplicated(a$id), ]
    a$literal <- .norm_miles(a$literal)
    futuro <-
        paste0("\\b(pid[eo]n?|piden|reclam|plante|propon|propuesta|recomiend|",
               "recomienda|supondr|situar[íi]a|quedar[íi]a|llevar|alcanzar|",
               "subir|suba|pr[óo]ximo|a[ñn]o que viene|2027|si ",
               "ganas|podr[íi]a|argentina|europa|aqu[íi]|elevar[áa]?|eleva|",
               "brecha|pobreza|desigualdad|paro|desempleo|pensi[óo]n|n[óo]mina|",
               "estar[íi]amos hablando|brutos|netos?|por debajo del smi|",
               "elevar|acerc|a partir de enero|situar|objetivo)")
    pasado <-
        paste0("\\b(fue a|firm[óo]|firmaron|ven[íi]amos|ven[íi]a|estaba|hasta ",
               "ahora|congelado|primera subida|hab[íi]an|tendr[íi]a que ",
               "haber|coste|cuesta|alquiler|pisos?|empleador|camarero|",
               "socorrista|m[áa]s frecuente)")
    # el porcentaje debe ser el de la subida del SMI: con otra magnitud
    # («el 65,8 % de las mujeres», «un 29 % en términos reales») no se compara
    otra_mag <- paste0("mujer|hombre|beneficiari|perciben|t[ée]rminos ",
                       "reales|\\breales?\\b|trabajadores que|cotiz|ocupad")
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    for (k in seq_len(nrow(a))) {
        x <- a$literal[k]; xl <- tolower(x)
        if (!grepl("salario m[íi]nimo|\\bsmi\\b", xl) ||
            grepl(futuro, xl, perl = TRUE) ||
            a$emision[k] < paste0(substr(a$emision[k], 1, 4), "-03-01")) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L; next }
        # SMI vigente el año en que se dijo (RD publicado antes de marzo), no
        # el último: nunca un dato posterior a la fecha
        yk <- as.integer(substr(a$emision[k], 1, 4))
        fila <- histf[histf$anio == yk, ]
        if (!nrow(fila)) { n[["sin_regla"]] <- n[["sin_regla"]] + 1L; next }
        smi <- fila$euros_mes[1]
        subida <- round(100 * (smi / smi18 - 1), 1)
        hist <- histf[histf$euros_mes != smi, ]
        smi25 <- histf$euros_mes[histf$anio == yk - 1]
        subida25 <- round(100 * (smi25 / smi18 - 1), 1)
        doc_k <- if (yk == 2026) doc[1] else acervo_registrar(con, "BOE",
            paste0("https://www.boe.es/diario_boe/txt.php?id=", fila$boe_id[1]),
            paste0(fila$norma[1], ", por el que se fija el salario mínimo ",
                   "interprofesional para ", yk),
            serie = "Salario mínimo interprofesional", ext = "html",
            pagina = paste0("https://www.boe.es/diario_boe/txt.php?id=",
                            fila$boe_id[1]))
        eu <- regmatches(xl,
                         gregexpr(paste0("\\d{1,3}(\\.\\d{3})*(,\\d+)?(",
                                         "?=\\s*euros)|(?<=hasta los |de los ",
                                         "|pasando de |de )\\d\\.?\\d{3}\\b"),
                                             xl, perl = TRUE))[[1]]
        # «desde los 950»: el punto de partida solo se comprueba si es 2018
        ini <- regmatches(xl,
                          gregexpr(paste0("(?<=desde los |pasando de ",
                                          ")(\\d\\.\\d{3}|\\d{3,4})\\b"), xl,
                                              perl = TRUE))[[1]]
        if (!grepl("2018|s[áa]nchez lleg", xl)) eu <- setdiff(eu, ini)
        # «de 735 euros en 2018 a 1.286»: la cifra tras «a» (el valor
        # actual) también se comprueba cuando la frase parte de 2018
        if (grepl("2018|s[áa]nchez lleg", xl))
            eu <- c(eu, regmatches(xl, gregexpr("(?<= a )\\d\\.?\\d{3}\\b",
                                                xl, perl = TRUE))[[1]])
        eu <- as.numeric(sub(",", ".", gsub("\\.", "", eu)))
        eu <- eu[eu >= 700 & eu <= 2000]
        # solo las cifras pegadas a «salario mínimo»/«SMI» (70 caracteres) y no
        # el coste, el alquiler o el sueldo de otro oficio
        de18 <- grepl("2018|s[áa]nchez lleg", xl)
        pos_smi <- gregexpr("salario m[íi]nimo|\\bsmi\\b", xl, perl = TRUE)[[1]]
        cerca_smi <- function(v) { f <- format(v, big.mark = ".",
                                               decimal.mark = ",", trim = TRUE)
                                               g <- format(v, trim = TRUE)
            r <- unlist(lapply(unique(c(f, g, sub("\\.", "", f),
                                        sub("\\.", "", g))),
                               function(z) gregexpr(z, xl, fixed = TRUE)[[1]]))
            r <- r[r > 0]
            length(r) > 0 &&
            any(vapply(r, function(p) any(abs(p - pos_smi) <= 120), NA)) }
        eu <- eu[vapply(eu, cerca_smi, NA)]
        if (!de18 && grepl(pasado, xl, perl = TRUE)) eu <- numeric(0)
        # de otro año: una cifra que es un SMI histórico (950, 1.184…) o menor
        # del 85 % del vigente no se contrasta; mayor es una propuesta
        otro_ano <- eu[eu != smi &
                       (eu > smi + 1 | eu < 0.85 * smi |
                        eu %in% hist$euros_mes)]
        # con «de 735 en 2018 a 1.286» la cifra
        # mayor que el SMI vigente es la del presente, no una propuesta: se
        # conserva para que cuente como «no cuadra»
        if (!de18) eu <- setdiff(eu, otro_ano) else eu <- setdiff(eu,
            otro_ano[!(abs(otro_ano - smi18) < 1) & !(otro_ano > smi + 1)])
        pc <- as.numeric(sub(",", ".",
                             regmatches(xl,
                                        gregexpr(paste0("\\d+(,\\d+)?(?=\\s*(",
                                                        "%|por ciento))"), xl,
                                                            perl = TRUE))[[1]]))
        if (!length(eu) &&
            !(length(pc) && de18)) { n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                                     next }
        if (length(pc) && !de18) { n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                                   next }
        if (length(pc) && (length(pc) > 1 ||
                           grepl(otra_mag, xl, perl = TRUE))) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L; next }
        # un porcentaje «desde 2018» que no es el de hoy pero sí el del SMI de
        # 2025 (60,9 %) es una cifra vieja, no un error: sin regla
        if (length(pc) &&
            any(abs(pc - subida) > 1 &
                abs(pc - subida25) <=
                1)) { n[["sin_regla"]] <- n[["sin_regla"]] + 1L; next }
        tolsmi <- ifelse(eu %% 50 == 0, 25, 1)
        mal <- c(eu[!(abs(eu - smi) <= tolsmi | (de18 & abs(eu - smi18) < 1))],
                 pc[abs(pc - subida) > 1])
        estado <- if (length(mal)) "no_coincide" else "coincide"
        nota <-
            sprintf(paste0("El BOE fija el SMI de %d en %s euros/mes en 14 ",
                           "pagas (%s)%s.%s"), yk,
                               format(smi, big.mark = ".", decimal.mark = ","),
                               fila$norma[1],
                        if (de18)
                            sprintf(paste0("; en 2018 era de 735,90 (RD ",
                                           "1077/2017): una subida del %s %%"),
                                               format(subida,
                                               decimal.mark = ",")) else "",
                        if (length(mal)) sprintf(" No cuadra: %s.",
                                                 paste(format(mal,
                                                 big.mark = ".",
                                                 decimal.mark = ","),
                                                 collapse = ", ")) else "")
        afirmacion_contrastar(con, a$id[k], estado,
                              if (de18) doc[2] else doc_k, nota, autor = autor)
        n[[estado]] <- n[[estado]] + 1L
    }
    rep <- 0L   # sin propagar al grupo (no es la misma frase)
    message(sprintf(paste0("SMI: %d datos · %d coinciden · %d no coinciden · ",
                           "%d sin regla · %d repeticiones del mismo dato"),
                    nrow(a), n[["coincide"]], n[["no_coincide"]],
                        n[["sin_regla"]], rep))
    invisible(n)
}

#' Contrastar «un pueblo de N habitantes» con el padrón municipal del INE
#'
#' Descarga y archiva la tabla 29005 del INE (cifras oficiales del padrón por
#' municipio) y toma el último año publicado. Para cada dato pendiente del grupo
#' «población y migración» con «N habitantes» y el nombre de un solo municipio
#' español antes de la cifra (el más cercano; nombre único en España, de cuatro
#' letras o más, escrito con mayúscula; «Yébenes, Los» se lee «Los Yébenes»),
#' compara N con el padrón: coincide si la diferencia es del 5 % o menos (10 %
#' con «unos», «casi», «poco más de»…). Islas, comarcas y ciudades de otros
#' países quedan pendientes.
#'
#' Criterio común de redondeo (exacta y redonda ±5 %, aproximativo ±10 %,
#' «más de/menos de» desigualdad); «no supera»/«menos de» es un tope; si el
#' nombre es
#' una provincia precedido de «pueblo de», «sur de»… o si la frase nombra
#' después de la cifra otro lugar («habitantes de Los Nietos», «del municipio de
#' Piedralaves») o está a más de 45 caracteres del nombre, sin regla; también
#' sin regla: apellidos («Javier Bastida»), el verbo «mira», complejos de
#' viviendas, pasados («tenía»), años anteriores a 2020 y comparaciones
#' («similar a», «pegada a»).
#' @export
contraste_municipios <- function(con, autor = "regla:padron-v6") {
    url <- "https://www.ine.es/jaxiT3/files/t/es/csv_bdsc/29005.csv"
    doc <- acervo_registrar(con, "INE", paste0(url, "#", format(Sys.Date())),
                            sprintf(paste0("Cifras oficiales del padrón por ",
                                           "municipio (tabla 29005, ",
                                           "descargada el %s)"),
                                               format(Sys.Date())),
        serie = "Padrón municipal", ext = "csv",
            pagina = "https://www.ine.es/jaxiT3/Tabla.htm?t=29005")
    ruta <- DBI::dbGetQuery(con,
                            paste0("SELECT f.ruta_archivo FROM ",
                                   "acervo_documento d JOIN fuente f ON f.id ",
                                   "= d.fuente_id WHERE d.id = ?"),
                                       params = list(doc))$ruta_archivo
    t <- utils::read.csv2(ruta, encoding = "UTF-8", stringsAsFactors = FALSE,
                          check.names = FALSE, colClasses = "character")
    names(t) <- c("municipio", "sexo", "periodo", "valor")
    t <- t[t$sexo == "Total", ]
    t$valor <- as.numeric(gsub("\\.", "", t$valor))
    t$nombre <- sub("^\\d+ ", "", t$municipio)
    # «Yébenes, Los» → «Los Yébenes»; «Urdazubi/Urdax» → los dos nombres
    t$nombre <- sub("^(.*), (El|La|Los|Las|L'|Les|Es|Sa|Ses|O|A|Os|As)$",
                    "\\2 \\1", t$nombre)
    # padrón de 1 de enero del año anterior a la fecha en que se dijo (el del
    # año en curso aún no era oficial); nunca uno posterior
    anos <- sort(unique(t$periodo))
    t0 <- t[t$periodo == max(anos), ]
    nom <- do.call(rbind, lapply(seq_len(nrow(t0)), function(i)
        data.frame(nombre = trimws(strsplit(t0$nombre[i], "/")[[1]]),
                   municipio = t0$municipio[i], valor = t0$valor[i])))
    nom <- nom[nchar(nom$nombre) >= 4 &
               !nom$nombre %in% nom$nombre[duplicated(nom$nombre)], ]
    # nombres que en una frase suelen ser otra cosa (la región, el país, un
    # nombre de pila). «Rioja», «Andorra» y «Cristina»
    # daban «no coincide» falsos.
    nom <- nom[!nom$nombre %in% c("Rioja", "Andorra", "Cristina", "Mira"), ]
    DBI::dbExecute(con, "UPDATE afirmacion
        SET estado = 'pendiente', documento_id = NULL, nota_contraste = NULL,
            contrastado_por = NULL
        WHERE contrastado_por = ? AND verificado_por IS NULL",
        params = list(autor))
    a <- DBI::dbGetQuery(con, "
        SELECT a.id, a.literal, substr(COALESCE(p.publicado_en,
                a.fecha_dicho, a.creado_en), 1, 10) AS emision
        FROM afirmacion a
        JOIN afirmacion_grupo g ON g.afirmacion_id = a.id
        LEFT JOIN transcripcion tr ON tr.id = substr(a.origen_id, 1,
            instr(a.origen_id, '#') - 1)
        LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id
        WHERE g.indicador = 'población y migración' AND a.estado = 'pendiente'
            AND a.contrastado_por IS NULL")
    a <- a[!duplicated(a$id) & grepl("habitantes", a$literal), ]
    a$literal <- .norm_miles(a$literal)
    aprox <-
        paste0("\\b(casi|unos|unas|apenas|cerca de|alrededor de|poco m[áa]s ",
               "de|poco menos de|m[áa]s de|menos de|en torno a|del orden ",
               "de)\\b")
    # nombres de municipio en la frase, como palabra entera; si uno está dentro
    # de otro, vale el largo
    municipios_en <- function(x) {
        m <- nom$nombre[vapply(nom$nombre,
                               function(z) grepl(z, x, fixed = TRUE),
                               logical(1))]
        m <- m[vapply(m,
                      function(z) grepl(paste0("(?<!\\p{L})\\Q", z,
                                               "\\E(?!\\p{L})"), x,
                                        perl = TRUE), logical(1))]
        m[!vapply(m, function(z) any(m != z & grepl(z, m, fixed = TRUE)),
                  logical(1))]
    }
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    for (k in seq_len(nrow(a))) {
        x <- a$literal[k]
        cs <- regmatches(x,
                         gregexpr("\\d{1,3}(\\.\\d{3})+|\\d+(?=\\s+habitantes)",
                                  x, perl = TRUE))[[1]]
        hab <- regmatches(x,
                          regexpr(paste0("(\\d{1,3}(\\.\\d{3})+|\\d+)(",
                                         "?=\\s+habitantes)"), x, perl = TRUE))
        # el municipio que vale es el último nombrado antes de la cifra
        mu <- municipios_en(x)
        p_hab <- regexpr("(\\d{1,3}(\\.\\d{3})+|\\d+)(?=\\s+habitantes)", x,
                         perl = TRUE)
        pos <- vapply(mu,
                      function(z) { r <- gregexpr(z, substr(x, 1, p_hab - 1),
                                                  fixed = TRUE)[[1]]
                                                  max(r) }, numeric(1))
        # fuera: parte de un nombre más largo («Badía del Vallés») y, si hay
        # otro municipio, la provincia («Pozuelo de Alarcón, en Madrid»)
        pre <- vapply(mu,
                      function(z) substr(x, max(1, pos[[z]] - 25),
                                         pos[[z]] - 1), character(1))
        mu <- mu[pos > 0 &
                 !grepl("\\p{Lu}\\p{Ll}+ (de|del|de la|de los|de las) $", pre,
                        perl = TRUE)]
        if (length(mu) > 1) mu <- mu[!grepl(paste0("^(", .PROVINCIAS, ")$"),
                                            mu)]
        # «habitantes del municipio de Piedralaves»: el sujeto es
        # el nombre que va detrás de la cifra
        tras_mun <- regmatches(x,
                               regexec(paste0("\\shabitantes (?:del|de la) ",
                                              "(?:municipio|pueblo|localidad|",
                                              "ciudad) (?:de |de la ",
                                              ")?(\\p{Lu}[\\p{L} ]+)"), x,
                                                  perl = TRUE))[[1]]
                                                  tras_mun <- tras_mun[-1]
        if (length(tras_mun)) { mu2 <- municipios_en(tras_mun)
                                mu2 <- mu2[startsWith(tras_mun, mu2)]
            if (length(mu2)) { mu <- mu2[1]
                               pos[mu] <- p_hab - 1 } else mu <- character(0) }
        mu <- if (length(mu)) mu[which.max(pos[mu])] else character(0)
        # la cifra es de otro lugar nombrado después («2.000
        # habitantes de Los Nietos», que no es municipio)
        tras_otro <- regmatches(x,
                                regexec(paste0("\\shabitantes (?:en|de|del) ",
                                               "((?:la |el |los |las ",
                                               ")?\\p{Lu}[\\p{L}]+(?: ",
                                               "\\p{Lu}[\\p{L}]+)*)"), x,
                                                   perl = TRUE))[[1]]
                                                   tras_otro <- tras_otro[-1]
        if (length(tras_otro) && length(mu) &&
            !any(startsWith(tras_otro, nom$nombre))) mu <- character(0)
        # provincia o región, no municipio: «pueblo de Soria», «sur
        # de Ávila»; y un apellido: «Javier Bastida»
        if (length(mu) && grepl(paste0("^(", .PROVINCIAS, ")$"), mu)) {
            pre30 <- substr(x, max(1, pos[[mu]] - 40), pos[[mu]] - 1)
            if (grepl(paste0("(pueblo|pueblito|pueblecito|aldea|localidad|",
                             "municipio|villa|poblaci[óo]n|pedan[íi]a)( ",
                             "\\p{L}+)?( de| en| del)\\s*$|(sur|norte|este|",
                             "oeste|interior|centro) de\\s*$|",
                             "provincia de\\s*$"),
                      pre30, ignore.case = TRUE, perl = TRUE))
                mu <- character(0)
        }
        # «Perales del Río» no es «Perales»: el nombre sigue con
        # «de/del + Mayúscula»
        if (length(mu) &&
            grepl("^ (de|del|de la|de los|de las) \\p{Lu}",
                  substr(x, pos[[mu]] + nchar(mu), pos[[mu]] + nchar(mu) + 15),
                  perl = TRUE)) mu <- character(0)
        # una capital de provincia con una cifra veinte veces menor
        # es un pueblo de esa provincia («Vega de Espinadera, en León, de
        # 2.000»)
        if (length(mu) && grepl(paste0("^(", .PROVINCIAS, ")$"), mu) &&
            length(hab) == 1 &&
            as.numeric(gsub("\\.", "", hab)) < 0.25 *
                            nom$valor[nom$nombre == mu][1]) mu <- character(0)
        if (length(mu) &&
            grepl("(?<=[a-záéíóúñ,] )\\p{Lu}\\p{Ll}+ $",
                  substr(x, 1, pos[[mu]] - 1), perl = TRUE)) mu <- character(0)
        # o justo detrás: «80.000 habitantes de Ceuta»
        tras <- regmatches(x,
                           regexpr(paste0("(?<=\\shabitantes (en|de) ",
                                          ")\\p{Lu}[\\p{L} ]+"), x,
                                              perl = TRUE))
        if (!length(mu) && length(tras)) { mu <- municipios_en(tras)
                                           mu <- mu[startsWith(tras, mu)]
                                           if (length(mu)) pos[mu] <- p_hab }
        # «170000 habitantes de Ceuta y Melilla»: la cifra es de los dos
        if (length(mu) && grepl(paste0("habitantes (de|en) (la |el )?\\p{Lu}",
                "[\\p{L}]+( y | e )\\p{Lu}"), x, perl = TRUE))
            mu <- character(0)
        # los mismos descartes de nombre incompleto y de provincia
        # para el nombre hallado detrás de la cifra
        if (length(mu) && length(hab) == 1 &&
            grepl(paste0("^(", .PROVINCIAS, ")$"), mu) &&
            as.numeric(gsub("\\.", "", hab)) < 0.25 *
                            nom$valor[nom$nombre == mu][1]) mu <- character(0)
        if (length(mu) &&
            grepl(paste0("\\b\\Q", mu,
                         "\\E (de|del|de la|de los|de las) \\p{Lu}"), x,
                  perl = TRUE)) mu <- character(0)
        # el municipio, cerca de la cifra y sin un «cercano a», «junto a»… que
        # hable de otro sitio
        # «un municipio cercano a Pamplona con 11.000 habitantes»: la cifra es
        # del sujeto anterior, no de Pamplona
        if (length(mu) &&
            grepl(paste0("(cercan[oa]s?|pr[óo]xim[oa]s?|junto|pegad[oa]s?|",
                         "colindante|lim[íi]trofe|cerca|afueras|alrededores)",
                         "( a| de| al)?( la| el| los| las)?\\s*$"),
                  substr(x, max(1, pos[[mu]] - 40), pos[[mu]] - 1),
                  ignore.case = TRUE, perl = TRUE)) mu <- character(0)
        if (length(mu) &&
            (p_hab - pos[[mu]] > 90 ||
             grepl(paste0("cercan|junto|como |kil[óo]metros|al lado|pues ",
                          "con|pegad[ao] a|similar a|parecid|igual ",
                          "que|equivalente|limita|fronteriz|colindant"),
                              substr(x, pos[[mu]], p_hab),
                              ignore.case = TRUE) ||
                                 p_hab - (pos[[mu]] + nchar(mu)) > 45))
            mu <- character(0)
        # no es el padrón: «pierde 2.500 habitantes al año»
        # (variación); un adjetivo de otra región («localidad valenciana»); y
        # otro nombre propio entre el municipio y la cifra («Pinos Puente y yo
        # de Caparacena, un pueblecillo de 60 habitantes»)
        entre <- if (length(mu) == 1 && length(p_hab) == 1) substr(x,
            pos[[mu]] + nchar(mu), p_hab - 1) else ""
        if (length(hab) != 1 || length(mu) != 1 || length(cs) != 1 ||
            grepl(paste0("\\b(isla|comarca|provincia|zona|regi[óo]n)\\b|por ",
                         "(cada )?[\\d.]* ?(mil |100\\.000 )?habitantes?|por ",
                         "habitante"), x, ignore.case = TRUE, perl = TRUE) ||
            grepl(paste0("\\b(pierde|pierden|perdi[óo]|gana|ganan|gan[óo]|al ",
                         "a[ñn]o|cada a[ñn]o|por a[ñn]o|valencian[oa]|",
                         "catal[áa]n|catalan[ae]s?|andaluz|andaluza|gallego|",
                         "gallega|vasc[oa]|madrile[ñn][oa]|canari[oa]|arag[oó]",
                         "nes[a]?|extreme[ñn][oa]|manchego|manchega)\\b"), x,
                             ignore.case = TRUE, perl = TRUE) ||
            grepl("(?<![.?!]\\s)\\b\\p{Lu}\\p{Ll}{3,}", entre, perl = TRUE) ||
            grepl(paste0("\\b(complex|complejo|bloque|edificio|urbanizaci|",
                         "barrio|distrito|pedan[íi]a|residencia|siglo|checas?|guerra|hace ",
                         "a[ñn]os|hist[óo]ric|evacu\\w+|desaloj\\w+|",
                         "confinad\\w+|damnificad\\w+|afectad\\w+|",
                         "desplazad\\w+)|\\b(1[0-9]{3}|20[01]\\d)\\b"), x,
                             ignore.case = TRUE, perl = TRUE) ||
            grepl("\\b(ten[íi]a|tuvo|hab[íi]a|imagin\\w+)\\b",
                  substr(x, 1, p_hab), ignore.case = TRUE, perl = TRUE)) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L; next }
        # valor del padrón del año de referencia (año anterior al dicho)
        ano <- as.character(as.integer(substr(a$emision[k], 1, 4)) - 1L)
        if (!ano %in% anos) { n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                              next }
        v <- as.numeric(gsub("\\.", "", hab)); m <- nom[nom$nombre == mu, ]
        m$valor <- t$valor[t$periodo == ano &
                           t$municipio == m$municipio[1]][1]
        if (is.na(v) || !nrow(m) ||
            is.na(m$valor[1])) { n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                                 next }
        # criterio común de redondeo
        # (R/contraste_tolerancia.R); «más de/menos de» como desigualdad
        # solo el texto pegado a la cifra («menos de uno cada mes» no es suyo)
        cmp <- tolerancia_comparar(v, m$valor,
            substr(x, max(1, p_hab - 35), p_hab + nchar(hab) + 10))
        ok <- cmp$ok
        estado <- if (ok) "coincide" else "no_coincide"
        afirmacion_contrastar(con, a$id[k], estado, doc,
                              sprintf(paste0("Dice %s habitantes en %s; el ",
                                             "padrón (INE, 1 de enero de %s) ",
                                             "da %s (%s). Criterio: %s."),
                                      hab, mu, ano,
                                          format(m$valor, big.mark = ".",
                                                 decimal.mark = ","),
                                                 m$municipio, cmp$motivo),
                                                 autor = autor)
        n[[estado]] <- n[[estado]] + 1L
    }
    # sin propagar al grupo: «150.000 habitantes» puede ser otro sitio en otra
    # frase
    message(sprintf(paste0("Padrón: %d datos con «habitantes» · %d coinciden ",
                           "· %d no coinciden · %d sin regla"),
                    nrow(a), n[["coincide"]], n[["no_coincide"]],
                        n[["sin_regla"]]))
    invisible(n)
}

# =============================================================================
# Series para comprobar promesas de los programas (notas/plan_cifras.md).
# Cada documento se archiva en el acervo con su sha256; las
# descargas usan el User-Agent del proyecto, una pausa entre peticiones y
# respetan robots.txt (BOE: solo diario_boe/txt.php; INE: csv_bdsc).
#   serie_epa_empleo()  →  EPA, tasa de empleo de 16 a 64 años (INE, tabla
#                          65306)
#   serie_smi()         →  SMI de cada año (reales decretos,
#                          modelo/contraste/smi_boe.csv)
#   serie_pensiones()   →  revalorización general de las pensiones
#                          (modelo/contraste/pensiones_boe.csv)
# =============================================================================


# Descarga con el User-Agent del proyecto en la ruta que usa acervo_registrar()
# (que entonces no vuelve a descargar) y registra el documento.
.serie_archivar <- function(con, organismo, url, titulo, serie, ext, pagina,
                            descarga = url, pausa = 3) {
    ya <- DBI::dbGetQuery(con,
                          paste0("SELECT d.id, f.ruta_archivo FROM ",
                                 "acervo_documento d LEFT JOIN fuente f ON ",
                                 "f.id = d.fuente_id WHERE d.url = ?"),
                                     params = list(url))
    if (nrow(ya)) {
        # un archivo ya registrado pero truncado (la descarga se
        # cortó) se rechaza al usarlo, no al leerlo
        if (!is.na(ya$ruta_archivo[1]) &&
            !.archivo_valido(ya$ruta_archivo[1],
                             ext)) stop(.descarga_invalida(url,
                             "el archivo archivado está incompleto o dañado"))
        return(ya$id[1])
    }
    d <- file.path("fuentes/ACERVO", gsub("[^A-Za-z0-9]+", "_", organismo))
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
    ruta <- file.path(d, paste0(digest::digest(url, algo = "md5"), ".", ext))
    if (file.exists(ruta) && !.archivo_valido(ruta, ext)) unlink(ruta)
    if (!file.exists(ruta)) {
        Sys.sleep(pausa)
        httr2::request(descarga) |> httr2::req_user_agent(.UA_PROYECTO) |>
            httr2::req_timeout(300) |>
            httr2::req_retry(max_tries = 3) |> httr2::req_perform(path = ruta)
        # validar antes de registrar: una descarga cortada no se archiva (ni se
        # reintenta en cada pasada; ver .of_doc)
        if (!.archivo_valido(ruta, ext)) { unlink(ruta)
                                           stop(.descarga_invalida(url,
                                           paste0("la descarga llegó ",
                                                  "incompleta o no es del ",
                                                  "tipo esperado"))) }
    }
    acervo_registrar(con, organismo, url, titulo, serie = serie, ext = ext,
                     pagina = pagina)
}

.descarga_invalida <- function(url, motivo)
    structure(class = c("descarga_invalida", "error", "condition"),
              list(message = sprintf("descarga no válida (%s): %s",
                                     sub("#.*$", "", url), motivo),
                   call = NULL))

# ¿El archivo tiene la estructura de su tipo? Solo comprueba lo que se puede
# saber sin interpretarlo: xlsx/zip (firma PK y directorio central legible), xls
# (firma OLE), pdf (firma) y json (sintaxis). Otros tipos: basta con que no esté
# vacío. Se recuerda el resultado por ruta, tamaño y fecha.
.AV <- new.env()
.archivo_valido <- function(ruta, ext = tools::file_ext(ruta)) {
    if (!file.exists(ruta)) return(FALSE)
    fi <- file.info(ruta); k <- paste(ruta, fi$size, as.numeric(fi$mtime))
    if (!is.null(.AV[[k]])) return(.AV[[k]])
    if (is.na(fi$size) || fi$size == 0) return(.AV[[k]] <- FALSE)
    ext <- tolower(sub("^\\.", "", ext)); sig <- readBin(ruta, "raw", 8)
    ok <- switch(ext,
        xlsx = , xlsm = , zip = identical(sig[1:2], as.raw(c(0x50, 0x4b))) &&
            tryCatch(nrow(utils::unzip(ruta, list = TRUE)) > 0,
                     error = function(e) FALSE, warning = function(w) FALSE),
        xls = identical(sig[1:4], as.raw(c(0xd0, 0xcf, 0x11, 0xe0))),
        pdf = identical(sig[1:4], as.raw(c(0x25, 0x50, 0x44, 0x46))),
        json = isTRUE(tryCatch(jsonlite::validate(readChar(ruta, fi$size,
            useBytes = TRUE)), error = function(e) FALSE)),
        TRUE)
    .AV[[k]] <- ok
}

# robots.txt del BOE (lector común .robots_url_ok(), R/fuentes_red.R): ids
# cuya página diario_boe/txt.php no se puede pedir.
.boe_robots_excluidos <- function(ids) {
    u <- paste0("https://www.boe.es/diario_boe/txt.php?id=", ids)
    ids[!vapply(u, function(x) isTRUE(.robots_url_ok(x)), NA)]
}

.boe_texto <- function(ruta) {
    x <- paste(readLines(ruta, warn = FALSE, encoding = "UTF-8"),
               collapse = " ")
    x <- gsub("<[^>]+>", " ", x)
    x <- gsub("&nbsp;|[\\x{00a0}\\x{2009}\\x{202f}]", " ", x, perl = TRUE)
    gsub("\\s+", " ", x)
}

# Tabla pública (modelo/contraste/*.csv) → documentos del BOE archivados. Cada
# fila se da por buena solo si su fragmento literal (`texto`) aparece en el
# documento archivado; si no, `verificado` = FALSE y la regla no la usa.
.boe_serie <- function(con, csv, serie, pausa = 3) {
    t <- utils::read.csv(csv, stringsAsFactors = FALSE, encoding = "UTF-8",
                         na.strings = "")
    fuera <- .boe_robots_excluidos(t$boe_id)
    if (length(fuera)) stop("robots.txt del BOE excluye: ",
                            paste(fuera, collapse = ", "))
    t$documento_id <- NA_character_; t$verificado <- FALSE
    for (i in seq_len(nrow(t))) {
        u <- paste0("https://www.boe.es/diario_boe/txt.php?id=", t$boe_id[i])
        t$documento_id[i] <- .serie_archivar(con, "BOE", u,
                                             sprintf("%s (%s, %s)", t$norma[i],
                                             serie, t$anio[i]), serie, "html",
                                             u, pausa = pausa)
        ruta <- DBI::dbGetQuery(con,
                                paste0("SELECT f.ruta_archivo FROM ",
                                       "acervo_documento d JOIN fuente f ON ",
                                       "f.id = d.fuente_id WHERE d.id = ?"),
                                params = list(t$documento_id[i]))$ruta_archivo
        t$verificado[i] <- !is.na(t$texto[i]) &&
            grepl(t$texto[i], .boe_texto(ruta), fixed = TRUE)
    }
    if (any(!t$verificado)) warning(serie,
                                    ": sin el fragmento en el documento: ",
                                    paste(t$anio[!t$verificado],
                                          collapse = ", "))
    t
}

#' Serie del SMI de cada año (reales decretos del BOE, archivados en el acervo)
#' @export
serie_smi <- function(con, pausa = 3)
    .boe_serie(con,
               file.path(.raiz(), paste0("modelo/contraste/smi_", "boe.csv")),
               "Salario mínimo interprofesional", pausa)

#' Serie de la revalorización general de las pensiones contributivas (BOE)
#' @export
serie_pensiones <- function(con, pausa = 3) .boe_serie(con,
    file.path(.raiz(), "modelo/contraste/pensiones_boe.csv"),
    "Revalorización de las pensiones", pausa)

#' EPA: tasa de empleo de 16 a 64 años, total nacional, por sexo (INE, tabla
#' 65306)
#'
#' Archiva la descarga del día (una por día, como la 76134 del IPC) y devuelve
#' periodo, sexo y valor, con el id del documento en el atributo «documento».
#' @export
serie_epa_empleo <- function(con) {
    url <- "https://www.ine.es/jaxiT3/files/t/es/csv_bdsc/65306.csv"
    doc <- .serie_archivar(con, "INE", paste0(url, "#", format(Sys.Date())),
                           sprintf(paste0("EPA: tasas de empleo de 16 y más y ",
                                          "de 16 a 64 años por sexo (tabla ",
                                          "65306, descargada el %s)"),
                                              format(Sys.Date())),
                           "EPA tasa de empleo", "csv",
                               "https://www.ine.es/jaxiT3/Tabla.htm?t=65306",
                               descarga = url, pausa = 0)
    ruta <- DBI::dbGetQuery(con,
                            paste0("SELECT f.ruta_archivo FROM ",
                                   "acervo_documento d JOIN fuente f ON f.id ",
                                   "= d.fuente_id WHERE d.id = ?"),
                                       params = list(doc))$ruta_archivo
    t <- utils::read.csv2(ruta, encoding = "UTF-8", stringsAsFactors = FALSE,
                          check.names = FALSE)
    names(t) <- c("ambito", "edad", "sexo", "periodo", "valor")
    t <- t[t$ambito == "Total Nacional" &
           t$edad == "De 16 a 64 años", c("periodo", "sexo", "valor")]
    t$valor <- as.numeric(sub(",", ".", t$valor))
    structure(t, documento = doc)
}
