# =============================================================================
# contraste_relativo.R  —  contraste en cifras relativas (regla:relativo-v1)
#
# Las cifras absolutas, sobre todo de dinero («el gobierno que más ha invertido
# en X», «récord de gasto»), no prueban mejora: el dinero vale menos, hay más
# población, más personas en necesidad. La verificación se hace SIEMPRE también
# en relativo: euros constantes (IPC del INE), por habitante, % del PIB del
# territorio y frente a la media nacional, por año y por gobierno. Reglas
# públicas (autor `regla:relativo-v1`), sin modelo ni API.
#
#   Reglas (editables):  modelo/afirmaciones/cifra_absoluta.csv   qué frases son
#   «absolutas»
#                        modelo/afirmaciones/relativizar.csv       denominadores
#                        por ámbito
#                        modelo/contraste/gobiernos.csv            gobiernos y
#                        presidentes
#                        modelo/contraste/numeradores_relativo.csv importes
#                        oficiales (a mano si el organismo lo veta)
#   Funciones:  relativo_detectar(), relativo_ambito(),
#   relativo_detectadas(con), relativo_denominadores(),
#               relativo_tabla(), relativo_veredicto(), relativo_contrastar(),
#               relativo_exportar()
#   Salida:     data/relativo/contrastes.jsonl (una línea por frase; gana la
#   última) y
#               data/relativo/detectadas.csv
# Conectores nuevos: INE Tempus (DATOS_SERIE): IPC general (tabla 24077), ECP
# población por provincia (tabla 56940) y Contabilidad Regional PIB (tabla
# 80109). Reutilizan .of_doc() (descarga archivada con sha256). robots.txt:
# servicios.ine.es sin robots; sepg.pap.hacienda.gob.es,
# igae.pap.hacienda.gob.es y pap.hacienda.gob.es: «Disallow: /» -> los PGE
# territorializados y la liquidación son SOLO A MANO.
# =============================================================================

.REL_DIR <- "data/relativo"

.rel_csv <- function(f) utils::read.csv(file.path(.raiz(), f),
    stringsAsFactors = FALSE, na.strings = "")

#' Reglas de detección de cifras absolutas
#' (modelo/afirmaciones/cifra_absoluta.csv)
#' @export
relativo_reglas <- function() .rel_csv("modelo/afirmaciones/cifra_absoluta.csv")

#' ¿Qué reglas de cifra absoluta cumple cada texto? (id de regla separados por
#' «;», NA si ninguna)
#' @export
relativo_detectar <- function(texto) {
    R <- relativo_reglas()
    tl <- tolower(texto)
    out <- vapply(seq_along(tl), function(i) {
        ok <- vapply(seq_len(nrow(R)), function(k)
            grepl(R$patron[k], tl[i], perl = TRUE) &&
                (is.na(R$requiere[k]) ||
                    grepl(R$requiere[k], tl[i], perl = TRUE)) &&
                # `requiere`: sujeto público; `excluye`: gasto privado, turismo,
                # recaudación…
                (is.null(R$excluye) || is.na(R$excluye[k]) ||
                    !grepl(R$excluye[k], tl[i], perl = TRUE)), TRUE)
        if (any(ok)) paste(R$id[ok], collapse = ";") else NA_character_
    }, "")
    out
}

#' Ámbito (sanidad, educación, inversión territorial…) y denominadores que se le
#' aplican
#' @export
relativo_ambito <- function(texto) {
    A <- .rel_csv("modelo/afirmaciones/relativizar.csv")
    tl <- tolower(texto)
    lapply(tl, function(x) {
        k <- which(vapply(seq_len(nrow(A)),
            function(i) grepl(A$patron[i], x, perl = TRUE), TRUE))[1]
        as.list(A[k, c("ambito", "denominadores", "necesidad", "series")])
    })
}

#' Afirmaciones de la base que caen en la regla (sin escribir nada)
#' @export
relativo_detectadas <- function(con) {
    a <- DBI::dbGetQuery(con,
        paste0("SELECT id, tipo, estado, literal FROM afirmacion WHERE ",
            "origen_tipo != 'comentario_yt'"))
    r <- relativo_detectar(a$literal)
    a$regla_abs <- r
    a <- a[!is.na(r), ]
    a$ambito <- vapply(relativo_ambito(a$literal), function(z) z$ambito, "")
    a
}

# ------------------------------ conectores de denominadores -------------------
.rel_ine_serie <- function(con, cod, nult, titulo, serie, tabla) {
    u <- sprintf(
        "https://servicios.ine.es/wstempus/js/ES/DATOS_SERIE/%s?nult=%d", cod,
        nult)
    d <- .of_doc(con, "INE", u, titulo, serie, "json",
        paste0("https://www.ine.es/jaxiT3/Tabla.htm?t=", tabla))
    j <- jsonlite::fromJSON(.of_ruta(con, d), simplifyVector = FALSE)
    data.frame(fecha = as.Date(as.POSIXct(vapply(j$Data, function(x) x$Fecha,
        0) / 1000, origin = "1970-01-01", tz = "UTC")),
    anyo = vapply(j$Data, function(x) x$Anyo, 0),
    per = vapply(j$Data, function(x) x$FK_Periodo, 0),
    valor = vapply(j$Data,
        function(x) if (is.null(x$Valor)) NA_real_ else x$Valor, 0),
    stringsAsFactors = FALSE) |> (\(z) { attr(z, "doc") <- d
        z })()
}

# Códigos de serie por territorio: pob = ECP tabla 56940 (total), pib = CRE
# tabla 80109, ext = ECP tabla 56942 (extranjera), arope/pobreza = ECV tablas
# 55266 y 9963. «Ceuta y Melilla» suma las dos
# ciudades.
.REL_TERR <- list(
    Ceuta = list(pob = "ECP115485", pib = "CRE47168", ext = "ECP172674",
        arope = "ECV6221", pobreza = "ECV4794", ecp = "Ceuta"),
    Melilla = list(pob = "ECP115484", pib = "CRE47167", ext = "ECP171498",
        arope = "ECV6218", pobreza = "ECV4792", ecp = "Melilla"),
    Nacional = list(pob = "ECP320", pib = "CRE47122", ext = "ECP701",
        arope = "ECV6275", pobreza = "ECV4830", ecp = "Nacional"))

# Comunidades autónomas (nivel 2 generalizado): PIB = CRE 80109
# (miles de euros, corrientes); población = CRE 80113 «Cifras de población»
# (miles de personas, media anual). Sin series de necesidad (ECV/ECP por edad
# solo para Ceuta, Melilla y el total).
.REL_CCAA_COD <- list(Andalucía = c(47185, 47588), Aragón = c(47184, 47587),
    Asturias = c(47183, 47586), Baleares = c(47182, 47585),
    Canarias = c(47181, 47584), Cantabria = c(47180, 47583),
    `Castilla y León` = c(47179, 47582), `Castilla-La Mancha` = c(47178, 47581),
    Cataluña = c(47177, 47580), `Comunitat Valenciana` = c(47176, 47579),
    Extremadura = c(47175, 47578), Galicia = c(47174, 47577),
    Madrid = c(47173, 47576), Murcia = c(47172, 47575),
    Navarra = c(47171, 47574), `País Vasco` = c(47170, 47573),
    `La Rioja` = c(47169, 47572))
for (.k in names(.REL_CCAA_COD)) .REL_TERR[[.k]] <- list(pib = paste0("CRE",
    .REL_CCAA_COD[[.k]][1]), pobcre = paste0("CRE", .REL_CCAA_COD[[.k]][2]),
ecp = .k)
rm(.k)

#' Territorios de una frase: «Ceuta», «Melilla», «Ceuta y Melilla» (suma de las
#' dos ciudades) o NA
#' @export
relativo_territorios <- function(texto) {
    t <- tolower(texto)
    c1 <- grepl("\\bceuta\\b", t)
    m1 <- grepl("\\bmelilla\\b", t)
    ifelse(c1 & m1, "Ceuta y Melilla",
        ifelse(c1, "Ceuta", ifelse(m1, "Melilla", NA_character_)))
}

# Denominadores de necesidad de un territorio simple; cada documento archivado
# va en el atributo `docs`
.rel_necesidad_terr <- function(con, territorio, den) {
    tt <- .REL_TERR[[territorio]]
    docs <- c()
    ap <- function(d) docs <<- c(docs, d)
    e <- tryCatch(.rel_ecp_edades(con),
        error = function(x) { message("ECP edades: ", conditionMessage(x))
            NULL })
    if (!is.null(e)) { ap(c(edad = attr(e, "doc")))
        e <- e[e$territorio == tt$ecp, ]
        den$mayores65 <- e$mayores65[match(den$anyo, e$anyo)]
        den$pob_3_16 <- e$pob_3_16[match(den$anyo, e$anyo)] }
    x <- tryCatch(.rel_extranjeros(con, tt$ext, territorio),
        error = function(x) { message("Extranjeros: ", conditionMessage(x))
            NULL })
    if (!is.null(x)) { ap(c(ext = attr(x, "doc")))
        den$extranjeros <- x$extranjeros[match(den$anyo, x$anyo)] }
    v <- tryCatch(.rel_ecv(con, tt$arope, tt$pobreza, territorio),
        error = function(x) { message("ECV: ", conditionMessage(x))
            NULL })
    if (!is.null(v)) { ap(setNames(attr(v, "docs"),
        c("ecv_arope", "ecv_pobreza")))
    den$arope_pct <- v$arope_pct[match(den$anyo, v$anyo)]
    den$pobreza_pct <- v$pobreza_pct[match(den$anyo, v$anyo)]
    den$pobres_arope <- den$arope_pct / 100 * den$habitantes }
    s <- tryCatch(.rel_saad(con),
        error = function(x) { message("SAAD: ", conditionMessage(x))
            NULL })
    den$dependientes <- NA_real_
    if (!is.null(s)) { ap(c(saad = attr(s, "doc")))
        r <- s[s$territorio == tt$ecp, ]
        if (nrow(r) && r$anyo %in%
            den$anyo) den$dependientes[den$anyo == r$anyo] <- r$dependientes }
    attr(den, "docs") <- c(attr(den, "docs"), docs)
    den
}

#' Denominadores anuales de un territorio: IPC, población a 1 de enero, PIB
#' corriente y población en necesidad
#'
#' Devuelve `anyo, ipc, habitantes, pib_euros` y, con `necesidad = TRUE`,
#' `mayores65`, `pob_3_16` (proxy del alumnado), `extranjeros`, `arope_pct`,
#' `pobreza_pct`, `pobres_arope` y `dependientes` (esta, solo del último mes del
#' SAAD), más los documentos archivados (id de `acervo_documento`) en el
#' atributo `docs`. IPC: media anual del índice general nacional (INE 24077).
#' Población: 1 de enero (ECP 56940). PIB: precios corrientes en euros (CRE
#' 80109). `territorio = "Ceuta y Melilla"` suma las dos ciudades (la tasa AROPE
#' combinada sale de las personas sumadas).
#' @export
relativo_denominadores <- function(con, territorio = "Ceuta", desde = 2002,
    necesidad = FALSE) {
    if (identical(territorio, "Ceuta y Melilla")) {
        a <- relativo_denominadores(con, "Ceuta", desde, necesidad)
        b <- relativo_denominadores(con, "Melilla", desde, necesidad)
        yy <- sort(union(a$anyo, b$anyo))
        ia <- match(yy, a$anyo)
        ib <- match(yy, b$anyo)
        d <- data.frame(anyo = yy, ipc = a$ipc[ia], ipc_meses = a$ipc_meses[ia])
        for (k in intersect(c("habitantes", "pib_euros", "mayores65",
            "pob_3_16", "extranjeros", "pobres_arope", "dependientes"),
        names(a)))
        # NA si falta en una de las dos: no se suma una ciudad sola
            d[[k]] <- a[[k]][ia] + b[[k]][ib]
        if ("pobres_arope" %in%
            names(d)) d$arope_pct <- 100 * d$pobres_arope / d$habitantes
        attr(d, "docs") <- unique(c(attr(a, "docs"), attr(b, "docs")))
        return(d)
    }
    tt <- .REL_TERR[[territorio]]
    if (is.null(tt)) stop("Territorio sin series: ", territorio)
    ipc <- .rel_ine_serie(con, "IPC290751", 400,
        "INE, IPC: índice general nacional (tabla 24077)", "IPC (INE)", 24077)
    # comunidad autónoma: población y PIB de la Contabilidad Regional
    if (!is.null(tt$pobcre)) {
        pob <- .rel_ine_serie(con, tt$pobcre, 40,
            sprintf(
                paste0("INE, Contabilidad Regional: cifras de población, %s ",
                    "(tabla 80113)"), territorio), "Población (INE CRE)", 80113)
        pib <- .rel_ine_serie(con, tt$pib, 40,
            sprintf(
                paste0("INE, Contabilidad Regional: PIB a precios corrientes, ",
                    "%s (tabla 80109)"), territorio), "PIB regional (INE CRE)",
            80109)
        i <- stats::aggregate(valor ~ anyo, ipc, mean)
        n <- stats::aggregate(valor ~ anyo, ipc, length)
        yy <- sort(unique(c(i$anyo, pob$anyo, pib$anyo)))
        yy <- yy[yy >= desde]
        d <- data.frame(anyo = yy, ipc = i$valor[match(yy, i$anyo)],
            ipc_meses = n$valor[match(yy, n$anyo)],
            habitantes = pob$valor[match(yy, pob$anyo)] * 1000,
            pib_euros = pib$valor[match(yy, pib$anyo)] * 1000)
        attr(d, "docs") <- c(ipc = attr(ipc, "doc"), pob = attr(pob, "doc"),
            pib = attr(pib, "doc"))
        return(d)
    }
    pob <- .rel_ine_serie(con, tt$pob, 120,
        sprintf("INE, ECP: población residente, %s (tabla 56940)", territorio),
        "Población residente (ECP)", 56940)
    pib <- .rel_ine_serie(con, tt$pib, 40,
        sprintf(
            paste0("INE, Contabilidad Regional: PIB a precios corrientes, %s ",
                "(tabla 80109)"), territorio), "PIB regional (INE CRE)", 80109)
    # periodo 19 = 1 de enero (la «fecha» de Tempus es el 31-12 anterior)
    pob <- pob[pob$per == 19, ]
    i <- stats::aggregate(valor ~ anyo, ipc, mean)
    n <- stats::aggregate(valor ~ anyo, ipc, length)
    yy <- sort(unique(c(i$anyo, pob$anyo, pib$anyo)))
    yy <- yy[yy >= desde]
    d <- data.frame(anyo = yy,
        ipc = i$valor[match(yy, i$anyo)],
        ipc_meses = n$valor[match(yy, n$anyo)],
        habitantes = pob$valor[match(yy, pob$anyo)],
        pib_euros = pib$valor[match(yy, pib$anyo)] * 1000)
    attr(d, "docs") <- c(ipc = attr(ipc, "doc"), pob = attr(pob, "doc"),
        pib = attr(pib, "doc"))
    if (necesidad) d <- .rel_necesidad_terr(con, territorio, d)
    d
}


#' Gobierno que ejercía el 1 de julio de cada año (tabla
#' modelo/contraste/gobiernos.csv)
#' @export
# md: día de referencia (1 de julio por defecto; "01-01" para la sensibilidad)
relativo_gobierno <- function(anyo, md = "07-01") {
    G <- .rel_csv("modelo/contraste/gobiernos.csv")
    f <- as.Date(sprintf("%d-%s", anyo, md))
    vapply(f, function(x) { k <- which(as.Date(G$inicio) <= x &
        x <= as.Date(G$fin))[1]
    if (is.na(k)) NA_character_ else G$gobierno[k] }, "")
}

#' Tabla relativa a partir de importes anuales (corrientes) y denominadores
#'
#' @param num data.frame `anyo, euros, tipo` (presupuestado / ejecutado /
#'   liquidado), euros corrientes del año.
#' @param den salida de `relativo_denominadores()` del territorio (con
#'   `necesidad = TRUE` añade las columnas por persona en necesidad).
#' @param nac salida de `relativo_denominadores("Nacional")` (para la media
#'   nacional; opcional).
#' @param base año de euros constantes (por defecto el último con IPC de 12
#'   meses).
#' @export
# total: data.frame anyo, euros del total estatal (misma cobertura) para la
# cuota
relativo_tabla <- function(num, den, base = NULL, nac = NULL, total = NULL) {
    if (is.null(base)) base <- max(den$anyo[den$ipc_meses >= 12], na.rm = TRUE)
    ib <- den$ipc[den$anyo == base]
    d <- merge(num, den, by = "anyo", all.x = TRUE)
    d$euros_constantes <- d$euros * ib / d$ipc
    d$por_habitante <- d$euros / d$habitantes
    d$por_habitante_constante <- d$euros_constantes / d$habitantes
    d$pct_pib <- 100 * d$euros / d$pib_euros
    # cuota del total estatal (%) de cada año
    if (!is.null(total) &&
        nrow(total)) d$cuota_estatal <- 100 * d$euros /
        total$euros[match(d$anyo, total$anyo)]
    # por persona en necesidad
    for (k in intersect(names(.REL_NEC_COL), names(d))) d[[paste0("por_", k,
        "_constante")]] <- d$euros_constantes / d[[k]]
    d$gobierno <- relativo_gobierno(d$anyo)
    d$anio_base <- base
    d[order(d$anyo), ]
}

#' Resumen por gobierno: media anual en las métricas y tendencia (pendiente
#' anual)
#'
#' Por cada denominador de necesidad con datos añade `por_<col>_constante_media`
#' y `n_<col>` (años con dato).
#' @export
relativo_resumen <- function(tab) {
    tab <- tab[!is.na(tab$gobierno), ]
    pend <- function(y, x) { k <- !is.na(y)
        if (sum(k) >=
            3) unname(stats::coef(stats::lm(y[k] ~ x[k]))[2]) else NA_real_ }
    nec <- grep("^por_.*_constante$", names(tab), value = TRUE)
    nec <- setdiff(nec, "por_habitante_constante")
    do.call(rbind,
        lapply(split(tab, factor(tab$gobierno, unique(tab$gobierno))),
            function(z) {
                r <- data.frame(gobierno = z$gobierno[1],
                    anyos = paste0(min(z$anyo), "-", max(z$anyo)), n = nrow(z),
                    corrientes_media = mean(z$euros),
                    constantes_media = mean(z$euros_constantes),
                    por_habitante_constante_media = mean(
                        z$por_habitante_constante),
                    pct_pib_media = mean(z$pct_pib),
                    # media de las cuotas anuales
                    cuota_estatal_media = if ("cuota_estatal" %in% names(z) &&
                        any(!is.na(z$cuota_estatal))) mean(z$cuota_estatal,
                        na.rm = TRUE) else NA_real_,
                    tendencia_por_habitante_constante = pend(
                        z$por_habitante_constante,
                        z$anyo), stringsAsFactors = FALSE)
                for (k in nec) { r[[paste0(k,
                    "_media")]] <- if (any(!is.na(z[[k]]))) mean(z[[k]],
                    na.rm = TRUE) else NA_real_
                r[[sub("^por_(.*)_constante$", "n_\\1",
                    k)]] <- sum(!is.na(z[[k]])) }
                r }))
}

#' Veredicto de «el gobierno X es el que más…»: en absoluto y en relativo
#'
#' Regla `regla:relativo-v1`. **Método para
#' todo contraste territorial:** deciden dos medidas, los euros constantes **por
#' habitante** del territorio y la **cuota del total estatal** (media de las
#' cuotas anuales; la cuota solo existe si hay total estatal cargado). El % del
#' PIB del territorio y el valor en euros corrientes se muestran, pero no
#' deciden. Si el ámbito tiene población en necesidad (`necesidad`: mayores65,
#' pob_3_16, extranjeros, pobres_arope, dependientes) y hay dato en al menos la
#' mitad de los años de cada gobierno comparado, cuenta como medida más; si no,
#' se informa pero no decide. «Cierto en relativo» solo si el aludido es el
#' mayor en todas las medidas que deciden; «no coincide» si no lo es en ninguna;
#' si se reparten, estado `otra_magnitud` con `mixto = TRUE` y la nota dice en
#' cuál sí y en cuál no. Cierta en absoluto si lo es en euros corrientes (se
#' dice expresamente «cierta en absoluto, no en relativo»). Presupuestado y
#' ejecutado no se mezclan.
#' @export
relativo_veredicto <- function(res, presidente_o_gobierno,
    tipo_datos = "presupuestado", necesidad = NA_character_) {
    G <- .rel_csv("modelo/contraste/gobiernos.csv")
    gs <- if (presidente_o_gobierno %in%
        G$presidente) G$gobierno[G$presidente ==
        presidente_o_gobierno] else presidente_o_gobierno
    es <- res$gobierno %in% gs
    if (!any(es) ||
        all(es)) return(list(estado = "no_comprobable",
        nota = "No hay otros gobiernos con los que comparar en la serie."))
    # media ponderada por años de los gobiernos del aludido frente al mejor de
    # los demás
    m <- function(col, f) { v <- res[[col]]
        w <- res$n
        sum(v[f] * w[f]) / sum(w[f]) }
    r <- function(col) c(aludido = m(col, es),
        mejor_otro = max(res[[col]][!es]),
        quien = res$gobierno[!es][which.max(res[[col]][!es])])
    ok <- function(x) as.numeric(x["aludido"]) >= as.numeric(x["mejor_otro"])
    a <- r("corrientes_media")
    c0 <- r("constantes_media")
    h <- r("por_habitante_constante_media")
    p <- r("pct_pib_media")
    cu <- if ("cuota_estatal_media" %in% names(res) &&
        !all(is.na(res$cuota_estatal_media))) r("cuota_estatal_media") else NULL
    abs_ok <- ok(a)
    h_ok <- ok(h)
    cu_ok <- if (is.null(cu)) NA else ok(cu)
    p_ok <- ok(p)
    medidas <- c(por_habitante = h_ok, cuota_estatal = cu_ok)
    medidas <- medidas[!is.na(medidas)]
    nec_txt <- ""
    nec_det <- NULL
    cn <- if (!is.na(necesidad) && nzchar(necesidad)) paste0("por_", necesidad,
        "_constante_media") else NA_character_
    if (!is.na(cn) && cn %in% names(res)) {
        nn <- res[[paste0("n_", necesidad)]]
        et <- .REL_NEC_COL[[necesidad]]
        if (all(nn / res$n >= 0.5)) {
            nec_det <- r(cn)
            nec_ok <- ok(nec_det)
            medidas <- c(medidas, por_persona_en_necesidad = nec_ok)
            nec_txt <- sprintf(
                " Por persona en necesidad (%s, euros constantes): %s.", et,
                if (nec_ok) "el mayor" else "no es el mayor")
        } else {
            sin <- res$gobierno[nn / res$n < 0.5]
            nec_txt <- sprintf(
                paste0(" La necesidad (%s) no decide: sin serie oficial ",
                    "suficiente (menos de la mitad de los años) para %s."), et,
                paste(sin, collapse = ", "))
        }
    }
    rel_ok <- all(medidas)
    mixto <- any(medidas) && !all(medidas)
    estado <- if (rel_ok) "coincide" else if (mixto) "otra_magnitud" else
        "no_coincide"
    et_m <- c(por_habitante = "por habitante (euros constantes)",
        cuota_estatal = "cuota del total estatal",
        por_persona_en_necesidad = "por persona en necesidad")
    si <- et_m[names(medidas)[medidas]]
    no <- et_m[names(medidas)[!medidas]]
    nota <- sprintf(
        "Absoluto (euros corrientes): %s. Relativo, deciden %s: %s.%s%s",
        if (abs_ok) "cierto" else "no es el mayor",
        paste(et_m[names(medidas)], collapse = " y "),
        if (rel_ok) "es el mayor en todas" else if (mixto)
            sprintf("mixto, es el mayor %s pero no %s",
                paste(si, collapse = " y "),
                paste(no, collapse = " ni ")) else "no es el mayor en ninguna",
        if (is.null(cu))
            paste0(" Sin total estatal cargado: la cuota no se calcula y ",
                "decide solo la medida por habitante.") else "",
        nec_txt)
    nota <- paste0(nota,
        sprintf(" %% del PIB del territorio (secundaria, no decide): %s.",
            if (p_ok) "es el mayor" else "no es el mayor"),
        if (abs_ok &&
            !rel_ok) " Cierta en absoluto, no en relativo." else if (!abs_ok &&
            rel_ok) " Falsa en absoluto, cierta en relativo." else "")
    if (tipo_datos != "ejecutado") nota <- paste0(nota,
        paste0(" Datos presupuestados, no ejecutados: lo presupuestado no es ",
            "lo invertido."))
    list(estado = estado, nota = nota, absoluto = abs_ok, relativo = rel_ok,
        mixto = mixto, medidas = as.list(medidas), pct_pib_mayor = p_ok,
        detalle = list(corrientes = a, constantes = c0,
            por_habitante_constante = h, cuota_estatal = cu, pct_pib = p,
            necesidad = nec_det))
}


#' Importes cargados a mano (modelo/contraste/numeradores_relativo.csv)
#' @export
relativo_numeradores <- function(clave, territorio) {
    # la opción solo sirve para pruebas
    N <- if (!is.null(f <- getOption("realidad.rel_numeradores")))
        utils::read.csv(f, stringsAsFactors = FALSE) else
        .rel_csv("modelo/contraste/numeradores_relativo.csv")
    N[N$clave == clave & N$territorio == territorio, , drop = FALSE]
}

# ------------------------------ contraste de una frase ------------------------
.rel_escribir <- function(reg) {
    d <- file.path(.raiz(), .REL_DIR)
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
    cat(jsonlite::toJSON(reg, auto_unbox = TRUE, na = "null", digits = NA),
        "\n", sep = "", file = file.path(d, "contrastes.jsonl"), append = TRUE)
}

# Importes (euros) de un numerador por año y tipo, sumando territorios si es
# «Ceuta y Melilla» (solo años con las dos). Filtra por `tipo` (ejecutado /
# presupuestado / liquidado) y por `cobertura` si el CSV las trae.
.rel_num <- function(clave, territorio, tipo = NULL, cobertura = NULL) {
    ts <- if (identical(territorio, "Ceuta y Melilla")) c("Ceuta",
        "Melilla") else territorio
    N <- do.call(rbind, lapply(ts, function(z) relativo_numeradores(clave, z)))
    if (is.null(N) || !nrow(N)) return(N[0, , drop = FALSE])
    if (!is.null(tipo) && "tipo" %in% names(N)) N <- N[N$tipo %in% tipo, ,
        drop = FALSE]
    if (!is.null(cobertura) && "cobertura" %in%
        names(N)) N <- N[N$cobertura %in% cobertura, , drop = FALSE]
    if (!nrow(N) || length(ts) == 1) return(N)
    k <- paste(N$anyo, N$tipo)
    ok <- names(which(table(k) == length(ts)))
    N <- N[k %in% ok, , drop = FALSE]
    if (!nrow(N)) return(N)
    A <- stats::aggregate(euros ~ anyo + tipo, N, sum)
    kk <- paste(A$anyo, A$tipo)
    A$documento <- vapply(kk,
        function(z) paste(unique(stats::na.omit(N$documento[k[k %in%
            ok] == z])), collapse = ";"), "")
    A$url <- NA_character_
    A
}

#' Contrastar en relativo una frase de cifra absoluta
#'
#' @param id identificador de la frase (`afi_…` o `rel_…` si no está en
#'   `afirmacion`).
#' @param literal texto dicho; @param origen p. ej. `tra_…@2714` (transcripción
#'   y segundo).
#' @param clave clave del numerador en `numeradores_relativo.csv` (p. ej.
#'   `igae_inversion_territorial`).
#' @param territorio Ceuta, Melilla o «Ceuta y Melilla» (suma de las dos; ver
#'   `relativo_territorios()`).
#' @param gobierno presidente o gobierno aludido. @param seco no escribe.
#' @param cobertura cobertura del numerador que decide el veredicto (columna
#'   `cobertura` del CSV; la serie comparable en todos los años).
#' @param cobertura_ampliada cobertura de una serie aparte (p. ej. sector
#'   público estatal desde 2015): se calcula y se guarda, pero no decide.
#' El ámbito de la frase (`relativizar.csv`) decide la población en necesidad
#' (`necesidad_col`): mayores de 65 en sanidad, edad escolar en educación,
#' dependientes en dependencia, extranjeros en inmigración, personas en riesgo
#' de pobreza o exclusión en inversión territorial. Sin numerador oficial
#' cargado, el resultado es `sin_dato_oficial` con la lista de lo que falta; las
#' series de denominadores y el umbral que debería superar el importe quedan
#' igualmente guardados. Con numerador, el veredicto decide solo sobre lo
#' ejecutado (`tipo = ejecutado`); lo presupuestado se guarda aparte
#' (`ejecucion`). Si al gobierno aludido le faltan años por cargar, se calcula
#' el promedio que tendrían que alcanzar (`faltan`): si ni siquiera el máximo
#' observado en la serie lo permite, el veredicto es firme; si no, queda
#' `sin_dato_oficial`.
#' @export
relativo_contrastar <- function(con, id, literal, origen, clave, territorio,
    gobierno, nota_origen = "", seco = FALSE,
    cobertura = NULL, cobertura_ampliada = NULL,
    total_estatal = NULL) {
    det <- relativo_detectar(literal)
    amb <- relativo_ambito(literal)[[1]]
    A <- .rel_csv("modelo/afirmaciones/relativizar.csv")
    ncol_ <- A$necesidad_col[match(amb$ambito, A$ambito)]
    # comunidades autónomas: sin serie de población en necesidad
    if (!is.null(.REL_TERR[[territorio]]$pobcre)) ncol_ <- NA_character_
    den <- relativo_denominadores(con, territorio, necesidad = !is.na(ncol_))
    nac <- tryCatch(relativo_denominadores(con, "Nacional"),
        error = function(e) NULL)
    N <- .rel_num(clave, territorio, c("ejecutado", "liquidado"), cobertura)
    # sin columna tipo: se usa todo (comportamiento anterior)
    if (!nrow(N)) N <- .rel_num(clave, territorio, NULL, cobertura)
    Np <- .rel_num(clave, territorio, "presupuestado", cobertura)
    # total estatal territorializado (misma cobertura): denominador de la cuota.
    # Se pasa el nombre del «territorio» del CSV (p. ej. "España
    # territorializada")
    tot_de <- function(cob) { z <- if (is.null(total_estatal)) NULL else
        .rel_num(clave, total_estatal, c("ejecutado", "liquidado"), cob)
    if (is.null(z) ||
        !nrow(z)) NULL else data.frame(anyo = as.integer(z$anyo),
        euros = as.numeric(z$euros)) }
    Nt <- tot_de(cobertura)
    Nta <- if (!is.null(cobertura_ampliada)) tot_de(cobertura_ampliada) else
        NULL
    Na <- if (!is.null(cobertura_ampliada)) .rel_num(clave, territorio,
        c("ejecutado", "liquidado"), cobertura_ampliada) else N[0, ]
    # (los documentos del total estatal son los mismos informes)
    docs <- unique(c(attr(den, "docs"),
        unlist(strsplit(stats::na.omit(c(N$documento, Np$documento,
            Na$documento)), ";"))))
    fu <- DBI::dbGetQuery(con,
        sprintf(
            paste0("SELECT d.id, d.titulo, d.pagina AS url, f.sha256 FROM ",
                "acervo_documento d JOIN fuente f ON f.id = d.fuente_id WHERE ",
                "d.id IN (%s)"),
            paste(sprintf("'%s'", docs), collapse = ",")))
    # página del PDF donde están las ciudades (columna `paginas` del CSV): el
    # enlace lleva #page=N. El sha256 ya va en cada fuente.
    Nall <- .rel_csv("modelo/contraste/numeradores_relativo.csv")
    fu$pagina <- vapply(fu$id,
        function(i) { z <- Nall$paginas[!is.na(Nall$documento) &
            Nall$documento == i & Nall$territorio %in% c("Ceuta", "Melilla")]
        m <- regmatches(z, regexpr("(?<=p\\.)\\d+", z, perl = TRUE))
        if (length(m)) min(as.integer(m)) else NA_integer_ }, 1L)
    fu$url <- ifelse(is.na(fu$pagina), fu$url,
        paste0(fu$url, "#page=", fu$pagina))
    reg <- list(id = id, literal = literal, origen = origen, regla_abs = det,
        ambito = amb$ambito, denominadores = amb$denominadores,
        territorio = territorio, gobierno_aludido = gobierno,
        autor = "regla:relativo-v1", verificado_por = NA,
        necesidad = if (is.na(ncol_)) NA else list(col = ncol_,
            etiqueta = unname(.REL_NEC_COL[ncol_])),
        generado = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        fuentes = fu, anio_base = NA)
    if (!nrow(N)) {
        # Sin importes: se publica el «umbral». Para que X sea el que más en
        # euros constantes por habitante, el importe del año debe seguir la
        # inflación y la población; se da el factor de cada año respecto al
        # último.
        b <- max(den$anyo[den$ipc_meses >= 12])
        ib <- den$ipc[den$anyo == b]
        reg$estado <- "sin_dato_oficial"
        reg$nota <- sprintf(
            paste0("Falta el numerador oficial (%s, %s): el organismo veta la ",
                "descarga automática (robots.txt «Disallow: /»), solo a mano. ",
                "Con él, la serie se calcula sola: euros corrientes, ",
                "constantes de %d, por habitante, %% del PIB de %s%s, por año ",
                "y gobierno."), clave, territorio, b, territorio,
            if (is.na(ncol_)) "" else paste0(" y por persona en necesidad (",
                .REL_NEC_COL[[ncol_]], ")"))
        u <- data.frame(anyo = den$anyo, deflactor_a_base = ib / den$ipc,
            habitantes = den$habitantes, pib_euros = den$pib_euros)
        if (!is.na(ncol_) && ncol_ %in% names(den)) u[[ncol_]] <- den[[ncol_]]
        reg$umbral <- u[!is.na(den$ipc), ]
        reg$anio_base <- b
    } else {
        num <- data.frame(anyo = as.integer(N$anyo),
            euros = as.numeric(N$euros), tipo = N$tipo)
        tab <- relativo_tabla(num, den, nac = nac, total = Nt)
        res <- relativo_resumen(tab)
        tipo <- if (all(num$tipo == "ejecutado" |
            num$tipo == "liquidado")) "ejecutado" else "presupuestado"
        v <- relativo_veredicto(res, gobierno, tipo, necesidad = ncol_)
        reg$estado <- v$estado
        reg$nota <- v$nota
        reg$serie <- tab
        reg$por_gobierno <- res
        reg$anio_base <- tab$anio_base[1]
        reg$fuentes_numerador <- unique(N[,
            intersect(c("documento", "url"), names(N)), drop = FALSE])
        reg$cobertura <- if (is.null(cobertura)) NA else cobertura
        # lo presupuestado se guarda aparte y no se mezcla: grado de ejecución =
        # obligaciones / créditos iniciales
        if (nrow(Np)) {
            e <- merge(data.frame(anyo = as.integer(N$anyo),
                ejecutado = as.numeric(N$euros)),
            data.frame(anyo = as.integer(Np$anyo),
                presupuestado = as.numeric(Np$euros)), by = "anyo", all = TRUE)
            e$pct_ejecucion <- 100 * e$ejecutado / e$presupuestado
            reg$ejecucion <- e[order(e$anyo), ]
        }
        # serie aparte con cobertura ampliada: no decide, se publica con su
        # propio resumen por gobierno
        if (nrow(Na)) {
            na_ <- data.frame(anyo = as.integer(Na$anyo),
                euros = as.numeric(Na$euros), tipo = Na$tipo)
            ta <- relativo_tabla(na_, den, nac = nac, total = Nta)
            reg$serie_ampliada <- ta
            reg$por_gobierno_ampliada <- relativo_resumen(ta)
            reg$cobertura_ampliada <- cobertura_ampliada
        }
        # ---- nota: 1) conclusión con su alcance, 2) el «porque» con cifras
        # (por presidente y por gobierno), 3) regla de asignación y
        # sensibilidad, 4) límites Deciden dos medidas: euros constantes por
        # habitante y cuota del total estatal (media de las cuotas anuales). %
        # PIB y corrientes se muestran, no deciden.
        y0 <- min(num$anyo)
        y1 <- max(num$anyo)
        b <- tab$anio_base[1]
        hay_cuota <- "cuota_estatal" %in% names(tab) &&
            any(!is.na(tab$cuota_estatal))
        G <- .rel_csv("modelo/contraste/gobiernos.csv")
        pres_de <- function(g) G$presidente[match(g, G$gobierno)]
        gs <- if (gobierno %in%
            G$presidente) G$gobierno[G$presidente == gobierno] else gobierno
        pres_alu <- unique(pres_de(gs))
        pres_alu <- if (gobierno %in% G$presidente) gobierno else pres_alu[1]
        f0 <- function(x) format(round(x), big.mark = ".", decimal.mark = ",",
            trim = TRUE)
        f2 <- function(x) format(round(x, 2), decimal.mark = ",", trim = TRUE)
        f1 <- function(x) format(round(x, 1), decimal.mark = ",", trim = TRUE)
        fm <- function(x) paste0(f1(x / 1e6), " M€")
        # por presidente
        tab_p <- tab
        tab_p$gobierno <- pres_de(tab$gobierno)
        res_p <- relativo_resumen(tab_p)
        # sensibilidad: gobierno a 1 de enero
        tab_1 <- tab
        tab_1$gobierno <- relativo_gobierno(tab$anyo, "01-01")
        res_g1 <- relativo_resumen(tab_1)
        tab_p1 <- tab_1
        tab_p1$gobierno <- pres_de(tab_1$gobierno)
        res_p1 <- relativo_resumen(tab_p1)
        pv <- function(rs) { es <- rs$gobierno == pres_alu
            mx <- function(col) rs[[col]][es] >= max(rs[[col]][!es])
            m <- c(abs = mx("corrientes_media"),
                hab = mx("por_habitante_constante_media"))
            if (hay_cuota) m <- c(m, cuota = mx("cuota_estatal_media"))
            m }
        vg <- function(vv) { m <- c(abs = vv$absoluto,
            hab = isTRUE(vv$medidas$por_habitante))
        if (hay_cuota) m <- c(m, cuota = isTRUE(vv$medidas$cuota_estatal))
        m }
        v1 <- relativo_veredicto(res_g1, gobierno, "ejecutado", NA_character_)
        vp <- pv(res_p)
        vp1 <- pv(res_p1)
        vv <- vg(v)
        vv1 <- vg(v1)
        et3 <- c(abs = "en absoluto", hab = "por habitante",
            cuota = "en cuota del total estatal")
        txt_m <- function(m) { s <- et3[names(m)[m]]
            n <- et3[names(m)[!m]]
            if (!length(s)) paste0("no es el mayor ni ",
                paste(n, collapse = ", ni ")) else if (!length(n))
                paste0("es el mayor ", paste(s, collapse = ", ")) else
                sprintf("es el mayor %s, pero no %s",
                    paste(s, collapse = " ni "), paste(n, collapse = " ni ")) }
        concl <- sprintf("Con lo ejecutado oficial de %d-%d%s, %s.", y0, y1,
            if (is.null(cobertura)) "" else paste0(" (", cobertura, ")"),
            txt_m(vv))
        fila <- function(rs, i) sprintf("%s %s €/hab.%s · %s M€/año (%s)",
            rs$gobierno[i], f0(rs$por_habitante_constante_media[i]),
            if (hay_cuota) sprintf(" · %s %% del total estatal",
                f2(rs$cuota_estatal_media[i])) else "",
            f1(rs$corrientes_media[i] / 1e6), rs$anyos[i])
        por_pres <- paste(vapply(seq_len(nrow(res_p)),
            function(i) fila(res_p, i), ""), collapse = "; ")
        por_gob <- paste(vapply(seq_len(nrow(res)), function(i) fila(res, i),
            ""), collapse = "; ")
        otros_p <- res_p$gobierno != pres_alu
        mejor_p <- res_p$gobierno[otros_p][
            which.max(res_p$por_habitante_constante_media[otros_p])]
        mejor_g <- res$gobierno[!(res$gobierno %in%
            gs)][which.max(res$por_habitante_constante_media[!(res$gobierno %in%
            gs)])]
        mp <- res_p[res_p$gobierno == pres_alu, ]
        mo <- res_p[res_p$gobierno == mejor_p, ]
        quien <- function(col, rs, es_) { o <- !es_
            k <- which(o)[which.max(rs[[col]][o])]
            list(q = rs$gobierno[k], v = rs[[col]][k],
                aludido = rs[[col]][es_][1]) }
        qh <- quien("por_habitante_constante_media", res_p,
            res_p$gobierno == pres_alu)
        qc <- if (hay_cuota) quien("cuota_estatal_media", res_p,
            res_p$gobierno == pres_alu) else NULL
        porque <- sprintf(
            paste0(" Porque, por presidente (media anual; euros constantes de ",
                "%d%s): %s. Por gobierno: %s. Por habitante, el mayor es %s ",
                "(%s €/hab.) frente a los %s de %s%s."),
            b, if (hay_cuota)
                paste0("; cuota = media de las cuotas anuales de ", territorio,
                    paste0(" sobre el total estatal territorializado, sin ",
                        "varias comunidades, servicios centrales, extranjero ",
                        "ni no regionalizable")) else "",
            por_pres, por_gob, qh$q, f0(qh$v), f0(qh$aludido), pres_alu,
            if (hay_cuota)
                sprintf(
                    paste0("; en cuota del total estatal, %s (%s %%) frente a ",
                        "%s %% de %s"),
                    if (qc$q == pres_alu ||
                        qc$aludido >= qc$v) pres_alu else qc$q,
                    f2(max(qc$v, qc$aludido)), f2(min(qc$v, qc$aludido)),
                    if (qc$aludido >= qc$v) qc$q else pres_alu) else "")
        porque <- paste0(porque,
            " El % del PIB del territorio es secundario y no decide.")
        nec <- regmatches(v$nota,
            regexpr("(Por persona en necesidad|La necesidad)[^.]*\\.", v$nota))
        if (length(nec)) porque <- paste0(porque, " ", nec)
        prev <- seq(2000, y0 - 1)
        pp <- pres_de(relativo_gobierno(prev))
        fa <- prev[!is.na(pp) & pp == mejor_p]
        ym <- num$anyo[pres_de(relativo_gobierno(num$anyo)) == mejor_p]
        zap <- if (length(fa))
            sprintf(
                paste0(" %s solo está representado por %s%s: eso le favorece, ",
                    "porque no entran %s."), mejor_p,
                paste(range(ym), collapse = "-"),
                if (all(ym %in%
                    2009:2011)) ", los años de estímulo fiscal (Plan E)" else
                    "", paste(range(fa), collapse = "-")) else ""
        mismo <- function(a, b_) all(a == b_)
        regla <- sprintf(
            paste0(" Asignación de años: cada año va al gobierno en funciones ",
                "el 1 de julio, el que ejecuta la mayor parte del segundo ",
                "semestre (2018 va a Sánchez I, que entró el 2 de junio con ",
                "los PGE de Rajoy). Sensibilidad: asignando al gobierno del 1 ",
                "de enero (2018 a Rajoy II) %s: por gobierno %s; por ",
                "presidente %s (%s %s €/hab. frente a %s)."),
            if (mismo(vv, vv1) &&
                mismo(vp, vp1)) "el resultado no cambia" else
                "el resultado cambia", txt_m(vv1), txt_m(vp1), pres_alu,
            f0(res_p1$por_habitante_constante_media[res_p1$gobierno ==
                pres_alu]), paste0(mejor_p, " ",
                f0(res_p1$por_habitante_constante_media[res_p1$gobierno ==
                    mejor_p])))
        # años sin cargar del aludido: lo que tendría que promediar cada
        # gobierno suyo para empatar con el mejor de los otros (en las dos
        # medidas que deciden)
        ya <- sort(num$anyo[relativo_gobierno(num$anyo) %in% gs])
        yg <- seq(min(c(ya, y1 + 1)), b)
        falt <- setdiff(yg[relativo_gobierno(yg) %in% gs], num$anyo)
        lim <- character(0)
        firme <- TRUE
        if (length(falt)) {
            es <- res$gobierno %in% gs
            tope <- list(
                por_habitante_constante = max(tab$por_habitante_constante,
                    na.rm = TRUE),
                cuota_estatal = if (hay_cuota) max(tab$cuota_estatal,
                    na.rm = TRUE) else NA_real_)
            need_g <- function(col, serie,
                               anyos_g) { best <- max(res[[col]][!es])
                k <- tab$anyo %in% anyos_g
                nf <- sum(!(anyos_g %in% tab$anyo))
                (best * length(anyos_g) - sum(serie[k])) / nf }
            gl <- lapply(unique(relativo_gobierno(yg)[relativo_gobierno(yg) %in%
                gs]), function(g) {
                ag <- yg[relativo_gobierno(yg) == g]
                if (all(ag %in% tab$anyo)) return(NULL)
                h <- need_g("por_habitante_constante_media",
                    tab$por_habitante_constante, ag)
                cq <- if (hay_cuota) need_g("cuota_estatal_media",
                    tab$cuota_estatal, ag) else NA_real_
                list(gobierno = g, anyos_con_dato = intersect(ag, tab$anyo),
                    anyos_sin_dato = setdiff(ag, tab$anyo),
                    necesario_por_habitante_constante = h,
                    necesario_cuota_estatal = cq,
                    posible = h <= tope$por_habitante_constante ||
                        (hay_cuota && cq <= tope$cuota_estatal)) })
            gl <- Filter(Negate(is.null), gl)
            nn <- length(ya) + length(falt)
            hp <- (max(res_p$por_habitante_constante_media[otros_p]) * nn -
                sum(tab$por_habitante_constante[tab$anyo %in%
                    ya])) / length(falt)
            cp <- if (hay_cuota) (max(res_p$cuota_estatal_media[otros_p]) * nn -
                sum(tab$cuota_estatal[tab$anyo %in%
                    ya])) / length(falt) else NA_real_
            firme <- hp > tope$por_habitante_constante &&
                (!hay_cuota || cp > tope$cuota_estatal)
            reg$faltan <- list(anyos = falt,
                por_presidente = list(necesario_por_habitante_constante = hp,
                    necesario_cuota_estatal = cp), por_gobierno = gl,
                maximo_observado = tope, firme_por_presidente = firme)
            tx <- vapply(gl,
                function(z) sprintf(
                    "%s (%s) necesitaría promediar %s €/hab.%s: %s", z$gobierno,
                    paste(range(z$anyos_sin_dato), collapse = "-"),
                    f0(z$necesario_por_habitante_constante),
                    if (hay_cuota) sprintf(" o %s %% del total estatal",
                        f2(z$necesario_cuota_estatal)) else "",
                    if (z$posible) "no es imposible" else
                        "por encima de todo lo observado"), "")
            lim <- c(lim,
                sprintf(
                    paste0("faltan los años %s (aún sin cargar), que podrían ",
                        "cambiar el resultado para algún gobierno de %s: %s ",
                        "(máximo anual observado: %s €/hab.%s). Como ",
                        "presidente tendría que promediar %s €/hab. (%s)%s en ",
                        "esos años"),
                    paste(range(falt), collapse = "-"), pres_alu,
                    paste(tx, collapse = "; "),
                    f0(tope$por_habitante_constante),
                    if (hay_cuota) sprintf(" y %s %%",
                        f2(tope$cuota_estatal)) else "",
                    f0(hp), if (hp >
                        tope$por_habitante_constante)
                        "por encima de todo lo observado" else
                        "no es imposible",
                    if (hay_cuota) sprintf(" o %s %% del total estatal (%s)",
                        f2(cp), if (cp >
                            tope$cuota_estatal)
                            "por encima de todo lo observado" else
                            "no es imposible") else ""))
        }
        if (length(fa)) lim <- c(lim,
            sprintf(
                paste0("%s solo con %s (faltan %s): su media puede estar ",
                    "inflada por esos años"), mejor_p,
                paste(range(ym), collapse = "-"),
                paste(range(fa), collapse = "-")))
        lim <- c(lim,
            sprintf("no hay datos oficiales de lo ejecutado antes de %d%s", y0,
                if (grepl("historia|democr", tolower(literal)))
                    paste0(" (la frase habla de «la historia democrática», ",
                        "desde 1978)") else ""))
        lim <- c(lim,
            sprintf(
                paste0("solo cuenta la inversión real (capítulo 6) ",
                    "territorializada en %s: no incluye transferencias de ",
                    "capital, gasto corriente ni lo no regionalizable"),
                if (territorio %in%
                    c("Ceuta", "Melilla",
                        "Ceuta y Melilla")) "la ciudad" else "la comunidad"))
        if (!is.null(reg$serie_ampliada)) lim <- c(lim,
            sprintf(
                paste0("con el sector público estatal completo (%s) desde %d ",
                    "queda como serie aparte, sin mezclar"), cobertura_ampliada,
                min(Na$anyo)))
        reg$por_presidente <- res_p
        reg$sensibilidad_1_enero <- list(por_gobierno = res_g1,
            por_presidente = res_p1,
            cambia = !(mismo(vv, vv1) && mismo(vp, vp1)))
        reg$medidas <- list(deciden = c("por_habitante_constante",
            if (hay_cuota) "cuota_estatal"),
        secundarias = c("pct_pib", "corrientes"), mixto = isTRUE(v$mixto),
        resultado = as.list(vv))
        reg$estado_por_presidente <- if (all(vp[-1]))
            "coincide" else if (any(vp[-1])) "otra_magnitud" else "no_coincide"
        if (v$estado == "no_coincide" &&
            !firme) reg$estado <- "sin_dato_oficial"
        reg$nota <- paste0(concl, porque, zap, regla, " Límites: ",
            paste(lim, collapse = "; "), ".")
    }
    if (!seco) .rel_escribir(reg)
    reg
}


#' Contrastes relativos guardados (última línea por frase)
#' @export
relativo_exportar <- function() {
    f <- file.path(.raiz(), .REL_DIR, "contrastes.jsonl")
    if (!file.exists(f)) return(list())
    l <- lapply(readLines(f, encoding = "UTF-8"), jsonlite::fromJSON,
        simplifyVector = FALSE)
    ids <- vapply(l, function(z) z$id, "")
    l[!duplicated(ids, fromLast = TRUE)]
}

# relativo_lote() vive ahora en R/relativo_lote.R (niveles 1 y 2, incremental)
