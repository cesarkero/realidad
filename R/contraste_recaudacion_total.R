# =============================================================================
# contraste_recaudacion_total.R — medida «impuestos + cotizaciones de todas las
# administraciones» (notas/plan_cifras.md). Regla fija y pública, sin modelo
# de lenguaje.
#
#   Medida: presión fiscal (Eurostat gov_10a_taxag, impuestos y cotizaciones
#   sociales, % del PIB, S13, España)
#            × PIB a precios corrientes (INE, Contabilidad Regional, total
#            nacional, tabla 80109; ya archivado).
#   Se compara «dicho» con ESTA medida y con la AEAT (ingresos tributarios
#   netos: solo los tributos que gestiona la
#   Agencia Tributaria, sin cotizaciones ni todos los tributos de las
#   comunidades). Si la cifra encaja con alguna, «coincide»
#   y la nota dice cuál; la otra queda como «otra magnitud» en
#   `contraste_cifra`. Si no encaja con ninguna, no se escribe
#   (cautela común de las reglas: el «no coincide» se cuenta, no se escribe).
#   Siempre en relativo: euros constantes (IPC medio anual), % del PIB, por
#   habitante, tendencia anual y marca de 2008/covid.
#   Frases admitidas: una sola cifra en millones de euros (o un %) con dos años
#   («2024 en relación a 2018») o un año; sin impuestos
#   concretos (IRPF, IVA…), sin territorio, sin otros países, sin previsiones.
#   Año final aún no publicado (el de la emisión): se
#   compara con el último año publicado y la nota lo dice (seguridad «media»).
#   Autor: regla:recaudacion-total-v1.
# =============================================================================

.RT_ESPECIFICO <- paste0("irpf|\\biva\\b|sociedades|especiales|patrimonio|",
    "sucesion|tabaco|alcohol|hidrocarb|carburant|electricidad|el[ée]ctric|",
    "tasa de|tasa tur|tasas|peaje|multas|ayuntamiento|municip|concierto|",
    "c[ou]pon|impuesto (de|a|sobre) (la )?(renta de no|grandes|las grandes|",
    "transacciones|bancos|banca|vehículos|matricul)|pel[íi]cula|cine|taquilla|",
    "donativ|solidari|evento|artista|\\bdgt\\b|radar|basuras|\\bibi\\b|",
    "plusval|turistic|tur[íi]stic|ecotasa|bebidas|espirituos|cerveza|\\bvino|",
    "juego|apuestas|combustible|pl[áa]stico|envases|seguros|gasolina")

#' Impuestos y cotizaciones de todas las administraciones (M€): presión fiscal ×
#' PIB, con sus documentos
#' @export
recaudacion_total_serie <- function(con) {
    tx <- .c2_eurostat(con, "gov_10a_taxag",
        paste0("geo=ES&sector=S13&unit=PC_GDP&na_item=D2_D5_D91_D61_M_D995&sin",
                "ceTimePeriod=1995"),
        paste0("Eurostat: impuestos y cotizaciones sociales, % del PIB, ",
            "España (gov_10a_taxag)"), "Eurostat COFOG")
    pf <- stats::setNames(tx$d$valor, tx$d$time)
    den <- relativo_denominadores(con, "Nacional", desde = 2002)
    pib <- stats::setNames(den$pib_euros / 1e6, den$anyo)
    ipc <- stats::setNames(den$ipc, den$anyo)
    hab <- stats::setNames(den$habitantes, den$anyo)
    yy <- intersect(names(pf), names(pib)[is.finite(pib)])
    list(total = stats::setNames(pf[yy] / 100 * pib[yy], yy), pf = pf,
        pib = pib, ipc = ipc, hab = hab, doc_pf = tx$doc,
        doc_pib = attr(den, "docs")[["pib"]],
        doc_ipc = attr(den, "docs")[["ipc"]],
        doc_pob = attr(den, "docs")[["pob"]])
}

.rt_aeat <- function(con) {
    s <- .c2_aeat(con)
    an <- stats::aggregate(total ~ anyo, data = s$m, FUN = sum)
    cnt <- table(s$m$anyo)
    an <- an[an$anyo %in% as.integer(names(cnt)[cnt == 12]), ]
    list(serie = stats::setNames(an$total / 1e3, an$anyo), doc = s$doc)   # M€
}

# Años de la frase (los de después de un punto o coma final también cuentan: «el
# año 2018.»)
.rt_anios <- function(xl, em) {
    ye <- as.integer(format(as.Date(em), "%Y"))
    y <- as.integer(regmatches(xl,
        gregexpr("(?<![\\d.,])(?:19|20)\\d\\d(?!\\d|[.,]\\d)", xl,
            perl = TRUE))[[1]])
    y <- unique(y[y <= ye])
    if (grepl("el a[ñn]o pasado|el pasado a[ñn]o|el a[ñn]o anterior",
        xl)) y <- unique(c(y, ye - 1L))
    y
}

#' Contrastar «lo recaudado» con la medida impuestos + cotizaciones (y la AEAT)
#' @export
contraste_recaudacion_total <- function(con,
        autor = "regla:recaudacion-total-v1") {
    S <- recaudacion_total_serie(con)
    A <- .rt_aeat(con)
    .cd_reset(con, autor)
    L <- as.integer(max(names(S$total)))
    f0 <- function(x) .c2_fmt(x, 0)
    f1 <- function(x) .c2_fmt(x, 1)
    cand <- .cd_cand(con,
        paste0("recaud|impuestos|cotizaciones|presi[óo]n fiscal|ingresos ",
            "(p[úu]blicos|fiscales|tributarios)"), cifra = "\\d", ctx = FALSE)
    # las fichas que el asistente dejó como «otra magnitud» con la AEAT: la
    # regla las revisa con la medida nueva
    previas <- DBI::dbGetQuery(con,
        "SELECT DISTINCT a.id, a.literal, substr(COALESCE(p.publicado_en,
                a.fecha_dicho,
                a.creado_en), 1, 10) AS emision
            FROM afirmacion a
            JOIN contraste_cifra c ON c.afirmacion_id = a.id AND c.serie =
                'aeat_recaudacion' AND c.autor = 'asistente:claude'
            LEFT JOIN transcripcion tr ON tr.id = substr(a.origen_id, 1,
                instr(a.origen_id, '#') - 1)
            LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id
            WHERE a.verificado_por IS NULL AND a.contrastado_por =
                'asistente:claude'")
    cand <- rbind(cand[, c("id", "literal", "emision")],
        previas[!previas$id %in% cand$id & !is.na(previas$emision),
            c("id", "literal", "emision")])
    cand <- cand[!duplicated(cand$id), ]
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    for (k in seq_len(nrow(cand))) {
        x <- cand$literal[k]
        xl <- .c2_num_palabra(tolower(x))
        em <- as.Date(cand$emision[k])
        ye <- as.integer(format(em, "%Y"))
        if (
                !grepl(
                    paste0("recaud|impuestos|cotizaciones|presi[óo]n fiscal|",
                        "ingresos (p[úu]blicos|fiscales|tributarios)"), xl)) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next }
        if (grepl(.C2_ENCUESTA, xl, perl = TRUE) ||
                grepl(.C2_PROMESA, xl, perl = TRUE) || .cd_fut(xl) ||
                grepl(.C2_TERR, xl, perl = TRUE) ||
                grepl(.RT_ESPECIFICO, xl, perl = TRUE) ||
                grepl(.MACRO_OTRO, xl, perl = TRUE) &&
                !grepl("espa[ñn]a", xl) ||
                grepl(
                    paste0("coste laboral|del pib|por habitante|per ",
                        "c[áa]pita|\\bmedia\\b|promedio|euros? al (a[ñn]o|",
                        "mes)|por trabajador|cada espa"), xl, perl = TRUE) ||
                grepl(
                    paste0("administraci[óo]n general|primeros meses|lo que ",
                        "(va|llevamos)|en lo que|mismo (periodo|per[ií]odo)|",
                        "\\bhasta\\b|por encima de (su )?previsi|",
                        "extraordinari|inflaci[óo]n|sobre ?recaud"), xl,
                    perl = TRUE)) { n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next }
        yy <- sort(.rt_anios(xl, em))
        via_ctx <- FALSE
        # sin año en la frase: el de las frases vecinas, solo si dan exactamente
        # dos
        if (!length(yy) && grepl("m[áa]s", xl)) {
            yc <- .rt_anios(tolower(.cd_contexto(con, cand$id[k], 2L)[[1]]), em)
            if (length(yc) == 2) { yy <- sort(yc)
                via_ctx <- TRUE }
            # o la misma cifra dicha con años en otra frase de la misma
            # transcripción
            if (!via_ctx) {
                cf <- regmatches(xl, regexpr("\\d{1,3}(\\.\\d{3})+", xl))
                if (length(cf)) {
                    tr <- DBI::dbGetQuery(con,
                        paste0("SELECT literal FROM afirmacion WHERE ",
                            "origen_id LIKE ? AND id != ? AND literal LIKE ?"),
                        params = list(paste0(sub("#.*$", "",
                            DBI::dbGetQuery(con,
                                "SELECT origen_id FROM afirmacion WHERE id = ?",
                                params = list(cand$id[k]))$origen_id), "#%"),
                            cand$id[k], paste0("%", cf, "%")))
                    ys <- lapply(tolower(tr$literal), .rt_anios, em = em)
                    ys <- ys[vapply(ys, length, 0L) == 2]
                    if (length(ys)) { yy <- sort(ys[[1]])
                        via_ctx <- TRUE }
                }
            }
        }
        q <- Filter(function(z) z$kind %in% c("eur", "bare") && z$mult >= 1e6 &&
            z$v >= 1e9, .c2_qty(xl))
        p <- .cd_pcts(xl)
        if (length(yy) < 1 || length(yy) > 2 || (length(q) + length(p)) != 1) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next }
        if (length(yy) == 1 &&
                !grepl(
                    paste0("cotizaciones|todas las administraciones|",
                        "presi[óo]n fiscal|ingresos p[úu]blicos|",
                        "recaudaci[óo]n total|total de (la )?recaudaci"), xl)) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next }   # el nivel de «recaudación» a secas lo mide la AEAT
        incremento <- length(yy) == 2 &&
            grepl(
                paste0("m[áa]s|extra|increment|aument|subid|crec|menos|",
                    "respecto|en relaci[óo]n|frente a|que en|desde"), xl)
        y0 <- if (length(yy) == 2) yy[1] else NA_integer_
        y1 <- yy[length(yy)]
        if (length(yy) == 2 && !incremento) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next }
        trunc <- y1 > L
        if (trunc && y1 < ye) { n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            # año posterior sin publicar y distinto del de la emisión
            next }
        y1c <- min(y1, L)
        if (!is.na(y0) &&
                (y0 >= y1c || !as.character(y0) %in% names(S$total) ||
                    !as.character(y0) %in% names(A$serie))) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next }
        if (is.na(y0) && trunc) { n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next }
        ch <- as.character
        tot <- S$total
        aeat <- A$serie
        if (length(q) == 1) {
            q1 <- q[[1]]
            obs_t <- if (!is.na(y0)) tot[[ch(y1c)]] -
                tot[[ch(y0)]] else tot[[ch(y1c)]]
            obs_a <- if (!is.na(y0)) {
                if (!ch(y1c) %in% names(aeat)) NA_real_ else aeat[[ch(y1c)]] -
                    aeat[[ch(y0)]]
            } else if (ch(y1c) %in% names(aeat)) aeat[[ch(y1c)]] else NA_real_
            ok_t <- .c2_ok_qty(q1, obs_t * 1e6)
            ok_a <- if (is.finite(obs_a)) .c2_ok_qty(q1, obs_a *
                1e6) else list(ok = FALSE, tol = NA)
            if (!identical(q1$rel, "=")) {
                ok_t$ok <- ok_t$ok && abs(obs_t * 1e6 / q1$v - 1) <= .35
                ok_a$ok <- ok_a$ok && is.finite(obs_a) &&
                    # «más de X» solo cuenta si la medida está cerca de X
                    abs(obs_a * 1e6 / q1$v - 1) <= .35 }
            if (is.na(y0) && !ok_t$ok && !ok_a$ok) {
                n[["no_coincide"]] <- n[["no_coincide"]] + 1L
                next }   # nivel de un año: la AEAT ya tiene su regla
            if (!ok_t$ok && !ok_a$ok) {
                n[["no_coincide"]] <- n[["no_coincide"]] + 1L
                .CD$log <- rbind(.CD$log,
                    data.frame(regla = "recaudacion-total", id = cand$id[k],
                        estado = "no_coincide", literal = x,
                        nota = sprintf("total %s M, AEAT %s M", f0(obs_t),
                            f0(obs_a)), ctx = FALSE, doc = NA_character_,
                        stringsAsFactors = FALSE))
                next }
            dicho <- q1$v / 1e6
            unidad <- "M€"
            cifra_txt <- sprintf("%s millones de euros", q1$cif)
        } else {
            p1 <- p[[1]]
            if (is.na(y0)) { n[["sin_regla"]] <- n[["sin_regla"]] + 1L
                next }
            obs_t <- 100 * (tot[[ch(y1c)]] / tot[[ch(y0)]] - 1)
            obs_a <- if (ch(y1c) %in% names(aeat)) 100 *
                (aeat[[ch(y1c)]] / aeat[[ch(y0)]] - 1) else NA_real_
            ok_t <- list(ok = .cd_ok_pct(p1, obs_t, mult = 2),
                tol = if (p1$dec) 0.2 else 1)
            ok_a <- list(ok = is.finite(obs_a) &&
                .cd_ok_pct(p1, obs_a, mult = 2), tol = ok_t$tol)
            if (!ok_t$ok && !ok_a$ok) {
                n[["no_coincide"]] <- n[["no_coincide"]] + 1L
                next }
            dicho <- p1$v
            unidad <- "%"
            cifra_txt <- paste0(p1$cif, " %")
        }
        # ---- relativo y tendencia (siempre) ----
        yrs <- if (!is.na(y0)) ch(y0:y1c) else ch((y1c - 7):y1c)
        yrs <- yrs[yrs %in% names(tot)]
        i0 <- if (!is.na(y0)) y0 else y1c - 7L
        ci <- 100 *
            ((tot[[ch(y1c)]] / S$ipc[[ch(y1c)]]) /
                (tot[[ch(i0)]] / S$ipc[[ch(i0)]]) - 1)
        pf0 <- S$pf[[ch(i0)]]
        pf1 <- S$pf[[ch(y1c)]]
        hab1 <- tot[[ch(y1c)]] * 1e6 / S$hab[[ch(y1c)]]
        hab0 <- tot[[ch(i0)]] * 1e6 / S$hab[[ch(i0)]]
        rup <- cifra_rupturas()
        cr <- rup[rup > i0 & rup <= y1c]
        ciclo <- if (!is.na(y0)) tryCatch(cifra_ciclo(S$total, i0, y1c,
            decimales = 1), error = function(e) NULL) else NULL
        marcas <- paste0(if (length(cr)) paste0("El periodo cruza ",
            paste(ifelse(cr == 2008, "la crisis de 2008",
                ifelse(cr == 2020, "la covid (2020)", as.character(cr))),
                collapse = " y "),
            "; la presión fiscal sube en las crisis porque cae el PIB. ") else
                "",
            if (!is.null(ciclo)) ciclo$texto else "")
        quien <- if (ok_t$ok &&
                ok_a$ok) "las dos medidas" else if (
                        ok_t$ok) "impuestos y cotizaciones" else "AEAT"
        ctx_txt <- if (
                via_ctx) sprintf(
                    paste0(" La frase no dice los años: se toman de las ",
                        "frases vecinas o de otra frase de la misma ",
                        "intervención con la misma cifra (%d→%d)."), y0,
                    y1) else ""
        trunc_txt <- if (
                trunc) sprintf(
                    paste0(" %d aún no está publicado: se compara con %d, el ",
                        "último año publicado, y la cifra de %d será mayor si ",
                        "la recaudación sigue creciendo."), y1, y1c, y1) else ""
        per <- if (!is.na(y0)) sprintf("%d→%d", y0, y1c) else as.character(y1c)
        nota <- sprintf(
            paste0("Dice %s%s. Medida «impuestos y cotizaciones sociales de ",
                "todas las administraciones» (Eurostat gov_10a_taxag, %% del ",
                "PIB, por el PIB corriente del INE): %s %s (%s), %s M€ → %s ",
                "M€; en euros constantes %s %%; del %s %% al %s %% del PIB; ",
                "por habitante %s € → %s €. AEAT (solo tributos que gestiona; ",
                "sin cotizaciones): %s. Encaja con: %s (tolerancia %s; ",
                "criterio común).%s %s Contraste por regla, sin verificar por ",
                "una persona."),
            cifra_txt,
            if (!is.na(y0)) sprintf(" entre %d y %d", y0,
                y1) else sprintf(" en %d", y1),
            if (unidad == "M€") f0(obs_t) else f1(obs_t),
            if (is.na(y0)) (if (unidad ==
                    "M€") "M€ en el año" else "%") else if (unidad ==
                            "M€") "M€ de aumento" else "% de aumento", per,
            f0(tot[[ch(i0)]]), f0(tot[[ch(y1c)]]), f1(ci), f1(pf0), f1(pf1),
            f0(hab0), f0(hab1),
            if (is.finite(obs_a)) sprintf("%s %s",
                if (unidad == "M€") f0(obs_a) else f1(obs_a),
                if (unidad == "M€") "M€" else "%") else "sin dato del año",
            quien,
            if (unidad == "M€") sprintf("±%s M€ o desigualdad si dice «más de»",
                f0(ok_t$tol / 1e6)) else sprintf("±%s puntos", ok_t$tol),
            paste0(ctx_txt, trunc_txt), marcas)
        mk <- function(medida, serie, doc, obs, ok, vi, vf,
                extra = list()) c(list(cifra_dicha = cifra_txt,
                    valor_dicho = dicho, unidad = unidad,
                    magnitud = "lo recaudado en impuestos",
                    periodo_dicho = if (!is.na(y0)) sprintf("%d→%d", y0,
                        y1) else as.character(y1), serie = serie,
                    medida = medida, periodo = per,
                    valor_oficial = round(obs, 1), valor_inicio = round(vi, 1),
                    valor_fin = round(vf, 1),
                    veredicto = if (ok) "coincide" else "otra_magnitud",
                    documento_id = doc), extra)
        fila_t <- mk(
            paste0("Impuestos y cotizaciones sociales de todas las ",
                "administraciones (Eurostat gov_10a_taxag × PIB del INE)"),
            "eurostat_cofog", S$doc_pf, obs_t, ok_t$ok, tot[[ch(i0)]],
            tot[[ch(y1c)]],
            list(constantes_pct = round(ci, 1), pct_pib_inicio = pf0,
                pct_pib_fin = pf1, por_habitante = round(hab1, 0),
                tendencia = cifra_tendencia(tot[yrs], 0),
                seguridad = if (trunc || via_ctx) "media" else "alta",
                porque = sprintf(
                    paste0("Mide el total de impuestos y cotizaciones de ",
                        "Estado, comunidades, entes locales y Seguridad ",
                        "Social. %s%s PIB del ",
                        "INE (tabla 80109) ",
                        "archivado: %s."), if (ok_t$ok) paste0("La ",
                            "cifra dicha encaja. ") else paste0("La cifra ",
                                "dicha no encaja. "), marcas, S$doc_pib)))
        filas <- list(fila_t)
        if (
                is.finite(obs_a)) filas[[2]] <- mk(
                    paste0("AEAT, ingresos tributarios netos (Estado, ",
                        "comunidades y entes locales; sin cotizaciones)"),
                    "aeat_recaudacion", A$doc, obs_a, ok_a$ok, aeat[[ch(i0)]],
                    aeat[[ch(y1c)]],
                    list(seguridad = "alta",
                        porque = if (
                                ok_a$ok) paste0("La cifra dicha encaja ",
                                    "también con la recaudación tributaria de ",
                                    "la AEAT.") else paste0("Otra magnitud: ",
                                        "solo los tributos que gestiona la ",
                                        "AEAT, sin cotizaciones sociales; la ",
                                        "frase habla del total pagado.")))
        .cd_w(con, cand$id[k], "coincide", S$doc_pf, nota, autor,
            "recaudacion-total", x, cifras = filas)
        n[["coincide"]] <- n[["coincide"]] + 1L
    }
    message(
        sprintf(
            paste0("Recaudación total (impuestos + cotizaciones): %d frases ",
                "· %d coinciden · %d no encajan (no escritas) · %d sin regla"),
            nrow(cand), n[["coincide"]], n[["no_coincide"]], n[["sin_regla"]]))
    invisible(n)
}
