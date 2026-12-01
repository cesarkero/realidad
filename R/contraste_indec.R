# =============================================================================
# contraste_indec.R  —  Argentina: recesión técnica y pobreza (INDEC)
# (sin verificar)
#
# regla:indec-argentina-v1. Series del INDEC archivadas con sha256 (clave
# indec_argentina en series.csv; documentos «INDEC (Argentina)» del acervo):
#   - EMAE mensual desestacionalizado (sh_emae_mensual_base2004.xls);
#   - PIB trimestral desestacionalizado (sh_oferta_demanda_desest_*.xls);
#   - pobreza e indigencia de la EPH, 31 aglomerados, por semestre
#     (cuadros_informe_pobreza_*.xls: Cuadro 1 y Cuadro 4.1, con CABA y GBA).
# Recesión técnica = dos trimestres seguidos de caída del PIB desestacionalizado
# (con el EMAE como adelanto mensual si el PIB del último trimestre aún no se
# ha publicado: se dice en la nota).
# Frases que cubre (todas con país Argentina, fecha de lo dicho >= publicación
# de la serie, modelo/contraste/indec_publicaciones.csv):
#   1. «… Argentina entra en recesión técnica» (coincide si el EMAE da dos
#      trimestres seguidos de caída hasta la fecha dicha);
#   2. «Milei/Milley había metido a Argentina en una recesión, lo cual no es
#      cierto» (la frase niega la recesión: no_coincide si la hay);
#   3. pobreza de «Buenos Aires / la capital argentina» con un % (frente al
#      Cuadro 4.1: CABA, Partidos del GBA y GBA, personas);
#   4. «uno de cada tres argentinos está en pobreza» (31 aglomerados);
#   5. «N millones de pobres» (otra_magnitud: el INDEC publica el total de 31
#      aglomerados, no el nacional).
# Las frases con varias afirmaciones no se tocan: el trozo contrastado se
# guarda como afirmación hija (mismo origen, otro literal) y la madre sigue
# con su contraste. En relativo: nivel frente al mes o trimestre previo a
# Milei (nov-2023 / 4T 2023) y frente al máximo; aviso de la caída de 2020.
# Modo seco: options(realidad.cd_seco = TRUE).
# =============================================================================

.IA_AUTOR <- "regla:indec-argentina-v1"
.IA_MES <- c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio",
    "agosto", "septiembre", "octubre", "noviembre", "diciembre")

.ia_doc <- function(con, patron) {
    d <- DBI::dbGetQuery(con, "SELECT d.id, d.url, f.ruta_archivo r, f.sha256
        FROM acervo_documento d JOIN fuente f ON f.id = d.fuente_id
        WHERE d.organismo = 'INDEC (Argentina)' AND d.url LIKE ?
        ORDER BY d.url DESC LIMIT 1", params = list(patron))
    if (!nrow(d) || is.na(d$r) || !file.exists(d$r)) return(NULL)
    as.list(d)
}

.ia_num <- function(z) suppressWarnings(as.numeric(z))
.ia_es <- function(x, d = 1) format(round(x, d), decimal.mark = ",",
    big.mark = ".", nsmall = d)

# PIB desestacionalizado: data.frame(anio, trim, pib, qoq)
.ia_pib <- function(D) {
    p <- as.data.frame(readxl::read_excel(D$r, sheet = 1, col_names = FALSE,
        .name_repair = "minimal"))
    a <- NA; f <- list()
    for (i in seq_len(nrow(p))) {
        if (!is.na(p[i, 1]) && grepl("^\\d{4}$", p[i, 1])) a <- p[i, 1]
        if (!is.na(p[i, 2]) && p[i, 2] %in% c("I", "II", "III", "IV"))
            f[[length(f) + 1L]] <- data.frame(anio = as.integer(a),
                trim = match(p[i, 2], c("I", "II", "III", "IV")),
                pib = .ia_num(p[i, 3]))
    }
    q <- do.call(rbind, f)
    q <- q[order(q$anio, q$trim), ]
    q$qoq <- c(NA, diff(q$pib) / utils::head(q$pib, -1) * 100)
    q
}

# EMAE desestacionalizado mensual y trimestral (media de 3 meses completos)
.ia_emae <- function(D) {
    e <- as.data.frame(readxl::read_excel(D$r, sheet = 1, col_names = FALSE,
        .name_repair = "minimal"))
    mes <- c(Enero = 1, Febrero = 2, Marzo = 3, Abril = 4, Mayo = 5,
        Junio = 6, Julio = 7, Agosto = 8, Septiembre = 9, Octubre = 10,
        Noviembre = 11, Diciembre = 12)
    y <- NA; f <- list()
    for (i in seq_len(nrow(e))) {
        if (!is.na(e[i, 1]) && grepl("^\\d{4}$", e[i, 1]))
            y <- as.integer(e[i, 1])
        if (!is.na(e[i, 2]) && e[i, 2] %in% names(mes))
            f[[length(f) + 1L]] <- data.frame(anio = y, mes = mes[[e[i, 2]]],
                des = .ia_num(e[i, 5]))
    }
    m <- do.call(rbind, f)
    m <- m[order(m$anio, m$mes), ]
    m$trim <- ceiling(m$mes / 3)
    q <- stats::aggregate(des ~ anio + trim, m, function(v) c(mean(v),
        length(v)))
    q <- data.frame(anio = q$anio, trim = q$trim, des = q$des[, 1],
        n = q$des[, 2])
    q <- q[q$n == 3, ]
    q <- q[order(q$anio, q$trim), ]
    q$qoq <- c(NA, diff(q$des) / utils::head(q$des, -1) * 100)
    list(m = m, q = q)
}

# pobreza: serie de personas (Cuadro 1) y áreas del Cuadro 4.1
.ia_pobreza <- function(D) {
    c1 <- as.data.frame(readxl::read_excel(D$r, sheet = "Cuadro 1",
        col_names = FALSE, .name_repair = "minimal"))
    pers <- unlist(c1[7, -1]); ind <- unlist(c1[11, -1])
    per <- sub("\\*|\\s*\\(\\d\\)", "", unlist(c1[3, -1]))
    serie <- data.frame(periodo = per, pobreza = .ia_num(pers),
        indigencia = .ia_num(ind))
    c4 <- as.data.frame(readxl::read_excel(D$r, sheet = "Cuadro 4.1",
        col_names = FALSE, .name_repair = "minimal"))
    ar <- data.frame(area = trimws(c4[[1]]), hog = .ia_num(c4[[3]]),
        pers = .ia_num(c4[[7]]), miles = .ia_num(c4[[6]]))
    list(serie = serie[!is.na(serie$pobreza), ], areas = ar)
}

.ia_pub <- function() {
    f <- file.path(.raiz(), "modelo", "contraste", "indec_publicaciones.csv")
    utils::read.csv(f, stringsAsFactors = FALSE)
}

.ia_hijo <- function(con, r, literal) {
    if (identical(literal, r$literal)) return(r$id)
    id <- DBI::dbGetQuery(con, "SELECT id FROM afirmacion WHERE origen_tipo = ?
        AND origen_id = ? AND literal = ?", params = list(r$origen_tipo,
        r$origen_id, literal))$id
    if (length(id)) return(id[1])
    id <- nuevo_id("afi")
    if (isTRUE(getOption("realidad.cd_seco", FALSE))) return(id)
    DBI::dbExecute(con, "INSERT OR IGNORE INTO afirmacion (id, origen_tipo,
        origen_id, fuente_id, quien_ente_id, quien_literal, t_inicio, literal,
        tipo, estado, version_reglas, creado_en, fecha_dicho, atribucion)
        VALUES (?, ?, ?, ?, ?, ?, ?, ?, 'dato', 'pendiente', ?, ?, ?, ?)",
        params = list(id, r$origen_tipo, r$origen_id, r$fuente_id,
            r$quien_ente_id, r$quien_literal, r$t_inicio, literal,
            .ACERVO_REGLAS, .ahora(), r$fecha_dicho, r$atribucion))
    id
}

# texto común de recesión: devuelve lista(hay, nota, cifras, doc)
.ia_recesion <- function(E, P, DE, DP, fecha) {
    q <- E$q
    ult <- q[nrow(q), ]
    pen <- q[nrow(q) - 1L, ]
    hay <- ult$qoq < 0 && pen$qoq < 0
    p <- P[!is.na(P$qoq), ]
    pu <- p[nrow(p), ]
    pre <- P[P$anio == 2023 & P$trim == 4, ]
    m <- E$m
    nov <- m$des[m$anio == 2023 & m$mes == 11]
    ult_m <- m[nrow(m), ]
    mx <- m[which.max(m$des), ]
    base24 <- P[P$anio %in% 2023:2024 & P$trim %in% c(4, 1, 2), ]
    nombre <- function(a, t) sprintf("%dT %d", t, a)
    nota <- sprintf(paste0(
        "Porque en el INDEC (documentos %s y %s, sha256 %s… y %s…) el PIB ",
        "desestacionalizado cayó un %s %% en el %s (%s frente a %s millones de ",
        "pesos de 2004) tras subir un %s %% en el trimestre anterior, y el ",
        "EMAE desestacionalizado (el adelanto mensual del PIB) cayó un %s %% ",
        "en el %s y un %s %% en el %s (media de sus tres meses): dos ",
        "trimestres seguidos de caída, que es la definición de recesión ",
        "técnica. Matiz: con cuentas nacionales solo está confirmada la caída ",
        "del %s; el PIB del %s se publica después del EMAE y no está en el ",
        "archivo, así que el segundo trimestre de caída viene del EMAE. En ",
        "relativo: la actividad (EMAE) de %s-%d es un %s %% %s a la de ",
        "noviembre de 2023 (último mes antes de Milei, que asumió el 10-12-",
        "2023) y %s %% por debajo del máximo (%s-%d); el PIB del %s es un ",
        "%s %% superior al del 4T 2023. Contexto: el PIB ya cayó tres ",
        "trimestres seguidos entre el 4T 2023 y el 2T 2024 (%s %%, %s %% y ",
        "%s %%), y la serie larga incluye la caída de 2020 por la pandemia."),
        DE$id, DP$id, substr(DE$sha256, 1, 8), substr(DP$sha256, 1, 8),
        .ia_es(abs(pu$qoq)), nombre(pu$anio, pu$trim),
        .ia_es(pu$pib, 0), .ia_es(P$pib[nrow(P) - 1L], 0),
        .ia_es(P$qoq[nrow(P) - 1L]),
        .ia_es(abs(pen$qoq)), nombre(pen$anio, pen$trim),
        .ia_es(abs(ult$qoq)), nombre(ult$anio, ult$trim),
        nombre(pu$anio, pu$trim), nombre(ult$anio, ult$trim),
        .IA_MES[ult_m$mes], ult_m$anio,
        .ia_es(abs((ult_m$des / nov - 1) * 100)),
        if (ult_m$des >= nov) "superior" else "inferior",
        .ia_es(abs((ult_m$des / mx$des - 1) * 100)),
        .IA_MES[mx$mes], mx$anio, nombre(pu$anio, pu$trim),
        .ia_es((pu$pib / pre$pib - 1) * 100),
        .ia_es(base24$qoq[base24$anio == 2023 & base24$trim == 4]),
        .ia_es(base24$qoq[base24$anio == 2024 & base24$trim == 1]),
        .ia_es(base24$qoq[base24$anio == 2024 & base24$trim == 2]))
    list(hay = hay, nota = nota, ult = ult, pen = pen, pu = pu)
}

#' Argentina: recesión técnica y pobreza frente al INDEC
#' @export
contraste_indec <- function(con, autor = .IA_AUTOR) {
    .mk_reset(con, autor)
    DE <- .ia_doc(con, "%sh_emae_mensual_base2004.xls")
    DP <- .ia_doc(con, "%sh_oferta_demanda_desest_09_26.xls")
    DO <- .ia_doc(con, "%cuadros_informe_pobreza_09_26.xls")
    if (is.null(DE) || is.null(DP) || is.null(DO)) return(invisible(0L))
    E <- .ia_emae(DE); P <- .ia_pib(DP); PO <- .ia_pobreza(DO)
    pub <- .ia_pub()
    f_emae <- as.Date(pub$publicado[pub$serie == "emae"])
    f_pob <- as.Date(pub$publicado[pub$serie == "pobreza_eph"])
    a <- DBI::dbGetQuery(con, "SELECT a.*, COALESCE(a.fecha_dicho,
        substr(f.fecha_publicacion, 1, 10)) AS fecha
        FROM afirmacion a LEFT JOIN fuente f ON f.id = a.fuente_id
        WHERE a.tipo IN ('dato', 'hecho', 'prediccion', 'mensaje') AND
        a.verificado_por IS NULL AND a.literal LIKE '%rgentin%' AND
        (a.literal LIKE '%recesi%' OR a.literal LIKE '%pobre%') AND
        (a.estado = 'pendiente' OR a.contrastado_por IS NULL OR
        a.literal LIKE '%recesi_n t_cnica%' OR
        a.contrastado_por LIKE 'regla:triaje%' OR
        a.contrastado_por LIKE 'regla:sin-%' OR
        a.contrastado_por LIKE 'regla:acervo%' OR
        a.contrastado_por = ?)", params = list(autor))
    n <- 0L
    es_pais <- "rgentin"
    for (k in seq_len(nrow(a))) {
        r <- a[k, ]; x <- r$literal; fe <- as.Date(r$fecha)
        if (is.na(fe)) next
        # 1. «… Argentina entra en recesión técnica»
        fr <- regmatches(x, regexpr(paste0("que (justo )?hoy [^.]*?rgentina ",
            "(entra|est[áa]|ha entrado)[^.,]*recesi[óo]n t[ée]cnica"), x,
            perl = TRUE))
        if (length(fr) && fe >= f_emae) {
            R <- .ia_recesion(E, P, DE, DP, fe)
            id <- .ia_hijo(con, r, fr)
            est <- if (R$hay) "coincide" else "no_coincide"
            nota <- paste0(R$nota, " Sobre «hoy»: el EMAE con datos hasta ",
                "septiembre se publicó el 20-11-2026 según el gráfico del ",
                "vídeo citado (pista, no documento INDEC): no se puede ",
                "confirmar que la noticia saliera ese mismo día. «Ha hundido ",
                "la economía» (en la frase madre) es una valoración, no un ",
                "dato: la caída desde el máximo es la indicada. Regla ",
                "indec-argentina-v1, sin verificar por una persona.")
            .d4_w(con, id, est, DP$id, nota, autor, list(list(
                cifra_dicha = "recesión técnica", unidad = "trimestres",
                magnitud = "dos trimestres seguidos de caída del PIB",
                periodo_dicho = format(fe), serie = "indec_argentina",
                medida = "INDEC, EMAE desestacionalizado (media trimestral)",
                periodo = "2T-3T 2026", valor_oficial = 2,
                valor_inicio = R$pen$des, valor_fin = R$ult$des,
                veredicto = est, seguridad = "media",
                porque = sprintf("EMAE: %s %% y %s %% trimestrales",
                    .ia_es(R$pen$qoq), .ia_es(R$ult$qoq)),
                documento_id = DE$id)), x)
            n <- n + 1L; next
        }
        # 2. «había metido a Argentina en una recesión, lo cual no es cierto»
        if (grepl("recesi", x) && grepl("lo cual no es cierto", x) &&
                grepl("metido|llevado|hundido|provocado", x) &&
                fe >= f_emae) {
            R <- .ia_recesion(E, P, DE, DP, fe)
            est <- if (R$hay) "no_coincide" else "coincide"
            nota <- paste0(R$nota, " Por eso «no es cierto» no coincide con ",
                "el INDEC: Argentina sí está en recesión técnica (EMAE) y ya ",
                "tuvo otra en 2023-2024 con Milei en el gobierno desde el ",
                "10-12-2023. Lo que los datos no resuelven es la atribución ",
                "causal («metido»): ninguna serie mide de quién es la culpa. ",
                "Regla indec-argentina-v1, sin verificar por una persona.")
            .d4_w(con, r$id, est, DP$id, nota, autor, list(list(
                cifra_dicha = "recesión", unidad = "trimestres",
                magnitud = "Argentina en recesión técnica",
                periodo_dicho = format(fe), serie = "indec_argentina",
                medida = "INDEC, EMAE desestacionalizado (media trimestral)",
                periodo = "2T-3T 2026", valor_oficial = 2, veredicto = est,
                seguridad = "media", porque = "Dos trimestres seguidos de caída",
                documento_id = DE$id)), x)
            n <- n + 1L; next
        }
        if (fe < f_pob) next
        ult_p <- PO$serie[nrow(PO$serie), ]
        ar <- PO$areas
        # 3. pobreza de Buenos Aires / la capital argentina con un %
        fr <- regmatches(x, regexpr(paste0("el \\d+ ?%, el \\d+ ?% de la ",
            "poblaci[óo]n de Buenos Aires[^.]*es pobre"), x, perl = TRUE))
        if (length(fr)) {
            cifs <- as.numeric(regmatches(fr, gregexpr("\\d+(?= ?%)", fr,
                perl = TRUE))[[1]])
            caba <- ar$pers[which(ar$area == "Ciudad Autónoma de Buenos Aires")]
            cabah <- ar$hog[which(ar$area == "Ciudad Autónoma de Buenos Aires")]
            pgba <- ar$pers[which(ar$area == "Partidos del GBA")]
            gba <- ar$pers[which(ar$area == "Gran Buenos Aires")]
            ok <- any(abs(cifs - caba) <= 0.05 * caba)
            est <- if (ok) "coincide" else "no_coincide"
            id <- .ia_hijo(con, r, fr)
            nota <- sprintf(paste0(
                "Porque en la EPH del INDEC (documento %s, sha256 %s…; ",
                "Cuadro 4.1, 1.er semestre de 2026, personas bajo la línea de ",
                "pobreza) la Ciudad Autónoma de Buenos Aires tiene un %s %% ",
                "(%s %% de hogares), los Partidos del GBA un %s %% y el Gran ",
                "Buenos Aires en conjunto un %s %%; ninguna cifra es el %s %%.",
                " En relativo: el total de los 31 aglomerados es un %s %% ",
                "(%s %% en 2S 2023, último semestre antes de Milei). Matices: ",
                "«Buenos Aires» puede ser la Ciudad, la provincia o el Gran ",
                "Buenos Aires, y el Instituto de Estadística de la Ciudad ",
                "usa otra canasta y otra encuesta (no archivadas aquí); con la ",
                "medida oficial nacional la Ciudad queda en torno a la mitad ",
                "de lo dicho. Regla indec-argentina-v1, sin verificar por una ",
                "persona."),
                DO$id, substr(DO$sha256, 1, 8), .ia_es(caba), .ia_es(cabah),
                .ia_es(pgba), .ia_es(gba),
                paste(cifs, collapse = " ni el "), .ia_es(ult_p$pobreza),
                .ia_es(PO$serie$pobreza[PO$serie$periodo ==
                    "2do. semestre 2023"]))
            .d4_w(con, id, est, DO$id, nota, autor, list(list(
                cifra_dicha = paste0(cifs, " %", collapse = ", "),
                valor_dicho = cifs[1], unidad = "%",
                magnitud = "personas pobres en Buenos Aires (capital)",
                periodo_dicho = format(fe), serie = "indec_argentina",
                medida = "INDEC EPH, pobreza personas, CABA",
                periodo = "1S 2026", valor_oficial = caba,
                diferencia_pct = (cifs[1] - caba) / caba * 100,
                veredicto = est, seguridad = "media",
                porque = "CABA 11,1 %; GBA 32,1 %", documento_id = DO$id)),
                x)
            n <- n + 1L; next
        }
        # 4. «uno de cada tres argentinos está en pobreza»
        fr <- regmatches(x, regexpr(paste0("uno de cada tres argentinos ",
            "est[áa] en (estado de )?pobreza"), x, perl = TRUE))
        if (length(fr)) {
            v <- ult_p$pobreza
            ok <- abs(100 / 3 - v) <= 0.05 * 100 / 3
            est <- if (ok) "coincide" else "no_coincide"
            id <- .ia_hijo(con, r, fr)
            nota <- sprintf(paste0(
                "Porque en la EPH del INDEC (documento %s, sha256 %s…; ",
                "Cuadro 1, personas bajo la línea de pobreza, 31 aglomerados ",
                "urbanos) el 1.er semestre de 2026 da un %s %%, frente a 33,3 ",
                "%% de «uno de cada tres» (diferencia dentro del ±5 %% ",
                "relativo). En relativo: era un %s %% en 2S 2023 (último ",
                "semestre antes de Milei), subió a %s %% en 1S 2024, bajó a ",
                "%s %% en 2S 2025 y ha repuntado a %s %% con la caída del ",
                "PIB; hoy está por debajo del nivel que había al llegar ",
                "Milei. Matiz: el INDEC mide solo 31 aglomerados urbanos, no ",
                "todo el país. Regla indec-argentina-v1, sin verificar por una",
                " persona."),
                DO$id, substr(DO$sha256, 1, 8), .ia_es(v),
                .ia_es(PO$serie$pobreza[PO$serie$periodo ==
                    "2do. semestre 2023"]),
                .ia_es(PO$serie$pobreza[PO$serie$periodo ==
                    "1er. semestre 2024"]),
                .ia_es(PO$serie$pobreza[PO$serie$periodo ==
                    "2do. semestre 2025"]), .ia_es(v))
            .d4_w(con, id, est, DO$id, nota, autor, list(list(
                cifra_dicha = "uno de cada tres", valor_dicho = 33.3,
                unidad = "%", magnitud = "personas pobres en Argentina",
                periodo_dicho = format(fe), serie = "indec_argentina",
                medida = "INDEC EPH, pobreza personas, 31 aglomerados",
                periodo = "1S 2026", valor_oficial = v,
                diferencia_pct = (33.3 - v) / v * 100, veredicto = est,
                seguridad = "media", porque = "32,3 % frente a 33,3 %",
                documento_id = DO$id)), x)
            n <- n + 1L; next
        }
        # 5. «N millones de pobres» en Argentina
        mm <- regmatches(x, regexpr("\\d+(?:[.,]\\d+)? millones de pobres", x,
            perl = TRUE))
        if (length(mm) && grepl("All[ií] hay|hay ", x)) {
            v <- .ia_num(sub(",", ".", sub(" millones.*", "", mm)))
            tot <- ar$miles[which(ar$area == "Total 31 aglomerados urbanos")] / 1000
            nota <- sprintf(paste0(
                "Porque el INDEC (EPH, documento %s, sha256 %s…; Cuadro 4.1) ",
                "no publica un total nacional de pobres: mide %s millones de ",
                "personas pobres en los 31 aglomerados urbanos (un %s %% de ",
                "sus habitantes, 1.er semestre de 2026). Los %s millones ",
                "dichos serían una extrapolación de ese porcentaje a todo el ",
                "país (hace falta la población total, que no está archivada ",
                "aquí): es otra magnitud, no se juzga como coincide ni como ",
                "no coincide. En relativo: la tasa es menor que en 2S 2023 ",
                "(%s %%). Regla indec-argentina-v1, sin verificar por una ",
                "persona."), DO$id, substr(DO$sha256, 1, 8), .ia_es(tot, 2),
                .ia_es(ult_p$pobreza), v, .ia_es(PO$serie$pobreza[
                    PO$serie$periodo == "2do. semestre 2023"]))
            .d4_w(con, r$id, "otra_magnitud", DO$id, nota, autor, list(list(
                cifra_dicha = mm, valor_dicho = v, unidad = "M personas",
                magnitud = "personas pobres, total país",
                periodo_dicho = format(fe), serie = "indec_argentina",
                medida = "INDEC EPH, personas pobres, 31 aglomerados",
                periodo = "1S 2026", valor_oficial = tot,
                veredicto = "otra_magnitud", seguridad = "media",
                porque = "El INDEC no da total nacional",
                documento_id = DO$id)), x)
            n <- n + 1L
        }
    }
    message("INDEC Argentina: ", n, " frases")
    invisible(n)
}
