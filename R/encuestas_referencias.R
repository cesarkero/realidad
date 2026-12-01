# =============================================================================
# encuestas_referencias.R  —  ENCUESTAS: datos de referencia
# (notas/plan_encuestas.md). Viene de RCIS: R/referencias.R,
# data-raw/interior/derivados/build_interior_derivados.R y
# procesos/02_estimacion_cis.R.
#
# Población real (INE, fuentes/POBLACION/encuestas/), resultados oficiales de
# 2023 (JEC en el BOE, fuentes/INFOELECTORAL/congreso/2023/), escaños de 2026
# (RD 806/2026, fuentes/BOE/BOE-A-2026-20742.html), ficha técnica y
# estimación publicada del CIS (fuentes/CIS/3584/). Formatos de cada tabla y
# sha256 de origen: fuentes/POBLACION/encuestas/LEEME_tablas.md.
# Los PDF se leen con pdftotext (poppler), como el resto del paquete.
# =============================================================================

.enc_ine <- function(...) .enc_ruta("fuentes", "POBLACION", "encuestas", ...)
.enc_datos <- function(...) .enc_ruta("data", "encuestas", ...)

.enc_pdf_texto <- function(f, desde = NULL, hasta = desde) {
    a <- c("-layout", "-enc", "UTF-8")
    if (!is.null(desde)) a <- c(a, "-f", desde, "-l", hasta)
    x <- system2("pdftotext", c(a, shQuote(f), "-"), stdout = TRUE)
    paste(x, collapse = "\n")
}

.enc_norm <- function(s) {
    toupper(gsub(
        "[^A-Z]", "", iconv(toupper(s), "UTF-8", "ASCII//TRANSLIT")
    ))
}

# Lector vectorizado de tablas JSON de la API Tempus del INE (tip=AM)
.enc_ine_json <- function(f) {
    j <- jsonlite::fromJSON(paste(
        readLines(gzcon(file(f, "rb")), warn = FALSE, encoding = "UTF-8"),
        collapse = "\n"
    ))
    md <- data.table::rbindlist(j$MetaData, idcol = "i", fill = TRUE)
    md$Codigo[is.na(md$Codigo)] <- ""
    nom <- data.table::dcast(md, i ~ T3_Variable, value.var = "Nombre")
    cod <- data.table::dcast(md, i ~ T3_Variable, value.var = "Codigo")
    names(cod)[-1] <- paste0(names(cod)[-1], "__cod")
    dt <- data.table::rbindlist(j$Data, idcol = "i", fill = TRUE)
    dt <- data.frame(
        i = dt$i, fecha = as.Date(substr(dt$Fecha, 1, 10)), valor = dt$Valor
    )
    as.data.frame(merge(merge(nom, cod, by = "i"), dt, by = "i"))
}

.enc_locf <- function(x) {
    for (i in seq_along(x)[-1]) if (is.na(x[i])) x[i] <- x[i - 1]
    x
}

# nombre de provincia (mayúsculas del INE o del BOE) → código INE
.enc_cod_prov <- function(nombre) {
    p <- encuestas_provincias()
    alias <- c(
        CORUNAA = "ACORUNA", BALEARSILLES = "ILLESBALEARS",
        PALMASLAS = "LASPALMAS", RIOJALA = "LARIOJA"
    )
    k1 <- .enc_norm(p$nombre)
    k1 <- ifelse(k1 %in% names(alias), alias[k1], k1)
    k2 <- .enc_norm(nombre)
    k2 <- ifelse(k2 %in% names(alias), alias[k2], k2)
    p$prov[match(k2, k1)]
}

# --- 1. Universo: CER 2026 por provincia × sexo × edad -----------------------
#' Electores españoles residentes (CER) de las generales de 2026
#'
#' Listas de votación del INE (tab11), grupos agregados a los de ENCUESTAS
#' (18-24, 25-34…, 75+).
#' @export
encuestas_cer_2026 <- function() {
    x <- readxl::read_excel(
        .enc_ine("censo_electoral", "elecgral_2026_lv_tab11.xlsx"),
        col_names = FALSE, .name_repair = "minimal"
    )
    names(x) <- c("et", "mujeres", "hombres", "total")
    x <- x[-(1:10), ]
    es_prov <- !grepl("^\\d", x$et) & !is.na(x$et)
    x$prov_txt <- NA
    x$prov_txt[es_prov] <- x$et[es_prov]
    x$prov_txt <- .enc_locf(x$prov_txt)
    x <- x[!es_prov & !is.na(x$et), ]
    ini <- as.integer(sub("^(\\d+).*", "\\1", x$et))
    x$edad_g <- as.character(.enc_grupos_edad(ini))
    x$prov <- .enc_cod_prov(x$prov_txt)
    if (anyNA(x$prov))
        stop("CER sin código: ", toString(unique(x$prov_txt[is.na(x$prov)])))
    l <- rbind(
        data.frame(
            prov = x$prov, edad_g = x$edad_g, sexo = "Mujer",
            n = as.numeric(x$mujeres)
        ),
        data.frame(
            prov = x$prov, edad_g = x$edad_g, sexo = "Hombre",
            n = as.numeric(x$hombres)
        )
    )
    stats::aggregate(n ~ prov + sexo + edad_g, l, sum)
}

# --- 2. Estudios: Censo 2024, españoles de 25 años o más ---------------------
#' Españoles de 25+ por provincia, sexo y nivel de estudios (Censo 2024)
#'
#' Cinco niveles armonizados con NIVELESTENTREV del CIS.
#' @export
encuestas_estudios_censo <- function() {
    x <- .enc_ine_json(.enc_ine(
        "censo",
        "CENSO_66601_prov_sexo_edad_nacionalidad_nivelestudios.json.gz"
    ))
    niv <- x[["Nivel de formación alcanzado"]]
    x$nivel <- NA_character_
    x$nivel[niv %in% c("Sin estudios", "Educación primaria")] <-
        "Hasta primaria"
    x$nivel[grepl("^Primera etapa", niv)] <- "Secundaria 1ª etapa"
    x$nivel[grepl("^Segunda etapa", niv)] <- "Secundaria 2ª etapa y FP medio"
    x$nivel[grepl("grado superior", niv)] <- "FP superior"
    x$nivel[grepl("^Grados|^Másteres|^Doctorado", niv)] <- "Universitarios"
    edad <- x[["Grupos de edad"]]
    x <- x[
        !is.na(x$Provincias) & x$Nacionalidad == "Española" &
            x$Sexo != "Total" & !is.na(x$nivel) & !is.na(edad) &
            !edad %in% c("De 15 a 19 años", "De 20 a 24 años"),
    ]
    x$sexo <- ifelse(x$Sexo == "Hombres", "Hombre", "Mujer")
    x$prov <- x$Provincias__cod
    stats::aggregate(list(n = x$valor), x[c("prov", "sexo", "nivel")], sum)
}

# --- 3. Tamaño de municipio: CER 2026 por municipio, tramos del CIS ----------
.ENC_TRAMOS <- c(
    "Menos o igual a 2.000 habitantes", "2.001 a 10.000 habitantes",
    "10.001 a 50.000 habitantes", "50.001 a 100.000 habitantes",
    "100.001 a 400.000 habitantes", "400.001 a 1.000.000 habitantes",
    "Más de 1.000.000 habitantes"
)

#' CER 2026 por provincia y tramo de municipio del CIS
#'
#' Electores de cada municipio (tab4_mod) clasificados por la población
#' oficial del Padrón a 1-01-2025 (tabla 29005).
#' @export
encuestas_tamuni_cer <- function() {
    y <- readxl::read_excel(
        .enc_ine("censo_electoral", "elecgral_2026_lv_tab4_mod.xlsx"),
        col_names = FALSE, .name_repair = "minimal"
    )
    names(y) <- c("p", "m", "nombre", "cer", "cera", "total")
    y <- y[grepl("^\\d{2}$", y$p) & grepl("^\\d{3}$", y$m), ]
    y$mun <- paste0(y$p, y$m)
    y$cer <- as.numeric(y$cer)
    pob <- .enc_ine_json(
        .enc_ine("padron", "DPOP_29005_cifras_oficiales_municipio.json.gz")
    )
    pob <- pob[pob$Sexo == "Total", c("Municipios__cod", "valor")]
    names(pob) <- c("mun", "pob")
    y <- merge(y, pob, by = "mun", all.x = TRUE)
    y$tamuni <- as.integer(
        cut(y$pob, c(-1, 2000, 10000, 50000, 1e5, 4e5, 1e6, Inf))
    )
    y$tamuni_nom <- .ENC_TRAMOS[y$tamuni]
    out <- stats::aggregate(
        list(n = y$cer),
        list(prov = y$p, tamuni = y$tamuni, tamuni_nom = y$tamuni_nom), sum
    )
    attr(out, "sin_poblacion") <- sum(is.na(y$pob))
    out
}

#' Población oficial por provincia (Padrón a 1-01-2025, tabla 29005)
#' @export
encuestas_poblacion_provincias <- function() {
    pob <- .enc_ine_json(
        .enc_ine("padron", "DPOP_29005_cifras_oficiales_municipio.json.gz")
    )
    pob <- pob[pob$Sexo == "Total", ]
    tapply(pob$valor, substr(pob$Municipios__cod, 1, 2), sum)
}

# --- 4. Lugar de nacimiento --------------------------------------------------
#' Españoles de 18+ nacidos en España y fuera (ECP 56938, 1-01-2025)
#' @export
encuestas_nacimiento_ine <- function() {
    f <- list.files(.enc_ine("ecp"), pattern = "^ECP_56938", full.names = TRUE)
    x <- utils::read.csv2(
        f, colClasses = "character", encoding = "UTF-8",
        na.strings = c("", "\"\""), check.names = FALSE
    )
    names(x) <- c("sexo", "edad", "nac", "pais", "periodo", "n")
    x$n <- as.numeric(gsub(",", ".", gsub(".", "", x$n, fixed = TRUE)))
    simple <- grepl("^\\d+ años?$", x$edad) | grepl("^100 y más", x$edad)
    edad <- suppressWarnings(as.integer(sub("^(\\d+).*", "\\1", x$edad)))
    x <- x[
        simple & edad >= 18 & x$sexo == "Total" & x$nac == "Española" &
            x$pais %in% c("España", "Extranjero"),
    ]
    stats::aggregate(n ~ pais, x, sum)
}

#' Españoles por provincia nacidos en España y fuera (ECP 79275)
#'
#' Todas las edades (la tabla no corta en 18), último periodo disponible.
#' @export
encuestas_nacimiento_prov <- function() {
    x <- .enc_ine_json(
        .enc_ine("ecp", "ECP_79275_prov_sexo_nacionalidad_paisnac.json")
    )
    pais <- x[["Países y Continentes"]]
    x <- x[
        !is.na(x$Provincias) & x$Sexo == "Total" &
            x$Nacionalidad == "Española" &
            pais %in% c("España", "Extranjero") & x$fecha == max(x$fecha),
    ]
    out <- data.frame(
        prov = x$Provincias__cod, pais = x[["Países y Continentes"]],
        n = x$valor
    )
    attr(out, "fecha") <- max(x$fecha)
    out
}

# --- 5. Resultados del Congreso 2023 (JEC, BOE-A-2023-18907) ----------------
.enc_txt <- function(nodos) {
    # el espacio duro (&nbsp;) cuenta como blanco, como en rvest::html_text2
    x <- gsub("\u00a0", " ", xml2::xml_text(nodos))
    trimws(gsub("\\s+", " ", x))
}

.enc_num <- function(x) as.numeric(gsub(".", "", x, fixed = TRUE))

#' Transcribe los resultados oficiales de 2023 y los escaños de 2026
#'
#' Del BOE: Cuadro I de la resolución de la JEC (PDF, página 2: en el HTML es
#' una imagen), Cuadros II y III (tablas HTML) y el anexo del RD 806/2026.
#' Solo transcribe y comprueba que las sumas cuadran; no hace análisis.
#' Escribe en data/encuestas/ los tres CSV de referencia.
#' @export
encuestas_jec_2023 <- function() {
    dj <- .enc_ruta("fuentes", "INFOELECTORAL", "congreso", "2023")
    f_pdf <- file.path(
        dj, "BOE-A-2023-18907_JEC_resultados_congreso_senado_2023.pdf"
    )
    f_html <- sub("\\.pdf$", ".html", f_pdf)
    f_rd <- .enc_ruta("fuentes", "BOE", "BOE-A-2026-20742.html")
    # 1. Cuadro I
    lin <- strsplit(.enc_pdf_texto(f_pdf, 2), "\n")[[1]]
    re <- paste0(
        "^\\s*(\\S.*?)\\s{2,}([0-9.]+)\\s+([0-9.]+)\\s+([0-9.]+)\\s+",
        "([0-9.]+)\\s+([0-9.]+)\\s+([0-9.]+)\\s*$"
    )
    m <- regmatches(lin, regexec(re, lin, perl = TRUE))
    m <- do.call(rbind, m[lengths(m) == 8])
    c1 <- data.frame(
        provincia = trimws(m[, 2]), censo = .enc_num(m[, 3]),
        votantes = .enc_num(m[, 4]), validos = .enc_num(m[, 5]),
        votos_candidaturas = .enc_num(m[, 6]), blancos = .enc_num(m[, 7]),
        nulos = .enc_num(m[, 8])
    )
    tot1 <- c1[c1$provincia == "Total estatal", ]
    c1 <- c1[c1$provincia != "Total estatal", ]
    c1$cod_prov <- .enc_cod_prov(c1$provincia)
    v1 <- c(
        "censo", "votantes", "validos", "votos_candidaturas", "blancos",
        "nulos"
    )
    stopifnot(
        nrow(c1) == 52, nrow(tot1) == 1, !anyNA(c1$cod_prov),
        all(colSums(c1[v1]) == unlist(tot1[v1])),
        all(c1$validos == c1$votos_candidaturas + c1$blancos),
        all(c1$votantes == c1$validos + c1$nulos)
    )
    # 2. Cuadros II y III
    h <- xml2::read_html(f_html, encoding = "UTF-8")
    tabs <- xml2::xml_find_all(h, "//table")
    largo <- list()
    for (tb in tabs) {
        filas <- xml2::xml_find_all(tb, ".//tr")
        hdr <- xml2::xml_find_all(filas[[1]], "./th|./td")
        lab <- .enc_txt(hdr)
        span <- suppressWarnings(as.integer(xml2::xml_attr(hdr, "colspan")))
        span[is.na(span)] <- 1L
        con_esc <- any(lab == "Total escaños")
        salta <- seq_len(if (con_esc) 2 else 1)
        partidos <- lab[-salta]
        pspan <- span[-salta]
        for (r in filas[-(1:2)]) {
            cel <- .enc_txt(xml2::xml_find_all(r, "./th|./td"))
            if (length(cel) < 2 || cel[1] == "") next
            pv <- sub("\\.$", "", cel[1])
            k <- if (con_esc) 3 else 2
            for (j in seq_along(partidos)) {
                votos <- cel[k]
                esc <- if (pspan[j] == 2) cel[k + 1] else NA
                k <- k + pspan[j]
                if (is.na(votos) || votos == "") next
                largo[[length(largo) + 1]] <- data.frame(
                    provincia = pv, candidatura = partidos[j],
                    cuadro = if (con_esc) "II" else "III",
                    votos = .enc_num(votos),
                    escanos = if (is.na(esc) || esc == "") 0 else .enc_num(esc)
                )
            }
        }
    }
    cand <- do.call(rbind, largo)
    cand <- cand[!grepl("^Total", cand$provincia), ]
    cand$cod_prov <- .enc_cod_prov(cand$provincia)
    stopifnot(!anyNA(cand$cod_prov))
    sig <- regmatches(
        cand$candidatura, regexec("\\(([^()]*)\\)\\.?$", cand$candidatura)
    )
    cand$siglas <- vapply(sig, function(s) if (length(s)) s[2] else NA, "")
    chk <- stats::aggregate(
        list(v = cand$votos, e = cand$escanos), list(cod_prov = cand$cod_prov),
        sum
    )
    chk$vc <- c1$votos_candidaturas[match(chk$cod_prov, c1$cod_prov)]
    if (any(chk$v != chk$vc))
        stop("Votos por candidatura no cuadran con el Cuadro I")
    stopifnot(sum(chk$e) == 350)
    # escaños 2023 por provincia (columna «Total escaños» del Cuadro II)
    f23 <- xml2::xml_find_all(tabs[[1]], ".//tr")[-(1:2)]
    e23 <- t(vapply(f23, function(r) {
        .enc_txt(xml2::xml_find_all(r, "./th|./td"))[1:2]
    }, character(2)))
    esc23 <- data.frame(
        provincia = sub("\\.$", "", e23[, 1]),
        escanos_2023 = suppressWarnings(as.integer(e23[, 2]))
    )
    esc23 <- esc23[
        !grepl("^Total", esc23$provincia) & esc23$provincia != "",
    ]
    esc23$cod_prov <- .enc_cod_prov(esc23$provincia)
    stopifnot(
        sum(esc23$escanos_2023) == 350,
        all(esc23$escanos_2023 == chk$e[match(esc23$cod_prov, chk$cod_prov)])
    )
    # 3. RD 806/2026: diputados por circunscripción, escritos con letra
    esc26 <- .enc_rd_escanos(f_rd)
    esc <- merge(
        stats::setNames(
            esc23[c("cod_prov", "provincia", "escanos_2023")],
            c("cod_prov", "provincia_boe_2023", "escanos_2023")
        ),
        esc26, by = "cod_prov", all = TRUE
    )
    esc$cambio <- esc$escanos_2026 - esc$escanos_2023
    esc <- esc[order(esc$cod_prov), ]
    # escritura
    dir.create(.enc_datos(), showWarnings = FALSE, recursive = TRUE)
    c1 <- c1[order(c1$cod_prov), c("cod_prov", "provincia", v1)]
    cand <- cand[
        order(cand$cod_prov, -cand$votos),
        c(
            "cod_prov", "provincia", "cuadro", "candidatura", "siglas",
            "votos", "escanos"
        )
    ]
    esc <- esc[c(
        "cod_prov", "provincia_boe_2023", "escanos_2023",
        "provincia_rd_2026", "texto_rd_2026", "escanos_2026", "cambio"
    )]
    w <- function(x, f) {
        data.table::fwrite(x, .enc_datos(f), scipen = 50)
    }
    w(c1, "congreso_2023_resumen_provincias.csv")
    w(cand, "congreso_2023_votos_candidaturas.csv")
    w(esc, "escanos_congreso_2023_2026.csv")
    invisible(list(resumen = c1, candidaturas = cand, escanos = esc))
}

.enc_rd_escanos <- function(f_rd) {
    palabras <- c(
        uno = 1, dos = 2, tres = 3, cuatro = 4, cinco = 5, seis = 6,
        siete = 7, ocho = 8, nueve = 9, diez = 10, once = 11, doce = 12,
        trece = 13, catorce = 14, quince = 15, dieciseis = 16,
        diecisiete = 17, dieciocho = 18, diecinueve = 19, veinte = 20,
        veintiuno = 21, veintidos = 22, veintitres = 23, veinticuatro = 24,
        veinticinco = 25, veintiseis = 26, veintisiete = 27, veintiocho = 28,
        veintinueve = 29, treinta = 30, cuarenta = 40
    )
    a_numero <- function(s) {
        s <- tolower(iconv(sub("\\.$", "", s), "UTF-8", "ASCII//TRANSLIT"))
        sum(palabras[strsplit(s, " y ")[[1]]])
    }
    rd <- xml2::read_html(f_rd, encoding = "UTF-8")
    filas <- xml2::xml_find_all(
        rd,
        paste0(
            "//h5[contains(concat(' ', @class, ' '), ' anexo ')]",
            "/following-sibling::table[1]//tbody/tr"
        )
    )
    celda <- function(k) {
        .enc_txt(xml2::xml_find_first(filas, paste0("./td[", k, "]")))
    }
    out <- data.frame(
        provincia_rd_2026 = sub("\\.$", "", celda(1)),
        texto_rd_2026 = celda(2)
    )
    out$escanos_2026 <- vapply(out$texto_rd_2026, a_numero, numeric(1))
    out$cod_prov <- .enc_cod_prov(out$provincia_rd_2026)
    stopifnot(
        nrow(out) == 52, sum(out$escanos_2026) == 350, !anyNA(out$cod_prov)
    )
    out
}

.enc_leer_datos <- function(f) {
    utils::read.csv(
        .enc_datos(f), colClasses = c(cod_prov = "character"),
        encoding = "UTF-8"
    )
}

#' Resultado de 2023 por provincia en categorías de recuerdo, sobre el CER
#'
#' p = votos / CER 2023 de la provincia; ABST = 1 - votantes / CER. Los votos
#' incluyen el voto CERA (cerca del 1 % de los votantes en 2023, no
#' desglosado por provincia): la participación del CER queda ligeramente
#' sobrestimada.
#' @export
encuestas_resultados_2023 <- function() {
    res <- .enc_leer_datos("congreso_2023_resumen_provincias.csv")
    vot <- .enc_leer_datos("congreso_2023_votos_candidaturas.csv")
    z <- readxl::read_excel(
        .enc_ine("censo_electoral", "Elecgral_2023_lv_tab3.xlsx"),
        col_names = FALSE, .name_repair = "minimal"
    )
    names(z) <- c("prov", "nombre", "cer", "cera", "total")
    z <- z[grepl("^\\d{2}$", z$prov), ]
    z$cer <- as.numeric(z$cer)
    jec <- .enc_codigos("jec")
    vot$rec <- unname(jec[vot$siglas])
    vot$rec[is.na(vot$rec)] <- "OTROS"
    a <- stats::aggregate(
        list(votos = vot$votos), list(prov = vot$cod_prov, rec = vot$rec), sum
    )
    extra <- rbind(
        data.frame(prov = res$cod_prov, rec = "BLANCO", votos = res$blancos),
        data.frame(prov = res$cod_prov, rec = "NULO", votos = res$nulos)
    )
    a <- rbind(a, extra)
    a$cer <- z$cer[match(a$prov, z$prov)]
    vt <- res$votantes[match(a$prov, res$cod_prov)]
    ab <- unique(data.frame(
        prov = a$prov, rec = "ABST", votos = pmax(0, a$cer - vt), cer = a$cer
    ))
    a <- rbind(a, ab)
    a$p <- a$votos / a$cer
    a$p <- a$p / stats::ave(a$p, a$prov, FUN = sum)
    list(
        objetivo = a[c("prov", "rec", "votos", "p")],
        resumen = res,
        escanos = .enc_leer_datos("escanos_congreso_2023_2026.csv")
    )
}

# --- 6. CIS: ficha técnica y estimación publicada ---------------------------
#' Cuadro 1 de la ficha técnica del CIS: muestra por provincia
#'
#' Muestra diseñada y realizada, ponderación media (PESO) y error (%) de cada
#' provincia, transcritos del PDF (FT<estudio>.pdf) con comprobación de sumas.
#' @export
encuestas_ficha_provincias <- function(estudio = "3584") {
    f <- .enc_ruta(
        "fuentes", "CIS", estudio, "microdatos", paste0("FT", estudio, ".pdf")
    )
    txt <- .enc_pdf_texto(f)
    txt <- strsplit(txt, "Cuadro 2:", fixed = TRUE)[[1]][1]
    lin <- strsplit(txt, "\n")[[1]]
    re <- paste0(
        "^\\s*(\\d{2})\\s+(\\S.*?)\\s{2,}([0-9.]+)\\s+([0-9.]+)\\s+",
        "([0-9]+,[0-9]+)\\s+([0-9]+,[0-9]+)\\s*$"
    )
    m <- regmatches(lin, regexec(re, lin, perl = TRUE))
    m <- do.call(rbind, m[lengths(m) == 7])
    num <- function(x) as.numeric(sub(",", ".", gsub(".", "", x, fixed = TRUE)))
    out <- data.frame(
        prov = m[, 2], nombre_ft = trimws(m[, 3]), n_disenada = num(m[, 4]),
        n_realizada = num(m[, 5]), peso_medio = num(m[, 6]),
        error_ft = num(m[, 7])
    )
    stopifnot(
        nrow(out) == 52, sum(out$n_disenada) == 45000,
        sum(out$n_realizada) == 45074
    )
    out[order(out$prov), ]
}

#' Escaños por provincia publicados por el CIS (horquillas P5-P95)
#'
#' Páginas 3 y 4 de la estimación del CIS; los nombres largos se parten en
#' dos líneas en el PDF y se identifican por prefijo.
#' @export
encuestas_cis_estimacion_provincias <- function(estudio = "3584") {
    f <- .enc_ruta(
        "fuentes", "CIS", estudio, "docs", paste0(estudio, "_estimacion.pdf")
    )
    lin <- trimws(strsplit(.enc_pdf_texto(f, 3, 4), "\n")[[1]])
    cols <- c(
        "PSOE", "PP", "VOX", "PODEMOS", "FA", "ADELANTE", "ARAMES", "UPC",
        "ERC", "JUNTS", "COMPROMIS", "BNG", "PNV", "BILDU"
    )
    idx <- grep("\\[\\d+-\\d+\\]", lin)
    unidas <- vapply(idx, function(j) {
        l <- lin[j]
        if (!grepl("^\\[", l)) return(l)
        # sin nombre: está partido en la línea anterior y la siguiente
        ant <- lin[j - 1]
        sig <- lin[j + 1]
        k <- j - 1
        while (ant == "" && k > 1) {
            k <- k - 1
            ant <- lin[k]
        }
        k <- j + 1
        while (sig == "" && k < length(lin)) {
            k <- k + 1
            sig <- lin[k]
        }
        paste(ant, sig, l)
    }, character(1))
    filas <- lapply(unidas, function(l) {
        r <- regmatches(l, gregexpr("\\[(\\d+)-(\\d+)\\]", l))[[1]]
        if (length(r) != 14) return(NULL)
        nombre <- trimws(sub("\\[.*$", "", l))
        nombre <- sub("^.*(TIL \\(5/95\\)|PERCEN)\\s*", "", nombre)
        m <- do.call(rbind, regmatches(r, regexec("\\[(\\d+)-(\\d+)\\]", r)))
        data.frame(
            nombre_cis = nombre, cand = cols, esc_min = as.integer(m[, 2]),
            esc_max = as.integer(m[, 3])
        )
    })
    pr <- do.call(rbind, filas)
    pr$nombre_cis[grepl("TOTAL", pr$nombre_cis) | pr$nombre_cis == ""] <-
        "TOTAL"
    p <- encuestas_provincias()
    norm <- function(x) {
        tolower(iconv(gsub("[^[:alnum:]]", "", x), "UTF-8", "ASCII//TRANSLIT"))
    }
    alias <- c(
        acoruna = "coruna(a)", illesbalears = "balears(illes)",
        larioja = "rioja(la)", laspalmas = "palmas(las)"
    )
    p$k <- norm(p$nombre)
    buscar <- function(nombre) {
        w <- strsplit(nombre, "\\s+")[[1]]
        for (i in seq_along(w)) {
            k <- norm(paste(w[i:length(w)], collapse = " "))
            k <- if (k %in% names(alias)) norm(alias[[k]]) else k
            if (nchar(k) < 4) next
            hit <- p$prov[startsWith(p$k, k)]
            if (length(hit) == 1) return(hit)
        }
        NA_character_
    }
    pr$prov <- vapply(pr$nombre_cis, buscar, character(1))
    falta <- unique(pr$nombre_cis[is.na(pr$prov) & pr$nombre_cis != "TOTAL"])
    if (length(falta)) stop("Provincias sin código: ", toString(falta))
    pr$prov[pr$nombre_cis == "TOTAL"] <- "00"
    pr[c("prov", "nombre_cis", "cand", "esc_min", "esc_max")]
}
