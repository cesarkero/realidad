# =============================================================================
# cooperacion.R  —  Dinero público de cooperación internacional (METAPOLÍTICA)
#
# Página web/cooperacion.qmd. Idea inspirada en el contenido compartido por
# la fuente declarada en about/metodo_cooperacion.md (crédito en
# modelo/cooperacion/credito.csv); la página es
# neutral y solo usa fuentes primarias oficiales, archivadas con sha256 en
# fuentes/COOPERACION/.
#
# Fuentes que se leen (modelo/cooperacion/fuentes.csv trae el estado de todas):
#   OCDE-CAD (SDMX público): AOD total, % de la RNB, por receptor y por sector.
#   Eurostat: gasto de las AAPP por función (COFOG) y PIB, para comparar.
#   BOE: resoluciones y reales decretos de concesión (AECID y Secretaría de
#        Estado) con sus tablas; cifras leídas del texto, sin verificar.
#   IATI de la AECID (aecid.es/documents/d/guest/aecid-activity, 834
#   actividades;
#        sin document-link) y páginas de evaluación de cooperacionespanola.es.
# Solo a mano (robots.txt lo prohíbe a programas): BDNS y PGE de Hacienda.
# También: denominacion_poco_clara.csv (regla:coop-denominacion-v1),
# productos.csv (proyecto → producto/justificación) y senalamientos.csv
# (señalados de la fuente declarada; solo a mano: enlaces a sus hilos, sin
# scraping de X).
#
# Reglas públicas (modelo/cooperacion/): categorias.csv, concedentes.csv,
# entidades.csv (palabras que marcan una organización: lo demás con forma de
# «APELLIDOS, Nombre» se trata como persona física y NO se publica),
# sectores.csv, fuentes.csv. Autoría de lo calculado: regla:cooperacion-v1.
#
# Salidas: web/datos/cooperacion.json y web/datos/cooperacion_partidas.json
# (sin escribir en la base).
# =============================================================================

.coop_dir <- function() "fuentes/COOPERACION"

.coop_es_importe <- function(x)
    grepl("^[0-9]{1,3}(\\.[0-9]{3})+(,[0-9]{1,2})?$|^[0-9]+,[0-9]{1,2}$", x)
.coop_num <- function(x) suppressWarnings(as.numeric(gsub(",", ".",
    gsub("\\.", "", x))))
.coop_limpia <- function(x) trimws(gsub("\\s+", " ", gsub(" ", " ", x)))
.coop_sha <- function(f) vapply(f,
    function(p) digest::digest(p, algo = "sha256", file = TRUE), "")

.coop_regla <- function(txt, ruta, col) {
    r <- utils::read.csv(ruta, stringsAsFactors = FALSE, encoding = "UTF-8")
    vapply(txt, function(t) {
        for (i in seq_len(nrow(r))) if (grepl(r$patron[i], t,
            ignore.case = TRUE, perl = TRUE)) return(r[[col]][i])
        NA_character_
    }, "", USE.NAMES = FALSE)
}

.coop_es_persona <- function(b, palabras) {
    org <- grepl(paste(palabras, collapse = "|"), b, ignore.case = TRUE,
        perl = TRUE)
    # «APELLIDOS, NOMBRE.» o «Apellido Apellido, Nombre.» sin palabra de
    # organización
    forma <- grepl("^[^,]{2,60},\\s*[^,]{2,40}\\.?$", b) && !grepl("[0-9]", b)
    forma && !org
}

# --- OCDE ---------------------------------------------------------------------
.coop_oecd <- function(dir = file.path(.coop_dir(), "oecd")) {
    ren <- function(f) {
        d <- utils::read.csv(file.path(dir, f), stringsAsFactors = FALSE,
            check.names = FALSE, encoding = "UTF-8")
        names(d) <- sub(":.*$", "", names(d))
        d
    }
    # Histórico (2012 hacia atrás): descarga «con etiquetas» (código y etiqueta
    # en columnas separadas), se une a la reciente
    ren_h <- function(f, fh) {
        a <- ren(f)
        fp <- file.path(dir, fh)
        if (!file.exists(fp)) return(a)
        h <- ren(fh)
        for (n in intersect(c("RECIPIENT", "SECTOR", "DONOR"),
            names(h))) h[[n]] <- paste0(h[[n]], ": ",
            h[[paste0(substr(n, 1, 1), tolower(substr(n, 2, nchar(n))))]])
        k <- intersect(names(a), names(h))
        rbind(a[, k, drop = FALSE],
            h[!(paste(h$TIME_PERIOD) %in% paste(a$TIME_PERIOD)), k,
                drop = FALSE])
    }
    cod <- function(x) sub(":.*$", "", x)
    d1 <- ren_h("dac1_esp.csv", "dac1_esp_hist.csv")
    d1[] <- lapply(d1, function(c) if (is.character(c)) cod(c) else c)
    v <- function(medida, flujo, unidad, precio = "V") {
        z <- d1[d1$MEASURE == medida & d1$FLOW_TYPE == flujo &
            d1$UNIT_MEASURE == unidad & d1$PRICE_BASE == precio, ]
        stats::setNames(z$OBS_VALUE, z$TIME_PERIOD)
    }
    anios <- sort(unique(as.integer(d1$TIME_PERIOD)))
    # histórico desde 1980: hasta 1998 la OCDE da la moneda nacional (XDC) en
    # euros al tipo fijo de 166,386 ESP/EUR
    anios <- anios[anios >= 1980]
    # Hasta 2017, desembolsos netos; desde 2018, equivalente en subvención (la
    # cifra principal del CAD desde 2018). Se declara el criterio por año.
    pick <- function(a, med_net, flujo_net, med_ge, unidad) {
        if (a >= 2018) unname(v(med_ge, "1160",
            unidad)[as.character(a)]) else unname(v(med_net, flujo_net,
            unidad)[as.character(a)])
    }
    pct <- function(a) {
        if (a >= 2018) unname(v("11002", "1160",
            "PT_B5G")[as.character(a)]) else unname(v("2", "_Z",
            "PT_B5G")[as.character(a)])
    }
    # Con unidad %RNB el flujo puede ser _Z o 1160: se resuelve sin suponer
    pct <- function(a) {
        z <- d1[d1$UNIT_MEASURE == "PT_B5G" & d1$TIME_PERIOD == a &
            d1$MEASURE == if (a >= 2018) "11002" else "2", ]
        if (nrow(z)) z$OBS_VALUE[1] else NA_real_
    }
    serie <- do.call(rbind, lapply(anios, function(a) data.frame(
        anio = a,
        base = if (a >=
            2018) "equivalente en subvención" else "desembolsos netos",
        aod_usd = pick(a, "1010", "1140", "11010", "USD"),
        aod_eur = pick(a, "1010", "1140", "11010", "XDC"),
        bilateral_usd = pick(a, "1015", "1140", "11015", "USD"),
        multilateral_usd = pick(a, "2000", "1140", "12000", "USD"),
        rnb_pct = pct(a),
        stringsAsFactors = FALSE)))
    serie$aod_usd <- serie$aod_usd * 1e6
    serie$aod_eur <- serie$aod_eur * 1e6
    serie$bilateral_usd <- serie$bilateral_usd * 1e6
    serie$multilateral_usd <- serie$multilateral_usd * 1e6

    # Por receptor (DAC2a): 206 = AOD desembolsada, USD corrientes
    d2 <- ren_h("dac2a_esp.csv", "dac2a_esp_hist.csv")
    d2[] <- lapply(d2, function(c) if (is.character(c)) cod(c) else c)
    # AOD multilateral imputada por receptor (medida 106 de DAC2a, método
    # oficial de la OCDE; USD corrientes)
    imp <- d2[d2$MEASURE == "106" & d2$UNIT_MEASURE == "USD" &
        d2$PRICE_BASE == "V" & grepl("^[A-Z]{3}$", d2$RECIPIENT) &
        !(d2$RECIPIENT %in% c("ACP", "EAC", "LDC", "ALL")),
    c("RECIPIENT", "TIME_PERIOD", "OBS_VALUE")]
    names(imp) <- c("iso", "anio", "musd")
    imp <- imp[!is.na(imp$musd), ]
    d2 <- d2[d2$MEASURE == "206" & d2$UNIT_MEASURE == "USD" &
        d2$PRICE_BASE == "V", ]
    # países: código de 3 letras salvo agrupaciones (ACP, comunidad de África
    # Oriental, PMA)
    pais <- d2[grepl("^[A-Z]{3}$", d2$RECIPIENT) &
        !(d2$RECIPIENT %in% c("ACP", "EAC", "LDC")),
    c("RECIPIENT", "TIME_PERIOD", "OBS_VALUE")]
    names(pais) <- c("iso", "anio", "musd")
    pais <- pais[!is.na(pais$musd), ]
    nom <- ren_h("dac2a_esp.csv", "dac2a_esp_hist.csv")
    nom <- unique(nom[grepl("^[A-Z]{3}:", nom$RECIPIENT) | TRUE, "RECIPIENT"])
    nomb <- stats::setNames(sub("^[^:]*: ?", "", nom), sub(":.*$", "", nom))
    multi <- d2[grepl("^[0-9][A-Z]", d2$RECIPIENT),
        c("RECIPIENT", "TIME_PERIOD", "OBS_VALUE")]
    names(multi) <- c("cod", "anio", "musd")
    org <- utils::read.csv("modelo/cooperacion/organismos.csv",
        stringsAsFactors = FALSE, encoding = "UTF-8")
    multi$nombre <- ifelse(multi$cod %in% org$cod,
        org$nombre[match(multi$cod, org$cod)], unname(nomb[multi$cod]))
    multi <- multi[!is.na(multi$musd), ]
    gr <- utils::read.csv("modelo/cooperacion/organismos_grupos.csv",
        stringsAsFactors = FALSE, encoding = "UTF-8")
    gr <- gr[order(gr$orden), ]
    multi$grupo <- vapply(multi$cod,
        function(c) gr$grupo[which(vapply(gr$patron, function(p) grepl(p, c),
            TRUE))[1]], "")
    # Programas regionales (códigos «..._X»: sin país dentro de una región) y
    # finalidades dentro del donante (DAC1, desembolsos netos)
    reg <- d2[grepl("^[A-Z0-9]+_X$", d2$RECIPIENT) &
        !(d2$RECIPIENT %in% c("DPGC_X", "INC_X")),
    c("RECIPIENT", "TIME_PERIOD", "OBS_VALUE")]
    names(reg) <- c("cod", "anio", "musd")
    reg <- reg[!is.na(reg$musd) & reg$musd > 0, ]
    reg$nombre <- unname(nomb[reg$cod])
    fin <- lapply(c(refugiados = "1820", admin = "1700",
        sensibilizacion = "1810", estudiantes = "1520", condonacion = "1600"),
    function(cd) v(cd, "1140", "USD"))

    # Por sector (DAC5): 528 = compromisos bilaterales de AOD, USD corrientes
    d5 <- ren_h("dac5_esp.csv", "dac5_esp_hist.csv")
    d5[] <- lapply(d5, function(c) if (is.character(c)) cod(c) else c)
    d5 <- d5[d5$MEASURE == "528" & d5$UNIT_MEASURE == "USD" &
        d5$PRICE_BASE == "V", c("SECTOR", "TIME_PERIOD", "OBS_VALUE")]
    names(d5) <- c("codigo", "anio", "musd")
    sec <- utils::read.csv("modelo/cooperacion/sectores.csv",
        stringsAsFactors = FALSE, encoding = "UTF-8",
        colClasses = c(codigo = "character"))
    d5 <- merge(d5, sec, by = "codigo")
    d5 <- d5[!is.na(d5$musd), ]
    # comprobación: la suma de los sectores frente al total «1000» (se informa,
    # no se corrige)
    tot <- ren_h("dac5_esp.csv", "dac5_esp_hist.csv")
    tot[] <- lapply(tot, function(c) if (is.character(c)) cod(c) else c)
    tot <- tot[tot$SECTOR == "1000" & tot$MEASURE == "528" &
        tot$UNIT_MEASURE == "USD" & tot$PRICE_BASE == "V", ]
    dp <- d2[d2$RECIPIENT == "DPGC", ]
    list(serie = serie, pais = pais,
        dpgc = stats::setNames(dp$OBS_VALUE, dp$TIME_PERIOD), nombres = nomb,
        multi = multi, sector = d5, reg = reg, fin = fin, imput = imp,
        sector_total = stats::setNames(tot$OBS_VALUE, tot$TIME_PERIOD))
}

# --- Eurostat -----------------------------------------------------------------
.coop_eurostat <- function(dir = file.path(.coop_dir(), "eurostat")) {
    leer <- function(f) {
        j <- jsonlite::fromJSON(file.path(dir, f), simplifyVector = FALSE)
        ids <- unlist(j$id)
        tam <- unlist(j$size)
        idx <- lapply(ids, function(i) { x <- j$dimension[[i]]$category$index
            x <- unlist(x)
            names(x)[order(x)] })
        names(idx) <- ids
        g <- expand.grid(rev(idx), stringsAsFactors = FALSE,
            KEEP.OUT.ATTRS = FALSE)[, rev(seq_along(idx)), drop = FALSE]
        g$valor <- NA_real_
        for (k in names(j$value)) g$valor[as.integer(k) + 1] <- j$value[[k]]
        g
    }
    c0 <- leer("cofog_es.json")
    p0 <- leer("pib_es.json")
    ext <- function(f) if (file.exists(file.path(dir, f))) { z <- leer(f)
        z <- z[!is.na(z$valor), ]
        stats::setNames(z$valor, z$time) } else NULL
    list(cofog = c0[!is.na(c0$valor), ],
        pib = stats::setNames(p0$valor, p0$time),
        deuda = ext("deuda_es.json"), intereses = ext("intereses_es.json"),
        ocupados = ext("ocupados_epa_es.json"))
}

# --- BOE ----------------------------------------------------------------------
.coop_boe_doc <- function(fichero, palabras) {
    x <- xml2::read_xml(fichero)
    g <- function(p) xml2::xml_text(xml2::xml_find_first(x, p))
    id <- g("//metadatos/identificador")
    tit <- .coop_limpia(g("//metadatos/titulo"))
    fd <- g("//metadatos/fecha_disposicion")
    fp <- g("//metadatos/fecha_publicacion")
    f2 <- function(s) if (nzchar(s)) paste(substr(s, 1, 4), substr(s, 5, 6),
        substr(s, 7, 8), sep = "-") else NA_character_
    categoria <- .coop_regla(tit, "modelo/cooperacion/categorias.csv",
        "categoria")
    cuenta <- .coop_regla(tit, "modelo/cooperacion/categorias.csv",
        "cuenta_en_suma") == "si"
    concedente <- .coop_regla(tit, "modelo/cooperacion/concedentes.csv",
        "concedente")
    tipo <- if (
        grepl(
            paste0("relaci[oó]n|publican? (las ",
                ")?(subvenciones|ayudas)|abonadas|se da publicidad"), tit,
            ignore.case = TRUE)) "relación" else "concesión"
    filas <- list()
    personas_n <- 0L
    personas_eur <- 0
    # 1) tablas
    for (tb in xml2::xml_find_all(x, "//table")) {
        trs <- xml2::xml_find_all(tb, ".//tr")
        cel <- lapply(trs,
            function(tr) .coop_limpia(xml2::xml_text(xml2::xml_find_all(tr,
                "./td|./th"))))
        if (!length(cel)) next
        cab <- cel[[1]]
        cab_txt <- paste(cab, collapse = " | ")
        es_cab <- !any(.coop_es_importe(cab))
        cuerpo <- if (es_cab) cel[-1] else cel
        ib <- if (es_cab)
            which(grepl(
                paste0("Beneficiari|ONGD|Entidad|Organizaci|Instituci|Titular|",
                        "Receptor"), cab))[1] else NA
        ip <- if (es_cab)
            which(grepl(
                paste0("Proyecto|T[ií]tulo|Objeto|Finalidad|Programa|",
                        "Descripci|Actuaci"), cab))[1] else NA
        ic <- if (es_cab) which(grepl("^Pa[ií]s|[AÁ]rea", cab))[1] else NA
        tabla_personas <- grepl("Lector|Candidato|Becari|Alumn", cab_txt)
        for (r in cuerpo) {
            imp <- r[.coop_es_importe(r)]
            if (!length(imp)) next
            imp <- max(.coop_num(imp), na.rm = TRUE)
            txt <- r[!.coop_es_importe(r) & nzchar(r) &
                !grepl("^[0-9][0-9. A-Za-z-]*$", r)]
            if (!length(txt)) next
            # tabla de títulos sin columna de beneficiario
            sin_ben <- es_cab && is.na(ib) && !is.na(ip)
            ben <- if (sin_ben) NA_character_ else if (!is.na(ib) &&
                ib <= length(r) && nzchar(r[ib])) r[ib] else txt[1]
            pro <- if (!is.na(ip) && ip <= length(r) &&
                (sin_ben || ip != match(ben, r))) r[ip] else { o <- setdiff(txt,
                ben)
            if (length(o)) o[which.max(nchar(o))] else NA_character_ }
            pai <- if (!is.na(ic) && ic <= length(r)) r[ic] else NA_character_
            if (!is.na(ben) &&
                grepl("^(total|suma|importe total)\\b", ben,
                    ignore.case = TRUE)) next
            if (tabla_personas ||
                (!is.na(ben) &&
                    .coop_es_persona(ben,
                        palabras))) { personas_n <- personas_n + 1L
                personas_eur <- personas_eur + imp
                next }
            filas[[length(filas) +
                1]] <- data.frame(beneficiario = if (is.na(ben))
                NA_character_ else sub("\\.$", "", ben), proyecto = pro,
            pais = pai, importe = imp, origen = "tabla",
            stringsAsFactors = FALSE)
        }
    }
    # 2) listas en párrafos: «a) A la Fundación X: 140.000 euros con cargo…»
    if (!length(filas) && personas_n == 0L) {
        ps <- .coop_limpia(xml2::xml_text(xml2::xml_find_all(x, "//p")))
        m <- regmatches(ps,
            regexec(
                paste0("^[a-z]\\)\\s+(?:A|Al|A la|A las|A ",
                    "los)\\s+(.+?):\\s+([0-9]{1,3}(?:\\.[0-9]{3})*(?:,[0-9]{1,",
                    "2})?) euros"), ps))
        for (z in m) if (length(z) == 3) filas[[length(filas) +
            1]] <- data.frame(beneficiario = z[2], proyecto = NA_character_,
            pais = NA_character_, importe = .coop_num(z[3]), origen = "texto",
            stringsAsFactors = FALSE)
    }
    f <- if (length(filas)) do.call(rbind, filas) else NULL
    if (!is.null(f)) { f$doc <- id }
    doc <- data.frame(id = id, titulo = tit, fecha = f2(fd), publicado = f2(fp),
        concedente = concedente,
        categoria = categoria, tipo = tipo, en_suma = cuenta,
        filas = if (is.null(f)) 0L else nrow(f),
        importe = if (is.null(f)) NA_real_ else sum(f$importe),
        personas_n = personas_n, personas_importe = personas_eur,
        url = paste0("https://www.boe.es/diario_boe/txt.php?id=", id),
        pdf = xml2::xml_text(xml2::xml_find_first(x, "//metadatos/url_pdf")),
        sha256 = unname(.coop_sha(fichero)), stringsAsFactors = FALSE)
    list(doc = doc, filas = f)
}

.coop_boe <- function(dir = file.path(.coop_dir(), "boe")) {
    fs <- list.files(dir, "\\.xml$", full.names = TRUE)
    palabras <- utils::read.csv("modelo/cooperacion/entidades.csv",
        stringsAsFactors = FALSE, encoding = "UTF-8")$palabra
    res <- lapply(fs,
        function(f) tryCatch(.coop_boe_doc(f, palabras),
            error = function(e) { message("BOE ", basename(f), ": ",
                conditionMessage(e))
            NULL }))
    res <- Filter(Negate(is.null), res)
    docs <- do.call(rbind, lapply(res, `[[`, "doc"))
    filas <- do.call(rbind, lapply(res, `[[`, "filas"))
    docs <- docs[!grepl("^Correcci[oó]n de errores", docs$titulo), ]
    filas <- filas[filas$doc %in% docs$id, ]
    list(docs = docs[order(docs$fecha), ], filas = filas)
}

# --- Denominación poco clara, productos y señalados de la fuente -----------
.coop_norm <- function(x) tolower(gsub("[^a-z0-9]+", " ",
    iconv(x, to = "ASCII//TRANSLIT")))
.coop_clave <- function(doc, p) paste0(doc, "|",
    substr(trimws(.coop_norm(p)), 1, 40))

# Regla regla:coop-denominacion-v1
# (modelo/cooperacion/denominacion_poco_clara.csv). Marca si hay términos
# genéricos y ningún producto o beneficiario concreto. Señal técnica, no juicio.
.coop_denominacion <- function(p, pa, paises,
    ruta = "modelo/cooperacion/denominacion_poco_clara.csv") {
    r <- utils::read.csv(ruta, stringsAsFactors = FALSE, encoding = "UTF-8")
    casa <- function(t, pat) grepl(pat, t, ignore.case = TRUE, perl = TRUE)
    vapply(seq_along(p), function(i) {
        t <- p[i]
        if (is.na(t)) return(NA_character_)
        ids <- function(tipo) { z <- r[r$tipo == tipo, ]
            z$id[vapply(z$patron, function(q) casa(t, q), TRUE)] }
        g <- ids("generico")
        cc <- ids("concreto")
        so <- ids("sin_objeto")
        if (!((length(g) && !length(cc)) ||
            (length(so) && !length(cc)))) return(NA_character_)
        pais_ok <- (!is.na(pa[i]) && nzchar(pa[i]) &&
            !grepl("sin determinar", pa[i], ignore.case = TRUE)) ||
            any(vapply(paises, function(n) grepl(n, t, fixed = TRUE), TRUE))
        paste(c(g, so, if (!pais_ok) "sin_pais"), collapse = ";")
    }, "")
}

.coop_productos <- function(ruta = "modelo/cooperacion/productos.csv") {
    if (!file.exists(ruta)) return(NULL)
    utils::read.csv(ruta, stringsAsFactors = FALSE, encoding = "UTF-8")
}

# Crédito de la idea: una fila de modelo/cooperacion/credito.csv.
.coop_credito <- function(ruta = "modelo/cooperacion/credito.csv") {
    if (!file.exists(ruta)) return(NULL)
    z <- utils::read.csv(ruta, stringsAsFactors = FALSE, encoding = "UTF-8")
    as.list(z[1, c("nombre", "cuenta", "url", "ficha", "nota")])
}

.coop_senalados <- function(ruta = "modelo/cooperacion/senalamientos.csv") {
    if (!file.exists(ruta)) return(NULL)
    z <- utils::read.csv(ruta, stringsAsFactors = FALSE, encoding = "UTF-8")
    z[nzchar(z$enlace), , drop = FALSE]
}

# Deflactor y población (regla:coop-constantes-v1): IPC general del
# INE (tabla 24077, serie IPC290751, media anual; el mismo que usa el contraste
# relativo, vía relativo_denominadores()) y población a 1 de enero (ECP). k =
# IPC del año base / IPC del año: multiplica euros corrientes y los pasa a euros
# del año base (el último con 12 meses de IPC, hoy 2025). La serie del INE
# empieza en 2002: antes no hay deflactor (k = NA) y esas cifras siguen en euros
# corrientes, marcadas. Sin red: NULL (la página cae a corrientes).
.coop_deflactor <- function() {
    tryCatch({
        con <- db_conectar()
        on.exit(DBI::dbDisconnect(con), add = TRUE)
        d <- relativo_denominadores(con, "Nacional", desde = 1980)
        base <- max(d$anyo[!is.na(d$ipc) & d$ipc_meses >= 12])
        d$k <- d$ipc[d$anyo == base] / d$ipc
        attr(d, "base") <- base
        d
    }, error = function(e) { message("cooperacion: sin deflactor (",
        conditionMessage(e), ")")
    NULL })
}

# --- Licencias y citas de las fuentes (art. 4.2 ODC-BY 1.0; cita OCDE) -------
# Fechas de consulta = fecha de archivo con sha256 en fuentes/COOPERACION/.
.coop_licencias <- function() {
    odc <- "https://opendatacommons.org/licenses/by/1-0/"
    ocde_t <- paste0("Condiciones de uso de datos de la OCDE (apartado ",
        "Data, leídas el 01-12-2026; ",
        "https://www.oecd.org/en/about/terms-conditions.html): uso libre, ",
        "también comercial, con cita obligatoria; quien reutilice lo ",
        "derivado debe mantener esa misma cita")
    sdmx <- "https://sdmx.oecd.org/public/rest/data/"
    oe <- function(id, nombre, url, consulta, nota = NULL)
        list(id = id, conjunto = nombre, url = url, consultado = consulta,
            cita = paste0("OECD (2026), ", nombre, ", ", url,
                " (consultado el ", consulta, ")."), nota = nota)
    list(
        iati = list(
            fuente = "IATI, AECID (aecid-activity)",
            fichero = "https://www.aecid.es/documents/d/guest/aecid-activity",
            consultado = "2026-12-01",
            archivado = "2026-11-25",
            licencia = "Open Data Commons Attribution License 1.0 (ODC-BY)",
            licencia_uri = odc,
            aviso = paste0("Contiene información del fichero IATI de la ",
                "AECID, disponible con la licencia Open Data Commons ",
                "Attribution 1.0."),
            partes_derivadas = list("asignacion.*.iati", "iati_denom",
                "senalados_fuente.items[].iati")),
        ocde = list(
            licencia = ocde_t,
            reutilizacion = paste0("Quien reutilice estos datos derivados ",
                "debe conservar la cita de la OCDE y exigir lo mismo a ",
                "sus sublicenciatarios."),
            conjuntos = list(
                oe("DAC1", "DAC1: Flujos totales del CAD (España)",
                    paste0(sdmx, "OECD.DCD.FSD,DSD_DAC1@DF_DAC1"),
                    "2026-11-11"),
                oe("DAC1_hist", "DAC1 histórico (España, 1980-2011)",
                    paste0(sdmx, "OECD.DCD.FSD,DSD_DAC1@DF_DAC1"),
                    "2026-11-12"),
                oe("DAC2a", "DAC2a: AOD por receptor (España)",
                    paste0(sdmx, "OECD.DCD.FSD,DSD_DAC2@DF_DAC2A"),
                    "2026-11-11"),
                oe("DAC2a_hist", "DAC2a histórico (España, 1995-2011)",
                    paste0(sdmx, "OECD.DCD.FSD,DSD_DAC2@DF_DAC2A"),
                    "2026-11-12"),
                oe("DAC5", "DAC5: AOD por sector (España)",
                    paste0(sdmx, "OECD.DCD.FSD,DSD_DAC1@DF_DAC5"),
                    "2026-11-11"),
                oe("DAC5_hist", "DAC5 histórico (España, 2000-2011)",
                    paste0(sdmx, "OECD.DCD.FSD,DSD_DAC1@DF_DAC5"),
                    "2026-11-12"),
                oe("DAC7B", paste0("DAC7B: AOD de España por condición de ",
                    "ligamiento"),
                    paste0(sdmx, "OECD.DCD.FSD,DSD_DAC1@DF_DAC7B,/ESP........"),
                    "2026-11-12"),
                oe("CRS", paste0("Creditor Reporting System (CRS), ",
                    "extracto de España"),
                    "https://webfs-dcd.oecd.org/files/dotStat/DSD_CRS/",
                    "2026-11-16", "Descarga a mano por el usuario."),
                list(id = "MULTI", conjunto = paste0("Providers' total use ",
                    "of the multilateral system (DSD_MULTI@DF_MULTI)"),
                    cita = NULL, consultado = NULL,
                    nota = paste0("No se usa: el zip está pendiente de ",
                        "descarga a mano; sin cita hasta que se archive.")))),
        nota_general = paste0("Las partes de cooperacion.json que proceden ",
            "de IATI (asignacion.*.iati, iati_denom, ",
            "senalados_fuente.items[].iati) llevan la ODC-BY 1.0; el resto ",
            "de cifras de ayuda (DAC1, DAC2a, DAC5, DAC7B, CRS) son de la ",
            "OCDE."))
}

# --- Exportador ---------------------------------------------------------------
cooperacion_exportar <- function(dir = "web/datos") {
    o <- .coop_oecd()
    eu <- .coop_eurostat()
    b <- .coop_boe()
    defl <- .coop_deflactor()
    dk <- function(a) if (is.null(defl)) NA_real_ else defl$k[match(a,
        defl$anyo)]
    dh <- function(a) if (is.null(defl)) NA_real_ else defl$habitantes[match(a,
        defl$anyo)]
    m <- function(x, d = 0) round(x, d)

    # Serie anual con la comparación de gasto público (COFOG)
    cf <- eu$cofog
    cfv <- function(cof, unidad,
                    a) { z <- cf[cf$cofog99 == cof & cf$unit == unidad &
        cf$time == a, "valor"]
    if (length(z)) z[1] else NA_real_ }
    anios <- lapply(seq_len(nrow(o$serie)), function(i) {
        s <- o$serie[i, ]
        a <- as.character(s$anio)
        k <- dk(s$anio)
        h <- dh(s$anio)
        list(a = s$anio, base = s$base, aod_eur = m(s$aod_eur),
            k = if (is.na(k)) NULL else round(k, 5),
            aod_const = if (is.na(k)) NULL else m(s$aod_eur * k),
            habitantes = if (is.na(h)) NULL else h,
            aod_hab = if (is.na(h)) NULL else round(s$aod_eur / h, 2),
            aod_hab_const = if (is.na(h) ||
                is.na(k)) NULL else round(s$aod_eur * k / h, 2),
            aod_usd = m(s$aod_usd), bilateral_usd = m(s$bilateral_usd),
            multilateral_usd = m(s$multilateral_usd), rnb = s$rnb_pct,
            pib_eur = if (a %in% names(eu$pib)) m(eu$pib[[a]] * 1e6) else NULL,
            deuda_eur = if (a %in%
                names(eu$deuda)) m(eu$deuda[[a]] * 1e6) else NULL,
            intereses_eur = if (a %in%
                names(eu$intereses)) m(eu$intereses[[a]] * 1e6) else NULL,
            ocupados = if (a %in%
                names(eu$ocupados)) m(eu$ocupados[[a]] * 1e3) else NULL,
            cofog = if (is.na(cfv("TOTAL", "MIO_EUR", a))) NULL else
                list(total = cfv("TOTAL", "MIO_EUR", a) * 1e6,
                    ayuda = cfv("GF0102", "MIO_EUR", a) * 1e6,
                    defensa = cfv("GF02", "MIO_EUR", a) * 1e6,
                    sanidad = cfv("GF07", "MIO_EUR", a) * 1e6,
                    educacion = cfv("GF09", "MIO_EUR", a) * 1e6,
                    proteccion = cfv("GF10", "MIO_EUR", a) * 1e6,
                    economia = cfv("GF04", "MIO_EUR", a) * 1e6,
                    orden = cfv("GF03", "MIO_EUR", a) * 1e6,
                    medio = cfv("GF05", "MIO_EUR", a) * 1e6,
                    vivienda = cfv("GF06", "MIO_EUR", a) * 1e6,
                    cultura = cfv("GF08", "MIO_EUR", a) * 1e6,
                    servicios = cfv("GF01", "MIO_EUR", a) * 1e6))
    })

    mapa <- jsonlite::read_json(file.path(dir,
        "cooperacion_mapa.json"))$features
    es <- stats::setNames(vapply(mapa, function(f) f$properties$n, ""),
        vapply(mapa, function(f) f$properties$iso, ""))
    p <- o$pais
    p$nombre <- ifelse(p$iso %in% names(es), unname(es[p$iso]),
        unname(o$nombres[p$iso]))
    paises <- lapply(split(p, p$anio), function(z) { z <- z[order(-z$musd), ]
        list(a = as.integer(z$anio[1]),
            v = lapply(seq_len(nrow(z)),
                function(i) list(iso = z$iso[i], n = z$nombre[i],
                    u = m(z$musd[i] * 1e6)))) })
    names(paises) <- NULL
    # AOD bilateral que la OCDE no atribuye a un país (DPGC menos la suma de
    # países)
    for (k in seq_along(paises)) { ch <- as.character(paises[[k]]$a)
        if (ch %in% names(o$dpgc)) { sp <- o$dpgc[[ch]] -
            sum(o$pais$musd[o$pais$anio == paises[[k]]$a])
        paises[[k]]$sin_pais <- m(sp * 1e6)
        paises[[k]]$bilateral <- m(o$dpgc[[ch]] * 1e6) } }
    esp_r <- function(x) { x <- sub(" unspecified$", "", x)
        for (z in list(c("Central America and the Caribbean",
            "Centroamérica y Caribe"),
        c("Sub-Saharan Africa", "África subsahariana"),
        c("Northern Africa", "Norte de África"),
        c("Middle Africa", "África Central"),
        c("Eastern Africa", "África Oriental"),
        c("Western Africa", "África Occidental"),
        c("Southern Africa", "África Austral"),
        c("Middle East", "Oriente Medio"), c("South America", "Sudamérica"),
        c("Central America", "Centroamérica"), c("Caribbean", "Caribe"),
        c("Far East Asia", "Extremo Oriente"),
        c("Southern and Central Asia", "Asia Meridional y Central"),
        c("Central Asia", "Asia Central"),
        c("Southern Asia", "Asia Meridional"),
        c("States ex-Yugoslavia", "ex-Yugoslavia"), c("Oceania", "Oceanía"),
        c("Europe", "Europa"), c("America", "América"), c("Africa", "África")))
            x <- gsub(z[1], z[2], x, fixed = TRUE)
        paste0("Programas regionales: ", x) }
    for (k in seq_along(paises)) { a <- paises[[k]]$a
        z <- o$reg[o$reg$anio == a, ]
        paises[[k]]$reg <- lapply(seq_len(nrow(z)),
            function(i) list(n = esp_r(z$nombre[i]), u = m(z$musd[i] * 1e6)))
        ch <- as.character(a)
        fv <- function(nm) { x <- o$fin[[nm]][ch]
            if (is.na(x)) NA_real_ else m(x * 1e6) }
        paises[[k]]$fin <- list(refugiados = fv("refugiados"),
            admin = fv("admin"), sensibilizacion = fv("sensibilizacion"),
            estudiantes = fv("estudiantes"))
        paises[[k]]$condonacion <- fv("condonacion")
        zi <- o$imput[o$imput$anio == a & o$imput$musd > 0, ]
        paises[[k]]$imp <- lapply(seq_len(nrow(zi)),
            function(i) list(iso = zi$iso[i], u = m(zi$musd[i] * 1e6))) }
    mu <- o$multi
    multil <- lapply(split(mu, mu$anio), function(z) { z <- z[order(-z$musd), ]
        list(a = as.integer(z$anio[1]),
            v = lapply(seq_len(nrow(z)),
                function(i) list(n = z$nombre[i], g = z$grupo[i],
                    u = m(z$musd[i] * 1e6)))) })
    names(multil) <- NULL
    se <- o$sector
    sectores <- lapply(split(se, se$anio),
        function(z) { z <- z[order(-z$musd), ]
            list(a = as.integer(z$anio[1]),
                total = unname(o$sector_total[as.character(z$anio[1])]) * 1e6,
                v = lapply(seq_len(nrow(z)),
                    function(i) list(s = z$sector[i], g = z$grupo[i],
                        u = m(z$musd[i] * 1e6)))) })
    names(sectores) <- NULL

    # BOE: sumas por año, categoría y concedente (solo documentos que cuentan)
    d <- b$docs
    d$anio <- as.integer(substr(d$fecha, 1, 4))
    s <- d[d$en_suma & !is.na(d$importe), ]
    porannio <- lapply(split(s, s$anio),
        function(z) list(a = z$anio[1], importe = m(sum(z$importe), 2),
            docs = nrow(z),
            relacion = m(sum(z$importe[z$tipo == "relación"]), 2),
            concesion = m(sum(z$importe[z$tipo == "concesión"]), 2)))
    names(porannio) <- NULL
    agrega <- function(col) { t <- tapply(s$importe, s[[col]], sum)
        t <- sort(t, decreasing = TRUE)
        lapply(seq_along(t),
            function(i) list(n = names(t)[i], importe = m(t[[i]], 2))) }
    f <- b$filas
    f <- merge(f,
        d[, c("id", "anio", "en_suma", "concedente", "categoria", "fecha")],
        by.x = "doc", by.y = "id")
    f <- f[f$en_suma, ]
    f$ben <- trimws(sub("[.,;]+$", "", f$beneficiario))
    tb <- sort(tapply(f$importe, f$ben, sum), decreasing = TRUE)
    tb <- head(tb, 15)
    porbenef <- lapply(seq_along(tb),
        function(i) list(n = names(tb)[i], importe = m(tb[[i]], 2)))

    docs <- lapply(seq_len(nrow(d)), function(i) { z <- d[i, ]
        list(id = z$id, t = z$titulo, f = z$fecha, p = z$publicado,
            c = z$concedente, k = z$categoria, ti = z$tipo, s = z$en_suma,
            n = z$filas, i = if (is.na(z$importe)) NULL else m(z$importe, 2),
            pn = z$personas_n,
            pe = if (z$personas_n > 0) m(z$personas_importe, 2) else NULL,
            sha = z$sha256) })
    # Personas físicas escritas en el campo de proyecto («Apellidos, Nombre»):
    # no se publican
    pal <- utils::read.csv("modelo/cooperacion/entidades.csv",
        stringsAsFactors = FALSE, encoding = "UTF-8")$palabra
    pers <- !is.na(f$proyecto) &
        vapply(f$proyecto, function(t) .coop_es_persona(t, pal), TRUE)
    f$proyecto[pers] <- NA_character_
    nombres_pais <- vapply(mapa, function(x) x$properties$n, "")
    f$dn <- .coop_denominacion(f$proyecto, f$pais, nombres_pais)
    prod <- .coop_productos()
    cam <- .coop_senalados()
    f$clave <- .coop_clave(f$doc, f$proyecto)
    if (!is.null(prod)) prod$clave <- .coop_clave(prod$doc,
        prod$proyecto_inicio)
    partidas <- lapply(seq_len(nrow(f)), function(i) { z <- f[i, ]
        e <- list(d = z$doc, f = z$fecha, c = z$concedente, k = z$categoria,
            b = z$ben, p = z$proyecto, pa = z$pais, i = m(z$importe, 2),
            o = z$origen)
        if (!is.na(z$dn)) e$dn <- z$dn
        if (!is.null(prod) &&
            !is.na(z$proyecto)) { q <- prod[prod$clave == z$clave, ]
            if (nrow(q)) e$pr <- lapply(seq_len(nrow(q)),
                function(j) list(t = q$tipo[j], n = q$titulo[j],
                    u = q$enlace[j], a = q$anio[j], s = q$fuente[j],
                    h = q$sha256_pagina[j], e = q$estado[j])) }
        if (!is.null(cam) && nrow(cam) &&
            !is.na(z$proyecto)) { w <- cam[cam$doc_boe == z$doc &
            vapply(cam$proyecto_o_partida, function(t) nzchar(t) &&
                grepl(t, paste(z$proyecto, z$ben), ignore.case = TRUE,
                    fixed = TRUE), TRUE), ]
        if (nrow(w)) e$cb <- lapply(seq_len(nrow(w)),
            function(j) list(u = w$enlace[j], f = w$fecha[j])) }
        e })
    proy_ok <- !is.na(f$proyecto) &
        !grepl("^total\\.?$", trimws(tolower(f$proyecto)))
    # Reparto de lo «sin asignar» a partir de los proyectos
    # (regla:coop-asignar-v1)
    asg <- .coop_asignacion(f[proy_ok, ], o, mapa)
    as_pos <- which(proy_ok)
    for (j in seq_along(as_pos)) { i <- as_pos[j]
        z <- asg$partidas[j, ]
        if (z$s_cod != "998") partidas[[i]]$s <- list(c = z$s_cod, o = "r",
            r = z$s_regla)
        if (z$p_tipo != "sin_asignar") partidas[[i]]$g <- list(c = z$p_iso,
            n = z$p_nom, t = z$p_tipo, o = z$p_ori, r = z$p_regla) }
    dn_tot <- sum(!is.na(f$dn) & proy_ok)
    dn_mot <- table(unlist(strsplit(f$dn[!is.na(f$dn) & proy_ok], ";")))
    con_prod <- if (is.null(prod)) 0L else length(unique(f$clave[proy_ok &
        f$clave %in% prod$clave]))
    faltan_cb <- if (is.null(cam) ||
        !nrow(cam)) character(0) else setdiff(cam$doc_boe[nzchar(cam$doc_boe)],
        d$id)
    if (length(faltan_cb))
        message("Señalados: documentos BOE señalados y aún no archivados: ",
            paste(faltan_cb, collapse = ", "))
    extra <- list(
        denominacion = list(regla = "regla:coop-denominacion-v1",
            autoria = "asistente:claude", estado = "sin verificar",
            proyectos = sum(proy_ok), marcadas = dn_tot,
            motivos = as.list(dn_mot), personas_omitidas = sum(pers)),
        productos = list(proyectos_con = con_prod, proyectos = sum(proy_ok),
            enlaces = if (is.null(prod)) 0L else nrow(prod),
            por_tipo = if (is.null(prod)) list() else
                as.list(table(prod$tipo))),
        senalados_fuente = list(n = if (is.null(cam)) 0L else nrow(cam),
            pendientes = as.list(faltan_cb),
            cuenta = if (is.null(cam)) list() else as.list(table(cam$cruce)),
            items = .coop_senalados_items(cam)))

    fuentes <- utils::read.csv("modelo/cooperacion/fuentes.csv",
        stringsAsFactors = FALSE, encoding = "UTF-8")
    man_oecd <- .coop_sha(list.files(file.path(.coop_dir(), "oecd"), "\\.csv$",
        full.names = TRUE))
    man_eu <- .coop_sha(list.files(file.path(.coop_dir(), "eurostat"),
        "\\.json$", full.names = TRUE))
    hashes <- list(oecd = as.list(stats::setNames(unname(man_oecd),
        basename(names(man_oecd)))),
    eurostat = as.list(stats::setNames(unname(man_eu),
        basename(names(man_eu)))))
    # comprobación visible en consola
    chk <- vapply(sectores,
        function(z) sum(vapply(z$v, function(w) w$u, 0)) / z$total, 0)
    message("sectores / total (DAC5): ",
        paste(round(range(chk, na.rm = TRUE), 2), collapse = " - "))

    out <- list(generado = format(Sys.time(), "%Y-%m-%d %H:%M"),
        autoria = "regla:cooperacion-v1",
        credito = .coop_credito(),
        anios = anios, paises = paises, multilaterales = multil,
        sectores = sectores,
        boe = list(por_anio = porannio, por_categoria = agrega("categoria"),
            por_concedente = agrega("concedente"),
            por_beneficiario = porbenef, documentos = length(docs),
            con_importe = nrow(s),
            personas_omitidas = sum(d$personas_n)),
        asignacion = list(reglas = asg$reglas, anual = asg$anual,
            cuadre = asg$cuadre),
        denominacion = extra$denominacion, productos = extra$productos,
        senalados_fuente = extra$senalados_fuente, documentos = docs,
        fuentes = lapply(seq_len(nrow(fuentes)),
            function(i) as.list(fuentes[i, ])), hashes = hashes)
    out$constantes <- list(base = if (is.null(defl)) NULL else attr(defl,
        "base"),
    serie = "INE, IPC general nacional, media anual (tabla 24077, IPC290751)",
    desde = 2002,
    poblacion = "INE, ECP, población residente a 1 de enero (tabla 56940)",
    regla = "regla:coop-constantes-v1")
    out$licencias <- .coop_licencias()
    out <- c(out, .coop_vivo(anios))
    jsonlite::write_json(out, file.path(dir, "cooperacion.json"),
        auto_unbox = TRUE, null = "null", na = "null", digits = NA)
    jsonlite::write_json(partidas, file.path(dir, "cooperacion_partidas.json"),
        auto_unbox = TRUE, null = "null", na = "null", digits = NA)
    message("cooperacion: ", length(anios), " años, ", length(docs),
        " documentos BOE, ", length(partidas), " partidas")
    invisible(out)
}
