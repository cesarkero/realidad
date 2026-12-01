# =============================================================================
# Población de referencia para RATIOS (METAPOLÍTICA)
# regla:poblacion-ratios-v1 (reglas fijas, sin modelos; sin verificar)
#
# Una línea gris con el valor de la población junto a la
# de la cámara, para ver la diferencia sin marcar ningún partido. Solo hay
# línea donde existe una serie oficial comparable:
#   estudios  nivel 1-5 de la biografía frente a la EPA (INE), población de 25
#             a 64 años (2006-2013 con CNED-2000, 2014- con CNED-2014) y, de
#             1992 a 2005, la EPA según Eurostat (ISCED; educación superior
#             en bloque, como 4); en 1981 y 1991, los censos del INE (nivel
#             de instrucción, también con la superior en bloque), solo en la
#             legislatura que contiene el año del censo (I y IV);
#   edad      edad media de la población de 18 y más años (INE, Estadística
#             Continua de Población, tabla 56940, desde 1971), corregida
#             desde 2002 a nacionalidad española (tabla 59585): para ser
#             diputado hay que ser español y mayor de edad.
#   mujeres   proporción de mujeres en la misma población de 18 y más años
#             (tablas 56940 y 59585, mismo ajuste de nacionalidad desde 2002).
# El resto de métricas (formación acumulada, universidad pública, escolar,
# privada/política, años en las Cortes, años autonómicos, permanencia, padres
# en política, voto distinto, programa) no tiene población comparable: no se
# pinta línea (ver `sin_linea` del JSON).
#
# Descargas: API del INE (servicios.ine.es/wstempus), User-Agent del proyecto,
# 3 s de pausa, archivadas con sha256, URL y fecha en fuentes/POBLACION/
# (manifiesto.json). Reglas de correspondencia: modelo/ratios/
# poblacion_estudios.csv. Salida: web/datos/ratios_poblacion.json.
# =============================================================================

.POB_API <- "https://servicios.ine.es/wstempus/js/ES"

.pob_manifiesto <- function(dir) {
    f <- file.path(dir, "manifiesto.json")
    if (file.exists(f)) {
        jsonlite::fromJSON(f, simplifyVector = FALSE)
    } else {
        list()
    }
}

# Descarga (o reutiliza la última copia con ese nombre) y anota el sha256.
.pob_bajar <- function(url, nombre, titulo, dir = "fuentes/POBLACION",
        pausa = 3, forzar = FALSE, ext = "json") {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    previos <- sort(list.files(dir, pattern = paste0("^", nombre,
        "_[0-9-]{10}\\.", ext, "$"), full.names = TRUE))
    if (length(previos) && !forzar) return(previos[length(previos)])
    Sys.sleep(pausa)
    ruta <- file.path(dir, sprintf("%s_%s.%s", nombre, Sys.Date(), ext))
    httr2::request(url) |>
        httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_timeout(300) |>
        httr2::req_retry(max_tries = 3) |>
        httr2::req_perform(path = ruta)
    txt <- readLines(ruta, n = 1, warn = FALSE)
    if (ext == "json" &&
            grepl("restricciones de volumen", txt, fixed = TRUE)) {
        file.remove(ruta)
        stop("El INE no sirve esta consulta por volumen: ", url)
    }
    m <- .pob_manifiesto(dir)
    m[[basename(ruta)]] <- list(url = url, titulo = titulo,
        fecha = as.character(Sys.Date()),
        sha256 = digest::digest(ruta, algo = "sha256", file = TRUE),
        bytes = file.size(ruta))
    jsonlite::write_json(m, file.path(dir, "manifiesto.json"),
        auto_unbox = TRUE, pretty = TRUE)
    ruta
}

# El INE da la medianoche local (23:00 UTC del día anterior): se suman 12 h.
.pob_fecha <- function(ms)
    as.Date(as.POSIXct(ms / 1000 + 43200, origin = "1970-01-01", tz = "UTC"))

# Tabla del INE (DATOS_TABLA) a filas: partes del nombre, año y valor.
.pob_tabla <- function(ruta) {
    j <- jsonlite::fromJSON(ruta, simplifyVector = FALSE)
    f <- lapply(j, function(s) {
        p <- strsplit(s$Nombre, ". ", fixed = TRUE)[[1]]
        if (!length(s$Data)) return(NULL)
        data.frame(p1 = p[1], p2 = p[2], p3 = p[3], p4 = p[4], p5 = p[5],
            anyo = vapply(s$Data, function(d) d$Anyo, 0),
            valor = vapply(s$Data, function(d)
                if (is.null(d$Valor)) NA_real_ else d$Valor, 0),
            stringsAsFactors = FALSE)
    })
    do.call(rbind, f)
}

# Año de la serie que corresponde a una legislatura: el del inicio; si no hay
# dato ese año, el primero con dato dentro de la legislatura; si no, NA.
.pob_anio <- function(inicio, fin, anios) {
    a0 <- as.integer(format(as.Date(inicio), "%Y"))
    a1 <- as.integer(format(as.Date(fin), "%Y"))
    if (a0 %in% anios) return(a0)
    dentro <- anios[anios >= a0 & anios <= a1]
    if (length(dentro)) min(dentro) else NA_integer_
}

# Nivel medio (escala 1-5 de la biografía) de las filas con nivel asignado.
.pob_nivel_medio <- function(d, mapa) {
    d <- merge(d, mapa[!is.na(mapa$nivel), c("categoria", "nivel")],
        by = "categoria")
    stats::aggregate(cbind(pn = valor * nivel, p = valor) ~ anyo, d, sum) |>
        (\(z) data.frame(anyo = z$anyo, valor = z$pn / z$p, base = z$p))()
}

# Control: las hojas con nivel suman el total (tolerancia 1 %).
.pob_control <- function(d, mapa) {
    hojas <- mapa$categoria[!is.na(mapa$nivel)]
    s <- tapply(d$valor[d$categoria %in% hojas], d$anyo[d$categoria %in% hojas],
        sum)
    t <- tapply(d$valor[d$categoria == "Total"], d$anyo[d$categoria == "Total"],
        sum)
    r <- abs(s - t[names(s)]) / t[names(s)]
    if (any(r > 0.01, na.rm = TRUE)) {
        stop("Las categorías no suman el total: revisar poblacion_estudios.csv")
    }
    max(r, na.rm = TRUE)
}

.pob_epa <- function(ruta, mapa) {
    t <- .pob_tabla(ruta)
    edades <- sprintf("De %d a %d años", seq(25, 60, 5), seq(29, 64, 5))
    d <- t[t$p2 == "Ambos sexos" & t$p3 %in% edades,
        c("p4", "anyo", "valor")]
    names(d)[1] <- "categoria"
    list(serie = .pob_nivel_medio(d, mapa), control = .pob_control(d, mapa),
        d = d)
}

.pob_censo <- function(ruta, mapa) {
    t <- .pob_tabla(ruta)
    edades <- paste(25:64, "años")
    d <- t[t$p2 == "Total" & t$p3 %in% edades & t$p4 == "Total",
        c("p5", "anyo", "valor")]
    names(d)[1] <- "categoria"
    list(serie = .pob_nivel_medio(d, mapa), control = .pob_control(d, mapa),
        d = d)
}

# Sesgo de contar «Educación superior» como 4: con el detalle del Censo anual,
# cuánto cambia el nivel medio de 25 a 64 años; y con el detalle de la EPA
# 2006-2013, lo mismo en 2013 (último año antes del cambio de clasificación).
.pob_sesgo <- function(censo, epa_vieja, mapa_censo, mapa_vieja) {
    una <- function(d, mapa, anyo, etq) {
        d <- d[d$anyo == anyo, ]
        det <- .pob_nivel_medio(d, mapa)$valor
        bloque <- .pob_nivel_medio(d, transform(mapa,
            nivel = ifelse(!is.na(nivel) & nivel >= 3, 4, nivel)))$valor
        m <- merge(d, mapa[!is.na(mapa$nivel), c("categoria", "nivel")],
            by = "categoria")
        sup <- m[m$nivel >= 3, ]
        list(origen = etq, anio = anyo, detalle = det, como_bloque = bloque,
            diferencia = bloque - det,
            fp_superior_pct = sum(sup$valor[sup$nivel == 3]) / sum(sup$valor),
            doctorado_pct = sum(sup$valor[sup$nivel == 5]) / sum(sup$valor))
    }
    list(una(censo$d, mapa_censo, max(censo$d$anyo), "Censo anual"),
        una(epa_vieja$d, mapa_vieja, 2013, "EPA CNED-2000"))
}

# Edad media de la población de 18 y más años (edad cumplida + 0,5), por fecha.
.pob_edad <- function(dir) {
    u <- sprintf("%s/SERIES_TABLA/56940", .POB_API)
    rs <- .pob_bajar(u, "ecp56940_series", "ECP 56940: lista de series", dir)
    ls <- jsonlite::fromJSON(rs, simplifyVector = FALSE)
    nom <- vapply(ls, function(s) s$Nombre, "")
    cod <- vapply(ls, function(s) s$COD, "")
    # La serie nacional llega a 99 años: faltan los de 100 y más (< 0,05 %).
    edades <- 18:99
    ens <- sprintf("Total Nacional. %d años. Total. Población. Número. ",
        edades)
    cods <- cod[match(ens, nom)]
    if (anyNA(cods)) stop("Faltan series de edad en la tabla 56940")
    f <- lapply(seq_along(edades), function(i) {
        r <- .pob_bajar(sprintf("%s/DATOS_SERIE/%s?nult=500", .POB_API,
            cods[i]), paste0("ecp56940_", cods[i]),
        sprintf("ECP 56940, Total Nacional, %s", edades[i]), dir)
        j <- jsonlite::fromJSON(r, simplifyVector = FALSE)
        data.frame(edad = edades[i],
            fecha = .pob_fecha(vapply(j$Data, function(d) d$Fecha, 0)),
            n = vapply(j$Data, function(d)
                if (is.null(d$Valor)) NA_real_ else d$Valor, 0))
    })
    d <- do.call(rbind, f)
    d$edad_m <- d$edad + 0.5
    z <- stats::aggregate(cbind(pn = n * edad_m, p = n) ~ fecha, d, sum)
    data.frame(fecha = z$fecha, valor = z$pn / z$p, base = z$p)
}

# Proporción de mujeres en la población de 18 y más años, por fecha (INE, ECP,
# tabla 56940, desde 1971), corregida desde 2002 a nacionalidad española con
# la tabla 59585: a la proporción de la 56940 se suma la diferencia entre la
# proporción de mujeres españolas y la de todas las nacionalidades en la
# población de 20 y más años (grupos quinquenales). Mismo criterio de ámbito
# que `.pob_edad()`: para ser diputado hay que ser español y mayor de edad.
.pob_mujeres <- function(dir) {
    u <- sprintf("%s/SERIES_TABLA/56940", .POB_API)
    rs <- .pob_bajar(u, "ecp56940_series", "ECP 56940: lista de series", dir)
    ls <- jsonlite::fromJSON(rs, simplifyVector = FALSE)
    nom <- vapply(ls, function(s) s$Nombre, "")
    cod <- vapply(ls, function(s) s$COD, "")
    bajar <- function(n, tabla) {
        c1 <- cod[match(n, nom)]
        if (is.na(c1)) stop("Falta la serie ", n)
        r <- .pob_bajar(sprintf("%s/DATOS_SERIE/%s?nult=500", .POB_API, c1),
            paste0("ecp", tabla, "_", c1), paste("ECP", tabla, n), dir)
        j <- jsonlite::fromJSON(r, simplifyVector = FALSE)
        data.frame(fecha = .pob_fecha(vapply(j$Data, function(d) d$Fecha, 0)),
            n = vapply(j$Data, function(d)
                if (is.null(d$Valor)) NA_real_ else d$Valor, 0))
    }
    # 18-99 años (faltan los de 100 y más, < 0,05 %), todas las nacionalidades
    edades <- 18:99
    sx <- function(sexo) {
        z <- lapply(edades, function(e) bajar(sprintf(
            "Total Nacional. %d años. %s. Población. Número. ", e, sexo),
            "56940"))
        d <- do.call(rbind, z)
        stats::aggregate(n ~ fecha, d, sum)
    }
    t18 <- sx("Total")
    m18 <- sx("Mujeres")
    p <- merge(t18, m18, by = "fecha", suffixes = c("_t", "_m"))
    p$prop <- p$n_m / p$n_t
    # Corrección por nacionalidad (59585), 20 y más años, desde 2002
    ls2 <- jsonlite::fromJSON(.pob_bajar(sprintf("%s/SERIES_TABLA/59585",
        .POB_API), "ecp59585_series", "ECP 59585: lista de series", dir),
        simplifyVector = FALSE)
    nom <- vapply(ls2, function(s) s$Nombre, "")
    cod <- vapply(ls2, function(s) s$COD, "")
    grupos <- c(sprintf("De %d a %d años", seq(20, 85, 5), seq(24, 89, 5)),
        "90 y más años")
    prop_nac <- function(nac) {
        f <- function(sexo) {
            z <- lapply(grupos, function(g) bajar(sprintf(
                "Total Nacional. %s. %s. %s. Población. Número. ", nac, g,
                sexo), "59585"))
            stats::aggregate(n ~ fecha, do.call(rbind, z), sum)
        }
        a <- merge(f("Total"), f("Mujeres"), by = "fecha",
            suffixes = c("_t", "_m"))
        data.frame(fecha = a$fecha, prop = a$n_m / a$n_t)
    }
    n <- merge(prop_nac("Total"), prop_nac("Española"), by = "fecha",
        suffixes = c("_total", "_esp"))
    n$delta <- n$prop_esp - n$prop_total
    list(serie = data.frame(fecha = p$fecha, prop = p$prop,
        base = p$n_t)[order(p$fecha), ],
        nacionalidad = n[order(n$fecha), c("fecha", "delta")])
}

# Fichero PC-Axis (.px) del INE a filas: una columna por dimensión y `valor`
# (las celdas suprimidas, "..", quedan como NA). Orden de los datos: las
# dimensiones de STUB y luego las de HEADING, la última la que más rápido varía.
.pob_px <- function(ruta) {
    txt <- rawToChar(readBin(ruta, "raw", file.size(ruta)))
    txt <- gsub("\r", "", iconv(txt, "ISO-8859-15", "UTF-8"), fixed = TRUE)
    st <- strsplit(txt, ";[[:space:]]*(\n|$)")[[1]]
    cadenas <- function(x) {
        gsub('"', "", regmatches(x, gregexpr('"[^"]*"', x))[[1]])
    }
    dimen <- function(k) cadenas(st[startsWith(st, k)][1])
    dims <- c(dimen("STUB="), dimen("HEADING="))
    niveles <- lapply(dims, function(d) {
        z <- st[startsWith(st, sprintf('VALUES("%s")', d))][1]
        cadenas(sub('^[^=]*=', "", z))
    })
    d <- st[startsWith(st, "DATA=")][1]
    d <- gsub('"', "", sub("^DATA=", "", d))
    v <- suppressWarnings(as.numeric(strsplit(trimws(d),
        "[[:space:]]+")[[1]]))
    g <- expand.grid(rev(niveles), stringsAsFactors = FALSE)
    g <- g[, rev(seq_along(g)), drop = FALSE]
    if (nrow(g) != length(v)) stop("PC-Axis: celdas y dimensiones no cuadran")
    names(g) <- dims
    g$valor <- v
    g
}

# Nivel medio (escala 1-5) de la población de 25 a 64 años de los censos de
# 1981 y 1991 (INE, Censos de Población y Viviendas; tablas predefinidas
# PC-Axis de INEbase, ficheros .px, ambos sexos, total nacional). Los niveles
# del censo (primer, segundo y tercer grado) se llevan a la escala de la
# biografía con las filas «Censo 1981» y «Censo 1991» de
# modelo/ratios/poblacion_estudios.csv: la educación superior va en bloque
# como 4 (como Eurostat de 1992 a 2005) y lo incompleto cuenta como el nivel
# anterior. Control: las categorías suman el total (tolerancia 0,5 %).
.pob_censos <- function(dir, mapa) {
    base <- "https://www.ine.es/jaxi/files/_px/es/px/t20/e243/e01"
    bajar <- function(anio, f, tit) {
        .pob_bajar(sprintf("%s/a%d/l0/%s.px?nocab=1", base, anio, f),
            sprintf("censo%d_%s", anio, f), tit, dir, ext = "px")
    }
    m81 <- mapa[mapa$clasificacion == "Censo 1981", ]
    m91 <- mapa[mapa$clasificacion == "Censo 1991", ]
    r81 <- bajar(1981, "01015", paste("Censo 1981, tabla 01015: población de",
        "10 y más años por sexo, edad, ámbito territorial y nivel de",
        "instrucción"))
    r14 <- bajar(1991, "00014", paste("Censo 1991, tabla 00014: población de",
        "10 y más años por sexo, grupos de edad y nivel de instrucción"))
    r15 <- bajar(1991, "00015", paste("Censo 1991, tabla 00015: población de",
        "2º grado por sexo, grupos de edad y grado de instrucción"))
    p81 <- .pob_px(r81)
    d81 <- p81[p81$Sexo == "Ambos sexos" &
        p81[["Ámbito territorial"]] == "Total nacional" &
        p81$Edad %in% c("De 25 a 34 años", "De 35 a 44 años",
            "De 45 a 54 años", "De 55 a 64 años"), ]
    names(d81)[names(d81) == "Nivel de instrucción"] <- "categoria"
    d81 <- stats::aggregate(valor ~ categoria, d81, sum)
    e91 <- sprintf("De %d a %d años", seq(25, 60, 5), seq(29, 64, 5))
    p14 <- .pob_px(r14)
    p15 <- .pob_px(r15)
    f91 <- function(p, col) {
        z <- p[p$Sexo == "Ambos sexos" & p[["Grupos de edad"]] %in% e91, ]
        names(z)[names(z) == col] <- "categoria"
        stats::aggregate(valor ~ categoria, z, sum)
    }
    a <- f91(p14, "Nivel de instrucción")
    b <- f91(p15, "Grado de instrucción")
    d91 <- rbind(a[a$categoria != "Segundo grado", ],
        b[b$categoria != "Total", ])
    d91 <- rbind(d91[d91$categoria != "Total", ],
        a[a$categoria == "Total", ])
    una <- function(d, m, anio) {
        d$anyo <- anio
        hojas <- d$categoria != "Total"
        ctl <- abs(sum(d$valor[hojas]) - d$valor[!hojas]) / d$valor[!hojas]
        if (ctl > 0.005) stop("Censo ", anio, ": las categorías no suman")
        if (!all(d$categoria[hojas] %in% m$categoria)) {
            stop("Censo ", anio, ": categoría sin regla en el CSV")
        }
        s <- .pob_nivel_medio(d[hojas, ], m)
        total <- d$valor[!hojas]
        list(serie = data.frame(anyo = anio, valor = s$valor, base = s$base),
            control = ctl, no_clasificable = 1 - s$base / total)
    }
    c81 <- una(d81, m81, 1981)
    c91 <- una(d91, m91, 1991)
    list(`1981` = c81, `1991` = c91)
}

# Estudios 1992-2005, antes de que la EPA del INE publique el nivel de
# formación en la API (2006): Eurostat, Encuesta de Población Activa de la UE
# (los datos son los de la EPA del INE), población de 25 a 64 años por nivel
# ISCED. Las tres categorías (ED0-2, ED3_4, ED5-8) suman el total. Escala: 1,
# 2 y 4 (la educación superior se cuenta en bloque, como la EPA desde 2014).
.pob_eurostat <- function(dir) {
    u <- paste0("https://ec.europa.eu/eurostat/api/dissemination/",
        "statistics/1.0/data/lfsa_pgaed?geo=ES&sex=T&age=Y25-64",
        "&format=JSON&lang=EN")
    r <- .pob_bajar(u, "eurostat_lfsa_pgaed", paste("Eurostat lfsa_pgaed:",
        "población de 25 a 64 años por nivel de formación (ISCED), España"),
        dir)
    j <- jsonlite::fromJSON(r, simplifyVector = FALSE)
    anios <- as.integer(names(j$dimension$time$category$index))
    pos <- unlist(j$dimension$time$category$index)
    cat <- unlist(j$dimension$isced11$category$index)
    nt <- length(pos)
    val <- function(cn, a) {
        k <- as.character(cat[[cn]] * nt + pos[[as.character(a)]])
        v <- j$value[[k]]
        if (is.null(v)) NA_real_ else as.numeric(v)
    }
    f <- lapply(anios, function(a) {
        b <- vapply(c("ED0-2", "ED3_4", "ED5-8"), val, 0, a = a)
        tot <- val("TOTAL", a)
        data.frame(anyo = a, valor = sum(b * c(1, 2, 4)) / sum(b),
            base = sum(b), control = abs(sum(b) - tot) / tot)
    })
    d <- do.call(rbind, f)
    d <- d[stats::complete.cases(d), ]
    if (any(d$control > 0.01)) {
        stop("Eurostat: las categorías no suman el total")
    }
    d
}

# Diferencia de edad media entre la población de nacionalidad española y la
# total (20 y más años, grupos quinquenales; el grupo abierto de 90 y más se
# cuenta como 93 en las dos), por fecha, desde 2002 (INE, ECP, tabla 59585).
# Quien puede ser diputado es español y mayor de edad: la población comparable
# es la española. Sirve para corregir la media de la tabla 56940, que no
# distingue nacionalidad. También devuelve el peso de la población extranjera.
.pob_nacionalidad <- function(dir) {
    u <- sprintf("%s/SERIES_TABLA/59585", .POB_API)
    rs <- .pob_bajar(u, "ecp59585_series", "ECP 59585: lista de series", dir)
    ls <- jsonlite::fromJSON(rs, simplifyVector = FALSE)
    nom <- vapply(ls, function(s) s$Nombre, "")
    cod <- vapply(ls, function(s) s$COD, "")
    grupos <- c(sprintf("De %d a %d años", seq(20, 85, 5), seq(24, 89, 5)),
        "90 y más años")
    punto <- c(seq(22.5, 87.5, 5), 93)
    serie <- function(nac, grupo) {
        n <- sprintf("Total Nacional. %s. %s. Total. Población. Número. ", nac,
            grupo)
        c1 <- cod[match(n, nom)]
        if (is.na(c1)) stop("Falta la serie ", n)
        r <- .pob_bajar(sprintf("%s/DATOS_SERIE/%s?nult=500", .POB_API, c1),
            paste0("ecp59585_", c1), paste("ECP 59585,", n), dir)
        j <- jsonlite::fromJSON(r, simplifyVector = FALSE)
        data.frame(fecha = .pob_fecha(vapply(j$Data, function(d) d$Fecha, 0)),
            n = vapply(j$Data, function(d)
                if (is.null(d$Valor)) NA_real_ else d$Valor, 0))
    }
    media <- function(nac) {
        f <- lapply(seq_along(grupos), function(i) {
            z <- serie(nac, grupos[i])
            z$m <- punto[i]
            z
        })
        d <- do.call(rbind, f)
        z <- stats::aggregate(cbind(pn = n * m, p = n) ~ fecha, d, sum)
        data.frame(fecha = z$fecha, media = z$pn / z$p)
    }
    t <- media("Total")
    e <- media("Española")
    m <- merge(t, e, by = "fecha", suffixes = c("_total", "_esp"))
    todas_t <- serie("Total", "Todas las edades")
    todas_e <- serie("Española", "Todas las edades")
    p <- merge(todas_t, todas_e, by = "fecha", suffixes = c("_t", "_e"))
    m <- merge(m, data.frame(fecha = p$fecha,
        extranjera = 1 - p$n_e / p$n_t), by = "fecha")
    m$delta <- m$media_esp - m$media_total
    m[order(m$fecha), c("fecha", "delta", "extranjera")]
}

#' Población de referencia para RATIOS (estudios y edad)
#'
#' Descarga y archiva las series del INE (con sha256 en fuentes/POBLACION),
#' las lleva a la escala de la métrica y escribe `ratios_poblacion.json`.
#' Solo hay línea donde la serie es comparable; sin dato en una legislatura,
#' no hay punto (nada se interpola). `regla:poblacion-ratios-v1`.
#' @param dir carpeta de salida.
#' @param mapa CSV de correspondencia de niveles.
#' @param calendario JSON con las legislaturas (de `metapolitica_exportar()`).
#' @param fuentes carpeta de archivo de las descargas.
#' @export
poblacion_ratios <- function(dir = "web/datos",
        mapa = "modelo/ratios/poblacion_estudios.csv",
        calendario = file.path(dir, "metapolitica.json"),
        fuentes = "fuentes/POBLACION") {
    cal <- jsonlite::fromJSON(calendario)$legislaturas
    mp <- utils::read.csv(mapa, encoding = "UTF-8", stringsAsFactors = FALSE)
    mp$nivel <- suppressWarnings(as.numeric(mp$nivel))
    m_vieja <- mp[mp$clasificacion == "EPA 2006-2013 (CNED-2000)", ]
    m_nueva <- mp[mp$clasificacion == "EPA 2014- (CNED-2014)", ]
    m_censo <- mp[mp$clasificacion == "Censo anual (2021-)", ]
    pag <- "https://www.ine.es/jaxiT3/Tabla.htm?t="
    r1 <- .pob_bajar(sprintf("%s/DATOS_TABLA/66096?nult=30", .POB_API),
        "epa66096", paste("EPA 66096: población de 16 y más por nivel de",
            "formación, sexo y edad (2006-2013)"), fuentes)
    r2 <- .pob_bajar(sprintf("%s/DATOS_TABLA/65947?nult=30", .POB_API),
        "epa65947", "EPA 65947: idem (desde 2014)", fuentes)
    r3 <- .pob_bajar(sprintf("%s/DATOS_TABLA/65011?nult=10", .POB_API),
        "censo65011", "Censo anual 65011: nivel de estudios completados",
        fuentes)
    e1 <- .pob_epa(r1, m_vieja)
    e2 <- .pob_epa(r2, m_nueva)
    ce <- .pob_censo(r3, m_censo)
    # Formación acumulada (cota inferior): solo el nivel más alto de la
    # población de 25 a 64 años (Censo anual, 2021-2024), con la escala de
    # modelo/ratios/formacion_escala.csv (grado 3,5; licenciatura y máster 4;
    # doctorado 5). No suma segundas carreras: por eso es cota inferior.
    m_form <- mp[mp$clasificacion == paste("Censo anual, formación",
        "acumulada (cota inferior)"), ]
    cf <- .pob_censo(r3, m_form)
    cfx <- vapply(cf$serie$anyo, function(a) {
        z <- cf$d[cf$d$anyo == a, ]
        hojas <- z$categoria %in% m_form$categoria[!is.na(m_form$nivel)]
        sum(z$valor[z$categoria %in% c(grep("^Másteres", z$categoria,
            value = TRUE), "Doctorado universitario")]) /
            sum(z$valor[hojas])
    }, 0)
    est <- rbind(cbind(e1$serie, tabla = "66096", seg = "CNED-2000"),
        cbind(e2$serie, tabla = "65947", seg = "CNED-2014"))
    ed <- .pob_edad(fuentes)
    nac <- .pob_nacionalidad(fuentes)
    muj <- .pob_mujeres(fuentes)
    eu <- .pob_eurostat(fuentes)
    cs <- .pob_censos(fuentes, mp)
    cs_anyo <- as.integer(names(cs))
    pts_est <- list()
    pts_edad <- list()
    pts_muj <- list()
    pts_form <- list()
    for (i in seq_len(nrow(cal))) {
        a0 <- as.integer(format(as.Date(cal$inicio[i]), "%Y"))
        if (a0 %in% eu$anyo && a0 < min(est$anyo)) {
            k <- eu[eu$anyo == a0, ]
            pts_est[[length(pts_est) + 1]] <- list(leg = cal$leg[i],
                anio = a0, valor = round(k$valor, 3),
                tabla = "lfsa_pgaed", seg = "EUROSTAT",
                fuente = "Eurostat, EPA de la UE (datos del INE)")
        } else {
            a <- .pob_anio(cal$inicio[i], cal$fin[i], est$anyo)
            ac <- .pob_anio(cal$inicio[i], cal$fin[i], cs_anyo)
            if (!is.na(a)) {
                k <- est[est$anyo == a, ]
                pts_est[[length(pts_est) + 1]] <- list(leg = cal$leg[i],
                    anio = a, valor = round(k$valor, 3), tabla = k$tabla,
                    seg = k$seg)
            } else if (!is.na(ac)) {
                # sin EPA ni Eurostat: censo de 1981 o de 1991 si cae dentro
                # de la legislatura (nada se interpola entre censos)
                k <- cs[[as.character(ac)]]$serie
                pts_est[[length(pts_est) + 1]] <- list(leg = cal$leg[i],
                    anio = ac, valor = round(k$valor, 3),
                    tabla = if (ac == 1981) "01015" else "00014 y 00015",
                    seg = paste0("CENSO-", ac),
                    fuente = sprintf("INE, Censo de Población %d", ac))
            } else if (a0 < min(eu$anyo)) {
                # regla:poblacion-censo-cercano-v1: sin dato propio, el censo
                # más cercano al año central de la legislatura (se asigna su
                # valor, sin interpolar) y se marca como aproximación
                centro <- 1970 + mean(as.numeric(as.Date(c(cal$inicio[i],
                    cal$fin[i])))) / 365.25
                ac <- cs_anyo[which.min(abs(cs_anyo - centro))]
                k <- cs[[as.character(ac)]]$serie
                pts_est[[length(pts_est) + 1]] <- list(leg = cal$leg[i],
                    anio = ac, valor = round(k$valor, 3),
                    tabla = if (ac == 1981) "01015" else "00014 y 00015",
                    seg = paste0("CENSO-", ac), aproximado = TRUE,
                    censo = ac, distancia_anios = round(abs(ac - centro), 1),
                    fuente = sprintf("INE, Censo de Población %d", ac))
            }
        }
        d <- abs(as.numeric(ed$fecha - as.Date(cal$inicio[i])))
        k <- ed[which.min(d), ]
        dn <- nac[nac$fecha == k$fecha, ]
        punto <- list(leg = cal$leg[i],
            anio = as.integer(format(k$fecha, "%Y")),
            fecha = as.character(k$fecha), valor = round(k$valor, 2),
            tabla = "56940", seg = "ecp")
        if (nrow(dn) == 1) {
            punto$valor_total <- round(k$valor, 2)
            punto$ajuste_nacionalidad <- round(dn$delta, 2)
            punto$extranjera_pct <- round(dn$extranjera, 4)
            punto$valor <- round(k$valor + dn$delta, 2)
            punto$tabla <- "56940 y 59585"
            punto$seg <- "ecp_esp"
        }
        pts_edad[[length(pts_edad) + 1]] <- punto
        af <- .pob_anio(cal$inicio[i], cal$fin[i], cf$serie$anyo)
        if (!is.na(af)) {
            j <- match(af, cf$serie$anyo)
            pts_form[[length(pts_form) + 1]] <- list(leg = cal$leg[i],
                anio = af, valor = round(cf$serie$valor[j], 3),
                extra_pct = round(cfx[j], 4), tabla = "65011",
                seg = "censo_anual")
        }
        km <- muj$serie[which.min(abs(as.numeric(muj$serie$fecha -
            as.Date(cal$inicio[i])))), ]
        dm <- muj$nacionalidad[muj$nacionalidad$fecha == km$fecha, ]
        pm <- list(leg = cal$leg[i], anio = as.integer(format(km$fecha,
            "%Y")), fecha = as.character(km$fecha),
            valor = round(km$prop, 4), tabla = "56940", seg = "ecp")
        if (nrow(dm) == 1) {
            pm$valor_total <- round(km$prop, 4)
            pm$ajuste_nacionalidad <- round(dm$delta, 4)
            pm$valor <- round(km$prop + dm$delta, 4)
            pm$tabla <- "56940 y 59585"
            pm$seg <- "ecp_esp"
        }
        pts_muj[[length(pts_muj) + 1]] <- pm
    }
    # Solape: mismo año en Eurostat (educación superior en bloque) y en la EPA
    # con detalle CNED-2000: cuánto sube la media al contar el bloque como 4.
    e0 <- est[est$seg == "CNED-2000", ]
    solape <- lapply(seq_len(nrow(e0)), function(i) {
        z <- eu[eu$anyo == e0$anyo[i], ]
        if (!nrow(z)) return(NULL)
        list(anio = e0$anyo[i], eurostat_bloque = round(z$valor, 3),
            epa_detalle = round(e0$valor[i], 3),
            diferencia = round(z$valor - e0$valor[i], 3))
    })
    solape <- Filter(Negate(is.null), solape)
    man <- .pob_manifiesto(fuentes)
    es_edad <- grepl("^ecp(56940|59585)_[A-Z]", names(man))
    docs <- man[!es_edad]
    ecp <- list(n = sum(es_edad), manifiesto = file.path(fuentes,
        "manifiesto.json"))
    res <- list(
        generado = as.character(Sys.time()),
        regla = "regla:poblacion-ratios-v1",
        autor = "regla:poblacion-ratios-v1", verificado = FALSE,
        metricas = list(
            estudios = list(serie = pts_est,
                fuente = "INE, Encuesta de Población Activa",
                fuente_previa = paste("Eurostat, Encuesta de Población Activa",
                    "de la UE (datos del INE), hasta 2005"),
                tablas = list(
                    list(id = "lfsa_pgaed", anios = "1992-2005",
                        clasificacion = "ISCED (Eurostat)",
                        url = paste0("https://ec.europa.eu/eurostat/",
                            "databrowser/view/lfsa_pgaed/default/table")),
                    list(id = "censo 1981 (01015)", anios = "1981",
                        clasificacion = "nivel de instrucción (censo)",
                        url = paste0("https://www.ine.es/jaxi/Tabla.htm?",
                            "path=/t20/e243/e01/a1981/l0/&file=01015.px")),
                    list(id = "censo 1991 (00014, 00015)", anios = "1991",
                        clasificacion = "nivel de instrucción (censo)",
                        url = paste0("https://www.ine.es/jaxi/Tabla.htm?",
                            "path=/t20/e243/e01/a1991/l0/&file=00014.px")),
                    list(id = "66096", anios = "2006-2013",
                        clasificacion = "CNED-2000",
                        url = paste0(pag, "66096")),
                    list(id = "65947", anios = "2014-",
                        clasificacion = "CNED-2014",
                        url = paste0(pag, "65947"))),
                referencia = "población de 25 a 64 años, ambos sexos",
                escala = paste("1 secundaria obligatoria o menos, 2 bachiller",
                    "o FP medio, 3 FP superior, 4 carrera, 5 doctorado"),
                mapeo = "modelo/ratios/poblacion_estudios.csv",
                control_suma_max = max(e1$control, e2$control),
                rupturas = list(list(entre = c("II", "III"),
                    motivo = paste("del censo de 1981 (primer, segundo y",
                        "tercer grado, con completos e incompletos; lo",
                        "incompleto cuenta como el nivel anterior) al de 1991",
                        "(mismos grados, sin separar incompletos); la",
                        "Constituyente, la II y la III toman el censo más",
                        "cercano como aproximación, sin interpolar")),
                    list(entre = c("IV", "V"),
                    motivo = paste("del censo de 1991 (nivel de instrucción,",
                        "educación superior en bloque como 4) a la EPA de la",
                        "UE (Eurostat, ISCED, también con la superior en",
                        "bloque): en 1991-1992 las dos series difieren en",
                        "`solape_censo_1991`")),
                    list(entre = c("VIII", "IX"),
                    motivo = paste("de la EPA de la UE (Eurostat, ISCED, con",
                        "la educación superior contada en bloque como 4) a la",
                        "EPA del INE con detalle CNED-2000, que separa FP",
                        "superior (3) y doctorado (5): en los años que",
                        "coinciden, el bloque da entre 0,07 y 0,10 puntos más",
                        "(ver `solape_eurostat`)")),
                    list(entre = c("X", "XI"),
                    motivo = paste("CNED-2000 hasta 2013, CNED-2014 desde",
                        "2014: la EPA agrupa la educación superior (FP",
                        "superior, carrera, doctorado) y se cuenta como 4"))),
                solape_eurostat = solape,
                solape_censo_1991 = list(censo_1991 = round(
                        cs[["1991"]]$serie$valor, 3),
                    eurostat_1992 = round(eu$valor[eu$anyo == 1992], 3),
                    diferencia = round(eu$valor[eu$anyo == 1992] -
                        cs[["1991"]]$serie$valor, 3)),
                censos = lapply(cs, function(z) list(anio = z$serie$anyo,
                    valor = round(z$serie$valor, 3),
                    base = z$serie$base,
                    control_suma = round(z$control, 5),
                    no_clasificable = round(z$no_clasificable, 4))),
                control_eurostat_max = max(eu$control),
                sesgo_cned = .pob_sesgo(ce, e1, m_censo, m_vieja),
                censo_anual = lapply(seq_len(nrow(ce$serie)), function(i)
                    list(anio = ce$serie$anyo[i],
                        valor = round(ce$serie$valor[i], 3)))),
            edad = list(serie = pts_edad,
                fuente = paste("INE, Estadística Continua de Población,",
                    "población residente por fecha, sexo y edad (desde 1971)"),
                tablas = list(list(id = "56940", anios = "1971-",
                    url = paste0(pag, "56940"))),
                referencia = paste("población residente de 18 y más años,",
                    "ambos sexos, en la fecha más cercana al inicio de la",
                    "legislatura (1 de enero o 1 de julio); desde 2002,",
                    "solo de nacionalidad española (para ser diputado hay",
                    "que ser español); antes, todas las nacionalidades"),
                ajuste = list(tabla = "59585",
                    metodo = paste("a la media de la tabla 56940 se suma la",
                        "diferencia entre la media de la población española y",
                        "la total, de 20 y más años por grupos quinquenales",
                        "(la tabla 56940 no distingue nacionalidad)"),
                    desde = "2002",
                    extranjera_pct_2002 = round(nac$extranjera[1], 4),
                    extranjera_pct_ultima = round(
                        nac$extranjera[nrow(nac)], 4)),
                escala = "años cumplidos más 0,5",
                # El INE da una sola serie desde 1971 (estimaciones
                # intercensales hasta 2001, Padrón y ECP desde 2002): sin
                # ruptura marcada, solo dicho en el método.
                rupturas = list()),
            formacion_acum = list(serie = pts_form,
                fuente = "INE, Censo anual de población (nivel de estudios)",
                tablas = list(list(id = "65011", anios = "2021-2024",
                    url = paste0(pag, "65011"))),
                referencia = paste("población de 25 a 64 años, ambos sexos,",
                    "todas las nacionalidades; solo el nivel más alto"),
                cota = paste("inferior: no suma segundas carreras ni",
                    "másteres posteriores a otro título; el censo no separa",
                    "grado largo y licenciatura (se cuentan como 4)"),
                escala = paste("1 secundaria o menos, 2 bachillerato o FP",
                    "medio, 3 FP superior, 3,5 grado o diplomatura, 4",
                    "licenciatura o máster, 5 doctorado"),
                mapeo = "modelo/ratios/poblacion_estudios.csv",
                extra = paste("% con máster o doctorado como nivel más alto",
                    "(la cámara: más de una carrera, máster o doctorado)"),
                sin_serie_antes = paste("Eurostat (lfsa_pgaed, edat_lfse_03)",
                    "y la EPA publican la educación superior en bloque",
                    "(ISCED 5-8): sin detalle de grado, máster y doctorado"),
                rupturas = list()),
            mujeres = list(serie = pts_muj,
                fuente = paste("INE, Estadística Continua de Población,",
                    "población residente por fecha, sexo y edad (desde 1971)"),
                tablas = list(list(id = "56940", anios = "1971-",
                    url = paste0(pag, "56940")),
                    list(id = "59585", anios = "2002-",
                        url = paste0(pag, "59585"))),
                referencia = paste("proporción de mujeres en la población",
                    "residente de 18 y más años, en la fecha más cercana al",
                    "inicio de la legislatura (1 de enero o 1 de julio);",
                    "desde 2002, de nacionalidad española; antes, todas las",
                    "nacionalidades"),
                ajuste = list(tabla = "59585",
                    metodo = paste("a la proporción de la tabla 56940 se",
                        "suma la diferencia entre la proporción de mujeres",
                        "españolas y la de todas las nacionalidades, de 20 y",
                        "más años por grupos quinquenales (la tabla 56940 no",
                        "distingue nacionalidad)"),
                    desde = "2002"),
                escala = "proporción de mujeres (0-1)",
                rupturas = list(list(entre = c("VII", "VIII"),
                    motivo = paste("desde 2002 la población es solo de",
                        "nacionalidad española (tabla 59585): el ajuste",
                        "sube la proporción de mujeres entre 0,2 y 0,6",
                        "puntos; antes, todas las nacionalidades"))))),
        sin_linea = list(
            p_publica = paste("no hay serie descargable de titulados por",
                "tipo de universidad: el INE no la publica, la del Ministerio",
                "de Universidades (EDUCAbase) exige consulta interactiva y es",
                "un flujo (egresados de cada año), no el stock de la",
                "población; el censo de 2021 no recoge la titularidad"),
            escolar = paste("solo hay alumnado actual por titularidad del",
                "centro, no los centros donde estudió la población adulta"),
            ratio_pp = "no hay equivalente poblacional",
            anios_cortes = "no hay equivalente poblacional",
            anios_autonomico = "no hay equivalente poblacional",
            permanencia = "no hay equivalente poblacional",
            padres_politicos = "no hay equivalente poblacional",
            voto_distinto = "no hay equivalente poblacional",
            programa = "no hay equivalente poblacional"),
        # Cuántas legislaturas tienen línea de población (de las 16 del
        # calendario) y cuántas métricas de la página la tienen (3 de 12:
        # Estudios, Edad y Mujeres; «Programa cumplido» salió de la página el
        # 2026-11-30 y «Mujeres» entró).
        cobertura = list(legislaturas = nrow(cal),
            estudios = length(pts_est), edad = length(pts_edad),
            mujeres = length(pts_muj), formacion_acum = length(pts_form),
            estudios_aproximados = sum(vapply(pts_est, function(p)
                isTRUE(p$aproximado), NA)),
            metricas_con_linea = 4L, metricas_en_pagina = 12L),
        documentos = docs, series_edad = ecp)
    if (!is.null(dir)) {
        jsonlite::write_json(res, file.path(dir, "ratios_poblacion.json"),
            auto_unbox = TRUE, pretty = TRUE, digits = NA, na = "null")
    }
    invisible(res)
}
