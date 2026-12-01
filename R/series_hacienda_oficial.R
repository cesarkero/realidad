# =============================================================================
# series_hacienda_oficial.R  -  del original oficial a series para contraste
# y Ratios (regla:relativo-v1). Intermedios en data/series_oficiales/.
#
#   serie_egsp()          gasto sanitario publico por comunidad (Sanidad, EGSP)
#   serie_irpf_municipios()  IRPF por municipio 2024 (AEAT), comunidades
#   serie_conprel()       liquidacion de presupuestos de las entidades locales
#                         (CONPREL, Hacienda), gasto y capitulos 6 y 7
#
# Cada fila: valor corriente, en euros constantes de 2025 (IPC INE), por
# habitante, % del PIB, indice 2008 = 100, variacion interanual y la marca de
# ruptura (2008, 2020). Los ficheros salen de fuentes/HACIENDA/oficial/
# (manifiesto.csv da url, fecha y sha256). Solo lee la base (denominadores).
# =============================================================================

.sho_dir <- "data/series_oficiales"

.sho_manifiesto <- function(clave) {
    m <- utils::read.csv("fuentes/HACIENDA/oficial/manifiesto.csv",
        stringsAsFactors = FALSE)
    m[m$clave == clave, ]
}

# denominadores nacionales (IPC base 2025 = 100); solo lectura de la base
.sho_den <- function() {
    con <- db_conectar("data/realidad.sqlite",
        solo_lectura = TRUE)
    on.exit(DBI::dbDisconnect(con))
    DBI::dbExecute(con, "PRAGMA busy_timeout=300000")
    relativo_denominadores(con, "Nacional")
}

.sho_num <- function(x) suppressWarnings(as.numeric(x))

# Anade constantes, indice 2008, variacion y rupturas a una tabla larga con
# columnas territorio, anio, valor (corriente) y hab (por habitante, corriente)
.sho_relativo <- function(d, den) {
    ipc <- stats::setNames(den$ipc, den$anyo)
    f <- 100 / unname(ipc[as.character(d$anio)])
    d$valor_constante <- d$valor * f
    d$hab_constante <- d$hab * f
    d <- d[order(d$territorio, d$anio), ]
    por <- split(seq_len(nrow(d)), d$territorio)
    d$indice_2008 <- NA_real_
    d$var_interanual_pct <- NA_real_
    for (ix in por) {
        h <- d$hab_constante[ix]
        a <- d$anio[ix]
        b <- h[match(2008, a)]
        if (length(b) && !is.na(b)) d$indice_2008[ix] <- 100 * h / b
        d$var_interanual_pct[ix] <- c(NA, 100 * (h[-1] / h[-length(h)] - 1))
    }
    d$ruptura <- ifelse(d$anio %in% cifra_rupturas(), "ruptura", "")
    d
}

#' Gasto sanitario publico por comunidad (Estadistica de Gasto Sanitario
#' Publico, Ministerio de Sanidad, criterio de devengo = ejecutado).
#' Euros: gasto consolidado del subsector (Tablas 3.4.xx, miles de euros);
#' % PIB y euros por habitante: Anexo I.1 y I.2 del propio Ministerio.
#' @return la tabla larga (tambien escrita en data/series_oficiales/)
serie_egsp <- function(escribir = TRUE) {
    m <- .sho_manifiesto("sanidad_egsp_gasto_real")
    f <- tempfile(fileext = ".xls")
    on.exit(unlink(f))
    file.copy(m$archivo, f)
    leer <- function(h) as.data.frame(suppressMessages(
        readxl::read_excel(f, sheet = h, col_names = FALSE)))
    anios <- function(v) as.integer(substr(as.character(unlist(v)), 1, 4))
    ax <- function(h) {
        x <- leer(h)
        cab <- anios(x[7, 4:26])
        ter <- trimws(as.character(x[9:26, 2]))
        v <- as.matrix(x[9:26, 4:26])
        storage.mode(v) <- "numeric"
        data.frame(territorio = rep(ter, times = 23),
            anio = rep(cab, each = 18), v = as.vector(v),
            stringsAsFactors = FALSE)
    }
    pib <- ax("Anexo I.1"); names(pib)[3] <- "pct_pib"
    hab <- ax("Anexo I.2"); names(hab)[3] <- "hab"
    ter <- trimws(as.character(leer("Anexo I.1")[10:26, 2]))
    tot <- list()
    for (i in 1:17) {
        x <- leer(sprintf("Tabla 3.4.%02d", i))
        cab <- anios(x[13, 4:26])
        v <- .sho_num(unlist(x[61, 4:26]))
        tot[[i]] <- data.frame(territorio = ter[i], anio = cab,
            valor = v * 1000, stringsAsFactors = FALSE)
    }
    tot <- do.call(rbind, tot)
    # total de las comunidades (consolidado del sector, Tabla 2.4, fila 60)
    x <- leer("Tabla 2.4")
    sec <- data.frame(
        territorio = trimws(as.character(leer("Anexo I.1")[9, 2])),
        anio = anios(x[12, 4:26]), valor = .sho_num(unlist(x[60, 4:26])) * 1000,
        stringsAsFactors = FALSE)
    suma <- tapply(tot$valor, tot$anio, sum)
    attr(tot, "control") <- data.frame(anio = sec$anio,
        suma_comunidades = as.numeric(suma[as.character(sec$anio)]),
        total_sector = sec$valor,
        dif_pct = 100 * (as.numeric(suma[as.character(sec$anio)]) /
            sec$valor - 1))
    ctl <- attr(tot, "control")
    tot <- rbind(tot, sec)
    names(pib)[names(pib) == "v"] <- "pct_pib"
    d <- merge(merge(tot, pib, by = c("territorio", "anio")),
        hab, by = c("territorio", "anio"))
    d <- .sho_relativo(d, .sho_den())
    attr(d, "control") <- ctl
    d$serie <- "sanidad_egsp"
    d$unidad <- "euros"
    d$ejecucion <- "ejecutado (devengo)"
    d$provisional <- d$anio == 2024
    d$regla <- "regla:relativo-v1"
    d$documento <- m$url
    d$sha256 <- m$sha256
    d$fecha_descarga <- m$fecha
    if (escribir) {
        dir.create(.sho_dir, showWarnings = FALSE, recursive = TRUE)
        utils::write.csv(d,
            file.path(.sho_dir, "egsp_gasto_sanitario_ccaa.csv"),
            row.names = FALSE)
    }
    d
}

# Una hoja del Excel de la AEAT -> data.frame (codigo, y las columnas pedidas)
.sho_hoja_irpf <- function(f, hoja, cols) {
    x <- as.data.frame(suppressMessages(
        readxl::read_excel(f, sheet = hoja, col_names = FALSE)))
    h <- which(grepl("digo\\s*Municipio", as.character(x[, 8])))[1]
    cab <- gsub("[[:space:]\u00a0]+", " ",
        trimws(as.character(unlist(x[h, ]))))
    cols <- stats::setNames(gsub("\\s+", " ", cols), names(cols))
    j <- match(cols, cab)
    if (anyNA(j)) stop(hoja, ": faltan columnas ", paste(cols[is.na(j)]))
    r <- (h + 1):nrow(x)
    cod <- trimws(as.character(x[r, 8]))
    v <- lapply(j, function(k) .sho_num(unlist(x[r, k])))
    names(v) <- names(cols)
    d <- data.frame(codigo = cod, municipio = trimws(as.character(x[r, 7])),
        v, stringsAsFactors = FALSE)
    # total = suma de las filas de provincia (sin codigo de municipio)
    pr <- is.na(x[r, 8]) & !is.na(x[r, 6]) & is.na(x[r, 7])
    tot <- as.data.frame(lapply(d[pr, names(cols), drop = FALSE],
        function(z) sum(z, na.rm = TRUE)))
    list(muni = d[grepl("^\\d{5}$", d$codigo), ], total = tot)
}

#' IRPF por municipio (AEAT, estadistica del anio 2024): declaraciones, renta
#' bruta, renta disponible y rentas del trabajo; por declaracion, por habitante
#' (padron del INE a 1-1-2024) y en euros constantes de 2025. «S.E.» (secreto
#' estadistico) queda NA.
#' @return tabla por municipio, con attr "control" (suma de municipios frente
#'   al total de la comunidad que da el propio Excel)
serie_irpf_municipios <- function(escribir = TRUE) {
    m <- utils::read.csv("fuentes/HACIENDA/oficial/manifiesto.csv",
        stringsAsFactors = FALSE)
    m <- m[grepl("^aeat_irpf_municipios_2024_", m$clave), ]
    den <- .sho_den()
    ipc <- den$ipc[den$anyo == 2024]
    pad <- .sho_padron(2024)
    out <- list(); ctl <- list()
    for (i in seq_len(nrow(m))) {
        f <- tempfile(fileext = ".xlsx")
        file.copy(m$archivo[i], f)
        a <- .sho_hoja_irpf(f, "1.1", c(n_declaraciones =
            "Número total declaraciones"))
        b <- .sho_hoja_irpf(f, "1.4", c(rentas_trabajo = "RENTAS DEL TRABAJO",
            renta_bruta = "RENTA BRUTA", renta_disponible = "RENTA DISPONIBLE"))
        unlink(f)
        # el Excel de Castilla-La Mancha repite codigos de municipio con otro
        # nombre (p. ej. 16078 en Cuenca y en Melgosa): se casa por ambos
        d <- merge(a$muni, b$muni, by = c("codigo", "municipio"))
        d$codigo_repetido <- d$codigo %in% d$codigo[duplicated(d$codigo)]
        d$comunidad <- sub("^aeat_irpf_municipios_2024_", "", m$clave[i])
        out[[i]] <- d
        s <- function(x) sum(x, na.rm = TRUE)
        ctl[[i]] <- data.frame(comunidad = d$comunidad[1],
            n_municipios = nrow(d), sin_dato_se = sum(is.na(d$renta_bruta)),
            suma_declaraciones = s(d$n_declaraciones),
            total_declaraciones = a$total$n_declaraciones,
            suma_renta_bruta = s(d$renta_bruta),
            total_renta_bruta = b$total$renta_bruta)
    }
    d <- do.call(rbind, out)
    d$anio <- 2024L
    cd <- sub("^55001$", "51001", sub("^56001$", "52001", d$codigo))
    d$habitantes <- unname(pad[cd])
    d$habitantes[d$codigo_repetido] <- NA
    d$renta_bruta_por_declaracion <- d$renta_bruta / d$n_declaraciones
    d$renta_bruta_por_habitante <- d$renta_bruta / d$habitantes
    d$renta_bruta_por_habitante_constante <-
        d$renta_bruta_por_habitante * 100 / ipc
    d$serie <- "aeat_irpf_municipios"
    d$regla <- "regla:relativo-v1"
    d$edicion_aeat <- "Estadística del año 2024"
    d$fecha_descarga <- m$fecha[match(paste0("aeat_irpf_municipios_2024_",
        d$comunidad), m$clave)]
    d$sha256 <- m$sha256[match(paste0("aeat_irpf_municipios_2024_",
        d$comunidad), m$clave)]
    attr(d, "control") <- do.call(rbind, ctl)
    if (escribir) {
        dir.create(.sho_dir, showWarnings = FALSE, recursive = TRUE)
        utils::write.csv(d, file.path(.sho_dir, "irpf_municipios_2024.csv"),
            row.names = FALSE)
    }
    d
}

# padron INE (tabla 29005, ambos sexos) a 1 de enero de `anio`, por codigo
.sho_padron <- function(anio) {
    con <- db_conectar("data/realidad.sqlite",
        solo_lectura = TRUE)
    on.exit(DBI::dbDisconnect(con))
    DBI::dbExecute(con, "PRAGMA busy_timeout=300000")
    r <- DBI::dbGetQuery(con, paste0("SELECT f.ruta_archivo FROM ",
        "acervo_documento d JOIN fuente f ON f.id = d.fuente_id WHERE ",
        "d.url LIKE '%csv_bdsc/29005.csv%' ORDER BY d.rowid DESC LIMIT 1"))
    t <- utils::read.csv2(r$ruta_archivo, encoding = "UTF-8",
        check.names = FALSE, colClasses = "character")
    names(t) <- c("municipio", "sexo", "periodo", "valor")
    t <- t[t$sexo == "Total" & t$periodo == as.character(anio), ]
    stats::setNames(as.numeric(gsub("\\.", "", t$valor)),
        substr(t$municipio, 1, 5))
}

# lee una tabla del Access con mdb-export (mdbtools) a un data.frame
.sho_mdb <- function(accdb, tabla) {
    f <- tempfile(fileext = ".csv")
    on.exit(unlink(f))
    st <- system2("mdb-export", c(shQuote(accdb), shQuote(tabla)), stdout = f)
    if (st != 0) stop("mdb-export fallo en ", tabla)
    cab <- names(data.table::fread(f, nrows = 0))
    cc <- intersect(c("cdcta", "tipreig", "codbdgel", "codente", "Provincia",
        "CCAA"), cab)
    as.data.frame(data.table::fread(f, encoding = "UTF-8",
        colClasses = list(character = cc)))
}

#' Liquidacion de presupuestos de las entidades locales (CONPREL, Secretaria
#' General de Financiacion Autonomica y Local, Ministerio de Hacienda), base
#' Access «por entidad local» (datos avance del ejercicio 2025).
#' Importes (Metodologia ACCESS, p. 9): imported = creditos definitivos del
#' ejercicio corriente (presupuestado); importer = obligaciones reconocidas
#' (ejecutado); importel = pagos liquidos del ejercicio corriente.
#' Por entidad consolidada (tb_economica_cons): gasto total (capitulos 1-9),
#' capitulo 6 (inversiones reales) y 7 (transferencias de capital), con
#' poblacion, euros constantes de 2025, por habitante y % del gasto de la
#' entidad. Una fila por entidad (tras el ejercicio unico no hay tendencia).
#' @return tabla por entidad, con attr "control"
serie_conprel <- function(escribir = TRUE) {
    m <- .sho_manifiesto("conprel_liquidaciones_2025")
    dz <- tempfile("conprel_")
    dir.create(dz)
    on.exit(unlink(dz, recursive = TRUE))
    utils::unzip(m$archivo, exdir = dz)
    acc <- list.files(dz, pattern = "[.]accdb$", full.names = TRUE)
    ec <- .sho_mdb(acc, "tb_economica_cons")
    es <- .sho_mdb(acc, "tb_economica")
    inv <- .sho_mdb(acc, "tb_inventario")
    pro <- .sho_mdb(acc, "tb_Provincias")
    cca <- .sho_mdb(acc, "tb_CCAA")
    im <- c("imported", "importer", "importel")
    # solo gastos y capitulos (codigo de un digito)
    cap <- function(x) {
        x$cdcta <- trimws(x$cdcta)
        x[x$tipreig == "G" & nchar(x$cdcta) == 1, ]
    }
    g <- cap(ec)
    tot <- rowsum(g[, im], g$id)
    colnames(tot) <- paste0("gasto_total_", c("definitivo", "reconocido",
        "pagado"))
    pick <- function(c) {
        x <- g[g$cdcta == c, ]
        r <- x[, im]
        rownames(r) <- x$id
        names(r) <- paste0("cap", c, "_", c("definitivo", "reconocido",
            "pagado"))
        r
    }
    d <- data.frame(id = as.integer(rownames(tot)), tot)
    for (c in c("6", "7")) {
        p <- pick(c)
        p <- p[match(as.character(d$id), rownames(p)), ]
        p[is.na(p)] <- 0  # sin fila de capitulo = sin importe
        d <- cbind(d, p)
    }
    # entidad principal (idente == id): codigo, nombre, poblacion, estado
    pr <- inv[inv$id == inv$idente, ]
    pr <- pr[!duplicated(pr$id), ]
    d <- merge(pr[, c("id", "codbdgel", "nombreppal", "poblacion",
        "estado")], d, by = "id", all.x = FALSE)
    d$nombre <- trimws(d$nombreppal)
    d$nombreppal <- NULL
    d$tipo_ente <- substr(d$codbdgel, 6, 7)
    d$provincia_cod <- substr(d$codbdgel, 1, 2)
    d$provincia <- trimws(pro$Nombre[match(d$provincia_cod, pro$Provincia)])
    cc <- pro$CCAA[match(d$provincia_cod, pro$Provincia)]
    d$ccaa <- trimws(cca$Nombre[match(cc, cca$CCAA)])
    d$codigo_ine <- ifelse(d$tipo_ente == "AA", substr(d$codbdgel, 1, 5),
        NA)
    d$anio <- 2025L
    d$habitantes <- ifelse(d$poblacion > 0, d$poblacion, NA)
    d$poblacion <- NULL
    # regla:relativo-v1: constantes de 2025, por habitante, % del gasto
    ipc <- .sho_den()
    f <- 100 / ipc$ipc[ipc$anyo == 2025]
    for (v in grep("^(gasto_total|cap[67])_", names(d), value = TRUE)) {
        d[[paste0(v, "_constante")]] <- d[[v]] * f
        d[[paste0(v, "_por_hab")]] <- d[[v]] / d$habitantes
    }
    for (c in c("cap6", "cap7")) {
        for (k in c("definitivo", "reconocido")) {
            d[[paste0(c, "_pct_gasto_", k)]] <- 100 * d[[paste0(c, "_", k)]] /
                d[[paste0("gasto_total_", k)]]
        }
    }
    d$gasto_ejecucion_pct <- 100 * d$gasto_total_reconocido /
        d$gasto_total_definitivo
    d$ruptura <- ""
    d$serie <- "conprel_liquidaciones"
    d$ejercicio <- 2025L
    d$ejecucion <- "definitivo=presupuestado; reconocido=ejecutado"
    d$publicacion <- "datos avance (Access, por entidad local)"
    d$regla <- "regla:relativo-v1"
    d$documento <- m$url
    d$sha256 <- m$sha256
    d$fecha_descarga <- m$fecha
    # controles: rendicion y suma de entes frente al consolidado
    gs <- cap(es)
    ss <- tapply(gs$importer, gs$id, sum)
    sc <- tapply(g$importer, g$id, sum)
    ids <- intersect(names(ss), names(sc))
    ctl <- list(
        entidades_inventario = length(unique(inv$id)),
        entidades_con_gasto_consolidado = length(unique(g$id)),
        entidades_serie = nrow(d),
        con_gasto_reconocido = sum(d$gasto_total_reconocido > 0, na.rm = TRUE),
        sin_poblacion = sum(is.na(d$habitantes)),
        suma_reconocido_cons = sum(sc),
        suma_reconocido_entes = sum(ss),
        dif_cons_entes_pct = 100 * (sum(sc) / sum(ss) - 1),
        entidades_cons_igual_entes = sum(abs(ss[ids] - sc[ids]) < 1),
        entidades_comparadas = length(ids),
        suma_cap6_reconocido = sum(d$cap6_reconocido, na.rm = TRUE),
        suma_cap7_reconocido = sum(d$cap7_reconocido, na.rm = TRUE))
    attr(d, "control") <- ctl
    if (escribir) {
        dir.create(.sho_dir, showWarnings = FALSE, recursive = TRUE)
        utils::write.csv(d, file.path(.sho_dir, "conprel_2025.csv"),
            row.names = FALSE, na = "")
    }
    d
}
