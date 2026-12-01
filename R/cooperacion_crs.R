# OCDE CRS (Creditor Reporting System): resumen anual de España para
# «Transparencia, legislatura a legislatura».
# Fuente: descarga masiva a mano por el usuario (2026-11-16),
# fuentes/COOPERACION/crs/ (ver LEEME.md).
# Extracto de España (donante 50) → fuentes/COOPERACION/crs/crs_espana.parquet;
# resumen → modelo/cooperacion/crs_resumen.csv.
# regla:coop-crs-v1 (asistente:claude, sin verificar):
#  - universo: flujos «ODA Grants» y «ODA Loans» bilaterales (bi_multi distinto
#  de 2), en USD (millones);
#  - importe del año: desembolso si cubre al menos la mitad del compromiso del
#  año; si no, compromiso (la CRS de España
#    1996-98 trae casi solo compromisos);
#  - con título: título de proyecto (o descripción corta) de más de 3 caracteres
#  que NO sea un rótulo vacío: el nombre del sector
#    o del propósito CRS repetido, «Semi-aggregates» o «varios/diversos
#    proyectos» (en 2003-12 España informó muchos así, en inglés);
#  - con país: receptor que no es región ni «sin especificar»;
#  - poco clara: rótulo vacío (el anterior) o regla:coop-denominacion-v1 sobre
#  título + descripción corta (reglas en español).
coop_crs_resumir <- function(dir = "fuentes/COOPERACION/crs",
        salida = "modelo/cooperacion/crs_resumen.csv") {
    ext <- file.path(dir, "crs_espana.parquet")
    if (!file.exists(ext)) stop("Falta ", ext,
        ": extraer España (donor_code = 50) de CRS.parquet con duckdb")
    con <- DBI::dbConnect(duckdb::duckdb())
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
    d <- DBI::dbGetQuery(con,
        sprintf(
            "select year, crs_id, project_number, project_title,
                    short_description, recipient_code, recipient_name,
                    purpose_name, sector_name, coalesce(usd_disbursement,0) d,
                    coalesce(usd_commitment,0) c from read_parquet('%s') where
                    flow_name like 'ODA%%' and bi_multi <> 2 and year >= 1993",
                ext))
    mp <- jsonlite::read_json("web/datos/cooperacion_mapa.json")$features
    nombres <- vapply(mp, function(z) z$properties$n, "")
    oe <- jsonlite::read_json("web/datos/cooperacion.json",
        simplifyVector = FALSE)$anios
    bil <- stats::setNames(vapply(oe,
        function(a) as.numeric(a$bilateral_usd %||% NA) / 1e6, 0),
        vapply(oe, function(a) as.character(a$a), ""))
    tit <- trimws(ifelse(is.na(d$project_title), "", d$project_title))
    des <- trimws(ifelse(is.na(d$short_description), "", d$short_description))
    d$texto <- trimws(paste(tit, des))
    nz <- function(x) trimws(tolower(gsub("[^[:alnum:]]+", " ",
        iconv(ifelse(is.na(x), "", x), to = "ASCII//TRANSLIT"))))
    ref <- nz(ifelse(nchar(tit) > 3, tit, des))
    vacio <- ref %in% c("semi aggregates", "") | ref == nz(d$purpose_name) |
        ref == nz(d$sector_name) |
        grepl(
            paste0("^(diversos|varios|several|various|different|otros) ",
                "(proyectos|projects|programas|actividades|activities)"), ref)
    d$tiene_texto <- nchar(tit) > 3 | nchar(des) > 3
    d$vacio <- d$tiene_texto & vacio
    d$con_titulo <- d$tiene_texto & !vacio
    d$pais <- !grepl("regional|unspecified", d$recipient_name,
        ignore.case = TRUE) & d$recipient_code < 1000
    u <- unique(d$texto[d$con_titulo])
    dn <- stats::setNames(.coop_denominacion(u, rep(NA_character_, length(u)),
        nombres), u)
    d$poco <- d$vacio |
        (d$con_titulo & !is.na(dn[d$texto]) & nzchar(dn[d$texto]))
    out <- lapply(split(d, d$year), function(z) {
        y <- as.character(z$year[1])
        usa_d <- sum(z$d) >= 0.5 * sum(z$c)
        imp <- if (usa_d) z$d else z$c
        ok <- imp > 0
        if (!any(ok)) return(NULL)
        id <- paste(z$crs_id, z$project_number, z$texto)
        data.frame(anio = z$year[1], lineas = sum(ok),
            proyectos = length(unique(id[ok])), usd_total = sum(imp[ok]) * 1e6,
            usd_con_titulo = sum(imp[ok & z$con_titulo]) * 1e6,
            usd_con_pais = sum(imp[ok & z$pais]) * 1e6,
            usd_poco_clara = sum(imp[ok & z$poco]) * 1e6,
            usd_bilateral_ocde = unname(bil[y]) * 1e6,
            base_importe = if (usa_d) "desembolso" else "compromiso",
            fuente = paste0("OCDE CRS, donante España (descarga masiva a ",
                "mano, 2026-11-16); AOD bilateral bruta"),
            aportado_por = paste0("regla:coop-crs-v1 (asistente:claude, sin ",
                                   "verificar)"), stringsAsFactors = FALSE)
    })
    z <- do.call(rbind, out)
    z[,
        c("usd_total", "usd_con_titulo", "usd_con_pais", "usd_poco_clara",
            "usd_bilateral_ocde")] <- round(z[,
                c("usd_total", "usd_con_titulo", "usd_con_pais",
                    "usd_poco_clara", "usd_bilateral_ocde")])
    utils::write.csv(z, salida, row.names = FALSE, fileEncoding = "UTF-8",
        na = "")
    invisible(z)
}
