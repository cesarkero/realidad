# =============================================================================
# relativo_necesidad.R — denominadores de «población en necesidad» para el
# contraste relativo
# (regla:relativo-v1; sin modelo ni API). Complementa
# R/contraste_relativo.R.
#
# Cada conector descarga la serie oficial con el User-Agent del proyecto, pausa
# de 3 s, solo rutas que
# permiten los robots.txt, y la archiva con su sha256 (acervo_documento/fuente).
# Si el mismo documento
# se bajó en los últimos 30 días se reutiliza (el de la ECP pesa 14 MB).
#
#   .rel_ecp_edades() INE, ECP tabla 56940 (API Tempus DATOS_TABLA): población
#   por edad y provincia desde 2019
#                        -> mayores de 65 años y población de 3 a 16 años (edad
#                        escolar obligatoria: PROXY del alumnado)
#   .rel_ecv() INE, ECV tablas 55266 (AROPE) y 9963 (riesgo de pobreza) por CCAA
#   y ciudad autónoma
#                        (series ECV6221/ECV6218/ECV6275 y
#                        ECV4794/ECV4792/ECV4830) -> personas en riesgo = tasa ×
#                        población
#   población extranjera INE, ECP tabla 56942 (series «Extranjera, todas las
#   edades» por provincia), vía DATOS_SERIE
#   .rel_saad() IMSERSO, estadística mensual del SAAD (xlsx
#   «estsisaad_AAAAMMDD», hoja 12BenefEfect):
#                        personas beneficiarias con prestación efectiva por
#                        territorio (FOTO del último mes, sin serie)
#   alumnado Ministerio de Educación, EDUCAbase: SOLO A MANO
#   (estadisticas.educacion.gob.es responde sin
#                        robots.txt, con redirecciones y es una aplicación
#                        interactiva sin descarga estable). Se usa la
#                        población de 3 a 16 años del INE como proxy y así se
#                        dice.
# Límite: las series por edad de la ECP empiezan en 2019 (la ECP actual); antes
# de ese año no hay denominador de
# mayores ni de edad escolar con esta fuente, y el veredicto no usa la necesidad
# si algún gobierno carece de años.
# =============================================================================

.REL_NEC_COL <- c(mayores65 = "mayores de 65 años",
    pob_3_16 = "población de 3 a 16 años (proxy del alumnado)",
    extranjeros = "población extranjera",
    pobres_arope = "personas en riesgo de pobreza o exclusión (AROPE)",
    dependientes = "personas dependientes con prestación (SAAD)")

# Reutiliza un documento ya archivado (<= `dias` días) o lo descarga con
# .of_doc()
.rel_doc <- function(con, organismo, url, titulo, serie, ext, pagina, dias = 30,
        pausa = 3) {
    ya <- DBI::dbGetQuery(con, "SELECT d.id
        FROM acervo_documento d
        JOIN fuente f ON f.id = d.fuente_id
        WHERE d.url LIKE ? AND f.fecha_captura >= ?
        ORDER BY f.fecha_captura DESC
        LIMIT 1",
        params = list(paste0(url, "#%"), format(Sys.Date() - dias)))
    if (nrow(ya)) return(ya$id[1])
    .of_doc(con, organismo, url, titulo, serie, ext, pagina, pausa)
}

#' Población por edad (ECP, INE tabla 56940): mayores de 65 y edad escolar por
#' territorio y año (1 de enero)
#' @return data.frame `territorio, anyo, mayores65, pob_3_16`, con el documento
#' archivado como atributo `doc`.
.rel_ecp_edades <- function(con,
        territorios = c("Ceuta", "Melilla", "Total Nacional")) {
    d <- .rel_doc(con, "INE",
        "https://servicios.ine.es/wstempus/js/ES/DATOS_TABLA/56940?nult=25",
        paste0("INE, ECP: población residente por fecha, sexo y edad, ",
            "provincias (tabla 56940)"),
        "Población residente por edad (ECP)", "json",
        "https://www.ine.es/jaxiT3/Tabla.htm?t=56940")
    j <- jsonlite::fromJSON(.of_ruta(con, d), simplifyVector = FALSE)
    filas <- list()
    for (s in j) {
        m <- regmatches(s$Nombre,
            regexec("^Total\\. (\\d+) años?\\. (.+?)\\. Población",
                s$Nombre))[[1]]
        m2 <- regmatches(s$Nombre,
            regexec("^Total\\. (100 y más) años\\. (.+?)\\. Población",
                s$Nombre))[[1]]
        if (length(m2)) m <- m2
        # el total nacional lleva otro orden: «Total Nacional. 65 años. Total.
        # Población»
        if (length(m) < 3) {
            m <- regmatches(s$Nombre,
                regexec(paste0("^(Total Nacional)\\. (\\d+|100 y más) ",
                    "años?\\. Total\\. Población"), s$Nombre))[[1]]
            if (length(m) == 3) m <- c(m[1], m[3], m[2])
        }
        if (length(m) < 3 || !(m[3] %in% territorios)) next
        edad <- if (grepl("^100", m[2])) 100L else as.integer(m[2])
        for (p in s$Data)
            if (identical(as.integer(p$FK_Periodo), 19L) && !is.null(p$Valor))
            filas[[length(filas) + 1L]] <- data.frame(territorio = m[3],
                anyo = p$Anyo, edad = edad, valor = p$Valor,
                stringsAsFactors = FALSE)
    }
    f <- do.call(rbind, filas)
    out <- do.call(rbind,
        lapply(split(f, list(f$territorio, f$anyo), drop = TRUE), function(z) {
            # 0..100: si falta alguna edad no se publica la suma
            completo <- length(unique(z$edad)) == 101L
            data.frame(territorio = z$territorio[1], anyo = z$anyo[1],
                mayores65 = if (completo)
                sum(z$valor[z$edad >= 65]) else NA_real_,
                pob_3_16 = if (completo)
                sum(z$valor[z$edad >= 3 & z$edad <= 16]) else NA_real_,
                stringsAsFactors = FALSE)
        }))
    out$territorio[out$territorio == "Total Nacional"] <- "Nacional"
    rownames(out) <- NULL
    attr(out, "doc") <- d
    out
}

# Población extranjera a 1 de enero (ECP tabla 56942 / 56936: «Extranjera, todas
# las edades»)
.rel_extranjeros <- function(con, cod, territorio) {
    z <- .rel_ine_serie(con, cod, 120,
        sprintf("INE, ECP: población extranjera, %s (tabla 56942)", territorio),
        "Población extranjera por provincia (ECP)", 56942)
    dd <- attr(z, "doc")
    z <- z[z$per == 19, ]
    z <- data.frame(anyo = z$anyo, extranjeros = z$valor,
        stringsAsFactors = FALSE)
    attr(z, "doc") <- dd
    z
}

# ECV: tasa AROPE y tasa de riesgo de pobreza (%), año de la encuesta
.rel_ecv <- function(con, cod_arope, cod_pob, territorio) {
    a <- .rel_ine_serie(con, cod_arope, 40,
        sprintf("INE, ECV: tasa AROPE, %s (tabla 55266)", territorio),
        "ECV riesgo de pobreza o exclusión (INE)", 55266)
    p <- .rel_ine_serie(con, cod_pob, 40,
        sprintf("INE, ECV: tasa de riesgo de pobreza, %s (tabla 9963)",
            territorio), "ECV riesgo de pobreza o exclusión (INE)", 9963)
    out <- data.frame(anyo = sort(unique(c(a$anyo, p$anyo))))
    out$arope_pct <- a$valor[match(out$anyo, a$anyo)]
    out$pobreza_pct <- p$valor[match(out$anyo, p$anyo)]
    attr(out, "docs") <- c(attr(a, "doc"), attr(p, "doc"))
    out
}

#' SAAD (IMSERSO): personas beneficiarias con prestación efectiva por
#' territorio, foto del último mes publicado
#' @return data.frame `territorio, anyo, dependientes` (una fila por territorio)
#' con atributos `doc` y `fecha`.
.rel_saad <- function(con, pausa = 3) {
    pg <-
        paste0("https://imserso.es/el-imserso/documentacion/estadisticas/siste",
                "ma-autonomia-atencion-dependencia-saad/estadisticas-mensual")
    Sys.sleep(pausa)
    h <- httr2::request(pg) |> httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_timeout(120) |> httr2::req_perform() |>
        httr2::resp_body_string()
    l <- regmatches(h,
        gregexpr(paste0("/documents/[0-9]+/[0-9]+/estsisaad_[0-9]{8}\\.xlsx/[0",
                         "-9a-f-]+"), h))[[1]]
    if (!length(l))
        stop(paste0("SAAD: no se encuentra el enlace estsisaad_*.xlsx en la ",
            "página del IMSERSO"))
    l <- sort(unique(l), decreasing = TRUE)[1]
    fecha <- as.Date(sub(".*estsisaad_([0-9]{8})\\.xlsx.*", "\\1", l), "%Y%m%d")
    d <- .rel_doc(con, "IMSERSO", paste0("https://imserso.es", l),
        sprintf(paste0("IMSERSO, Estadística mensual del SAAD, situación a %s ",
            "(estsisaad)"), format(fecha)),
        "SAAD beneficiarios (IMSERSO)", "xlsx", pg)
    x <- suppressMessages(as.data.frame(readxl::read_excel(.of_ruta(con, d),
        sheet = "12BenefEfect", col_names = FALSE, col_types = "text")))
    ter <- trimws(x[[1]])
    ben <- suppressWarnings(as.numeric(x[[5]]))
    pick <- function(pat) { i <- which(grepl(pat, ter))
        if (length(i)) ben[i[1]] else NA_real_ }
    out <- data.frame(territorio = c("Ceuta", "Melilla", "Nacional"),
        anyo = as.integer(format(fecha, "%Y")),
        dependientes = c(pick("^Ceuta"), pick("^Melilla"),
            pick("^TOTAL|^Total")), stringsAsFactors = FALSE)
    attr(out, "doc") <- d
    attr(out, "fecha") <- fecha
    out
}
