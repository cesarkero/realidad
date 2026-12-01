# =============================================================================
# conector_hacienda_oficial.R  -  descargas del organismo oficial que completan
# Ratios y HACEN (propuestas por el catalogo de Carreteras y hospitales, de
# donde solo se toma el puntero; ninguna cifra suya entra).
#
#   hacienda_oficial_catalogo()            que se descarga solo y que va a mano
#   hacienda_oficial_descargar(clave, simular = TRUE)
#
# Reglas: robots.txt del host leido antes (si no responde, no se descarga),
# una peticion cada `pausa` s, User-Agent del proyecto,
# fichero en fuentes/HACIENDA/oficial/<clave>/ y una fila en
# fuentes/HACIENDA/oficial/manifiesto.csv (clave, url, sha256, bytes, fecha).
# No escribe en la base: registrar como fuente/acervo_documento es del
# principal. Las series en euros se llevan luego a euros constantes, por
# habitante y % PIB/presupuesto (regla:relativo-v1) en el paso de Ratios.
# =============================================================================

#' Catalogo: clave, organismo, url, modo (auto | a_mano), nota.
hof_catalogo_base <- function() {
    ae <- paste0(
        "https://sede.agenciatributaria.gob.es/AEAT/Contenidos_Comunes/",
        "La_Agencia_Tributaria/Estadisticas/Publicaciones/sites/",
        "irpfmunicipios_ccaa/2024/docs/irpf_municipios_ccaa/2024/",
        "irpf_municipios_ccaa-2024_PrincipadodeAsturias.xlsx")
    data.frame(
        clave = c("conprel_liquidaciones_2025", "aeat_irpf_municipios_2024",
                  "sanidad_egsp_gasto_real", "hacienda_deuda_viva_ayto_2025",
                  "igae_liquidacion_estado_2024",
                  "sepg_pge_consolidados_2024"),
        organismo = c("Ministerio de Hacienda (CONPREL)", "AEAT",
                      "Ministerio de Sanidad", "Ministerio de Hacienda",
                      "IGAE", "Ministerio de Hacienda (SEPG)"),
        modo = c("auto", "auto", "auto", "auto", "a_mano", "a_mano"),
        url = c(paste0("https://serviciostelematicosext.hacienda.gob.es/",
                       "SGFAL/CONPREL/Consulta/DescargaFichero?CCAA=",
                       "&TipoDato=Liquidaciones&Ejercicio=2025",
                       "&TipoPublicacion=Access"),
                ae,
                paste0("https://www.sanidad.gob.es/estadEstudios/estadisticas/",
                       "inforRecopilaciones/gastoSanitario2005/tablasEstEGSP/",
                       "egspGastoReal..xls"),
                paste0("https://www.hacienda.gob.es/cdi/sist%20financiacion%20",
                       "y%20deuda/informacioneells/2025/",
                       "deuda-viva-ayuntamientos-202512.xlsx"),
                paste0("https://www.igae.pap.hacienda.gob.es/sitios/igae/",
                       "es-ES/Contabilidad/ContabilidadPublica/CPE/",
                       "EjecucionPresupuestaria/Documents/",
                       "LIQUIDACI%c3%93N%20ESTADO_2024%20EXCEL.xlsx"),
                paste0("https://www.sepg.pap.hacienda.gob.es/sitios/sepg/",
                       "es-ES/Presupuestos/DocumentacionEstadisticas/",
                       "Estadisticas/Documents/2024-P/01%20Presupuestos%20",
                       "Generales%20del%20Estado%20Consolidados.pdf")),
        nota = c(paste0("liquidacion de presupuestos locales, todas las EELL ",
                         "(zip Access)"),
                 paste0("declarantes y renta por municipio; un Excel por ",
                         "comunidad (aqui Asturias; el resto, mismo patron en ",
                         "la pagina de la AEAT)"),
                 "gasto sanitario publico 2002-2024",
                 "deuda viva de ayuntamientos a 31-12",
                 paste0("robots.txt del host: Disallow /; bajar a mano a ",
                         "fuentes/HACIENDA/manual/"),
                 paste0("robots.txt del host: Disallow /; bajar a mano a ",
                         "fuentes/HACIENDA/manual/")),
        stringsAsFactors = FALSE)
}

# Comunidades con Excel de IRPF por municipio en la AEAT (2024): clave y
# trozo final del nombre de fichero (Cataluña, «Catalunia»).
# País Vasco y Navarra, régimen foral: la AEAT no los publica.
.hof_irpf_ccaa <- c(
    andalucia = "Andalucia", aragon = "Aragon",
    asturias = "PrincipadodeAsturias",
    baleares = "Baleares", canarias = "Canarias", cantabria = "Cantabria",
    cyl = "CastillayLeon", clm = "Castilla-LaMancha",
    cataluna = "Catalunia",
    valencia = "ComunidadValenciana", extremadura = "Extremadura",
    galicia = "Galicia", madrid = "ComunidaddeMadrid", murcia = "Murcia",
    rioja = "LaRioja", ceuta = "Ceuta", melilla = "Melilla")

#' Catalogo completo: lo anterior mas el IRPF por municipio de cada comunidad.
hacienda_oficial_catalogo <- function() {
    b <- hof_catalogo_base()
    b <- b[b$clave != "aeat_irpf_municipios_2024", ]
    u <- paste0(
        "https://sede.agenciatributaria.gob.es/AEAT/Contenidos_Comunes/",
        "La_Agencia_Tributaria/Estadisticas/Publicaciones/sites/",
        "irpfmunicipios_ccaa/2024/docs/irpf_municipios_ccaa/2024/",
        "irpf_municipios_ccaa-2024_", .hof_irpf_ccaa, ".xlsx")
    rbind(b, data.frame(
        clave = paste0("aeat_irpf_municipios_2024_", names(.hof_irpf_ccaa)),
        organismo = "AEAT", modo = "auto", url = u,
        nota = "declarantes y rentas por municipio, un Excel por comunidad",
        stringsAsFactors = FALSE))
}

# robots.txt: lector común .robots_url_ok() (R/fuentes_red.R)
.ho_permite <- function(url) isTRUE(.robots_url_ok(url))

#' Descarga una clave del catalogo (simular = TRUE solo dice que haria).
hacienda_oficial_descargar <- function(clave, simular = TRUE, pausa = 5,
                                       dir = "fuentes/HACIENDA/oficial") {
    cat_ <- hacienda_oficial_catalogo()
    f <- cat_[cat_$clave == clave, ]
    if (nrow(f) != 1) stop("clave desconocida: ", clave)
    if (f$modo == "a_mano" || !.ho_permite(f$url)) {
        message(clave, ": solo a mano (robots.txt)")
        return(invisible(NULL))
    }
    if (simular) {
        message(clave, ": descargaria ", f$url)
        return(invisible(NULL))
    }
    d <- file.path(dir, clave); dir.create(d, recursive = TRUE,
        showWarnings = FALSE)
    Sys.sleep(pausa)
    dest <- file.path(d, sprintf("%s_%s.bin", clave, format(Sys.Date())))
    st <- system2("curl", c("-sL", "-m", "900", "-A", shQuote(.UA_PROYECTO),
                            "-o", shQuote(dest), shQuote(f$url)))
    if (st != 0 || !file.exists(dest) || file.size(dest) < 1000) {
        unlink(dest); stop(clave, ": descarga fallida")
    }
    fila <- data.frame(clave = clave, organismo = f$organismo, url = f$url,
        archivo = dest, bytes = file.size(dest),
        sha256 = digest::digest(dest, algo = "sha256", file = TRUE),
        fecha = format(Sys.Date()), stringsAsFactors = FALSE)
    m <- file.path(dir, "manifiesto.csv")
    utils::write.table(fila, m, sep = ",", row.names = FALSE,
        col.names = !file.exists(m), append = file.exists(m),
            qmethod = "double")
    invisible(fila)
}

#' Registra en `fuente` y `acervo_documento` lo descargado (manifiesto.csv),
#' con acervo_registrar(): el fichero se enlaza (sin copiar) a la ruta que usa
#' el acervo, asi que no se vuelve a descargar. Idempotente: lo ya registrado
#' (por URL) se salta.
#' @param con conexion de escritura a la base (db_conectar()).
hacienda_oficial_registrar <- function(con, dir = "fuentes/HACIENDA/oficial") {
    m <- utils::read.csv(file.path(dir, "manifiesto.csv"),
        stringsAsFactors = FALSE)
    info <- function(k) {
        if (grepl("^conprel_metodologia", k)) return(c(
            "Ministerio de Hacienda",
            paste("CONPREL: metodología",
                sub("^conprel_metodologia_", "", k)),
            "Entidades locales: liquidaciones de presupuestos (CONPREL)",
            "pdf"))
        if (grepl("^conprel", k)) return(c("Ministerio de Hacienda",
            paste("CONPREL: liquidación de los presupuestos de las entidades",
                "locales (2025)"),
            "Entidades locales: liquidaciones de presupuestos (CONPREL)",
            "zip"))
        if (grepl("^aeat_irpf", k)) return(c("Agencia Tributaria",
            paste("Estadística de los declarantes del IRPF por municipios,",
                "año 2024:", sub("^.*_", "", k)),
            "Estadística de los declarantes del IRPF por municipios", "xlsx"))
        c("Ministerio de Sanidad",
            "Estadística de Gasto Sanitario Público 2002-2024 (devengo)",
            "Estadística de Gasto Sanitario Público", "xls")
    }
    ids <- character()
    for (i in seq_len(nrow(m))) {
        z <- info(m$clave[i])
        d <- file.path("fuentes/ACERVO", gsub("[^A-Za-z0-9]+", "_", z[1]))
        dir.create(d, recursive = TRUE, showWarnings = FALSE)
        ruta <- file.path(d, paste0(digest::digest(m$url[i], algo = "md5"),
            ".", z[4]))
        if (!file.exists(ruta)) file.link(m$archivo[i], ruta)
        ids[m$clave[i]] <- acervo_registrar(con, z[1], m$url[i],
            sprintf("%s (descargado el %s)", z[2], m$fecha[i]),
            serie = z[3], ext = z[4], pagina = NA,
            notas = paste0("sha256 del manifiesto: ", m$sha256[i]))
    }
    ids
}
