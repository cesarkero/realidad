# =============================================================================
# BORME x diputados de la XV (regla:borme-cruce-v6): une los trozos de
# data/borme/tmp, calcula la frecuencia de apellidos, cruza y escribe
# data/borme/cruce_candidatos.csv (solo el acto de la persona candidata, con
# cita completa). Al final borra data/borme/tmp (minimización). No toca la base.
#   Rscript procesos/10_recoger/borme_cruce.R [--conservar-tmp] [--desde-csv]
# =============================================================================
args <- commandArgs(TRUE)
raiz <- normalizePath(".")
.raiz <- function() raiz
`%||%` <- function(a, b) if (is.null(a)) b else a
source("R/borme.R")
if ("--desde-csv" %in% args) {
    # Reaplica la regla sobre los candidatos ya guardados (sin releer PDF).
    v <- read.csv("data/borme/cruce_candidatos.csv", colClasses = "character")
    actos <- unique(data.frame(fecha = v$fecha, identificador = v$cve,
        provincia = v$provincia, num = v$numero_anuncio,
        sociedad = v$sociedad, acto = v$acto, cargo = v$cargo,
        nombre = v$nombre, cargo_tipo = v$cargo_tipo))
    frec <- NULL
    fr <- unique(data.frame(n = v$n_nombres_apellidos, nombre = v$NOMBRE))
} else {
    fs <- list.files("data/borme/tmp", "^prefiltro_.*\\.rds$",
        full.names = TRUE)
    actos <- do.call(rbind, lapply(fs, readRDS))
}
con <- DBI::dbConnect(RSQLite::SQLite(), "data/realidad.sqlite",
    flags = RSQLite::SQLITE_RO)
dip <- borme_diputados(con)
if ("--desde-csv" %in% args) {
    frec <- data.frame(apellidos = dip$apellidos[match(fr$nombre,
        dip$NOMBRE)], n_nombres = as.numeric(fr$n))
    frec <- frec[!is.na(frec$apellidos) & !duplicated(frec$apellidos), ]
} else {
    # Frecuencia: nombres completos distintos del BORME por cada apellidos.
    nn <- .borme_norm(unique(actos$nombre))
    frec <- do.call(rbind, lapply(unique(dip$apellidos), function(a)
        data.frame(apellidos = a,
            n_nombres = sum(startsWith(nn, paste0(a, " "))))))
}
x <- borme_cruzar(actos, dip, frec, con)
DBI::dbDisconnect(con)
ix <- utils::read.delim("fuentes/BORME/indice.tsv", colClasses = "character",
    quote = "")
m <- match(x$identificador, ix$identificador)
x$cve <- x$identificador
x$numero_borme <- sub("^BORME-A-\\d{4}-(\\d+)-.*$", "\\1", x$identificador)
x$url_pdf <- ix$url[m]
x$sha256 <- ix$sha256[m]
x$numero_anuncio <- x$num
x$porque <- paste0(
    ifelse(x$base == "nombre completo", "nombre y apellidos idénticos",
        ifelse(x$base == "nombre equivalente",
            "mismos apellidos y nombre equivalente en otra lengua",
            "mismos apellidos y nombre compatible")),
    "; provincia del registro (", x$provincia, ") ",
    ifelse(x$prov_circ, "= circunscripción",
        paste0("≠ circunscripción (", x$CIRCUNSCRIPCION, ")")),
    "; fecha ", x$fecha,
    ifelse(is.na(x$fecha_ok), ", sin nacimiento oficial",
        ifelse(x$fecha_ok, ", persona viva y mayor de edad",
            ", fuera de vida o menor de edad")),
    "; periodo: ", x$periodo,
    "; apellidos con ", x$n_nombres_apellidos, " nombres distintos en BORME",
    ifelse(x$frecuente %in% TRUE, " (frecuentes)", ""),
    "; ", x$identificacion,
    ifelse(is.na(x$corrobora_en), "", paste0(" (", x$corrobora_en,
        ifelse(is.na(x$municipio) | x$municipio == "", "",
            paste0(": ", x$cargo_municipal, " de ", x$municipio,
                " en esos años")), ")")),
    ifelse(is.na(x$publica_fuente), "; sociedad no identificada como pública",
        paste0("; sociedad pública según ", x$publica_fuente)))
cols <- c("nivel", "identificacion", "corrobora_en", "municipio",
    "cargo_municipal", "cargo_municipal_anios", "cargo_publico",
    "publica_fuente", "invente_ente",
    "invente_dep", "invente_consulta", "invente_sha256", "invente_ayto",
    "periodo", "NOMBRE", "CIRCUNSCRIPCION", "ente_id", "nombre", "base",
    "fecha", "numero_borme", "provincia", "numero_anuncio", "cve", "url_pdf",
    "sha256", "sociedad", "acto", "cargo", "cargo_tipo", "prov_circ",
    "fecha_ok", "n_nombres_apellidos", "frecuente", "porque", "regla")
x <- x[, cols]
utils::write.csv(x, "data/borme/cruce_candidatos.csv", row.names = FALSE)
cat("filas conservadas:", nrow(actos), "; candidatos:", nrow(x), "\n")
print(table(x$nivel, x$identificacion))
if (!"--conservar-tmp" %in% args) unlink("data/borme/tmp", recursive = TRUE)
