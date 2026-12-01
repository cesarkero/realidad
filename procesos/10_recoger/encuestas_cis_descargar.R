# =============================================================================
# encuestas_cis_descargar.R  —  ENCUESTAS: documentos y microdatos de un
# estudio del CIS (2026-11-24; notas/plan_encuestas.md). Viene de RCIS
# (procesos/01_descargar_cis.R). Para el 3584 los archivos ya están en
# fuentes/CIS/3584/ (descargados el 23-11-2026): no hace falta lanzarlo.
#
# robots.txt de cis.es (comprobado en R/contraste_cis.R): se vetan /*/group,
# /ws, /es/*.pdf y rutas con «p=» o «c=»; /documents/ no está vetada. Enlaces
# directos de /documents/d/guest/, sin formulario. Una petición por archivo,
# pausa de 3 s y User-Agent del proyecto, sin correo. No se reescribe lo que
# ya existe. Al acabar, manifiesto sha256 de la carpeta.
# Uso: Rscript procesos/10_recoger/encuestas_cis_descargar.R [estudio]
# =============================================================================
suppressMessages(devtools::load_all(quiet = TRUE))
args <- commandArgs(TRUE)
estudio <- if (length(args)) args[1] else "3584"
base <- "https://www.cis.es/documents/d/guest/"
# nombre en cis.es → archivo local (patrón del 3584; otros estudios pueden
# cambiar el nombre y se añaden aquí)
archivos <- c(
    "es%smar_A-pdf" = "docs/%s_frecuencias.pdf",
    "%s_estimacion-pdf" = "docs/%s_estimacion.pdf",
    "es%ssd_A-pdf" = "docs/%s_cruce_sociodemograficas.pdf",
    "es%svp_A-pdf" = "docs/%s_cruce_politica.pdf",
    "es%sse_A-pdf" = "docs/%s_cruce_socioeconomicas.pdf",
    "es%screencias_A-pdf" = "docs/%s_cruce_creencias.pdf",
    "%s-multi_A-xlsx" = "docs/%s_documentacion.xlsx",
    "%s_informetecnico_estimacion" = "docs/%s_informe_tecnico_estimacion.pdf",
    "MD%s-zip" = "microdatos/MD%s.zip"
)
dir_cis <- file.path("fuentes", "CIS", estudio)
ua <- "realidad-proyecto/0.1 (investigacion)"
for (src in names(archivos)) {
    dst <- file.path(dir_cis, sprintf(archivos[[src]], estudio))
    if (file.exists(dst)) next
    dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE)
    url <- paste0(base, sprintf(src, estudio))
    message("Descargo ", url)
    r <- tryCatch(
        httr2::request(url) |> httr2::req_user_agent(ua) |>
            httr2::req_perform(path = dst),
        error = function(e) {
            unlink(dst)
            message("  no disponible: ", conditionMessage(e))
            NULL
        }
    )
    Sys.sleep(3)
}
zip <- file.path(dir_cis, "microdatos", sprintf("MD%s.zip", estudio))
if (file.exists(zip)) {
    utils::unzip(zip, exdir = dirname(zip), overwrite = FALSE)
}
manifiesto_sha256(dir_cis)
