# =============================================================================
# botlab_cresci2017.R  —  Conjunto etiquetado Cresci-2017 (SOCIAL-LAB)
#
#   Rscript procesos/10_recoger/botlab_cresci2017.R
#
# Cuentas de Twitter etiquetadas por personas (CrowdFlower): genuinas, spambots
# tradicionales y spambots sociales. Solo para investigación académica
# (Bot Repository, OSoMe, Indiana University). Cita:
#   Cresci et al. (2017) The paradigm-shift of social spambots. WWW Companion.
#
# Guarda el zip original con su sha256 y lo descomprime en
# fuentes/BOTLAB/cresci-2017/. No se reparte: la web solo publica agregados.
# =============================================================================

source("procesos/_params.R")
BASE <- paste0("https://botometer.osome.iu.edu/bot-repository/datasets/",
    "cresci-2017/")
URL <- paste0(BASE, "cresci-2017.csv.zip")
INFO <- paste0(BASE, "info.json")
dir <- file.path(DIR_RAW, "BOTLAB", "cresci-2017")
dir.create(dir, showWarnings = FALSE, recursive = TRUE)
zip <- file.path(dir, "cresci-2017.csv.zip")

if (!file.exists(zip)) {
    # User-Agent del proyecto también en download.file() (2026-11-30; antes
    # salía el de R)
    options(timeout = 3600,
        HTTPUserAgent = "realidad-proyecto/0.1 (investigacion)")
    utils::download.file(INFO, file.path(dir, "info.json"), quiet = TRUE)
    utils::download.file(URL, zip, mode = "wb", quiet = TRUE)
}
sha <- digest::digest(file = zip, algo = "sha256")
writeLines(
    c(
        sprintf("url: %s", URL), sprintf("sha256: %s", sha),
        sprintf("descargado: %s",
            format(file.mtime(zip), "%Y-%m-%dT%H:%M:%S%z")),
        sprintf("bytes: %s", file.size(zip))
    ),
    file.path(dir, "PROCEDENCIA.txt")
)
utils::unzip(zip, exdir = dir)
# El zip trae un zip por grupo de cuentas: se abren también
for (z in list.files(dir, "\\.zip$", recursive = TRUE, full.names = TRUE))
    if (z != zip) utils::unzip(z, exdir = dirname(z))
message("Cresci-2017: ", sha)
