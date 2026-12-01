# =============================================================================
# beta_exportar.R  —  Datos de nivel «completo» de la beta, con la base del día
#
#   flock -n data/.beta_exportar.lock Rscript \
#       procesos/40_publicar/beta_exportar.R [hechos] [botlab] [menciones]
#
# La beta (solo el responsable; decisión jurídica 26) es la web pública con
# web/datos_beta/ encima (procesos/40_publicar/beta_construir.sh, cada hora).
# Hasta el 2026-11-30 web/datos_beta se rellenaba a mano y se quedó en los
# datos del 16 al 18-11; este script lo rehace cada día (cron,
# procesos/90_mantener/programacion/crontab.plantilla). Sin argumentos hace
# las tres partes, en este orden:
#   hechos     hechos_exportar(nivel = "completo") en web/datos_beta/hechos
#              (escribe también web/datos_beta/campana_activa.json); su caché
#              va por carpeta y nivel (R/hechos.R), no pisa la pública;
#   botlab     botlab_exportar_perfiles(nivel = "completo") en
#              web/datos_beta/botlab, con caché propia (la pública guarda
#              fichas con seudónimo); pasa la beta al formato de bloques;
#   menciones  botlab_menciones.py exportar completo sobre la beta; usa lo que
#              dejó la pasada semanal pública (detectar, embeber, semántica).
# Mientras corre, beta_construir.sh no rehace la beta (mismo cerrojo).
# Registro: data/registros/medios/beta_exportar.log (una línea por parte).
# =============================================================================

source("procesos/_params.R")
suppressMessages(devtools::load_all(ROOT, quiet = TRUE))

partes <- commandArgs(TRUE)
if (!length(partes)) partes <- c("hechos", "botlab", "menciones")
desconocidas <- setdiff(partes, c("hechos", "botlab", "menciones"))
if (length(desconocidas)) {
    stop("partes desconocidas: ", paste(desconocidas, collapse = ", "))
}
beta <- file.path(ROOT, "web", "datos_beta")
reg <- file.path(DIR_DATA, "registros", "medios", "beta_exportar.log")
apuntar <- function(parte, ok, t0) {
    cat(sprintf("%s %s %s %.1f min\n", format(Sys.time(), "%F %T"), parte,
                if (ok) "hecho" else "FALLO",
                as.numeric(difftime(Sys.time(), t0, units = "mins"))),
        file = reg, append = TRUE)
    ok
}
parte <- function(nombre, f) {
    t0 <- Sys.time()
    ok <- tryCatch({ f(); TRUE }, error = function(e) {
        message("beta ", nombre, ": ", conditionMessage(e))
        FALSE
    })
    apuntar(nombre, ok, t0)
}

con <- db_conectar(DB_SQLITE)
ok <- c(
    hechos = if ("hechos" %in% partes) parte("hechos", function()
        hechos_exportar(con, file.path(beta, "hechos"), nivel = "completo")),
    botlab = if ("botlab" %in% partes) parte("botlab", function()
        botlab_exportar_perfiles(con, dir = file.path(beta, "botlab"),
            nivel = "completo",
            cache = file.path(DIR_DATA, "botlab", "cache",
                              "perfiles_completo")))
)
DBI::dbDisconnect(con)
if ("menciones" %in% partes) {
    ok["menciones"] <- parte("menciones", function() {
        Sys.setenv(BOTLAB_DATOS = "web/datos_beta/botlab")
        st <- system2(file.path(ROOT, ".venv", "bin", "python"),
            c("-I", "procesos/30_analizar/botlab_menciones.py", "exportar",
              "completo"))
        if (st != 0) stop("botlab_menciones.py salió con ", st)
    })
}
if (!all(ok)) quit(save = "no", status = 1)
