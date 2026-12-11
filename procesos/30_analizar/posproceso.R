# =============================================================================
# posproceso.R  —  Pasos de CPU tras cada tanda de la cola, en un proceso aparte
#   flock -n data/.posproceso.lock Rscript procesos/30_analizar/posproceso.R
#
# procesar.R lo lanza sin esperar (flock -n: si ya hay uno en curso, no se
# lanza otro), así la tanda siguiente empieza enseguida y las GPU no esperan a
# estos pasos de CPU (~45 min).
# Lo nuevo que no alcance esta pasada lo recoge la siguiente (cada paso trabaja
# sobre lo pendiente). Registro en data/registros/medios/registro.log.
# =============================================================================
source("procesos/_params.R")
devtools::load_all(ROOT, quiet = TRUE)
CERROJO_HECHOS <- file.path(ROOT, "data", ".hechos_exportar.lock")
LOG_HECHOS <- file.path(DIR_DATA, "registros", "medios", "exportar_hechos.log")
exportar_hechos_aparte <- function() {
    system(sprintf(
        "flock -n %s Rscript %s >> %s 2>&1", shQuote(CERROJO_HECHOS),
        shQuote(file.path(DIR_PROCESOS, "40_publicar", "exportar_hechos.R")),
        shQuote(LOG_HECHOS)
    ), wait = FALSE)
}
log <- file(
    file.path(DIR_DATA, "registros", "medios", "registro.log"), open = "a"
)
sink(log, type = "message")
message("--- posproceso ", format(Sys.time()), " ---")
con <- db_conectar(DB_SQLITE)
# Cronómetro por fase (2026-11-20, usuario): cada fase("…") apunta en
# registro.log los segundos desde la anterior;
# para ver los tiempos: grep "\[fase\]" data/registros/medios/registro.log
t_fase <- Sys.time()
fase <- function(nombre) {
    message(
        sprintf(
            "[fase] %-28s %6.0f s", nombre,
            as.numeric(difftime(Sys.time(), t_fase, units = "secs"))
        )
    )
    t_fase <<- Sys.time()
}

# HECHOS: afirmaciones y fuentes citadas de lo transcrito con voces, y fichas
# y contraste automático con series oficiales (R/contraste_series.R): propuestas
# «regla:*», sin verificar
tryCatch(
    {
        hechos_procesar_nuevas(con)
        fase("afirmaciones nuevas")
        # entrevistas que la emisora publicó como cortes, localizadas en el
        # programa transcrito (sin GPU)
        tryCatch(
            cortes_localizar(con),
            error = function(e) message("Cortes: ", conditionMessage(e))
        )
        fase("cortes")
        # retipar lo ya guardado cuando cambian las reglas de tipo (2026-11-20,
        # agente hechos: tipo-v13 y triaje-v2); solo si cambió alguna de las dos
        # tablas, para no recorrer toda la base en cada tanda
        f_ret <- file.path(ROOT, "data", ".retipar_marca")
        h_ret <- unname(
            tools::md5sum(
                file.path(
                    DIR_MODELO, "afirmaciones",
                    c("tipo.csv", "tipo_propuesta.csv")
                )
            )
        )
        if (!file.exists(f_ret) || !identical(readLines(f_ret), h_ret)) {
            tryCatch(
                {
                    afirmaciones_retipar(con, seco = FALSE)
                    writeLines(h_ret, f_ret)
                },
                error = function(e) message("Retipar: ", conditionMessage(e))
            )
            fase("retipar")
        }
        afirmaciones_triaje(con)
        fase("triaje")
        # limpieza: lo que no aporta pasa a 'descartada' con motivo
        # (regla:limpieza-v1, modelo/afirmaciones/limpieza.csv; no borra)
        tryCatch(
            afirmaciones_limpiar(con, aplicar = TRUE),
            error = function(e) message("Limpieza: ", conditionMessage(e))
        )
        fase("limpieza")
        afirmaciones_agrupar(con)
        fase("agrupar")
        # quién habla: nombre de cada voz por reglas fijas
        # (procesos/30_analizar/voces.R → R/voces.R, regla:voz-v1; solo
        # transcripciones nuevas; en R desde el 2026-11-25)
        tryCatch(
            system2("Rscript", "procesos/30_analizar/voces.R"),
            error = function(e) message("Voces: ", conditionMessage(e))
        )
        fase("voces")
        # cronómetro por contraste (2026-11-21, usuario): grep "\[contraste\]"
        # data/registros/medios/registro.log (contrastes_oficiales apunta además
        # cada una de sus funciones)
        for (
            nm in c(
                "contraste_ipc", "contraste_afiliacion", "contraste_smi",
                "contraste_smi_v4", "contraste_afiliacion_v3",
                "contraste_comercio", "contraste_temporalidad",
                "contraste_municipios", "contraste_epa", "contrastes_oficiales"
        )) {
            t_c <- Sys.time()
            tryCatch(
                get(nm)(con),
                error = function(e) message("Contraste: ", conditionMessage(e))
            )
            message(
                sprintf(
                    "[contraste] %-28s %6.0f s", nm,
                    as.numeric(difftime(Sys.time(), t_c, units = "secs"))
                )
            )
        }
        fase("contrastes")
        # verificador por capas (2026-11-14, contraste): tope de 10 min; si el
        # servicio no responde, sale sin fallar.
        # 2026-11-21 (usuario): R elige solo las frases no consultadas con la
        # versión actual del servicio y lleva el registro (R/verificador_lote.R,
        # data/verificador/consultadas.tsv); desde el 2026-11-24 también el
        # cliente HTTP va en R
        tryCatch(
            verificador_lote(con, horas = 72, max_seg = 600),
            error = function(e) message("Verificador: ", conditionMessage(e))
        )
        fase("verificador")
        # exportación de HECHOS por su cerrojo; si hay una en curso, lo nuevo
        # sale en la siguiente
        exportar_hechos_aparte()
    },
    error = function(e) message("Posproceso: ", conditionMessage(e))
)

message("--- posproceso fin ", format(Sys.time()), " ---")
DBI::dbDisconnect(con)
sink(type = "message")
close(log)
