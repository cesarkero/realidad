# =============================================================================
# desviaciones_exportar.R  —  METAPOLÍTICA, «29-N provincia a provincia»:
# web/datos/desviaciones/desviaciones.json (2026-12-09;
# notas/plan_encuestas.md). La primera vez lee las municipales de Interior
# (50 MB) y las guarda en data/desviaciones/. Tras cambiar el estado de
# data/resultados_prensa/ (voto exterior, escrutinio definitivo) se repite.
# Uso: Rscript procesos/40_publicar/desviaciones_exportar.R
# =============================================================================
suppressMessages(devtools::load_all(quiet = TRUE))
d <- desviaciones_exportar()
cat("provincias:", length(d$provincias), " medios coinciden:",
    sum(vapply(d$provincias, function(p) p$medios_coinciden, TRUE)), "\n")
