# =============================================================================
# encuestas_exportar.R  —  ENCUESTAS: JSON de la web en web/datos/encuestas/
# (2026-11-24; notas/plan_encuestas.md). Viene de RCIS
# (procesos/20_exportar_web.R). Requiere procesos/30_analizar/
# encuestas_referencias.R y, para el modelo, encuestas_estimar.R.
# El estudio es fijo: se calcula una vez; no va en el diario.
# Uso: Rscript procesos/40_publicar/encuestas_exportar.R
# =============================================================================
suppressMessages(devtools::load_all(quiet = TRUE))
base <- encuestas_exportar()
if (!is.null(base)) print(base$nacional)
