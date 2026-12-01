# =============================================================================
# encuestas_referencias.R  —  ENCUESTAS: tablas de referencia en
# data/encuestas/ a partir de las fuentes archivadas (2026-11-24;
# notas/plan_encuestas.md). Viene de RCIS: procesos/02_estimacion_cis.R,
# procesos/03_referencias.R y data-raw/interior/derivados/
# build_interior_derivados.R. No descarga nada.
#   congreso_2023_*.csv, escanos_congreso_2023_2026.csv   BOE (JEC y RD)
#   ref_cer_2026.csv         CER 2026 por provincia × sexo × edad (universo)
#   ref_estudios_censo.csv   españoles 25+ por provincia × sexo × nivel
#   ref_tamuni_cer.csv       CER 2026 por provincia × tramo de municipio
#   ref_nacimiento.csv       españoles 18+ nacidos en España / fuera (2025)
#   ref_nacimiento_prov.csv  españoles por provincia y lugar de nacimiento
#   ref_resultados_2023.csv  resultado 2023 por provincia (recuerdo)
#   ref_escanos.csv          escaños 2023 y 2026 y votos válidos de 2023
#   ft3584_provincias.csv    muestra diseñada y realizada (ficha técnica)
#   cis_estimacion_provincias.csv  horquillas de escaños publicadas por el CIS
# Uso: Rscript procesos/30_analizar/encuestas_referencias.R
# =============================================================================
suppressMessages(devtools::load_all(quiet = TRUE))
sal <- function(x, f) {
    utils::write.csv(
        x, file.path("data", "encuestas", f), row.names = FALSE,
        fileEncoding = "UTF-8"
    )
}
mil <- function(x) format(x, big.mark = ".", decimal.mark = ",")

jec <- encuestas_jec_2023()
cat("JEC 2023:", nrow(jec$resumen), "provincias,", nrow(jec$candidaturas),
    "filas de candidaturas\n")

cer <- encuestas_cer_2026()
sal(cer, "ref_cer_2026.csv")
cat("CER 2026:", mil(sum(cer$n)), "\n")

est <- encuestas_estudios_censo()
sal(est, "ref_estudios_censo.csv")
cat("Españoles 25+ (Censo 2024):", mil(sum(est$n)), "\n")

tm <- encuestas_tamuni_cer()
sal(tm, "ref_tamuni_cer.csv")
cat("CER por tramo:", mil(sum(tm$n)), "· municipios sin población:",
    attr(tm, "sin_poblacion"), "\n")

nac <- encuestas_nacimiento_ine()
sal(nac, "ref_nacimiento.csv")
npr <- encuestas_nacimiento_prov()
npr$fecha <- as.character(attr(npr, "fecha"))
sal(npr, "ref_nacimiento_prov.csv")

r <- encuestas_resultados_2023()
sal(r$objetivo, "ref_resultados_2023.csv")
esc <- r$escanos[c("cod_prov", "escanos_2023", "escanos_2026")]
names(esc)[1] <- "prov"
res <- r$resumen
names(res)[1] <- "prov"
sal(
    merge(esc, res[c("prov", "censo", "votantes", "validos", "blancos",
                     "nulos")]),
    "ref_escanos.csv"
)
cat("Escaños 2026:", sum(esc$escanos_2026), "\n")

ft <- encuestas_ficha_provincias("3584")
sal(ft, "ft3584_provincias.csv")
cat("Ficha técnica: diseñada", mil(sum(ft$n_disenada)), "· realizada",
    mil(sum(ft$n_realizada)), "\n")

cp <- encuestas_cis_estimacion_provincias("3584")
sal(cp, "cis_estimacion_provincias.csv")
cat("Estimación CIS: provincias leídas", length(unique(cp$prov)) - 1, "\n")

# Comprobación: art. 162 LOREG con el Padrón 2025 frente al RD 806/2026
calc <- encuestas_loreg_escanos(encuestas_poblacion_provincias())
dif <- esc$escanos_2026 - calc[esc$prov]
cat("LOREG art. 162 con el Padrón 2025 frente al RD:",
    if (all(dif == 0)) "coinciden en las 52" else
        toString(esc$prov[dif != 0]), "\n")
