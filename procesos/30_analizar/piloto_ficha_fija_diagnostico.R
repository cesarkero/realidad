# Diagnóstico del piloto «ficha fija» (2026-12-13). Solo lectura de la base y
# de los CSV del piloto. Une muestra (con pesos), fichas y resolutor; asigna
# la causa por regla pública y extrapola con los pesos.
# Uso: Rscript piloto_ficha_fija_diagnostico.R <dir>
suppressMessages(devtools::load_all(quiet = TRUE))
D <- commandArgs(TRUE)[1]
ids <- utils::read.csv(file.path(D, "ids.csv"), stringsAsFactors = FALSE)
fi <- ficha_leer(file.path(D, "fichas_ollama.jsonl"))
rs <- utils::read.csv(file.path(D, "resolutor_generico.csv"),
    stringsAsFactors = FALSE)
con <- DBI::dbConnect(RSQLite::SQLite(), "data/realidad.sqlite",
    flags = RSQLite::SQLITE_RO)
lit <- DBI::dbGetQuery(con, paste0("SELECT id, literal FROM afirmacion ",
    "WHERE id IN ('", paste(ids$id, collapse = "','"), "')"))
ids <- ids[ids$id %in% names(fi), ]
ids$literal <- lit$literal[match(ids$id, lit$id)]
conect <- c("salario mínimo", "afiliación a la Seguridad Social",
    "IPC e inflación", "paro EPA",
    "temporalidad (asalariados con contrato temporal)")
causa <- function(i) {
    z <- fi[[i]]
    f <- z$ficha
    if (is.null(f)) return("sin ficha (el modelo no la devolvió)")
    if (isTRUE(f$cita_tercero)) return("no comprobable: cita de tercero")
    if (f$subtipo %in% c("prevision", "propuesta", "objetivo"))
        return("no comprobable: futuro, propuesta u objetivo")
    if (!isTRUE(f$tiene_valor)) return("no comprobable: sin cifra comprobable")
    if (f$indicador == "otro") return("sin indicador identificable")
    if (!f$indicador %in% conect)
        return("indicador del catálogo sin serie conectada")
    if (!f$ambito_tipo %in% c("espana", "estado"))
        return("serie conectada, ámbito no cubierto")
    if (f$periodo == "desconocido")
        return("serie conectada, periodo ambiguo (se supone el último)")
    "serie conectada y ficha completa"
}
ids$causa <- vapply(ids$id, causa, "")
ids$estado <- rs$estado[match(ids$id, rs$id)]
ids$motivo <- rs$motivo[match(ids$id, rs$id)]
ids$indicador_ficha <- vapply(ids$id, function(i)
    fi[[i]]$ficha$indicador %||% "", "")
utils::write.csv(ids, file.path(D, "diagnostico.csv"), row.names = FALSE)
w <- tapply(ids$peso, ids$causa, sum)
n <- table(ids$causa)
t <- data.frame(causa = names(n), n = as.integer(n),
    pct_muestra = round(100 * as.integer(n) / nrow(ids), 1),
    extrapolado_127704 = round(as.numeric(w[names(n)])))
t$pct_ponderado <- round(100 * t$extrapolado_127704 / sum(ids$peso), 1)
print(t[order(-t$n), ], row.names = FALSE)
cat("\nResueltas por el resolutor (estado no NA):", sum(!is.na(ids$estado)),
    " ponderado:", round(sum(ids$peso[!is.na(ids$estado)])), "\n")
print(table(ids$estado, useNA = "ifany"))
