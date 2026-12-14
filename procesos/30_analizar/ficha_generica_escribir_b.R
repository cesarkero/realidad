# Segunda tanda de regla:ficha-generica-v1 (2026-12-14, aprobada): 5 SMI
# «+75 %» como no_coincide y las `otra_magnitud` de «pensiones/pensionistas».
# Uso: [flock -w 600 data/.diario.lock] Rscript ficha_generica_escribir_b.R
#   <dir_datos> <dir_copia> [seco|escribir]
suppressMessages(devtools::load_all(quiet = TRUE))
a <- commandArgs(TRUE)
modo <- if (length(a) > 2) a[3] else "seco"
con <- DBI::dbConnect(RSQLite::SQLite(), "data/realidad.sqlite",
    flags = if (modo == "seco") RSQLite::SQLITE_RO else RSQLite::SQLITE_RW)
o <- contraste_ficha_generica(con, ficha_leer(file.path(a[1],
    "fichas_nivelA.jsonl")))
dp <- utils::read.csv(file.path(a[1], "discrepancias_probables_nivelA.csv"),
    stringsAsFactors = FALSE)
ids_nc <- dp$afirmacion_id[dp$serie_clave == "boe_smi"]
o$estado[o$id %in% ids_nc & o$desacuerdo] <- "no_coincide"
cat("no_coincide:", sum(o$estado %in% "no_coincide"), "| otra_magnitud:",
    sum(o$estado %in% "otra_magnitud"), "\n")
if (modo == "seco") {
    ok <- o[o$estado %in% c("no_coincide", "otra_magnitud"), ]
    cita <- vapply(seq_len(nrow(ok)), function(i) !is.null(
        .puerta_contraste(con, ok$id[i], ok$estado[i],
            "regla:ficha-generica-v1")), NA)
    print(table(ok$estado, puerta_cae = cita))
    print(ok$nota[ok$estado == "no_coincide"][1])
} else {
    dir.create(a[2], FALSE, TRUE)
    w <- ficha_generica_escribir(con, o, file.path(a[2],
        "afirmacion_previa_b.tsv"), estados = c("no_coincide",
        "otra_magnitud"))
    print(table(w$estado))
    cat("caídas en la puerta:", length(attr(w, "puerta")), "\n")
}
