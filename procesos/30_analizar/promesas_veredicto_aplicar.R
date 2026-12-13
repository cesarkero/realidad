# Veredictos candidatos de las dudas del PSOE XV (2026-12-12): cobertura por
# candidata (api_promesas_cobertura.py) + regla:promesa-veredicto-v1 + estado
# del BOE. NO escribe en la base ni en web/: deja un CSV candidato.
# Uso: Rscript procesos/30_analizar/promesas_veredicto_aplicar.R <dir>
suppressMessages(devtools::load_all(quiet = TRUE))
d <- commandArgs(TRUE)[1]
ref <- read.csv(file.path(d, "referencia.csv"), stringsAsFactors = FALSE)
cand <- jsonlite::read_json(file.path(d, "candidatas.json"))
GR <- c(cumplida = "cumple", parcial = "cumple", incumplida = "incumple",
    incumplida_ausencia = "incumple", no_comprobable = "nc")
leer <- function(m) {
    f <- file.path(d, paste0("cobertura_", m, ".jsonl"))
    if (!file.exists(f)) return(NULL)
    l <- readLines(f)
    j <- lapply(l[nzchar(l)], jsonlite::fromJSON)
    setNames(lapply(j, `[[`, "res"), vapply(j, `[[`, "", "id"))
}
una <- function(id, frase, cob, nc = FALSE) {
    nz <- function(x) if (is.null(x)) "" else x
    p <- do.call(rbind, lapply(cand[[id]], function(c) data.frame(id = c$id,
        ref = nz(c$ref), src = c$src, fecha = nz(c$fecha),
        texto = nz(c$texto),
        estado = if (c$src == "BOE" && !nzchar(nz(c$estado)))
            promesa_estado_boe(c$ref) else nz(c$estado),
        cobertura = NA_character_, stringsAsFactors = FALSE)))
    r <- cob[[id]]
    if (!is.null(r)) {
        p$cobertura <- "afin"
        cc <- r$candidatas
        if (length(cc)) p$cobertura[match(cc$id, p$id)] <- cc$cobertura
    }
    com <- if (nc && !is.null(r) && !isTRUE(r$comprobable)) FALSE else NULL
    v <- promesa_veredicto(frase, p, com)
    v$prueba_ref <- if (nzchar(v$prueba)) p$ref[match(v$prueba, p$id)] else ""
    v$cob_porque <- if (!is.null(r) && nzchar(v$prueba) && length(r$candidatas))
        r$candidatas$porque[match(v$prueba, r$candidatas$id)] else NA
    v
}
aplicar <- function(m, nc = FALSE) {
    cob <- leer(m)
    if (is.null(cob)) return(NULL)
    do.call(rbind, lapply(seq_len(nrow(ref)), function(i) {
        id <- ref$id[i]
        if (is.null(cob[[id]])) return(NULL)
        v <- una(id, ref$frase[i], cob, nc)
        data.frame(promesa_id = id, veredicto = if (is.na(v$veredicto))
            "falta_cobertura" else if (grepl("^ausencia", v$motivo))
            "incumplida_ausencia" else v$veredicto,
            motivo = v$motivo, porque = v$porque, prueba = v$prueba_ref,
            confianza = v$confianza, autoria = paste0(
            "regla:promesa-veredicto-v1 + cobertura asistente:claude (", m,
            "), sin verificar"), stringsAsFactors = FALSE)
    }))
}
alfa <- function(a, b) { # Krippendorff nominal, 2 codificadores
    v <- c(a, b)
    n <- length(v)
    do <- mean(a != b)
    tt <- table(v)
    de <- (n^2 - sum(tt^2)) / (n * (n - 1))
    1 - do / de
}
for (nc in c(FALSE, TRUE)) {
    suf <- if (nc) "_nc_modelo" else ""
    cat("\n=== comprobable decidido", if (nc) "por el modelo" else
        "solo por reglas locales", "===\n")
    h <- aplicar("haiku", nc)
    s <- aplicar("sonnet", nc)
    n_sin <- sum(!ref$id %in% h$promesa_id)
    cat("Haiku:", nrow(h), "de", nrow(ref), "con cobertura;", n_sin,
        "sin respuesta (falta_cobertura)\n")
    utils::write.csv(h, file.path(d, paste0("veredicto_candidato_haiku", suf, ".csv")),
        row.names = FALSE, fileEncoding = "UTF-8")
    cat("\nDistribucion (Haiku+regla):\n")
    print(table(h$veredicto))
    cat("\nSegun la base actual, esas promesas:\n")
    print(table(ref$veredicto_ref[ref$id %in% h$promesa_id]))
    print(table(base = ref$veredicto_ref[match(h$promesa_id, ref$id)],
        nuevo = h$veredicto))
    if (!is.null(s)) {
        write.csv(s, file.path(d, paste0("veredicto_candidato_sonnet", suf, ".csv")),
            row.names = FALSE, fileEncoding = "UTF-8")
        k <- intersect(h$promesa_id, s$promesa_id)
        a <- h$veredicto[match(k, h$promesa_id)]
        b <- s$veredicto[match(k, s$promesa_id)]
        ga <- GR[ifelse(a == "falta_cobertura", NA, a)]
        gb <- GR[ifelse(b == "falta_cobertura", NA, b)]
        cat(sprintf("\nHaiku vs Sonnet en %d: exacto %.1f %%, agrupado %.1f %%, ",
            length(k), 100 * mean(a == b), 100 * mean(ga == gb, na.rm = TRUE)),
            sprintf("alfa nominal (5 clases) %.3f, (3 grupos) %.3f\n",
            alfa(a, b), alfa(ga[!is.na(ga) & !is.na(gb)],
            gb[!is.na(ga) & !is.na(gb)])))
        print(table(haiku = a, sonnet = b))
    }

}
