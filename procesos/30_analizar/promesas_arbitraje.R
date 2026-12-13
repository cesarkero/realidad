# Arbitraje de Opus sobre las discrepancias Haiku-Sonnet (2026-12-12).
# Opus solo da cobertura; el veredicto lo pone regla:promesa-veredicto-v1.
# Final = mayoria de 3 (donde Haiku y Sonnet coinciden, ese valor).
# Uso: Rscript procesos/30_analizar/promesas_arbitraje.R <dir>
suppressMessages(devtools::load_all(quiet = TRUE))
d <- commandArgs(TRUE)[1]
ref <- read.csv(file.path(d, "referencia.csv"), stringsAsFactors = FALSE)
cand <- jsonlite::read_json(file.path(d, "candidatas.json"))
rd <- function(f) read.csv(file.path(d, f), stringsAsFactors = FALSE)
h <- rd("veredicto_candidato_haiku.csv")
s <- rd("veredicto_candidato_sonnet.csv")
l <- readLines(file.path(d, "cobertura_opus.jsonl"))
j <- lapply(l[nzchar(l)], jsonlite::fromJSON)
cob <- setNames(lapply(j, `[[`, "res"), vapply(j, `[[`, "", "id"))
nz <- function(x) if (is.null(x)) "" else x
ver <- function(id) {
    p <- do.call(rbind, lapply(cand[[id]], function(c) data.frame(id = c$id,
        ref = nz(c$ref), src = c$src, fecha = nz(c$fecha),
        texto = nz(c$texto), estado = if (c$src == "BOE" &&
        !nzchar(nz(c$estado))) promesa_estado_boe(c$ref) else nz(c$estado),
        cobertura = "afin", stringsAsFactors = FALSE)))
    cc <- cob[[id]]$candidatas
    if (length(cc)) p$cobertura[match(cc$id, p$id)] <- cc$cobertura
    v <- promesa_veredicto(ref$frase[match(id, ref$id)], p)
    if (grepl("^ausencia", v$motivo)) "incumplida_ausencia" else v$veredicto
}
alfa <- function(a, b) {
    v <- c(a, b)
    n <- length(v)
    tt <- table(v)
    1 - mean(a != b) / ((n^2 - sum(tt^2)) / (n * (n - 1)))
}
k <- s$promesa_id
H <- h$veredicto[match(k, h$promesa_id)]
S <- s$veredicto
O <- rep(NA_character_, length(k))
dis <- H != S
O[dis] <- vapply(k[dis], ver, "")
con <- ifelse(!dis, "acuerdo H=S", ifelse(O == H, "Opus=Haiku",
    ifelse(O == S, "Opus=Sonnet", "ninguno")))
fin <- ifelse(!dis, H, ifelse(O == H | O == S, O, "sin_mayoria"))
out <- data.frame(promesa_id = k, haiku = H, sonnet = S, opus = O,
    coincide = con, tipo = ifelse(dis, paste(pmin(H, S), pmax(H, S),
    sep = " / "), ""), final = fin, stringsAsFactors = FALSE)
write.csv(out, file.path(d, "arbitraje.csv"), row.names = FALSE,
    fileEncoding = "UTF-8")
cat("Discrepancias:", sum(dis), "\n")
print(table(con[dis]))
print(table(tipo = out$tipo[dis], coincide = con[dis]))
cat("\nFinal (mayoria de 3):\n")
print(table(fin))
GR <- c(cumplida = "cumple", parcial = "cumple", incumplida = "incumple",
    incumplida_ausencia = "incumple", no_comprobable = "nc")
ok <- fin != "sin_mayoria"
cat(sprintf("\nFinal vs Haiku (n=%d): exacto %.1f %%, alfa %.3f; ", sum(ok),
    100 * mean(fin[ok] == H[ok]), alfa(fin[ok], H[ok])))
cat(sprintf("agrupado %.1f %%, alfa %.3f\n", 100 * mean(GR[fin[ok]] ==
    GR[H[ok]]), alfa(GR[fin[ok]], GR[H[ok]])))
cat(sprintf("Final vs Sonnet: exacto %.1f %%, alfa %.3f\n",
    100 * mean(fin[ok] == S[ok]), alfa(fin[ok], S[ok])))
