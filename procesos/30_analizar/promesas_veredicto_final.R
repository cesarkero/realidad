# Veredicto final por mayoria de 3 (Haiku, Sonnet, Opus si hay discrepancia)
# (2026-12-13): cobertura por modelo (asistente:claude, sin verificar) +
# regla:promesa-veredicto-v1 + estado BOE. NO escribe en la base ni en web/.
# Uso: Rscript procesos/30_analizar/promesas_veredicto_final.R <dir> <salida>
suppressMessages(devtools::load_all(quiet = TRUE))
a <- commandArgs(TRUE)
d <- a[1]
ref <- read.csv(file.path(d, "referencia.csv"), stringsAsFactors = FALSE)
cand <- jsonlite::read_json(file.path(d, "candidatas.json"))
nz <- function(x) if (is.null(x)) "" else x
cob <- function(m) {
    f <- file.path(d, paste0("cobertura_", m, ".jsonl"))
    if (!file.exists(f)) return(list())
    j <- lapply(readLines(f)[nzchar(readLines(f))], jsonlite::fromJSON)
    setNames(lapply(j, `[[`, "res"), vapply(j, `[[`, "", "id"))
}
vere <- function(id, r) {
    p <- do.call(rbind, lapply(cand[[id]], function(c) data.frame(id = c$id,
        ref = nz(c$ref), src = c$src, fecha = nz(c$fecha),
        texto = nz(c$texto), estado = if (c$src == "BOE" &&
        !nzchar(nz(c$estado))) promesa_estado_boe(c$ref) else nz(c$estado),
        cobertura = "afin", stringsAsFactors = FALSE)))
    if (length(r$candidatas))
        p$cobertura[match(r$candidatas$id, p$id)] <- r$candidatas$cobertura
    v <- promesa_veredicto(ref$frase[match(id, ref$id)], p)
    if (grepl("^ausencia", v$motivo)) v$veredicto <- "incumplida_ausencia"
    v$prueba_ref <- if (nzchar(v$prueba)) p$ref[match(v$prueba, p$id)] else ""
    v
}
M <- lapply(c(haiku = "haiku", sonnet = "sonnet", opus = "opus"), cob)
out <- do.call(rbind, lapply(ref$id, function(id) {
    v <- lapply(M[1:2], function(m) if (is.null(m[[id]])) NULL else
        vere(id, m[[id]]))
    vv <- vapply(v, function(x) if (is.null(x)) NA_character_ else
        x$veredicto, "")
    if (!is.null(M$opus[[id]]) && !is.na(vv[1]) && !is.na(vv[2]) &&
        vv[1] != vv[2]) v$opus <- vere(id, M$opus[[id]])
    vs <- vapply(v, function(x) if (is.null(x)) NA_character_ else
        x$veredicto, "")
    vs <- vs[!is.na(vs)]
    t <- sort(table(vs), decreasing = TRUE)
    fin <- if (!length(t)) "sin_cobertura" else if (t[[1]] >= 2 ||
        length(vs) == 1) names(t)[1] else "sin_mayoria"
    x <- v[[names(vs)[match(fin, vs)]]]
    if (is.null(x)) x <- list(motivo = "", porque = "", prueba_ref = "",
        confianza = "")
    data.frame(promesa_id = id, veredicto = fin, motivo = x$motivo,
        porque = x$porque, prueba = x$prueba_ref, confianza = x$confianza,
        votos = paste(sprintf("%s=%s", names(vs), vs), collapse = "; "),
        autoria = paste0("regla:promesa-veredicto-v1 + cobertura ",
        "asistente:claude (", paste(names(vs), collapse = "+"),
        "), sin verificar"), stringsAsFactors = FALSE)
}))
write.csv(out, a[2], row.names = FALSE, fileEncoding = "UTF-8")
print(table(out$veredicto))
