# Resumen ponderado del piloto «ficha fija» (muestras A y B). Solo lectura.
# Uso: Rscript piloto_ficha_fija_resumen.R
A <- "data/contraste/piloto_ficha_2026-12-13/"
B <- "data/contraste/piloto_ficha_2026-12-13_b/"
f <- function(d) {
    ids <- utils::read.csv(paste0(d, "ids.csv"))
    r <- utils::read.csv(paste0(d, "resolutor_v2.csv"))
    t <- utils::read.csv(paste0(d, "triaje.csv"))
    x <- merge(merge(ids, r, by = "id"), t[, c("id", "causa")], by = "id")
    x$peso <- x$peso * sum(ids$peso) / sum(x$peso)  # muestra parcial: reescala
    x$peso <- x$peso * 127704 / sum(x$peso)
    x
}
for (d in c(A, B)) {
    x <- f(d)
    cat("\n==", d, "n =", nrow(x), "\n")
    tc <- x$causa; tc[tc == ""] <- "comprobable"
    w <- tapply(x$peso, tc, sum)
    print(data.frame(n = as.integer(table(tc)), pct = round(100 * w / sum(x$peso), 1)))
    cat("resueltas:", sum(!is.na(x$estado)), " ponderado:",
        round(sum(x$peso[!is.na(x$estado)])), "\n")
    cat("desacuerdo bloqueado:", sum(x$desacuerdo), "\n")
    cat("con indicador con serie cargada (no 'sin serie cargada'/otro/ficha):",
        sum(!grepl("sin serie cargada|«otro»|ficha|marca", x$bloqueo) |
            !is.na(x$estado)), "\n")
}
