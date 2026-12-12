# Ejecución en seco de la etiqueta «medible, sin acto hallado» (sin_acto) y de
# las 4 «cumplida» por nombre de norma (2026-12-12; asistente:claude, sin
# verificar). No escribe en la base ni en web/datos/.
# Salidas: data/promesas/etiquetas_seco_<fecha>.csv (antes y después por
# promesa) y etiquetas_matriz_<fecha>.csv (por legislatura y partido).
# Uso: Rscript procesos/30_analizar/promesas_etiquetas_seco.R [AAAA-MM-DD]
suppressMessages(devtools::load_all(quiet = TRUE))
hoy <- format(Sys.Date())
a <- commandArgs(TRUE)
fecha <- if (length(a)) a[1] else hoy
con <- DBI::dbConnect(RSQLite::SQLite(), "data/realidad.sqlite",
    flags = RSQLite::SQLITE_RO)
gob <- programas_gobiernos(con)
DBI::dbDisconnect(con)
d <- utils::read.csv("data/promesas/desenlace/desenlace.csv",
    stringsAsFactors = FALSE, na.strings = "", encoding = "UTF-8")
d <- d[d$origen == "programa", ]
s <- utils::read.csv("data/promesas/sin_realizar_seco_2026-12-12.csv",
    stringsAsFactors = FALSE, na.strings = "", encoding = "UTF-8")
x <- merge(d[, c("id", "siglas", "legislatura", "desenlace", "motivo_d")],
    s[, c("id", "frase", "estado_nuevo", "norma", "boe_id", "motivo")],
    by = "id", all.x = TRUE)
x$antes <- x$desenlace
x$despues <- x$desenlace
x$regla <- NA_character_
x$por_que <- NA_character_
g <- gob[!is.na(gob$desde), ]
cerrada <- function(l, p) {
    h <- g$hasta[g$legislatura == l & g$siglas == p]
    length(h) > 0 && !is.na(max(h)) && max(h) < hoy
}
gobierno <- x$antes == "no_medible" & !grepl("no gobern|no form", x$motivo_d)
cer <- mapply(cerrada, x$legislatura, x$siglas)
cum <- gobierno & x$estado_nuevo %in% "cumplida"
x$despues[cum] <- "cumplida"
x$regla[cum] <- "regla:promesa-sin-realizar-v1"
x$por_que[cum] <- x$motivo[cum]
for (i in which(gobierno & cer & !cum)) {
    m <- promesa_medible(x$frase[i])
    x$por_que[i] <- m$por_que
    if (m$medible) {
        x$despues[i] <- "sin_acto"
        x$regla[i] <- "regla:promesa-medible-v1"
    }
}
f <- sprintf("data/promesas/etiquetas_seco_%s.csv", fecha)
utils::write.csv(x[, c("id", "siglas", "legislatura", "antes", "despues",
    "regla", "boe_id", "por_que")], f, row.names = FALSE, na = "",
    fileEncoding = "UTF-8")
x$ambito <- ifelse(gobierno, "gobierno", "otras")
est <- c("cumplida", "parcial", "incumplida", "vencida", "en_plazo",
    "sin_acto", "no_medible")
m <- do.call(rbind, lapply(split(x, list(x$legislatura, x$siglas), drop = TRUE),
    function(z) {
        r <- data.frame(legislatura = z$legislatura[1], siglas = z$siglas[1],
            total = nrow(z), no_medible_gobierno_antes = sum(
            z$ambito == "gobierno"))
        for (e in est) r[[paste0("antes_", e)]] <- sum(z$antes == e)
        for (e in est) r[[paste0("despues_", e)]] <- sum(z$despues == e)
        r
    }))
utils::write.csv(m, sprintf("data/promesas/etiquetas_matriz_%s.csv", fecha),
    row.names = FALSE, fileEncoding = "UTF-8")
cat("promesas:", nrow(x), " ficheros:", f, "\n\nAntes y después, todas:\n")
print(rbind(antes = table(factor(x$antes, est)),
    despues = table(factor(x$despues, est))))
cat("\nGobierno no medible:", sum(gobierno), " con legislatura cerrada:",
    sum(gobierno & cer), "\nPor partido (solo gobierno):\n")
print(table(x$siglas[gobierno], factor(x$despues[gobierno], est)))
cat("\nPor legislatura (solo gobierno):\n")
print(table(x$legislatura[gobierno], factor(x$despues[gobierno], est)))
cat("\nGobierno con legislatura abierta (sin cambio):",
    sum(gobierno & !cer), "\n")
