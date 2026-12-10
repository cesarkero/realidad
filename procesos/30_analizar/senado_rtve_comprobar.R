# Comprobaciones de los senadores electos del 29-N leídos de RTVE
# (regla:senado-prensa-v1, asistente:claude, sin verificar): asignación por
# LOREG, comparación con los marcados por RTVE, nombre y partido frente a las
# candidaturas proclamadas del BOE y margen del último escaño.
# Entrada: data/resultados_prensa/senado_rtve.csv (senado_rtve_leer.R) y
# fuentes/VINCULOS/BOE/candidaturas_2026.rds. Salida: ..._comprobado.csv
suppressMessages(devtools::load_all(".", quiet = TRUE))
o <- read.csv("data/resultados_prensa/senado_rtve.csv",
    stringsAsFactors = FALSE)
b <- readRDS("fuentes/VINCULOS/BOE/candidaturas_2026.rds")
b <- b[b$camara == "SENADO" & !b$suplente, ]
b$provincia <- .res_norm(sub("^JUNTA ELECTORAL DE ", "", b$junta))
# quita apodos "(Txitxo)" y el resto "[SDP" que el parser del BOE deja
limpia <- function(x) .res_norm(gsub("\\(.*?\\)|\\[.*$", "", x))
b$nn <- limpia(b$nombre)
# escaños por circunscripción (LOREG art. 162 y 69): 4, 3 islas mayores,
# 2 Ceuta/Melilla, 1 resto de islas
esc <- function(c) ifelse(c %in% c("ceuta", "melilla"), 2L,
    ifelse(c %in% c("gran-canaria", "mallorca", "tenerife"), 3L,
    ifelse(c %in% c("menorca", "eivissa-ibiza", "formentera", "fuerteventura",
        "lanzarote", "la-gomera", "el-hierro", "la-palma"), 1L, 4L)))
prov <- function(c) switch(c,
    "mallorca" = , "menorca" = , "eivissa-ibiza" = , "formentera" =
        "illes balears",
    "gran-canaria" = , "fuerteventura" = , "lanzarote" = "las palmas",
    "tenerife" = , "la-gomera" = , "el-hierro" = , "la-palma" =
        "santa cruz de tenerife",
    "alicante-alacant" = "alicante", "castellon-castello" = "castellon",
    "valencia-valencia" = "valencia", "araba-alava" = "alava",
    "asturias" = "asturias", .res_norm(gsub("-", " ", c)))
o$esc <- esc(o$circ)
o$prov_boe <- vapply(o$circ, prov, "")
o <- o[order(o$circ, -o$votos), ]
o$pos <- ave(o$votos, o$circ, FUN = function(v) rank(-v, ties.method = "min"))
o$electo_loreg <- o$pos <= o$esc
o$coincide_rtve <- o$electo_loreg == o$electo_rtve
# (a) nombre y circunscripción en el BOE
o$nn <- limpia(o$candidato)
tok <- function(x) setdiff(strsplit(.res_norm(x), " ")[[1]], c("de", "la",
    "el", "por", "al", "en", "y", "i", "a"))
o$nota <- ""; o$en_boe <- NA; o$partido_boe <- NA_character_; o$part_ok <- NA
for (i in seq_len(nrow(o))) {
    k <- b[which(b$nn == o$nn[i] & b$provincia == o$prov_boe[i]), ]
    # el parser del BOE corta algunos nombres con apodo ("Juan Carlos"):
    # se acepta que el nombre del BOE sea prefijo (2+ palabras) del de RTVE
    o$nota[i] <- ""
    if (!nrow(k)) {
        k <- b[which(b$provincia == o$prov_boe[i] & !is.na(b$nn) &
            lengths(strsplit(b$nn, " ")) >= 2 &
            startsWith(o$nn[i], paste0(b$nn, " "))), ]
        if (nrow(k)) o$nota[i] <- "nombre del BOE cortado (apodo)"
    }
    o$en_boe[i] <- nrow(k) >= 1
    if (nrow(k) >= 1) {
        o$partido_boe[i] <- k$candidatura[1]
        t1 <- tok(o$partido[i]); t2 <- tok(k$candidatura[1])
        o$part_ok[i] <- length(intersect(t1, t2)) > 0
    }
}
# (d) margen del último electo frente al primero fuera
o$margen <- NA_real_
for (c in unique(o$circ)) {
    z <- o[o$circ == c, ]; z <- z[order(-z$votos), ]; n <- z$esc[1]
    if (nrow(z) > n) {
        m <- z$votos[n] - z$votos[n + 1]
        o$margen[o$circ == c & o$pos == n] <- m
        o$margen[o$circ == c & o$pos == n + 1] <- m
    }
}
o$margen_rel <- ifelse(is.na(o$margen), NA, round(o$margen / o$votos, 4))
write.csv(o, "data/resultados_prensa/senado_rtve_comprobado.csv",
    row.names = FALSE)
cat("electos LOREG:", sum(o$electo_loreg), " RTVE:", sum(o$electo_rtve),
    " coinciden:", sum(o$coincide_rtve), "de", nrow(o), "\n")
cat("sin coincidencia:\n"); print(o[!o$coincide_rtve, c("circ", "candidato", "votos", "pos", "electo_rtve")])
cat("(a) electos no en BOE:\n"); print(o[o$electo_loreg & !o$en_boe, c("circ", "candidato", "partido")])
cat("(a) partido distinto (sin elegir y elegidos):\n")
print(o[which(!o$part_ok), c("circ", "candidato", "partido", "partido_boe", "electo_loreg")])
cat("(d) margen entre el ultimo electo y el primero fuera < 2 %:\n")
o$mismo_partido <- NA
for (c in unique(o$circ)) {
    z <- o[o$circ == c, ]; n <- z$esc[1]
    if (nrow(z) > n) o$mismo_partido[o$circ == c & o$pos == n] <-
        z$partido[z$pos == n] == z$partido[z$pos == n + 1]
}
x <- o[which(o$margen_rel < .02 & o$pos == o$esc), ]
cat("de partido distinto (cambia el reparto por partido):\n")
print(x[which(!x$mismo_partido), c("circ", "candidato", "partido", "votos", "margen", "margen_rel")])
cat("mismo partido (solo cambia quién):", sum(x$mismo_partido), "\n")
write.csv(o, "data/resultados_prensa/senado_rtve_comprobado.csv",
    row.names = FALSE)
