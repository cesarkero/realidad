# senado_rtve_marcar.R — Senadores electos provisionales del 29-N
# (regla:senado-prensa-v1, asistente:claude, sin verificar): une la lectura de
# RTVE ya comprobada (senado_rtve_comprobar.R) con las listas proclamadas y
# escribe modelo/listas/senado_2026_prensa.csv (una fila por electo, con su
# ficha `h` si existe). 209 escaños: la LO 2/2026 (BOE-A-2026-14329) da a Formentera senador propio. Uso: Rscript procesos/30_analizar/senado_rtve_marcar.R
suppressMessages(devtools::load_all(".", quiet = TRUE))
o <- read.csv("data/resultados_prensa/senado_rtve_comprobado.csv",
    stringsAsFactors = FALSE)
L <- jsonlite::read_json("web/datos/listas/2026.json", simplifyVector = FALSE)
K <- jsonlite::read_json("web/datos/c/k_2026.json")
limpia <- function(x) .res_norm(gsub("\\(.*?\\)|\\[.*$", "", x))
ok <- o$electo_loreg & o$en_boe & o$part_ok
e <- o[ok, ]
fuente <- read.csv("fuentes/RESULTADOS_PRENSA/registro_fuentes.csv",
    stringsAsFactors = FALSE)
# K (k_2026.json) puede ir por detrás del arreglo de paréntesis del parser:
# se acepta la clave que empieza por el nombre actual y se pasa el id antiguo
# al nuevo (modelo/listas/ids_parentesis_2026.csv)
idp <- read.csv("modelo/listas/ids_parentesis_2026.csv",
    stringsAsFactors = FALSE)
kbus <- function(prov, n) {
    k <- K[[paste(prov, "senado", n, sep = "|")]]
    if (is.null(k)) {
        ks <- names(K)[startsWith(names(K), paste0(prov, "|senado|", n, " "))]
        if (length(ks) == 1) k <- K[[ks]]
    }
    if (!is.null(k) && k %in% idp$id_antes) k <- idp$id_despues[match(k,
        idp$id_antes)]
    k
}
fila <- lapply(seq_len(nrow(e)), function(i) {
    pr <- Filter(function(p) .res_norm(p$p) == e$prov_boe[i], L$provincias)
    stopifnot(length(pr) == 1)
    pr <- pr[[1]]
    for (ca in pr$senado) for (t in ca$t) {
        n <- limpia(t$n)
        if (n == e$nn[i] || startsWith(e$nn[i], paste0(n, " ")))
            return(data.frame(provincia = pr$p, o = t$o, nombre = t$n,
                sigla = ca$s %||% NA_character_, h = t[["p"]] %||% kbus(pr$p, .res_norm(t$n)) %||% NA_character_,
                con_ficha = !is.null(t[["p"]]), stringsAsFactors = FALSE))
    }
    data.frame(provincia = pr$p, o = NA, nombre = NA, sigla = NA, h = NA,
        con_ficha = FALSE)
})
f <- do.call(rbind, fila)
r <- cbind(circunscripcion = e$circ, f, partido_rtve = e$partido,
    votos = e$votos, pct = e$pct, puesto = e$pos, escanos = e$esc,
    margen_rel = e$margen_rel, electo_rtve = e$electo_rtve, nota = e$nota,
    stringsAsFactors = FALSE)
# nombre para el alta: el del BOE sin restos del parser ("[SDP") o, si el
# parser cortó el apodo, el de RTVE sin el apodo
r$nombre_alta <- ifelse(r$nota != "", trimws(gsub("\\s*\\(.*?\\)", "",
    e$candidato)), trimws(sub("\\s*\\[.*$", "", r$nombre)))
r$ajustado <- !is.na(r$margen_rel) & r$margen_rel < .02
# el primero fuera es de otro partido: cambiaría el reparto por partido
mp <- tapply(o$mismo_partido, o$circ, function(x) x[!is.na(x)][1])
r$otro_partido <- r$ajustado & !as.logical(mp[r$circunscripcion])
r$sha256 <- vapply(r$circunscripcion, function(c) fuente$sha256[
    grepl(paste0("senado_", c, "\\.gz$"), fuente$ruta)][1], "")
r$url <- paste0("https://resultados-elecciones.rtve.es/generales/2026/senado/",
    r$circunscripcion, "/")
r$regla <- "regla:senado-prensa-v1"
print(r[is.na(r$o) | is.na(r$h), 1:6]); stopifnot(!anyNA(r$o))
dir.create("modelo/listas", showWarnings = FALSE)
write.csv(r, "modelo/listas/senado_2026_prensa.csv", row.names = FALSE)
cat(nrow(r), "electos;", sum(r$con_ficha), "con ficha;", sum(!r$con_ficha),
    "sin ficha\n")
print(table(r$sigla))
