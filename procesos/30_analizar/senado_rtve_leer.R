# Lee las páginas archivadas de RTVE del Senado (29-N) -> CSV de candidatos.
# Salida: data/resultados_prensa/senado_rtve.csv (circ, candidato, partido,
# votos, pct, electo_rtve). Solo lectura de fuentes/RESULTADOS_PRENSA/rtve.
suppressMessages(library(xml2))
fs <- list.files("fuentes/RESULTADOS_PRENSA/rtve", "senado_.*\\.gz$",
    full.names = TRUE)
fs <- fs[!grepl("indice", fs)]
num <- function(x) as.numeric(gsub(",", ".", gsub("[. %]", "", x)))
out <- lapply(fs, function(f) {
    d <- read_html(paste(readLines(gzfile(f), warn = FALSE), collapse = "\n"))
    circ <- sub("^.*senado_(.*)\\.gz$", "\\1", f)
    tit <- xml_text(xml_find_first(d, "//title"))
    r <- xml_find_all(d, "//table[@class='toUpdate']/tbody/tr[th]")
    if (!length(r)) return(NULL)
    th <- xml_find_first(r, "./th")
    x <- trimws(gsub("\\s+", " ", xml_text(th)))
    nom <- xml_attr(th, "title")
    data.frame(circ = circ, titulo = tit, candidato = nom,
        partido = trimws(sub("^.* - ", "", x)),
        id_rtve = xml_attr(th, "id"),
        votos = num(xml_text(xml_find_first(r, "./td[@class='votos']"))),
        pct = num(xml_text(xml_find_first(r,
            "./td[@class='porcentaje']"))) / 10,
        electo_rtve = xml_attr(r, "class") == "escanos",
        stringsAsFactors = FALSE)
})
o <- do.call(rbind, out)
dir.create("data/resultados_prensa", showWarnings = FALSE)
write.csv(o, "data/resultados_prensa/senado_rtve.csv", row.names = FALSE)
print(table(o$circ[o$electo_rtve]))
cat(length(unique(o$circ)), "circs;", sum(o$electo_rtve), "electos;", nrow(o), "filas\n")
