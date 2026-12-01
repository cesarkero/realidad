# Parte web/datos/candidatos.json en web/datos/c/<xx>.json (xx = los dos
# primeros caracteres hexadecimales del id cand_…), para que la ficha mínima
# de HACEN cargue ~20 KB y no 8 MB, y escribe las claves con que listas.qmd
# enlaza cada candidato: c/k_<convocatoria>.json.
# Se lanza a mano tras fuentes_candidatos():
#   Rscript -e 'devtools::load_all(quiet = TRUE); candidatos_partir()'

candidatos_partir <- function(web = "web") {
    d <- jsonlite::read_json(file.path(web, "datos", "candidatos.json"),
                             simplifyVector = FALSE)
    salida <- file.path(web, "datos", "c")
    dir.create(salida, showWarnings = FALSE, recursive = TRUE)
    pers <- d$personas
    ids <- vapply(pers, function(p) p$id, "")
    nn <- vapply(pers, function(p) p$nombre_norm %||% "", "")
    pers <- lapply(pers, function(p) {
        p$nombre_norm <- NULL
        p
    })
    names(pers) <- ids

    # claves para enlazar las listas: convocatoria -> «provincia|cámara|nombre
    # normalizado» -> id; si dos personas comparten clave, se descarta
    cl <- do.call(rbind, lapply(seq_along(pers), function(i) {
        cs <- pers[[i]]$candidaturas
        if (!length(cs)) return(NULL)
        data.frame(
            e = vapply(cs, function(x) x$eleccion, ""),
            k = paste(vapply(cs, function(x) x$provincia, ""),
                      vapply(cs, function(x) x$camara, ""), nn[i], sep = "|"),
            id = ids[i]
        )
    }))
    clave <- paste(cl$e, cl$k, sep = "\r")
    n_ids <- tapply(cl$id, clave, function(x) length(unique(x)))
    cl <- cl[!duplicated(clave) & n_ids[clave] == 1, ]

    escribir <- function(x, f) {
        jsonlite::write_json(x, file.path(salida, f), auto_unbox = TRUE,
                             null = "null", na = "null", digits = NA)
    }
    grupos <- split(pers, substr(ids, 6, 7))
    for (g in names(grupos)) escribir(grupos[[g]], paste0(g, ".json"))
    for (e in unique(cl$e)) {
        m <- cl[cl$e == e, ]
        escribir(as.list(stats::setNames(m$id, m$k)), paste0("k_", e, ".json"))
    }
    message(length(grupos), " archivos, ", length(pers), " personas")
    invisible(length(pers))
}
