# Muestra estratificada de 300 afirmaciones `dato` pendientes (2026-12-13).
# Solo lectura. Estratos: clase de afirmacion_resolucion (+ sin resolución)
# e indicador dentro de cada clase. Semilla fija. Guarda peso = N/n del
# estrato para extrapolar. Uso: Rscript piloto_ficha_fija_muestra.R
con <- DBI::dbConnect(RSQLite::SQLite(), "data/realidad.sqlite",
    flags = RSQLite::SQLITE_RO)
d <- DBI::dbGetQuery(con, paste0("SELECT a.id, r.clase, r.indicador FROM ",
    "afirmacion a LEFT JOIN afirmacion_resolucion r ON r.afirmacion_id=a.id ",
    "WHERE a.tipo='dato' AND a.estado='pendiente'"))
d$clase[is.na(d$clase)] <- "sin_resolucion"
d$indicador[is.na(d$indicador) | d$indicador == ""] <- "(ninguno)"
asig <- c(sin_indicador = 80, falta_contexto = 60, serie_existente = 50,
    fuente_nueva = 15, sin_resolucion = 15)
a <- commandArgs(TRUE)
semilla <- if (length(a)) as.integer(a[1]) else 20261213L
salida <- if (length(a) > 1) a[2] else "data/contraste/piloto_ficha_2026-12-13"
dir.create(salida, FALSE, TRUE)
set.seed(semilla)
o <- lapply(names(asig), function(k) {
    x <- d[d$clase == k, ]
    # reparto proporcional por indicador dentro de la clase, mínimo 1
    p <- table(x$indicador)
    n <- pmax(1, round(asig[[k]] * p / sum(p)))
    s <- do.call(rbind, lapply(seq_along(p), function(j) {
        i <- names(p)[j]
        y <- x[x$indicador == i, ]
        y[sample(nrow(y), min(nrow(y), n[[j]])), ]
    }))

    s
})
m <- do.call(rbind, o)
# peso por estrato (clase, indicador): N estrato / n estrato
N <- table(d$clase, d$indicador)
nn <- table(m$clase, m$indicador)
m$peso <- mapply(function(c, i) N[c, i] / nn[c, i], m$clase, m$indicador)
m <- m[sample(nrow(m)), ]
cat("n =", nrow(m), " suma de pesos =", sum(m$peso), " N =", nrow(d), "\n")
print(table(m$clase))
out <- data.frame(id = m$id, origen_muestra = m$clase,
    indicador_conocido = ifelse(m$indicador == "(ninguno)", "", m$indicador), peso = m$peso)
utils::write.csv(out, file.path(salida, "ids.csv"),
    row.names = FALSE)
