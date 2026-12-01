# regla:hecho-sin-fuente-v1. Fila mínima de
# `contraste_cifra` para los hechos (tipo `hecho`, sin cifra) que siguen
# pendientes: no inventa veredicto, deja dicho por qué no hay y qué fuente
# serviría. Categorías en modelo/contraste/hechos_sin_fuente.csv (primera que
# casa). No toca `afirmacion.estado`: el hecho sigue «pendiente» y la vigilancia
# semanal lo reintenta.
#' @export
hechos_sin_fuente <- function(con, seco = FALSE,
                              autor = "regla:hecho-sin-fuente-v1",
                              ruta = file.path(.raiz(),
                                               paste0("modelo/contraste/hechos",
                                                      "_sin_fuente.csv"))) {
    DBI::dbExecute(con, "PRAGMA busy_timeout=300000")
    r <- utils::read.csv(ruta, encoding = "UTF-8", stringsAsFactors = FALSE)
    # se rehacen con las reglas vigentes
    if (!seco) DBI::dbExecute(con,
                              "DELETE FROM contraste_cifra WHERE autor = ?",
                              params = list(autor))
    h <- DBI::dbGetQuery(con, "SELECT a.id, a.literal
        FROM afirmacion a
        WHERE a.tipo = 'hecho' AND a.estado = 'pendiente' AND NOT EXISTS
            (SELECT 1 FROM contraste_cifra c WHERE c.afirmacion_id = a.id)")
    h <- h[!duplicated(h$id), ]
    cat_ <- vapply(h$literal,
                   function(x) r$categoria[which(vapply(r$patron,
                   function(p) grepl(p, x, perl = TRUE, ignore.case = TRUE),
                   TRUE))[1]], "")
    if (!seco) for (i in seq_len(nrow(h)))
        contraste_cifra_escribir(con, h$id[i],
                                 list(list(cifra_dicha = "(hecho sin cifra)",
                                           veredicto = "sin_dato",
                                           seguridad = "baja",
            porque = r$porque[r$categoria == cat_[i]])), autor = autor)
    table(cat_)
}
