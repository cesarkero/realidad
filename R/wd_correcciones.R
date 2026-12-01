# Correcciones locales de los enlaces de Wikidata (wd_enlace).
# wd_enlace sale del extracto del volcado y una recarga lo revierte; este paso
# se aplica SIEMPRE después de cargarlo. Lista pública:
# modelo/verdad/enlaces_corregidos.csv (qid o ente_id, propiedad, valor_wikidata
# -> valor_correcto, fuente, fecha, autor).
# Idempotente: sustituye valor_wikidata por valor_correcto; si ya está, no hace
# nada.
# Si no hay fila con valor_wikidata, no inventa: solo corrige lo que encuentra
# (o inserta si valor_wikidata va vacío). El autor es asistente:claude: sin
# verificar.

#' Aplicar las correcciones locales de enlaces de Wikidata
#' @param con conexión (escritura)
#' @param csv ruta de la lista de correcciones
#' @return número de filas cambiadas (invisible)
wd_enlaces_corregir <- function(
  con, csv = "modelo/verdad/enlaces_corregidos.csv"
) {
    if (!file.exists(csv)) return(invisible(0L))
    co <- utils::read.csv(
        csv, stringsAsFactors = FALSE, colClasses = "character"
    )
    n <- 0L
    for (k in seq_len(nrow(co))) {
        r <- co[k, ]
        qid <- r$qid
        if (!nzchar(qid) && nzchar(r$ente_id))
            qid <- DBI::dbGetQuery(
                con, "SELECT wikidata_qid FROM ente WHERE id = ?",
                params = list(r$ente_id)
            )$wikidata_qid[1]
        if (is.na(qid) || !nzchar(qid) || !nzchar(r$valor_correcto)) next
        prop <- r$propiedad
        if (nzchar(r$valor_wikidata))
            n <- n + DBI::dbExecute(con,
                paste0(
                    "UPDATE OR REPLACE wd_enlace SET url = ? WHERE qid = ? ",
                    "AND propiedad = ? AND url = ?"
                ),
                params = list(r$valor_correcto, qid, prop, r$valor_wikidata)
            )
        # ya no debe quedar la errónea ni dos del mismo tipo con la antigua
        if (nzchar(r$valor_wikidata))
            DBI::dbExecute(
                con,
                paste0(
                    "DELETE FROM wd_enlace WHERE qid = ? AND propiedad = ? ",
                    "AND url = ?"
                ),
                params = list(qid, prop, r$valor_wikidata)
            )
    }
    if (n) message("Enlaces de Wikidata corregidos a mano: ", n)
    invisible(n)
}
