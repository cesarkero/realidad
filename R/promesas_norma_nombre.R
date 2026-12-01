# =============================================================================
# promesas_norma_nombre.R — promesas de aprobar una ley con nombre propio
# (regla:promesa-norma-nombre-v1)
#
# Recall de «no medible»: las normativas «sin
# nombre reconocible»
# eran en su mayoría leyes con nombre (Estatuto de la víctima, Ley de
# transparencia…). El
# emparejamiento por contenido (embeddings e5 sobre títulos del BOE:
# procesos/99_archivo/py/promesas_normativa_emb.py)
# no pasó el umbral del 80 %; este es el camino de precisión: alias → norma del
# BOE (lista pública
# modelo/promesas/normas_aprobar.csv, revisada a mano contra el título del BOE).
# Fecha de la norma
# dentro del periodo de gobierno: cumplida; después: vencida (norma tardía);
# antes: no se evalúa.
# Solo verbos de «aprobar» (no reformar, derogar, aplicar…). El contenido de la
# norma no se compara
# con la promesa: casa el nombre. Sin verificar.
# =============================================================================

#' Promesas de aprobar una ley con nombre propio frente al BOE
#' @export
promesas_desenlace_norma_nombre <- function(con, hoy = format(Sys.Date()),
        gob = programas_gobiernos(con)) {
    regla <- "regla:promesa-norma-nombre-v1"
    nr <- utils::read.csv("modelo/promesas/normas_aprobar.csv",
        stringsAsFactors = FALSE, encoding = "UTF-8")
    ids <- unique(unlist(strsplit(nr$boe_id, ";")))
    b <- DBI::dbGetQuery(con,
        sprintf(paste0("SELECT identificador, fecha, titulo, url_html FROM ",
            "boe_disposicion WHERE identificador IN (%s)"),
            paste0("'", ids, "'", collapse = ",")))
    p <- DBI::dbGetQuery(con, "SELECT q.id, q.frase, e.legislatura, e.siglas
        FROM promesa_tipo t
        JOIN programa_promesa q ON q.id = t.promesa_id AND t.promesa_origen =
            'programa'
        JOIN programa_electoral e ON e.id = q.programa_id
        WHERE t.tipo = 'normativa'")
    mal <-
        paste0("(?i)\\b(derog\\w*|derrog\\w*|reform\\w*|modific\\w*|",
                "actualiz\\w*|reorden\\w*|refund\\w*|desarroll\\w*|cumpl\\w*|",
                "aplic\\w*|financ\\w*|dotar\\w*|refuerz\\w*|reforz\\w*|",
                "mantendr\\w*|ampli\\w*|mejor\\w*|sustitu\\w*|revis\\w*)\\b")
    bien <-
        paste0("(?i)\\b(aprobar\\w*|aprobaremos|aprobaci[oó]n|elaborar\\w*|",
                "presentar\\w*|crear\\w*|crearemos|promulgar\\w*|impulsar\\w*|",
                "regular\\w*|regularemos|nueva|una\\s+ley|aprovar\\w*|",
                "legislar\\w*)\\b")
    out <- list()
    for (i in seq_len(nrow(p))) {
        f <- gsub("[[:space:]]+", " ", p$frase[i])
        if (!grepl(bien, f, perl = TRUE) || grepl(mal, f, perl = TRUE)) next
        k <- which(vapply(nr$alias, function(a)
            grepl(paste0("(*UCP)(?i)", a), f, perl = TRUE), TRUE))
        if (length(k) != 1) next
        g <- gob[gob$legislatura == p$legislatura[i] & gob$siglas ==
            p$siglas[i] & !is.na(gob$desde), ]
        if (!nrow(g)) next
        desde <- min(g$desde)
        hasta <- max(g$hasta)
        abierto <- is.na(hasta) || hasta >= hoy
        if (is.na(hasta)) hasta <- hoy
        bb <- b[b$identificador %in% strsplit(nr$boe_id[k], ";")[[1]], ]
        if (!nrow(bb)) next
        dentro <- bb[bb$fecha >= desde & bb$fecha <= hasta, ]
        if (nrow(dentro)) {
            d <- "cumplida"
            e <- dentro[1, ]
            m <-
                sprintf(paste0("%s · «%s»: publicada en el BOE el %s, dentro ",
                    "del periodo de gobierno (%s a %s). Casa el nombre de la ",
                    "ley; ",
                    "no se compara su contenido con la promesa"), regla,
                    nr$nombre[k], e$fecha, desde, if (abierto) "hoy" else hasta)
        } else if (any(bb$fecha > hasta)) {
            d <- "vencida"
            e <- bb[bb$fecha > hasta, ][1, ]
            m <-
                sprintf(paste0("%s · «%s» se publicó el %s, después del ",
                    "periodo de gobierno (%s a %s): norma tardía"), regla,
                    nr$nombre[k], e$fecha, desde, hasta)
        } else next
        out[[length(out) + 1]] <- data.frame(id = p$id[i], tipo = "normativa",
            regla = regla, desenlace = d, motivo = m, ev_id = e$identificador,
            ev_titulo = e$titulo,
            ev_fecha = e$fecha, ev_url = e$url_html, stringsAsFactors = FALSE)
    }
    do.call(rbind, out)
}
