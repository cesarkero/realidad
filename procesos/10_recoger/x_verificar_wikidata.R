# Verifica canales de X «pendiente» con ente contra el P2002 del extracto local
# de Wikidata (regla:fuentes-redes-v1). Sin red. Coincidencia sin distinguir
# mayúsculas, solo con P2002 sin fecha de fin y sin rango «deprecated».
#   Rscript procesos/10_recoger/x_verificar_wikidata.R          (en seco)
#   Rscript procesos/10_recoger/x_verificar_wikidata.R --real   (escribe)
suppressMessages(devtools::load_all(here::here(), quiet = TRUE))
source(here::here("procesos", "_params.R"))
real <- "--real" %in% commandArgs(TRUE)
ruta <- here::here("fuentes/WIKIDATA/extracto/ficha.tsv.gz")
lin <- system2("sh", c("-c", shQuote(sprintf(
    "zcat %s | LC_ALL=C grep -E '^Q[0-9]+\tP2002\t'", shQuote(ruta)))),
    stdout = TRUE)
w <- utils::read.delim(text = lin, header = FALSE, quote = "",
    colClasses = "character", na.strings = character(0),
    col.names = c("qid", "prop", "st", "valor", "desde", "hasta", "refs",
                  "rango"), fill = TRUE)
w <- w[w$hasta == "" & w$rango != "deprecated" & nzchar(w$valor), ]
w$cuenta <- tolower(sub("^@", "", trimws(w$valor)))
con <- db_conectar(DB_SQLITE)
on.exit(DBI::dbDisconnect(con))
DBI::dbExecute(con, "PRAGMA busy_timeout = 300000")
c <- DBI::dbGetQuery(con, "SELECT c.id, c.url, c.estado, c.notas, e.wikidata_qid
    qid FROM canal c JOIN ente e ON e.id = c.ente_id
    WHERE c.plataforma = 'x' AND c.estado = 'pendiente' AND
        e.wikidata_qid IS NOT NULL")
c$usuario <- tolower(sub("[/?].*$", "",
                         sub("^.*(x|twitter)\\.com/", "", c$url)))
# «x» es la cuenta de la propia red (error de Wikidata en alguna ficha): no vale
reservado <- nchar(c$usuario) < 3 | c$usuario %in% c("x", "twitter", "i")
c$ok <- paste(c$qid, c$usuario) %in% paste(w$qid, w$cuenta) & !reservado
c$motivo <- ifelse(c$ok, "", ifelse(reservado,
    "cuenta errónea: usuario reservado de la red (Wikidata P2002 incorrecto)",
    ifelse(c$qid %in% w$qid,
    "P2002 de Wikidata distinto del usuario del canal",
    "Wikidata no da P2002 para el ente")))
message(sprintf("X pendientes con ente y QID: %d; coinciden con P2002: %d",
                nrow(c), sum(c$ok)))
print(table(c$motivo[!c$ok]))
if (real) {
    d <- here::here("procesos/90_mantener/_copias/2026-12-01_x_cargos")
    utils::write.csv(DBI::dbGetQuery(con, "SELECT * FROM canal WHERE
        plataforma = 'x' AND estado = 'pendiente'"),
        file.path(d, "canal_x_pendiente_antes.csv"), row.names = FALSE)
    ahora <- .ahora()
    .transaccion(con, {
        for (k in which(c$ok)) DBI::dbExecute(con, "UPDATE canal SET
            estado = 'activo', propio = 1, comprobado_via = 'wikidata:P2002',
            sincronizado_en = ? WHERE id = ?", params = list(ahora, c$id[k]))
        for (k in which(!c$ok)) DBI::dbExecute(con, "UPDATE canal SET notas =
            ? WHERE id = ? AND COALESCE(notas, '') NOT LIKE '%regla:fuentes-redes-v1%'",
            params = list(paste0(c$notas[k] %||% "",
                " [regla:fuentes-redes-v1: ", c$motivo[k], "]"), c$id[k]))
    })
    message("escrito")
}
