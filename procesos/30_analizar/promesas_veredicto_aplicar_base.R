# Pasa a promesa_desenlace el veredicto final por mayoría de 3 de una tanda
# de comprobación por API (salida de promesas_veredicto_final.R). Generaliza
# procesos/99_archivo/promesas_veredicto_psoe_xv_aplicar.R (2026-12-21, fase A:
# XV sin PSOE). Criterio del usuario del 13-12: la ausencia de acto cuenta
# como incumplida (confianza media) y todo suma en el balance, sin verificar.
# Uso: Rscript procesos/30_analizar/promesas_veredicto_aplicar_base.R
#      <veredicto_final.csv> <legislatura> [--si]
# <legislatura> como en iniciativa_legislativa (p. ej. Leg.15, no XV).
# Sin --si solo cuenta lo que cambiaría.
source("procesos/_params.R")
devtools::load_all(ROOT, quiet = TRUE)
a <- commandArgs(TRUE)
si <- "--si" %in% a
a <- setdiff(a, "--si")
stopifnot(length(a) == 2, file.exists(a[1]))
f <- a[1]
leg <- a[2]
x <- utils::read.csv(f,
    stringsAsFactors = FALSE, encoding = "UTF-8")
x <- x[x$veredicto != "sin_mayoria", ]
des <- c(cumplida = "cumplida", parcial = "parcial", incumplida = "incumplida",
    incumplida_ausencia = "incumplida", no_comprobable = "no_medible")
eti <- c(cumplida = "Cumplida", parcial = "Parcial",
    incumplida = "Incumplida", incumplida_ausencia = "Incumplida por ausencia",
    no_comprobable = "No comprobable")
stopifnot(all(x$veredicto %in% names(des)), !anyDuplicated(x$promesa_id))
x$desenlace <- unname(des[x$veredicto])
cuenta <- x$desenlace != "no_medible"

con <- db_conectar(DB_SQLITE)
DBI::dbExecute(con, "PRAGMA busy_timeout = 60000")
q <- function(s, p = NULL) DBI::dbGetQuery(con, s, params = p)

# prueba: título, fecha y enlace según su origen
x$ev_titulo <- x$ev_fecha <- x$ev_url <- NA_character_
boe <- grepl("^BOE-", x$prueba)
if (any(boe)) {
    b <- q(paste0("SELECT identificador, titulo, fecha, url_html FROM ",
        "boe_disposicion WHERE identificador IN (",
        paste(rep("?", sum(boe)), collapse = ","), ")"), as.list(x$prueba[boe]))
    k <- match(x$prueba[boe], b$identificador)
    x$ev_titulo[boe] <- b$titulo[k]
    x$ev_fecha[boe] <- b$fecha[k]
    x$ev_url[boe] <- ifelse(is.na(b$url_html[k]),
        paste0("https://www.boe.es/buscar/doc.php?id=", x$prueba[boe]),
        b$url_html[k])
}
cm <- grepl("^CM:", x$prueba)
if (any(cm)) {
    man <- do.call(rbind, lapply(Sys.glob(
        "fuentes/MONCLOA/referencias/20[0-9][0-9]/manifiesto.csv"), function(f)
        utils::read.csv(f, stringsAsFactors = FALSE)[, c("fecha", "url")]))
    x$ev_fecha[cm] <- sub("^CM:", "", x$prueba[cm])
    x$ev_url[cm] <- man$url[match(x$ev_fecha[cm], man$fecha)]
}
con_ <- grepl("^1[0-9]{2}/", x$prueba)
if (any(con_)) {
    ini <- q(paste0("SELECT num_expediente, objeto, fecha_presentacion, ",
        "legislatura FROM iniciativa_legislativa WHERE legislatura = ? ",
        "AND num_expediente IN (", paste(rep("?", sum(con_)), collapse = ","),
        ")"), c(list(leg), as.list(x$prueba[con_])))
    k <- match(x$prueba[con_], ini$num_expediente)
    x$ev_titulo[con_] <- ini$objeto[k]
    x$ev_fecha[con_] <- ini$fecha_presentacion[k]
    x$ev_url[con_] <- congreso_iniciativa_url(ini$num_expediente[k], leg)
}
# sin título propio: el del «porque» (lo que sigue a los dos puntos)
sin <- nzchar(x$prueba) & is.na(x$ev_titulo)
x$ev_titulo[sin] <- substr(sub("^[^:]*:\\s*", "", x$porque[sin]), 1, 300)

x$motivo_t <- paste0(eti[x$veredicto], ": ", x$porque)
x$expl <- paste0(x$porque, ". Veredicto de regla:promesa-veredicto-v1 sobre ",
    "la cobertura propuesta por modelos (", x$votos, "); confianza ",
    x$confianza, ". Sin verificar.")
x$ev_id <- ifelse(nzchar(x$prueba), x$prueba, NA_character_)

antes <- q(paste0("SELECT promesa_id, desenlace FROM promesa_desenlace ",
    "WHERE promesa_origen = 'programa' AND promesa_id IN (",
    paste(rep("?", nrow(x)), collapse = ","), ")"), as.list(x$promesa_id))
stopifnot(nrow(antes) == nrow(x))
print(table(antes = antes$desenlace[match(x$promesa_id, antes$promesa_id)],
    despues = x$desenlace))
cat("sin título de prueba:", sum(nzchar(x$prueba) & is.na(x$ev_titulo)),
    "· sin enlace:", sum(nzchar(x$prueba) & is.na(x$ev_url)), "\n")
if (!si) quit(save = "no")

ahora <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
n <- 0L
DBI::dbWithTransaction(con, {
    for (i in seq_len(nrow(x))) {
        n <- n + DBI::dbExecute(con, "UPDATE promesa_desenlace SET
            desenlace = ?, motivo = ?, regla = ?,
            cuenta = CASE WHEN ? = 1 THEN 1 ELSE cuenta END,
            cuenta_desenlace = ?, evidencia_id = ?, evidencia_titulo = ?,
            evidencia_fecha = ?, evidencia_url = ?, version_reglas = ?,
            creado_por = ?, creado_en = ?, explicacion = ?
            WHERE promesa_origen = 'programa' AND promesa_id = ?",
            params = list(x$desenlace[i], x$motivo_t[i],
                "regla:promesa-veredicto-v1", as.integer(cuenta[i]),
                as.integer(cuenta[i]), x$ev_id[i], x$ev_titulo[i],
                x$ev_fecha[i], x$ev_url[i], "promesa-veredicto-v1",
                "regla:promesa-veredicto-v1", ahora, x$expl[i],
                x$promesa_id[i]))
    }
    if (n != nrow(x)) stop("filas cambiadas: ", n, " de ", nrow(x))
})
cat("escritas", n, "filas\n")
