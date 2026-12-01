# =============================================================================
# programas_reextraer.R — reextraer las promesas de una convocatoria con el
# extractor corregido (plan_programas.md). Cambio mínimo y
# reversible: no regenera ids.
#   · frase igual: no se toca;
#   · frase cambiada que empieza igual (se completó o se limpió): se ACTUALIZA
#   frase y página en la misma fila (mismo id);
#   · frase que ya no sale: se borra con sus filas de tipo, desenlace, señales y
#   voto;
#   · frase nueva: se inserta con tipo (promesa_tipo()) y desenlace «en_plazo»
#   (convocatoria sin votar) como las demás.
# Las filas cambiadas llevan su tipo y su explicación recalculados. Antes de
# escribir guarda un CSV con lo anterior (para deshacer).
# =============================================================================
.pr_ini <- function(f) substr(gsub("[^[:alnum:]]", "", tolower(f)), 1, 35)

#' Reextraer las promesas de una convocatoria (en seco por defecto)
#' @export
programas_reextraer <- function(con, legislatura = "XVI", ejecutar = FALSE,
    copia = NULL) {
    q <- function(sql, ...) DBI::dbGetQuery(con, sql, params = list(...))
    p <-
        q(
            paste0("SELECT p.id, p.siglas, p.fecha_eleccion, f.ruta_archivo ",
                "FROM programa_electoral p JOIN fuente f ON f.id = ",
                "p.fuente_id WHERE p.legislatura = ?"), legislatura)
    reglas <- programa_reglas()
    ahora <- .ahora()
    resumen <- list()
    previo <- list()
    plan <- list()
    for (i in seq_len(nrow(p))) {
        old <-
            q(
                paste0("SELECT id, frase, pagina, medida FROM ",
                    "programa_promesa WHERE programa_id = ?"), p$id[i])
        new <- .programa_extraer(p$ruta_archivo[i], p$fecha_eleccion[i], reglas)
        if (is.null(new)) next
        quitar <- old[!old$frase %in% new$frase, ]
        poner <- new[!new$frase %in% old$frase, ]
        upd <- data.frame(id = character(0), j = integer(0))
        for (r in seq_len(nrow(quitar))) {
            k <- which(.pr_ini(poner$frase) == .pr_ini(quitar$frase[r]) &
                !seq_len(nrow(poner)) %in% upd$j)[1]
            if (!is.na(k)) upd <- rbind(upd,
                data.frame(id = quitar$id[r], j = k))
        }
        borrar <- setdiff(quitar$id, upd$id)
        ins <- setdiff(seq_len(nrow(poner)), upd$j)
        previo[[i]] <- quitar
        plan[[i]] <- list(prog = p$id[i], new = poner, upd = upd,
            borrar = borrar, ins = ins)
        resumen[[i]] <- data.frame(siglas = p$siglas[i], antes = nrow(old),
            despues = nrow(new), actualizar = nrow(upd),
            borrar = length(borrar), insertar = length(ins))
    }
    res <- do.call(rbind, resumen)
    print(res, row.names = FALSE)
    if (!ejecutar) return(invisible(res))
    if (!is.null(copia)) utils::write.csv(do.call(rbind, previo), copia,
        row.names = FALSE, fileEncoding = "UTF-8")
    explic <- function(f)
        sprintf(
            paste0("En plazo: prometía «%s». . [regla:programa-comprobar-v2, ",
                "sin verificar]"), f)
    cuentan <- c("normativa", "institucional", "cuantitativa", "presupuestaria")
    DBI::dbExecute(con, "PRAGMA busy_timeout = 60000")
    .transaccion(con, for (pl in plan) {
        if (is.null(pl)) next
        filas <- list()
        for (r in seq_len(nrow(pl$upd))) {
            f <- pl$new[pl$upd$j[r], ]
            DBI::dbExecute(con,
                paste0("UPDATE programa_promesa SET frase = ?, pagina = ?, ",
                    "medida = ?, objeto_texto = ?, plazo = ?, plazo_literal = ",
                    "? WHERE id = ?"),
                params = list(f$frase, f$pagina, f$medida, f$objeto_texto,
                    f$plazo, f$plazo_literal, pl$upd$id[r]))
            filas[[length(filas) + 1]] <- list(id = pl$upd$id[r],
                frase = f$frase, nuevo = FALSE)
        }
        for (k in pl$ins) {
            f <- pl$new[k, ]
            id <- nuevo_id("ppr")
            DBI::dbExecute(con,
                paste0("INSERT INTO programa_promesa (id, programa_id, ",
                    "pagina, medida, frase, regla, objeto_tipo, objeto_texto, ",
                    "plazo, plazo_literal, estado, version_reglas, creado_en) ",
                    "VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?)"),
                params = list(id, pl$prog, f$pagina, f$medida, f$frase, f$regla,
                    f$objeto_tipo, f$objeto_texto, f$plazo, f$plazo_literal,
                    "pendiente", f$version_reglas, ahora))
            filas[[length(filas) + 1]] <- list(id = id, frase = f$frase,
                nuevo = TRUE)
        }
        for (id in pl$borrar) for (t in c("promesa_tipo", "promesa_desenlace",
            "promesa_senal", "promesa_estado_senales", "programa_voto"))
            if (DBI::dbExistsTable(con, t)) DBI::dbExecute(con,
                sprintf("DELETE FROM %s WHERE promesa_id = ?", t),
                params = list(id))
        for (id in pl$borrar) DBI::dbExecute(con,
            "DELETE FROM programa_promesa WHERE id = ?", params = list(id))
        if (length(filas)) {
            fr <- vapply(filas, function(x) x$frase, "")
            id <- vapply(filas, function(x) x$id, "")
            tp <- promesa_tipo(fr)
            for (r in seq_along(id)) {
                DBI::dbExecute(con,
                    paste0("DELETE FROM promesa_tipo WHERE promesa_origen = ",
                        "'programa' AND promesa_id = ?"), params = list(id[r]))
                DBI::dbExecute(con,
                    paste0("DELETE FROM promesa_desenlace WHERE ",
                        "promesa_origen = 'programa' AND promesa_id = ?"),
                    params = list(id[r]))
                cu <- as.integer(tp$tipo[r] %in% cuentan)
                DBI::dbExecute(con,
                    paste0("INSERT INTO promesa_tipo (promesa_origen, ",
                        "promesa_id, tipo, regla, confianza, meta, ",
                        "motivo_no_medible, cuenta, version_reglas, ",
                        "creado_por, creado_en) VALUES ",
                        "('programa',?,?,?,?,?,?,?,?,?,?)"),
                    params = list(id[r], tp$tipo[r], tp$regla[r],
                        tp$confianza[r], tp$meta[r], tp$motivo_no_medible[r],
                        cu, "promesa-tipo-v1", "regla:promesa-tipo-v1", ahora))
                DBI::dbExecute(con,
                    paste0("INSERT INTO promesa_desenlace (promesa_origen, ",
                        "promesa_id, tipo, desenlace, motivo, regla, cuenta, ",
                        "cuenta_desenlace, version_reglas, creado_por, ",
                        "creado_en, explicacion) VALUES ",
                        "('programa',?,?,'en_plazo','En plazo: . ",
                        "[regla:programa-comprobar-v2, sin ",
                        "verificar]','heredada',?,0,'promesa-desenlace-v1',",
                        "'regla:promesa-desenlace-v1',?,?)"),
                    params = list(id[r], tp$tipo[r], cu, ahora, explic(fr[r])))
            }
        }
    })
    invisible(res)
}

#' Dar tipo (regla:promesa-tipo-v1) y desenlace «en_plazo» a las promesas de una
#' convocatoria sin votar que aún no los tienen
#'
#' Los programas que llegaron después de la carga del 14-11 (Compromís, FO,
#' PSOE, Vox del 29-N) no tenían `promesa_tipo`. Es la misma clasificación local
#' por reglas; el desenlace es el de cualquier promesa de una convocatoria que
#' no ha votado.
#' @export
programas_tipar_faltantes <- function(con, legislatura = "XVI") {
    f <- DBI::dbGetQuery(con,
        paste0(
            "SELECT q.id, q.frase FROM programa_promesa q JOIN ",
            "programa_electoral p ON p.id = q.programa_id
                               WHERE p.legislatura = ? AND NOT EXISTS (SELECT ",
            "1 FROM promesa_tipo t WHERE t.promesa_origen = 'programa' AND ",
            "t.promesa_id = q.id)"), params = list(legislatura))
    if (!nrow(f)) return(invisible(0L))
    tp <- promesa_tipo(f$frase)
    ahora <- .ahora()
    cuentan <- c("normativa", "institucional", "cuantitativa", "presupuestaria")
    DBI::dbExecute(con, "PRAGMA busy_timeout = 60000")
    .transaccion(con, for (r in seq_len(nrow(f))) {
        cu <- as.integer(tp$tipo[r] %in% cuentan)
        DBI::dbExecute(con,
            paste0("INSERT OR IGNORE INTO promesa_tipo (promesa_origen, ",
                "promesa_id, tipo, regla, confianza, meta, motivo_no_medible, ",
                "cuenta, version_reglas, creado_por, creado_en) VALUES ",
                "('programa',?,?,?,?,?,?,?,?,?,?)"),
            params = list(f$id[r], tp$tipo[r], tp$regla[r], tp$confianza[r],
                tp$meta[r], tp$motivo_no_medible[r], cu, "promesa-tipo-v1",
                "regla:promesa-tipo-v1", ahora))
        DBI::dbExecute(con,
            paste0("INSERT OR IGNORE INTO promesa_desenlace (promesa_origen, ",
                "promesa_id, tipo, desenlace, motivo, regla, cuenta, ",
                "cuenta_desenlace, version_reglas, creado_por, creado_en, ",
                "explicacion) VALUES ('programa',?,?,'en_plazo','En plazo: . ",
                "[regla:programa-comprobar-v2, sin ",
                "verificar]','heredada',?,0,'promesa-desenlace-v1',",
                "'regla:promesa-desenlace-v1',?,?)"),
            params = list(f$id[r], tp$tipo[r], cu, ahora,
                sprintf(
                    paste0("En plazo: prometía «%s». . ",
                        "[regla:programa-comprobar-v2, sin verificar]"),
                    f$frase[r])))
    })
    message(sprintf("Tipo y desenlace en plazo para %d promesas de %s", nrow(f),
        legislatura))
    invisible(nrow(f))
}
