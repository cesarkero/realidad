# programas_vigilar.R — vigilancia de programas electorales nuevos
# (notas/plan_programas.md) Lee modelo/programas/vigilancia.csv;
# para cada partido de acceso «auto» mira su página de partida (robots.txt
# respetado: si prohíbe la ruta, se salta; pausa de 3 s; User-Agent del
# proyecto) y busca enlaces que casen con `patron_enlace`. Los que no estén ya
# en el inventario se añaden a modelo/programas/inventario.csv
# (asistente:claude, sin verificar) y se archivan con programas_archivar() y
# programas_promesas(). «solo_a_mano»: no se toca. Pensada para correr desde el
# diario, nunca en la cola.
#' @export
programas_vigilar <- function(con, csv = "modelo/programas/vigilancia.csv",
    inventario = "modelo/programas/inventario.csv",
    ejecutar = TRUE, pausa = 3) {
    v <- utils::read.csv(csv, colClasses = "character", encoding = "UTF-8")
    inv <- utils::read.csv(inventario, colClasses = "character",
        encoding = "UTF-8")
    nuevos <- list()
    for (i in which(v$acceso == "auto" & nzchar(v$pagina))) {
        r <- v[i, ]
        if (!isTRUE(.robots_url_ok(r$pagina))) {
            message("robots.txt prohíbe o no deja leer ", r$pagina)
            next
        }
        Sys.sleep(pausa)
        h <- tryCatch(httr2::request(r$pagina) |>
            httr2::req_user_agent(.UA_PROYECTO) |> httr2::req_timeout(30) |>
            httr2::req_perform() |> httr2::resp_body_string(),
        error = function(e) { message(r$siglas, ": ", conditionMessage(e))
            "" })
        Sys.sleep(pausa)
        m <- regmatches(h,
            gregexpr(paste0("https?://[^\"' ]*(", r$patron_enlace, ")"), h,
                perl = TRUE))[[1]]
        m <- unique(sub("^(https?://[^\"' ]*?\\.pdf).*$", "\\1", m,
            perl = TRUE))
        m <- m[!m %in% inv$url_oficial]
        for (u in m) nuevos[[length(nuevos) + 1]] <- c(r$legislatura,
            r$fecha_eleccion, r$partido, r$siglas, "Detectado por vigilancia",
            u, "", "PDF", "",
            "oficial", format(Sys.Date()), "Detectado por programas_vigilar().",
            "asistente:claude", "")
    }
    message(sprintf("Vigilancia: %d programas nuevos", length(nuevos)))
    if (!length(nuevos) || !ejecutar) return(invisible(nuevos))
    m <- do.call(rbind, nuevos)
    colnames(m) <- names(inv)
    utils::write.table(m, inventario, append = TRUE, sep = ",",
        col.names = FALSE, row.names = FALSE, qmethod = "double",
        fileEncoding = "UTF-8")
    programas_archivar(con)
    ids <- DBI::dbGetQuery(con,
        paste0("SELECT id FROM programa_electoral WHERE id NOT IN (SELECT ",
            "DISTINCT programa_id FROM programa_promesa)"))$id
    if (length(ids)) programas_promesas(con, ids = ids)
    invisible(nuevos)
}

