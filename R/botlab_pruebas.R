# =============================================================================
# botlab_pruebas.R — Paquete de pruebas de un perfil con mensajes graves
# (SOCIAL-LAB)
#
# Lanzador: procesos/90_mantener/botlab_pruebas.R.
# =============================================================================

#' Paquete de pruebas de un perfil con mensajes graves
#'
#' Copia, sin tocarlos, los JSON brutos de la API de YouTube que contienen
#' los mensajes del autor, comprueba su sha256 contra el registrado en la
#' base y escribe un manifiesto con cada mensaje (id, vídeo, enlace, fecha,
#' texto literal) y la huella de cada archivo. Es de uso interno: no se
#' publica en la web (contiene datos personales de terceros). Si un mensaje
#' desaparece de YouTube, aquí queda la copia original.
#' @param db base (solo lectura)
#' @param autor autor tal como sale en `yt_comentario.autor_nombre`
#'   («@nombre»)
#' @param dest carpeta de destino
#' @return invisible: el manifiesto (lista)
#' @export
botlab_pruebas <- function(db, autor, dest) {
    con <- db_conectar(db, solo_lectura = TRUE)
    on.exit(DBI::dbDisconnect(con))
    cols <- c("id", "video_id", "padre_id", "autor_yt", "autor_nombre",
              "texto", "publicado_en", "editado_en", "visto_primero",
              "visto_ultimo", "desaparecido_en", "ruta_json", "sha256_json")
    f <- DBI::dbGetQuery(con, paste0(
        "SELECT ", paste(cols, collapse = ", "), " FROM yt_comentario ",
        "WHERE autor_nombre = ? ORDER BY publicado_en"
    ), params = list(autor))
    dir.create(file.path(dest, "brutos"), recursive = TRUE,
               showWarnings = FALSE)
    archivos <- list()
    for (i in seq_len(nrow(f))) {
        r <- f$ruta_json[i]
        if (is.na(r) || !is.null(archivos[[r]])) next
        d <- file.path(dest, "brutos", basename(r))
        if (!file.exists(d)) file.copy(r, d, copy.date = TRUE)
        h <- .sha256_archivo(d)
        archivos[[r]] <- list(archivo = basename(d), sha256 = h,
                              coincide_con_la_base = identical(
                                  h, f$sha256_json[i]
                              ))
    }
    mensajes <- lapply(seq_len(nrow(f)), function(i) {
        m <- lapply(cols[seq_len(11)], function(k) {
            v <- f[[k]][i]
            if (is.na(v)) NULL else v
        })
        names(m) <- cols[seq_len(11)]
        r <- f$ruta_json[i]
        c(m, list(
            url = sprintf("https://www.youtube.com/watch?v=%s&lc=%s",
                          f$video_id[i], f$id[i]),
            archivo_bruto = if (is.na(r)) NULL else archivos[[r]]$archivo
        ))
    })
    ahora <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
    ahora <- sub("([0-9]{2})([0-9]{2})$", "\\1:\\2", ahora)
    man <- list(
        autor = autor, autor_yt = if (nrow(f)) f$autor_yt[1] else NULL,
        generado = ahora,
        nota = paste0("Copia interna de respaldo, no publicar: contiene ",
                      "datos personales de terceros."),
        archivos = unname(archivos), mensajes = mensajes
    )
    fm <- file.path(dest, "manifiesto.json")
    .escribir_lineas(.py_json_ind(man, 1L), fm, eol = "")
    .escribir_lineas(c(
        paste0(.sha256_archivo(fm), "  manifiesto.json"),
        vapply(archivos, function(a) {
            sprintf("%s  brutos/%s", a$sha256, a$archivo)
        }, "", USE.NAMES = FALSE)
    ), file.path(dest, "manifiesto.sha256"))
    todas <- all(vapply(archivos, function(a) a$coincide_con_la_base, TRUE))
    cat(sprintf("%d mensajes · %d archivos brutos · huellas %s\n",
                length(mensajes), length(archivos),
                if (todas) "todas coinciden" else "ALGUNA NO COINCIDE"))
    invisible(man)
}
