# =============================================================================
# programas_publicar.R — Programas de partidos que no gobernaron
# (notas/plan_programas.md)
#
# exportar_publico() solo escribe web/datos/programas/<leg>_<siglas>.json de los
# programas
# comprobados (los de partidos que gobernaron: el programa se atribuye a quien
# lo gobernó o a su grupo).
# Los de partidos que no gobernaron (estado «sin_gobierno») están archivados y
# cargados pero no salían
# en la página de Programas. Esta función escribe sus ficheros con el mismo
# formato (promesas con su
# desenlace «no medible: no formó Gobierno») y los añade a indice.json. No toca
# la atribución a personas.
# Autoría: regla:programa-publicar-v1 (sin verificar).
# =============================================================================

#' Exportar a web/datos/programas los programas de partidos que no gobernaron
#' @export
programas_exportar_resto <- function(con, dir = "web/datos") {
    d <- file.path(dir, "programas")
    dir.create(d, showWarnings = FALSE, recursive = TRUE)
    pp <- DBI::dbGetQuery(con, "SELECT q.id, q.frase, q.pagina, q.estado,
            q.motivo, p.legislatura, p.siglas, p.titulo AS programa,
            p.creado_en, COALESCE(f.url_wayback, f.url_original) AS
            programa_url, x.tipo AS tipo_d, x.desenlace, x.motivo AS motivo_d,
            x.cuenta_desenlace
        FROM programa_promesa q
        JOIN programa_electoral p ON p.id = q.programa_id
        LEFT JOIN fuente f ON f.id = p.fuente_id
        LEFT JOIN promesa_desenlace x ON x.promesa_id = q.id AND
            x.promesa_origen = 'programa'
        WHERE q.estado = 'sin_gobierno'")
    if (!nrow(pp)) return(invisible(character(0)))
    pp <- pp[order(pp$legislatura, pp$siglas, pp$creado_en, pp$pagina), ]
    pp <- pp[!duplicated(pp[, c("legislatura", "siglas", "frase")]), ]
    n <- 0L
    for (g in split(pp, paste(pp$legislatura, pp$siglas))) {
        g$nota <- NA_character_
        g$ev_id <- g$ev_titulo <- g$ev_fecha <- g$ev_url <- g$plazo <-
            NA_character_
        jsonlite::write_json(
            list(
                legislatura = g$legislatura[1], siglas = g$siglas[1],
                programa = g$programa[1], programa_url = g$programa_url[1],
                promesas = g[order(g$pagina), c(
                    "frase", "pagina", "estado", "motivo", "nota", "tipo_d",
                    "desenlace", "motivo_d", "cuenta_desenlace",
                    "ev_id", "ev_titulo", "ev_fecha", "ev_url", "plazo"
                )]
            ),
            file.path(d,
                sprintf("%s_%s.json", g$legislatura[1],
                    gsub("[^A-Za-z0-9]+", "_", g$siglas[1]))),
            na = "null", dataframe = "rows", auto_unbox = TRUE
        )
        n <- n + 1L
    }
    jsonlite::write_json(sort(sub("\\.json$", "",
        setdiff(list.files(d, "\\.json$"),
            c("indice.json", "estado_29n.json")))), file.path(d, "indice.json"))
    message(sprintf("Programas sin gobierno: %d ficheros escritos en %s", n, d))
    # dos enlaces por programa (R/programas_enlaces.R); sin red: usa la caché
    tryCatch(programas_enlaces(con, dir, consultar = FALSE),
        error = function(e) message("Enlaces de programas: ", conditionMessage(e)))
    invisible(n)
}
