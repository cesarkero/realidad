# =============================================================================
# contraste_pib_habitante.R  —  El PIB, también por habitante
#
# 2026-12-07 (usuario): «que aumente el PIB puede ser engañoso si no aumenta
# per cápita; puede subir por una entrada masiva de mano de obra sin que
# repercuta en la productividad ni en la riqueza familiar». Es la regla de
# CLAUDE.md («toda cifra absoluta, también en relativo») aplicada al indicador
# donde más engaña.
#
# No cambia ningún veredicto: a cada cifra ya contrastada de crecimiento del
# PIB le añade el dato por habitante del mismo año y, cuando se separan, lo
# dice con todas las letras.
#
# Fuente: Eurostat `nama_10_pc`, PIB por habitante en volumen encadenado,
# variación anual (unit CLV_PCH_PRE_HAB, na_item B1GQ, geo ES). Se archiva con
# sha256 como cualquier otra, con `.c2_eurostat()`.
#
#   pib_pc_serie()         →  año → variación anual del PIB por habitante (%)
#   pib_habitante_anotar() →  rellena `por_habitante` y la explicación en
#                             `contraste_cifra`
# =============================================================================

# divergencia a partir de la cual se avisa (puntos porcentuales)
.PIBH_AVISO <- 0.3

#' Variación anual del PIB por habitante (volumen), España
#' @return vector con nombre: año → variación en %.
#' @export
pib_pc_serie <- function(con, desde = 2015) {
    e <- .c2_eurostat(con, "nama_10_pc",
        paste0("unit=CLV_PCH_PRE_HAB&na_item=B1GQ&geo=ES&sinceTimePeriod=",
            desde),
        paste0("Eurostat, PIB por habitante en volumen: variación anual ",
            "(nama_10_pc, CLV_PCH_PRE_HAB)"),
        "eurostat_pib_pc_volumen")
    v <- .eurostat_anual(e$d)
    structure(v, doc = e$doc)
}

# Serie anual {año → valor} de lo que devuelve `.eurostat_leer()`
# (data.frame con una columna por dimensión y `valor`)
.eurostat_anual <- function(d) {
    if (is.null(d) || !nrow(d) || !"time" %in% names(d)) return(numeric(0))
    stats::setNames(d$valor, d$time)
}

#' Variación anual del PIB total (volumen), España
#' @export
pib_total_serie <- function(con, desde = 2015) {
    e <- .c2_eurostat(con, "nama_10_gdp",
        paste0("unit=CLV_PCH_PRE&na_item=B1GQ&geo=ES&sinceTimePeriod=",
            desde),
        paste0("Eurostat, PIB a precios constantes: variación anual ",
            "(nama_10_gdp), España"),
        "eurostat_crecimiento_pib_es")
    .eurostat_anual(e$d)
}

#' Añadir el PIB por habitante a las cifras de crecimiento del PIB
#'
#' Para cada fila de `contraste_cifra` de la serie `eurostat_crecimiento_pib`
#' cuyo periodo sea **un solo año**, añade a `porque` el crecimiento del PIB
#' total y el del PIB por habitante de ese año, los dos de Eurostat, y la
#' diferencia cuando pasa de `.PIBH_AVISO` puntos. No se usa `valor_oficial`
#' de la fila: en el conector del ranking ese campo es el puesto, no una
#' variación (error visto el 2026-12-07).
#' @return número de filas anotadas.
#' @export
pib_habitante_anotar <- function(con, autor = "regla:pib-habitante-v1") {
    pc <- pib_pc_serie(con)
    tt <- pib_total_serie(con)
    f <- DBI::dbGetQuery(con, paste0(
        "SELECT id, periodo, porque FROM contraste_cifra ",
        "WHERE serie = 'eurostat_crecimiento_pib' AND periodo IS NOT NULL"))
    # un solo año: ni rangos, ni listas, ni trimestres
    f <- f[grepl("^(19|20)\\d{2}$", trimws(f$periodo)), ]
    f <- f[trimws(f$periodo) %in% names(pc), ]
    if (!nrow(f)) {
        message("PIB por habitante: ninguna cifra con un año claro")
        return(invisible(0L))
    }
    f$porque <- sub("\\s*El PIB por habitante.*$", "", f$porque)
    n <- 0L
    .transaccion(con, {
        for (k in seq_len(nrow(f))) {
            a <- trimws(f$periodo[k])
            h <- unname(pc[a])
            g <- unname(tt[a])
            dif <- if (is.na(g)) NA_real_ else g - h
            num <- function(z) format(round(z, 1), decimal.mark = ",")
            txt <- sprintf(paste0("El PIB por habitante (volumen, Eurostat) ",
                "varió un %s %% en %s"), num(h), a)
            txt <- if (!is.na(dif) && abs(dif) >= .PIBH_AVISO)
                paste0(txt, sprintf(paste0(", frente al %s %% del PIB total:",
                    " %s %s %s. El total puede subir por más población ",
                    "ocupada sin que suba la renta por persona."),
                    num(g), num(abs(dif)),
                    if (round(abs(dif), 1) == 1) "punto" else "puntos",
                    if (dif > 0) "menos" else "más"))
                else paste0(txt, if (is.na(g)) "." else
                    sprintf(", en línea con el PIB total (%s %%).", num(g)))
            DBI::dbExecute(con, paste0(
                "UPDATE contraste_cifra SET por_habitante = ?, porque = ? ",
                "WHERE id = ?"),
                params = list(h, trimws(paste(f$porque[k], txt)), f$id[k]))
            n <- n + 1L
        }
    })
    message(sprintf("PIB por habitante: %d cifras anotadas (%s)", n, autor))
    invisible(n)
}
