# Regla general de frases sin periodo (regla:periodo-v1). Una cifra de
# variación o acumulado («140.000 millones más», «ha
# bajado un 69 %») sin «desde cuándo» NO recibe veredicto: se dibujan las
# ventanas razonables de modelo/contraste/periodos.csv (último año, dos años,
# legislatura, desde 2018) con su dato y la frase queda «pendiente: periodo no
# indicado». Cada fila indica si la cifra dicha encaja en esa ventana (±5 %),
# sin que eso sea un veredicto. Los cortes de 2008 y 2020 (cifra_rupturas()) se
# avisan en cada ventana que los cruza.

.pe_fecha <- function(p) as.Date(vapply(as.character(p), function(x) {
    if (grepl("-[TQ][1-4]$", x)) paste0(substr(x, 1, 4), "-",
                                        c("03-31", "06-30", "09-30",
                                          "12-31")[as.integer(substr(x,
                                          nchar(x), nchar(x)))])
    else if (nchar(x) == 4) paste0(x,
                                   "-12-31") else if (nchar(x) == 7) paste0(x,
                                   "-01") else NA_character_ }, ""))

#' Ventanas razonables de una serie de niveles
#' @param nivel vector con nombres de periodo («2026-T2», «2025», «2026-10»);
#' @param fin último periodo (por defecto, el último)
#' @return data.frame ventana, nombre, inicio, fin, valor_ini, valor_fin, dif,
#' pct, cruza
#' @export
periodo_ventanas <- function(nivel, fin = NULL,
                             periodos = utils::read.csv(file.path(.raiz(),
                             "modelo/contraste/periodos.csv"),
                             encoding = "UTF-8", stringsAsFactors = FALSE)) {
    f <- .pe_fecha(names(nivel)); o <- order(f); nivel <- nivel[o]; f <- f[o]
    fin <- fin %||% names(nivel)[length(nivel)]; ff <- f[names(nivel) == fin]
    rup <- cifra_rupturas(); out <- list()
    for (i in seq_len(nrow(periodos))) {
        ini <- if (grepl("^-", periodos$inicio[i])) seq(ff,
            by = paste0("-", sub("^-(\\d+) a.*$", "\\1", periodos$inicio[i]),
                        " year"),
                        length.out = 2)[2] else as.Date(periodos$inicio[i])
        k <- max(which(f <= ini + 45)); if (!is.finite(k) || f[k] >= ff) next
        a <- names(nivel)[k]
        cr <- rup[rup > as.integer(format(f[k], "%Y")) &
                  rup <= as.integer(format(ff, "%Y"))]
        out[[length(out) + 1]] <- data.frame(ventana = periodos$clave[i],
                                             nombre = periodos$nombre[i],
                                             inicio = a, fin = fin,
                                             valor_ini = nivel[[k]],
                                             valor_fin = nivel[[fin]],
                                             dif = nivel[[fin]] - nivel[[k]],
                                             pct = 100 *
                                                 (nivel[[fin]] / nivel[[k]] -
                                                  1),
                                                  cruza = if (length(cr))
                                                  paste(cr,
                                                  collapse = " y ") else "",
                                                  stringsAsFactors = FALSE)
    }
    if (length(out)) do.call(rbind, out) else NULL
}

#' Escribe una frase sin periodo: ventanas con su dato, sin veredicto, y la
#' frase queda pendiente
#'
#' @param v data.frame de `periodo_ventanas()` (o con las mismas columnas:
#' ventana, nombre, inicio, fin, valor_ini, valor_fin, dif, pct, cruza), con
#' opcionales pct_pib_ini, pct_pib_fin, constantes_pct, por_habitante.
#' @param tipo «aumento» (compara `dif` con la cifra) o «porcentaje» (compara
#' `pct`). @param tol tolerancia relativa para decir «encaja».
#' @export
periodo_escribir <- function(con, id, v, dicho, cifra_dicha, unidad, magnitud,
                             medida, serie = NA, doc = NA,
                             tipo = c("aumento", "porcentaje"), tol = 0.05,
                             tendencia = NULL, autor = "regla:periodo-v1") {
    tipo <- match.arg(tipo)
    f1 <- function(x, d = 1) format(round(x, d), decimal.mark = ",",
                                    big.mark = ".", nsmall = d)
    ref <- if (tipo == "aumento") v$dif else v$pct
    encaja <- abs(abs(ref) - abs(dicho)) / abs(dicho) <= tol + 1e-9 &
    sign(ref) == sign(dicho)
    filas <- lapply(seq_len(nrow(v)), function(i) {
        g <- function(n) if (n %in% names(v) &&
                             is.finite(v[[n]][i])) v[[n]][i] else NA
        list(cifra_dicha = cifra_dicha, valor_dicho = dicho, unidad = unidad,
             magnitud = magnitud, periodo_dicho = NA, serie = serie,
             medida = paste0(medida, " (", v$nombre[i], ")"),
             periodo = sprintf("%s→%s", v$inicio[i], v$fin[i]),
             valor_oficial = round(ref[i], 1), valor_inicio = v$valor_ini[i],
                 valor_fin = v$valor_fin[i], pct_pib_inicio = g("pct_pib_ini"),
                 pct_pib_fin = g("pct_pib_fin"),
                 constantes_pct = g("constantes_pct"),
                 por_habitante = g("por_habitante"),
             tendencia = tendencia, veredicto = "sin_dato", seguridad = "baja",
                 documento_id = doc,
             porque = sprintf("Periodo no indicado. %s: %s(%s %%)%s. %s%s",
                              v$nombre[i], if (is.finite(v$dif[i]))
                              paste0(if (tipo == "aumento" &&
                                         v$dif[i] > 0) "+" else "",
                                     f1(v$dif[i], 0), " ") else "",
                              f1(v$pct[i]), if (!is.na(g("pct_pib_ini")))
                              sprintf("; del %s %% al %s %% del PIB",
                                      f1(v$pct_pib_ini[i]),
                                      f1(v$pct_pib_fin[i])) else "",
                              if (encaja[i])
                                  paste0("La cifra dicha encaja en esta ",
                                         "ventana (±5 %), sin que eso ",
                                         "decida el periodo.") else
                                      paste0("La cifra dicha no encaja en ",
                                             "esta ventana."),
                                                 if (nzchar(v$cruza[i]))
                                                 paste0(" Cruza el corte de ",
                                                 v$cruza[i], ".") else ""))
    })
    DBI::dbExecute(con, "DELETE FROM contraste_cifra WHERE afirmacion_id = ?",
                   params = list(id))
    contraste_cifra_escribir(con, id, filas, autor = autor, documento_id = doc)
    nota <-
        sprintf(paste0("Pendiente: periodo no indicado. La frase no dice ",
                       "desde cuándo; ventanas razonables con su dato: %s. %s ",
                       "Sin veredicto hasta fijar el periodo ",
                       "(regla:periodo-v1)."),
                           paste(sprintf("%s %s", v$nombre,
                                         ifelse(is.finite(v$dif),
                                                paste0(ifelse(tipo ==
                                                "aumento" & v$dif > 0, "+", ""),
                                                f1(ifelse(is.finite(v$dif),
                                                v$dif, 0), 0)),
                                                paste0(f1(v$pct), " %"))),
                                 collapse = "; "),
                    if (any(encaja)) paste0("Encaja (±5 %) en: ",
                                            paste(v$nombre[encaja],
                                                  collapse = ", "),
                                            ".") else "No encaja en ninguna.")
    DBI::dbExecute(con,
                   paste0("UPDATE afirmacion SET estado = 'pendiente', ",
                          "nota_contraste = ?, documento_id = ?, ",
                          "contrastado_por = NULL WHERE id = ? AND ",
                          "verificado_por IS NULL"),
                              params = list(nota, doc, id))
    invisible(list(nota = nota, encaja = v$nombre[encaja]))
}
