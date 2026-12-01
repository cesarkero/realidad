# =============================================================================
# programas_medible.R — «medible · indicador» / «inmedible» para cada promesa de
# un programa (regla:programa-medible-v1;
# notas/plan_programas.md)
#
# Reglas públicas y editables: modelo/programas/medible.csv (patrón, categoría,
# indicador) y valores de base en modelo/programas/referencias.csv (fuente,
# periodo, valor). Categorías:
#   cifra        la frase fija una cantidad explícita (% del PIB, 20.000
#                viviendas…): el objetivo es comprobable
#   comparativa  la meta se mide frente a otro valor (media de la UE/OCDE,
#                duplicar, reducir a la mitad)
#   serie        verbo de cambio + indicador con serie oficial (EPA, IPC, parque
#                de vivienda…)
# Sin ninguna: «inmedible» (impulsar, fomentar, mejorar sin referencia). El
# valor de base solo sale de datos ya descargados (referencias.csv); si no hay,
# queda «sin dato de base aún», nunca inventado. Todo automático, sin verificar.
# =============================================================================

#' Etiqueta medible/inmedible de frases de programas
#' @return data.frame(m = "medible"|"inmedible", cat, indicador, tip)
#' @export
programas_medible <- function(frases, dir = "modelo/programas") {
    R <- utils::read.csv(file.path(dir, "medible.csv"),
                         stringsAsFactors = FALSE, encoding = "UTF-8")
    R <- R[order(R$orden), ]
    B <- utils::read.csv(file.path(dir, "referencias.csv"),
                         stringsAsFactors = FALSE, encoding = "UTF-8",
                         colClasses = "character")
    REF <- c(serie_verbo_paro = "paro", serie_verbo_ipc = "ipc",
             serie_verbo_vivienda = "vivienda_social_ue")
    out <- data.frame(m = rep("inmedible", length(frases)), cat = NA_character_,
                      indicador = NA_character_, tip = NA_character_,
                      stringsAsFactors = FALSE)
    for (i in seq_along(frases)) {
        f <- frases[i]
        for (r in seq_len(nrow(R))) {
            mm <- regexpr(paste0("(?i)", R$patron[r]), f, perl = TRUE)
            if (mm[1] < 0) next
            m <- trimws(regmatches(f, mm))
            ind <- sub("{m}", m, R$indicador[r], fixed = TRUE)
            ref <- if (!is.na(REF[R$id[r]])) B[B$id == REF[R$id[r]], ] else {
                h <- vapply(B$patron,
                            function(p) grepl(paste0("(?i)", p), f,
                                              perl = TRUE), logical(1))
                                              B[which(h)[1], ] }
            obj <- if (R$categoria[r] %in% c("cifra")) m else NA_character_
            base <- if (nrow(ref) == 1 && !is.na(ref$id)) {
                if (nzchar(ref$valor)) sprintf("actual: %s %s (%s, %s)",
                                               ref$valor, ref$unidad,
                                               ref$fuente, ref$periodo)
                else sprintf("sin dato de base aún (%s)", ref$fuente)
            } else "sin valor de base enlazado aún"
            out[i, ] <- list("medible", R$categoria[r], ind,
                paste0(base,
                       if (!is.na(obj)) paste0(" → objetivo: ",
                                               obj) else if (R$categoria[r] ==
                                               "comparativa")
                       paste0(" → objetivo: ", m) else "",
                       "\n[regla:programa-medible-v1, sin verificar]"))
            break
        }
    }
    out
}

#' Escribir las etiquetas medible/inmedible de cada programa publicado
#'
#' Lee los `web/datos/programas/*.json` ya exportados y escribe
#' `web/datos/programas/etiquetas/<programa>.json`: un objeto {frase:
#' [categoría, etiqueta, tooltip]} solo con las medibles (lo que falta es
#' «inmedible»). No toca la base ni el exportador compartido; la página lo carga
#' al desplegar un partido.
#' @export
programas_etiquetas_exportar <- function(dir = "web/datos",
                                         dir_reglas = "modelo/programas") {
    d <- file.path(dir, "programas")
    dir.create(file.path(d, "etiquetas"), showWarnings = FALSE,
               recursive = TRUE)
    fs <- setdiff(list.files(d, "\\.json$"),
                  c("indice.json", "estado_29n.json")); res <- list()
    for (f in fs) {
        j <- jsonlite::read_json(file.path(d, f), simplifyVector = TRUE)
        fr <- unique(j$promesas$frase); e <- programas_medible(fr, dir_reglas)
        k <- e$m == "medible"
        obj <- stats::setNames(lapply(which(k),
                                      function(i) list(e$cat[i],
                                      paste0("medible · ",
                                             sub("^[a-z]+: ", "",
                                                 e$indicador[i])), e$tip[i])),
                               fr[k])
        jsonlite::write_json(obj, file.path(d, "etiquetas", f),
                             auto_unbox = TRUE, na = "null")
        res[[f]] <- data.frame(programa = sub("\\.json$", "", f),
                               n = length(fr), medibles = sum(k))
    }
    invisible(do.call(rbind, res))
}
