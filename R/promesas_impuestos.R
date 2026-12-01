# =============================================================================
# promesas_impuestos.R  —  suprimir o crear un impuesto concreto
# (regla:promesa-impuesto-v1)
#
# Recall de «no medible»: lista pública
# modelo/promesas/impuestos_objetivo.csv
# (impuesto → actos del BOE que lo suprimen, restablecen o crean, con fecha),
# escrita a mano. Suprimir: el último
# acto del periodo de gobierno decide (suprime: cumplida; repone: incumplida);
# un acto posterior: vencida (tardía);
# ninguno y periodo cerrado: incumplida (el impuesto seguía vigente, prueba: la
# lista no recoge ningún acto).
# Crear: un acto de creación en el periodo: cumplida; posterior: vencida;
# ninguno: vencida. Sin cifras en la
# promesa (una cifra concreta no se compara con el acto). Sin verificar.
# =============================================================================

#' Promesas de suprimir o crear un impuesto concreto frente al BOE
#' @export
promesas_desenlace_impuestos <-
    function(con, hoy = format(Sys.Date()), gob = programas_gobiernos(con)) {
        regla <- "regla:promesa-impuesto-v1"
        it <- utils::read.csv(
            "modelo/promesas/impuestos_objetivo.csv",
            stringsAsFactors = FALSE, encoding = "UTF-8"
        )
        p <- DBI::dbGetQuery(
            con,
            paste0("SELECT q.id, q.frase, e.legislatura, e.siglas FROM ",
                    "programa_promesa q JOIN programa_electoral e ON e.id = ",
                    "q.programa_id")
        )
        p$frase <- gsub("[[:space:]]+", " ", p$frase)
        v_sup <-
            "(?i)\\b(suprim\\w*|supresi[oó]n|elimin\\w*|aboli\\w*|derog\\w*)"
        v_cre <-
            paste0("(?i)\\b(crear\\w*|crearemos|creaci[oó]n|establec\\w*|",
                    "aprobar\\w*|aprobaremos|poner\\s+en\\s+marcha|",
                    "pondremos\\s+en\\s+marcha|implant\\w*|impulsar\\w*|",
                    "instaur\\w*)")
        out <- list()
        for (k in seq_len(nrow(it))) {
            ev <- do.call(
                rbind, lapply(strsplit(it$eventos[k], ";")[[1]], function(z) {
                    a <- strsplit(z, ":")[[1]]
                    data.frame(
                        fecha = a[1], efecto = a[2], boe = a[3],
                        stringsAsFactors = FALSE
                    )
                })
            )
            h <- which(
                grepl(
                    paste0("(*UCP)(?i)", it$alias[k]), p$frase, perl = TRUE
                ) & (it$accion[k] == "suprimir" | !grepl("\\d", p$frase)) &
                    grepl(
                        paste0(
                            "(*UCP)",
                            if (it$accion[k] == "suprimir") v_sup else v_cre
                        ),
                        p$frase, perl = TRUE
                    ) & !grepl(
                    "(?i)\\b(revis\\w*|reduc\\w*|reform\\w*|modific\\w*)",
                    p$frase, perl = TRUE
                )
            )
            for (i in h) {
                g <-
                    gob[gob$legislatura == p$legislatura[i] & gob$siglas ==
                        p$siglas[i] & !is.na(gob$desde), ]
                if (!nrow(g)) next
                desde <- min(g$desde)
                hasta <- max(g$hasta)
                abierto <- is.na(hasta) || hasta >= hoy
                if (is.na(hasta)) hasta <- hoy
                dentro <- ev[ev$fecha >= desde & ev$fecha <= hasta, ]
                despues <- ev[ev$fecha > hasta, ]
                if (nrow(dentro)) {
                    e <- dentro[nrow(dentro), ]
                    # suprimido y restablecido en el mismo periodo: parcial
                    d <- if (e$efecto == "repone") (
                        if (any(dentro$efecto %in% c("suprime", "crea")))
                            "parcial" else "incumplida") else "cumplida"
                    m <- sprintf(
                        paste0(
                            "%s · %s: %s en el BOE el %s (%s) dentro del ",
                            "periodo de gobierno (%s a %s); %s"
                        ),
                        regla, it$impuesto[k], e$efecto, e$fecha, e$boe, desde,
                        hasta, it$nota[k]
                    )
                } else if (nrow(despues)) {
                    e <- despues[1, ]
                    d <- "vencida"
                    m <- sprintf(
                        paste0(
                            "%s · %s: el acto (%s, %s) es posterior al ",
                            "periodo de gobierno (%s a %s): tardía"
                        ),
                        regla, it$impuesto[k], e$boe, e$fecha, desde, hasta
                    )
                } else if (all(ev$fecha < desde)) next
                else {
                    e <- NULL
                    d <-
                        if (abierto)
                            "en_plazo" else if (it$accion[k] ==
                            "suprimir") "incumplida" else "vencida"
                    m <- sprintf(
                        paste0(
                            "%s · %s: ningún acto en el periodo de ",
                            "gobierno (%s a %s)"
                        ),
                        regla, it$impuesto[k], desde, hasta
                    )
                }
                out[[length(out) + 1]] <- data.frame(
                    id = p$id[i], tipo = "normativa", regla = regla,
                    desenlace = d, motivo = m,
                    ev_id = if (is.null(e)) NA else e$boe,
                    ev_titulo = it$impuesto[k],
                    ev_fecha = if (is.null(e)) NA else e$fecha,
                    ev_url = if (is.null(e)) NA else paste0(
                        "https://www.boe.es/buscar/doc.php?id=", e$boe
                    ),
                    stringsAsFactors = FALSE
                )
            }
        }
        do.call(rbind, out)
    }
