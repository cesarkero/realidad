# =============================================================================
# «Lideramos el crecimiento y la creación de empleo»: España frente a los
# grandes países de la UE (regla:ue-lideramos-v1)
#
# Series: Eurostat namq_10_gdp (PIB real, volumen encadenado, desest.) y
# lfsi_emp_q (tasa de empleo 20-64, % de la población: relativo; namq_10_pe no
# trae Francia), ES, DE, FR, IT y UE27, trimestral,
# archivadas con sha256 (clave `eurostat_pib_empleo_ue` de series.csv).
# Regla (fija y pública): «lidera» = España tiene el mayor crecimiento acumulado
# entre ES, DE, FR e IT (y mayor que la UE27) en tres ventanas: desde 2018-T2
# (moción de censura), desde 2019-T4 (antes de la pandemia) y el último año.
# Si lo cumple en las tres, coincide; si en ninguna, no coincide; si en alguna,
# coincide solo en parte (otra_magnitud, con la ventana en la nota).
# Relativo: PIB por persona empleada y empleo en % de la población no se
# calculan aquí (la población no se descarga en esta serie): se anota como
# límite.
# =============================================================================

.ue_serie <- function(con, serie_like) {
    docs <- DBI::dbGetQuery(con, "SELECT d.id, d.titulo, d.url
        FROM acervo_documento d
        WHERE d.serie = 'Eurostat empleo y PIB comparados'
        ORDER BY d.creado_en DESC")
    d <- docs[grepl(serie_like, docs$url), ][1, ]
    if (is.na(d$id)) stop("serie no archivada: ", serie_like)
    j <- jsonlite::fromJSON(.of_ruta(con, d$id), simplifyVector = FALSE)
    geo <- names(unlist(j$dimension$geo$category$index))
    tim <- names(unlist(j$dimension$time$category$index))
    idx <- unlist(j$dimension$geo$category$index)
    tidx <- unlist(j$dimension$time$category$index)
    m <- matrix(NA_real_, length(geo), length(tim),
        dimnames = list(names(idx)[order(idx)], names(tidx)[order(tidx)]))
    for (k in names(j$value)) {
        k0 <- as.integer(k)
        m[k0 %/% length(tim) + 1, k0 %% length(tim) + 1] <- j$value[[k]]
    }
    list(m = m, doc = d$id)
}

#' Ranking de crecimiento acumulado de ES frente a DE, FR, IT y UE27 en tres
#' ventanas.
#' @return lista con tablas por serie (pib, empleo) y los documentos
#' @export
ue_ranking <- function(con) {
    out <- list()
    for (nm in c("pib", "empleo")) {
        s <- c(pib = "namq_10_gdp", empleo = "lfsi_emp_q")[[nm]]
        r <- .ue_serie(con, s)
        m <- r$m
        ult <- max(which(colSums(!is.na(m)) == nrow(m)))
        t1 <- colnames(m)[ult]
        ven <- c(`desde 2018-T2` = "2018-Q2", `desde 2019-T4` = "2019-Q4",
            `último año` = colnames(m)[ult - 4])
        tab <- sapply(ven, function(t0) if (nm == "empleo") m[, t1] -
            m[, t0] else 100 * (m[, t1] / m[, t0] - 1))
        out[[nm]] <- list(tab = round(tab, 1), hasta = t1, doc = r$doc)
    }
    out
}

.ue_nota <- function(rk) {
    partes <- vapply(names(rk), function(n) {
        tb <- rk[[n]]$tab
        paste0(
            toupper(substr(n, 1, 1)), substring(n, 2), " (hasta ",
            rk[[n]]$hasta, "): ",
            paste(vapply(colnames(tb), function(v) {
                o <- tb[c("ES", "DE", "FR", "IT", "EU27_2020"), v]
                {
                    f <- function(x) paste0(format(round(x, 1),
                        decimal.mark = ","), if (n == "empleo") " pp" else " %")
                    sprintf("%s ES %s, DE %s, FR %s, IT %s, UE %s", v, f(o[1]),
                        f(o[2]), f(o[3]), f(o[4]), f(o[5]))
                }
            }, ""), collapse = "; ")
        )
    }, "")
    paste(partes, collapse = ". ")
}

#' Contrasta «lideramos el crecimiento / la creación de empleo» con Eurostat
#' @param escribir si FALSE (por defecto), solo devuelve lo que escribiría
#' @export
contraste_lideramos <- function(con, escribir = FALSE,
    autor = "regla:ue-lideramos-v1") {
    rk <- ue_ranking(con)
    a <- DBI::dbGetQuery(con, "SELECT id, literal, estado
        FROM afirmacion
        WHERE tipo IN ('dato','propuesta','mensaje') AND estado IN
            ('pendiente','no_comprobable') AND contrastado_por IS NOT
            'asistente:claude' AND origen_tipo != 'comentario_yt'")
    # Solo el «lideramos» cualitativo de España (sin cifra, sin otro sujeto):
    # ver tests en notas/plan_cifras.md
    re_si <- paste0("(\\blideramos\\b|\\bliderando (el crecimiento|la ",
        "creaci[óo]n)\\b.*\\b(zona euro|uni[óo]n europea|europa)\\b|",
        "\\bespa[ñn]a (va a |est[áa] )?lider\\w*\\b.*\\b(crecimiento|",
        "creaci[óo]n de empleo)\\b|\\bsomos (la econom[íi]a|el pa[íi]s)( de ",
        "la (zona euro|uni[óo]n europea|ue))? que m[áa]s (crece|crea)\\b)")
    re_no <- paste0("(\\bdice\\b|\\bdecir\\b|\\btriunfalismo\\b|mitad de la ",
        "tabla|\\bradio\\b|\\bpolonia\\b|andaluc|comunidad|hosteler|\\b\\d+[,",
        ".]?\\d*\\s?%\\s+del\\s+pib\\b)")
    h <- grepl(re_si, a$literal, ignore.case = TRUE, perl = TRUE) &
        !grepl(re_no, a$literal, ignore.case = TRUE, perl = TRUE) &
        grepl("\\b(crecimiento|crece\\w*|empleo|pib|econom[íi]a)\\b", a$literal,
            ignore.case = TRUE, perl = TRUE)
    a <- a[h, ]
    if (!nrow(a)) return(a)
    lid <- function(n, v) {
        x <- rk[[n]]$tab[, v]
        names(which.max(x[c("ES", "DE", "FR", "IT")])) == "ES" && x["ES"] >
            x["EU27_2020"]
    }
    res <- lapply(seq_len(nrow(a)), function(i) {
        l <- a$literal[i]
        quien <- c(pib = grepl("crecimiento|crece|pib|econom", l,
            ignore.case = TRUE),
            empleo = grepl("empleo", l, ignore.case = TRUE))
        n <- names(quien)[quien]
        ok <- unlist(lapply(n,
            function(k) vapply(colnames(rk[[k]]$tab), function(v) lid(k, v),
                TRUE)))
        estado <- if (all(ok)) "coincide" else if (
            !any(ok)) "no_coincide" else "otra_magnitud"
        det <- vapply(n, function(k) {
            v <- vapply(colnames(rk[[k]]$tab), function(w) lid(k, w), TRUE)
            sprintf(
                "%s: lidera en %d de 3 ventanas (%s)",
                c(pib = "PIB real", empleo = "tasa de empleo 20-64")[[k]],
                sum(v),
                if (any(v)) paste(names(v)[v], collapse = ", ") else "ninguna"
            )
        }, "")
        porque <- paste0(switch(estado,
            coincide = paste0("Porque España tiene el mayor crecimiento ",
                "acumulado entre ES, DE, FR e IT y supera a la UE27 en las ",
                "tres ventanas. "),
            no_coincide = paste0("Porque España no es la primera entre ES, ",
                "DE, FR e IT en ninguna de las tres ventanas. "),
            "Coincide en parte: depende de la serie y del periodo. "
        ), paste(det, collapse = "; "), ".")
        list(
            id = a$id[i], estado = estado,
            nota = paste0(
                paste0("«Lidera» se contrasta con Eurostat (PIB real ",
                    "namq_10_gdp y tasa de empleo 20-64 lfsi_emp_q, en ",
                    "puntos, ES/DE/FR/IT/UE27). "), porque, " ",
                .ue_nota(rk[n]),
                ". Límite: sin ajustar por población ni por horas. Regla fija ",
                autor, "; sin verificar."
            ),
            doc = rk[[n[1]]]$doc
        )
    })
    if (escribir) for (r in res)
        DBI::dbExecute(con, "UPDATE afirmacion
            SET estado = ?, nota_contraste = ?, documento_id = ?,
                contrastado_por = ?
            WHERE id = ? AND verificado_por IS NULL",
            params = list(r$estado, r$nota, r$doc, autor, r$id))
    do.call(rbind, lapply(res, as.data.frame, stringsAsFactors = FALSE))
}
