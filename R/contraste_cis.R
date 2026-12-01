# =============================================================================
# contraste_cis.R  —  Barómetros del CIS: problemas principales
# (notas/plan_cifras.md). Las encuestas del CIS son fuente y se contrastan.
# Reglas fijas y públicas, sin modelo de lenguaje.
#
# Fuente: «distribuciones marginales» (PDF oficial) de cada barómetro, en
# cis.es/documents/… (robots.txt: se vetan /*/group, /ws, /es/*.pdf y rutas con
# «p=» o «c=»; /documents/ y las páginas /en/surveys/ NO están vetadas). Una
# petición por página y por PDF, pausa de 3 s, User-Agent del proyecto. Cada PDF
# se archiva con su sha256 (serie «Barómetros del CIS», clave `cis_barometro` de
# series.csv).
# Los microdatos (.sav/.csv) piden formulario: no se usan.
#   modelo/contraste/cis_barometros.csv   estudio, mes, pagina, marginales (URL
#   del PDF); se amplía con cis_descubrir() cis_descubrir(meses)     busca en la
#   página de cada barómetro el enlace al PDF de marginales y lo anota en el CSV
#   cis_cargar(con)          archiva los PDF de la lista cis_problemas(con)
#   tabla de las preguntas «principal problema de España» y «problema que le
#   afecta personalmente»
#   contraste_cis(con)       regla:cis-problemas-v1: «según el barómetro de
#   octubre del CIS, más de la mitad cita la vivienda»,
#                            «el 30 % dice que la vivienda es el primer
#                            problema», «la inmigración es el problema número 2»
# La pregunta es espontánea y MULTIRRESPUESTA (tres menciones): «entre los
# principales problemas» se compara con la columna TOTAL (% de personas que lo
# citan en alguna de las tres menciones), «el principal problema» con la columna
# «primer problema».
# Relativo y en el tiempo: la nota da la serie de los barómetros archivados
# (mismo problema, % total) y marca el de 2018 si está.
# Solo «coincide» y «otra_magnitud» se escriben (como el resto de reglas, el «no
# coincide» se cuenta y queda en el registro).
# =============================================================================

.CIS_MESES <- c(
    enero = 1, febrero = 2, marzo = 3, abril = 4, mayo = 5, junio = 6,
    julio = 7, agosto = 8, septiembre = 9, setiembre = 9, octubre = 10,
    noviembre = 11, diciembre = 12
)
.CIS_TEMAS <- c(
    vivienda = "vivienda", inmigracion = "inmigraci[óo]n|migrantes|inmigrantes",
    sanidad = "sanidad|sanitari",
    economia = "crisis econ[óo]mic|problemas econ[óo]micos|la econom[íi]a",
    empleo = "paro|desempleo|calidad del empleo|empleo",
    politica = "corrupci[óo]n|pol[íi]tic|gobierno"
)
.CIS_ETIQUETA <- c(
    vivienda = "^La vivienda", inmigracion = "inmigraci[óo]n",
    sanidad = "^La sanidad", economia = "crisis econ[óo]mica|econ[óo]mic",
    empleo = "paro|empleo",
    politica = "Gobierno y partidos|Los problemas pol[íi]ticos"
)

.cis_csv <- function() file.path(.raiz(), "modelo/contraste/cis_barometros.csv")
.cis_lista <- function()
    utils::read.csv(.cis_csv(), stringsAsFactors = FALSE, encoding = "UTF-8")

#' Busca el PDF de marginales de los barómetros de los meses dados («2026-09») y
#' los anota en el CSV
#' @export
cis_descubrir <- function(meses, pausa = 3) {
    L <- .cis_lista()
    nm <- names(.CIS_MESES)[match(seq_len(12), .CIS_MESES)]
    for (m in setdiff(meses, L$mes)) {
        y <- substr(m, 1, 4)
        mm <- as.integer(substr(m, 6, 7))
        pag <- sprintf(
            "https://www.cis.es/en/surveys/barometro-de-%s-%s", nm[mm], y
        )
        Sys.sleep(pausa)
        h <- tryCatch(
            paste(
                readLines(
                    url(pag, headers = c(`User-Agent` = .UA_PROYECTO)),
                    warn = FALSE, encoding = "UTF-8"
                ),
                collapse = "\n"
            ),
            error = function(e) NA_character_
        )
        if (is.na(h)) {
            message("CIS ", m, ": página no disponible")
            next
        }
        u <- regmatches(
            h,
            gregexpr(
                paste0(
                    "https://www\\.cis\\.es/documents/",
                    "[^\"']*es\\d+mar(?:pdf)?\\.pdf[^\"']*"
                ),
                h, perl = TRUE
            )
        )[[1]]
        u <- unique(gsub("&amp;", "&", u))
        if (!length(u)) {
            message("CIS ", m, ": sin PDF de marginales")
            next
        }
        est <- sub(".*es(\\d+)mar.*", "\\1", u[1])
        L <- rbind(
            L,
            data.frame(
                estudio = est, mes = m, pagina = pag, marginales = u[1],
                stringsAsFactors = FALSE
            )
        )
    }
    L <- L[order(L$mes), ]
    utils::write.csv(
        L, paste0(.cis_csv(), ".tmp"), row.names = FALSE, fileEncoding = "UTF-8"
    )
    file.rename(paste0(.cis_csv(), ".tmp"), .cis_csv())
    invisible(L)
}

#' Archiva los PDF de marginales de la lista (sha256 en el acervo)
#' @export
cis_cargar <- function(con, pausa = 3) {
    L <- .cis_lista()
    for (i in seq_len(nrow(L)))
        tryCatch(
            .serie_archivar(
                con, "CIS", L$marginales[i],
                sprintf(
                    paste0(
                        "CIS, estudio %s, Barómetro de %s: distribuciones ",
                        "marginales"
                    ),
                    L$estudio[i], L$mes[i]
                ),
                "Barómetros del CIS", "pdf", L$pagina[i], pausa = pausa
            ),
            error = function(e)
                message("CIS ", L$mes[i], ": ", conditionMessage(e))
        )
    invisible(TRUE)
}

.cis_num <- function(z) as.numeric(sub(",", ".", gsub("\\.", "", z)))

# Tabla de un PDF de marginales: preguntas de «problema principal» (nacional) y
# «problema que le afecta personalmente» (personal)
.cis_pdf_problemas <- function(ruta) {
    L <- system2(
        "pdftotext", c("-layout", "-enc", "UTF-8", shQuote(ruta), "-"),
        stdout = TRUE, stderr = FALSE
    )
    ini <- grep("^Pregunta \\d+R?\\s*$", L)
    out <- list()
    for (i in ini) {
        cab <- paste(L[i + 1:3], collapse = " ")
        tipo <- if (
            grepl("principal problema que existe actualmente en Espa", cab))
            "nacional"
        else if (grepl("problema que a Ud\\., personalmente", cab))
            "personal" else next
        j <- i + 4
        fin <- j +
            which(grepl("^\\s*\\(N\\)", L[j:min(length(L), j + 120)]))[1] - 1
        if (is.na(fin)) next
        for (l in L[j:fin]) {
            m <- regmatches(
                l,
                regexec(
                    paste0(
                        "^\\s+(\\S.*?\\S)\\s{2,}(\\d[\\d.,]*)\\s+(\\d[\\d.,",
                        "]*)\\s+(\\d[\\d.,]*)\\s+(\\d[\\d.,]*)\\s*$"
                    ),
                    l, perl = TRUE
                )
            )[[1]]
            if (length(m) == 6)
                out[[length(out) + 1]] <- data.frame(
                    pregunta = tipo, problema = m[2], primero = .cis_num(m[3]),
                    segundo = .cis_num(m[4]), tercero = .cis_num(m[5]),
                    total = .cis_num(m[6]), stringsAsFactors = FALSE
                )
        }
    }
    if (length(out)) do.call(rbind, out) else NULL
}

#' Problemas principales de cada barómetro archivado
#' @return data.frame estudio, mes, pregunta, problema, primero, segundo,
#' tercero, total (en %), doc
#' @export
cis_problemas <- function(con) {
    L <- .cis_lista()
    out <- list()
    for (i in seq_len(nrow(L))) {
        d <- DBI::dbGetQuery(
            con,
            paste0(
                "SELECT d.id, f.ruta_archivo FROM acervo_documento d JOIN ",
                "fuente f ON f.id = d.fuente_id WHERE d.url = ?"
            ),
            params = list(L$marginales[i])
        )
        if (
            !nrow(d) || is.na(d$ruta_archivo[1]) ||
                !file.exists(d$ruta_archivo[1])) next
        r <- .cis_pdf_problemas(d$ruta_archivo[1])
        if (is.null(r)) next
        out[[length(out) + 1]] <- cbind(
            estudio = L$estudio[i], mes = L$mes[i], r, doc = d$id[1],
            stringsAsFactors = FALSE
        )
    }
    if (length(out)) do.call(rbind, out) else NULL
}

#' Contrastar «según el barómetro del CIS, X % cita la vivienda como problema»
#' con las marginales del CIS
#' @param seco si TRUE, no escribe (también con options(realidad.cd_seco =
#' TRUE))
#' @export
contraste_cis <- function(con, autor = "regla:cis-problemas-v1") {
    P <- cis_problemas(con)
    if (is.null(P)) {
        message("CIS: sin barómetros archivados")
        return(invisible(NULL))
    }
    .cd_reset(con, autor)
    cand <- .mk_cand(
        con, "(?i)\\bcis\\b|centro de investigaciones sociol|bar[óo]metro"
    )
    cand <- cand[nchar(cand$literal) <= 400, ]
    n <- c(coincide = 0L, otra_magnitud = 0L, no_coincide = 0L, sin_regla = 0L)
    f1 <- function(x) trimws(.cd_es(x, 1))
    for (k in seq_len(nrow(cand))) {
        x <- cand$literal[k]
        xl <- tolower(x)
        em <- as.Date(cand$emision[k])
        if (
            !grepl(
                "\\bcis\\b|centro de investigaciones sociol|bar[óo]metro", xl
            ) ||
                grepl(
                    paste0(
                        "estimaci[óo]n de voto|intenci[óo]n de voto|voto|",
                        "esca[ñn]os|valoraci[óo]n de (l[ií]der|gobierno)|",
                        "confianza en"
                    ),
                    xl
                )) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next
        }
        ctx <- tolower(.cd_contexto(con, cand$id[k], 4L)[[1]])
        if (!grepl("problema|preocup", paste(xl, ctx))) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next
        }
        # la frase misma habla de «principales problemas» (no de «preocupación
        # por el problema de la vivienda», otra pregunta) y del barómetro
        # general (no «barómetro sanitario», «de la juventud»…)
        if (
            !grepl(
                paste0(
                    "principal|primer problema|segundo problema|tercer ",
                    "problema|problema n[úu]mero|mayor problema"
                ),
                xl
            ) ||
                grepl(
                    paste0(
                        "bar[óo]metro (sanitario|de salud|del? (la ",
                        ")?(juventud|infancia|vivienda|consumo|fiscal|",
                        "[ao]ut[óo]nomico))"
                    ),
                    xl
                )) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next
        }
        t_lit <- names(.CIS_TEMAS)[
            vapply(.CIS_TEMAS, function(z) grepl(z, xl, perl = TRUE), NA)
        ]
        tema <- if (length(t_lit) == 1) t_lit else if (!length(t_lit)) {
            tc <- names(.CIS_TEMAS)[
                vapply(.CIS_TEMAS, function(z) grepl(z, ctx, perl = TRUE), NA)
            ]
            if (length(tc) == 1) tc else NA_character_
        } else NA_character_
        via_ctx <- !length(t_lit)
        if (is.na(tema)) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next
        }
        # barómetro: el mes nombrado o el último anterior a la emisión
        mm <- regmatches(
            xl,
            regexec(
                paste0(
                    "bar[óo]metro (?:de|del)? ?(",
                    paste(names(.CIS_MESES), collapse = "|"),
                    ")(?: (?:de )?(20\\d\\d))?"
                ),
                xl, perl = TRUE
            )
        )[[1]]
        if (length(mm) >= 2 && nzchar(mm[2])) {
            mes_n <- .CIS_MESES[[mm[2]]]
            y <- if (length(mm) >= 3 && nzchar(mm[3])) as.integer(mm[3]) else {
                ye <- as.integer(format(em, "%Y"))
                if (mes_n > as.integer(format(em, "%m"))) ye - 1L else ye
            }
            mes <- sprintf("%d-%02d", y, mes_n)
        } else if (grepl(paste0("[úu]ltimo bar[óo]metro|[úu]ltima encuesta ",
                                 "del cis|[úu]ltimo del cis"), xl)) {
            ok <- P$mes[P$mes < format(em, "%Y-%m")]
            mes <- if (length(ok)) max(ok) else NA_character_
        } else mes <- NA_character_
        if (is.na(mes)) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next
        }
        personal <- grepl(
            paste0(
                "a ud|personalmente|le afecta|les afecta|a ti|a ellos mismos|",
                "a t[íi] mismo"
            ),
            xl
        )
        preg <- if (personal) "personal" else "nacional"
        S <- P[P$mes == mes & P$pregunta == preg, ]
        if (!nrow(S)) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next
        }
        r <- S[
            grepl(
                .CIS_ETIQUETA[[tema]], S$problema, ignore.case = TRUE,
                perl = TRUE
            ),
        ]
        if (nrow(r) != 1) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next
        }
        # serie del mismo problema en los barómetros archivados (relativo y en
        # el tiempo)
        Q <- P[
            P$pregunta == preg &
                grepl(
                    .CIS_ETIQUETA[[tema]], P$problema, ignore.case = TRUE,
                    perl = TRUE
                ),
        ]
        Q <- Q[order(Q$mes), ]
        Q <- Q[!duplicated(Q$mes), ]
        tend <- if (nrow(Q) > 1)
            paste0(
                " Serie del CIS (% total que lo cita): ",
                paste(sprintf("%s %s", Q$mes, f1(Q$total)), collapse = "; "),
                "."
            )
        else ""
        rk <- rank(
            -S$total[!grepl("^(Ninguno|N\\.S\\.|N\\.C\\.|Otras)", S$problema)],
            ties.method = "min"
        )
        nomb <- S$problema[
            !grepl("^(Ninguno|N\\.S\\.|N\\.C\\.|Otras)", S$problema)
        ]
        pos_total <- rk[match(r$problema, nomb)]
        pos_prim <- rank(
            -
                S$primero[
                    !grepl("^(Ninguno|N\\.S\\.|N\\.C\\.|Otras)", S$problema)
                ],
            ties.method = "min"
        )[match(r$problema, nomb)]
        base <- sprintf(
            paste0(
                "CIS, barómetro de %s (estudio %s), pregunta espontánea y ",
                "multirrespuesta «principal problema%s»: «%s» lo cita el %s ",
                "%% en alguna de sus tres menciones (primer problema %s %%, ",
                "segundo %s %%, tercero %s %%); puesto %d por menciones ",
                "totales y %d como primer problema."
            ),
            mes, P$estudio[P$mes == mes][1], if (personal)
                " que le afecta personalmente" else
                " de España",
            r$problema, f1(r$total), f1(r$primero), f1(r$segundo),
            f1(r$tercero), pos_total, pos_prim
        )
        mitad <- grepl(
            "m[áa]s de la mitad|la mitad|m[áa]s del 50|mayor[íi]a", xl
        )
        p <- .cd_pcts(xl)
        rango <- regmatches(
            xl,
            regexec(
                paste0(
                    "problema (?:n[úu]mero|n[ºo°]\\.?) (\\d+)|(?:segundo|",
                    "tercer) problema|(?:primer|principal) problema"
                ),
                xl, perl = TRUE
            )
        )[[1]]
        doc <- r$doc[1]
        veredicto <- NA_character_
        dicho <- NA_character_
        vd <- NA_real_
        oficial <- r$total
        medida_txt <- "% que lo cita (suma de las tres menciones)"
        if (mitad && !length(p)) {
            vd <- 50
            dicho <- "más de la mitad"
            veredicto <- if (r$total > 50) "coincide" else "no_coincide"
            porque <- sprintf(
                paste0(
                    "«Más de la mitad» frente al %s %% que cita el problema ",
                    "en alguna de las tres menciones: %s. Como PRIMER ",
                    "problema solo es el %s %%."
                ),
                f1(r$total),
                if (r$total > 50) "supera el 50 %" else "no supera el 50 %",
                f1(r$primero)
            )
        } else if (length(p) == 1) {
            cuota <- .cd_ok_pct(p[[1]], c(r$total, r$primero), cuota = TRUE)
            tol <- .CD$tol_txt
            .CD$tol_txt <- NULL
            col <- if (abs(p[[1]]$v - r$total) <= abs(p[[1]]$v - r$primero))
                "total" else "primero"
            oficial <- r[[col]]
            vd <- p[[1]]$v
            dicho <- paste0(p[[1]]$cif, " %")
            medida_txt <- if (col == "total")
                medida_txt else "% que lo cita como primer problema"
            veredicto <- if (cuota) "coincide" else "no_coincide"
            porque <- sprintf(
                "El %s %% dicho se compara con el %s %% de «%s» (%s). %s",
                p[[1]]$cif, f1(oficial),
                if (col == "total") "total de menciones" else "primer problema",
                r$problema, tol %||% ""
            )
        } else if (length(rango) >= 1 && length(p) == 0) {
            pos <- if (!is.na(rango[2]) && nzchar(rango[2]))
                as.integer(rango[2]) else if (grepl("segundo", rango[1]))
                2L else if (grepl("tercer", rango[1])) 3L else 1L
            veredicto <- if (pos_total == pos || pos_prim == pos)
                "coincide" else "no_coincide"
            dicho <- sprintf("problema número %d", pos)
            vd <- pos
            oficial <- pos_total
            medida_txt <- "puesto por menciones totales"
            porque <- sprintf(
                paste0(
                    "Dice que es el problema número %d: en el CIS es el %d.º ",
                    "por menciones totales y el %d.º como primer problema."
                ),
                pos, pos_total, pos_prim
            )
        } else {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next
        }
        nota <- paste0(
            sprintf(
                "Dice «%s» sobre %s según el CIS%s. ", dicho, tema,
                if (via_ctx) " (el tema sale de las frases vecinas)" else ""
            ),
            base, tend, " Contraste por regla, sin verificar por una persona."
        )
        if (veredicto != "coincide") {
            n[["no_coincide"]] <- n[["no_coincide"]] + 1L
            .CD$log <- rbind(
                .CD$log,
                data.frame(
                    regla = "cis-problemas", id = cand$id[k],
                    estado = "no_coincide", literal = x, nota = nota,
                    ctx = via_ctx, doc = doc, stringsAsFactors = FALSE
                )
            )
            next
        }
        filas <- list(list(
            cifra_dicha = dicho, valor_dicho = vd,
            unidad = if (grepl("puesto", medida_txt)) "puesto"
            else
                "%",
            magnitud = sprintf("%s como problema de España (CIS)", tema),
            serie = "cis_barometro",
            medida = sprintf(
                "CIS, barómetro %s (estudio %s): %s", mes,
                P$estudio[P$mes == mes][1], medida_txt
            ),
            periodo = mes, valor_oficial = oficial,
            valor_inicio = if (nrow(Q) > 1)
                Q$total[1] else
                NA, valor_fin = if (nrow(Q) > 1) Q$total[nrow(Q)] else NA,
            tendencia = if (nrow(Q) > 1)
                cifra_tendencia(stats::setNames(Q$total, Q$mes), 1) else
                NULL, veredicto = "coincide", seguridad = if (via_ctx)
                "media" else "alta", porque = porque, documento_id = doc
        ))
        .cd_w(
            con, cand$id[k], "coincide", doc, nota, autor, "cis-problemas", x,
            via_ctx, filas
        )
        n[["coincide"]] <- n[["coincide"]] + 1L
    }
    message(
        sprintf(
            paste0(
                "CIS, problemas principales: %d frases · %d coinciden · %d no ",
                "coinciden (no escritas) · %d sin regla"
            ),
            nrow(cand), n[["coincide"]], n[["no_coincide"]], n[["sin_regla"]]
        )
    )
    invisible(n)
}
