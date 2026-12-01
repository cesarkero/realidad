# =============================================================================
# contraste_transparencia.R  —  Consejo de Transparencia y Buen Gobierno:
# evaluación de los partidos (ICIO) (notas/plan_cifras.md). Regla fija y
# pública, sin modelo de lenguaje.
#
# Fuente: nota de prensa oficial «El Consejo de Transparencia publica los
# resultados de su última evaluación de los seis partidos»
# (23-12-2025; .docx en consejodetransparencia.es, robots.txt libre salvo
# /resultados-de-busqueda y /content/ctbg): tabla con el Índice de
# Cumplimiento de la Información Obligatoria (ICIO, 2025 y 2024),
# recomendaciones formuladas en 2024 y aplicadas. Se archiva con su sha256.
# Una petición al docx, pausa de 3 s, User-Agent del proyecto. Los informes
# completos por partido (6 .docx) quedan «solo a mano» (no hacen falta).
#   contraste_transparencia()  regla:ctbg-icio-v1  «el PSOE tiene un 83 % de
# transparencia», «PP y Vox, un 35 %»
# El ICIO mide la publicidad activa (qué publica el partido en su web), NO las
# recomendaciones aplicadas (7 formuladas, 4 aplicadas, en el PSOE).
# =============================================================================

.TR_URL <-
    paste0("https://consejodetransparencia.es/content/dam/ctransparencia/porta",
            "l-ctbg/evaluacion/evaluacion-de-2025/partidos-pol%C3%ADticos/NP_e",
            "valuacion-partidos.docx")
.TR_PAGINA <-
    paste0("https://consejodetransparencia.es/evaluacion/evaluacion2025/2025/p",
            "artidos-politicos1")
.TR_PARTIDOS <- c(
    "Partido Socialista Obrero Español" = paste0("\\bpsoe\\b|partido ",
            "socialista|socialistas?\\b"),
    "Podemos" = "podemos", "Izquierda Unida" = "izquierda unida|\\biu\\b",
    "Sumar" = "\\bsumar\\b",
    "Partido Popular" = "\\bpp\\b|partido popular|populares\\b",
    "Vox" = "\\bvox\\b|abascal"
)

#' Tabla ICIO de los seis partidos (CTBG, evaluación de 2025), con el documento
#' archivado
#' @export
transparencia_icio <- function(con) {
    id <- .serie_archivar(
        con, "Consejo de Transparencia y Buen Gobierno", .TR_URL,
        paste0(
            "CTBG, nota de prensa de la evaluación de 2025 de los seis ",
            "partidos políticos: ICIO 2025 y 2024, recomendaciones ",
            "formuladas y aplicadas (23-12-2025)"
        ),
        "Evaluación de partidos (CTBG)", "docx", .TR_PAGINA
    )
    ruta <- .of_ruta(con, id)
    tmp <- tempfile("ctbg")
    dir.create(tmp)
    utils::unzip(ruta, files = "word/document.xml", exdir = tmp)
    x <- paste(
        readLines(
            file.path(tmp, "word", "document.xml"),
            warn = FALSE, encoding = "UTF-8"
        ),
        collapse = ""
    )
    x <- gsub("</w:p>", "\n", x)
    x <- gsub("<[^>]+>", "", x)
    L <- trimws(strsplit(x, "\n")[[1]])
    L <- L[nzchar(L)]
    i <- grep("^ICIO obtenido en 2025", L)
    if (!length(i)) stop("CTBG: no se encuentra la tabla ICIO")
    L <- L[(i + 4):length(L)]
    n <- length(L) %/% 5
    num <- function(z) as.numeric(sub(",", ".", z))
    T <- data.frame(
        partido = L[seq(1, by = 5, length.out = n)],
        icio_2025 = num(L[seq(2, by = 5, length.out = n)]),
        icio_2024 = num(L[seq(3, by = 5, length.out = n)]),
        recomendadas = num(L[seq(4, by = 5, length.out = n)]),
        aplicadas = num(L[seq(5, by = 5, length.out = n)]),
        stringsAsFactors = FALSE
    )
    T <- T[!is.na(T$icio_2025), ]
    T$partido <- trimws(T$partido)
    attr(T, "doc") <- id
    T
}

#' Contrastar el ICIO de un partido con el Consejo de Transparencia
#' @export
contraste_transparencia <- function(con, autor = "regla:ctbg-icio-v1") {
    T <- transparencia_icio(con)
    doc <- attr(T, "doc")
    .cd_reset(con, autor)
    cand <- .cd_cand(
        con,
        paste0(
            "consejo de transparencia|[ií]ndice de ",
            "(cumplimiento|transparencia)|\\bicio\\b|partido m[áa]s ",
            "transparente|grado de cumplimiento"
        ),
        cifra = "%|por ciento", ctx = FALSE
    )
    # frase con partido y porcentaje cuyo CONTEXTO (±4 frases)
    # nombra al Consejo de Transparencia («El PP está en el 34 %.» tras «el
    # Consejo de Transparencia afirma…»)
    c2 <- .mk_cand(con, "%|por ciento")
    c2 <- c2[!(
        c2$id %in% cand$id) & nchar(
        c2$literal
    ) <= 200 & grepl(paste(.TR_PARTIDOS, collapse = "|"),
        c2$literal, ignore.case = TRUE, perl = TRUE
    ), ]
    if (nrow(c2)) {
        cx <- .cd_contexto(con, c2$id, 4L)
        ok <- grepl("consejo de transparencia", cx, ignore.case = TRUE)
        if (any(ok)) {
            c2 <- c2[ok, ]
            c2$ctx <- ""
            c2$via_ctx <- FALSE
            k0 <- c("id", "literal", "emision", "ctx", "via_ctx")
            cand <- rbind(cand[, k0], c2[, k0])
        }
    }
    n <- c(coincide = 0L, otra = 0L, no_coincide = 0L, sin_regla = 0L)
    f1 <- function(x) .c2_fmt(x, 1)
    for (k in seq_len(nrow(cand))) {
        x <- cand$literal[k]
        xl <- tolower(x)
        em <- as.Date(cand$emision[k])
        .CD$tol_txt <- NULL
        if (em < as.Date("2025-12-23") ||
            grepl(
                .C2_ENCUESTA, xl, perl = TRUE
            ) || grepl(.C2_PROMESA, xl, perl = TRUE)) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next
        }
        p <- .cd_pcts(xl)
        if (length(p) < 1) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next
        }
        ctx <- tolower(.cd_contexto(con, cand$id[k], 4L)[[1]])
        txt <- paste(xl, ctx)
        pa <- names(
            .TR_PARTIDOS
        )[vapply(.TR_PARTIDOS, function(z) grepl(z, xl, perl = TRUE), NA)]
        via_ctx <- FALSE
        if (!length(pa)) {
            pa <- names(
                .TR_PARTIDOS
            )[vapply(.TR_PARTIDOS, function(z) grepl(z, ctx, perl = TRUE), NA)]
            via_ctx <- TRUE
        }
        pa <- pa[pa %in% T$partido]
        if (!length(pa) ||
            !grepl(
                "consejo de transparencia|transparen|icio|cumplimiento", txt
            )) {
            n[["sin_regla"]] <- n[["sin_regla"]] + 1L
            next
        }
        ok_p <- lapply(
            p,
            function(pp) pa[vapply(
                pa,
                function(z) .cd_ok_pct(
                    pp, T$icio_2025[T$partido == z], cuota = TRUE
                ),
                NA
            )]
        )
        hit <- unique(unlist(ok_p))
        if (!length(hit) || any(lengths(ok_p) == 0)) {
            n[["no_coincide"]] <- n[["no_coincide"]] + 1L
            next
        }
        cifras_txt <- paste(
            vapply(p, function(pp) paste0(pp$cif, " %"), ""), collapse = " y "
        )
        tab <- paste(
            sprintf(
                "%s %s %% (2025) frente a %s %% (2024)",
                T$partido[T$partido %in% pa],
                f1(T$icio_2025[T$partido %in% pa]),
                f1(T$icio_2024[T$partido %in% pa])
            ),
            collapse = "; "
        )
        tol_txt <- .CD$tol_txt
        .CD$tol_txt <- NULL
        recom <- grepl("recomendaci", xl)
        base <- sprintf(
            paste0(
                "Dice %s sobre el Consejo de Transparencia%s. CTBG, ",
                "evaluación de 2025 (nota de prensa de 23-12-2025): ICIO, ",
                "Índice de Cumplimiento de la Información Obligatoria ",
                "(publicidad activa en la web del partido): %s. ",
                "Tolerancia: la de las cuotas (decisión de 2026-11-20: ±5 ",
                "puntos desde el 20 %%).%s"
            ),
            cifras_txt,
            if (via_ctx) " (partido tomado de las frases vecinas)" else "", tab,
            if (via_ctx)
                paste0(
                    " La frase no nombra al partido: se identifica por el ",
                    "que cita el contexto y cuyo ICIO encaja con la cifra."
                ) else ""
        )
        if (recom) {
            r <- T[T$partido %in% hit[1], ]
            nota <- paste0(
                base,
                sprintf(
                    paste0(
                        " Pero la frase habla del cumplimiento de las ",
                        "RECOMENDACIONES: el ICIO mide otra cosa (la ",
                        "publicación de información obligatoria). ",
                        "Recomendaciones del Consejo en 2024 aplicadas ",
                        "por %s: %d de %d (%s %%). Otra magnitud. ",
                        "Contraste por regla, sin verificar por una ",
                        "persona."
                    ),
                    r$partido, as.integer(r$aplicadas),
                    as.integer(r$recomendadas),
                    f1(100 * r$aplicadas / r$recomendadas)
                )
            )
            if (!isTRUE(getOption("realidad.cd_seco", FALSE)))
                afirmacion_contrastar(
                    con, cand$id[k], "otra_magnitud", doc, nota, autor = autor,
                    cifras = list(list(
                        cifra_dicha = cifras_txt,
                        valor_dicho = p[[1]]$v, unidad = "%", magnitud = paste0(
                            "cumplimiento de las recomendaciones del ",
                            "Consejo de Transparencia"
                        ), serie = "ctbg_icio", medida = paste0(
                            "CTBG, recomendaciones aplicadas / formuladas ",
                            "(evaluación 2025)"
                        ),
                        periodo = "2025",
                        valor_oficial = round(
                            100 * r$aplicadas / r$recomendadas, 1
                        ),
                        veredicto = "otra_magnitud", seguridad = "alta",
                        porque = sprintf(
                            paste0(
                                "El 83 %% es el ICIO (publicidad activa), ",
                                "no el cumplimiento de recomendaciones ",
                                "(%d de %d)."
                            ),
                            as.integer(r$aplicadas), as.integer(r$recomendadas)
                        ),
                        documento_id = doc
                    ))
                )
            .CD$log <- rbind(
                .CD$log,
                data.frame(
                    regla = "ctbg-icio", id = cand$id[k],
                    estado = "otra_magnitud", literal = x, nota = nota,
                    ctx = via_ctx, doc = doc, stringsAsFactors = FALSE
                )
            )
            n[["otra"]] <- n[["otra"]] + 1L
            next
        }
        nota <- paste0(
            base, " Contraste por regla, sin verificar por una persona."
        )
        .CD$tol_txt <- NULL
        filas <- lapply(hit, function(z) {
            r <- T[T$partido == z, ]
            list(
                cifra_dicha = cifras_txt,
                valor_dicho = p[[1]]$v, unidad = "%", magnitud = sprintf(
                    "ICIO de %s", z
                ), serie = "ctbg_icio", medida = sprintf(
                    "CTBG, ICIO 2025 de %s", z
                ), periodo = "2025", valor_oficial = r$icio_2025,
                valor_inicio = r$icio_2024, valor_fin = r$icio_2025,
                tendencia = cifra_tendencia(
                    c(`2024` = r$icio_2024, `2025` = r$icio_2025), 1
                ),
                veredicto = "coincide",
                seguridad = if (via_ctx) "media" else "alta",
                porque = sprintf(
                    paste0(
                        "La cifra dicha encaja con el ICIO 2025 de %s (%s ",
                        "%%); en 2024 era %s %%. Solo dos evaluaciones ",
                        "(2024 y 2025): no hay tendencia larga."
                    ),
                    z, f1(r$icio_2025), f1(r$icio_2024)
                ),
                documento_id = doc
            )
        })
        .cd_w(
            con, cand$id[k], "coincide", doc, nota, autor, "ctbg-icio", x,
            cifras = filas
        )
        n[["coincide"]] <- n[["coincide"]] + 1L
    }
    message(sprintf(
        paste0(
            "CTBG, ICIO de los partidos: %d frases · %d coinciden · %d ",
            "otra magnitud · %d no coinciden (no escritas) · %d sin regla"
        ),
        nrow(cand), n[["coincide"]], n[["otra"]],
        n[["no_coincide"]], n[["sin_regla"]]
    ))
    invisible(n)
}
