# =============================================================================
# cargador_local_manual.R  —  ficheros locales bajados A MANO por el usuario
# (Hacienda, SEPE, Seguridad Social municipal)
#
# Esos servidores vetan al robot (Hacienda: robots vacío y consulta dinámica;
# SEPE: niega a agentes de IA; SS municipal: sin enlace en el HTML), así que
# el usuario baja los ficheros y los deja en `fuentes/LOCAL/manual/<serie>/`
# (como los informes IGAE de `fuentes/HACIENDA/manual/`).
#
#   local_cargar_manual(con)  →  1) registra cada fichero con su sha256 (fuente
#   con descubierto_via = 'manual_usuario' y acervo_documento, serie = clave de
#   series.csv);
#                                2) lo lee (CSV con «;» o «,», o Excel) según
#                                   `modelo/contraste/local_manual_formatos.csv`
#                                   (nombres de columna editables);
#                                3) escribe el formato largo
#                                   `data/local/<serie>.csv`: serie, codigo,
#                                   municipio, anyo, mes, metrica, valor,
#                                   documento, fichero.
# Formato alternativo ya normalizado: un CSV llamado `normalizado*.csv` con esas
# columnas (codigo, municipio, anyo, mes, metrica, valor) se toma tal cual.
# Si faltan columnas, no inventa nada: avisa y deja el fichero registrado sin
# leer. Los datos cargados se usan en el relativo (por habitante con el padrón
# del INE,
# en euros constantes con el IPC y como tendencia) cuando una regla los pida;
# hoy solo se cargan y se registran.
# =============================================================================

#' Cargar ficheros locales descargados a mano
#' @param dir carpeta raíz (por defecto `fuentes/LOCAL/manual`)
#' @param seco si TRUE, solo lista lo que haría
#' @export
local_cargar_manual <- function(
    con, dir = file.path(.raiz(), "fuentes/LOCAL/manual"), seco = FALSE
) {
    fm <- utils::read.csv(
        file.path(.raiz(), "modelo/contraste/local_manual_formatos.csv"),
        encoding = "UTF-8", stringsAsFactors = FALSE, na.strings = character(0)
    )
    out <- list()
    dir.create(
        file.path(.raiz(), "data/local"), showWarnings = FALSE, recursive = TRUE
    )
    for (i in seq_len(nrow(fm))) {
        carp <- file.path(dir, fm$carpeta[i])
        if (!dir.exists(carp)) next
        ext <- strsplit(fm$extensiones[i], "\\|")[[1]]
        fs <- list.files(
            carp, full.names = TRUE,
            pattern = paste0("\\.(", paste(ext, collapse = "|"), ")$"),
            ignore.case = TRUE
        )
        for (f in fs) {
            sha <- digest::digest(file = f, algo = "sha256")
            url <- paste0("manual://", fm$serie[i], "/", basename(f))
            doc <- NA_character_
            if (!seco) {
                ya <- DBI::dbGetQuery(
                    con, "SELECT id FROM acervo_documento WHERE url = ?",
                    params = list(url)
                )
                if (nrow(ya)) doc <- ya$id[1] else {
                    fu <- alta_fuente(con, "documento_oficial", url,
                        descubierto_via = "manual_usuario", titulo = paste0(
                            fm$serie[i], " · ", basename(f)
                        ), fecha_captura = .ahora(), sha256 = sha,
                            ruta_archivo = normalizePath(f),
                        notas = paste0(
                            "Descarga manual del usuario · ", fm$serie[i]
                        )
                    )
                    doc <- nuevo_id("aco")
                    .insertar(con, "acervo_documento", c(list(
                        id = doc, organismo = switch(fm$serie[i],
                            hacienda_eell = "Ministerio de Hacienda",
                            sepe_paro_municipal = "SEPE", "Seguridad Social"
                        ),
                        titulo = paste0(fm$serie[i], " · ", basename(
                            f
                        )), serie = fm$serie[
                            i
                        ], url = url, tipo_fuente = "oficial", fuente_id = fu,
                            notas = "Descarga manual del usuario",
                        pagina = NA, disponible = 1L, comprobado_en = .ahora()
                    ), .firma()))
                    message(
                        "Acervo (manual): ", basename(f), " (sha256 ",
                        substr(sha, 1, 12), "…)"
                    )
                }
            }
            t <- tryCatch(
                {
                    if (grepl(
                        "\\.xlsx?$", f, ignore.case = TRUE
                    )) as.data.frame(suppressMessages(readxl::read_excel(
                        f, sheet = if (nzchar(fm$hoja[i])) fm$hoja[i] else 1,
                        .name_repair = "minimal"
                    )))
                    else {
                        z <- utils::read.csv2(
                            f, encoding = "UTF-8", stringsAsFactors = FALSE,
                            check.names = FALSE, colClasses = "character"
                        )
                        if (ncol(z) < 2) z <- utils::read.csv(
                            f, encoding = "UTF-8", stringsAsFactors = FALSE,
                            check.names = FALSE, colClasses = "character"
                        )
                        z
                    }
                },
                error = function(e) NULL
            )
            if (is.null(t)) {
                message("No se pudo leer ", basename(f))
                next
            }
            if (
                grepl("^normalizado", basename(f), ignore.case = TRUE) &&
                    all(c("codigo", "municipio", "anyo", "valor") %in% names(t))
            ) {
                L <- data.frame(
                    serie = fm$serie[i], codigo = t$codigo,
                    municipio = t$municipio, anyo = t$anyo,
                    mes = if ("mes" %in% names(t)) t$mes else NA,
                    metrica = if ("metrica" %in% names(
                        t
                    )) t$metrica else fm$metrica[i],
                    valor = as.numeric(t$valor), stringsAsFactors = FALSE
                )
            } else {
                necesarias <- c(
                    fm$col_codigo[i], fm$col_nombre[i], fm$col_anyo[i],
                    fm$col_valor[i]
                )
                necesarias <- necesarias[nzchar(necesarias)]
                if (!all(necesarias %in% names(t))) {
                    message(
                        "Faltan columnas en ", basename(f), ": ",
                        paste(setdiff(necesarias, names(t)), collapse = ", "),
                        " (ajustar modelo/contraste/local_manual_formatos.csv)"
                    )
                    next
                }
                num <- function(z) suppressWarnings(as.numeric(gsub(
                    ",", ".",
                    gsub("\\.(?=\\d{3})", "", as.character(z), perl = TRUE)
                )))
                L <- data.frame(
                    serie = fm$serie[i], codigo = if (nzchar(fm$col_codigo[
                        i
                    ])) t[[fm$col_codigo[i]]] else NA, municipio = t[[
                        fm$col_nombre[i]
                    ]
                    ], anyo = t[[fm$col_anyo[i]]],
                    mes = if (
                        nzchar(fm$col_mes[i]) &&
                            fm$col_mes[i] %in% names(t)
                    ) t[[fm$col_mes[i]]] else NA, metrica = fm$metrica[
                        i
                    ], valor = num(t[[fm$col_valor[
                        i
                    ]]]), stringsAsFactors = FALSE
                )
            }
            L$documento <- doc
            L$fichero <- basename(f)
            out[[length(out) + 1]] <- L
        }
    }
    if (!length(out)) {
        message("Carga manual local: no hay ficheros en ", dir)
        return(invisible(NULL))
    }
    R <- do.call(rbind, out)
    if (!seco) for (s in unique(R$serie)) utils::write.csv(
        R[R$serie == s, ], file.path(.raiz(), "data/local", paste0(s, ".csv")),
        row.names = FALSE, fileEncoding = "UTF-8"
    )
    message(sprintf(
        "Carga manual local: %d filas de %d ficheros", nrow(R),
        length(unique(R$fichero))
    ))
    invisible(R)
}
