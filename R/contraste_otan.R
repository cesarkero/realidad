# =============================================================================
# contraste_otan.R  —  Gasto en defensa en % del PIB (OTAN)
# (sin verificar)
#
# regla:otan-defensa-v1: «<país> gasta/invierte un N % del PIB en defensa»
# frente a la Tabla 3 de «Defence Expenditure of NATO Countries (2014-2025)»
# (OTAN, corte 3-6-2025; 2024 y 2025 son estimaciones; PIB real a precios de
# 2021), archivada con sha256 (clave nato_defensa en series.csv). La edición
# 2026 también está archivada, pero su PDF es una imagen sin texto: queda
# pendiente de OCR (no se usa).
# Solo frases con un país miembro, «defensa/militar/seguridad», una cifra en %
# y un verbo de gasto actual; fuera objetivos y compromisos («llegar al 5 %»,
# «cumbre», «exige»), años distintos de 2014-2025 y otros porcentajes.
# Tolerancia de cuotas (tolerancia_cuota: ±5 % relativo por debajo del 20 %).
# «el país que más…»: debe ser también el primero de la OTAN ese año.
# En relativo: es ya % del PIB; se añade la variación de 2018 al último año y
# el valor de la OTAN en su conjunto. Modo seco: options(realidad.cd_seco).
# =============================================================================

.OT_PAIS <- c(
    "Espa[ñn]a" = "Spain", "Polonia" = "Poland*", "Alemania" = "Germany*",
    "Francia" = "France", "Italia" = "Italy", "Portugal" = "Portugal",
    "Estados Unidos|EEUU|EE\\.UU" = "United States",
    "Reino Unido" = "United Kingdom", "Grecia" = "Greece",
    "Lituania" = "Lithuania*", "Letonia" = "Latvia*", "Estonia" = "Estonia*",
    "B[ée]lgica" = "Belgium", "Canad[áa]" = "Canada",
    "Pa[ií]ses Bajos|Holanda" = "Netherlands", "Turqu[ií]a" = "Türkiye",
    "Dinamarca" = "Denmark*", "Noruega" = "Norway*", "Suecia" = "Sweden*",
    "Finlandia" = "Finland", "Rumania|Ruman[ií]a" = "Romania*")

.ot_tabla <- function(con) {
    d <- DBI::dbGetQuery(con, "SELECT d.id, d.url, f.ruta_archivo r, f.sha256
        FROM acervo_documento d JOIN fuente f ON f.id = d.fuente_id WHERE
        d.url LIKE '%finance/def-exp-2025-en.pdf'")
    if (!nrow(d) || !file.exists(d$r)) return(NULL)
    x <- pdftools::pdf_text(d$r)
    pg <- x[grepl("Table 3: Defence expenditure as a share of GDP", x)][1]
    l <- unlist(strsplit(pg, "\n"))
    fin <- which(grepl("Annual real change", l))[1]
    l <- l[seq_len(fin - 1L)]
    h <- l[grepl("2014.*2025e", l)][1]
    anios <- as.integer(regmatches(h, gregexpr("20\\d\\d", h))[[1]])
    f <- do.call(rbind, lapply(l, function(z) {
        p <- trimws(strsplit(trimws(z), "\\s{2,}\\|?\\s*|\\s\\|\\s")[[1]])
        p <- trimws(unlist(strsplit(trimws(z), "\\s*\\|\\s*|\\s{2,}")))
        if (length(p) != length(anios) + 1L) return(NULL)
        v <- suppressWarnings(as.numeric(p[-1]))
        data.frame(pais = p[1], anio = anios, valor = v)
    }))
    list(t = f, doc = d$id, url = d$url, sha = d$sha256)
}

#' Gasto en defensa en % del PIB frente a la OTAN
#' @export
contraste_otan <- function(con, autor = "regla:otan-defensa-v2") {
    .mk_reset(con, autor)
    T <- .ot_tabla(con)
    if (is.null(T)) return(invisible(0L))
    a <- DBI::dbGetQuery(con, "SELECT a.id, a.literal,
        substr(COALESCE(p.publicado_en, a.fecha_dicho, a.creado_en), 1, 10)
        AS emision FROM afirmacion a
        LEFT JOIN transcripcion tr ON tr.id = substr(a.origen_id, 1,
            instr(a.origen_id, '#') - 1)
        LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id WHERE
        a.tipo IN ('dato', 'hecho') AND a.origen_tipo != 'comentario_yt' AND
        a.verificado_por IS NULL AND (a.literal LIKE '%defensa%' OR
        a.literal LIKE '%militar%') AND (a.estado = 'pendiente' OR
        a.contrastado_por IS NULL OR a.contrastado_por LIKE 'regla:triaje%' OR
        a.contrastado_por LIKE 'regla:sin-%')")
    a <- a[!duplicated(a$id), ]
    a$literal <- .norm_miles(a$literal)
    n <- 0L
    for (k in seq_len(nrow(a))) {
        x <- a$literal[k]
        if (nchar(x) > 380) next
        # v2: compromisos firmados, décadas y varias cifras decimales no son
        # el gasto de un año
        if (grepl(paste0("firm|d[ée]cadas?|hist[óo]ric|siempre|nunca|media ",
            "de|a lo largo"), x, ignore.case = TRUE, perl = TRUE) ||
            length(gregexpr("\\d,\\d", x)[[1]]) > 1 &&
                gregexpr("\\d,\\d", x)[[1]][1] > 0) next
        p <- regmatches(x, gregexpr("(?<![\\d.,])\\d+(?:[.,]\\d+)?(?=\\s?%)", x,
            perl = TRUE))[[1]]
        if (length(p) != 1L) next
        if (!grepl("PIB", x)) next
        if (grepl(paste0("objetivo|compromiso|cumbre|hasta el|llegar|alcanzar|",
            "elevar|subir|aumentar|exig|sanci|expuls|castig|prometi|debe|",
            "deber|quer|propon|pide|piden|\\bsi\\b|para el|en 20(2[6-9]|3)|",
            "obliga|alcance|necesit|tien\\w+ que|superar|supera|incrementar|",
            "responsabilidad|seg[úu]n informe|cumpla|cumplir"), x,
            ignore.case = TRUE, perl = TRUE)) next
        if (!grepl("gasta|invierte|dedica|destina|gasto|inversi[óo]n|",
            x, ignore.case = TRUE)) next
        pc <- regexpr("(?<![\\d.,])\\d+(?:[.,]\\d+)?(?=\\s?%)", x, perl = TRUE)[[1]]
        vent <- substr(x, max(1, pc - 100), pc + 60)
        if (!grepl("defensa|militar|seguridad", substr(x, max(1, pc - 60),
            pc + 60), ignore.case = TRUE)) next
        pais <- unname(.OT_PAIS)[vapply(names(.OT_PAIS), function(r)
            grepl(paste0("\\b(", r, ")\\b"), substr(x, 1, pc), perl = TRUE), NA)]
        if (length(pais) != 1L) next
        yr <- regmatches(x, regexpr("(?<!\\d)20[12]\\d(?!\\d)", x, perl = TRUE))
        # periodo: el año que cita la frase; «hace N años» y «el año pasado»
        # respecto a la fecha en que se dijo; si no, el año en que se dijo
        # (nunca uno posterior: la tabla llega a 2025)
        ye <- as.integer(substr(a$emision[k], 1, 4))
        hace <- regmatches(x, regexec(paste0("hace (un|una|dos|tres|cuatro|",
            "cinco|seis|siete|ocho|nueve|diez|\\d+) a[ñn]os?"), x,
            ignore.case = TRUE))[[1]]
        nums <- c(un = 1, una = 1, dos = 2, tres = 3, cuatro = 4, cinco = 5,
            seis = 6, siete = 7, ocho = 8, nueve = 9, diez = 10)
        anio <- if (length(yr)) as.integer(yr) else if (length(hace))
            ye - as.integer(if (grepl("^\\d", hace[2])) hace[2] else
                nums[tolower(hace[2])]) else if (grepl(paste0("el a[ñn]o ",
                "pasado"), x, ignore.case = TRUE)) ye - 1L else ye
        if (anio > ye) next
        if (!anio %in% 2014:2025) next
        f <- T$t[T$t$pais == pais & T$t$anio == anio, ]
        if (!nrow(f) || is.na(f$valor)) next
        v <- as.numeric(sub(",", ".", p))
        cmp <- tolerancia_cuota(v, f$valor, grepl(.TOL_APROX, tolower(x),
            perl = TRUE))
        ok <- cmp$ok
        # «el 1 %» (cifra entera) frente a 1,14: redondeada coincide
        if (v == round(v) && round(f$valor) == v) ok <- TRUE
        rank_txt <- ""
        if (grepl("que m[áa]s|el m[áa]s|la que m[áa]s", x, ignore.case = TRUE)) {
            u <- T$t[T$t$anio == anio & !grepl("NATO", T$t$pais) &
                !is.na(T$t$valor), ]
            top <- u$pais[which.max(u$valor)]
            ok <- ok && identical(top, pais)
            rank_txt <- sprintf(" Primero de la OTAN ese año: %s (%s %%).",
                sub("\\*", "", top), format(max(u$valor), decimal.mark = ","))
        }
        e18 <- T$t$valor[T$t$pais == pais & T$t$anio == 2018]
        nt <- T$t$valor[T$t$pais == "NATO Total" & T$t$anio == anio]
        est <- if (anio >= 2024) " (estimación de la OTAN)" else ""
        nota <- sprintf(paste0(
            "Porque la OTAN (Defence Expenditure of NATO Countries, corte ",
            "3-6-2025, %s, sha256 %s) da para %s en %d un gasto en defensa ",
            "del %s %% del PIB real%s; la frase dice %s %% (%s). En relativo: ",
            "es ya %% del PIB; en 2018 era el %s %% y el conjunto de la OTAN ",
            "tiene el %s %% en %d.%s ",
            "Regla otan-defensa-v2, sin verificar por una persona."),
            T$url, substr(T$sha, 1, 12), sub("\\*", "", pais), anio,
            format(f$valor, decimal.mark = ","), est, p,
            if (isTRUE(ok)) "dentro de la tolerancia" else
                "fuera de la tolerancia", format(e18, decimal.mark = ","),
            format(nt, decimal.mark = ","), anio, rank_txt)
        .d4_w(con, a$id[k], if (isTRUE(ok)) "coincide" else "no_coincide",
            T$doc, nota, autor, list(list(
                cifra_dicha = paste0(p, " %"), valor_dicho = v, unidad = "% PIB",
                magnitud = paste0("gasto en defensa de ", sub("\\*", "", pais)),
                serie = "nato_defensa", periodo = as.character(anio),
                valor_oficial = f$valor, veredicto = if (isTRUE(ok))
                    "coincide" else "no_coincide", seguridad = "media",
                porque = cmp$texto)), x)
        n <- n + 1L
    }
    message("OTAN: ", n, " frases")
    invisible(n)
}
