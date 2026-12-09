# =============================================================================
# contraste_sisle.R  —  Lista de espera quirúrgica del SNS (SISLE-SNS)
# (sin verificar)
#
# regla:sisle-v1: pacientes en lista de espera quirúrgica (total SNS o una
# comunidad) y tiempo medio de espera en días, frente a los informes del
# Ministerio de Sanidad archivados con sha256 (clave sanidad_sisle en
# modelo/fuentes/series.csv). Descarga: ver .SISLE_PDF (robots.txt de
# sanidad.gob.es permite la ruta; User-Agent del proyecto, pausa de 5 s).
#
# Solo frases con «lista(s) de espera» y una palabra de cirugía (quirúrgica,
# operación, cirugía, operado, intervención), sin dependencia, residencia,
# trasplante ni consultas. Una cifra de pacientes (≥ 10.000) y, si la hay, «N
# días»; periodo: el año que diga la frase (diciembre) o el último informe.
# Comunidad: la que nombre la frase; sin comunidad, total del SNS. Tolerancia
# común (±5 %, ±10 % con «casi», desigualdad con «más de»).
# En relativo: por 1.000 habitantes (propia tabla del informe), evolución
# frente al año anterior y marca de 2008/2020 no aplicable (serie desde 2018).
# Modo seco: options(realidad.cd_seco = TRUE).
# =============================================================================

.SISLE_PDF <- c(
    "2025-12" = "LISTAS_PUBLICACION_Dic_2025_rectificado.pdf",
    "2025-06" = "LISTAS_PUBLICACION_jun25.pdf",
    "2024-12" = "LISTAS_PUBLICACION_dic2024.pdf",
    "2023-12" = "LISTAS_PUBLICACION_dic2023.pdf",
    "2018-12" = "LLEE_SNS_IndicadoresResumen_Diciembre2018.pdf")

.SISLE_CCAA <- c(
    "ANDALUCÍA" = "Andaluc[ií]a", "ARAGON" = "Arag[oó]n",
    "PDO DE ASTURIAS" = "Asturias", "BALEARES" = "Baleares",
    "CANARIAS" = "Canarias", "CANTABRIA" = "Cantabria",
    "CASTILLA Y LEON" = "Castilla y Le[oó]n",
    "CASTILLA-LA MANCHA" = "Castilla-La Mancha|Castilla La Mancha",
    "CATALUÑA" = "Catalu[ñn]a", "COMUNIDAD VALENCIANA" =
        "Comunidad Valenciana|Valencia", "EXTREMADURA" = "Extremadura",
    "GALICIA" = "Galicia", "MADRID" = "Madrid", "MURCIA" = "Murcia",
    "C. FORAL DE NAVARRA" = "Navarra", "PAÍS VASCO" = "Pa[ií]s Vasco|Euskadi",
    "RIOJA" = "La Rioja")

.SISLE_ESP <- paste0("listas? de espera|esperando (?:una |la )?(?:operaci|",
    "intervenci|cirug)")

.sisle_num <- function(z) as.numeric(sub(",", ".", gsub("\\.", "", z)))

# Total SNS de cada informe y, del último, tabla por comunidad
.sisle_datos <- function(con) {
    d <- DBI::dbGetQuery(con, "SELECT d.id, d.url, f.ruta_archivo r, f.sha256
        FROM acervo_documento d JOIN fuente f ON f.id = d.fuente_id
        WHERE d.url LIKE '%inforRecopilaciones/docs/%'")
    tot <- list(); ccaa <- NULL
    for (p in names(.SISLE_PDF)) {
        i <- which(basename(d$url) == .SISLE_PDF[[p]])
        if (!length(i) || !file.exists(d$r[i])) next
        x <- tryCatch(pdftools::pdf_text(d$r[i]), error = function(e) NULL)
        if (is.null(x)) next
        l <- unlist(strsplit(paste(x[1:4], collapse = "\n"), "\n"))
        t <- l[grepl("^\\s*\\|?\\s*TOTAL\\s", l)][1]
        v <- .sisle_num(regmatches(t, regexpr("\\d{1,3}(\\.\\d{3})+", t)))
        tot[[p]] <- list(valor = v, doc = d$id[i], url = d$url[i],
            sha = d$sha256[i])
        if (p == "2025-12") {
            for (pg in x[6:10]) {
                ll <- unlist(strsplit(pg, "\n"))
                if (!any(grepl("Distribuci[óo]n por comunidades", ll))) next
                z <- do.call(rbind, lapply(names(.SISLE_CCAA), function(n) {
                    q <- ll[grepl(paste0("^\\s*", n, "\\s{2,}\\d"), ll)][1]
                    if (is.na(q)) return(NULL)
                    nn <- unlist(regmatches(q, gregexpr(
                        "\\d{1,3}(?:\\.\\d{3})+|\\d+(?:,\\d+)?", q,
                        perl = TRUE)))
                    data.frame(ccaa = n, pacientes = .sisle_num(nn[1]),
                        tasa = .sisle_num(nn[2]),
                        dias = .sisle_num(nn[length(nn)]))
                }))
                ccaa <- z
                break
            }
        }
    }
    list(total = tot, ccaa = ccaa)
}

.sisle_cand <- function(con) {
    a <- DBI::dbGetQuery(con, "SELECT a.id, a.literal,
            substr(COALESCE(p.publicado_en,
                    a.fecha_dicho, a.creado_en), 1, 10) emision
        FROM afirmacion a
        LEFT JOIN transcripcion tr ON tr.id = substr(a.origen_id, 1,
            instr(a.origen_id, '#') - 1)
        LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id
        WHERE a.tipo IN ('dato', 'hecho') AND a.origen_tipo != 'comentario_yt'
            AND a.verificado_por IS NULL AND a.literal LIKE '%espera%' AND
            (a.estado = 'pendiente' OR a.contrastado_por IS NULL OR
            a.contrastado_por LIKE 'regla:triaje%' OR
            a.contrastado_por LIKE 'regla:sin-%' OR
            a.contrastado_por = 'regla:sisle-v1')")
    a[!duplicated(a$id) & grepl(.SISLE_ESP, a$literal, ignore.case = TRUE,
        perl = TRUE) &
        grepl("quir[úu]rgic|operaci[óo]n|cirug|operad|intervenci", a$literal,
            ignore.case = TRUE) &
        !grepl("dependencia|residencia|trasplante|consultas?|especialista|\\bcita",
            a$literal, ignore.case = TRUE), ]
}

#' Lista de espera quirúrgica del SNS frente a SISLE-SNS
#' @export
contraste_sisle <- function(con, autor = "regla:sisle-v1") {
    .mk_reset(con, autor)
    S <- .sisle_datos(con)
    if (!length(S$total)) return(invisible(0L))
    a <- .sisle_cand(con)
    n <- 0L
    for (k in seq_len(nrow(a))) {
        x <- a$literal[k]
        if (nchar(x) > 450 || grepl("%", x)) next
        m <- regmatches(x, gregexpr(
            "(?<![\\d.,])\\d{1,3}(?:\\.\\d{3})+(?![\\d])", x, perl = TRUE))[[1]]
        v <- unique(.sisle_num(m))
        v <- v[v >= 10000]
        if (length(v) != 1L) next
        dias <- regmatches(x, regexpr("(?<![\\d.,])\\d{2,3}(?= d[ií]as)", x,
            perl = TRUE))
        # la frase no puede nombrar otra magnitud grande sin comparar
        if (grepl("\\bmill[óo]n", x, ignore.case = TRUE)) next
        anio <- regmatches(x, regexpr("20[12]\\d", x))
        per <- if (length(anio)) paste0(anio, "-12") else "2025-12"
        if (!per %in% names(S$total)) next
        if (grepl("junio|primer semestre", x, ignore.case = TRUE)) next
        pos0 <- regexpr(m[1], x, fixed = TRUE)[[1]]
        ven <- substr(x, max(1, pos0 - 70), pos0 + nchar(m[1]) + 70)
        reg <- names(.SISLE_CCAA)[vapply(.SISLE_CCAA, function(r)
            grepl(paste0("\\b(", r, ")\\b"), ven, perl = TRUE), NA)]
        if (length(reg) > 1L) next
        if (length(reg) == 1L && per != "2025-12") next
        t <- S$total[[per]]
        if (length(reg)) {
            f <- S$ccaa[S$ccaa$ccaa == reg, ]
            if (!nrow(f)) next
            ofi <- f$pacientes; etq <- paste0("comunidad: ", reg)
        } else {
            ofi <- t$valor; etq <- "total del SNS"
        }
        # relación («más de», «menos de») solo con las palabras junto a la
        # cifra; la cifra debe estar a menos de 70 caracteres de «espera»
        pos <- regexpr(m[1], x, fixed = TRUE)[[1]]
        pe <- gregexpr(.SISLE_ESP, x, ignore.case = TRUE, perl = TRUE)[[1]]
        if (!any(abs(pe - pos) <= 70)) next
        ctx <- substr(x, max(1, pos - 30), pos + nchar(m[1]))
        cmp <- tolerancia_comparar(v, ofi, ctx, tolerancia_pos(ctx, v))
        nac <- grepl(paste0("Espa[ñn]a|nuestro pa[ií]s|\\bSNS\\b|Sistema ",
            "Nacional|nacional|espa[ñn]oles"), x, perl = TRUE)
        # «más de N» con N muy por debajo del oficial no dice nada
        if (cmp$rel == ">" && cmp$ok && ofi > 1.15 * v) next
        if (!cmp$ok && !length(reg) && !nac) next
        ok <- cmp$ok
        okd <- NA
        if (length(dias)) {
            if (!length(reg)) next
            okd <- abs(as.numeric(dias) - f$dias) / f$dias <= 0.05 + 1e-9
            ok <- ok && okd
        }
        prev <- S$total[[paste0(as.integer(sub("-.*", "", per)) - 1, "-12")]]
        rel <- if (!is.null(prev)) sprintf(paste0(" Evolución del total SNS: %s pacientes en ",
            "dic. %s frente a %s un año antes (%+.1f %%).%s"),
            format(t$valor, big.mark = ".", decimal.mark = ","), sub("-.*",
            "", per), format(prev$valor, big.mark = ".", decimal.mark = ","),
            100 * (t$valor / prev$valor - 1), "") else ""
        tasa <- if (length(reg)) sprintf(" Tasa de la comunidad: %s por 1.000 ",
            format(f$tasa, decimal.mark = ",")) else ""
        nota <- sprintf(paste0(
            "Porque el informe SISLE-SNS del Ministerio de Sanidad a 31-%s ",
            "(%s, sha256 %s) da %s pacientes en lista de espera quirúrgica ",
            "estructural (%s)%s; la frase dice %s (%s). %s.%s%s Fuente ",
            "oficial agregada con datos de cada comunidad (RD 605/2003). ",
            "Regla sisle-v1, sin verificar por una persona."),
            sub("(\\d+)-(\\d+)", "\\2-\\1", per), t$url, substr(t$sha, 1, 12),
            format(ofi, big.mark = ".", decimal.mark = ",",
            scientific = FALSE), etq,
            if (length(dias)) sprintf(" y %s días de espera media", format(
            f$dias)) else "", format(v, big.mark = ".", decimal.mark = ",",
            scientific = FALSE),
            if (isTRUE(ok)) "dentro de la tolerancia" else
                "fuera de la tolerancia", cmp$motivo, rel, tasa)
        .d4_w(con, a$id[k], if (isTRUE(ok)) "coincide" else "no_coincide",
            t$doc, nota, autor, list(list(
                cifra_dicha = format(v, big.mark = ".", decimal.mark = ",",
                    scientific = FALSE),
                valor_dicho = v,
                unidad = "pacientes", magnitud = paste0("lista de espera ",
                "quirúrgica (", etq, ")"), serie = "sanidad_sisle",
                periodo = per, valor_oficial = ofi, veredicto = if (isTRUE(ok))
                    "coincide" else "no_coincide", seguridad = "media",
                porque = cmp$motivo)), x)
        n <- n + 1L
    }
    message("SISLE: ", n, " frases")
    invisible(n)
}
