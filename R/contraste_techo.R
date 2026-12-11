# =============================================================================
# contraste_techo.R  —  reglas v4 del SMI (2026-12-11, asistente:claude)
#
# Recoge lo que regla:smi-v3 deja pendiente porque sus guardas son estrictas:
# subidas acumuladas («un 66 % en los últimos cinco años»), subidas anuales
# («subimos el SMI un 5,3 %») y cuantías («hasta los 1.184 euros») dichas
# antes de marzo o con «subir» en la frase. Serie: modelo/contraste/smi_boe.csv
# (BOE, un RD por año). Con los mismos datos, el mismo resultado.
# Modo seco: contraste_smi_v4(con, escribir = FALSE) devuelve el veredicto
# de cada frase sin tocar la base. Motivos de lo que no resuelve, en
# contraste_descarte (solo con escribir = TRUE).
# =============================================================================

.SMI4 <- "regla:smi-v4"

.smi4_serie <- function() {
    h <- utils::read.csv(file.path(.raiz(), "modelo/contraste/smi_boe.csv"),
        stringsAsFactors = FALSE, encoding = "UTF-8")
    h[order(h$anio), ]
}

# SMI vigente un año (el RD de enero; 2021: 965 desde septiembre)
.smi4_valor <- function(h, y) h$euros_mes[match(y, h$anio)]

.smi4_num <- function(x) as.numeric(sub(",", ".", gsub("\\.", "", x)))

.smi4_nums <- c(uno = 1, dos = 2, tres = 3, cuatro = 4, cinco = 5, seis = 6,
    siete = 7, ocho = 8, nueve = 9, diez = 10)

#' Frases pendientes del SMI con su fecha de emisión
.smi4_pendientes <- function(con) {
    a <- DBI::dbGetQuery(con, "
        SELECT a.id, a.literal, substr(COALESCE(p.publicado_en,
                a.fecha_dicho, a.creado_en), 1, 10) AS emision
        FROM afirmacion a
        JOIN afirmacion_grupo g ON g.afirmacion_id = a.id
        LEFT JOIN transcripcion tr ON tr.id = substr(a.origen_id, 1,
            instr(a.origen_id, '#') - 1)
        LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id
        WHERE g.indicador = 'salario mínimo' AND a.estado = 'pendiente' AND
            a.contrastado_por IS NULL AND a.tipo = 'dato'")
    a[!duplicated(a$id), ]
}

# Veredicto de una frase. Devuelve list(estado, motivo, nota) o motivo solo.
.smi4_juzgar <- function(x, emision, h, ficha = NULL) {
    xl <- tolower(.norm_miles(x))
    sin <- function(m) list(estado = NA_character_, motivo = m, nota = "")
    if (!is.null(ficha)) {  # indicador, cifra, unidad y año: de la ficha
        if (!ficha$ok) return(sin(ficha$motivo))
        if (ficha$indicador != "salario mínimo")
            return(sin("la ficha no es del SMI"))
        if (!ficha$unidad %in% c("porcentaje", "euros", "euros_mes"))
            return(sin("unidad incompatible con el SMI"))
    } else if (!grepl("salario m[íi]nimo|\\bsmi\\b", xl))
        return(sin("no nombra el SMI"))
    if (is.na(emision) || nchar(emision) < 10)
        return(sin("sin fecha de emisión"))
    y <- if (!is.null(ficha) && !is.na(ficha$anio)) ficha$anio else
        as.integer(substr(emision, 1, 4))
    # propuestas, deseos y futuro
    fut <- paste0("\\b(vamos a subir|subiremos|subir[áa]n?|subir[íi]a|hay que ",
        "subir|queremos|quer[íi]a|propon|propuesta|pid[eo]|reclam|deber[íi]a|",
        "exig|si gano|si ganamos|pr[óo]ximo a[ñn]o|a[ñn]o que viene|2027|",
        "2028|prev[ée]|se situar|alcanzar[áa]|objetivo|llegar a|brutos|netos?",
        "|paro|desempleo|pensi[óo]n|alquiler|n[óo]mina|argentina|europa|",
        "franc|aleman|portug)")
    if (grepl(fut, xl, perl = TRUE))
        return(sin("propuesta, futuro u otro concepto"))
    if (grepl(paste0("mujer|hombre|beneficiari|perciben|t[ée]rminos reales|",
        "\\breales\\b|cotiz|ocupad|trabajadores que|j[óo]venes|joven|",
        "\\d+\\s*(%|por ciento)\\s+de\\s+(los|las)\\s"), xl, perl = TRUE))
        return(sin("otra magnitud (perfil, términos reales)"))
    pc <- regmatches(xl, gregexpr("\\d+(,\\d+)?(?=\\s*(%|por ciento))", xl,
        perl = TRUE))[[1]]
    pc <- .smi4_num(pc)
    eu <- regmatches(xl, gregexpr(paste0("\\d\\.?\\d{3}(,\\d+)?(?=\\s*euros)|",
        "(?<=hasta los |de los |a los |en los |en )\\d\\.?\\d{3}\\b|\\d{3}(?=",
        "\\s+euros)"), xl, perl = TRUE))[[1]]
    eu <- .smi4_num(eu)
    if (!is.null(ficha)) {
        pc <- if (ficha$unidad == "porcentaje") ficha$valor else numeric(0)
        eu <- if (ficha$unidad == "porcentaje") numeric(0) else ficha$valor
    }
    # la cifra debe estar pegada a «salario mínimo»/«SMI» (120 caracteres)
    pos <- gregexpr("salario m[íi]nimo|\\bsmi\\b", xl, perl = TRUE)[[1]]
    cerca <- function(txt) {
        r <- gregexpr(txt, xl, fixed = TRUE)[[1]]
        r[r > 0] -> r
        length(r) > 0 &&
            any(vapply(r, function(p) any(abs(p - pos) <= 120), NA))
    }
    # la cifra debe ir en la misma oración que el SMI y sin otro sujeto cerca
    otro <- paste0("funcionari|sueldo|brecha|adquisitivo|impuesto|irpf|",
        "deducci|pisos?|alquiler|inflaci|ipc|salario medio|nivel|metros|",
        "no (se )?puede|no llega|\\bpyme|empresari|cotizaci")
    ctx <- function(txt) {
        r <- gregexpr(txt, xl, fixed = TRUE)[[1]]
        r <- r[r > 0]
        if (!length(r)) return("")
        substr(xl, max(1, r[1] - 70), r[1] + 70)
    }
    # --- 1. porcentaje (una sola cifra) -------------------------------------
    if (length(pc) == 1 && !length(eu)) {
        pc_es <- format(pc, decimal.mark = ",", trim = TRUE)
        if (is.null(ficha) && !cerca(sub("\\.", ",", pc_es)) &&
            !cerca(format(pc, trim = TRUE)))
            return(sin("el % no está pegado al SMI"))
        pct_txt <- regmatches(xl, regexpr(if (is.null(ficha))
            "\\d+(,\\d+)?\\s*(%|por ciento)" else paste0("\\Q", pc_es,
            "\\E\\s*(%|por ciento)"), xl, perl = TRUE))
        if (!length(pct_txt)) pct_txt <- ""
        cx <- ctx(pct_txt)
        if (grepl(otro, cx, perl = TRUE))
            return(sin("el % es de otra cosa (funcionarios, brecha, IRPF…)"))
        if (is.null(ficha) && !grepl(paste0("subid|subi|aument|increment|",
            "crec|elev|sub[ií]o|variaci"), cx, perl = TRUE))
            return(sin("el % no va con un verbo de subida"))
        dec <- grepl("\\d,\\d", pct_txt)
        # año base
        base <- NULL
        n <- regmatches(xl, regexec(paste0("(?:[úu]ltimos?|pasados?|\\ben|",
            "durante|hace|desde hace)\\s+(\\d+|uno|dos|tres|cuatro|cinco|seis|",
            "siete|ocho|nueve|diez)\\s+a[ñn]os", ""), xl, perl = TRUE))[[1]]
        re_desde <- paste0("desde\\s+(?:el\\s+)?(?:a[ñn]o\\s+)?",
            "(20[012]\\d)")
        d <- regmatches(xl, regexec(re_desde, xl, perl = TRUE))[[1]]
        if (length(d)) base <- list(tipo = "desde", y0 = as.integer(d[2]))
        else if (grepl(paste0("desde que (gobierna|gobernamos|llegamos|",
            "lleg[óo])|con (este )?gobierno|moci[óo]n de censura|s[áa]nchez"),
            xl, perl = TRUE) &&
            !length(n)) base <- list(tipo = "desde", y0 = 2018L)
        else if (length(n)) {
            k <- if (n[2] %in% names(.smi4_nums)) .smi4_nums[[n[2]]] else
                as.integer(n[2])
            base <- list(tipo = "hace", y0 = NA, k = k)
        }
        vig <- c(y, y - 1L)  # el año en curso o el anterior (RD de enero/feb.)
        vig <- vig[!is.na(.smi4_valor(h, vig))]
        if (!is.null(base)) {
            if (!length(vig)) return(sin("año sin SMI en la serie"))
            ini <- if (base$tipo == "desde") base$y0 else
                unique(c(y - base$k, y - base$k - 1L))
            ini <- ini[!is.na(.smi4_valor(h, ini))]
            if (!length(ini)) return(sin("año de inicio sin SMI en la serie"))
            cand <- outer(vig, ini, function(b, a) 100 * (.smi4_valor(h, b) /
                .smi4_valor(h, a) - 1))
            cand <- cand[is.finite(cand) & cand > 0]
            if (!length(cand)) return(sin("sin periodo comparable"))
            tol <- if (dec) 0.5 else 2
            pos_pc <- regexpr(pct_txt, xl, fixed = TRUE)[1]
            ant <- substr(xl, max(1, pos_pc - 25), pos_pc)
            if (grepl("casi|alrededor|unos|m[áa]s de|cerca de|en torno", ant))
                tol <- tol * 2
            if (any(abs(cand - pc) <= tol)) {
                i <- which.min(abs(cand - pc))
                return(list(estado = "coincide", motivo = "",
                    nota = sprintf(paste0("Subida acumulada del SMI en el ",
                        "periodo que nombra la frase: %s %% (BOE, %s); la ",
                        "frase dice %s %% (tolerancia ±%s puntos)."),
                        format(round(cand[i], 1), decimal.mark = ","),
                        "modelo/contraste/smi_boe.csv", format(pc,
                            decimal.mark = ","), tol)))
            }
            if (all(abs(cand - pc) > 3 * tol))
                return(list(estado = "no_coincide", motivo = "",
                    nota = sprintf(paste0("Subida acumulada del SMI en el ",
                        "periodo que nombra la frase: %s %% (BOE, %s); la ",
                        "frase dice %s %%."),
                        paste(format(round(range(cand), 1), decimal.mark = ","),
                            collapse = " a "), "smi_boe.csv",
                        format(pc, decimal.mark = ","))))
            return(sin("el % queda entre dos periodos posibles"))
        }
        # subida anual: «subimos el SMI un 5,3 %», sin periodo
        yo <- h$anio[-1]
        yoy <- 100 * (h$euros_mes[-1] / h$euros_mes[-nrow(h)] - 1)
        if (grepl("desde|acumulad|legislatura|a[ñn]os", xl))
            return(sin("periodo no reconocible"))
        tol <- if (dec) 0.15 else 0.5
        # año de la subida: el de emisión o el anterior (RD de enero)
        cercanos <- yo %in% c(y, y - 1L)
        if (any(abs(yoy[cercanos] - pc) <= tol)) {
            j <- which(cercanos & abs(yoy - pc) <= tol)[1]
            return(list(estado = "coincide", motivo = "",
                nota = sprintf(paste0("El SMI de %d (BOE, %s) subió un %s %% ",
                    "sobre el de %d (%s a %s euros/mes); la frase dice %s %%."),
                    yo[j], h$norma[match(yo[j], h$anio)],
                    format(round(yoy[j], 1), decimal.mark = ","), yo[j] - 1L,
                    format(h$euros_mes[match(yo[j] - 1L, h$anio)],
                        decimal.mark = ","),
                    format(h$euros_mes[match(yo[j], h$anio)],
                        decimal.mark = ","),
                    format(pc, decimal.mark = ","))))
        }
        if (any(abs(yoy[yo %in% 2008:y] - pc) <= tol))
            return(sin("el % es de una subida de otro año"))
        return(sin("el % no coincide con ninguna subida anual: no se acusa"))
    }
    # --- 2. cuantías en euros -----------------------------------------------
    eu <- eu[eu >= 500 & eu <= 2000]
    if (length(eu) && !length(pc)) {
        vig <- c(y, y - 1L); vv <- .smi4_valor(h, vig)
        vv <- vv[!is.na(vv)]
        if (!length(vv)) return(sin("año sin SMI en la serie"))
        hist <- h$euros_mes
        re_de <- paste0("(?<=desde los |pasando de |de )\\d\\.?\\d{3}\\b|",
            "\\d{3}(?= y poco)")
        de <- regmatches(xl, gregexpr(re_de, xl, perl = TRUE))[[1]]
        eu_f <- setdiff(eu, .smi4_num(de))
        if (is.null(ficha))
            eu_f <- eu_f[vapply(eu_f, function(v) cerca(format(v,
                trim = TRUE)) || cerca(format(v, big.mark = ".",
                decimal.mark = ",", trim = TRUE)), NA)]
        if (!length(eu_f)) return(sin("la cuantía no está pegada al SMI"))
        cxe <- paste(ctx(format(eu_f[1], trim = TRUE)),
            ctx(format(eu_f[1], big.mark = ".", decimal.mark = ",",
                trim = TRUE)))
        if (grepl(otro, cxe, perl = TRUE) ||
            grepl("hipot|fueran|ser[íi]a|supongamos|imagin", xl, perl = TRUE))
            return(sin("la cuantía es de otra cosa (IRPF, alquiler…)"))
        if (length(eu_f) > 1) return(sin("varias cuantías"))
        if (grepl("\\b(fue|estaba|era|ven[íi]a|tenía|hasta ahora|antes)\\b",
            xl))
            return(sin("pasado"))
        tol <- if (eu_f %% 50 == 0) 25 else 1
        anio_ok <- vig[abs(.smi4_valor(h, vig) - eu_f) <= tol][1]
        if (any(abs(vv - eu_f) <= tol))
            return(list(estado = "coincide", motivo = "",
                nota = sprintf(paste0("El BOE fija el SMI de %d en %s euros/",
                    "mes en 14 pagas (%s)."), anio_ok,
                    format(eu_f, decimal.mark = ","),
                    h$norma[match(anio_ok, h$anio)])))
        if (eu_f %in% hist) return(sin("cuantía de otro año"))
        # una cuantía que no cuadra no se acusa: casi siempre es un supuesto,
        # un sueldo o una banda de IRPF (2026-12-11, precisión medida)
        return(sin("la cuantía es mayor o menor que cualquier SMI: propuesta"))
    }
    sin("sin cifra comparable")
}

#' Contrastar el SMI (regla:smi-v4)
#' @export
contraste_smi_v4 <- function(con, autor = .SMI4, escribir = TRUE,
    fichas = NULL) {
    h <- .smi4_serie()
    if (escribir) DBI::dbExecute(con, "UPDATE afirmacion
        SET estado = 'pendiente', documento_id = NULL, nota_contraste = NULL,
            contrastado_por = NULL
        WHERE contrastado_por = ? AND verificado_por IS NULL",
        params = list(autor))
    a <- .smi4_pendientes(con)
    r <- lapply(seq_len(nrow(a)), function(k)
        .smi4_juzgar(a$literal[k], a$emision[k], h,
            .ficha_de(fichas, a$id[k])))
    a$estado <- vapply(r, function(z) z$estado, "")
    a$motivo <- vapply(r, function(z) z$motivo, "")
    a$nota <- vapply(r, function(z) z$nota, "")
    if (escribir) {
        ok <- !is.na(a$estado)
        for (k in which(ok)) {
            doc <- acervo_registrar(con, "BOE",
                paste0("https://www.boe.es/diario_boe/txt.php?id=",
                    h$boe_id[h$anio == min(max(h$anio),
                        as.integer(substr(a$emision[k], 1, 4)))]),
                paste0(h$norma[h$anio == min(max(h$anio), as.integer(
                    substr(a$emision[k], 1, 4)))], ", por el que se fija el ",
                    "salario mínimo interprofesional"),
                serie = "Salario mínimo interprofesional", ext = "html")
            afirmacion_contrastar(con, a$id[k], a$estado[k], doc, a$nota[k],
                autor = autor)
        }
        no <- a[!ok & nzchar(a$motivo), ]
        if (nrow(no)) contraste_descarte_escribir(con, autor, no$id, no$motivo)
    }
    invisible(a)
}

# =============================================================================
# Afiliación y EPA, totales («21,9 millones de afiliados / ocupados»), v3/v2
# Solo totales redondeados al decimal de millón que dice la frase; el periodo
# es el último publicado a la fecha de emisión o cualquiera de los tres
# anteriores (frases que repiten el dato del mes anterior).
# =============================================================================

.AFI3 <- "regla:afiliacion-v3"
.EPA4 <- "regla:epa-ocupados-v1"

# serie mensual de afiliados medios (último archivo descargado en el acervo)
.techo_afi_serie <- function(con) {
    r <- DBI::dbGetQuery(con, "SELECT d.id, f.ruta_archivo FROM acervo_documento
        d JOIN fuente f ON f.id = d.fuente_id WHERE d.titulo LIKE
        'Afiliados medios en alta por reg%' ORDER BY d.id DESC")
    # el más reciente por fecha en el título
    t <- DBI::dbGetQuery(con, "SELECT d.id, d.titulo FROM acervo_documento d
        WHERE d.titulo LIKE 'Afiliados medios en alta por reg%'")
    t$f <- sub(".*el (\\d{4}-\\d{2}-\\d{2})\\)$", "\\1", t$titulo)
    id <- t$id[order(t$f, decreasing = TRUE)[1]]
    ruta <- r$ruta_archivo[match(id, r$id)]
    d <- as.data.frame(readxl::read_excel(ruta, col_names = FALSE,
        .name_repair = "minimal"))
    jt <- which(trimws(unlist(d[2, ])) == "TOTAL SISTEMA")
    f <- grepl(paste0("^(", paste(names(.MESES), collapse = "|"), ") \\d{4}$"),
        tolower(trimws(d[[1]])))
    per <- tolower(trimws(d[[1]][f]))
    tot <- stats::setNames(as.numeric(d[[jt]][f]),
        sprintf("%s-%02d", sub(".* ", "", per), .MESES[sub(" .*", "", per)]))
    list(serie = tot[!is.na(tot)], doc = id)
}

# número «21,9 millones» / «21.900.000» / «21,88 millones» → valor y decimales
.techo_millones <- function(x) {
    m <- regmatches(x, gregexpr(paste0("\\d{1,2}(,\\d{1,3})?\\s+millones|",
        "\\d{2}\\.\\d{3}\\.\\d{3}"), x, perl = TRUE))[[1]]
    if (!length(m)) return(NULL)
    v <- vapply(m, function(z) if (grepl("millones", z))
        .smi4_num(sub("\\s+millones", "", z)) * 1e6 else .smi4_num(z), 0)
    dec <- vapply(m, function(z) if (grepl("millones", z) && grepl(",", z))
        nchar(sub(".*,(\\d+)\\s.*", "\\1", z)) else NA_integer_, 0L)
    data.frame(txt = m, v = unname(v), dec = unname(dec))
}

.afi3_juzgar <- function(x, emision, s, tipo = "afiliados", ficha = NULL) {
    xl <- tolower(.norm_miles(x))
    sin <- function(m) list(estado = NA_character_, motivo = m, nota = "")
    if (!is.null(ficha)) {  # indicador, cifra, unidad y mes: de la ficha
        if (!ficha$ok) return(sin(ficha$motivo))
        if (ficha$indicador != "afiliación a la Seguridad Social")
            return(sin("la ficha no es de afiliación"))
        if (ficha$subtipo != "total" || ficha$unidad != "personas")
            return(sin("la ficha no es un total en personas"))
        if (ficha$ambito != "espana") return(sin("ámbito distinto de España"))
    }
    if (is.na(emision) || nchar(emision) < 10)
        return(sin("sin fecha de emisión"))
    pal <- if (tipo == "afiliados") "afiliad|cotizant|afiliaci" else
        "ocupad|empleo|trabajando|trabajadores"
    if (is.null(ficha) && !grepl(pal, xl))
        return(sin("no nombra la magnitud"))
    if (grepl(paste0("paro|parad|desempleo|ayuntamiento|comunidad de|andaluc|",
        "catalu|madrid|galicia|valencia|provincia|extranjer|mujer|autónom|",
        "autonom|sindic|partido|militan|funcionari|p[úu]blic|sector|joven"),
        xl, perl = TRUE))
        return(sin("subgrupo, territorio u otra magnitud"))
    if (grepl(paste0("\\b(hace|cuando|llegamos|ten[íi]amos|ten[íi]a|hubo|",
        "1\\d{3}|20[01]\\d|rajoy|zapatero|crisis|pandemia|antes de|llegar|",
        "alcanzar|objetivo|previs|prev[ée]|vamos a|ser[áa]n?|20(2[7-9]|3\\d)|",
        "aspir|esperab|quer[íi]a|desestacional)"),
        xl, perl = TRUE)) return(sin("pasado, futuro o previsión"))
    n <- if (is.null(ficha)) .techo_millones(xl) else data.frame(
        txt = ficha$literal, v = ficha$valor, dec = if (grepl(",\\d+ millones",
        ficha$literal)) nchar(sub(".*,(\\d+) millones.*", "\\1",
        ficha$literal)) else NA_integer_)
    if (is.null(n) || nrow(n) != 1)
        return(sin("sin una sola cifra en millones"))
    if (n$v < 17e6) return(sin("la cifra no es de escala total del sistema"))
    if (grepl("contrato|por afiliado|cotizantes por|pensionista|media de",
        xl)) return(sin("otra magnitud (contratos, ratios)"))
    if (is.null(ficha) && !grepl(paste0(sub("\\.", "\\\\.", n$txt),
        ".{0,60}(", pal, ")|(", pal, ").{0,60}", sub("\\.", "\\\\.",
        n$txt)), xl, perl = TRUE))
        return(sin("la cifra no está pegada a la magnitud"))
    e <- as.Date(substr(emision, 1, 10))
    if (tipo == "afiliados") {
        ult <- format(seq(as.Date(format(e, "%Y-%m-01")), by = "-1 month",
            length.out = 3)[2:3], "%Y-%m")
        # los datos del mes se publican a primeros del siguiente: antes del día
        # 4 solo está publicado el mes de hace dos
        if (as.integer(format(e, "%d")) < 4) ult <- ult[-1]
        if (!is.null(ficha) && !is.na(ficha$mes)) ult <- ficha$mes
        val <- s[ult]
    } else {
        val <- s
        ult <- names(s)
    }
    val <- val[!is.na(val)]
    if (!length(val)) return(sin("periodo sin dato en la serie"))
    dec <- if (is.na(n$dec)) 0 else n$dec
    apro <- grepl("casi|alrededor|cerca de|en torno|aproximadamente", xl)
    mas <- grepl("m[áa]s de|superando|supera|por encima", xl)
    tol <- 0.5 * 10^(6 - dec) / 10^(0)   # medio paso de la última cifra dicha
    if (is.na(n$dec)) tol <- 500
    hit <- vapply(val, function(v) {
        if (mas) v >= n$v - tol && v <= n$v * 1.03
        else if (apro) v >= n$v - 2 * tol && v <= n$v + tol
        else abs(v - n$v) <= tol
    }, NA)
    if (any(hit)) {
        k <- names(val)[which(hit)[1]]
        return(list(estado = "coincide", motivo = "", nota = sprintf(paste0(
            "La Seguridad Social cuenta %s afiliados medios en %s (serie «Afi",
            "liación media por regímenes, total del sistema»); la frase dice ",
            "%s (tolerancia ±%s)."), format(round(val[[k]]), big.mark = ".",
            decimal.mark = ","), k, n$txt,
            format(tol, big.mark = ".", decimal.mark = ","))))
    }
    sin("la cifra no cuadra con los últimos meses (no se acusa)")
}

#' Totales de afiliación (regla:afiliacion-v3)
#' @export
contraste_afiliacion_v3 <- function(con, autor = .AFI3, escribir = TRUE,
    indicador = "afiliación a la Seguridad Social", fichas = NULL) {
    s <- .techo_afi_serie(con)
    if (escribir) DBI::dbExecute(con, "UPDATE afirmacion
        SET estado = 'pendiente', documento_id = NULL, nota_contraste = NULL,
            contrastado_por = NULL
        WHERE contrastado_por = ? AND verificado_por IS NULL",
        params = list(autor))
    a <- DBI::dbGetQuery(con, "
        SELECT a.id, a.literal, substr(COALESCE(p.publicado_en,
                a.fecha_dicho, a.creado_en), 1, 10) AS emision
        FROM afirmacion a
        JOIN afirmacion_grupo g ON g.afirmacion_id = a.id
        LEFT JOIN transcripcion tr ON tr.id = substr(a.origen_id, 1,
            instr(a.origen_id, '#') - 1)
        LEFT JOIN pieza p ON p.fuente_id = tr.fuente_id
        WHERE g.indicador = ? AND a.estado = 'pendiente' AND
            a.contrastado_por IS NULL AND a.tipo = 'dato'",
        params = list(indicador))
    a <- a[!duplicated(a$id), ]
    r <- lapply(seq_len(nrow(a)), function(k)
        .afi3_juzgar(a$literal[k], a$emision[k], s$serie,
            ficha = .ficha_de(fichas, a$id[k])))
    a$estado <- vapply(r, function(z) z$estado, "")
    a$motivo <- vapply(r, function(z) z$motivo, "")
    a$nota <- vapply(r, function(z) z$nota, "")
    a$doc <- s$doc
    if (escribir) {
        for (k in which(!is.na(a$estado)))
            afirmacion_contrastar(con, a$id[k], a$estado[k], s$doc, a$nota[k],
                autor = autor)
        no <- a[is.na(a$estado) & nzchar(a$motivo), ]
        if (nrow(no)) contraste_descarte_escribir(con, autor, no$id, no$motivo)
    }
    invisible(a)
}
