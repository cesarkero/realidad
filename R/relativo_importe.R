# =============================================================================
# relativo_importe.R  —  extracción del importe, el año y el territorio de una
# frase de cifra monetaria
# (nivel 1 del contraste relativo; regla:relativo-v1; reglas fijas,
# sin modelo ni API).
#
# Devuelve, por frase, o bien los campos extraídos (importe en euros, año,
# territorio) o el motivo
# por el que NO se extrae («sin extraer»): varios importes, importe en otra
# moneda o de otra cosa,
# acumulado de varios años, años contradictorios… Si hay duda, no se publica.
# =============================================================================

.REL_NUM_PAL <- c(
    un = 1, uno = 1, una = 1, dos = 2, tres = 3, cuatro = 4, cinco = 5,
    seis = 6, siete = 7, ocho = 8, nueve = 9, diez = 10, once = 11, doce = 12,
    trece = 13, catorce = 14, quince = 15, dieciseis = 16, diecisiete = 17,
    dieciocho = 18, diecinueve = 19, veinte = 20, veintiuno = 21,
    veintidos = 22, veintitres = 23, veinticuatro = 24, veinticinco = 25,
    treinta = 30, cuarenta = 40, cincuenta = 50, sesenta = 60, setenta = 70,
    ochenta = 80, noventa = 90, cien = 100, ciento = 100, doscientos = 200,
    trescientos = 300, cuatrocientos = 400, quinientos = 500, seiscientos = 600,
    setecientos = 700, ochocientos = 800, novecientos = 900
)

# Territorios con series propias (INE) o con nombre reconocible (sin serie: solo
# euros constantes)
.REL_CCAA <- c(
    Andalucía = "andaluc[ií]a|andaluz\\w*",
    Aragón = "arag[oó]n|aragon[eé]s\\w*",
    Asturias = "asturias|asturian[oa]s?\\b",
    Baleares = "baleares|illes balears", Canarias = "canarias|canari[oa]s?\\b",
    Cantabria = "cantabria", `Castilla y León` = "castilla y le[oó]n",
    `Castilla-La Mancha` = "castilla[- ]la mancha",
    Cataluña = "catalu[ñn]a|catal[aá]n\\w*",
    `Comunitat Valenciana` = paste0("comunitat valenciana|comunidad ",
                                     "valenciana|valencia(?!\\s*(c\\.?f|cf))"),
    Extremadura = "extremadura", Galicia = "galicia|gallego\\w*",
    Madrid = paste0(
        "comunidad de madrid|gobierno de madrid|regi[oó]n ",
        "de madrid|madrile[ñn]\\w+|comunidad madrile[ñn]a"
    ),
    Murcia = "murcia", Navarra = "navarr[oa]s?\\b|navarra",
    `País Vasco` = "pa[ií]s vasco|euskadi", `La Rioja` = "la rioja",
    Ceuta = "\\bceuta\\b|\\bceut[ií]e?s?\\b",
    Melilla = "\\bmelilla\\b|melillens\\w+"
)

.rel_ndec <- function(s) { # «4.000» -> 4000; «2,5» -> 2.5; «1.371,5» -> 1371.5
    s <- gsub("\\.(?=\\d{3}(\\D|$))", "", s, perl = TRUE)
    as.numeric(sub(",", ".", s))
}

#' Importes monetarios con escala (millones, mil millones, billones) de un texto
#'
#' @return data.frame `texto, euros, aprox, moneda_ok, pos` (una fila por
#' importe hallado).
#' @keywords internal
.rel_importes <- function(texto) {
    t <- tolower(texto)
    sf <- "mil millones|miles de millones|millones|mill[oó]n|billones|bill[oó]n"
    w <- paste(names(.REL_NUM_PAL), collapse = "|")
    wn <- sprintf("(?:%s)(?:\\s+(?:y\\s+)?(?:%s))*", w, w)
    pat <- sprintf(
        paste0(
            "(?<![\\w.,])(medio|\\d[\\d.]*(?:,\\d+)?|",
            "%s)?\\s*(%s)(?![a-záéíóúñ])(\\s+y ",
            "medio)?(\\s+de euros|\\s+euros|\\s*€|\\s+de ",
            "d[oó]lares|\\s+de pesetas|\\s+de libras|\\s+de\\s+[a-záéíóúñ]+)?"
        ),
        wn, sf
    )
    m <- gregexpr(pat, t, perl = TRUE)[[1]]
    vacio <- data.frame(
        texto = character(0), euros = numeric(0), aprox = logical(0),
        moneda_ok = character(0), pos = integer(0)
    )
    if (m[1] == -1) return(vacio)
    st <- attr(m, "capture.start")
    ln <- attr(m, "capture.length")
    ml <- attr(m, "match.length")
    g <- function(i, k) if (ln[i, k] > 0) substr(
        t, st[i, k], st[i, k] + ln[i, k] - 1
    ) else ""
    out <- lapply(seq_along(m), function(i) {
        num <- trimws(g(i, 1))
        esc <- g(i, 2)
        medio <- g(i, 3) != ""
        cola <- trimws(g(i, 4))
        mult <- if (grepl(
            "^mil millones|^miles de millones", esc
        )) 1e9 else if (grepl("^mill", esc)) 1e6 else 1e12
        x <- if (num == "") 1 else if (num == "medio") 0.5 else if (
            grepl("^\\d", num)
        ) .rel_ndec(num) else {
            p <- strsplit(gsub("\\s+y\\s+", " ", num), "\\s+")[[1]]
            v <- unname(.REL_NUM_PAL[p])
            if (any(is.na(v))) NA_real_ else sum(v)
        }
        if (medio && !is.na(x)) x <- x + 0.5
        data.frame(
            texto = trimws(substr(t, m[i], m[i] + ml[
                i
            ] - 1)), euros = x * mult, aprox = FALSE,
            moneda_ok = if (grepl(
                "d[oó]lares|libras|pesetas", cola
            )) "otra_moneda" else if (grepl("euro|€", cola)) "euros" else if (
                grepl("^de\\s+[a-záéíóúñ]+$", cola)
            ) {
                if (grepl(
                    paste0("^de\\s+(dinero|presupuest|inversi|financiaci|",
                            "ayuda|transferencia|subvenci|fondos|recursos|",
                            "gasto|deuda|pasta|rescate|pr[eé]stamo|cr[eé]dito|",
                            "beneficio|impuesto|ingreso|d[eé]ficit|coste|",
                            "multa|sobrecoste|sueldo|salario|pensi|sanci|pago|",
                            "compensaci|indemnizaci|reparaci|dotaci|cuota|",
                            "capital|euros)"),
                    cola
                )) "sin_unidad" else "otra_cosa"
            } else "sin_unidad",
            pos = m[i], stringsAsFactors = FALSE
        )
    })
    do.call(rbind, out)
}

# Años y marcas temporales
.rel_anyos <- function(texto, emision_anyo) {
    t <- tolower(texto)
    ex <- unique(as.integer(regmatches(
        t, gregexpr("\\b(?:19[89]\\d|20[0-4]\\d)\\b", t, perl = TRUE)
    )[[1]]))
    multi <- grepl(
        paste0(
            "(en )?(los )?(últimos|ultimos|pr[oó]ximos|pasados|siguientes|",
            "estos|esos|[0-9]+|dos|tres|cuatro|cinco|seis|siete|ocho|diez|",
            "doce|quince|veinte)\\s+(\\d+\\s+)?a[ñn]os|legislatura|a ",
            "lo largo de|desde\\b[^.]{0,30}\\b(19|20)\\d\\d|entre ",
            "20\\d\\d|hasta 20\\d\\d|durante (los|esos|estos)|acumulad|desde ",
            "que|de aqu[ií] a|en lo que va de|d[eé]cada|a[ñn]o ",
            "tras a[ñn]o|trienio|cuatrienio|plurianual|",
            "\\b20\\d\\d\\s*[-–/]\\s*20?\\d\\d\\b|20\\d\\d\\s*(y|o|al|",
            "a)\\s*20\\d\\d"
        ),
        t, perl = TRUE
    )
    rel <- c(
        pasado = grepl(
            paste0(
                "a[ñn]o pasado|a[ñn]o anterior|ejercicio ",
                "(pasado|anterior)|el pasado a[ñn]o|hace ", "un a[ñn]o"
            ),
            t
        ),
        proximo = grepl(
            paste0(
                "a[ñn]o que viene|pr[oó]ximo a[ñn]o|a[ñn]o ",
                "pr[oó]ximo|el a[ñn]o siguiente"
            ),
            t
        ),
        actual = grepl(
            paste0(
                "este a[ñn]o|este ejercicio|este mes|este ",
                "curso|a[ñn]o actual|en lo que llevamos ",
                "de a[ñn]o|actualmente|este trimestre|esta ",
                "semana|hoy\\b|ahora mismo|\\bal a[ñn]o\\b|anuales?\\b|cada ",
                "a[ñn]o|por a[ñn]o"
            ),
            t
        )
    )
    list(explicitos = ex, multi = multi, rel = rel)
}

#' Territorio de una frase (nombre de comunidad o ciudad, «Ceuta y Melilla»,
#' «España» por defecto o NA si no hay serie)
#' @return lista `terr`, `fuente`.
#' @keywords internal
.rel_territorio <- function(t) {
    t <- tolower(t)
    reg <- vapply(.REL_CCAA, function(p) grepl(p, t, perl = TRUE), TRUE)
    nom <- names(reg)[reg]
    internac <- grepl(
        paste0(
            "uni[oó]n europea|bruselas|comisi[oó]n ",
            "europea|\\botan\\b|ucrania|gaza|estados ",
            "unidos|eeuu|trump|alemania|francia|italia|portugal|china|reino ",
            "unido|mundial|a nivel global|marruecos|israel|argentina|",
            "m[eé]xico|venezuela|cuba"
        ),
        t
    )
    local <- grepl(
        "ayuntamiento|municip|alcald|\\bciudad de\\b|diputaci[oó]n|provincial",
        t
    )
    regional <- grepl(
        paste0(
            "\\bregi[oó]n\\b|regional|auton[oó]mic|nuestra ",
            "comunidad|\\bjunta\\b|xunta|generalitat|gobierno ",
            "vasco|gobierno de canarias|consejer[ií]a"
        ),
        t
    )
    pers <- c(
        Madrid = "\\bayuso\\b", Andalucía = "juanma moreno|moreno bonilla",
        `Castilla y León` = "ma[ñn]ueco",
        `Castilla-La Mancha` = "garc[ií]a[- ]page", Aragón = "\\bazc[oó]n\\b",
        Navarra = "chivite", Canarias = "clavijo", Baleares = "prohens",
        Murcia = "l[oó]pez miras", `País Vasco` = "pradales",
        Asturias = "barb[oó]n",
        Cataluña = "salvador illa|\\billa\\b|aragon[eè]s",
        `Comunitat Valenciana` = "maz[oó]n|p[eé]rez llorca"
    )
    for (k in names(pers)) if (
        grepl(pers[[k]], t, perl = TRUE) && !(k %in% nom)
    ) nom <- c(nom, k)
    if (setequal(nom, c("Ceuta", "Melilla")) && !local) {
        terr <- "Ceuta y Melilla"
        tf <- "frase"
    } else if (length(nom) == 1 && !local) {
        terr <- nom
        tf <- "frase"
    } else if (length(nom) == 0 && grepl("ciudad aut[oó]noma", t)) {
        terr <- NA_character_
        tf <- "ciudad autónoma sin nombre: sin serie"
    } else if (length(nom) > 1) {
        terr <- NA_character_
        tf <- "varios territorios en la frase"
    } else if (local) {
        terr <- NA_character_
        tf <- "ámbito municipal o provincial: sin serie"
    } else if (regional) {
        terr <- NA_character_
        tf <- "ámbito regional sin nombre: sin serie"
    } else if (internac) {
        terr <- NA_character_
        tf <- "ámbito internacional o de la UE: sin serie"
    } else {
        terr <- "España"
        tf <- "por defecto"
    }
    list(terr = terr, fuente = tf)
}

# Importes plurianuales: «plan estatal», «PERTE», «en la
# legislatura», «en cinco años», «2022-2025», «hasta 2030»…
# Devuelve es (TRUE si el importe parece de varios años), anios (NA si no se
# sabe el periodo), ini/fin (si constan), marca y texto del periodo.
.rel_plurianual <- function(t, ea, pos = NA_integer_) {
    t <- tolower(t)
    tt <- t
    no <- list(
        es = FALSE, anios = NA_integer_, ini = NA_integer_, fin = NA_integer_,
        marca = NA_character_, periodo = NA_character_
    )
    y4 <- function(x) {
        x <- as.integer(x)
        if (x < 100) x + 2000L else x
    }
    m <- regmatches(
        t,
        regexec(
            paste0("\\b(20\\d\\d)\\s*(?:(?:[-–/]\\s*(20\\d\\d|\\d\\d))|",
                    "(?:(?:a|al|hasta)\\s+(20\\d\\d)))\\b"),
            t, perl = TRUE
        )
    )[[1]]
    if (!length(m)) m <- regmatches(
        t,
        regexec(
            paste0("\\b(?:entre|de|desde)\\s+(20\\d\\d)\\s+(?:y|a|",
                    "hasta)\\s+(20\\d\\d)\\b"),
            t, perl = TRUE
        )
    )[[1]]
    if (length(m)) {
        a <- as.integer(m[2])
        b <- y4(if (nzchar(m[3])) m[3] else m[4])
        if (b >= a && b - a + 1L <= 15L) return(modifyList(
            no,
            list(
                es = TRUE, anios = b - a + 1L, ini = a, fin = b,
                marca = "periodo explícito", periodo = sprintf("%d-%d", a, b)
            )
        ))
    }
    # importe acumulado «desde 2018» o «desde que
    # gobierna Sánchez» hasta la emisión (verbo de gasto, pago o aumento en la
    # frase)
    acum <- paste0(
        "destin|invert|inversi|gast|recib|pag[oó]|pagad|transfer|aport|",
        "concedi|asign|dedic|acumulad|ahorr|perdid|ha ",
        "llegado|han llegado"
    )
    m <- regmatches(
        t,
        regexec(
            "\\bdesde (?:el )?(?:a[ñn]o )?(20[01]\\d|202[0-5])\\b", t,
            perl = TRUE
        )
    )[[1]]
    if (length(m) && grepl(acum, t, perl = TRUE)) {
        a0 <- as.integer(m[2])
        if (a0 < ea && ea - a0 <= 20L) return(modifyList(
            no,
            list(
                es = TRUE, anios = ea - a0 + 1L, ini = a0, fin = ea,
                marca = "acumulado desde un año hasta la emisión",
                periodo = sprintf("%d-%d", a0, ea)
            )
        ))
    }
    if (
        grepl(
            paste0(
                "desde que (gobierna|gobiernan|llegó|llego|entró|entro|es ",
                "presidente|est[aá] en el gobierno)"
            ),
            t, perl = TRUE
        ) &&
            grepl(
                "s[aá]nchez|este gobierno|gobierno actual|socialistas|psoe", t,
                perl = TRUE
            ) &&
            grepl(acum, t, perl = TRUE) &&
            ea > 2018L
    )
        return(modifyList(
            no,
            list(
                es = TRUE, anios = ea - 2018L + 1L, ini = 2018L, fin = ea,
                marca = "acumulado desde que gobierna Sánchez (2018)",
                periodo = sprintf("2018-%d", ea)
            )
        ))
    w <- paste(names(.REL_NUM_PAL), collapse = "|")
    m <- regmatches(
        t,
        regexec(
            "\\bhasta\\s+(?:el\\s+(?:a[ñn]o\\s+)?)?(20[2-4]\\d)\\b", t,
            perl = TRUE
        )
    )[[1]]
    if (length(m)) {
        f <- as.integer(m[2])
        if (f > ea && f - ea < 15L) return(modifyList(
            no,
            list(
                es = TRUE, anios = f - ea + 1L, ini = ea, fin = f,
                marca = "hasta (desde el año de emisión)",
                periodo = sprintf("%d-%d", ea, f)
            )
        ))
    }
    if (grepl(
        paste0(
            "periodo del plan|vigencia del plan|durante ",
            "el plan|duraci[oó]n del plan|a lo largo ", "del plan"
        ),
        t
    )) return(modifyList(
        no, list(es = TRUE, marca = "«periodo del plan» sin años")
    ))
    anual <- grepl(
        paste0(
            "\\b20[2-4]\\d\\b|este a[ñn]o|a[ñn]o ",
            "que viene|pr[oó]ximo a[ñn]o|a[ñn]o ",
            "pasado|este ejercicio|\\bal a[ñn]o\\b|anuales?\\b|cada ",
            "a[ñn]o|por a[ñn]o|el a[ñn]o pr[oó]ximo|\\b(en|de) ",
            "el 2\\d\\b|en el (2\\d)\\b"
        ),
        t, perl = TRUE
    )
    # con un año o «este año» y solo palabra de plan o fondos, se toma como
    # importe de ese año (límite declarado)
    if (anual) return(no)
    if (grepl(
        paste0(
            "duraci[oó]n|\\bobras?\\b|(m[aá]s|menos) ",
            "(baja|alta)|primera vez|plazo|desde ",
            "hace|hace \\w+ a[ñn]os|despu[eé]s de|\\bpresupuestos? ",
            "(para|de)\\b|anuales|\\bal a[ñn]o|cada ", "a[ñn]o"
        ),
        t, perl = TRUE
    )) return(no)
    m <- regmatches(
        t,
        regexec(
            sprintf(
                paste0("\\b(?:en|durante|a lo largo de|para)\\s+(?:los\\s+|",
                        "las\\s+)?(?:pr[oó]ximos\\s+|[uú]ltimos\\s+|",
                        "siguientes\\s+|pasados\\s+)?(\\d{1,2}|%s)\\s+a[ñn]os"),
                w
            ),
            t, perl = TRUE
        )
    )[[1]]
    if (length(m)) {
        n <- if (grepl("^\\d", m[2])) as.integer(m[2]) else unname(
            .REL_NUM_PAL[m[2]]
        )
        if (!is.na(n) && n >= 2 && n <= 30) return(modifyList(
            no,
            list(
                es = TRUE, anios = as.integer(n), marca = "número de años",
                periodo = sprintf("%d años", n)
            )
        ))
    }
    if (grepl(
        "\\b(a lo largo de|durante|en|toda) la legislatura\\b", t
    )) return(modifyList(
        no,
        list(
            es = TRUE, anios = 4L, marca = "legislatura (4 años nominales)",
            periodo = "legislatura (4 años)"
        )
    ))
    kw <- paste0(
        "\\bplan(es)?\\b(?!\\s+(b\\b|econ[oó]mico|financier|de ",
        "ajuste))|\\bperte\\b|fondos europeos|next ",
        "generation|fondos (de )?recuperaci|fondos ",
        "de cohesi|programa (estatal|nacional|operativo|plurianual|de ",
        "(ayudas|inversi|vivienda|fondos|rehabilitaci))|estrategia ",
        "(nacional|estatal)|\\bpacto de estado\\b|ley ",
        "de programaci|pr[eé]stamos? del mede"
    )
    # una sola entrega (desembolso, pago, contrato, uso puntual): no es un
    # programa de varios años
    if (grepl(
        paste0(
            "desembolso|\\b(s[eé]ptimo|[uú]ltimo|penúltimo|primer|segundo|",
            "tercer|cuarto|quinto|sexto) ",
            "pago\\b|\\bcontrato\\b|para pagar|pagar ",
            "las pensiones|ayuda humanitaria|fondo ", "de emergencias"
        ),
        t, perl = TRUE
    )) return(no)
    # la palabra de plan debe estar cerca del importe
    if (!is.na(pos)) t <- substr(t, max(1L, pos - 90L), pos + 160L)
    if (grepl(kw, t, perl = TRUE)) return(modifyList(
        no, list(es = TRUE, marca = "plan o programa sin periodo")
    ))
    no
}

#' Extrae importe, año y territorio de una frase (nivel 1 del contraste
#' relativo)
#'
#' @param texto literal. @param emision fecha de emisión (YYYY-MM-DD).
#' @return lista: `ok` (TRUE/FALSE), si FALSE `motivo`; si TRUE `euros`,
#' `importe_texto`, `anyo`, `anyo_fuente`
#'   (explicito|relativo|emision), `territorio` (España, una comunidad o NA si
#'   no determinable), `territorio_fuente`, `aprox`.
#' @export
relativo_extraer_importe <- function(texto, emision) {
    ea <- as.integer(substr(emision, 1, 4))
    t <- tolower(texto)
    im <- .rel_importes(texto)
    if (!nrow(im)) return(list(
        ok = FALSE,
        motivo = paste0(
            "sin importe con escala (solo superlativo ", "o cifra sin millones)"
        )
    ))
    im <- im[!is.na(im$euros), , drop = FALSE]
    if (!nrow(im)) return(
        list(ok = FALSE, motivo = "importe en palabras no interpretable")
    )
    mon <- im[im$moneda_ok %in% c("euros", "sin_unidad"), , drop = FALSE]
    if (!nrow(mon)) return(list(
        ok = FALSE,
        motivo = paste0(
            "importe que no es en euros o no es dinero (", im$moneda_ok[1], ")"
        )
    ))
    if (nrow(im) > nrow(mon) || length(unique(mon$euros)) > 1) return(list(
        ok = FALSE,
        motivo = paste0(
            "varios importes en la frase: no se ",
            "sabe cuál es el del contraste"
        )
    ))
    if (grepl(
        paste0(
            "real madrid|bar[cç]a\\b|f[uú]tbol|atl[eé]tico ",
            "de|motogp|asamblea de socios|\\bsocios\\b|pilotos|\\bliga\\b|",
            "futbolist|champions|f[oó]rmula ",
            "1|\\bnba\\b|baloncesto"
        ),
        t
    )) return(list(
        ok = FALSE,
        motivo = "importe del deporte o de un club privado: no es gasto público"
    ))
    an <- .rel_anyos(texto, ea)
    # importe de varios años (plan, PERTE, «2022-2025», «en cinco años»…)
    pl <- .rel_plurianual(texto, ea, mon$pos[1])
    if (grepl(
        paste0(
            "\\bal mes\\b|cada mes|mensual\\w*|\\beste ",
            "mes\\b|\\bel mes de\\b|\\ben el mes\\b|por ",
            "mes|a la semana|semanal\\w*|\\bal d[ií]a\\b|\\bdiari[oa]s?\\b|",
            "por ",
            "d[ií]a|\\bcada d[ií]a|por hora|a la ", "hora"
        ),
        t
    )) return(list(
        ok = FALSE,
        motivo = paste0(
            "importe de un periodo inferior al año ",
            "(mes, semana, día): no es comparable ",
            "con el PIB ni con la población anual"
        )
    ))
    pas <- grepl(
        paste0(
            "hace (\\w+ )?a[ñn]os|durante la pandemia|en ",
            "la pandemia|en la crisis|en su d[ií]a|\\bentonces\\b|cuando ",
            "(gobern|estaba|estaban|era)|anterior ",
            "(gobierno|legislatura|ejecutivo|etapa)|la ",
            "pasada legislatura|en el pasado|con ",
            "(rajoy|zapatero|aznar|gonz[aá]lez|rodr[ií]guez ",
            "zapatero)\\b|en tiempos de|en el 20\\d\\d|coronavirus|moci[oó]n ",
            "de censura|\\bpost ?covid|pandemia"
        ),
        t
    )
    if (pas && !length(an$explicitos)) return(list(
        ok = FALSE,
        motivo = paste0(
            "importe de un momento pasado sin año ",
            "explícito: el año de referencia no ", "es el de la emisión"
        )
    ))
    if (an$multi && is.na(pl$anios)) return(list(
        ok = FALSE,
        motivo = paste0(
            "importe acumulado de varios años o ",
            "periodo: el año de referencia no es ", "único"
        )
    ))
    if (length(an$explicitos) > 1 && is.na(pl$anios)) return(list(
        ok = FALSE,
        motivo = "varios años en la frase: no se sabe cuál es el del importe"
    ))
    if (
        sum(an$rel[c("pasado", "proximo")]) > 1 ||
            (length(an$explicitos) && any(an$rel[c("pasado", "proximo")]))
    ) return(list(
        ok = FALSE, motivo = "año explícito y relativo a la vez: ambiguo"
    ))
    anyo <- ea
    fa <- "emision"
    if (!is.na(pl$anios) && !is.na(pl$ini)) {
        anyo <- as.integer(round((pl$ini + pl$fin) / 2))
        fa <- "centro del periodo"
    } else if (length(an$explicitos) == 1) {
        anyo <- an$explicitos
        fa <- "explicito"
    } else if (an$rel["pasado"]) {
        anyo <- ea - 1L
        fa <- "relativo"
    } else if (an$rel["proximo"]) {
        anyo <- ea + 1L
        fa <- "relativo"
    }
    tt <- .rel_territorio(t)
    terr <- tt$terr
    tf <- tt$fuente
    list(
        ok = TRUE, euros = mon$euros[1], importe_texto = mon$texto[
            1
        ], moneda_ok = mon$moneda_ok[
            1
        ], anyo = anyo, anyo_fuente = fa, territorio = terr,
            territorio_fuente = tf,
        aprox = grepl(
            paste0(
                "\\b(casi|unos|cerca de|alrededor ",
                "de|aproximadamente|rozando|en torno ",
                "a|m[aá]s de|por encima de|superior ", "a|hasta)\\b"
            ),
            t
        ),
        anual = isTRUE(an$rel["actual"]),
        plur = if (pl$es) list(
            anios = pl$anios, ini = pl$ini, fin = pl$fin, marca = pl$marca,
            periodo = pl$periodo
        ) else NULL
    )
}
