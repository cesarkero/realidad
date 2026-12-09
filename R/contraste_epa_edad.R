# =============================================================================
# contraste_epa_edad.R  —  EPA: paro de los jóvenes y ocupados frente al
# cuarto trimestre de 2019 (regla:epa-edad-v2)
#
# Amplía contraste_epa() (que deja fuera «jóvenes» y compara sobre el total)
# con las mismas tablas del INE (65219, 65218 y 65109; total nacional, ambos
# sexos), ya conectadas y archivadas con sha256:
#
#  1. Paro de los jóvenes: «el paro de los jóvenes está en el 23 %», «el paro
#     entre los menores de 25 años ronda el 24 %». La tasa por edad no está
#     publicada para «menores de 25»: se calcula, como hace el INE para el
#     total, parados / (parados + ocupados) de los grupos de 16 a 19 y de 20 a
#     24 años (con «30 años», también 25 a 29). Cuota de un total: ±5 puntos si
#     la tasa oficial es del 20 % o más, ±5 % relativo si es menor, el doble
#     con «casi», «ronda»… (tolerancia_cuota(); modelo/contraste/
#     tolerancias.csv). «Más de / menos de»: desigualdad.
#  2. Ocupados frente a antes de la pandemia: «3 millones de ocupados más que
#     antes de la pandemia». Referencia: 4T de 2019 (último trimestre antes
#     del covid). Cifra ±5 %, ±10 % con «casi / unos» (tolerancia_comparar()).
#
# Solo contrasta lo que está en presente y sin año, subgrupo, comunidad,
# ranking ni comparación con otro país; lo demás queda pendiente («sin
# regla»). La nota empieza por «Porque…», cita las tablas con su sha256 y
# lo pone en relativo y en el tiempo (regla:relativo-v1): mismo trimestre del
# año anterior, 4T de 2019 y máximo de la serie (la crisis de 2008 y el covid
# de 2020 quedan marcados cuando la referencia cae en ellos).
# Modo seco: options(realidad.cd_seco = TRUE) no escribe nada y deja el
# resultado en el atributo «ejemplos».
# =============================================================================

.EE_VERSION <- "epa-edad-v2"

# Tabla del INE (csv_bdsc) a data.frame edad/sexo/periodo/v, con su documento
.ee_tabla <- function(con, t, titulo) {
    url <- sprintf(
        "https://www.ine.es/jaxiT3/files/t/es/csv_bdsc/%s.csv", t
    )
    d <- .of_doc(
        con, "INE", url, sprintf("%s (tabla %s)", titulo, t),
        "Encuesta de Población Activa", "csv",
        paste0("https://www.ine.es/jaxiT3/Tabla.htm?t=", t)
    )
    tb <- utils::read.csv2(
        .of_ruta(con, d), encoding = "UTF-8", stringsAsFactors = FALSE,
        check.names = FALSE, colClasses = "character"
    )
    n <- ncol(tb)
    names(tb)[1:2] <- c("edad", "sexo")
    names(tb)[(n - 1):n] <- c("periodo", "valor")
    if ("Unidad" %in% names(tb)) tb <- tb[tb$Unidad == "Valor absoluto", ]
    tb <- tb[tb$sexo == "Ambos sexos", ]
    tb$v <- as.numeric(sub(",", ".", gsub("\\.", "", tb$valor)))
    list(doc = d, t = tb)
}

.ee_sha <- function(con, doc) {
    s <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT f.sha256 FROM acervo_documento d JOIN fuente f ON ",
            "f.id = d.fuente_id WHERE d.id = ?"
        ),
        params = list(doc)
    )$sha256
    paste0(doc, ", sha256 ", substr(s, 1, 16), "…")
}

# Tasa de paro (%) de un conjunto de edades en cada trimestre, a partir de
# parados y ocupados (miles)
.ee_tasa_edad <- function(par, ocu, edades) {
    p <- par[par$edad %in% edades, ]
    o <- ocu[ocu$edad %in% edades, ]
    pp <- tapply(p$v, p$periodo, sum)
    oo <- tapply(o$v, o$periodo, sum)
    k <- intersect(names(pp), names(oo))
    k <- k[!is.na(pp[k]) & !is.na(oo[k])]
    stats::setNames(100 * pp[k] / (pp[k] + oo[k]), k)
}

.ee_es <- function(x, d = 1) format(
    round(x, d), decimal.mark = ",", big.mark = ".", nsmall = d, trim = TRUE
)
.ee_trim <- function(t) sprintf("%sT%s", substr(t, 6, 6), substr(t, 1, 4))
.ee_ant <- function(t, k = 4L) {
    y <- as.integer(substr(t, 1, 4))
    q <- as.integer(substr(t, 6, 6))
    sprintf("%dT%d", y - (k %/% 4L), q)
}

# Anual: cuándo era el máximo (con marca de 2008 y 2020 si lo toca)
.ee_ciclo <- function(s) {
    pico <- names(which.max(s))
    a <- as.integer(substr(pico, 1, 4))
    sprintf(
        "máximo de la serie: %s %% en %s%s", .ee_es(max(s)), .ee_trim(pico),
        if (a >= 2008 && a <= 2013) " (crisis de 2008 y recesión posterior)"
        else if (a == 2020) " (covid de 2020)" else ""
    )
}

.EE_GEO <- paste0(
    "(*UCP)\\b(comunidad|regi[óo]n|provincia|auton[óo]mic|andaluc|catalu|",
    "madrid|valencia|galicia|euskadi|pa[íi]s vasco|canarias|baleares|",
    "castilla|arag[óo]n|asturias|murcia|extremadura|navarra|cantabria|",
    "rioja|ceuta|melilla|ciudad|municipio|barcelona|sevilla|c[áa]diz|",
    "m[áa]laga|zaragoza|bilbao|donostia|sanl[úu]car|gibraltar|campo de|",
    "eurozona|europa|europe\\w*|\\bue\\b|uni[óo]n europea|alemania|francia|",
    "italia|portugal|grecia|china|india|t[úu]nez|but[áa]n|marruecos|ocde|",
    "eurostat|estados unidos|eeuu|reino unido|argentina|m[ée]xico|mundo)\\b"
)
.EE_OTRO <- paste0(
    "(*UCP)\\b(mujeres?|hombres?|femenin\\w+|extranjer\\w+|inmigrant\\w+|",
    "titulad\\w+|licenciad\\w+|universitari\\w+|\\w*cualificad\\w+|estudios|",
    "formad\\w+|fijos? discontinu\\w+|registrad\\w+|larga duraci[óo]n|",
    "doble|triple|mitad|veces|puntos|m[áa]s que|menos que|media|promedio|",
    "l[íi]der\\w*|lidera\\w*|encabez\\w+|ranking|peor tasa|peores|",
    "mayor (tasa|paro|nivel)|m[áa]s alta|cola de|",
    "frente a|respecto|las j[óo]venes|j[óo]venes (de ellas|mujeres)|",
    "(lgtb\\w*|privaci[óo]n|migraci[óo]n|soledad|formaci[óo]n profesional)|",
    "reducci[óo]n|redujo|ca[íi]da|descenso|encuentre trabajo)\\b"
)
.EE_PASADO <- paste0(
    "(*UCP)\\b(cuando|entonces|aquel|aquella|dej[óo]|dejaron|lleg[óo]|",
    "llegamos|llegaron|heredamos|hered[óo]|estaba|estuvo|ten[íi]amos|",
    "ten[íi]a|hab[íi]a|hubo|fue|era|eran|superaba|super[óo]|alcanz[óo]|",
    "alcanzaba|rondaba|hace \\d+|hace (un|una|dos|tres|diez|veinte|cinco)|",
    "hace a[ñn]os|[ée]poca|crisis|ustedes|rajoy|zapatero|15m|pandemia|",
    "baj[óo]|redujo|desde|hasta|ha ca[íi]do|han ca[íi]do|se ha reducido|",
    "mitad de hace|tiempos|recuerd\\w+|recordar\\w*|r[ée]cord|inefable)\\b"
)

# Un año distinto del de la emisión (o dos) hace de la frase un dato histórico
.ee_anio_ajeno <- function(x, em) {
    y <- as.integer(regmatches(
        x, gregexpr("(?<![\\d.,])(?:19|20)\\d\\d(?![\\d.,])", x, perl = TRUE)
    )[[1]])
    length(y) > 0 && any(y != as.integer(substr(em, 1, 4)))
}

#' Contrastar el paro de los jóvenes y los ocupados frente a 2019 con la EPA
#'
#' Ver cabecera de `R/contraste_epa_edad.R`. Escribe `coincide` y
#' `no_coincide` con autor `regla:epa-edad-v2` (una propuesta hasta que una
#' persona la verifique).
#' @param aplicar escribir en la base (si no, solo devuelve los contrastes)
#' @export
contraste_epa_edad <- function(con, autor = "regla:epa-edad-v2",
                               aplicar = TRUE) {
    seco <- isTRUE(getOption("realidad.cd_seco", FALSE)) || !aplicar
    tp <- .ee_tabla(con, 65219, "EPA: tasas de paro por sexo y grupo de edad")
    pa <- .ee_tabla(con, 65218, "EPA: parados por sexo y grupo de edad")
    oc <- .ee_tabla(con, 65109, "EPA: ocupados por sexo y grupo de edad")
    g25 <- c("De 16 a 19 años", "De 20 a 24 años")
    g30 <- c(g25, "De 25 a 29 años")
    tj <- list(
        m25 = .ee_tasa_edad(pa$t, oc$t, g25),
        m30 = .ee_tasa_edad(pa$t, oc$t, g30)
    )
    ocup <- stats::setNames(
        oc$t$v[oc$t$edad == "Total"] * 1000, oc$t$periodo[oc$t$edad == "Total"]
    )
    ocup <- ocup[!is.na(ocup)]
    ultima <- list(periodo = max(names(tj$m25)))
    yy <- as.integer(substr(ultima$periodo, 1, 4))
    q <- as.integer(substr(ultima$periodo, 6, 6))
    ultima$fecha <- as.Date(sprintf(
        "%d-%02d-01", if (q == 4) yy + 1 else yy, c(5, 8, 11, 2)[q]
    ))
    .mk_reset(con, autor)
    a <- .mk_cand(con, "(paro|desempleo|parad|desemplead|ocupad|empleados)")
    a <- a[nchar(a$literal) <= 400, ]
    a$literal <- .norm_miles(a$literal)
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    ej <- list()
    escribir <- function(id, estado, doc, nota, filas) {
        if (!seco) afirmacion_contrastar(
            con, id, estado, doc, nota, autor = autor, cifras = filas
        )
    }
    for (k in seq_len(nrow(a))) {
        x <- tolower(a$literal[k])
        em <- a$emision[k]
        sr <- function() n[["sin_regla"]] <<- n[["sin_regla"]] + 1L
        if (.cd_fut(x) || grepl(.EE_GEO, x, perl = TRUE)) {
            sr()
            next
        }
        # ---------------- 1. paro de los jóvenes
        joven <- grepl(paste0(
            "(*UCP)\\b(j[óo]venes|juvenil|menores de (25|30)|menos de (25|30)",
            "|de 16 a 24|entre 16 y 24|menores de treinta)\\b"
        ), x, perl = TRUE) &&
            grepl("(*UCP)\\b(paro|desempleo|parad\\w+|desemplead\\w+)\\b", x,
                  perl = TRUE)
        if (joven) {
            xg <- gsub(paste0(
                "(*UCP)\\b(menores|menos) de (25|30|treinta)( a[ñn]os)?|",
                "entre 16 y 24|de 16 a 24( a[ñn]os)?"), "", x, perl = TRUE)
            p <- .cd_pcts(xg)
            # otra cifra grande (467.000 menores en paro…) sin comparar
            otra_cifra <- grepl(paste0(
                "(*UCP)\\d{1,3}(\\.\\d{3})+|\\bmill[óo]n(es)?\\b|",
                "\\bmil\\b|\\b\\d+ de cada \\d+"), xg, perl = TRUE)
            if (length(p) != 1 || otra_cifra || is.na(p[[1]]$v) ||
                p[[1]]$v < 3 || p[[1]]$v > 80 ||
                grepl(.EE_OTRO, x, perl = TRUE) ||
                grepl(.EE_PASADO, x, perl = TRUE) || .ee_anio_ajeno(x, em)) {
                sr()
                next
            }
            tri <- .trimestre_de(x, em, ultima)
            gr <- if (grepl("(menores|menos) de (30|treinta)", x)) "m30" else
                "m25"
            if (is.na(tri) || is.na(tj[[gr]][tri])) {
                sr()
                next
            }
            s <- tj[[gr]]
            o <- unname(s[tri])
            p1 <- p[[1]]
            # v2: la cifra no es de ese trimestre pero sí de otro anterior de la
            # serie (p. ej. el 56 % de 2013): habla de otro periodo, sin regla
            hist_ok <- any(abs(s[names(s) < tri] - p1$v) <= 1, na.rm = TRUE)
            ok <- switch(
                p1$rel,
                ">" = o > p1$v, "<" = o < p1$v,
                tolerancia_cuota(p1$v, o, isTRUE(p1$aprox))$ok
            )
            tq <- if (p1$rel == "=") tolerancia_cuota(
                p1$v, o, isTRUE(p1$aprox)
            )$texto else sprintf(
                "«%s»: desigualdad, sin margen.",
                if (p1$rel == ">") "más de" else "menos de"
            )
            edades <- if (gr == "m30") "16 a 29" else "16 a 24"
            ant <- unname(s[.ee_ant(tri)])
            p19 <- unname(s["2019T4"])
            hist_gt <- p1$rel == ">" && any(s[names(s) < tri] > p1$v,
                na.rm = TRUE)
            if (!ok && ((hist_ok && p1$rel == "=") || hist_gt)) {
                sr()
                next
            }
            estado <- if (ok) "coincide" else "no_coincide"
            nota <- sprintf(
                paste0(
                    "Porque la EPA (INE, total nacional, ambos sexos) da en ",
                    "el %s una tasa de paro del %s %% entre las personas de ",
                    "%s años (parados / activos de los grupos de edad; ",
                    "tablas 65218 y 65109: %s; %s), y la frase dice %s %%. ",
                    "%s En el tiempo: mismo trimestre del año anterior, %s ",
                    "%%; ",
                    "4T de 2019 (antes de la pandemia), %s %%; %s. ",
                    "Regla %s, sin verificar por una persona."
                ),
                .ee_trim(tri), .ee_es(o), edades, .ee_sha(con, pa$doc),
                .ee_sha(con, oc$doc), p1$cif, tq, .ee_es(ant), .ee_es(p19),
                .ee_ciclo(s), .EE_VERSION
            )
            escribir(
                a$id[k], estado, pa$doc, nota,
                list(list(
                    cifra_dicha = paste0(p1$cif, " %"), valor_dicho = p1$v,
                    unidad = "%", magnitud = paste("paro de", edades, "años"),
                    periodo = tri, serie = "ine_epa",
                    medida = "INE, EPA: parados / activos de 16 a 24 años",
                    valor_oficial = round(o, 2), veredicto = estado,
                    seguridad = "media",
                    porque = tq, documento_id = pa$doc,
                    tendencia = lapply(
                        names(s)[names(s) >= .ee_ant(tri, 40L) &
                                     names(s) <= tri],
                        function(t) list(t, round(unname(s[t]), 2))
                    )
                ))
            )
            n[[estado]] <- n[[estado]] + 1L
            ej[[length(ej) + 1]] <- data.frame(
                id = a$id[k], estado = estado, literal = a$literal[k],
                nota = nota
            )
            next
        }
        # ---------------- 2. ocupados frente al 4T de 2019
        ref <- paste0(
            "(*UCP)(antes de la pandemia|antes del covid|antes de la crisis ",
            "del covid|pre-?pandemia|desde la pandemia|desde el covid|que en ",
            "2019|desde 2019|respecto a 2019|frente a 2019|desde finales de ",
            "2019|cuarto trimestre de 2019)"
        )
        if (!grepl(ref, x, perl = TRUE)) {
            sr()
            next
        }
        m <- regmatches(x, regexec(paste0(
            "(*UCP)(?<![\\d.,])(\\d+(?:,\\d+)?|\\d{1,3}(?:\\.\\d{3})+)",
            "\\s*(millones|mil)?\\s+(?:de\\s+)?(?:personas\\s+)?",
            "(?:nuev[oa]s\\s+)?(ocupad[oa]s|empleados|personas trabajando)",
            "\\s+m[áa]s\\b"
        ), x, perl = TRUE))[[1]]
        if (length(m) != 4) {
            sr()
            next
        }
        v <- .cd_num(m[2]) * switch(m[3], millones = 1e6, mil = 1e3, 1)
        if (is.na(v) || v < 1e5 || .ee_anio_ajeno(
            gsub("2019", "", x, fixed = TRUE), em) ||
            grepl("afiliad", x)) {
            sr()
            next
        }
        tri <- .trimestre_de(x, em, ultima)
        if (is.na(tri) || is.na(ocup[tri]) || is.na(ocup["2019T4"])) {
            sr()
            next
        }
        o <- unname(ocup[tri] - ocup["2019T4"])
        cmp <- tolerancia_comparar(v, o, x, tolerancia_pos(x, v))
        estado <- if (cmp$ok) "coincide" else "no_coincide"
        rel <- 100 * (unname(ocup[tri]) / unname(ocup["2019T4"]) - 1)
        nota <- sprintf(
            paste0(
                "Porque la EPA (INE, tabla 65109: %s) da %s millones de ",
                "ocupados en el %s y %s millones en el 4T de 2019 (último ",
                "trimestre ",
                "antes del covid: la base no cae en el valle de 2020 ni en ",
                "el pico de 2008): %s millones más (%s %%), y la frase dice ",
                "%s. Margen %s. En relativo y en el ",
                "tiempo: el aumento es del %s %% sobre 2019 en un periodo de ",
                "%s años. Regla %s, sin verificar por una persona."
            ),
            .ee_sha(con, oc$doc), .ee_es(unname(ocup[tri]) / 1e6, 2),
            .ee_trim(tri), .ee_es(unname(ocup["2019T4"]) / 1e6, 2),
            .ee_es(o / 1e6, 2), .ee_es(rel), m[1], cmp$motivo, .ee_es(rel),
            .ee_es(
                (as.integer(substr(tri, 1, 4)) * 4 +
                     as.integer(substr(tri, 6, 6)) - 2019 * 4 - 4) / 4, 1
            ),
            .EE_VERSION
        )
        escribir(
            a$id[k], estado, oc$doc, nota,
            list(list(
                cifra_dicha = m[1], valor_dicho = v, unidad = "personas",
                magnitud = "ocupados más que en el 4T de 2019", periodo = tri,
                serie = "ine_epa", medida = "INE, EPA: ocupados (total)",
                valor_oficial = round(o), valor_inicio = unname(ocup["2019T4"]),
                valor_fin = unname(ocup[tri]),
                veredicto = estado, seguridad = "media", porque = cmp$motivo,
                documento_id = oc$doc
            ))
        )
        n[[estado]] <- n[[estado]] + 1L
        ej[[length(ej) + 1]] <- data.frame(
            id = a$id[k], estado = estado, literal = a$literal[k], nota = nota
        )
    }
    message(sprintf(
        paste0(
            "EPA por edad y frente a 2019: %d frases con paro u ocupados · %d ",
            "coinciden · %d no coinciden · %d sin regla"
        ),
        nrow(a), n[["coincide"]], n[["no_coincide"]], n[["sin_regla"]]
    ))
    invisible(structure(n, ejemplos = do.call(rbind, ej)))
}
