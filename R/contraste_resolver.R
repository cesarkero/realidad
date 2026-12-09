# =============================================================================
# contraste_resolver.R  —  Por qué una afirmación sigue pendiente de contraste
#
# Paso 1 del sistema de contraste (2026-12-05, usuario: «hay que implementar un
# sistema de mejora, lo más local posible»). Todo local y con reglas públicas:
# no llama a ninguna API ni cambia ningún veredicto.
#
# De cada afirmación pendiente con cifra deduce, con los catálogos del
# repositorio:
#   indicador  modelo/afirmaciones/indicadores.csv (patrón → indicador, serie)
#   ámbito     modelo/encuestas/provincias.csv (provincias y autonomías),
#              España y una lista corta de países y de la UE
#   periodo    año, trimestre, mes o expresión relativa («el año pasado»)
# y la clasifica en cuatro clases, que son la cola de trabajo:
#   serie_existente  hay conector para esa serie: falta emparejar y comparar
#   fuente_nueva     el indicador no tiene conector todavía (dice cuál falta)
#   falta_contexto   hay indicador, pero sin periodo o con ámbito que la serie
#                    no cubre (territorial o extranjero)
#   sin_indicador    ninguna serie conocida le pega: fuente nueva o no es
#                    contrastable contra una serie
#
# Las series con conector no se declaran a mano: son las que ya aparecen en
# `contraste_cifra`, es decir, las que algún contraste_*.R ha sabido usar.
#
# API pública:
#   contraste_resolver()        →  escribe afirmacion_resolucion (tabla 076)
#   contraste_resolucion_resumen()  →  reparto por clase e indicador
# =============================================================================

.RESOLVER_VERSION <- "regla:resolver-v1"

# Catálogo de indicadores, sin los comodines y sin patrones que no compilan
.res_indicadores <- function(f = "modelo/afirmaciones/indicadores.csv") {
    d <- utils::read.csv(f, encoding = "UTF-8", stringsAsFactors = FALSE)
    ok <- vapply(d$patron, function(p)
        !inherits(try(grepl(p, "x", perl = TRUE), silent = TRUE),
            "try-error"), TRUE)
    d <- d[ok & nzchar(d$serie) & d$serie != "organismos_citados", ]
    d[order(d$orden), ]
}

# Series que algún conector sabe usar (las que ya están en contraste_cifra)
.res_series_con_conector <- function(con) {
    s <- DBI::dbGetQuery(con, paste0(
        "SELECT DISTINCT serie FROM contraste_cifra ",
        "WHERE serie IS NOT NULL AND serie <> ''"))$serie
    unique(s)
}

# Provincias y autonomías; los nombres con barra («Araba/Álava») cuentan los
# dos lados
.res_territorios <- function(f = "modelo/encuestas/provincias.csv") {
    p <- utils::read.csv(f, encoding = "UTF-8", stringsAsFactors = FALSE)
    t <- unique(unlist(strsplit(c(p$nombre, p$ccaa_nom), "/")))
    t <- trimws(t)
    tipo <- ifelse(t %in% unlist(strsplit(p$ccaa_nom, "/")), "autonomia",
        "provincia")
    data.frame(nombre = t[nchar(t) > 3], tipo = tipo[nchar(t) > 3],
        stringsAsFactors = FALSE)
}

.RES_ESTADO <- "\\b(Espa\u00f1a|espa\u00f1ol\\w*|nacional|estatal)\\b"
.RES_UE <- paste0("\\b(Uni\u00f3n Europea|UE|Europa|europe[ao]\\w*|",
    "Eurostat|eurozona|zona euro)\\b")
.RES_FUERA <- paste0("\\b(Marruecos|Francia|Alemania|Italia|Portugal|",
    "Estados Unidos|EE\\.? ?UU|OCDE|mundial|China|Rusia|Ucrania|",
    "Reino Unido|Argentina|Venezuela|Países Bajos|Holanda|Suecia|",
    "Dinamarca|Noruega|Finlandia|Grecia|Irlanda|Polonia|Hungr\u00eda)\\b")

# Ámbito de una frase: el más concreto que aparezca
.res_ambito <- function(txt, terr) {
    hay <- vapply(terr$nombre, function(n)
        grepl(paste0("\\b", .escapar_regex(n), "\\b"), txt, perl = TRUE),
        TRUE)
    if (any(hay)) {
        i <- which(hay)[1]
        return(list(tipo = terr$tipo[i], valor = terr$nombre[i]))
    }
    if (grepl(.RES_FUERA, txt, perl = TRUE))
        return(list(tipo = "extranjero",
            valor = regmatches(txt, regexpr(.RES_FUERA, txt, perl = TRUE))))
    if (grepl(.RES_UE, txt, perl = TRUE, ignore.case = TRUE))
        return(list(tipo = "ue", valor = NA_character_))
    if (grepl(.RES_ESTADO, txt, perl = TRUE, ignore.case = TRUE))
        return(list(tipo = "estado", valor = "España"))
    list(tipo = "sin", valor = NA_character_)
}

.RES_MESES <- paste0("\\b(enero|febrero|marzo|abril|mayo|junio|julio|agosto|",
    "septiembre|octubre|noviembre|diciembre)\\b")
.RES_REL <- paste0("\\b(este a\u00f1o|el a\u00f1o pasado|el \u00faltimo a",
    "\u00f1o|los \u00faltimos \\w+ a\u00f1os|hace \\w+ a\u00f1os|este mes|",
    "el mes pasado|este trimestre|el trimestre pasado)\\b")
.RES_TRIM <- "\\b(primer|segundo|tercer|cuarto) trimestre\\b"

# Periodo de una frase: año, trimestre, mes o expresión relativa
.res_periodo <- function(txt) {
    a <- regmatches(txt, regexpr("\\b(19|20)\\d{2}\\b", txt, perl = TRUE))
    if (grepl(.RES_TRIM, txt, perl = TRUE, ignore.case = TRUE))
        return(list(tipo = "trimestre",
            valor = if (length(a)) a[1] else NA_character_))
    if (length(a)) return(list(tipo = "anio", valor = a[1]))
    if (grepl(.RES_MESES, txt, perl = TRUE, ignore.case = TRUE))
        return(list(tipo = "mes",
            valor = regmatches(txt, regexpr(.RES_MESES, txt, perl = TRUE,
                ignore.case = TRUE))))
    if (grepl(.RES_REL, txt, perl = TRUE, ignore.case = TRUE))
        return(list(tipo = "relativo",
            valor = regmatches(txt, regexpr(.RES_REL, txt, perl = TRUE,
                ignore.case = TRUE))))
    list(tipo = "sin", valor = NA_character_)
}

.escapar_regex <- function(x)
    gsub("([.|()\\^{}+$*?\\[\\]])", "\\\\\\1", x, perl = TRUE)

#' Etiquetar por qué siguen pendientes las afirmaciones con cifra
#'
#' No cambia ningún veredicto: solo escribe `afirmacion_resolucion` (una fila
#' por afirmación) con el indicador, el ámbito, el periodo y la clase.
#' @param con Conexión a la base.
#' @param limite Cuántas afirmaciones como mucho (NULL, todas las pendientes
#' con cifra).
#' @param azar TRUE para tomarlas al azar (muestra de prueba).
#' @return data.frame con el reparto por clase.
#' @export
contraste_resolver <- function(con, limite = NULL, azar = FALSE) {
    ind <- .res_indicadores()
    terr <- .res_territorios()
    conect <- .res_series_con_conector(con)
    d <- DBI::dbGetQuery(con, paste0(
        "SELECT id, literal FROM afirmacion WHERE tipo = 'dato' AND ",
        "estado = 'pendiente' AND cifras IS NOT NULL AND cifras <> ''",
        if (azar) " ORDER BY RANDOM()" else "",
        if (is.null(limite)) "" else paste(" LIMIT", limite)))
    if (!nrow(d)) return(invisible(NULL))
    # indicador: el primer patrón del catálogo que case (orden del CSV)
    d$indicador <- NA_character_
    d$serie <- NA_character_
    for (i in seq_len(nrow(ind))) {
        m <- is.na(d$indicador) &
            grepl(ind$patron[i], d$literal, ignore.case = TRUE, perl = TRUE)
        d$indicador[m] <- ind$indicador[i]
        d$serie[m] <- ind$serie[i]
    }
    amb <- lapply(d$literal, .res_ambito, terr = terr)
    per <- lapply(d$literal, .res_periodo)
    d$ambito_tipo <- vapply(amb, `[[`, "", "tipo")
    d$ambito <- vapply(amb, function(x)
        if (length(x$valor) && !is.na(x$valor[1])) as.character(x$valor[1])
        else NA_character_, "")
    d$periodo_tipo <- vapply(per, `[[`, "", "tipo")
    d$periodo <- vapply(per, function(x)
        if (length(x$valor) && !is.na(x$valor[1])) as.character(x$valor[1])
        else NA_character_, "")
    # ¿alguna de las series del indicador tiene conector?
    hay_conector <- vapply(
        strsplit(ifelse(is.na(d$serie), "", d$serie), ";"),
        function(s) any(trimws(s) %in% conect), TRUE)
    d$clase <- ifelse(is.na(d$indicador), "sin_indicador",
        ifelse(d$periodo_tipo == "sin" |
                d$ambito_tipo %in% c("provincia", "municipio", "extranjero"),
            "falta_contexto",
            ifelse(hay_conector, "serie_existente", "fuente_nueva")))
    ahora <- .ahora()
    .transaccion(con, {
        DBI::dbExecute(con, "DELETE FROM afirmacion_resolucion WHERE
            afirmacion_id IN (SELECT id FROM afirmacion WHERE estado =
            'pendiente')")
        DBI::dbAppendTable(con, "afirmacion_resolucion", data.frame(
            afirmacion_id = d$id, indicador = d$indicador, serie = d$serie,
            ambito_tipo = d$ambito_tipo, ambito = d$ambito,
            periodo_tipo = d$periodo_tipo, periodo = d$periodo,
            clase = d$clase, regla = .RESOLVER_VERSION, creado_en = ahora,
            stringsAsFactors = FALSE))
    })
    invisible(as.data.frame(table(clase = d$clase)))
}

#' Reparto de las afirmaciones pendientes por clase e indicador
#' @export
contraste_resolucion_resumen <- function(con, n = 15) {
    cl <- DBI::dbGetQuery(con, paste0(
        "SELECT clase, COUNT(*) n FROM afirmacion_resolucion ",
        "GROUP BY clase ORDER BY n DESC"))
    ind <- DBI::dbGetQuery(con, paste0(
        "SELECT indicador, clase, COUNT(*) n FROM afirmacion_resolucion ",
        "WHERE indicador IS NOT NULL GROUP BY indicador, clase ",
        "ORDER BY n DESC LIMIT ", n))
    list(clases = cl, indicadores = ind)
}
