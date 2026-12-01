# =============================================================================
# promesas_tipo.R  —  Tipo de promesa y medida asociada (regla:promesa-tipo-v1)
#
# Para determinar incumplimientos por TIPO de promesa,
# en programas y en promesas/compromisos dichos. Aquí solo el clasificador
# (fase 1); las reglas de desenlace de cada tipo vienen después.
#
# Tipos (reglas públicas en modelo/promesas/tipos.csv, indicadores en
# modelo/promesas/indicadores_meta.csv):
#   negativa «no habrá…», «no indultaremos…»: incumple si un acto oficial lo
#   contradice
#   presupuestaria dotar X millones: PGE aprobados o prorrogados y, si existe,
#   ejecución
#   cuantitativa    meta numérica: serie oficial al vencer el plazo
#   normativa       ley, derogación, real decreto: BOE y tramitación
#   institucional crear organismo, plan, agencia: real decreto, orden o acuerdo
#   no_medible      vaga o fragmento: se marca así, con su motivo, y no cuenta
#
# Solo hace clasificación local con expresiones regulares (sin API, sin GPU).
# Resultado, sin verificar: creado_por = regla:promesa-tipo-v1.
#
# API: promesa_tipo_reglas(), promesa_tipo(frases), promesa_tipo_evaluar()
# =============================================================================

.VERSION_TIPO <- "promesa-tipo-v1"
.ORDEN_TIPO <- c("negativa", "presupuestaria", "cuantitativa", "normativa",
    "institucional")

#' Reglas de tipo de promesa
#' @export
promesa_tipo_reglas <- function(dir = "modelo/promesas") {
    r <- utils::read.csv(file.path(dir, "tipos.csv"), stringsAsFactors = FALSE,
        encoding = "UTF-8")
    r[order(r$orden), ]
}

.pt_rx <- function(p, x) {
    if (is.na(p) || !nzchar(p)) return(rep(FALSE, length(x)))
    grepl(paste0("(*UCP)", p), x, ignore.case = TRUE, perl = TRUE)
}

# verbos de esfuerzo sin objeto verificable (motivo de «no_medible»)
.PT_ESFUERZO <- paste0("\\b(impulsar\\w*|fomentar\\w*|promover\\w*|",
    "promoveremos|reforzar\\w*|reforzaremos|garantizar\\w*|mejorar\\w*|",
    "mejoraremos|apoyar\\w*|apoyaremos|defender\\w*|defenderemos|",
    "potenciar\\w*|potenciaremos|favorecer\\w*|favoreceremos|avanzar|",
    "avanzaremos|trabajar\\w*|trabajaremos|fortalecer\\w*|fortaleceremos|",
    "facilitar\\w*|facilitaremos|incentivar\\w*|incentivaremos|",
    "visibilizar\\w*|sensibilizar\\w*|combatir\\w*|combatiremos|luchar\\w*|",
    "lucharemos|proteger\\w*|protegeremos|velar\\w*|velaremos|priorizar\\w*|",
    "priorizaremos|extender\\w*|ampliar\\w*|ampliaremos|incrementar\\w*|",
    "aumentar\\w*|reducir\\w*|reduciremos|seguir\\w*|continuar\\w*|",
    "continuaremos|recuperar\\w*|recuperaremos|estimular\\w*|estimularemos|",
    "colaborar\\w*|colaboraremos|coordinar\\w*|coordinaremos|compromiso|",
    "compromís|difundir\\w*|dignificar\\w*|consolidar\\w*|consolidaremos|",
    "afrontar\\w*|afrontaremos|abordar\\w*|abordaremos|atender\\w*|",
    "atenderemos|apostar\\w*|apostaremos)\\b")

#' Clasifica promesas por tipo
#'
#' @param frases vector de frases.
#' @return data.frame con tipo, regla (id de la regla que decide), tipos_todos
#'   (todos los tipos que casan, por orden), meta (cifra y unidad si es
#'   cuantitativa o presupuestaria) y motivo_no_medible.
#' @export
promesa_tipo <- function(frases, reglas = promesa_tipo_reglas(),
        origen = NULL) {
    f <- gsub("[[:space:]\u0007\u0083]+", " ", as.character(frases))
    n <- length(f)
    casa <- matrix(FALSE, n, length(.ORDEN_TIPO),
        dimnames = list(NULL, .ORDEN_TIPO))
    regla <- matrix(NA_character_, n, length(.ORDEN_TIPO),
        dimnames = list(NULL, .ORDEN_TIPO))
    conf <- matrix("alta", n, length(.ORDEN_TIPO),
        dimnames = list(NULL, .ORDEN_TIPO))
    for (i in seq_len(nrow(reglas))) {
        r <- reglas[i, ]
        ok <- .pt_rx(r$patron, f) & !.pt_rx(r$excluir, f)
        nuevo <- ok & !casa[, r$tipo]
        casa[nuevo, r$tipo] <- TRUE
        regla[nuevo, r$tipo] <- r$id
        if (!is.null(r$confianza)) conf[nuevo, r$tipo] <- r$confianza
    }
    # promesas dichas (Diario, Moncloa): una cifra suelta no es una meta; exige
    # la cifra en la misma cláusula que el verbo de promesa en primera persona
    if (!is.null(origen)) {
        dicha <- origen %in%
            c("dicha", "dicha_diario", "intervencion", "moncloa")
        prom <- .pt_rx(
            paste0("(?:\\b(?:vamos|voy)\\s+a\\s+\\w+|\\b\\w{3,}(?:aremos|",
                "eremos|iremos|ar[eé]|er[eé]|ir[eé])\\b|",
                "nos\\s+comprometemos\\s+a)[^.;:]{0,80}?\\d[\\d.,]*\\s*(?:%|",
                "por\\s+ciento|euros|€|millones|puntos|plazas|viviendas|horas|",
                "d[ií]as|semanas|meses|mil\\b)"), f)
        quita <- dicha & !prom
        casa[quita, "cuantitativa"] <- FALSE
    }
    largo <- nchar(f)
    primero <- apply(casa, 1,
        function(z) if (any(z)) .ORDEN_TIPO[which(z)[1]] else NA_character_)
    tipo <- ifelse(is.na(primero), "no_medible", primero)
    idx <- cbind(seq_len(n), match(primero, .ORDEN_TIPO))
    r_id <- rep(NA_character_, n)
    ok <- !is.na(primero)
    r_id[ok] <- regla[idx[ok, , drop = FALSE]]
    confianza <- rep(NA_character_, n)
    confianza[ok] <- conf[idx[ok, , drop = FALSE]]
    motivo <- rep(NA_character_, n)
    nm <- tipo == "no_medible"
    motivo[nm] <- ifelse(largo[nm] < 45,
        "fragmento sin verbo ni objeto verificable",
        ifelse(.pt_rx(.PT_ESFUERZO, f[nm]),
            "verbo de esfuerzo sin objeto ni meta verificables",
            "sin objeto verificable"))
    # cifra de la meta (primera con unidad)
    m <- regmatches(f,
        regexpr(
            paste0("\\d[\\d.,]*\\s*(%|por ciento|euros|€|viviendas|plazas|",
                "empleos|puestos|millones|mil millones|escuelas|centros|camas|",
                "hogares|personas|familias|km|MW|GW|toneladas|puntos)"), f,
            perl = TRUE, ignore.case = TRUE))
    meta <- rep(NA_character_, n)
    meta[
        grepl(
            paste0("\\d[\\d.,]*\\s*(%|por ciento|euros|€|viviendas|plazas|",
                "empleos|puestos|millones|mil millones|escuelas|centros|camas|",
                "hogares|personas|familias|km|MW|GW|toneladas|puntos)"), f,
            perl = TRUE, ignore.case = TRUE)] <- m
    meta[!(tipo %in% c("cuantitativa", "presupuestaria"))] <- NA
    todos <- apply(casa, 1, function(z) paste(.ORDEN_TIPO[z], collapse = ";"))
    data.frame(tipo = tipo, regla = r_id, confianza = confianza,
        tipos_todos = todos, meta = meta,
        motivo_no_medible = motivo, version = .VERSION_TIPO,
        stringsAsFactors = FALSE)
}

#' Indicador de una meta cuantitativa o presupuestaria
#'
#' Asocia la frase a un indicador oficial
#' (modelo/promesas/indicadores_meta.csv):
#' el primero que casa. Dice cómo se mide (serie, norma del BOE) y si hay
#' conector («si», «parcial») o falta («falta»: queda anotado para el agente
#' contraste, la promesa no se cuenta mientras tanto).
#' @export
promesa_indicador <- function(frases, dir = "modelo/promesas") {
    ind <- utils::read.csv(file.path(dir, "indicadores_meta.csv"),
        stringsAsFactors = FALSE, encoding = "UTF-8")
    f <- as.character(frases)
    out <- data.frame(indicador = rep(NA_character_, length(f)),
        modo = NA_character_, serie = NA_character_,
        conector = NA_character_, stringsAsFactors = FALSE)
    for (i in seq_len(nrow(ind))) {
        ok <- is.na(out$indicador) &
            grepl(paste0("(*UCP)", ind$patron[i]), f, ignore.case = TRUE,
                perl = TRUE)
        out[ok, ] <- list(ind$indicador[i], ind$modo[i], ind$serie[i],
            ind$conector[i])
    }
    out$indicador[is.na(out$indicador)] <- "sin_indicador"
    out$conector[is.na(out$conector)] <- "falta"
    out
}

#' Evalúa el clasificador de tipos con la muestra etiquetada
#'
#' modelo/promesas/tipos_muestra*.csv (1: ajuste, semilla 20261114; validación,
#' 20261115, antes del ajuste final; cuantitativa, 20261116): muestras al azar
#' de promesas
#' de programas, dichas en el Diario y la rueda de prensa, con la etiqueta
#' «verdad» puesta por asistente:claude (sin verificar): N normativa, I
#' institucional,
#' C cuantitativa, P presupuestaria, G negativa, M no medible, ? ambigua (no
#' cuenta).
#' @return lista con la tabla de precisión por tipo (intervalo de Wilson), la
#'   cobertura sobre no_medible (completitud) y la matriz de confusión.
#' @export
promesa_tipo_evaluar <- function(muestra = c("tipos_muestra",
    "tipos_muestra_validacion", "tipos_muestra_cuantitativa"),
        dir = "modelo/promesas") {
    m <- do.call(rbind, lapply(muestra, function(x) {
        d <- utils::read.csv(file.path(dir, paste0(x, ".csv")),
            stringsAsFactors = FALSE, encoding = "UTF-8")
        d$muestra <- x
        d }))
    m <- m[m$verdad != "?", ]
    p <- promesa_tipo(m$frase, origen = m$origen)
    cod <- c(normativa = "N", institucional = "I", cuantitativa = "C",
        presupuestaria = "P", negativa = "G", no_medible = "M")
    m$pred <- unname(cod[p$tipo])
    wil <- function(k, n) { if (n == 0) return(c(NA, NA))
        z <- 1.96
        ph <- k / n
        d <- 1 + z^2 / n
        c <- (ph + z^2 / (2 * n)) / d
        h <- z * sqrt(ph * (1 - ph) / n + z^2 / (4 * n^2)) / d
        c(c - h, c + h) }
    tipos <- unname(cod[cod != "M"])
    prec <- do.call(rbind, lapply(tipos, function(t) {
        n <- sum(m$pred == t)
        k <- sum(m$pred == t & m$verdad == t)
        w <- wil(k, n)
        data.frame(tipo = names(cod)[cod == t], n_predichas = n, correctas = k,
            precision = if (n) k / n else NA,
            ic_bajo = w[1], ic_alto = w[2], stringsAsFactors = FALSE)
    }))
    tp <- m$verdad %in% tipos
    rec <- data.frame(medibles_reales = sum(tp),
        detectadas = sum(tp & m$pred != "M"),
        con_tipo_correcto = sum(tp & m$pred == m$verdad),
        recall_deteccion = mean(m$pred[tp] != "M"),
        recall_tipo = mean(m$pred[tp] == m$verdad[tp]))
    list(precision = prec, completitud = rec,
        confusion = table(verdad = m$verdad, predicho = m$pred), n = nrow(m))
}

#' Clasificador de tipos frente al banco de casos
#'
#' modelo/programas/banco_desenlace.csv: casos con tipo y desenlace esperados y
#' fuente.
#' Devuelve por caso el tipo esperado, el predicho y, para el desenlace, si hay
#' hoy una
#' ruta de medición (ver `.RUTA_DESENLACE`). La exactitud del desenlace se mide
#' en la fase 2,
#' cuando existan las reglas de desenlace por tipo.
#' @export
promesa_tipo_banco <- function(banco = "modelo/programas/banco_desenlace.csv") {
    b <- utils::read.csv(banco, stringsAsFactors = FALSE, encoding = "UTF-8")
    con_frase <- nzchar(b$frase) & !grepl("^\\(", b$frase)
    b$tipo_predicho <- NA_character_
    b$tipo_predicho[con_frase] <- promesa_tipo(b$frase[con_frase],
        origen = ifelse(b$ambito[con_frase] == "programa", "programa",
            "dicha"))$tipo
    b$tipo_ok <- ifelse(con_frase, b$tipo_predicho == b$tipo_esperado, NA)
    b
}

#' Techo del clasificador por tipo y origen (umbral de publicación)
#'
#' Precisión de cada tipo en las muestras etiquetadas, separada por origen
#' (programa / dicha / dicha_diario). `cuenta` = precisión >= umbral (0,80) y n
#' >= 15:
#' lo que no la supere se guarda pero no cuenta en la ficha. Escribe
#' modelo/promesas/tipos_techo.csv.
#' @export
promesa_tipo_techo <- function(umbral = 0.8, n_min = 15,
        dir = "modelo/promesas",
        muestra = c("tipos_muestra", "tipos_muestra_validacion",
            "tipos_muestra_cuantitativa")) {
    m <- do.call(rbind,
        lapply(muestra,
            function(x) utils::read.csv(file.path(dir, paste0(x, ".csv")),
                stringsAsFactors = FALSE, encoding = "UTF-8")))
    m <- m[m$verdad != "?", ]
    p <- promesa_tipo(m$frase, origen = m$origen)
    cod <- c(normativa = "N", institucional = "I", cuantitativa = "C",
        presupuestaria = "P", negativa = "G")
    m$pred <- unname(cod[p$tipo])
    m$origen2 <- ifelse(m$origen == "programa", "programa",
        ifelse(m$origen == "dicha_diario", "dicha_diario", "dicha"))
    out <- NULL
    for (o in unique(m$origen2)) for (t in names(cod)) {
        x <- m[which(m$origen2 == o & m$pred == cod[t]), ]
        n <- nrow(x)
        if (!n) next
        k <- sum(x$verdad == cod[t])
        ph <- k / n
        z <- 1.96
        d <- 1 + z^2 / n
        ce <- (ph + z^2 / (2 * n)) / d
        h <- z * sqrt(ph * (1 - ph) / n + z^2 / (4 * n^2)) / d
        out <- rbind(out,
            data.frame(tipo = t, origen = o, n = n, correctas = k,
                precision = round(ph, 3),
                ic_bajo = round(ce - h, 3), ic_alto = round(ce + h, 3),
                cuenta = ph >= umbral && n >= n_min,
                version = .VERSION_TIPO, stringsAsFactors = FALSE))
    }
    utils::write.csv(out, file.path(dir, "tipos_techo.csv"), row.names = FALSE,
        fileEncoding = "UTF-8")
    out
}
