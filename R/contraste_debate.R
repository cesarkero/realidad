# =============================================================================
# contraste_debate.R  —  reglas reutilizables surgidas del debate cara a cara
#                        (propuesta 20261122-234010-375081)
# Reglas fijas y públicas, sin modelo de lenguaje; autor `regla:<nombre>-vN`.
# Solo «coincide», «otra_magnitud» y «sin_dato_oficial» se escriben (como el
# resto: el «no coincide» queda en el registro .CD$log y en el resumen). Modo
# seco: options(realidad.cd_seco = TRUE).
#
#   contraste_irregulares_pico(con)   regla:interior-pico-v1: «un 39 % por
#                                     debajo del pico de 2024» (llegadas
#                                     irregulares, informes de Interior)
#   contraste_sin_fuente_abierta(con) regla:sin-fuente-abierta-v1: la cifra
#   pertenece a un indicador cuya serie oficial existe pero NO se puede
#                                      descargar sola (robots.txt o desafío
#                                      anti-bots): pasa a «sin dato oficial» con
#                                      el enlace «solo a mano»
#   contrastes_debate(con)            lanza el CIS y el pico (la de «sin fuente
#                                     abierta» va la última de
#                                     contrastes_oficiales())
# =============================================================================

.ID_PICO <- "pico|m[áa]ximos?|punta|techo"
.ID_BAJO <- "por debajo|menos que|inferior|por encima|m[áa]s que|lejos"

#' Variación frente al pico (año completo, acumulado y 12 meses móviles) de las
#' llegadas irregulares
#' @return lista con las tres ventanas (% de variación) y los documentos, o NULL
#' @export
irregulares_frente_pico <- function(D, anio_pico, clave = "total",
                                    hasta = NULL) {
    D <- D[D$clave == clave, ]
    pico <- D$actual[D$corte == sprintf("%d-12-31", anio_pico)]
    if (!length(pico)) return(NULL)
    cortes <- sort(unique(D$corte[D$anyo > anio_pico &
                                  (is.null(hasta) | D$corte <= hasta)]))
                                  if (!length(cortes)) return(NULL)
    c1 <- max(cortes); anio <- as.integer(substr(c1, 1, 4))
    r <- D[D$corte == c1, ][1, ]
    # acumulado: este año hasta el corte frente al MISMO periodo del año pico
    # (columna «anterior» del informe del año siguiente al pico, mismo día)
    mismo <- D[D$anyo == anio_pico + 1 &
               substr(D$corte, 6, 10) == substr(c1, 6, 10), ]
    ytd_pico <- if (nrow(mismo)) mismo$anterior[1] else NA_real_
    cierre_prev <- D$actual[D$corte == sprintf("%d-12-31", anio - 1)]
    movil <- if (length(cierre_prev)) cierre_prev[1] - r$anterior +
        r$actual else NA_real_
    list(corte = c1, pico = pico, ytd = r$actual, ytd_pico = ytd_pico,
         movil = movil,
         cierre_prev = if (length(cierre_prev)) cierre_prev[1] else NA_real_,
         doc = r$doc,
         v_cierre = if (length(cierre_prev) &&
                        anio - 1 > anio_pico)
                        100 * (cierre_prev[1] / pico - 1) else NA_real_,
         v_ytd = 100 * (r$actual / ytd_pico - 1),
             v_movil = 100 * (movil / pico - 1))
}

#' «Un 39 % por debajo del máximo de 2024»: llegadas irregulares frente a su
#' pico con los informes de Interior
#' @export
contraste_irregulares_pico <- function(con, autor = "regla:interior-pico-v1") {
    D <- interior_irregulares_datos(con)
    if (is.null(D)) { message("Interior pico: sin informes archivados")
                      return(invisible(NULL)) }
    .cd_reset(con, autor)
    cand <- .mk_cand(con, "%|por ciento")
    cand <- cand[nchar(cand$literal) <= 400 &
                 grepl(.ID_PICO, tolower(cand$literal), perl = TRUE) &
                 grepl(.ID_BAJO, tolower(cand$literal), perl = TRUE), ]
    n <- c(coincide = 0L, no_coincide = 0L, sin_regla = 0L)
    for (k in seq_len(nrow(cand))) {
        x <- cand$literal[k]; xl <- tolower(x); em <- as.Date(cand$emision[k])
        ctx <- tolower(paste(xl, .cd_contexto(con, cand$id[k], 3L)[[1]]))
        if (!grepl(paste0("inmigraci[óo]n irregular|migraci[óo]n ",
                          "irregular|llegadas|pateras|cayucos|entradas ",
                          "irregulares|migrantes"), ctx) ||
                              grepl(paste0("encuesta|bar[óo]metro|precio|",
                                           "alquiler|vivienda|deuda"),
                                               xl)) { n[["sin_regla"]] <-
                                               n[["sin_regla"]] + 1L; next }
        yy <- unique(as.integer(regmatches(xl,
                                           gregexpr(
                                               paste0("(?<![\\d.,])20\\d\\d(",
                                                      "?!\\d)"), xl,
                                                          perl = TRUE))[[1]]))
                                                          yy <- yy[yy <
                                                          as.integer(format(em,
                                                          "%Y"))]
        p <- .cd_pcts(xl)
        if (length(yy) != 1 ||
            length(p) != 1) { n[["sin_regla"]] <- n[["sin_regla"]] + 1L; next }
        R <- irregulares_frente_pico(D, yy, "total",
                                     hasta = format(em, "%Y-%m-%d"))
                                     if (is.null(R) ||
                                         as.Date(R$corte) < em -
                                         45) { n[["sin_regla"]] <-
                                         n[["sin_regla"]] + 1L; next }
        vent <- c(`año cerrado más reciente` = R$v_cierre,
                  `acumulado del año frente al mismo periodo del pico` =
                  R$v_ytd, `12 meses móviles` = R$v_movil)
        vent <- vent[is.finite(vent)]
        signo <- if (grepl("por encima|m[áa]s que", xl)) 1 else -1
        res <- lapply(vent,
                      function(v) tolerancia_cuota(p[[1]]$v, abs(v),
                                                   isTRUE(p[[1]]$aprox)))
                                                   ok <- vapply(res,
                                                   function(z) z$ok, NA) &
                                                   (sign(vent) == signo)
        if (!any(ok)) { n[["no_coincide"]] <- n[["no_coincide"]] + 1L
                        .CD$log <- rbind(.CD$log,
                                         data.frame(regla = "interior-pico",
                                                    id = cand$id[k],
                                                    estado = "no_coincide",
                                                    literal = x,
                                                    nota = paste(names(vent),
                                                    round(vent, 1),
                                                    collapse = "; "),
                                                    ctx = FALSE, doc = R$doc,
                                                    stringsAsFactors = FALSE))
                                                    next }
        f1 <- function(z) .cd_es(z, 1)
        f0 <- function(z) format(round(z), big.mark = ".", decimal.mark = ",")
        mejor <- names(vent)[ok][which.min(abs(abs(vent[ok]) - p[[1]]$v))]
        nota <-
            sprintf(paste0("Dice que las llegadas irregulares están un %s %% ",
                           "%s del máximo de %d. Interior, informe quincenal ",
                           "(copia del Internet Archive del PDF oficial) con ",
                           "corte %s: %d completo %s llegadas (mar y tierra); ",
                               "acumulado de %d hasta el corte %s (%s en el ",
                               "mismo periodo del pico). Variación frente al ",
                               "pico: %s. Coincide con «%s» (%s %%). ",
                               "Tolerancia: ±5 puntos desde el 20 %% ",
                               "(decisión del 2026-11-20). ",
                               "Límites: no se sabe qué ventana usa quien ",
                               "habla (por eso se dan las tres); que %d sea ",
                               "el máximo histórico NO se comprueba con los ",
                               "informes archivados (2021-2026); no es una ",
                               "frecuencia por habitante (la población ",
                               "residente crece, el denominador sube). ",
                               "Contraste por regla, sin verificar por una ",
                               "persona."),
                        p[[1]]$cif,
                            if (signo < 0) "por debajo" else "por encima", yy,
                            format(as.Date(R$corte), "%d-%m-%Y"), yy,
                            f0(R$pico), as.integer(substr(R$corte, 1, 4)),
                            f0(R$ytd), f0(R$ytd_pico),
                        paste(sprintf("%s %s %%", names(vent), f1(vent)),
                              collapse = "; "), mejor, f1(vent[[mejor]]), yy)
        filas <- list(list(cifra_dicha = paste0(p[[1]]$cif,
                                                " % por debajo del pico de ",
                                                yy),
                           valor_dicho = p[[1]]$v * signo, unidad = "%",
                           magnitud =
                           "llegadas irregulares a España frente a su máximo",
                           periodo_dicho = as.character(yy),
                           serie = "interior_irregulares",
                           medida = sprintf(paste0("Interior, informe ",
                                                   "quincenal %s: variación ",
                                       "frente al total de %d (%s)"), R$corte,
                                           yy, mejor), periodo = R$corte,
                                           valor_oficial = round(vent[[mejor]],
                                           1), valor_inicio = R$pico,
                                           valor_fin = round(R$movil),
                           veredicto = "coincide", seguridad = "media",
                               porque = sprintf(paste0("La variación del %s ",
                                                       "es %s %%; la cifra ",
                                                       "dicha encaja dentro ",
                                                       "de ±5 puntos. Con ",
                                                       "otras ventanas: %s."),
                                                           mejor,
                                                           f1(vent[[mejor]]),
                                                   paste(sprintf("%s %s %%",
                                                       names(vent), f1(vent)),
                                                       collapse = "; ")),
                                                       documento_id = R$doc))
        .cd_w(con, cand$id[k], "coincide", R$doc, nota, autor, "interior-pico",
              x, FALSE, filas)
        n[["coincide"]] <- n[["coincide"]] + 1L
    }
    message(sprintf(paste0("Interior, frente al pico: %d frases · %d ",
                           "coinciden · %d no coinciden (no escritas) · %d ",
                           "sin regla"), nrow(cand), n[["coincide"]],
                               n[["no_coincide"]], n[["sin_regla"]]))
    invisible(n)
}

#' Cifras de un indicador sin descarga automática posible: «sin dato oficial»
#' con el enlace «solo a mano»
#'
#' Para cada fila de `modelo/contraste/sin_fuente_abierta.csv` (patrón estricto,
#' más estricto que el de `indicadores.csv`) cuya serie, en `series.csv`, está
#' como `solo_a_mano` (robots.txt o desafío anti-bots; no se sortea), un dato
#' pendiente que casa con el patrón, lleva cifra y no tiene contraste pasa a
#' `sin_dato_oficial`, con el organismo, la serie, el enlace y el motivo de
#' `series.csv`. Es el estado honesto de «la serie existe pero no se puede traer
#' sola»; no es «no comprobable». Se rehace en cada pasada.
#' @export
contraste_sin_fuente_abierta <- function(con,
                                         autor =
                                         "regla:sin-fuente-abierta-v1") {
    I <- utils::read.csv(file.path(.raiz(),
                                   "modelo/contraste/sin_fuente_abierta.csv"),
                         stringsAsFactors = FALSE, encoding = "UTF-8",
                         na.strings = "")
    S <- utils::read.csv(file.path(.raiz(), "modelo/fuentes/series.csv"),
                         stringsAsFactors = FALSE, encoding = "UTF-8")
    I <- I[I$serie %in% S$clave[S$modo %in% c("solo_a_mano")], ]
    if (!nrow(I)) return(invisible(NULL))
    I$indicador <- I$nota
    .cd_reset(con, autor)
    cand <- .of_candidatas(con)
    cand <- cand[nchar(cand$literal) <= 400 & grepl("\\d", cand$literal), ]
    n <- 0L; por <- list()
    for (k in seq_len(nrow(cand))) {
        x <- cand$literal[k]; xl <- tolower(x)
        if (grepl(.C2_PROMESA, xl, perl = TRUE) || .cd_fut(xl) ||
            grepl("encuesta|sondeo", xl)) next
        i <- which(vapply(seq_len(nrow(I)),
                          function(j) grepl(I$patron[j], x, perl = TRUE,
                                            ignore.case = TRUE) &&
                          (is.na(I$excluye[j]) ||
                           !grepl(I$excluye[j], x, perl = TRUE,
                                  ignore.case = TRUE)), NA))[1]
                                  if (is.na(i)) next
        s <- S[S$clave == I$serie[i], ][1, ]
        nota <-
            sprintf(paste0("Sin dato oficial automatizable. La serie que lo ",
                           "mide existe: %s, %s (%s). No se descarga sola: %s ",
                           "Hay que comprobarla a mano en esa dirección. ",
                           "Regla por indicador («%s»), sin verificar por una ",
                           "persona."),
                        s$organismo, sub("\\s*\\(.*$", "", s$serie), s$url,
                            sub("\\s+$", "", s$nota), I$indicador[i])
        if (!isTRUE(getOption("realidad.cd_seco", FALSE)))
            afirmacion_contrastar(con, cand$id[k], "sin_dato_oficial", NA, nota,
                                  autor = autor,
                                  cifras = list(list(cifra_dicha =
                                      "(cifra del indicador)", unidad = "",
                                      magnitud = I$indicador[i],
                                      serie = s$clave,
                                      medida = paste0(s$organismo, ": ",
                                      sub("\\s*\\(.*$", "", s$serie)),
                                                     veredicto = "sin_dato",
                                                         seguridad = "baja",
                                                         porque = paste0(
                                                             paste0("La serie ",
                                                                    "oficial ",
                                                                    "existe ",
                                                                    "pero solo",
                                                                    " se puede",
                                                                    " consulta",
                                                                    "r a mano:",
                                                                    " "),
                                                                    s$url))))
        .CD$log <- rbind(.CD$log,
                         data.frame(regla = "sin-fuente-abierta",
                                    id = cand$id[k],
                                    estado = "sin_dato_oficial", literal = x,
                                    nota = nota, ctx = FALSE,
                                    doc = NA_character_,
                                    stringsAsFactors = FALSE))
        n <- n + 1L; por[[I$serie[i]]] <- (por[[I$serie[i]]] %||% 0L) + 1L
    }
    message(sprintf("Sin fuente abierta: %d frases a «sin dato oficial» (%s)",
                    n,
                    paste(names(por), unlist(por), sep = "=", collapse = ", ")))
    invisible(n)
}

# ------------------------------------------------------------------------------
# Relativo de «lideramos el crecimiento»: PIB por habitante en PPA frente a la
# UE (Eurostat tec00114, UE27 = 100)
# ------------------------------------------------------------------------------
.PCPPS_URL <-
    paste0("https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/dat",
           "a/tec00114?format=JSON&lang=EN&geo=ES&geo=EU27_2020&geo=DE&geo=FR&",
           "geo=IT&sinceTimePeriod=2007")

#' PIB por habitante en paridad de poder adquisitivo (UE27 = 100): ES, DE, FR,
#' IT, por año
#' @export
ue_pib_pc_pps <- function(con) {
    d <- .of_doc(con, "Eurostat", .PCPPS_URL,
                 paste0("Eurostat tec00114: PIB por habitante en PPA (UE27 = ",
                        "100), ES, DE, FR, IT, anual"),
                            "Eurostat PIB per cápita PPA", "json",
        "https://ec.europa.eu/eurostat/databrowser/view/tec00114/default/table")
    j <- jsonlite::fromJSON(.of_ruta(con, d), simplifyVector = FALSE)
    geo <- names(unlist(j$dimension$geo$category$index))[
        order(unlist(j$dimension$geo$category$index))]
    tm <- names(unlist(j$dimension$time$category$index))[
        order(unlist(j$dimension$time$category$index))]
    m <- matrix(NA_real_, length(geo), length(tm), dimnames = list(geo, tm))
    for (k in names(j$value)) { k0 <- as.integer(k)
                                m[k0 %/% length(tm) + 1, k0 %% length(tm) +
                                  1] <- j$value[[k]] }
    attr(m, "doc") <- d; m
}

#' Añade a los contrastes de «lidera el crecimiento» (regla:ue-lideramos-v1) el
#' relativo por habitante en PPA; no cambia el estado
#' @export
contraste_ue_pib_pc <- function(con, autor = "regla:ue-pib-pc-v1") {
    m <- ue_pib_pc_pps(con); doc <- attr(m, "doc")
    ult <- colnames(m)[max(which(!is.na(m["ES", ])))]
    a <- DBI::dbGetQuery(con,
                         paste0("SELECT id, nota_contraste FROM afirmacion ",
                                "WHERE contrastado_por = ",
                                "'regla:ue-lideramos-v1' AND verificado_por ",
                                "IS NULL AND nota_contraste NOT LIKE '%PIB ",
                                "por habitante en PPA%'"))
    if (!nrow(a)) return(invisible(0L))
    tx <-
        sprintf(paste0("Relativo por habitante (Eurostat tec00114, PIB por ",
                       "habitante en PPA, UE27 = 100): España %s en 2018, %s ",
                       "en 2019 (antes de la covid), %s en 2020 (caída por el ",
                       "covid) y %s en %s; Alemania %s, Francia %s e Italia ",
                       "%s en %s. El PIB total crece también por la ",
                       "población: por habitante España apenas se acerca a la ",
                       "media de la UE (%+d puntos desde 2018). Rupturas: ",
                       "2020 (covid); 2008 no entra en la ventana."),
                  m["ES", "2018"], m["ES", "2019"], m["ES", "2020"],
                      m["ES", ult], ult, m["DE", ult], m["FR", ult],
                      m["IT", ult], ult,
                      as.integer(m["ES", ult] - m["ES", "2018"]))
    if (!isTRUE(getOption("realidad.cd_seco",
                          FALSE))) for (i in seq_len(nrow(a))) {
        DBI::dbExecute(con,
                       paste0("UPDATE afirmacion SET nota_contraste = ? WHERE ",
                              "id = ? AND verificado_por IS NULL"),
                                  params = list(paste(a$nota_contraste[i], tx),
                                                a$id[i]))
        contraste_cifra_escribir(con, a$id[i],
                                 list(list(cifra_dicha =
                                           "(relativo: PIB por habitante)",
                                           unidad = "UE27 = 100", magnitud =
                                           "PIB por habitante en PPA, España",
                                           serie = "eurostat_pib_pc_pps",
                                           medida = "Eurostat tec00114",
            periodo = ult, valor_oficial = m["ES", ult],
                valor_inicio = m["ES", "2018"], valor_fin = m["ES", ult],
                tendencia = cifra_tendencia(m["ES", ], 0),
                veredicto = "sin_dato", seguridad = "media",
            porque = substr(tx, 1, 480), documento_id = doc)), autor = autor)
    }
    message(sprintf(paste0("PIB por habitante en PPA: %d contrastes de ",
                           "«lidera» con relativo añadido"), nrow(a)))
                           invisible(nrow(a))
}

#' Lanza las reglas del debate (CIS y pico de llegadas).
#' `contraste_sin_fuente_abierta` va la última de `contrastes_oficiales()`: no
#' debe quitarle frases a las reglas con datos
#' @export
contrastes_debate <- function(con) {
    # libera lo marcado en la tanda anterior para que las reglas con datos lo
    # vuelvan a intentar
    .cd_reset(con, "regla:sin-fuente-abierta-v1")
    for (f in list(contraste_cis, contraste_irregulares_pico,
                   contraste_ue_pib_pc))
        tryCatch(f(con),
                 error = function(e) message("Contraste: ",
                                             conditionMessage(e)))
    invisible(TRUE)
}
