# =============================================================================
# moncloa_historico.R  —  La Moncloa 2018-2024: ruedas de prensa y
#                         comparecencias
#                         del presidente (transcripción oficial), con pausas
#                         largas
#
# Para los compromisos («no habrá amnistía», «no indultaremos»).
# Reutiliza las funciones de R/moncloa.R (.mon_turnos, tablas
# transcripcion_oficial*) pero:
#   - User-Agent del proyecto (sin correo): realidad-proyecto/0.1
#     (investigacion)
#   - pausa larga y reintentos: lamoncloa.gob.es corta las conexiones si se le
#     pide seguido (con 15-20 s entre peticiones responde;
#     sin pausa, timeout)
#   - dos índices: ruedas del Consejo de Ministros y «Intervenciones» del
#     presidente (solo comparecencias, ruedas de prensa, entrevistas y
#     declaraciones: las intervenciones en el Congreso ya están en el Diario de
#     Sesiones)
# Reanudable (url única). Parar: touch fuentes/MONCLOA/.parar
# =============================================================================

.MON_INTERV <- "/presidente/intervenciones/Paginas/index.aspx"

.mon_req2 <- function(url, cookies) {
    httr2::request(url) |> httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_cookie_preserve(cookies) |>
        httr2::req_timeout(45) |>
            httr2::req_retry(max_tries = 5, retry_on_failure = TRUE,
                             backoff = function(i) 20 * i)
}

.mon_listado2 <- function(indice, anio, mes) {
    cookies <- tempfile(); on.exit(unlink(cookies))
    url <- paste0(.MON, indice)
    doc <- .mon_req2(url, cookies) |> httr2::req_perform() |>
        httr2::resp_body_html()
    Sys.sleep(12)
    inp <- xml2::xml_find_all(doc,
                              paste0("//form//input[@name][not(@type) or ",
                                     "@type='hidden' or @type='text']"))
    campos <- stats::setNames(as.list(xml2::xml_attr(inp, "value")),
                              xml2::xml_attr(inp, "name"))
    campos[is.na(campos)] <- ""
    sel <- xml2::xml_attr(xml2::xml_find_all(doc, "//select[@name]"), "name")
    campos[grep("ddlMonth$", sel, value = TRUE)] <- as.character(mes)
    campos[grep("ddlYear$", sel, value = TRUE)] <- as.character(anio)
    btn <- xml2::xml_attr(xml2::xml_find_first(doc, "//input[@id='btnSearch']"),
                          "name")
    campos[[btn]] <- "Buscar"
    res <- .mon_req2(url, cookies) |> httr2::req_body_form(!!!campos) |>
        httr2::req_perform() |> httr2::resp_body_html()
    a <- xml2::xml_find_all(res,
                            paste0("//a[@title][contains(@href, '/Paginas/2') ",
                                   "or contains(@href, '/Paginas/1')]"))
    href <- xml2::xml_attr(a, "href"); tit <- xml2::xml_attr(a, "title")
    ok <- grepl("^/.+/Paginas/\\d{4}/.+\\.aspx$", href) &
        grepl("^\\d{1,2}/\\d{2}/\\d{4}\\.", tit)
    if (!any(ok)) return(data.frame(url = character(0), fecha = character(0),
                                    titulo = character(0)))
    f <- as.Date(sub("^(\\d{1,2}/\\d{2}/\\d{4})\\..*$", "\\1", tit[ok]),
                 "%d/%m/%Y")
    x <- data.frame(url = paste0(.MON, href[ok]), fecha = format(f),
                    titulo = trimws(sub("^[^.]+\\.\\s*", "", tit[ok])))
    x[!duplicated(x$url), ]
}

#' Moncloa histórico: ruedas del Consejo de Ministros e intervenciones del
#' presidente
#' @param tipos subconjunto de c("rueda_consejo", "intervencion_presidente")
#' @param desde,hasta meses «AAAA-MM»
#' @param pausa segundos entre páginas (≥10: el servidor corta si se le pide
#' seguido)
#' @export
moncloa_historico <- function(con, desde = "2018-06", hasta = "2024-12",
                              tipos = c("rueda_consejo",
                                        "intervencion_presidente"),
                              dir = "fuentes/MONCLOA", pausa = 12) {
    dir.create(file.path(dir, "ruedas"), recursive = TRUE, showWarnings = FALSE)
    dir.create(file.path(dir, "presidente"), recursive = TRUE,
               showWarnings = FALSE)
    meses <- seq(as.Date(paste0(desde, "-01")), as.Date(paste0(hasta, "-01")),
                 by = "month")
    previo <- Sys.getenv("REALIDAD_USUARIO", NA)
    Sys.setenv(REALIDAD_USUARIO = "regla:moncloa_historico-v1")
    on.exit(.restaurar_usuario(previo), add = TRUE)
    filtro_pres <-
        paste0("(?i)comparecencia|rueda de prensa|entrevista|declaraci[oó]n|",
               "preguntas|conferencia de prensa|balance")
    excluir_pres <-
        "(?i)pleno|sesi[oó]n de control|congreso de los diputados|senado"
    nuevas <- 0L
    for (m in as.list(meses)) {
        for (tipo in tipos) {
            if (file.exists(file.path(dir,
                                  ".parar"))) { message("parada por marcador")
                                                return(invisible(nuevas)) }
            an <- as.integer(format(m, "%Y")); me <- as.integer(format(m, "%m"))
            lis <- tryCatch(.mon_listado2(if (tipo == "rueda_consejo")
                                          .MON_RUEDAS else .MON_INTERV, an, me),
                            error = function(e) { message("Moncloa ", tipo, " ",
                                format(m, "%Y-%m"), ": ", conditionMessage(e))
                                                 NULL })
            Sys.sleep(pausa)
            if (is.null(lis) || !nrow(lis)) next
            if (tipo == "intervencion_presidente")
                lis <- lis[grepl(filtro_pres, lis$titulo, perl = TRUE) &
                           !grepl(excluir_pres, lis$titulo, perl = TRUE), ]
            ya <- DBI::dbGetQuery(con,
                                  sprintf(paste0("SELECT url FROM ",
                                                 "transcripcion_oficial WHERE ",
                                                 "url IN (%s)"),
                                                     .lista_sql(lis$url)))$url
            for (i in which(!lis$url %in% ya)) {
                r <- tryCatch(.mon_req2(lis$url[i], tempfile()) |>
                              httr2::req_perform(),
                              error = function(e) { message("  fallo ",
                              lis$url[i]); NULL })
                Sys.sleep(pausa)
                if (is.null(r)) next
                ruta <- file.path(dir,
                                  if (tipo == "rueda_consejo")
                                  "ruedas" else "presidente",
                                  paste0(sub("\\.aspx$", "",
                                             basename(lis$url[i])), ".html"))
                writeBin(httr2::resp_body_raw(r), ruta)
                tu <- .mon_turnos(xml2::read_html(ruta))
                # sin turnos con hablante: no es transcripción útil
                if (!nrow(tu) || all(is.na(tu$hablante))) next
                id <- nuevo_id("tof")
                .transaccion(con, {
                    .insertar(con, "transcripcion_oficial", list(
                        id = id, origen_id = "lamoncloa", tipo = tipo,
                            url = lis$url[i], titulo = lis$titulo[i],
                        fecha = lis$fecha[i], ruta_html = normalizePath(ruta),
                            sha256_html = digest::digest(file = ruta,
                            algo = "sha256"),
                        palabras = sum(lengths(strsplit(tu$texto, "\\s+"))),
                            descubierto_en = .ahora()))
                    DBI::dbAppendTable(con, "transcripcion_oficial_turno",
                                       cbind(transcripcion_oficial_id = id, tu))
                })
                nuevas <- nuevas + 1L
            }
            message(format(Sys.time()), " · ", format(m, "%Y-%m"), " ", tipo,
                    ": ", nrow(lis), " páginas; nuevas acumuladas ", nuevas)
        }
    }
    .historial(con, "transcripcion_oficial", "*", "moncloa_historico",
               list(desde = desde, hasta = hasta, nuevas = nuevas))
    invisible(nuevas)
}
