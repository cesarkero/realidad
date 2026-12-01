# =============================================================================
# conector_senado.R  —  Senado: senadores y Diario de Sesiones del Pleno
#
# Origen: senado_diarios (modelo/origenes/origenes.csv).
#   https://www.senado.es/web/relacionesciudadanos/datosabiertos/catalogodatos/index.html
#   https://www.senado.es/web/actividadparlamentaria/publicacionesoficiales/senado/diariossesiones/index.html
#
# Cada descarga se archiva en fuentes/SENADO/ y se registra como fuente
# (documento_oficial, con sha256). Peticiones con pausa de 60 s y solo de 02:00
# a 06:00 (robots.txt; procesos/10_recoger/senado_noche.sh).
#
# Senadores
#   - Lista: página «Composición desde 1977» (una entrada por senador, con su
#     código idweb y la ÚLTIMA legislatura en la que fue senador). Para la
#     legislatura L interesan los que tienen última legislatura >= L.
#   - Ficha de cada uno: XML de datos abiertos (tipoFich=1): credenciales
#     (procedencia, fecha, baja), partido, formación electoral y grupos
#     parlamentarios con fechas de alta y baja. Algunos senadores recientes
#     no tienen XML (respuesta vacía): se lee entonces la ficha HTML de la
#     web, que trae los mismos datos para la legislatura pedida.
#   - El XML «hemiciclo actual» (tipoFich=20) no sirve: tras la disolución
#     solo trae la Diputación Permanente; el de «composición desde 1977»
#     (tipoFich=10) no trae fechas ni idweb y tiene columnas desplazadas.
#   - La persona se identifica por el idweb (sistema senado_senador) y se
#     guarda el literal oficial «APELLIDOS, NOMBRE» como alias. Si el nombre
#     completo coincide con UN solo diputado o orador del Congreso, se usa
#     ese mismo ente; si hay más de uno, se crea una persona nueva (nunca se
#     funde por un nombre ambiguo).
#
# Diarios de Sesiones (Pleno y Diputación Permanente)
#   - PDF: /legisN/publicaciones/pdf/senado/ds/DS_P_N_k.PDF (Pleno) y
#     DS_DP_N_k.PDF (Diputación Permanente). k es el número de Diario, no el
#     de sesión (una sesión de varios días tiene un Diario por día: el núm.
#     138 es la sesión 83). Se enumeran probando números desde 1 hasta el
#     último que anuncia la página de Diarios, y más allá hasta 3 fallos
#     seguidos. El XML de sesiones plenarias (tipoFich=14) no se usa: está
#     desfasado (se queda en octubre de 2025).
#   - Texto con `pdftotext` en modo por defecto, no `-raw` como en el
#     Congreso: el PDF del Senado es de una columna y `-raw` pega palabras en
#     las cabeceras largas («LaseñoraVICEPRESIDENTATERCERADELGOBIERNO…»), con
#     lo que se perderían turnos. Comprobado: mismo orden de turnos.
#   - Turnos por las cabeceras oficiales (mismas reglas que el Congreso):
#     «El señor APELLIDOS:», «La señora CARGO (Apellidos):». Cada turno es
#     una fila de `intervencion` (organo «Senado: Pleno»), con el texto
#     literal del Diario. Sin índice oficial de intervenciones: no hay hora
#     ni vídeo por turno.
#   - Hablante (reglas fijas, ver .senado_resolver()): apellidos que casan
#     con un único senador de la legislatura; si no, con un único miembro
#     del Gobierno que ha intervenido en el Congreso; «El señor PRESIDENTE:»
#     a secas es quien figura en «PRESIDENCIA DEL EXCMO. SR. D. …». Si no
#     casa o es ambiguo, se guarda la cabecera literal sin enlazar.
#   - Asunto: los «(Núm. exp. …)» del orden del día leídos en el turno
#     anterior se asignan al turno (intervencion_iniciativa).
#
# API pública:
#   senado_descargar_senadores(), senado_cargar_senadores()
#   senado_listar_diarios(), senado_diarios(), senado_extraer_diario()
#   senado_reenlazar(), senado_actualizar()
# =============================================================================

.SENADO_BASE  <- "https://www.senado.es"
# robots.txt del Senado: Crawl-delay 60 y visitas de 02:00 a 06:00
.SENADO_PAUSA <- 60
.SENADO_PAG <- c(
    senadores = paste0("https://www.senado.es/web/composicionorganizacion/sena",
                       "dores/composicionsenado/senadoresdesde1977/consultaord",
                       "en/index.html"),
    diarios   = paste0("https://www.senado.es/web/actividadparlamentaria/publi",
                       "cacionesoficiales/senado/diariossesiones/index.html"))
.SENADO_ORGANO <- c(P = "Senado: Pleno", DP = "Senado: Diputación Permanente")

# --- Descarga ----------------------------------------------------------------

# GET con pausa previa. Con `ruta` guarda el cuerpo en disco; sin ella
# devuelve texto. 404 → NULL (para enumerar Diarios); otro error → stop.
.senado_get <- function(url, ruta = NULL, metodo = "GET") {
    Sys.sleep(.SENADO_PAUSA)
    req <- httr2::request(url) |>
        httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_method(metodo) |>
        httr2::req_retry(max_tries = 3) |>
        httr2::req_timeout(300) |>
        httr2::req_error(is_error = function(resp) FALSE)
    resp <- httr2::req_perform(req, path = ruta)
    st <- httr2::resp_status(resp)
    if (st == 404) { if (!is.null(ruta)) unlink(ruta); return(NULL) }
    if (st >= 400) { if (!is.null(ruta)) unlink(ruta)
                     stop("HTTP ", st, " en ", url) }
    if (metodo == "HEAD") return(TRUE)
    if (!is.null(ruta)) return(invisible(ruta))
    httr2::resp_body_string(resp, encoding = "UTF-8")
}

.senado_existe <- function(url) isTRUE(.senado_get(url, metodo = "HEAD"))

# "XV" → 15 (misma tabla de legislaturas que el Congreso)
.senado_num_leg <- function(legislatura) {
    n <- match(legislatura, .LEGISLATURAS) - 1L
    if (is.na(n)) stop("Legislatura desconocida: ", legislatura)
    n
}

#' Descargar la lista y las fichas de senadores de una legislatura
#'
#' Cada pasada se guarda en una carpeta con la fecha
#' (`dir/AAAAMMDD/`); si ya hay una de hace menos de `max_edad` días se
#' reutiliza sin volver a pedir nada (las fichas cambian poco y son ~300
#' peticiones).
#'
#' @param dir Carpeta de archivo (p.ej. `fuentes/SENADO/senadores`).
#' @param legislatura Legislatura en romanos (`"XV"`).
#' @param max_edad Días de validez de una pasada anterior.
#' @return data.frame `idweb`, `literal` ("APELLIDOS, NOMBRE"), `formato`
#'   (`xml` o `html`), `url`, `ruta`, `sha256`, `fecha_captura`; atributo
#'   `lista` con la página de la lista archivada.
#' @export
senado_descargar_senadores <- function(dir, legislatura = "XV", max_edad = 7) {
    n <- .senado_num_leg(legislatura)
    previas <- sort(list.files(dir, pattern = "^[0-9]{8}$"), decreasing = TRUE)
    previas <- previas[file.exists(file.path(dir, previas,
                                             sprintf("lista_L%d.tsv", n)))]
    reciente <- length(previas) &&
        as.Date(previas[1], "%Y%m%d") > Sys.Date() - max_edad
    sub_dir <- file.path(dir,
                         if (reciente) previas[1] else format(Sys.Date(),
                         "%Y%m%d"))
    dir.create(sub_dir, showWarnings = FALSE, recursive = TRUE)
    indice <- file.path(sub_dir, sprintf("lista_L%d.tsv", n))
    if (file.exists(indice)) {
        d <- utils::read.delim(indice, colClasses = "character",
                               encoding = "UTF-8", quote = "")
        attr(d, "lista") <- d$lista[1]; d$lista <- NULL
        return(d)
    }

    # Lista: enlaces «Acceso a la ficha de APELLIDOS, NOMBRE»
    # …?legis=L&id1=IDWEB
    ruta_lista <- file.path(sub_dir, "senadores_desde_1977.html")
    if (!file.exists(ruta_lista)) .senado_get(.SENADO_PAG[["senadores"]],
                                              ruta_lista)
    html <- paste(readLines(ruta_lista, encoding = "UTF-8", warn = FALSE),
                  collapse = "\n")
    m <- regmatches(html, gregexpr(
        paste0("title=\"Acceso a la ficha de ([^\"]+)\" ",
               "href=\"[^\"]*\\?legis=([0-9]+)&(?:amp;)?id1=([0-9]+)\""), html,
                   perl = TRUE, useBytes = TRUE))[[1]]
    Encoding(m) <- "UTF-8"   # useBytes: sin él, 45 s en una página de 4 MB
    lista <- unique(data.frame(
        literal = .senado_entidades(sub(paste0("^title=\"Acceso a la ficha de ",
                                               "([^\"]+)\".*$"), "\\1", m)),
        ultima  = as.integer(sub(".*\\?legis=([0-9]+)&.*", "\\1", m)),
        idweb   = sub(".*id1=([0-9]+)\"$", "\\1", m)))
    lista <- lista[lista$ultima >= n, ]
    if (!nrow(lista)) stop("La lista de senadores no trae ninguno de la Leg. ",
                           legislatura)

    filas <- lapply(seq_len(nrow(lista)), function(i) {
        id <- lista$idweb[i]
        url <- sprintf("%s/web/ficopendataservlet?tipoFich=1&cod=%s&legis=%d",
                       .SENADO_BASE, id, n)
        ruta <- file.path(sub_dir, sprintf("ficha_%s.xml", id))
        if (!file.exists(ruta)) .senado_get(url, ruta)
        formato <- "xml"
        # Sin XML (respuesta vacía): ficha HTML de la web para esa legislatura
        if (!file.exists(ruta) || file.size(ruta) == 0) {
            unlink(ruta)
            url <-
                sprintf(paste0("%s/web/composicionorganizacion/senadores/compo",
                               "sicionsenado/fichasenador/index.html?legis=%d&",
                               "id1=%s"),
                           .SENADO_BASE, n, id)
            ruta <- file.path(sub_dir, sprintf("ficha_%s.html", id))
            if (!file.exists(ruta)) .senado_get(url, ruta)
            formato <- "html"
        }
        data.frame(idweb = id, literal = lista$literal[i], formato = formato,
                   url = url, ruta = ruta,
                   sha256 = digest::digest(file = ruta, algo = "sha256"),
                   fecha_captura = format(file.mtime(ruta),
                                          "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
    })
    d <- do.call(rbind, filas)
    d$lista <- ruta_lista
    utils::write.table(d, indice, sep = "\t", row.names = FALSE, quote = FALSE,
                       fileEncoding = "UTF-8")
    attr(d, "lista") <- ruta_lista; d$lista <- NULL
    message("Senadores Leg. ", legislatura, ": ", nrow(d), " fichas (",
            sum(d$formato == "html"), " solo en HTML)")
    d
}

# Registra un fichero descargado como fuente. Si la URL ya era fuente y el
# contenido ha cambiado, actualiza sha256/ruta y lo deja en el historial.
.senado_fuente <- function(con, url, ruta, titulo, fecha_publicacion = NULL,
                           fecha_captura = .ahora(),
                           licencia = "Datos abiertos del Senado") {
    sha <- digest::digest(file = ruta, algo = "sha256")
    f <- DBI::dbGetQuery(con,
                         "SELECT id, sha256 FROM fuente WHERE url_original = ?",
                         params = list(url))
    if (nrow(f)) {
        if (is.na(f$sha256) || f$sha256 != sha) {
            DBI::dbExecute(con,
                           paste0("UPDATE fuente SET sha256 = ?, ruta_archivo ",
                                  "= ?, fecha_captura = ? WHERE id = ?"),
                           params = list(sha, ruta, fecha_captura, f$id))
            .historial(con, "fuente", f$id, "captura",
                       list(sha256 = sha, ruta_archivo = ruta))
        }
        return(f$id)
    }
    alta_fuente(con, "documento_oficial", url,
                descubierto_via = "conector:senado_diarios",
                titulo = titulo, fecha_publicacion = fecha_publicacion,
                    fecha_captura = fecha_captura,
                sha256 = sha, ruta_archivo = ruta, origen_id = "senado_diarios",
                medio_id = .senado_ente(con), licencia = licencia)
}

.senado_ente <- function(con) {
    id <- DBI::dbGetQuery(con,
                          paste0("SELECT ente_id FROM origen WHERE id = ",
                                 "'senado_diarios'"))$ente_id
    if (!length(id) || is.na(id))
        stop(paste0("El origen senado_diarios no está sincronizado o no tiene ",
                    "ente: ejecuta origenes_sincronizar()."))
    id
}

# --- Senadores ---------------------------------------------------------------

#' Cargar senadores en la base de datos
#'
#' Por cada senador de la legislatura: persona (identificador
#' `senado_senador` = idweb, alias con el literal oficial) y vínculos con
#' fechas:
#'   - persona `senador` Senado (una por credencial; detalle: legislatura y
#'     procedencia, p.ej. «Leg. XV · Electo: Almería»)
#'   - persona `miembro_grupo` grupo parlamentario del Senado (alta–baja)
#'   - persona `electo_por` formación electoral (o partido, si no consta
#'     formación: senadores designados)
#'
#' @param descargas Salida de `senado_descargar_senadores()`.
#' @return Invisible: `c(senadores, nuevos, enlazados_congreso)`.
#' @export
senado_cargar_senadores <- function(con, descargas, legislatura = "XV") {
    previo <- .como_conector("senado_diarios")
    on.exit(.restaurar_usuario(previo), add = TRUE)
    n <- .senado_num_leg(legislatura)
    senado <- .senado_ente(con)

    # Diputados y oradores del Congreso por nombre normalizado (para no
    # duplicar a quien ha sido diputado y senador). Solo vale si es único.
    cong <- DBI::dbGetQuery(con, "SELECT ente_id, valor
        FROM ente_identificador
        WHERE sistema IN ('congreso_diputado', 'congreso_orador')")
    cong$clave <- .senado_norm(cong$valor)
    cong <- unique(cong[, c("ente_id", "clave")])
    n_cong <- table(cong$clave)
    # Dos senadores de la lista con el mismo nombre: tampoco se enlazan
    n_lista <- table(.senado_norm(descargas$literal))

    ya <- DBI::dbGetQuery(con,
                          paste0("SELECT valor FROM ente_identificador WHERE ",
                                 "sistema = 'senado_senador'"))$valor
    res <- c(senadores = 0L, nuevos = 0L, enlazados_congreso = 0L)
    for (i in seq_len(nrow(descargas))) {
        d <- descargas[i, ]
        ficha <- if (d$formato == "xml") .senado_ficha_xml(d$ruta,
            n) else .senado_ficha_html(d$ruta, d$literal)
        if (is.null(ficha) || !nrow(ficha$credenciales)) {
            message("Sin datos de la Leg. ", legislatura, " en la ficha ",
                    d$idweb, " (", d$literal, ")")
            next
        }
        .transaccion(con, {
            fuente <- .senado_fuente(con, d$url, d$ruta,
                                     sprintf(paste0("Senado, ficha de ",
                                                    "senador: %s (Leg. %s)"),
                                                        d$literal, legislatura),
                                     fecha_captura = d$fecha_captura)
            persona <- DBI::dbGetQuery(con, "SELECT ente_id
                FROM ente_identificador
                WHERE sistema = 'senado_senador' AND valor = ?",
                                       params = list(d$idweb))$ente_id
            if (!length(persona)) {
                clave <- .senado_norm(d$literal)
                previo_cong <- cong$ente_id[cong$clave == clave]
                if (length(previo_cong) == 1 && n_cong[[clave]] == 1 &&
                    n_lista[[clave]] == 1) {
                    persona <- previo_cong
                    res[["enlazados_congreso"]] <- res[["enlazados_congreso"]] +
                        1L
                    .historial(con, "ente", persona, "identificador",
                               list(sistema = "senado_senador", valor = d$idweb,
                                    metodo = "nombre_completo_unico_congreso",
                                    literal = d$literal))
                } else {
                    persona <- alta_ente(con, "persona",
                                         .senado_nombre_natural(d$literal))
                    res[["nuevos"]] <- res[["nuevos"]] + 1L
                }
                DBI::dbExecute(con,
                               paste0("INSERT INTO ente_identificador ",
                                      "(ente_id, sistema, valor) VALUES (?, ",
                                      "'senado_senador', ?)"),
                               params = list(persona, d$idweb))
            }
            DBI::dbExecute(con,
                           paste0("INSERT OR IGNORE INTO ente_alias (ente_id, ",
                                  "alias) VALUES (?, ?)"),
                           params = list(persona, d$literal))

            cr <- ficha$credenciales
            for (j in seq_len(nrow(cr))) {
                detalle <- sprintf("Leg. %s · %s", legislatura,
                                   cr$procedencia[j])
                vincular(con, persona, senado, "senador", desde = cr$desde[j],
                         hasta = cr$hasta[j],
                         detalle = detalle, fuente_id = fuente)
                partido <- if (!is.na(cr$formacion[j]))
                    cr$formacion[j] else cr$partido[j]
                if (!is.na(partido)) {
                    p_id <- ente_por_identificador(con, "senado_partido",
                                                   partido, "partido",
                                                   .senado_titulo(partido))
                    vincular(con, persona, p_id, "electo_por",
                             desde = cr$desde[j], detalle = detalle,
                             fuente_id = fuente)
                }
            }
            gr <- ficha$grupos
            for (j in seq_len(nrow(gr))) {
                nombre_g <- .senado_titulo(gr$nombre[j])
                if (!grepl("Senado", nombre_g)) nombre_g <- paste(nombre_g,
                    "(Senado)")
                g_id <- ente_por_identificador(con, "senado_grupo",
                                               gr$nombre[j],
                                               "grupo_parlamentario", nombre_g)
                vincular(con, persona, g_id, "miembro_grupo",
                         desde = gr$desde[j], hasta = gr$hasta[j],
                         detalle = sprintf("Leg. %s · %s", legislatura,
                                           gr$siglas[j]), fuente_id = fuente)
            }
        })
        res[["senadores"]] <- res[["senadores"]] + 1L
    }
    .historial(con, "origen", "senado_diarios", "carga_senadores",
               c(as.list(res), legislatura = legislatura))
    message("Senadores Leg. ", legislatura, ": ", res[["senadores"]],
            " cargados (", res[["nuevos"]],
            " personas nuevas, ", res[["enlazados_congreso"]],
                " enlazadas a su ente del Congreso; ",
            sum(descargas$idweb %in% ya), " ya estaban)")
    invisible(res)
}

# Ficha XML (tipoFich=1) → list(credenciales, grupos) de la legislatura n.
# Los literales traen etiquetas <meta …> dentro del CDATA: se quitan.
.senado_ficha_xml <- function(ruta, n) {
    x <- xml2::read_xml(ruta)
    leg <- xml2::xml_find_first(x,
                                sprintf(paste0("//legislaturas/legislatura[nor",
                                               "malize-space(numLeg) = '%d']"),
                                                   n))
    if (inherits(leg, "xml_missing")) return(NULL)
    txt <- function(nodos, xp) vapply(nodos, function(nd) {
        v <- trimws(gsub("\\s+", " ",
                         gsub("<[^>]*>", "",
                              xml2::xml_text(xml2::xml_find_first(nd, xp)))))
        if (is.na(v) || !nzchar(v)) NA_character_ else v
    }, character(1))
    cred <- xml2::xml_find_all(leg, "./credenciales/credencial")
    grp  <- xml2::xml_find_all(leg, "./gruposParlamentarios/grupoParlamentario")
    list(
        credenciales = data.frame(
            procedencia = sub("\\s*\\.$", "", txt(cred, "./procedLiteral")),
            desde       = .senado_fecha(txt(cred, "./procedFecha")),
            hasta       = .senado_fecha(txt(cred, "./bajaLiteral")),
            partido     = txt(cred, "./partidoNombre"),
            formacion   = txt(cred, "./formElecNombre")),
        grupos = data.frame(
            nombre = txt(grp, "./grupoNombre"),
                siglas = txt(grp, "./grupoSiglas"),
            desde  = .senado_fecha(txt(grp, "./grupoAltaFec")),
                hasta = .senado_fecha(txt(grp, "./grupoBajaFec"))))
}

# Ficha HTML (solo cuando no hay XML). Bloque «Datos generales» de la
# legislatura pedida: procedencia, «Fecha: dd/mm/aaaa», «Baja (motivo):
# dd/mm/aaaa», grupo actual y «Partido político: …»; y la lista «Grupos
# anteriores» («NOMBRE (SIGLAS) dd/mm/aaaa a dd/mm/aaaa»).
.senado_ficha_html <- function(ruta, literal) {
    h <- xml2::read_html(ruta)
    ul <- xml2::xml_find_first(h,
                               paste0("//span[@class='text_s' and ",
                                      "starts-with(normalize-space(.), ",
                                      "'Fecha:')]/ancestor::ul[1]"))
    if (inherits(ul, "xml_missing")) return(NULL)
    li <- trimws(gsub("\\s+", " ",
                      xml2::xml_text(xml2::xml_find_all(ul, "./li"))))
    primero <- function(patron) { v <- li[grepl(patron, li)]
                                  if (length(v)) v[1] else NA_character_ }
    cred <- data.frame(
        procedencia = sub("\\s*\\.$", "",
                          primero("^(Electo|Electa|Designado|Designada)\\b")),
        desde = .senado_fecha(primero("^Fecha:")),
            hasta = .senado_fecha(primero("^Baja")),
        partido = sub("^Partido político:\\s*", "",
                      primero("^Partido político:")), formacion = NA_character_)

    patron_g <-
        "^(.+?) \\(\\s*([^()]+?)\\s*\\)\\s*(?:([0-9/]{10}) a ([0-9/]{10}))?$"
    ant <- trimws(gsub("\\s+", " ",
                       xml2::xml_text(xml2::xml_find_all(h,
                       "//div[@id='anteriores_grupos']//li"))))
    actual <- primero("^GRUPO .*\\)$")
    filas <- c(ant[grepl(patron_g, ant, perl = TRUE)], actual[!is.na(actual)])
    grupos <- data.frame(
        nombre = sub(patron_g, "\\1", filas, perl = TRUE),
            siglas = sub(patron_g, "\\2", filas, perl = TRUE),
        desde = .senado_fecha(sub(patron_g, "\\3", filas, perl = TRUE)),
        hasta = .senado_fecha(sub(patron_g, "\\4", filas, perl = TRUE)))
    # El grupo actual sin fechas solo cuenta si no está ya en «Grupos
    # anteriores»
    grupos <- grupos[!(duplicated(grupos$nombre) &
                       is.na(grupos$desde)), , drop = FALSE]
    list(credenciales = cred, grupos = grupos)
}

# --- Diarios de Sesiones -----------------------------------------------------

#' Enumerar los Diarios de Sesiones del Pleno (y Diputación Permanente)
#'
#' Prueba (petición HEAD) los números de Diario desde 1 hasta el último que
#' anuncia la página de Diarios y sigue hasta `fallos_max` ausencias seguidas.
#' Los que ya están en `conocidos` no se piden.
#'
#' @param series `"P"` (Pleno) y/o `"DP"` (Diputación Permanente).
#' @param conocidos URLs ya registradas (no se vuelven a comprobar).
#' @return data.frame `serie`, `numero`, `url`.
#' @export
senado_listar_diarios <- function(legislatura = "XV", series = c("P", "DP"),
                                  conocidos = character(0),
                                  fallos_max = 3) {
    n <- .senado_num_leg(legislatura)
    html <- .senado_get(.SENADO_PAG[["diarios"]])
    filas <- list()
    for (s in series) {
        anunciados <- regmatches(html,
                                 gregexpr(sprintf(
                                     paste0("/legis%d/publicaciones/pdf/senado",
                                            "/ds/DS_%s_%d_[0-9]+\\.PDF"), n, s,
                                                n), html))[[1]]
        tope <- max(c(0L,
                      as.integer(sub(".*_([0-9]+)\\.PDF$", "\\1", anunciados))))
        k <- 0L; fallos <- 0L; hay <- integer(0)
        repeat {
            k <- k + 1L
            u <-
                sprintf(paste0("%s/legis%d/publicaciones/pdf/senado/ds/DS_%s_%",
                               "d_%d.PDF"), .SENADO_BASE, n, s, n, k)
            if (u %in% conocidos || .senado_existe(u)) { hay <- c(hay, k)
                fallos <- 0L; next }
            # Huecos por debajo del último anunciado no cuentan como final
            if (k > tope) { fallos <- fallos + 1L
                            if (fallos >= fallos_max) break }
        }
        if (length(hay))
            filas[[s]] <- data.frame(serie = s, numero = hay,
                                     url = sprintf(
                                         paste0("%s/legis%d/publicaciones/pdf/",
                                                "senado/ds/DS_%s_%d_%d.PDF"),
                                                    .SENADO_BASE, n, s, n, hay))
    }
    do.call(rbind,
            c(filas,
              list(data.frame(serie = character(0), numero = integer(0),
                              url = character(0)))))
}

#' Descargar, registrar y partir en turnos los Diarios de Sesiones
#'
#' Incremental y reanudable: los Diarios ya registrados no se vuelven a
#' enumerar ni descargar, y solo se procesan los que no tienen aún la
#' extracción de turnos en el historial.
#'
#' @param dir Carpeta de archivo de PDFs (p.ej. `fuentes/SENADO/diarios`).
#' @param max_diarios Máximo de Diarios a procesar en esta pasada.
#' @return Invisible: data.frame resumen por Diario procesado.
#' @export
senado_diarios <- function(con, dir, legislatura = "XV", series = c("P", "DP"),
                           max_diarios = Inf) {
    previo <- .como_conector("senado_diarios")
    on.exit(.restaurar_usuario(previo), add = TRUE)
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    n <- .senado_num_leg(legislatura)
    patron_url <- sprintf("%%/legis%d/publicaciones/pdf/senado/ds/DS_%%", n)
    registrados <- DBI::dbGetQuery(con, "SELECT id, url_original
        FROM fuente
        WHERE origen_id = 'senado_diarios' AND url_original LIKE ?",
                                   params = list(patron_url))

    lista <- senado_listar_diarios(legislatura, series,
                                   conocidos = registrados$url_original)
    message("Diarios del Senado (Leg. ", legislatura, "): ", nrow(lista),
            " publicados, ",
            sum(!lista$url %in% registrados$url_original), " sin registrar")

    # Altas: descargar y registrar los nuevos
    for (i in which(!lista$url %in% registrados$url_original)) {
        ruta <- file.path(dir, .nombre_archivo(lista$url[i]))
        if (!file.exists(ruta)) .senado_get(lista$url[i], ruta)
        if (!file.exists(ruta) ||
            !identical(readBin(ruta, "raw", 4), charToRaw("%PDF"))) {
            unlink(ruta); message("No es un PDF: ", lista$url[i]); next
        }
        meta <- .senado_meta_diario(ruta)
        .senado_fuente(con, lista$url[i], ruta,
            sprintf("Diario de Sesiones del Senado, %s, núm. %d (Leg. %s)",
                               sub("^Senado: ", "",
                                   .SENADO_ORGANO[[lista$serie[i]]]),
                                   lista$numero[i], legislatura),
                       fecha_publicacion = meta$fecha,
                           licencia = "Diario de Sesiones del Senado")
    }

    # Extracción: los registrados sin turnos extraídos, los más antiguos primero
    pend <- DBI::dbGetQuery(con, "
        SELECT f.id, f.url_original
        FROM fuente f
        WHERE f.origen_id = 'senado_diarios' AND f.url_original LIKE ? AND NOT
            EXISTS (SELECT 1 FROM historial h WHERE h.tabla = 'fuente' AND
            h.registro_id = f.id AND h.accion = 'extraccion_turnos')
        ORDER BY f.fecha_publicacion, f.url_original",
        params = list(patron_url))
    pend <- utils::head(pend, max_diarios)
    res <- lapply(pend$id, function(f) tryCatch(
        c(fuente = f, senado_extraer_diario(con, f, legislatura)),
        error = function(e) { message("Senado (", f, "): ",
                                      conditionMessage(e)); NULL }))
    res <- do.call(rbind, res)
    invisible(res)
}

#' Partir un Diario de Sesiones del Senado en turnos de palabra
#'
#' Comprueba el PDF archivado (sha256), lo convierte a texto, lo parte por
#' las cabeceras oficiales y guarda cada turno en `intervencion` con su
#' hablante si se resuelve sin ambigüedad (ver cabecera del fichero). No
#' hace nada si el Diario ya tiene turnos.
#'
#' @param fuente_id Fuente del Diario (creada por `senado_diarios()`).
#' @return Invisible: `c(turnos, enlazados, expedientes)`.
#' @export
senado_extraer_diario <- function(con, fuente_id, legislatura = "XV") {
    previo <- .como_conector("senado_diarios")
    on.exit(.restaurar_usuario(previo), add = TRUE)
    f <- DBI::dbGetQuery(con,
                         paste0("SELECT url_original, sha256, ruta_archivo ",
                                "FROM fuente WHERE id = ?"),
                                    params = list(fuente_id))
    if (nrow(f) != 1 || is.na(f$ruta_archivo) || !file.exists(f$ruta_archivo))
        stop("Fuente sin PDF archivado: ", fuente_id)
    if (!identical(digest::digest(file = f$ruta_archivo, algo = "sha256"),
                   f$sha256))
        stop("El PDF archivado no coincide con su sha256: ", f$ruta_archivo)
    if (DBI::dbGetQuery(con,
                        paste0("SELECT COUNT(*) AS n FROM intervencion WHERE ",
                               "fuente_id = ?"),
                                   params = list(fuente_id))$n > 0) {
        message(basename(f$ruta_archivo), ": ya tiene turnos")
        return(invisible(c(turnos = 0L, enlazados = 0L, expedientes = 0L)))
    }

    cve   <- sub("\\.PDF$", "", basename(f$url_original), ignore.case = TRUE)
    serie <- sub("^DS_([A-Z]+)_.*$", "\\1", cve)
    meta  <- .senado_meta_diario(f$ruta_archivo)
    tr    <- .senado_turnos(f$ruta_archivo)
    hab   <- .senado_resolver(con, tr, legislatura, meta$presidencia)

    ids <- vapply(seq_len(nrow(tr)), function(i) nuevo_id("int"), character(1))
    filas <- data.frame(
        id = ids,
            clave_externa = sprintf("senado:%s:%04d", cve, seq_len(nrow(tr))),
        fuente_id = rep(fuente_id, nrow(tr)), hablante_id = hab$ente_id,
            orador_literal = tr$cabecera,
        cargo = hab$cargo, organo = rep(.SENADO_ORGANO[[serie]], nrow(tr)),
        sesion = rep(meta$fecha, nrow(tr)), pagina = tr$pagina,
            texto = tr$texto,
        texto_origen = rep("pdf_oficial", nrow(tr)),
            texto_extraido_en = rep(.ahora(), nrow(tr)),
        creado_por = rep(usuario_actual(), nrow(tr)),
            creado_en = rep(.ahora(), nrow(tr)), row.names = NULL)

    ex <- tr$expedientes
    inis <- do.call(rbind, c(lapply(seq_len(nrow(tr)), function(i) {
        e <- ex[[i]]
        if (is.null(e) || !nrow(e)) return(NULL)
        data.frame(intervencion_id = ids[i], num_expediente = e$num_expediente,
                   objeto_iniciativa = e$objeto, autor = e$autor)
    }),
        list(data.frame(intervencion_id = character(0),
                        num_expediente = character(0),
                        objeto_iniciativa = character(0),
                            autor = character(0)))))
    inis <- inis[!duplicated(inis[, c("intervencion_id", "num_expediente")]), ]

    res <- c(turnos = nrow(tr), enlazados = sum(!is.na(hab$ente_id)),
             expedientes = nrow(inis))
    .transaccion(con, {
        if (nrow(filas)) DBI::dbAppendTable(con, "intervencion", filas)
        if (nrow(inis)) DBI::dbAppendTable(con, "intervencion_iniciativa", inis)
        .historial(con, "fuente", fuente_id, "extraccion_turnos",
                   c(as.list(res), sesion = meta$fecha,
                     sesion_num = meta$sesion, presidencia = meta$presidencia,
                         reglas = paste0("pdftotext (modo por defecto) + ",
                                         "cabeceras El señor/La señora")))
    })
    message(basename(f$ruta_archivo), " (", meta$fecha, "): ", res[["turnos"]],
            " turnos, ", res[["enlazados"]], " con hablante enlazado, ",
                res[["expedientes"]], " enlaces a expedientes")
    invisible(res)
}

# Portada del Diario: fecha («17 de agosto de 2023»), número de sesión
# («Sesión núm. 83») y quién preside («PRESIDENCIA DEL EXCMO. SR. D. …»).
.senado_meta_diario <- function(pdf) {
    l <- trimws(system2("pdftotext",
                        c("-enc", "UTF-8", "-l", "1", shQuote(pdf), "-"),
                        stdout = TRUE))
    fecha <- l[grepl("^[0-9]{1,2} de [a-záéíóú]+ de [0-9]{4}$", l)][1]
    ses   <- sub("^Sesión núm\\. ([0-9]+).*$", "\\1",
                 l[grepl("^Sesión núm\\. [0-9]+", l)][1])
    pres  <- l[grepl("^PRESIDENCIA DE", l)][1]
    list(fecha = .senado_fecha_texto(fecha), sesion = ses, presidencia = pres)
}

# PDF → data.frame(pagina, cabecera, mayus, parentesis, texto, expedientes),
# un turno de palabra por fila.
.senado_turnos <- function(pdf) {
    # Modo por defecto (no -raw): ver cabecera del fichero.
    lineas <- system2("pdftotext", c("-enc", "UTF-8", shQuote(pdf), "-"),
                      stdout = TRUE)
    pagina <- cumsum(grepl("\f", lineas, fixed = TRUE)) + 1L
    lineas <- gsub("\f", "", lineas, fixed = TRUE)

    # Cabecera de cada página («DIARIO DE SESIONES DEL SENADO», órgano,
    # «Núm. N», fecha, «Pág. N»): todo hasta la línea «Pág. N» si aparece
    # entre las 12 primeras de la página.
    ruido <- logical(length(lineas))
    for (p in unique(pagina)) {
        i <- which(pagina == p)
        j <- i[seq_len(min(12L, length(i)))]
        k <- j[grepl("^\\s*(Núm\\. [0-9]+ )?Pág\\. [0-9]+\\s*$", lineas[j])]
        if (length(k)) ruido[i[i <= k[1]]] <- TRUE
    }
    # Colofón de la última página («http://www.senado.es», «Edición
    # electrónica preparada por …», depósito legal): de ahí al final.
    colofon <- which(grepl("^Edición electrónica preparada por",
                           trimws(lineas)))
    if (length(colofon)) {
        corte <- colofon[length(colofon)]
        if (corte > 1 &&
            grepl("^https?://www\\.senado\\.es$",
                  trimws(lineas[corte - 1L]))) corte <- corte - 1L
        lineas <- lineas[seq_len(corte - 1L)]
        pagina <- pagina[seq_len(corte - 1L)]
    }

    texto <- paste(lineas, collapse = "\n")
    inicio_linea <- c(1L, cumsum(nchar(lineas) + 1L)[-length(lineas)] + 1L)

    # Misma regla de cabecera que el Congreso (.diario_turnos)
    may <- "A-ZÁÉÍÓÚÑÜÇÀÈÒÏ"
    patron <-
        sprintf(paste0("(?m)^(El señor|La señora) ([%1$s][%1$s0-9'’·.\\-‐‑‒–—]",
                       "*(?:[ \\n,]+[%1$s0-9][%1$s0-9'’·.\\-‐‑‒–—]*)*)(?:[ ",
                       "\\n]*\\(([^)]+)\\))?:"),
                      may)
    m <- gregexpr(patron, texto, perl = TRUE)[[1]]
    if (m[1] == -1) return(data.frame(pagina = integer(0),
                                      cabecera = character(0),
                                      mayus = character(0),
                                      parentesis = character(0),
                                          texto = character(0)))
    ini <- as.integer(m); fin <- ini + attr(m, "match.length")
    cap <- attr(m, "capture.start"); capl <- attr(m, "capture.length")
    plano <- function(v) trimws(gsub("\\s+", " ", v))
    mayus <- plano(substring(texto, cap[, 2], cap[, 2] + capl[, 2] - 1L))
    paren <- ifelse(capl[, 3] > 0,
                    plano(substring(texto, cap[, 3], cap[, 3] +
                                    capl[, 3] - 1L)), NA_character_)
    cuerpo <- substring(texto, fin, c(ini[-1] - 1L, nchar(texto)))

    d <- data.frame(
        pagina     = pagina[findInterval(ini, inicio_linea)],
        cabecera   = plano(substring(texto, ini, fin - 2L)),
        mayus      = mayus, parentesis = paren,
        texto      = plano(cuerpo))
    d$expedientes <- .senado_expedientes(lineas, inicio_linea, ini)
    d
}

# Expedientes del orden del día leídos dentro del texto: «(Núm. exp.
# 624/000009)» o «(Núms. exp. 500/000001 a 500/000259)». El objeto es el
# epígrafe numerado que lo precede («6.1.1. PROPOSICIÓN DE LEY …») y el
# autor la línea «Autor: …» que lo sigue. Un expediente leído en el turno k
# es el asunto de los turnos siguientes hasta que se lee otro (se asigna al
# turno k+1 en adelante; el sumario, antes del primer turno, no cuenta).
.senado_expedientes <- function(lineas, inicio_linea, ini) {
    sin <- vector("list", length(ini))
    l <- trimws(lineas)
    pos <- which(grepl("^\\(Núms?\\. exp\\. [^)]+\\)$", l))
    pos <- pos[inicio_linea[pos] > ini[1]]
    if (!length(pos)) return(sin)

    filas <- lapply(pos, function(j) {
        # epígrafe: hacia atrás hasta la línea que empieza por «N.» / «N.N.»
        k <- j - 1L; trozos <- character(0)
        while (k >= max(1L, j - 12L)) {
            if (nzchar(l[k])) trozos <- c(l[k], trozos)
            if (grepl("^[0-9]+(\\.[0-9]+)*\\.\\s", l[k])) break
            k <- k - 1L
        }
        objeto <- if (length(trozos) &&
                      grepl("^[0-9]+(\\.[0-9]+)*\\.\\s", trozos[1]))
            sub("^[0-9]+(\\.[0-9]+)*\\.\\s+", "",
                paste(trozos, collapse = " ")) else NA_character_
        sig <- l[(j + 1L):min(length(l), j + 3L)]; sig <- sig[nzchar(sig)]
        autor <- if (length(sig) &&
                     grepl("^Autora?:", sig[1])) trimws(sub("^Autora?:", "",
                     sig[1])) else NA_character_
        nums <- sub("^\\(Núms?\\. exp\\. ([^)]+)\\)$", "\\1", l[j])
        nums <- trimws(strsplit(nums, ",\\s*|\\s+y\\s+")[[1]])
        data.frame(turno = findInterval(inicio_linea[j], ini),
                   num_expediente = nums,
                   objeto = objeto, autor = autor)
    })
    ex <- do.call(rbind, filas)
    vigente <- NULL
    for (i in seq_along(ini)) {
        previos <- ex$turno[ex$turno < i]
        if (length(previos))
            vigente <- ex[ex$turno == max(previos), c("num_expediente",
            "objeto", "autor")]
        sin[i] <- list(vigente)
    }
    sin
}

# Hablante de cada turno (reglas fijas, en este orden):
#   1. Paréntesis = apellidos (cabecera «CARGO (Apellidos)»); sin paréntesis,
#      las mayúsculas son los apellidos, salvo un cargo de la Mesa a secas
#      («PRESIDENTE», «VICEPRESIDENTA PRIMERA», «SECRETARIO SEGUNDO»…).
#      Si las mayúsculas son apellidos de senador y hay paréntesis, el
#      paréntesis es el nombre de pila (homónimos).
#   2. Apellidos de UN solo senador de la legislatura → ese senador.
#   3. Si no, apellidos de UN solo miembro del Gobierno con intervenciones en
#      el Congreso (cargo «Ministro…», «…del Gobierno») → esa persona.
#   4. «PRESIDENTE/PRESIDENTA» a secas → quien figura en «PRESIDENCIA DEL
#      EXCMO. SR. D. …» de la portada, si es un senador (y no un
#      vicepresidente en funciones).
#   5. Nada de lo anterior o ambiguo → sin enlazar (queda la cabecera).
.senado_resolver <- function(con, tr, legislatura, presidencia) {
    sen <- DBI::dbGetQuery(con, "
        SELECT DISTINCT a.ente_id, a.alias
        FROM ente_identificador i
        JOIN ente_vinculo v ON v.ente_a = i.ente_id AND v.tipo = 'senador' AND
            v.detalle LIKE ?
        JOIN ente_alias a ON a.ente_id = i.ente_id
        WHERE i.sistema = 'senado_senador'",
        params = list(sprintf("Leg. %s ·%%", legislatura)))
    sen <- sen[grepl(",", sen$alias) & sen$alias == toupper(sen$alias), ]
    # Partícula al final del nombre en el literal oficial: «SILVA MÉNDEZ,
    # MARÍA CARMEN DA» = «DA SILVA MÉNDEZ» en el Diario → va con los apellidos.
    part <- "^(.*), (.*?)((?: (?:DE|DEL|LA|LAS|LOS|DA|DAS|DO|DOS|I|Y))+)$"
    alias <- ifelse(grepl(part, sen$alias, perl = TRUE),
                    sub(part, "\\3 \\1, \\2", sen$alias, perl = TRUE),
                        sen$alias)
    sen$apellidos <- .clave_apellidos(sub(",.*$", "", alias))
    sen$completo  <- .clave_apellidos(sub("^(.*), (.*)$", "\\2 \\1", alias))
    sen$con_nombre <- .clave_apellidos(sub("^(.*), (.*)$", "\\1 \\2", alias))

    gob <- DBI::dbGetQuery(con, "
        SELECT DISTINCT hablante_id AS ente_id, orador_literal FROM intervencion
        WHERE hablante_id IS NOT NULL AND organo NOT LIKE 'Senado:%'
          AND (cargo LIKE '%inistr%' OR cargo LIKE '%Gobierno%')")
    gob$apellidos <- .clave_apellidos(sub(",.*$", "",
                                       .congreso_sin_grupo(gob$orador_literal)))
    gob <- unique(gob[, c("ente_id", "apellidos")])

    unico <- function(ids) { ids <- unique(ids)
                             if (length(ids) == 1) ids else NA_character_ }
    mesa <-
        paste0("^(PRESIDENT|VICEPRESIDENT|SECRETARI)[A-Z]*( ",
               "(PRIMER|SEGUND|TERCER|CUART)[OA])?$")
    clave_may <- .clave_apellidos(tr$mayus)
    es_mesa <- grepl(mesa, chartr("ÁÉÍÓÚ", "AEIOU", tr$mayus))

    # Presidente de la portada (salvo que presida un vicepresidente)
    pres_id <- NA_character_
    if (!is.na(presidencia) && !grepl("VICEPRESIDENT", presidencia)) {
        nom <-
            sub(paste0("^PRESIDENCIA DE(L| LA) EXCM[OA]\\. SR[A]?\\. ",
                       "D(\\.ª|ª)?\\.?\\s*"), "", presidencia)
        pres_id <- unico(sen$ente_id[sen$completo == .clave_apellidos(nom)])
    }

    ente <- rep(NA_character_, nrow(tr)); cargo <- rep(NA_character_, nrow(tr))
    for (i in seq_len(nrow(tr))) {
        apellidos_sen <- !es_mesa[i] && clave_may[i] %in% sen$apellidos
        if (apellidos_sen) {
            # Mayúsculas = apellidos; paréntesis (si hay) = nombre de pila
            cand <- sen$ente_id[sen$apellidos == clave_may[i]]
            if (!is.na(tr$parentesis[i]) && length(unique(cand)) > 1)
                cand <- sen$ente_id[sen$con_nombre ==
                                    .clave_apellidos(paste(tr$mayus[i],
                                    tr$parentesis[i]))]
            ente[i] <- unico(cand)
            next
        }
        if (!is.na(tr$parentesis[i])) {
            cargo[i] <- tr$mayus[i]
            k <- .clave_apellidos(tr$parentesis[i])
            ente[i] <- unico(sen$ente_id[sen$apellidos == k])
            if (is.na(ente[i]) &&
                !k %in% sen$apellidos)
                ente[i] <- unico(gob$ente_id[gob$apellidos == k])
        } else if (es_mesa[i]) {
            cargo[i] <- tr$mayus[i]
            if (grepl("^PRESIDENT[EA]$", tr$mayus[i])) ente[i] <- pres_id
        } else {
            # Apellidos que no son de ningún senador: ¿miembro del Gobierno?
            ente[i] <- unico(gob$ente_id[gob$apellidos == clave_may[i]])
        }
    }
    data.frame(ente_id = ente, cargo = cargo)
}

#' Volver a enlazar los turnos del Senado que quedaron sin hablante
#'
#' Aplica otra vez las reglas de `.senado_resolver()` a los turnos sin
#' hablante (p.ej. tras cargar senadores nuevos o ajustar una regla). Solo
#' rellena `hablante_id` donde ahora hay un candidato único; no cambia los
#' ya enlazados. Cada Diario tocado queda en el historial.
#'
#' @return Invisible: número de turnos enlazados.
#' @export
senado_reenlazar <- function(con, legislatura = "XV") {
    previo <- .como_conector("senado_diarios")
    on.exit(.restaurar_usuario(previo), add = TRUE)
    n <- .senado_num_leg(legislatura)
    x <- DBI::dbGetQuery(con, "
        SELECT x.id, x.fuente_id, x.orador_literal, f.ruta_archivo
        FROM intervencion x
        JOIN fuente f ON f.id = x.fuente_id
        WHERE x.organo LIKE 'Senado:%' AND x.hablante_id IS NULL AND
            f.url_original LIKE ?",
        params = list(sprintf("%%/legis%d/publicaciones/pdf/senado/ds/%%", n)))
    total <- 0L
    for (f in unique(x$fuente_id)) {
        xi <- x[x$fuente_id == f, ]
        # Cabecera guardada → mayúsculas y paréntesis, como en .senado_turnos()
        cab <- sub("^(El señor|La señora) ", "", xi$orador_literal)
        tr <- data.frame(mayus = trimws(sub("\\s*\\(([^)]+)\\)$", "", cab)),
                         parentesis = ifelse(grepl("\\)$", cab),
                                             sub("^.*\\(([^)]+)\\)$", "\\1",
                                                 cab), NA_character_))
        pres <- if (file.exists(xi$ruta_archivo[1]))
            .senado_meta_diario(xi$ruta_archivo[1])$presidencia
        else NA_character_
        hab <- .senado_resolver(con, tr, legislatura, pres)
        ok <- which(!is.na(hab$ente_id))
        if (!length(ok)) next
        .transaccion(con, {
            for (i in ok)
                DBI::dbExecute(con,
                               paste0("UPDATE intervencion SET hablante_id = ",
                                      "? WHERE id = ? AND hablante_id IS NULL"),
                               params = list(hab$ente_id[i], xi$id[i]))
            .historial(con, "fuente", f, "reenlace_hablantes",
                       list(enlazados = length(ok), pendientes = nrow(xi)))
        })
        total <- total + length(ok)
    }
    message("Senado: ", total, " turnos enlazados de nuevo (de ", nrow(x),
            " sin hablante)")
    invisible(total)
}

# --- Utilidades --------------------------------------------------------------

# Nombre para comparar entre sistemas: mayúsculas, sin tildes, solo letras
# y la coma que separa apellidos y nombre ("Matarí Sáez, Juan José" =
# "MATARÍ SÁEZ, JUAN JOSÉ").
.senado_norm <- function(x) {
    x <- toupper(x)
    x <- chartr("ÁÉÍÓÚÜÑÇÀÈÒÏ", "AEIOUUNCAEOI", x)
    x <- gsub("[^A-Z,]+", " ", x)
    x <- gsub("\\s*,\\s*", ", ", x)
    trimws(gsub("\\s+", " ", x))
}

# Entidades HTML de los atributos (&#039; &amp; …) → texto
.senado_entidades <- function(x) {
    if (!length(x)) return(character(0))
    h <- xml2::read_html(paste0("<div>",
                                paste0("<p>", x, "</p>", collapse = ""),
                                "</div>"))
    trimws(xml2::xml_text(xml2::xml_find_all(h, "//p")))
}

# "MATARÍ SÁEZ, JUAN JOSÉ" → "Juan José Matarí Sáez"
.senado_nombre_natural <- function(x)
    .senado_titulo(.congreso_nombre_natural(x))

# Mayúsculas oficiales → nombre propio; partículas en minúscula salvo al
# principio; lo que va entre paréntesis (siglas) se deja en mayúsculas.
.senado_titulo <- function(x) {
    y <- tolower(x)
    y <- gsub("(^|[ \\-'’(/])(\\p{Ll})", "\\1\\U\\2", y, perl = TRUE)
    y <- gsub("(?<= )(De|Del|La|Las|Los|Y|I|En|El|Para|Por|E)(?= )", "\\L\\1",
              y, perl = TRUE)
    gsub("\\(([^)]*)\\)", "(\\U\\1)", y, perl = TRUE)
}

# Última fecha dd/mm/aaaa de un literal → ISO; NA si no hay.
.senado_fecha <- function(x) {
    vapply(x, function(v) {
        if (is.na(v)) return(NA_character_)
        m <- regmatches(v, gregexpr("[0-9]{2}/[0-9]{2}/[0-9]{4}", v))[[1]]
        if (!length(m)) NA_character_ else format(as.Date(m[length(m)],
            "%d/%m/%Y"))
    }, character(1), USE.NAMES = FALSE)
}

# "30 de septiembre de 2026" → "2026-09-30"
.senado_fecha_texto <- function(x) {
    if (is.na(x)) return(NA_character_)
    meses <- c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio",
               "agosto",
               "septiembre", "octubre", "noviembre", "diciembre")
    p <- strsplit(x, " de ", fixed = TRUE)[[1]]
    sprintf("%s-%02d-%02d", p[3], match(tolower(p[2]), meses), as.integer(p[1]))
}

#' Actualizar el Senado: senadores y Diarios de Sesiones
#'
#' Pasada incremental para la lectura diaria (reanudable e idempotente):
#' 1. senadores de la legislatura (fichas, como mucho una descarga cada
#'    `max_edad` días) y nuevo enlace de turnos sin hablante;
#' 2. Diarios de Sesiones nuevos del Pleno y de la Diputación Permanente:
#'    descarga, registro y turnos, hasta `max_diarios` por pasada.
#' Cada paso va por separado: si uno falla, el otro sigue.
#'
#' @param legislatura legislatura en curso (romanos).
#' @export
senado_actualizar <- function(con, dir = "fuentes/SENADO", legislatura = "XV",
                              max_diarios = 30,
                              max_edad = 7) {
    paso <- function(nombre, expr) tryCatch(expr, error = function(e) {
        message("Senado (", nombre, "): ", conditionMessage(e)); NULL })
    r <- list()
    paso("senadores", {
        d <- senado_descargar_senadores(file.path(dir, "senadores"),
                                        legislatura, max_edad)
        r$senadores <- senado_cargar_senadores(con, d,
                                               legislatura)[["senadores"]]
        # Senadores nuevos (designaciones): enlazar turnos que quedaron sin
        # hablante
        r$reenlazados <- senado_reenlazar(con, legislatura)
    })
    # Senadores de la XII-XIV que faltaban (fichas por noche, hasta acabar)
    paso("historicos", {
        h <- senado_historico(con, file.path(dir, "senadores"))
        r$historicos <- h$descargadas
    })
    paso("diarios", {
        x <- senado_diarios(con, file.path(dir, "diarios"), legislatura,
                            max_diarios = max_diarios)
        r$diarios <- if (is.null(x)) 0L else nrow(x)
        r$turnos  <- if (is.null(x)) 0L else sum(as.integer(x[, "turnos"]))
    })
    .historial(con, "origen", "senado_diarios", "actualizacion", r)
    message("Senado: ", paste(names(r), unlist(r), collapse = " · "))
    invisible(r)
}
