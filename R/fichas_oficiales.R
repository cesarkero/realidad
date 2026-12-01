# =============================================================================
# fichas_oficiales.R  —  Fecha y lugar de nacimiento y foto, de fuente oficial
#
# Fuentes (todas primarias; cada página se archiva con su sha256):
#
#   Congreso   buscador oficial de diputados de congreso.es:
#              - lista por legislatura (JSON del propio buscador, con el
#                código codParlamentario de cada diputado en esa legislatura);
#              - ficha del diputado: «Ficha personal» con «Nacido/a el …»
#                (fecha completa; el lugar casi nunca) y la foto oficial
#                /docu/imgweb/diputados/<cod>_<n>.jpg.
#              Se pide UNA ficha por persona: la de su última legislatura.
#              La persona se enlaza por el literal oficial «Apellidos, Nombre»
#              (mismo identificador congreso_diputado de los datos abiertos).
#              Reutilización (https://www.congreso.es/es/cem/aviso-legal): la
#              información del sitio es reutilizable sin alterarla, sin
#              desnaturalizarla, citando la fuente y la fecha de actualización.
#              → foto con copia local y publicable.
#   Senado     ficha XML de datos abiertos (tipoFich=1), ya archivada por
#              senado_descargar_senadores(): <fechaNacimiento> y
#              <lugarNacimiento>. Datos abiertos con licencia CC BY 4.0
#              (https://www.senado.es/web/relacionesciudadanos/datosabiertos/reutilizacion/index.html).
#              La foto no está en los datos abiertos sino en la web
#              (/legisN/senadores/fotos/S<N><credencial>.jpg) y el aviso
#              jurídico (https://www.senado.es/web/avisojuridico/index.html)
#              declara las imágenes propiedad del Senado o de terceros
#              → solo enlace (reutilización «dudosa»), no se publica.
#   La Moncloa biografías registradas por moncloa_biografias(): «Nacido/a
#              en <lugar> en <año>» (solo año). Aviso legal
#              (https://www.lamoncloa.gob.es/Paginas/es_AvisoLegal.aspx):
#              reproducción autorizada citando «Origen de los datos: sitio web
#              de lamoncloa.gob.es. Ministerio de la Presidencia.», salvo
#              derechos de terceros; «las imágenes firmadas Pool Moncloa son
#              de libre acceso» → copia local solo si la foto va firmada
#              «Pool Moncloa»; si no, solo enlace.
#
# Para la METAPOLÍTICA: nacimiento_anio() da el año por persona con la fuente
# oficial por delante de Wikidata.
#
# Aceptación de QID por regla (sin firma humana): wikidata_regla_nacimiento()
# cruza la fecha oficial con P569 y la etiqueta con el nombre oficial. Por
# defecto es un ensayo (no escribe).
#
# API pública:
#   congreso_fichas_personales(), senado_fichas_personales(),
#   moncloa_fichas_personales(), fichas_personales_actualizar()
#   nacimiento_anio(), datos_personales_cobertura()
#   wikidata_regla_nacimiento()
# =============================================================================

.FO_CONG <- "https://www.congreso.es"
.FO_CONDICIONES <- list(
    congreso = c(
        texto = paste(
            paste0("Congreso de los Diputados (congreso.es). Reutilizable sin ",
                    "alterar el contenido ni"),
            paste0("desnaturalizar su sentido, citando la fuente y la fecha ",
                    "de la última actualización.")
        ),
        url = "https://www.congreso.es/es/cem/aviso-legal"
    ),
    senado_datos = c(
        texto =
            paste0(
                "Senado de España, datos abiertos (CC BY 4.0): sin alterar, ",
                "citando la fuente y la fecha."
            ),
        url =
            paste0(
                "https://www.senado.es/web/relacionesciudadanos/datosabiertos/",
                "reutilizacion/index.html"
            )
    ),
    senado_foto = c(
        texto = paste(
            paste0("Foto de la web del Senado, fuera del portal de datos ",
                    "abiertos: el aviso jurídico declara"),
            "las imágenes propiedad del Senado o de terceros. Solo enlace."
        ),
        url = "https://www.senado.es/web/avisojuridico/index.html"
    ),
    moncloa = c(
        texto = paste(
            paste0("Origen de los datos: sitio web de lamoncloa.gob.es. ",
                    "Ministerio de la Presidencia."),
            paste0("Reproducción autorizada salvo derechos de terceros; las ",
                    "imágenes firmadas Pool Moncloa"),
            "son de libre acceso."
        ),
        url = "https://www.lamoncloa.gob.es/Paginas/es_AvisoLegal.aspx"
    )
)
.FO_MESES_EN <- c(
    Jan = 1, Feb = 2, Mar = 3, Apr = 4, May = 5, Jun = 6, Jul = 7, Aug = 8,
    Sep = 9, Oct = 10, Nov = 11, Dec = 12
)
.FO_MESES_ES <- c(
    enero = 1, febrero = 2, marzo = 3, abril = 4, mayo = 5, junio = 6,
    julio = 7, agosto = 8,
    septiembre = 9, setiembre = 9, octubre = 10, noviembre = 11, diciembre = 12
)

# --- Utilidades --------------------------------------------------------------

# GET con pausa previa y reintentos (429/5xx; respeta Retry-After). Devuelve
# la respuesta o NULL (con aviso) si el servidor contesta con error.
.fo_get <- function(url, pausa = 1, metodo = "GET") {
    Sys.sleep(pausa)
    resp <- tryCatch(httr2::request(url) |>
        httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_method(metodo) |>
        httr2::req_timeout(120) |>
        httr2::req_retry(
            max_tries = 4, is_transient = function(r)
                httr2::resp_status(r) %in% c(429, 500, 502, 503, 504),
            backoff = function(i) 20 * i
        ) |>
        httr2::req_error(is_error = function(r) FALSE) |>
        httr2::req_perform(), error = function(e) {
        message("Error de red en ", url, ": ", conditionMessage(e))
        NULL
    })
    if (is.null(resp)) return(NULL)
    if (httr2::resp_status(resp) >= 400) {
        message("HTTP ", httr2::resp_status(resp), " en ", url)
        return(NULL)
    }
    resp
}

# Registra un fichero archivado como fuente (o actualiza sha256 y ruta si la
# URL ya era fuente y el contenido ha cambiado, dejándolo en el historial).
.fo_fuente <- function(
  con, url, ruta, titulo, origen_id, via, licencia, medio_id = NULL,
  fecha_captura = .ahora()
) {
    sha <- digest::digest(file = ruta, algo = "sha256")
    f <- DBI::dbGetQuery(
        con, "SELECT id, sha256 FROM fuente WHERE url_original = ?",
        params = list(url)
    )
    if (nrow(f)) {
        if (is.na(f$sha256) || f$sha256 != sha) {
            DBI::dbExecute(
                con,
                paste0(
                    "UPDATE fuente SET sha256 = ?, ruta_archivo = ?, ",
                    "fecha_captura = ? WHERE id = ?"
                ),
                params = list(sha, ruta, fecha_captura, f$id)
            )
            .historial(
                con, "fuente", f$id, "captura",
                list(sha256 = sha, ruta_archivo = ruta)
            )
        }
        return(f$id)
    }
    if (!is.null(medio_id) && (!length(medio_id) || is.na(medio_id)))
        medio_id <- NULL
    alta_fuente(con, "documento_oficial", url,
        descubierto_via = via, titulo = titulo,
        fecha_captura = fecha_captura, sha256 = sha, ruta_archivo = ruta,
        origen_id = origen_id, medio_id = medio_id, licencia = licencia
    )
}

.fo_nacimiento_guardar <- function(
  con, ente_id, sistema, fecha, precision, lugar, literal, fuente_id
) {
    previo <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT fecha, lugar FROM persona_nacimiento WHERE ente_id = ? ",
            "AND sistema = ?"
        ),
        params = list(ente_id, sistema)
    )
    if (
        nrow(previo) && identical(previo$fecha, fecha) &&
            identical(previo$lugar %in% NA, lugar %in% NA))
        return(invisible(FALSE))
    DBI::dbExecute(con, "INSERT OR REPLACE INTO persona_nacimiento (ente_id,
            sistema, fecha, precision, lugar, literal, fuente_id, capturado_en)
        VALUES (?, ?, ?, ?, ?, ?, ?, ?)",
        params = list(
            ente_id, sistema, fecha, precision, lugar %||% NA_character_,
            literal, fuente_id, .ahora()
        )
    )
    .historial(
        con, "persona_nacimiento", ente_id, if (nrow(previo))
            "cambio" else "alta",
        list(
            sistema = sistema, fecha = fecha, lugar = lugar,
            fuente_id = fuente_id,
            anterior = if (nrow(previo)) previo$fecha else NULL
        )
    )
    invisible(TRUE)
}

.fo_foto_guardar <- function(
  con, ente_id, sistema, clave, url, url_pagina, autor, reutilizacion, cond,
  ruta_local = NA_character_, fuente_id = NA_character_
) {
    sha <- if (!is.na(ruta_local) && file.exists(ruta_local))
        digest::digest(file = ruta_local, algo = "sha256") else NA_character_
    DBI::dbExecute(con, "INSERT OR REPLACE INTO persona_foto (ente_id, sistema,
            clave, url, url_pagina, autor, reutilizacion, condiciones,
            condiciones_url, ruta_local, sha256, fuente_id, capturado_en)
        VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
        params = list(
            ente_id, sistema, clave, url, url_pagina %||%
                NA_character_, autor %||% NA_character_,
            reutilizacion, cond[["texto"]], cond[["url"]], ruta_local, sha,
            fuente_id, .ahora()
        )
    )
    .historial(
        con, "persona_foto", ente_id, "captura",
        list(
            sistema = sistema, clave = clave, url = url,
            reutilizacion = reutilizacion, sha256 = sha
        )
    )
}

# Descarga una imagen a `ruta` (solo si la respuesta es una imagen)
.fo_imagen <- function(url, ruta, pausa = 0.5) {
    if (file.exists(ruta) && file.size(ruta) > 0) return(ruta)
    r <- .fo_get(url, pausa)
    if (is.null(r) || !grepl("^image/", httr2::resp_content_type(r)))
        return(NA_character_)
    dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
    writeBin(httr2::resp_body_raw(r), ruta)
    ruta
}

.fo_texto <- function(x) trimws(gsub("\\s+", " ", x))

# Escritura con reintentos si otra sesión tiene la base bloqueada (los
# conectores corren en paralelo; busy_timeout no siempre basta)
.fo_reintentar <- function(expr, intentos = 60, espera = 20) {
    ex <- substitute(expr)
    env <- parent.frame()
    for (k in seq_len(intentos)) {
        ok <- tryCatch(
            {
                eval(ex, env)
                TRUE
            },
            error = function(e) {
                if (!grepl("locked|busy", conditionMessage(e)) || k == intentos)
                    stop(e)
                message("Base bloqueada, reintento en ", espera, " s")
                FALSE
            }
        )
        if (ok) return(invisible(TRUE))
        Sys.sleep(espera)
    }
}

# --- Congreso ----------------------------------------------------------------

# URL del buscador oficial (GET) con la lista de diputados de la legislatura n
.fo_url_lista <- function(n) paste0(
    .FO_CONG, "/es/busqueda-de-diputados?p_p_id=diputadomodule&p_p_lifecycle=2",
    "&p_p_state=normal&p_p_mode=view&p_p_resource_id=searchDiputados&p_p_cache",
    "ability=cacheLevelPage",
    "&_diputadomodule_idLegislatura=", n,
    "&_diputadomodule_genero=0&_diputadomodule_grupo=all",
    "&_diputadomodule_tipo=2&_diputadomodule_nombre=&_diputadomodule_apellidos",
    "=&_diputadomodule_formacion=all",
    "&_diputadomodule_filtroProvincias=%5B%5D&_diputadomodule_nombreCircunscri",
    "pcion="
)

.fo_url_ficha <- function(cod, n) paste0(
    .FO_CONG, "/es/busqueda-de-diputados?p_p_id=diputadomodule",
    "&p_p_lifecycle=0&p_p_state=normal&p_p_mode=view&_diputadomodule_mostrarFi",
    "cha=true",
    "&codParlamentario=", cod, "&idLegislatura=", if (n == 0)
        "C" else .LEGISLATURAS[n + 1]
) # en romanos: con el número da otra página

# Lista de la legislatura n: archivada en dir/listas/AAAAMMDD_L<n>.json y
# registrada como fuente; reutiliza la de menos de `max_edad` días.
.fo_congreso_lista <- function(con, n, dir, max_edad) {
    d_dir <- file.path(dir, "listas")
    dir.create(d_dir, recursive = TRUE, showWarnings = FALSE)
    previas <- sort(
        list.files(d_dir, pattern = sprintf("^[0-9]{8}_L%02d\\.json$", n)),
        decreasing = TRUE
    )
    ruta <- if (
        length(previas) && as.Date(substr(previas[1], 1, 8), "%Y%m%d") >
            Sys.Date() - max_edad)
        file.path(d_dir, previas[1]) else NULL
    url <- .fo_url_lista(n)
    if (is.null(ruta)) {
        r <- .fo_get(url)
        if (is.null(r)) return(NULL)
        ruta <- file.path(
            d_dir, sprintf("%s_L%02d.json", format(Sys.Date(), "%Y%m%d"), n)
        )
        writeBin(httr2::resp_body_raw(r), ruta)
    }
    j <- jsonlite::fromJSON(ruta)$data
    if (!length(j) || !nrow(j)) return(NULL)
    leg <- .LEGISLATURAS[n + 1]
    .fo_fuente(
        con, url, normalizePath(ruta),
        sprintf("Congreso, buscador de diputados: Leg. %s", leg),
        "congreso_opendata", "conector:congreso_fichas",
        .FO_CONDICIONES$congreso[["texto"]],
        medio_id = DBI::dbGetQuery(
            con, "SELECT ente_id FROM origen WHERE id = 'congreso_opendata'"
        )$ente_id
    )
    data.frame(
        legislatura = leg, n = n, cod = as.integer(j$codParlamentario),
        literal = .fo_texto(j$apellidosNombre)
    )
}

# «Ficha personal» de la página del diputado → list(literal, fecha, lugar, foto)
.fo_congreso_parsear <- function(html) {
    bloque <- regmatches(
        html, regexpr("(?s)<h3>Ficha personal</h3>.*?</p>", html, perl = TRUE)
    )
    txt <- if (length(bloque)) .fo_texto(gsub("<[^>]+>", " ", bloque)) else ""
    txt <- trimws(sub("^Ficha personal", "", txt))
    foto <- regmatches(
        html, regexpr("/docu/imgweb/diputados/[0-9]+_[0-9]+\\.jpg", html)
    )
    res <- list(
        literal = if (nzchar(txt))
            txt else
            NA_character_, fecha = NA_character_, lugar = NA_character_,
        foto = if (length(foto)) paste0(.FO_CONG, foto) else NA_character_
    )
    # «Nacido el Tue Sep 24 00:00:00 CEST 1985» (fecha de Java tal cual) y, a
    # veces, « en <lugar>»
    # Si la hora no es 00:00 (p.ej. «23:00:00 CET» por los cambios de huso de
    # los años cuarenta), la fecha guardada era la medianoche del día siguiente:
    # se suma un día.
    m <- regmatches(
        txt,
        regexec(
            paste0(
                "Nacid[oa] el [A-Z][a-z]{2} ([A-Z][a-z]{2}) ([0-9]{1,2}) ",
                "([0-9]{2}):[0-9]{2}:[0-9]{2} [A-Z]{2,5} ([0-9]{4})(.*)$"
            ),
            txt
        )
    )[[1]]
    if (length(m)) {
        mes <- .FO_MESES_EN[m[2]]
        if (!is.na(mes)) {
            f <- as.Date(sprintf("%s-%02d-%02d", m[5], mes, as.integer(m[3])))
            if (as.integer(m[4]) >= 12) f <- f + 1
            res$fecha <- format(f)
        }
        resto <- trimws(m[6])
        if (grepl("^en ", resto))
            res$lugar <- trimws(sub("[.,;]$", "", sub("^en ", "", resto)))
    }
    # Por si alguna ficha trae la fecha en castellano: «Nacido el 24 de
    # septiembre de 1985 en …»
    if (is.na(res$fecha)) {
        m <- regmatches(
            txt,
            regexec(
                "Nacid[oa] el ([0-9]{1,2}) de ([a-z]+) de ([0-9]{4})(.*)$",
                txt
            )
        )[[1]]
        if (length(m) && !is.na(.FO_MESES_ES[m[3]])) {
            res$fecha <- sprintf(
                "%s-%02d-%02d", m[4], .FO_MESES_ES[m[3]], as.integer(m[2])
            )
            if (grepl("^en ", trimws(m[5])))
                res$lugar <- trimws(
                    sub("[.,;]$", "", sub("^en ", "", trimws(m[5])))
                )
        }
    }
    if (is.na(res$lugar)) {
        m <- regmatches(
            txt, regexec("Nacid[oa] en ([^.]+?)(?: el |\\.|$)", txt)
        )[[1]]
        if (length(m)) res$lugar <- trimws(m[2])
    }
    res
}

# Recalcula desde el literal guardado las fechas del Congreso cuya hora no es
# 00:00 (versión anterior del lector, que no sumaba el día)
.fo_congreso_recalcular <- function(con) {
    d <- DBI::dbGetQuery(con, "SELECT ente_id, fecha, lugar, literal, fuente_id
        FROM persona_nacimiento
        WHERE sistema = 'congreso' AND literal NOT LIKE '% 00:00:00 %'")
    for (i in seq_len(nrow(d))) {
        p <- .fo_congreso_parsear(
            paste0("<h3>Ficha personal</h3><p>", d$literal[i], "</p>")
        )
        if (!is.na(p$fecha) && p$fecha != d$fecha[i])
            .fo_nacimiento_guardar(
                con, d$ente_id[i], "congreso", p$fecha, "dia", p$lugar,
                d$literal[i], d$fuente_id[i]
            )
    }
    invisible(nrow(d))
}

#' Nacimiento y foto oficial de los diputados (congreso.es)
#'
#' Lee la lista oficial de cada legislatura (buscador de congreso.es, que da
#' el código de cada diputado) y, por cada persona de la base con
#' identificador `congreso_diputado`, la ficha de su ÚLTIMA legislatura:
#' «Nacido/a el …» y la foto oficial. Cada ficha se archiva comprimida en
#' `dir/fichas/` y se registra como fuente (sha256); la foto se copia a
#' `dir/fotos/` (el aviso legal del Congreso permite reutilizarla sin
#' alterarla y citando la fuente). Incremental: no vuelve a pedir fichas ya
#' leídas salvo `refrescar = TRUE`.
#'
#' @param legislaturas Legislaturas (romanos) cuya lista se consulta.
#' @param max Máximo de fichas nuevas en esta llamada.
#' @param max_edad Días de validez de una lista ya archivada.
#' @param fotos `FALSE` para no descargar las fotos.
#' @param pausa Segundos entre peticiones.
#' @return Invisible: `c(fichas, con_fecha, con_lugar, fotos, sin_persona)`.
#' @export
congreso_fichas_personales <- function(
  con, dir = "fuentes/CONGRESO/fichas", legislaturas = .LEGISLATURAS, max = Inf,
  max_edad = 30, fotos = TRUE, refrescar = FALSE, pausa = 1
) {
    previo <- .como_conector("congreso_fichas")
    on.exit(.restaurar_usuario(previo), add = TRUE)
    dir.create(file.path(dir, "fichas"), recursive = TRUE, showWarnings = FALSE)
    on.exit(
        .fo_reintentar(.transaccion(con, .fo_congreso_recalcular(con))),
        add = TRUE
    )
    ns <- rev(match(legislaturas, .LEGISLATURAS) - 1L)
    listas <- do.call(
        rbind,
        lapply(
            ns, .fo_congreso_lista, con = con, dir = dir, max_edad = max_edad
        )
    )
    ids <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT ente_id, valor FROM ente_identificador WHERE sistema = ",
            "'congreso_diputado'"
        )
    )
    listas$ente_id <- ids$ente_id[match(listas$literal, ids$valor)]
    .fo_reintentar(.transaccion(con, for (i in seq_len(nrow(listas)))
        DBI::dbExecute(con, "INSERT INTO congreso_ficha (legislatura,
                cod_parlamentario, literal, ente_id, url_ficha)
            VALUES (?, ?, ?, ?, ?)
            ON CONFLICT (legislatura, cod_parlamentario) DO UPDATE
            SET literal = excluded.literal, ente_id = excluded.ente_id",
            params = list(
                listas$legislatura[i], listas$cod[i], listas$literal[i],
                listas$ente_id[i], .fo_url_ficha(listas$cod[i], listas$n[i])
            )
        )))
    sin_persona <- sum(is.na(listas$ente_id))
    if (sin_persona)
        message(
            "Congreso: ", sin_persona,
            " entradas de las listas sin persona en la base (literal distinto)"
        )

    # Una ficha por persona: la de su última legislatura
    l <- listas[!is.na(listas$ente_id), ]
    l <- l[order(l$ente_id, -l$n), ]
    l <- l[!duplicated(l$ente_id), ]
    hechos <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT DISTINCT ente_id FROM congreso_ficha WHERE capturado_en ",
            "IS NOT NULL"
        )
    )$ente_id
    if (!refrescar) l <- l[!l$ente_id %in% hechos, ]
    l <- l[order(-l$n, l$literal), ]
    if (is.finite(max)) l <- utils::head(l, max)
    message("Congreso: ", nrow(l), " fichas por leer")

    res <- c(
        fichas = 0L, con_fecha = 0L, con_lugar = 0L, fotos = 0L,
        sin_persona = sin_persona
    )
    medio <- DBI::dbGetQuery(
        con, "SELECT ente_id FROM origen WHERE id = 'congreso_opendata'"
    )$ente_id
    for (i in seq_len(nrow(l))) {
        x <- l[i, ]
        url <- .fo_url_ficha(x$cod, x$n)
        r <- .fo_get(url, pausa)
        if (is.null(r)) next
        html <- httr2::resp_body_string(r, encoding = "UTF-8")
        if (!grepl("Ficha personal", html, fixed = TRUE)) {
            message("Ficha sin «Ficha personal»: ", url)
            next
        }
        ruta <- file.path(
            dir, "fichas", sprintf("L%02d_%d.html.gz", x$n, x$cod)
        )
        zz <- gzfile(ruta, "wb")
        writeBin(httr2::resp_body_raw(r), zz)
        close(zz)
        p <- .fo_congreso_parsear(html)
        ruta_foto <- NA_character_
        if (fotos && !is.na(p$foto))
            ruta_foto <- .fo_imagen(
                p$foto, file.path(dir, "fotos", basename(p$foto)),
                pausa = pausa / 2
            )
        .fo_reintentar(.transaccion(con, {
            fu <- .fo_fuente(
                con, url, normalizePath(ruta),
                sprintf(
                    "Congreso, ficha de diputado: %s (Leg. %s)", x$literal,
                    x$legislatura
                ),
                "congreso_opendata", "conector:congreso_fichas",
                .FO_CONDICIONES$congreso[["texto"]], medio_id = medio
            )
            if (!is.na(p$fecha))
                .fo_nacimiento_guardar(
                    con, x$ente_id, "congreso", p$fecha, "dia", p$lugar,
                    p$literal, fu
                )
            if (!is.na(p$foto))
                .fo_foto_guardar(
                    con, x$ente_id, "congreso", sprintf("L%02d", x$n), p$foto,
                    url, NA, "permitida", .FO_CONDICIONES$congreso,
                    ruta_local = if (is.na(ruta_foto))
                        NA_character_ else
                        normalizePath(ruta_foto), fuente_id = fu
                )
            DBI::dbExecute(
                con,
                paste0(
                    "UPDATE congreso_ficha SET resultado = ?, capturado_en = ",
                    "? WHERE legislatura = ? AND cod_parlamentario = ?"
                ),
                params = list(
                    if (is.na(p$fecha)) "sin_fecha" else "fecha", .ahora(),
                    x$legislatura, x$cod
                )
            )
        }))
        res[["fichas"]] <- res[["fichas"]] + 1L
        res[["con_fecha"]] <- res[["con_fecha"]] + !is.na(p$fecha)
        res[["con_lugar"]] <- res[["con_lugar"]] + !is.na(p$lugar)
        res[["fotos"]] <- res[["fotos"]] + !is.na(ruta_foto)
        if (i %% 100 == 0)
            message(
                sprintf(
                    "Congreso: %d/%d fichas (%d con fecha)", i, nrow(l),
                    res[["con_fecha"]]
                )
            )
    }
    .fo_reintentar(
        .historial(
            con, "origen", "congreso_opendata", "fichas_personales",
            as.list(res)
        )
    )
    message(sprintf(
        paste0(
            "Congreso: %d fichas · %d con fecha de nacimiento · %d con lugar ",
            "· %d fotos"
        ),
        res[["fichas"]], res[["con_fecha"]], res[["con_lugar"]], res[["fotos"]]
    ))
    invisible(res)
}

# --- Senado ------------------------------------------------------------------

#' Nacimiento (datos abiertos) y enlace a la foto de los senadores
#'
#' Usa las fichas que archiva [senado_descargar_senadores()] (la reutiliza si
#' tiene menos de `max_edad` días). De la ficha XML: `<fechaNacimiento>` y
#' `<lugarNacimiento>`. La foto se apunta como enlace (`/legisN/senadores/
#' fotos/S<N><credencial>.jpg`, comprobado con una petición HEAD), sin copia
#' local: no está en el portal de datos abiertos y su reutilización es dudosa.
#'
#' @return Invisible: `c(fichas, con_fecha, con_lugar, fotos)`.
#' @export
senado_fichas_personales <- function(
  con, dir = "fuentes/SENADO/senadores", legislatura = "XV", max_edad = 30,
  fotos = TRUE, pausa = 0.5
) {
    previo <- .como_conector("senado_diarios")
    on.exit(.restaurar_usuario(previo), add = TRUE)
    n <- .senado_num_leg(legislatura)
    d <- senado_descargar_senadores(dir, legislatura, max_edad = max_edad)
    ya_foto <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT ente_id FROM persona_foto WHERE sistema = 'senado' AND ",
            "clave = ?"
        ),
        params = list(sprintf("L%02d", n))
    )$ente_id
    res <- c(fichas = 0L, con_fecha = 0L, con_lugar = 0L, fotos = 0L)
    for (i in seq_len(nrow(d))) {
        x <- d[i, ]
        ente <- DBI::dbGetQuery(
            con,
            paste0(
                "SELECT ente_id FROM ente_identificador WHERE sistema = ",
                "'senado_senador' AND valor = ?"
            ),
            params = list(x$idweb)
        )$ente_id
        if (!length(ente) || !file.exists(x$ruta)) next
        fecha <- lugar <- literal <- foto <- NA_character_
        if (x$formato == "xml") {
            xm <- xml2::read_xml(x$ruta)
            txt <- function(xp) {
                v <- .fo_texto(xml2::xml_text(xml2::xml_find_first(xm, xp)))
                if (is.na(v) || !nzchar(v)) NA_character_ else v
            }
            f <- txt("//datosPersonales/fechaNacimiento")
            lugar <- txt("//datosPersonales/lugarNacimiento")
            if (!is.na(f) && grepl("^[0-9]{2}/[0-9]{2}/[0-9]{4}$", f)) {
                fecha <- format(as.Date(f, "%d/%m/%Y"))
                literal <- paste0(
                    "fechaNacimiento: ", f,
                    if (!is.na(lugar)) paste0(" · lugarNacimiento: ", lugar)
                )
            }
            cred <- xml2::xml_text(
                xml2::xml_find_all(
                    xm,
                    sprintf(
                        paste0(
                            "//legislaturas/",
                            "legislatura[normalize-space(numLeg) = '%d']/",
                            "credenciales/credencial/numCred"
                        ),
                        n
                    )
                )
            )
            cred <- suppressWarnings(as.integer(trimws(cred)))
            cred <- cred[!is.na(cred)]
            if (length(cred))
                foto <- sprintf(
                    "https://www.senado.es/legis%d/senadores/fotos/S%d%03d.jpg",
                    n, n, cred[length(cred)]
                )
        } else {
            h <- paste(
                readLines(x$ruta, encoding = "UTF-8", warn = FALSE),
                collapse = "\n"
            )
            m <- regmatches(
                h,
                regexpr(
                    paste0(
                        "https?://www\\.senado\\.es/legis[0-9]+/senadores/",
                        "fotos/S[0-9]+\\.jpg"
                    ),
                    h
                )
            )
            if (length(m)) foto <- m
        }
        foto_ok <- FALSE
        if (fotos && !is.na(foto) && !ente %in% ya_foto) {
            r <- .fo_get(foto, pausa, metodo = "HEAD")
            foto_ok <- !is.null(r) &&
                grepl("^image/", httr2::resp_content_type(r))
        }
        .fo_reintentar(.transaccion(con, {
            fu <- fuente_por_url(con, x$url)
            if (is.na(fu))
                fu <- .fo_fuente(
                    con, x$url, x$ruta,
                    sprintf(
                        "Senado, ficha de senador: %s (Leg. %s)", x$literal,
                        legislatura
                    ),
                    "senado_diarios", "conector:senado_diarios",
                    "Datos abiertos del Senado",
                    medio_id = DBI::dbGetQuery(
                        con,
                        "SELECT ente_id FROM origen WHERE id = 'senado_diarios'"
                    )$ente_id,
                    fecha_captura = x$fecha_captura
                )
            if (!is.na(fecha))
                .fo_nacimiento_guardar(
                    con, ente, "senado", fecha, "dia", lugar, literal, fu
                )
            if (foto_ok)
                .fo_foto_guardar(con, ente, "senado", sprintf("L%02d", n), foto,
                    sprintf(
                        paste0(
                            "https://www.senado.es/web/",
                            "composicionorganizacion/senadores/",
                            "composicionsenado/fichasenador/",
                            "index.html?legis=%d&id1=%s"
                        ),
                        n, x$idweb
                    ),
                    NA, "dudosa", .FO_CONDICIONES$senado_foto, fuente_id = fu
                )
        }))
        res[["fichas"]] <- res[["fichas"]] + 1L
        res[["con_fecha"]] <- res[["con_fecha"]] + !is.na(fecha)
        res[["con_lugar"]] <- res[["con_lugar"]] +
            (!is.na(fecha) && !is.na(lugar))
        res[["fotos"]] <- res[["fotos"]] + foto_ok
    }
    .fo_reintentar(
        .historial(
            con, "origen", "senado_diarios", "fichas_personales",
            c(as.list(res), legislatura = legislatura)
        )
    )
    message(sprintf(
        paste0(
            "Senado Leg. %s: %d fichas · %d con fecha de nacimiento · %d con ",
            "lugar · %d enlaces a foto"
        ),
        legislatura, res[["fichas"]], res[["con_fecha"]], res[["con_lugar"]],
        res[["fotos"]]
    ))
    invisible(res)
}

# --- La Moncloa --------------------------------------------------------------

#' Nacimiento (año y lugar) y foto de los miembros del Gobierno (La Moncloa)
#'
#' Vuelve a pedir y archivar (sha256) las biografías que registró
#' [moncloa_biografias()] (la persona es la que esa función enlazó, vía
#' `trayectoria`). «Nacido/a en <lugar> en
#' <año>» → año y lugar. La foto principal se copia solo si va firmada «Pool
#' Moncloa» (de libre acceso según el aviso legal); si no, solo el enlace.
#'
#' @return Invisible: `c(biografias, con_anio, fotos)`.
#' @export
moncloa_fichas_personales <- function(
  con, dir = "fuentes/MONCLOA", fotos = TRUE, pausa = 1
) {
    previo <- .como_conector("lamoncloa")
    on.exit(.restaurar_usuario(previo), add = TRUE)
    b <- DBI::dbGetQuery(con, "
        SELECT f.id fuente_id, f.url_original url, f.ruta_archivo ruta,
            f.sha256, t.ente_id
        FROM fuente f
        JOIN (SELECT DISTINCT fuente_id, ente_id FROM trayectoria) t ON
            t.fuente_id = f.id
        WHERE f.descubierto_via = 'conector:lamoncloa' AND f.url_original LIKE
            '%biografia%'")
    res <- c(biografias = 0L, con_anio = 0L, fotos = 0L)
    for (i in seq_len(nrow(b))) {
        x <- b[i, ]
        if (is.na(x$ruta)) next
        # Se vuelve a pedir la página: el archivo local lo reescribe
        # moncloa_biografias() en cada pasada; .fo_fuente() actualiza sha256 si
        # ha cambiado (queda en el historial)
        r <- .fo_get(x$url, pausa)
        if (!is.null(r)) {
            writeBin(httr2::resp_body_raw(r), x$ruta)
            .fo_fuente(
                con, x$url, x$ruta, NULL, "lamoncloa", "conector:lamoncloa",
                "La Moncloa"
            )
        } else if (!file.exists(x$ruta) ||
            !identical(digest::digest(file = x$ruta, algo = "sha256"),
            x$sha256)) {
            message(
                paste0(
                    "La Moncloa: sin página nueva y el archivo no coincide ",
                    "con su sha256, se omite: "
                ),
                x$ruta
            )
            next
        }
        h <- paste(
            readLines(x$ruta, encoding = "UTF-8", warn = FALSE), collapse = "\n"
        )
        doc <- xml2::read_html(h)
        txt <- .fo_texto(
            xml2::xml_text(
                xml2::xml_find_all(
                    doc,
                    paste0(
                        "//section[@id='contentArticleBody'] | //",
                        "div[contains(@class,'contentArticleBody')]"
                    )
                )
            )
        )
        if (!length(txt) || !any(nzchar(txt)))
            txt <- .fo_texto(xml2::xml_text(doc))
        # «N acida» (letra capital separada)
        txt <- gsub("\\b([NM]) (ac|in)", "\\1\\2", paste(txt, collapse = " "))
        anio <- lugar <- literal <- NA_character_
        m <- regmatches(
            txt,
            regexec("(Nacid[oa] en ([^.]+?),? en ([0-9]{4}))", txt)
        )[[1]]
        if (length(m)) {
            literal <- m[2]
            lugar <- trimws(m[3])
            anio <- m[4]
        }
        # Foto principal y firma (variables gFIO/gFA de la galería de la página)
        url_f <- regmatches(h, regexec("gFIO\\[0\\] = '([^']+)'", h))[[1]]
        autor <- regmatches(h, regexec("gFA\\[0\\] = '([^']*)'", h))[[1]]
        url_f <- if (length(url_f))
            paste0("https://www.lamoncloa.gob.es", url_f[2]) else NA_character_
        autor <- if (length(autor) && nzchar(autor[2]))
            .fo_texto(autor[2]) else NA_character_
        pool <- !is.na(autor) &&
            grepl("^Pool Moncloa", autor, ignore.case = TRUE)
        ruta_f <- NA_character_
        if (fotos && pool && !is.na(url_f))
            ruta_f <- .fo_imagen(
                paste0(url_f, "?RenditionID=34"),
                file.path(dir, "fotos", .nombre_archivo(url_f)), pausa
            )
        .fo_reintentar(.transaccion(con, {
            if (!is.na(anio))
                .fo_nacimiento_guardar(
                    con, x$ente_id, "moncloa", anio, "anio", lugar, literal,
                    x$fuente_id
                )
            if (!is.na(url_f))
                .fo_foto_guardar(
                    con, x$ente_id, "moncloa", "gobierno", url_f, x$url, autor,
                    if (pool)
                        "permitida" else "dudosa", .FO_CONDICIONES$moncloa,
                    ruta_local = if (is.na(ruta_f))
                        NA_character_ else
                        normalizePath(ruta_f), fuente_id = x$fuente_id
                )
        }))
        res[["biografias"]] <- res[["biografias"]] + 1L
        res[["con_anio"]] <- res[["con_anio"]] + !is.na(anio)
        res[["fotos"]] <- res[["fotos"]] + !is.na(ruta_f)
    }
    message(sprintf(
        paste0(
            "La Moncloa: %d biografías · %d con año de nacimiento · %d fotos ",
            "copiadas"
        ),
        res[["biografias"]], res[["con_anio"]], res[["fotos"]]
    ))
    invisible(res)
}

#' Actualizar nacimientos y fotos de todas las fichas oficiales
#'
#' Congreso, Senado y La Moncloa, en ese orden (todo incremental).
#' @export
fichas_personales_actualizar <- function(con, max = Inf) {
    r <- list(
        congreso = congreso_fichas_personales(con, max = max),
        senado = senado_fichas_personales(con),
        moncloa = moncloa_fichas_personales(con)
    )
    fotos_fecha_fuente(con)
    r
}

#' Fecha de la última actualización de cada foto según su servidor
#'
#' Pide solo las cabeceras (HEAD) de las fotos reutilizables que aún no la
#' tienen y guarda Last-Modified en `persona_foto.actualizado_fuente` (fecha
#' ISO). El aviso legal del Congreso pide mencionarla.
#' @export
fotos_fecha_fuente <- function(con, pausa = 0.3) {
    f <- DBI::dbGetQuery(con, "SELECT rowid AS k, url
        FROM persona_foto
        WHERE reutilizacion = 'permitida' AND actualizado_fuente IS NULL AND
            url IS NOT NULL")
    n <- 0
    for (i in seq_len(nrow(f))) {
        r <- .fo_get(f$url[i], pausa, metodo = "HEAD")
        lm <- if (!is.null(r)) httr2::resp_header(r, "Last-Modified") else NULL
        if (is.null(lm)) next
        # «Wed, 09 Aug 2023 08:20:21 GMT», en inglés sea cual sea el idioma del
        # sistema
        m <- regmatches(lm, regexec("(\\d{1,2}) (\\w{3}) (\\d{4})", lm))[[1]]
        mes <- match(m[3], month.abb)
        if (length(m) != 4 || is.na(mes)) next
        DBI::dbExecute(
            con,
            "UPDATE persona_foto SET actualizado_fuente = ? WHERE rowid = ?",
            params = list(
                sprintf("%s-%02d-%02d", m[4], mes, as.integer(m[2])), f$k[i]
            )
        )
        n <- n + 1
    }
    message(sprintf("FOTOS: fecha de actualización de %d de %d", n, nrow(f)))
    invisible(n)
}

# --- Consulta ----------------------------------------------------------------

#' Año de nacimiento por persona: fuente oficial primero, Wikidata después
#'
#' Oficial: [v_nacimiento_oficial] (Congreso, Senado, La Moncloa). Wikidata
#' (si `wikidata = TRUE`, para quien no tiene dato oficial): P569 del QID
#' verificado o, si no lo hay, de la única propuesta candidata (la misma regla
#' que usaba la METAPOLÍTICA). Pensado para medias por grupo.
#'
#' @return data.frame `ente_id`, `anio` (entero), `fecha` (ISO o año),
#'   `origen` (`congreso`, `senado`, `moncloa` o `wikidata`).
#' @export
nacimiento_anio <- function(con, wikidata = TRUE) {
    of <- DBI::dbGetQuery(
        con,
        "SELECT ente_id, fecha, sistema AS origen FROM v_nacimiento_oficial"
    )
    if (wikidata) {
        wd <- DBI::dbGetQuery(con, "
            SELECT x.ente_id, MIN(d.valor) fecha, 'wikidata' origen
            FROM ( SELECT id ente_id, wikidata_qid qid FROM ente WHERE
                wikidata_qid IS NOT NULL UNION ALL SELECT ente_id, MIN(valor)
                FROM identificador_propuesta WHERE sistema = 'wikidata' AND
                estado = 'candidata' GROUP BY ente_id HAVING COUNT(*) = 1) x
            JOIN wd_dato d ON d.qid = x.qid AND d.propiedad = 'P569'
            GROUP BY x.ente_id")
        of <- rbind(of, wd[!wd$ente_id %in% of$ente_id, ])
    }
    of$anio <- suppressWarnings(as.integer(substr(of$fecha, 1, 4)))
    of[!is.na(of$anio), c("ente_id", "anio", "fecha", "origen")]
}

#' Cobertura de nacimiento y foto por legislatura del Congreso
#'
#' Diputados de cada legislatura (vínculo `diputado` de los datos abiertos)
#' con fecha de nacimiento oficial, con año de Wikidata (regla de la
#' METAPOLÍTICA), con cualquiera de los dos, y con foto oficial publicable.
#' @export
datos_personales_cobertura <- function(con) {
    dl <- DBI::dbGetQuery(con, "SELECT DISTINCT ente_a ente_id, substr(detalle,
            6, instr(detalle, ' ·') - 6) leg
        FROM ente_vinculo
        WHERE tipo = 'diputado' AND detalle LIKE 'Leg. %'")
    of <- nacimiento_anio(con, wikidata = FALSE)
    todos <- nacimiento_anio(con, wikidata = TRUE)
    wd <- DBI::dbGetQuery(con, "
        SELECT DISTINCT x.ente_id
        FROM ( SELECT id ente_id, wikidata_qid qid FROM ente WHERE wikidata_qid
            IS NOT NULL UNION ALL SELECT ente_id, MIN(valor) FROM
            identificador_propuesta WHERE sistema = 'wikidata' AND estado =
            'candidata' GROUP BY ente_id HAVING COUNT(*) = 1) x
        JOIN wd_dato d ON d.qid = x.qid AND d.propiedad = 'P569'")$ente_id
    fo <- DBI::dbGetQuery(
        con, "SELECT DISTINCT ente_id FROM v_publico_foto_oficial"
    )$ente_id
    fwd <-
        DBI::dbGetQuery(
            con, "SELECT DISTINCT ente_id FROM v_publico_imagen"
        )$ente_id
    r <- do.call(
        rbind,
        lapply(split(dl$ente_id, dl$leg), function(e) data.frame(
            diputados = length(e), nac_oficial = sum(e %in% of$ente_id),
            nac_wikidata = sum(e %in% wd),
            nac_total = sum(e %in% todos$ente_id),
            foto_oficial = sum(e %in% fo),
            foto_wikidata_publica = sum(e %in% fwd)
        ))
    )
    r <- cbind(legislatura = rownames(r), r)
    r <- r[order(match(r$legislatura, .LEGISLATURAS)), ]
    e <- unique(dl$ente_id)
    tot <- data.frame(
        legislatura = "Personas (todas)", diputados = length(e),
        nac_oficial = sum(e %in% of$ente_id),
        nac_wikidata = sum(e %in% wd), nac_total = sum(e %in% todos$ente_id),
        foto_oficial = sum(e %in% fo), foto_wikidata_publica = sum(e %in% fwd)
    )
    rownames(r) <- NULL
    rbind(r, tot)
}

# --- Regla de aceptación de QID ----------------------------------------------

.fo_norm <- function(x) {
    x <- tolower(iconv(x, "UTF-8", "ASCII//TRANSLIT"))
    x <- gsub("[^a-z ]", " ", gsub("-", " ", x))
    trimws(gsub("\\s+", " ", x))
}

#' Aceptar QID de Wikidata por regla, cruzando con la fecha oficial
#'
#' Regla `regla:nacimiento_oficial+nombre-v1`. Una propuesta candidata de QID
#' se acepta sin firma humana solo si se cumple TODO:
#'   1. la persona tiene fecha de nacimiento oficial COMPLETA (Congreso o
#'      Senado) y, si la publican las dos, coinciden;
#'   2. algún P569 del QID es exactamente esa fecha (día, mes y año);
#'   3. la etiqueta del QID (la guardada al proponerlo) coincide con el nombre
#'      oficial: igual sin tildes ni signos, o todas sus palabras (al menos
#'      dos) están en el nombre oficial «Nombre Apellido1 Apellido2»;
#'   4. es la única propuesta candidata de la persona, el QID no está
#'      propuesto para otra persona ni asignado ya a otro ente.
#' Con `aplicar = FALSE` (por defecto) no escribe nada: devuelve la
#' clasificación de todas las propuestas para decidir. Con `aplicar = TRUE`
#' verifica las aceptadas con [verificar_identificador()], firmadas por la
#' regla (queda en el historial).
#'
#' @return data.frame (invisible si `aplicar`) con `id`, `ente_id`, `nombre`,
#'   `qid`, `etiqueta`, `fecha_oficial`, `origen_fecha`, `p569`,
#'   `nombre_coincide`, `decision` y `motivo`.
#' @export
wikidata_regla_nacimiento <- function(
  con, aplicar = FALSE, regla = "regla:nacimiento_oficial+nombre-v1"
) {
    p <- DBI::dbGetQuery(con, "
        SELECT p.id, p.ente_id, e.nombre, p.valor qid, p.detalle
        FROM identificador_propuesta p
        JOIN ente e ON e.id = p.ente_id
        WHERE p.sistema = 'wikidata' AND p.estado = 'candidata'")
    p$etiqueta <- trimws(
        sub("^Wikidata: (.*?) · .*$", "\\1", p$detalle, perl = TRUE)
    )
    nac <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT ente_id, sistema, fecha FROM persona_nacimiento WHERE ",
            "precision = 'dia'"
        )
    )
    discrepa <- unique(
        nac$ente_id[
            duplicated(nac$ente_id) | duplicated(nac$ente_id, fromLast = TRUE)
        ]
    )
    discrepa <- discrepa[
        vapply(
            discrepa,
            function(e) length(unique(nac$fecha[nac$ente_id == e])) > 1, NA
        )
    ]
    nac <- nac[order(nac$ente_id, nac$sistema != "congreso"), ]
    nac <- nac[!duplicated(nac$ente_id), ]
    p$fecha_oficial <- nac$fecha[match(p$ente_id, nac$ente_id)]
    p$origen_fecha <- nac$sistema[match(p$ente_id, nac$ente_id)]
    p569 <- DBI::dbGetQuery(
        con, "SELECT qid, valor FROM wd_dato WHERE propiedad = 'P569'"
    )
    # también del extracto del volcado (solo fechas con precisión de día)
    xd <- .wd_personas_decl()
    xd <- xd[xd$prop == "P569" & xd$dia & xd$qid %in% p$qid, c("qid", "valor")]
    p569 <- rbind(p569, xd)
    p569$valor <- substr(p569$valor, 1, 10)
    p$p569 <- vapply(
        p$qid,
        function(q) paste(unique(p569$valor[p569$qid == q]), collapse = "|"), ""
    )
    p$p569[!nzchar(p$p569)] <- NA

    # Nombres oficiales de la persona: «Apellidos, Nombre» → «Nombre Apellidos»
    lit <- DBI::dbGetQuery(con, "SELECT ente_id, valor
        FROM ente_identificador
        WHERE sistema IN ('congreso_diputado', 'senado_senador')
        UNION SELECT ente_id, alias
        FROM ente_alias")
    lit <- lit[grepl(",", lit$valor), ]
    lit$natural <- .fo_norm(
        paste(sub("^[^,]*,\\s*", "", lit$valor), sub(",.*$", "", lit$valor))
    )
    nombres <- split(lit$natural, lit$ente_id)
    p$nombre_coincide <- vapply(seq_len(nrow(p)), function(i) {
        cand <- unique(c(nombres[[p$ente_id[i]]], .fo_norm(p$nombre[i])))
        et <- .fo_norm(p$etiqueta[i])
        if (et %in% cand) return("exacto")
        # «Álvarez y Álvarez», «Rull i Andreu»: la conjunción entre apellidos no
        # cuenta
        w <- setdiff(strsplit(et, " ")[[1]], c("y", "i"))
        if (
            length(w) >= 2 &&
                any(
                    vapply(
                        cand, function(cc) all(w %in% strsplit(cc, " ")[[1]]),
                        NA
                    )
                )) return("contenido")
        "no"
    }, "")

    n_ente <- table(p$ente_id)
    n_qid <- tapply(p$ente_id, p$qid, function(x) length(unique(x)))
    asignado <- DBI::dbGetQuery(
        con, "SELECT id, wikidata_qid FROM ente WHERE wikidata_qid IS NOT NULL"
    )
    p$motivo <- vapply(seq_len(nrow(p)), function(i) {
        x <- p[i, ]
        if (is.na(x$fecha_oficial)) return("sin fecha oficial completa")
        if (x$ente_id %in% discrepa) return("fechas oficiales discrepantes")
        if (is.na(x$p569)) return("QID sin P569")
        if (!x$fecha_oficial %in% strsplit(x$p569, "|", fixed = TRUE)[[1]])
            return(
                if (
                    substr(x$fecha_oficial, 1, 4) %in%
                        substr(strsplit(x$p569, "|", fixed = TRUE)[[1]], 1, 4))
                    "P569 distinta (mismo año)" else "P569 distinta"
            )
        if (x$nombre_coincide == "no")
            return("etiqueta distinta del nombre oficial")
        if (n_ente[[x$ente_id]] > 1) return("varias propuestas para la persona")
        if (n_qid[[x$qid]] > 1) return("QID propuesto para varias personas")
        if (any(asignado$wikidata_qid == x$qid & asignado$id != x$ente_id))
            return("QID ya asignado a otro ente")
        "acepta"
    }, "")
    p$decision <- ifelse(p$motivo == "acepta", "aceptar", "revisar")
    p$motivo[p$motivo == "acepta"] <- sprintf(
        "fecha oficial (%s) = P569 y nombre %s",
        p$origen_fecha[p$motivo == "acepta"],
        p$nombre_coincide[p$motivo == "acepta"]
    )
    p <- p[, c(
        "id", "ente_id", "nombre", "qid", "etiqueta", "fecha_oficial",
        "origen_fecha", "p569", "nombre_coincide", "decision", "motivo"
    )]
    if (!aplicar) return(p)
    ok <- p$id[p$decision == "aceptar"]
    for (id in ok) verificar_identificador(con, id, verificador = regla)
    .historial(
        con, "identificador_propuesta", regla, "regla_aplicada",
        list(aceptadas = length(ok))
    )
    message("Regla ", regla, ": ", length(ok), " QID verificados")
    invisible(p)
}

#' Aceptar QID por identidad: fecha oficial o legislaturas idénticas
#'
#' Regla en capas, sin firma humana (ver
#' notas/plan_parentescos.md). Parte de las propuestas «nombre exacto +
#' legislaturas» y de [wikidata_regla_nacimiento()]:
#' 1. la fecha de nacimiento oficial coincide con P569 → acepta, aunque la
#'    etiqueta de Wikidata sea otra forma del nombre («Txiki Benegas»);
#' 2. nombre igual o contenido y las legislaturas de la persona en la base son
#'    exactamente las de Wikidata → acepta aunque P569 falte o discrepe (la
#'    fecha que se publica es siempre la oficial);
#' 3. lo demás (QID para varias personas, varias propuestas, legislaturas que
#'    solo coinciden en parte) sigue como candidata.
#' Por defecto es un ensayo (no escribe).
#' @export
wikidata_regla_identidad <- function(
  con, aplicar = FALSE, regla = "regla:identidad_fecha_o_legislaturas-v1"
) {
    p <- wikidata_regla_nacimiento(con)
    d <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT id, detalle FROM identificador_propuesta WHERE sistema = ",
            "'wikidata' AND estado = 'candidata'"
        )
    )
    p$detalle <- d$detalle[match(p$id, d$id)]
    # sin la etiqueta en el detalle, ninguna legislatura (antes devolvía el
    # texto entero en los dos lados y daba «iguales»: verificó 165 oradores por
    # error)
    legs <- function(x, et) {
        re <- paste0("^.*", et, ":\\s*([^·]*).*$")
        ok <- grepl(re, x)
        v <- ifelse(ok, sub(re, "\\1", x), "")
        lapply(
            strsplit(trimws(v), ","), function(z) trimws(z[nzchar(trimws(z))])
        )
    }
    lb <- legs(p$detalle, "leg\\. en base")
    lw <- legs(p$detalle, "leg\\. en Wikidata")
    p$legs_iguales <- mapply(
        function(a, b) length(a) > 0 && setequal(a, b), lb, lw
    )
    fecha_igual <- !is.na(p$fecha_oficial) & !is.na(p$p569) &
        mapply(
            function(f, w) f %in% strsplit(w, "|", fixed = TRUE)[[1]],
            p$fecha_oficial, ifelse(is.na(p$p569), "", p$p569)
        )
    # QID que ya identifica a otro ente (duplicados de la misma persona con otra
    # grafía): no se toca
    otro <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT ente_id, valor FROM ente_identificador WHERE sistema = ",
            "'wikidata'"
        )
    )
    ya <- mapply(
        function(q, e) any(otro$valor == q & otro$ente_id != e), p$qid,
        p$ente_id
    )
    p$motivo[ya] <- "QID ya asignado a otro ente"
    # unicidad comprobada aquí, sin depender del orden de los motivos de la otra
    # regla
    n_q <- table(p$qid)[p$qid]
    n_e <- table(p$ente_id)[p$ente_id]
    p$motivo[n_q > 1] <- "QID propuesto para varias personas"
    p$motivo[n_e > 1] <- "varias propuestas para la persona"
    unico <- !p$motivo %in% c(
        "varias propuestas para la persona",
        "QID propuesto para varias personas", "QID ya asignado a otro ente",
        "fechas oficiales discrepantes"
    )
    p$capa <- ifelse(unico & fecha_igual, "fecha",
        ifelse(
            unico & p$legs_iguales & p$nombre_coincide != "no", "legislaturas",
            NA
        )
    )
    p$decision <- ifelse(is.na(p$capa), "revisar", "aceptar")
    p$motivo <- ifelse(is.na(p$capa), p$motivo,
        ifelse(
            p$capa == "fecha",
            sprintf("fecha oficial (%s) = P569", p$origen_fecha),
            paste0(
                "nombre ", p$nombre_coincide,
                " y mismas legislaturas en la base y en Wikidata",
                ifelse(
                    is.na(p$p569), "; QID sin P569",
                    "; P569 distinta de la oficial (se publica la oficial)"
                )
            )
        )
    )
    if (!aplicar) return(p)
    ok <- p$id[p$decision == "aceptar"]
    for (id in ok) verificar_identificador(con, id, verificador = regla)
    .historial(
        con, "identificador_propuesta", regla, "regla_aplicada",
        list(
            aceptadas = length(ok),
            por_fecha = sum(p$capa == "fecha", na.rm = TRUE),
            por_legislaturas = sum(p$capa == "legislaturas", na.rm = TRUE)
        )
    )
    message("Regla ", regla, ": ", length(ok), " QID verificados")
    invisible(p)
}

#' Proponer QID a personas sin propuesta: fecha de nacimiento y nombre
#'
#' La propuesta por nombre exacto falla cuando Wikidata usa el nombre corto
#' («Pedro Sánchez» frente a «Pedro Sánchez Pérez-Castejón»). Aquí se leen,
#' del extracto del volcado de Wikidata (wikidata_extracto.R), todas las
#' personas con fecha de nacimiento (P569) con precisión de día, y se propone
#' el QID a la persona de la base sin QID cuya fecha oficial coincide
#' exactamente y cuyo nombre contiene todas las palabras (al menos dos) de la
#' etiqueta de Wikidata. Solo si hay un único candidato. Vale para diputados,
#' senadores y cualquier persona con fecha oficial. Las propuestas pasan
#' después por [wikidata_regla_identidad()].
#' @export
wikidata_proponer_fecha <- function(con) {
    d <- .wd_personas_decl()
    d <- d[d$prop == "P569" & d$dia, c("qid", "valor")]
    pn <- .wd_personas_nombres()
    w <- data.frame(qid = d$qid, f = substr(d$valor, 1, 10))
    k <- match(w$qid, pn$qid)
    w$pLabel <- ifelse(
        is.na(pn$etiqueta_es[k]), pn$etiqueta_mul[k], pn$etiqueta_es[k]
    )
    w <- w[!is.na(w$pLabel), ]
    sin <- DBI::dbGetQuery(con, "
        SELECT e.id ente_id, e.nombre, n.fecha
        FROM ente e
        JOIN persona_nacimiento n ON n.ente_id = e.id AND n.precision = 'dia'
        WHERE e.tipo = 'persona' AND e.wikidata_qid IS NULL AND NOT EXISTS
            (SELECT 1 FROM identificador_propuesta p WHERE p.ente_id = e.id AND
            p.sistema = 'wikidata' AND p.estado = 'candidata')")
    sin <- sin[!duplicated(sin$ente_id), ]
    ya <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT valor FROM ente_identificador WHERE sistema = 'wikidata' ",
            "UNION SELECT wikidata_qid FROM ente WHERE wikidata_qid IS NOT ",
            "NULL"
        )
    )[[1]]
    w <- w[!w$qid %in% ya & w$f %in% sin$fecha, ]
    pal <- function(x)
        setdiff(
            strsplit(.fo_norm(x), " ")[[1]],
            c("de", "del", "la", "las", "los", "y", "i", "e")
        )
    n <- 0L
    for (i in seq_len(nrow(sin))) {
        c <- w[w$f == sin$fecha[i], ]
        if (!nrow(c)) next
        np <- pal(sin$nombre[i])
        c <- c[vapply(c$pLabel, function(l) {
            wl <- pal(l)
            length(wl) >= 2 && all(wl %in% np)
        }, NA), ]
        c <- c[!duplicated(c$qid), ]
        if (nrow(c) != 1) next
        DBI::dbExecute(con, "INSERT INTO identificador_propuesta (id, ente_id,
                sistema, valor, metodo, puntuacion, detalle, estado,
                creado_por, creado_en)
            VALUES (?, ?, 'wikidata', ?, 'fecha_oficial+nombre', 1, ?,
                'candidata', 'regla:fecha_nombre-v2', ?)",
            params = list(
                nuevo_id("idp"), sin$ente_id[i], c$qid,
                sprintf(
                    paste0(
                        "Wikidata: %s · nacimiento %s (oficial y P569, ",
                        "volcado 20261026)"
                    ),
                    c$pLabel, c$f
                ),
                .ahora()
            )
        )
        n <- n + 1L
    }
    message(
        "WIKIDATA: ", n, " propuestas nuevas por fecha de nacimiento y nombre"
    )
    invisible(n)
}
