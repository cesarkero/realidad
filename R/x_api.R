# =============================================================================
# x_api.R  —  SOCIAL-LAB: perfiles y publicaciones de X (API v2, pago por uso)
#
# Clave: X_BEARER_TOKEN en el .env de la carpeta privada (nunca se lee ni se
# imprime). X cobra por lectura, así que antes de CADA llamada se suma lo
# gastado en el mes de facturación (se reinicia el día 15) y se para si se
# pasaría del tope (X_GASTO_MAX_MES en la carpeta privada, como mucho 5 USD;
# ver notas/plan_botlab.md). El coste de cada llamada es una estimación con las
# tarifas de la tabla .X_TARIFA y se guarda en consulta_api junto al JSON bruto
# (gz, sha256).
#
# X no da para barrer: muestras dirigidas de casos que ya se ven raros en
# YouTube o en HOY, sus autores y unas pocas líneas de tiempo.
#
# API pública:
#   x_gasto_mes()   →  USD estimados en el mes de facturación
#   x_perfiles()    →  perfiles por nombre de usuario (de 100 en 100)
#   x_muestra()     →  búsqueda reciente de un término, sin republicaciones
#   x_linea_tiempo() →  últimas publicaciones de una cuenta, sin republicaciones
#   x_publicaciones() →  publicaciones por identificador (contexto de
#                        respuestas)
#   x_hashtags_dia() →  hashtags del día en lo ya recogido (sin coste)
#   x_diario()      →  hashtag del día, sus 20 publicaciones más relevantes y la
#                      línea de tiempo de los 2 autores con más interacción
# =============================================================================

.X_API <- "https://api.x.com/2/"
# USD por recurso leído (pago por uso; revisar con la factura real)
.X_TARIFA <- c(usuario = 0.01, publicacion = 0.005)

# Inicio del mes de facturación de X (día 15) en UTC
.x_mes <- function(hoy = Sys.Date()) {
    d <- as.POSIXlt(hoy)
    ini <- as.Date(sprintf("%d-%02d-15", d$year + 1900, d$mon + 1))
    if (hoy < ini) ini <- seq(ini, by = "-1 month", length.out = 2)[2]
    paste0(format(ini), "T00:00:00Z")
}

#' USD estimados gastados en X en el mes de facturación (desde el día 15)
#' @export
x_gasto_mes <- function(con) {
    DBI::dbGetQuery(con,
                    paste0("SELECT COALESCE(SUM(coste_usd), 0) u FROM ",
                           "consulta_api WHERE red = 'x' AND hecha_en >= ?"),
                    params = list(.x_mes()))$u
}

# Tope mensual de X: 5 USD (2026-12-05, usuario; antes 22).
# X_GASTO_MAX_MES solo puede bajarlo.
.x_tope <- function() {
    t <- suppressWarnings(as.numeric(Sys.getenv("X_GASTO_MAX_MES", "5")))
    min(if (is.na(t)) 5 else t, 5)
}

# Una llamada: comprueba el tope con el coste máximo posible, archiva el JSON
# bruto, anota en consulta_api el coste de lo que de verdad devolvió y para
# con X_API si hay error. `coste_max` es lo peor que puede costar la llamada.
.x_get <- function(con, endpoint, params, coste_max, contar, dir) {
    if (!.clave("X_BEARER_TOKEN")) stop("Falta X_BEARER_TOKEN en .env.")
    if (x_gasto_mes(con) + coste_max > .x_tope()) stop("TOPE_X")
    r <- httr2::request(paste0(.X_API, endpoint)) |>
        httr2::req_url_query(!!!params) |>
        httr2::req_auth_bearer_token(Sys.getenv("X_BEARER_TOKEN")) |>
        httr2::req_user_agent(.UA_PROYECTO) |>
        httr2::req_error(is_error = function(r) FALSE) |>
        httr2::req_timeout(60) |> httr2::req_perform()
    txt <- httr2::resp_body_string(r); st <- httr2::resp_status(r)
    j <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE),
                  error = function(e) list())
    coste <- if (st < 400) contar(j) else 0
    d <- file.path(dir, format(Sys.Date()))
    dir.create(d, showWarnings = FALSE, recursive = TRUE)
    ruta <- file.path(d,
                      sprintf("%s_%s.json.gz", gsub("/", "_", endpoint),
                              nuevo_id("q")))
    gz <- gzfile(ruta, "w"); writeLines(txt, gz, useBytes = TRUE); close(gz)
    sha <- digest::digest(file = ruta, algo = "sha256")
    DBI::dbExecute(con, "INSERT INTO consulta_api (id, red, endpoint,
            parametros, unidades, coste_usd, estado_http, ruta_json,
            sha256_json, hecha_en)
        VALUES (?, 'x', ?, ?, ?, ?, ?, ?, ?, ?)",
                   params = list(nuevo_id("api"), endpoint,
                                 as.character(jsonlite::toJSON(params,
                                 auto_unbox = TRUE)),
                                 coste / .X_TARIFA[["usuario"]], coste, st,
                                     normalizePath(ruta), sha, .ahora()))
    if (st >= 400) stop(sprintf("X_API %s: %s", st,
                                j$title %||% j$detail %||% substr(txt, 1, 200)))
    structure(j, ruta = normalizePath(ruta), sha256 = sha)
}

.X_CAMPOS_USUARIO <-
    paste0("created_at,description,location,profile_image_url,public_metrics,",
           "verified,protected")

# Guarda usuarios de X (perfil_red la primera vez; perfil_foto siempre)
.x_guardar_usuarios <- function(con, us, ruta, sha) {
    if (!length(us)) return(0L)
    ahora <- .ahora()
    p <- do.call(rbind, lapply(us, function(u) data.frame(
        red = "x", id_red = u$id, nombre = u$name %||% NA_character_,
            usuario = u$username %||% NA_character_,
        alta = u$created_at %||% NA_character_,
            descripcion = u$description %||% NA_character_,
        foto_defecto = as.integer(grepl("default_profile_images",
                                        u$profile_image_url %||% "")),
        # en X, «pais» guarda el lugar que la cuenta escribe a mano en su perfil
        # (texto libre)
        pais = if (nzchar(u$location %||% "")) u$location else NA_character_,
            descubierto_en = ahora)))
    m <- function(u, k) as.integer(u$public_metrics[[k]] %||% NA)
    fo <- do.call(rbind, lapply(us, function(u) data.frame(
        red = "x", id_red = u$id, capturado_en = ahora, estado = "activa",
        seguidores = m(u, "followers_count"),
            publicaciones = m(u, "tweet_count"), vistas = NA_integer_,
        ruta_json = ruta, sha256_json = sha,
            siguiendo = m(u, "following_count"),
        listas = m(u, "listed_count"), me_gusta = m(u, "like_count"))))
    ya <- DBI::dbGetQuery(con,
                          paste0("SELECT id_red FROM perfil_red WHERE red = ",
                                 "'x'"))$id_red
    .transaccion(con, {
        if (any(!p$id_red %in% ya)) DBI::dbAppendTable(con, "perfil_red",
            p[!p$id_red %in% ya, ])
        # la misma cuenta dos veces en el mismo segundo (línea de tiempo tras
        # leer su perfil): una foto
        fya <- DBI::dbGetQuery(con,
                               sprintf(paste0("SELECT id_red FROM perfil_foto ",
                                              "WHERE red = 'x' AND ",
                                              "capturado_en = '%s'"),
                                                  ahora))$id_red
        fo <- fo[!fo$id_red %in% fya & !duplicated(fo$id_red), ]
        if (nrow(fo)) DBI::dbAppendTable(con, "perfil_foto", fo)
    })
    nrow(p)
}

#' Perfiles de X por nombre de usuario
#'
#' Lee fecha de alta, descripción, foto y contadores públicos (seguidores,
#' seguidos, publicaciones, listas, «me gusta») de hasta 100 usuarios por
#' llamada. Coste estimado: 0,01 USD por perfil devuelto.
#' @param usuarios Nombres de usuario, con o sin «@».
#' @export
x_perfiles <- function(con, usuarios, dir = "fuentes/REDES/x") {
    usuarios <- unique(sub("^@", "", usuarios))
    n <- 0L
    for (x in split(usuarios, ceiling(seq_along(usuarios) / 100))) {
        j <- .x_get(con, "users/by",
                    list(usernames = paste(x, collapse = ","),
                         user.fields = .X_CAMPOS_USUARIO),
                    coste_max = length(x) * .X_TARIFA[["usuario"]],
                    contar = function(j)
                        length(j$data) * .X_TARIFA[["usuario"]], dir = dir)
        n <- n +
            .x_guardar_usuarios(con, j$data, attr(j, "ruta"), attr(j, "sha256"))
        if (length(j$errors)) message("X: no encontrados: ",
                                      paste(vapply(j$errors,
                                                   function(e) e$value %||% "?",
                                                   ""), collapse = ", "))
    }
    message(sprintf("X: %d perfiles · gasto del mes %.2f de %.0f USD", n,
                    x_gasto_mes(con), .x_tope()))
    invisible(n)
}

# Canal único para las publicaciones que llegan por búsqueda (la consulta
# exacta queda en consulta_api.parametros)
.x_canal_busqueda <- function(con) {
    id <- "can_x_busqueda"
    if (!nrow(DBI::dbGetQuery(con, "SELECT 1 FROM canal WHERE id = ?",
                              params = list(id))))
        DBI::dbExecute(con, "INSERT INTO canal (id, plataforma, nombre, url,
                propio, comprobado_via, estado, notas, sincronizado_en)
            VALUES (?, 'x', 'X · muestras de búsqueda (SOCIAL-LAB)',
                'https://x.com/search', 0, 'api oficial v2', 'activo',
                'Publicaciones recogidas con x_muestra(); la consulta de cada tanda está en consulta_api.',
                ?)",
                       params = list(id, .ahora()))
    id
}

# Canal para las líneas de tiempo de cuentas concretas (x_linea_tiempo)
.x_canal_linea <- function(con) {
    id <- "can_x_linea"
    if (!nrow(DBI::dbGetQuery(con, "SELECT 1 FROM canal WHERE id = ?",
                              params = list(id))))
        DBI::dbExecute(con, "INSERT INTO canal (id, plataforma, nombre, url,
                propio, comprobado_via, estado, notas, sincronizado_en)
            VALUES (?, 'x', 'X · líneas de tiempo de cuentas (SOCIAL-LAB)',
                'https://x.com', 0, 'api oficial v2', 'activo',
                'Publicaciones recogidas con x_linea_tiempo(); la cuenta de cada tanda está en consulta_api.',
                ?)",
                       params = list(id, .ahora()))
    id
}

# Guarda las publicaciones de una respuesta de la API en `publicacion`
.x_guardar_publicaciones <- function(con, j, ruta, sha,
                                     canal = .x_canal_busqueda(con)) {
    if (!length(j$data)) return(0L)
    us <- j$includes$users %||% list()
    alias <- stats::setNames(vapply(us,
                                    function(u) u$username %||% NA_character_,
                                    ""), vapply(us, `[[`, "", "id"))
    nombre <- stats::setNames(vapply(us, function(u) u$name %||% NA_character_,
                                     ""), vapply(us, `[[`, "", "id"))
    ref <- function(t,
                    tipo) { r <- Filter(function(x) identical(x$type, tipo),
                                        t$referenced_tweets %||% list())
                                        if (length(r))
                                        r[[1]]$id else NA_character_ }
    ahora <- .ahora()
    p <- do.call(rbind, lapply(j$data, function(t) {
        u <- if (t$author_id %in% names(alias))
            alias[[t$author_id]] else t$author_id
        data.frame(id = nuevo_id("pub"), canal_id = canal, red = "x",
                   uri_red = paste0("x:", t$id),
                   url = sprintf("https://x.com/%s/status/%s", u, t$id),
                       autor_red = u,
                   autor_nombre = if (t$author_id %in% names(nombre))
                       nombre[[t$author_id]] else NA_character_,
                   tipo = if (!is.na(ref(t, "replied_to")))
                                         "respuesta" else if (!is.na(ref(t,
                                         "quoted"))) "cita" else "original",
                   texto = t$text %||% NA_character_,
                       idioma = t$lang %||% NA_character_,
                       publicado_en = t$created_at %||% NA_character_,
                   republicado_en = NA_character_,
                       responde_a = ref(t, "replied_to"),
                       cita_a = ref(t, "quoted"), enlace = NA_character_,
                   metricas = as.character(jsonlite::toJSON(c(t$public_metrics,
                       list(source = t$source %||% NULL)), auto_unbox = TRUE)),
                   metricas_en = ahora, ruta_json = ruta, sha256_json = sha,
                       fuente_id = NA_character_, descubierto_en = ahora)
    }))
    ya <- DBI::dbGetQuery(con,
                          sprintf(paste0("SELECT uri_red FROM publicacion ",
                                         "WHERE uri_red IN (%s)"),
                                             .lista_sql(p$uri_red)))$uri_red
    p <- p[!p$uri_red %in% ya, ]
    if (nrow(p)) DBI::dbAppendTable(con, "publicacion", p)
    nrow(p)
}

#' Muestra de publicaciones recientes de X sobre un término
#'
#' Búsqueda de los últimos 7 días, sin republicaciones, con los autores
#' expandidos (fecha de alta y contadores). Se reparte en `franjas` ventanas
#' horarias iguales para no quedarse solo con «lo último».
#' Coste estimado: 0,005 USD por publicación y 0,01 por autor devuelto.
#' @param consulta Término o expresión de búsqueda de X («-is:retweet» se añade
#' solo).
#' @param max Publicaciones como mucho en total.
#' @export
x_muestra <- function(con, consulta, max = 500, franjas = 5,
                      dir = "fuentes/REDES/x") {
    fin <- Sys.time() - 60; ini <- fin - 7 * 86400 + 3600
    cortes <- seq(ini, fin, length.out = franjas + 1)
    por <- max(10, min(100, floor(max / franjas)))
    q <- paste(consulta, "-is:retweet")
    n_pub <- 0L
    for (k in seq_len(franjas)) {
        f <- function(t) format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
        j <- .x_get(con, "tweets/search/recent",
                    list(query = q, start_time = f(cortes[k]),
                         end_time = f(cortes[k + 1]), max_results = por,
                         tweet.fields = paste0("created_at,author_id,",
                                               "conversation_id,",
                                               "in_reply_to_user_id,lang,",
                                               "public_metrics,source,",
                                               "referenced_tweets"),
                         expansions = "author_id",
                             user.fields = .X_CAMPOS_USUARIO),
                    coste_max = por * (.X_TARIFA[["publicacion"]] +
                                       .X_TARIFA[["usuario"]]),
                    contar = function(j)
                        length(j$data) * .X_TARIFA[["publicacion"]] +
                                         length(j$includes$users) *
                                             .X_TARIFA[["usuario"]], dir = dir)
        .x_guardar_usuarios(con, j$includes$users, attr(j, "ruta"),
                            attr(j, "sha256"))
        n_pub <- n_pub +
            .x_guardar_publicaciones(con, j, attr(j, "ruta"), attr(j, "sha256"))
    }
    message(sprintf(paste0("X: %d publicaciones de «%s» · gasto del mes %.2f ",
                           "de %.0f USD"), n_pub, consulta, x_gasto_mes(con),
                               .x_tope()))
    invisible(n_pub)
}

#' Últimas publicaciones de una cuenta de X
#'
#' Línea de tiempo de la cuenta (sin republicaciones), de 100 en 100 hasta
#' `max`, con la cuenta expandida. Sirve para las señales de comportamiento
#' del SOCIAL-LAB, que piden al menos 20 mensajes. Si la cuenta no está aún en
#' la base, primero se lee su perfil (0,01 USD).
#' Coste estimado: 0,005 USD por publicación devuelta.
#' @param usuario Nombre de usuario, con o sin «@».
#' @export
x_linea_tiempo <- function(con, usuario, max = 100, dir = "fuentes/REDES/x") {
    usuario <- sub("^@", "", usuario)
    id_de <- function() DBI::dbGetQuery(con,
                                        paste0("SELECT id_red FROM perfil_red ",
                                               "WHERE red = 'x' AND ",
                                               "lower(usuario) = lower(?)"),
                                        params = list(usuario))$id_red
    if (!length(id_de())) x_perfiles(con, usuario, dir = dir)
    id <- id_de()
    if (!length(id)) stop("X: no existe la cuenta @", usuario)
    n_pub <- 0L; token <- NULL; quedan <- max
    while (quedan > 0) {
        por <- max(5, min(100, quedan))
        j <- .x_get(con, sprintf("users/%s/tweets", id[1]),
                    c(list(max_results = por, exclude = "retweets",
                           tweet.fields = paste0("created_at,author_id,",
                                                 "conversation_id,",
                                                 "in_reply_to_user_id,lang,",
                                                 "public_metrics,source,",
                                                 "referenced_tweets"),
                           expansions = "author_id",
                               user.fields = .X_CAMPOS_USUARIO),
                      if (!is.null(token)) list(pagination_token = token)),
                    coste_max = por * .X_TARIFA[["publicacion"]] +
                        .X_TARIFA[["usuario"]],
                    contar = function(j)
                        length(j$data) * .X_TARIFA[["publicacion"]] +
                                         length(j$includes$users) *
                                             .X_TARIFA[["usuario"]], dir = dir)
        .x_guardar_usuarios(con, j$includes$users, attr(j, "ruta"),
                            attr(j, "sha256"))
        n_pub <- n_pub +
            .x_guardar_publicaciones(con, j, attr(j, "ruta"), attr(j, "sha256"),
                                     canal = .x_canal_linea(con))
        quedan <- quedan - length(j$data); token <- j$meta$next_token
        if (is.null(token) || !length(j$data)) break
    }
    message(sprintf(paste0("X: %d publicaciones de @%s · gasto del mes %.2f ",
                           "de %.0f USD"), n_pub, usuario, x_gasto_mes(con),
                               .x_tope()))
    invisible(n_pub)
}

#' Publicaciones de X por identificador
#'
#' Para dar contexto: el tuit al que responde un mensaje que se etiqueta a
#' mano. Lee de 100 en 100 con la cuenta expandida y salta los que ya están
#' en la base.
#' Coste estimado: 0,005 USD por publicación y 0,01 por autor devuelto.
#' @param ids Identificadores numéricos de X (sin «x:»).
#' @export
x_publicaciones <- function(con, ids, dir = "fuentes/REDES/x") {
    ids <- unique(sub("^x:", "", ids[!is.na(ids)]))
    ya <- DBI::dbGetQuery(con,
                          sprintf(paste0("SELECT uri_red FROM publicacion ",
                                         "WHERE uri_red IN (%s)"),
                                             .lista_sql(paste0("x:",
                                             ids))))$uri_red
    ids <- setdiff(ids, sub("^x:", "", ya))
    n_pub <- 0L
    for (lote in split(ids, ceiling(seq_along(ids) / 100))) {
        j <- .x_get(con, "tweets",
                    list(ids = paste(lote, collapse = ","),
                         tweet.fields = paste0("created_at,author_id,",
                                               "conversation_id,",
                                               "in_reply_to_user_id,lang,",
                                               "public_metrics,source,",
                                               "referenced_tweets"),
                         expansions = "author_id",
                             user.fields = .X_CAMPOS_USUARIO),
                    coste_max = length(lote) * (.X_TARIFA[["publicacion"]] +
                                                .X_TARIFA[["usuario"]]),
                    contar = function(j)
                        length(j$data) * .X_TARIFA[["publicacion"]] +
                                         length(j$includes$users) *
                                             .X_TARIFA[["usuario"]], dir = dir)
        .x_guardar_usuarios(con, j$includes$users, attr(j, "ruta"),
                            attr(j, "sha256"))
        n_pub <- n_pub +
            .x_guardar_publicaciones(con, j, attr(j, "ruta"), attr(j, "sha256"),
                                     canal = .x_canal_linea(con))
    }
    message(sprintf(paste0("X: %d publicaciones por identificador · gasto del ",
                           "mes %.2f de %.0f USD"), n_pub, x_gasto_mes(con),
                               .x_tope()))
    invisible(n_pub)
}

#' Recogida diaria del SOCIAL-LAB en X, con tope de gasto
#'
#' Una vez al día (aunque el proceso diario corra cada hora): una muestra
#' de `por_dia` publicaciones en español sobre la idea que más irrumpe en HOY
#' y que no se haya buscado en los últimos 7 días, repartida en franjas.
#' Con 40 al día, el coste estimado es como mucho de 0,60 USD (publicaciones
#' y autores), por debajo del tope mensual, que se comprueba antes de cada
#' llamada.
#' @export
x_diario <- function(con, hoy = "web/datos/hoy.json", por_dia = 10, autores = 0,
                     por_autor = 30, dir = "fuentes/REDES/x",
                     n_medios = 2) {
    # además del hashtag, los hilos de medios de hace 24-72 h
    # (acumulados entre días)
    on.exit(tryCatch(x_hilos_medios(con, dir = dir, n_medios = n_medios),
                     error = function(e) message("X hilos: ",
                                                 conditionMessage(e))),
            add = TRUE)
    if (!.clave("X_BEARER_TOKEN")) return(invisible(0L))
    hoy_ini <- format(Sys.Date(), "%Y-%m-%dT00:00:00Z")
    if (nrow(DBI::dbGetQuery(con,
                             paste0("SELECT 1 FROM consulta_api WHERE red = ",
                                    "'x' AND endpoint = 'tweets/search/recent'",
                                    " AND hecha_en >= ?"),
                             params = list(hoy_ini)))) return(invisible(0L))
    hechas <- DBI::dbGetQuery(con,
                              paste0("SELECT parametros FROM consulta_api ",
                                     "WHERE red = 'x' AND endpoint = ",
                                    "'tweets/search/recent' AND hecha_en >= ?"),
                              params = list(format(Sys.time() - 7 * 86400,
                                                   "%Y-%m-%dT%H:%M:%SZ",
                                                   tz = "UTC")))
    ya <- tolower(unique(vapply(hechas$parametros,
                                function(p) sub(" lang:es -is:retweet$", "",
                                                jsonlite::fromJSON(p)$query %||%
                                                ""), "")))
    t <- setdiff(tolower(x_hashtags_dia(con)), ya)[1]
    if (is.na(t)) {
        # sin hashtag: la idea fuerza de HOY, como antes
        if (!file.exists(hoy)) return(invisible(0L))
        h <- jsonlite::fromJSON(hoy, simplifyVector = FALSE)
        terminos <- vapply(h$serie[[length(h$serie)]]$ideas,
                           function(x) x$etiqueta %||% x$id, "")
        t <- setdiff(terminos[!grepl("^siglax", terminos)], ya)[1]
        if (is.na(t)) return(invisible(0L))
        if (grepl("\\s", t)) t <- sprintf('"%s"', t)
    }
    tryCatch({
        f <- function(x) format(x, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
        j <- .x_get(con, "tweets/search/recent",
                    list(query = paste(t, "lang:es -is:retweet"),
                         start_time = f(Sys.time() - 86400),
                         end_time = f(Sys.time() - 60),
                         max_results = max(10, por_dia),
                             sort_order = "relevancy",
                         tweet.fields = paste0("created_at,author_id,",
                                               "conversation_id,",
                                               "in_reply_to_user_id,lang,",
                                               "public_metrics,source,",
                                               "referenced_tweets"),
                         expansions = "author_id",
                             user.fields = .X_CAMPOS_USUARIO),
                    coste_max = max(10, por_dia) * (.X_TARIFA[["publicacion"]] +
                                                    .X_TARIFA[["usuario"]]),
                    contar = function(j)
                        length(j$data) * .X_TARIFA[["publicacion"]] +
                        length(j$includes$users) * .X_TARIFA[["usuario"]],
                    dir = dir)
        .x_guardar_usuarios(con, j$includes$users, attr(j, "ruta"),
                            attr(j, "sha256"))
        n <- .x_guardar_publicaciones(con, j, attr(j, "ruta"),
                                      attr(j, "sha256"))
        message(sprintf(paste0("X: %d publicaciones de «%s» (las más ",
                               "relevantes de 24 h)"), n, t))
        # autores con más interacción en esa muestra, sin medios ni partidos del
        # catálogo ni quien ya tiene 20 o más
        if (!length(j$data)) return(invisible(n))
        pm <- function(x, k) as.numeric(x$public_metrics[[k]] %||% 0)
        a <- data.frame(id = vapply(j$data, `[[`, "", "author_id"),
                        inter = vapply(j$data, function(x) pm(x, "like_count") +
                                       pm(x, "retweet_count") +
                                       pm(x, "reply_count") +
                                       pm(x, "quote_count"), 0))
        a <- stats::aggregate(inter ~ id, a, sum)
        us <- j$includes$users
        nombre <- stats::setNames(vapply(us, `[[`, "", "username"),
                                  vapply(us, `[[`, "", "id"))
        a$usuario <- nombre[a$id]
        cat_x <- tolower(sub("^.*x\\.com/|^.*twitter\\.com/", "",
                             DBI::dbGetQuery(con,
                                             paste0("SELECT url FROM canal ",
                                                    "WHERE plataforma = ",
                                                    "'x'"))$url))
        con_20 <- tolower(DBI::dbGetQuery(con, "SELECT pr.usuario
            FROM perfil_red pr
            JOIN publicacion p ON p.red = 'x' AND (p.autor_red = pr.id_red OR
                lower(p.autor_red) = lower(pr.usuario))
            WHERE pr.red = 'x'
            GROUP BY pr.usuario
            HAVING COUNT(*) >= 20")$usuario)
        a <- a[!is.na(a$usuario) & !tolower(a$usuario) %in% c(cat_x, con_20), ]
        a <- utils::head(a[order(-a$inter), ], autores)
        for (u in a$usuario) tryCatch(x_linea_tiempo(con, u, max = por_autor,
            dir = dir),
                                      error = function(e) message("X @", u,
                                          ": ", conditionMessage(e)))
        invisible(n)
    }, error = function(e) { message("X: ", conditionMessage(e))
                             invisible(0L) })
}

#' Hashtags del día en lo que ya tiene la base (sin coste)
#'
#' Etiquetas «#…» de las últimas `horas` en publicaciones (Bluesky, X) y en
#' títulos y descripciones de piezas de los medios, ordenadas por cuántos
#' canales distintos las usan (3 como mínimo). Fuera las de servicio
#' (#directo, #ultimahora…) de `modelo/botlab/hashtags_servicio.txt`.
#' @export
x_hashtags_dia <- function(con, horas = 48, min_canales = 3,
                           servicio = "modelo/botlab/hashtags_servicio.txt") {
    desde <- format(Sys.time() - horas * 3600, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    t <- rbind(DBI::dbGetQuery(con,
                               paste0("SELECT canal_id, texto FROM ",
                                      "publicacion WHERE publicado_en >= ? ",
                                      "AND texto LIKE '%#%'"),
                                          params = list(desde)),
               DBI::dbGetQuery(con, "SELECT canal_id, COALESCE(titulo, '') ||
                       ' ' || COALESCE(descripcion, '') AS texto
                   FROM pieza
                   WHERE publicado_en >= ? AND (titulo LIKE '%#%' OR
                       descripcion LIKE '%#%')", params = list(desde)))
    if (!nrow(t)) return(character(0))
    h <- regmatches(t$texto,
                    gregexpr("#[\\p{L}\\p{N}_]{3,40}", t$texto, perl = TRUE))
    d <- unique(data.frame(canal = rep(t$canal_id, lengths(h)),
                           tag = tolower(unlist(h))))
    fuera <- if (file.exists(servicio)) tolower(trimws(grep("^\\s*(#.*)?$",
        readLines(servicio, warn = FALSE, encoding = "UTF-8"),
            value = TRUE, invert = TRUE))) else character(0)
    fuera <- c(fuera, paste0("#", sub("^#", "", fuera)))
    n <- sort(table(d$tag[!d$tag %in% fuera]), decreasing = TRUE)
    names(n)[n >= min_canales]
}

#' Quién responde a los medios principales en X (muestra dirigida, acumulada)
#'
#' Cada día, `n_medios` cuentas de medios (rotando: las menos muestreadas):
#'   1. de sus publicaciones propias de hace entre `edad_max` y `edad_min`
#'      horas (así el hilo ya tiene su reacción), la más respondida;
#'   2. sus `respuestas` respuestas (búsqueda por `conversation_id`, sin datos
#'      de autor: 0,005 USD por respuesta), anotadas en `registro` (fecha,
#'      medio, hilo, autor e interacción).
#' Con todo el registro acumulado, candidatos son quienes responden en hilos de
#' `min_medios` medios distintos o más (10 puntos por medio, 3 por día distinto,
#' más su interacción). De los candidatos sin usuario se pide el perfil y de los
#' `lineas` primeros sin 20 publicaciones en la base, su línea de tiempo.
#' Se para si su propio gasto llega a `gasto_max` USD (además del tope mensual).
#' @export
x_hilos_medios <- function(con, cuentas = .X_MEDIOS, n_medios = 2,
                           edad_min = 24, edad_max = 72, por_cuenta = 15,
                           respuestas = 30, min_medios = 2, lineas = 1,
                               por_linea = 20, gasto_max = 0.8,
                           registro = "fuentes/REDES/x/hilos_medios.csv",
                               dir = "fuentes/REDES/x") {
    g0 <- x_gasto_mes(con); gastado <- function() x_gasto_mes(con) - g0
    cuentas <- sub("^@", "", cuentas)
    reg <- if (file.exists(registro)) utils::read.csv(registro,
        colClasses = "character") else
        data.frame(fecha = character(0), medio = character(0),
                   hilo = character(0), autor = character(0),
                   inter = character(0))
    # las menos muestreadas primero
    veces <- table(factor(tolower(unique(reg[, c("medio", "hilo")])$medio),
                          levels = tolower(cuentas)))
    cuentas <- utils::head(cuentas[order(as.integer(veces[tolower(cuentas)]),
                                         stats::runif(length(cuentas)))],
                           n_medios)
    falta <- setdiff(tolower(cuentas),
                     tolower(DBI::dbGetQuery(con,
                                             paste0("SELECT usuario FROM ",
                                                    "perfil_red WHERE red = ",
                                                    "'x'"))$usuario))
    if (length(falta)) x_perfiles(con, cuentas[tolower(cuentas) %in% falta],
                                  dir = dir)
    ids <- DBI::dbGetQuery(con,
                           sprintf(paste0("SELECT id_red, usuario FROM ",
                                          "perfil_red WHERE red = 'x' AND ",
                                          "lower(usuario) IN (%s)"),
                                        .lista_sql(tolower(cuentas))))
    campos <-
        paste0("created_at,author_id,conversation_id,in_reply_to_user_id,lang,",
               "public_metrics,referenced_tweets")
    f <- function(t) format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    for (k in seq_len(nrow(ids))) {
        if (gastado() > gasto_max) break
        j <- .x_get(con, sprintf("users/%s/tweets", ids$id_red[k]),
                    list(max_results = max(5, por_cuenta),
                         exclude = "retweets,replies", tweet.fields = campos,
                         start_time = f(Sys.time() - edad_max * 3600),
                             end_time = f(Sys.time() - edad_min * 3600)),
                    coste_max = max(5, por_cuenta) * .X_TARIFA[["publicacion"]],
                    contar = function(j)
                        length(j$data) * .X_TARIFA[["publicacion"]], dir = dir)
        if (!length(j$data)) next
        .x_guardar_publicaciones(con, j, attr(j, "ruta"), attr(j, "sha256"),
                                 canal = .x_canal_linea(con))
        nr <- vapply(j$data,
                     function(t)
                     as.numeric(t$public_metrics$reply_count %||% 0), 0)
        hilo <- j$data[[which.max(nr)]]$id
        if (gastado() > gasto_max) break
        r <- .x_get(con, "tweets/search/recent",
                    list(query =
                         sprintf("conversation_id:%s is:reply -is:retweet",
                                 hilo), max_results = max(10, respuestas),
                         tweet.fields = campos),
                    coste_max = max(10,
                                    respuestas) * .X_TARIFA[["publicacion"]],
                    contar = function(j)
                        length(j$data) * .X_TARIFA[["publicacion"]], dir = dir)
        if (!length(r$data)) next
        .x_guardar_publicaciones(con, r, attr(r, "ruta"), attr(r, "sha256"))
        reg <- rbind(reg, .x_registro_hilo(r$data, ids$usuario[k], hilo))
        message(sprintf(paste0("X: %d respuestas al hilo de @%s (%s ",
                               "respuestas en total)"), length(r$data),
                                   ids$usuario[k], max(nr)))
    }
    dir.create(dirname(registro), showWarnings = FALSE, recursive = TRUE)
    reg <- unique(reg); utils::write.csv(reg, registro, row.names = FALSE)
    # candidatos, con todo lo acumulado
    med <- tolower(DBI::dbGetQuery(con,
                                   paste0("SELECT id_red FROM perfil_red ",
                                          "WHERE red = 'x'"))$id_red[0])
    r2 <- reg[!reg$autor %in% ids$id_red, ]
    if (!nrow(r2)) return(invisible(NULL))
    pt <- do.call(rbind,
                  lapply(split(r2, r2$autor),
                         function(x) data.frame(autor = x$autor[1],
        medios = length(unique(tolower(x$medio))),
            dias = length(unique(x$fecha)), inter = sum(as.numeric(x$inter)),
            n = nrow(x))))
    pt$puntos <- 10 * pt$medios + 3 * pt$dias + pt$inter
    cand <- pt[pt$medios >= min_medios, ]; cand <- cand[order(-cand$puntos), ]
    message(sprintf(paste0("X: %d autores acumulados en %d hilos; %d ",
                           "responden en %d medios o más"),
                    nrow(pt), length(unique(reg$hilo)), nrow(cand), min_medios))
    if (!nrow(cand)) return(invisible(pt))
    conocidos <- DBI::dbGetQuery(con,
                                 sprintf(paste0("SELECT id_red, usuario FROM ",
                                                "perfil_red WHERE red = 'x' ",
                                                "AND id_red IN (%s)"),
                                                    .lista_sql(cand$autor)))
    nuevos <- setdiff(cand$autor, conocidos$id_red)
    if (length(nuevos) && gastado() +
        length(nuevos) * .X_TARIFA[["usuario"]] <= gasto_max) {
        u <- .x_get(con, "users",
                    list(ids = paste(utils::head(nuevos, 100), collapse = ","),
                         user.fields = .X_CAMPOS_USUARIO),
                    coste_max = min(100,
                                    length(nuevos)) * .X_TARIFA[["usuario"]],
                    contar = function(j)
                        length(j$data) * .X_TARIFA[["usuario"]], dir = dir)
        .x_guardar_usuarios(con, u$data, attr(u, "ruta"), attr(u, "sha256"))
        conocidos <- DBI::dbGetQuery(con,
                                     sprintf(paste0("SELECT id_red, usuario ",
                                                    "FROM perfil_red WHERE ",
                                                    "red = 'x' AND id_red IN ",
                                                    "(%s)"),
                                                        .lista_sql(cand$autor)))
    }
    # las respuestas guardadas sin usuario pasan a llevarlo
    for (k in seq_len(nrow(conocidos))) DBI::dbExecute(con,
        "UPDATE publicacion
        SET autor_red = ?, url = replace(url, '/' || ? || '/status/', '/' || ?
            || '/status/')
        WHERE red = 'x' AND autor_red = ?",
        params = list(conocidos$usuario[k], conocidos$id_red[k],
                      conocidos$usuario[k], conocidos$id_red[k]))
    cand$usuario <- conocidos$usuario[match(cand$autor, conocidos$id_red)]
    con_20 <- tolower(DBI::dbGetQuery(con,
                                      paste0("SELECT autor_red FROM ",
                                             "publicacion WHERE red = 'x' ",
                                             "GROUP BY autor_red HAVING ",
                                             "COUNT(*) >= 20"))$autor_red)
    for (u in utils::head(stats::na.omit(
        cand$usuario[!tolower(cand$usuario) %in% con_20]), lineas)) {
        if (gastado() +
            por_linea * .X_TARIFA[["publicacion"]] > gasto_max) break
        tryCatch(x_linea_tiempo(con, u, max = por_linea, dir = dir),
                 error = function(e) message("X @", u, ": ",
                                             conditionMessage(e)))
    }
    message(sprintf(paste0("X hilos de medios: gasto de la tanda %.2f USD ",
                           "(mes %.2f de %.0f)"), gastado(), x_gasto_mes(con),
                               .x_tope()))
    invisible(cand)
}

# Cuentas de X de los medios principales (oficiales; las del catálogo tienen
# nombres cruzados)
.X_MEDIOS <- c("elpais_espana", "elmundoes", "abc_es", "eldiarioes",
               "larazon_es", "elconfidencial", "publico_es",
               "libertaddigital", "eldebate_com", "La_SER", "COPE",
                   "rtvenoticias")

# Filas del registro para las respuestas de un hilo
.x_registro_hilo <- function(data, medio, hilo, fecha = format(Sys.Date())) {
    pm <- function(t, k) as.numeric(t$public_metrics[[k]] %||% 0)
    data.frame(fecha = fecha, medio = medio, hilo = hilo,
               autor = vapply(data, `[[`, "", "author_id"),
               inter = as.character(vapply(data,
                                           function(t) pm(t, "like_count") +
                                           pm(t, "reply_count") +
                                           pm(t, "quote_count"), 0)))
}

# Rehace el registro de hilos con las búsquedas por conversation_id ya
# archivadas (sin coste)
x_registro_desde_archivo <- function(con,
                                     registro =
                                     "fuentes/REDES/x/hilos_medios.csv") {
    q <- DBI::dbGetQuery(con, "SELECT parametros, ruta_json, hecha_en
        FROM consulta_api
        WHERE red = 'x' AND endpoint = 'tweets/search/recent' AND parametros
            LIKE '%conversation_id:%' AND estado_http < 400")
    if (!nrow(q)) return(invisible(0L))
    autor_de <- DBI::dbGetQuery(con,
                                paste0("SELECT uri_red, autor_red FROM ",
                                       "publicacion WHERE red = 'x' AND ",
                                       "canal_id = 'can_x_linea'"))
    filas <- lapply(seq_len(nrow(q)), function(i) {
        hilo <- sub('.*conversation_id:([0-9]+).*', "\\1", q$parametros[i])
        j <- jsonlite::fromJSON(paste(readLines(gzfile(q$ruta_json[i]),
                                                warn = FALSE), collapse = "\n"),
                                simplifyVector = FALSE)
        if (!length(j$data)) return(NULL)
        medio <- autor_de$autor_red[match(paste0("x:", hilo), autor_de$uri_red)]
        .x_registro_hilo(j$data, medio %||% NA, hilo,
                         substr(q$hecha_en[i], 1, 10))
    })
    reg <- unique(do.call(rbind, filas)); reg <- reg[!is.na(reg$medio), ]
    # las publicaciones de los medios se guardaron sin usuario: el id pasa a su
    # nombre de usuario
    us <- DBI::dbGetQuery(con,
                          paste0("SELECT id_red, usuario FROM perfil_red ",
                                 "WHERE red = 'x'"))
    k <- match(reg$medio, us$id_red)
    reg$medio[!is.na(k)] <- us$usuario[k[!is.na(k)]]
    old <- if (file.exists(registro)) utils::read.csv(registro,
        colClasses = "character") else NULL
    reg <- unique(rbind(old, reg))
    dir.create(dirname(registro), showWarnings = FALSE, recursive = TRUE)
    utils::write.csv(reg, registro, row.names = FALSE)
    message(sprintf("X: registro de hilos con %d respuestas de %d hilos",
                    nrow(reg), length(unique(reg$hilo))))
    invisible(nrow(reg))
}
