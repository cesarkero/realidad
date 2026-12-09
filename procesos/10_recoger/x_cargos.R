# Publicaciones de las cuentas oficiales de cargos en X (regla:x-cargos-v1).
#
# Regla y lista: modelo/fuentes/x_cargos_regla.md y x_cargos.csv. Solo lo
# nuevo: x_linea_tiempo() de cada cuenta con start_time desde su última
# publicación guardada (primera vez, 3 días como mucho), sin retuits ni
# respuestas. Subtope propio (3 USD por mes de facturación) dentro del tope
# global de R/x_api.R.
#
# Por defecto va EN SECO: calcula y muestra el coste previsto sin llamar a X ni
# escribir nada. Llamada real solo con `real = TRUE` / argumento `--real`.
#   Rscript procesos/10_recoger/x_cargos.R           (en seco)
#   Rscript procesos/10_recoger/x_cargos.R --real    (con gasto)
# Desde el diario: source() y x_cargos(con, real = TRUE, dir = ...).

.XC_SUBTOPE <- 3      # USD/mes de facturación (2026-12-05, usuario; antes 12)
.XC_MAX_CUENTAS <- 20
.XC_ORIG_DIA <- 3     # originales por cuenta y día, para estimar
.XC_PRIMERA_DIAS <- 3
.XC_POR_LLAMADA <- 10 # max_results en el uso diario
.XC_CAMPOS <- paste0("created_at,author_id,conversation_id,",
                     "in_reply_to_user_id,lang,public_metrics,source,",
                     "referenced_tweets")

# Cuentas que cumplen la regla, en orden de rango, cortadas a `max`
x_cargos_cuentas <- function(con, lista = here::here("modelo/fuentes",
                                                     "x_cargos.csv"),
                             max = .XC_MAX_CUENTAS) {
    l <- utils::read.csv(lista, colClasses = "character", encoding = "UTF-8")
    l <- l[order(as.integer(l$rango)), ]
    c <- DBI::dbGetQuery(con, "SELECT c.id AS canal_id, c.url, c.ente_id
        FROM canal c
        WHERE c.plataforma = 'x' AND c.estado = 'activo' AND c.propio = 1 AND
            c.comprobado_via IS NOT NULL AND c.ente_id IS NOT NULL")
    c$usuario <- tolower(sub("[/?].*$", "",
                             sub("^.*(x|twitter)\\.com/", "", c$url)))
    l$ok <- paste(l$canal_id, tolower(l$usuario)) %in%
        paste(c$canal_id, c$usuario)
    l$motivo <- ifelse(l$ok, "", "canal no activo/verificado en la base")
    l$orden <- ifelse(l$ok, cumsum(l$ok), NA_integer_)
    l$ok <- l$ok & l$orden <= max
    l$motivo[!l$ok & l$motivo == ""] <- "fuera del corte de 20"
    l
}

# Gasto propio del mes de facturación (registro de este script)
.xc_registro <- function(dir) file.path(dir, "cargos_gasto.csv")
.xc_gasto_mes <- function(dir) {
    f <- .xc_registro(dir)
    if (!file.exists(f)) return(0)
    r <- utils::read.csv(f, colClasses = c("character", "character", "numeric"))
    sum(r$usd[r$fecha >= substr(.x_mes(), 1, 10)])
}
.xc_anotar <- function(dir, cuenta, usd) {
    f <- .xc_registro(dir)
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    utils::write.table(data.frame(fecha = format(Sys.Date()), cuenta = cuenta,
                                  usd = round(usd, 4)), f, sep = ",",
                       row.names = FALSE, col.names = !file.exists(f),
                       append = file.exists(f), qmethod = "double")
}

# start_time de una cuenta: segundo siguiente a su última publicación guardada
.xc_desde <- function(con, canal_id, ahora = Sys.time()) {
    u <- DBI::dbGetQuery(con, "SELECT MAX(publicado_en) AS m FROM publicacion
        WHERE canal_id = ?", params = list(canal_id))$m
    primera <- is.na(u)
    t <- if (primera) ahora - .XC_PRIMERA_DIAS * 86400 else
        as.POSIXct(substr(u, 1, 19), format = "%Y-%m-%dT%H:%M:%S",
                   tz = "UTC") + 1
    # la API no admite un start_time anterior a 7 días en la búsqueda; en la
    # línea de tiempo sí, pero nunca más de 7 días atrás por prudencia
    t <- max(t, ahora - 7 * 86400)
    list(t = format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), primera = primera)
}

#' Estimación del coste mensual y de la tanda
x_cargos_estimar <- function(con, dir = "fuentes/REDES/x") {
    cu <- x_cargos_cuentas(con)
    n <- sum(cu$ok)
    ids <- DBI::dbGetQuery(con, "SELECT lower(usuario) u FROM perfil_red
        WHERE red = 'x'")$u
    sin_id <- sum(!tolower(cu$usuario[cu$ok]) %in% ids)
    mes <- n * .XC_ORIG_DIA * .X_TARIFA[["publicacion"]] * 30
    list(cuentas = cu, n = n, perfiles_nuevos = sin_id,
         mes = mes, perfiles_usd = sin_id * .X_TARIFA[["usuario"]],
         peor_tanda = n * .XC_POR_LLAMADA * .X_TARIFA[["publicacion"]],
         gastado_mes = .xc_gasto_mes(dir), subtope = .XC_SUBTOPE)
}

#' Recoge lo nuevo de las cuentas de la lista. `real = FALSE`: solo estima.
x_cargos <- function(con, real = FALSE, dir = "fuentes/REDES/x") {
    e <- x_cargos_estimar(con, dir)
    cu <- e$cuentas
    message(sprintf(paste0("X cargos: %d cuentas elegibles de %d en la lista; ",
                           "%d perfiles por leer (%.2f USD)"), e$n, nrow(cu),
                    e$perfiles_nuevos, e$perfiles_usd))
    message(sprintf(paste0("X cargos: ~%.2f USD/mes (%d orig./cuenta/día); ",
                           "peor tanda %.2f USD; gastado en el mes %.2f de ",
                           "%.0f"),
                    e$mes, .XC_ORIG_DIA, e$peor_tanda, e$gastado_mes,
                    e$subtope))
    for (k in which(!cu$ok & cu$motivo != "")) message(sprintf(
        "  salta @%s (%s): %s", cu$usuario[k], cu$cargo[k], cu$motivo[k]))
    if (!real) {
        for (k in which(cu$ok)) message(sprintf(
            "  [seco] @%s desde %s", cu$usuario[k],
            .xc_desde(con, cu$canal_id[k])$t))
        return(invisible(e))
    }
    n_pub <- 0L
    for (k in which(cu$ok)) {
        d <- .xc_desde(con, cu$canal_id[k])
        por <- if (d$primera) 20 else .XC_POR_LLAMADA
        peor <- por * .X_TARIFA[["publicacion"]]
        if (.xc_gasto_mes(dir) + peor > .XC_SUBTOPE) {
            message("X cargos: subtope de ", .XC_SUBTOPE, " USD alcanzado")
            break
        }
        r <- tryCatch(.xc_cuenta(con, cu[k, ], d$t, por, dir),
                      error = function(e) conditionMessage(e))
        if (is.character(r)) {
            message("X cargos @", cu$usuario[k], ": ", r)
            # tope global, clave o permisos: no sigue
            if (grepl("TOPE_X|X_API (401|403|429)|Falta X_BEARER", r)) break
        } else n_pub <- n_pub + r
    }
    message(sprintf(paste0("X cargos: %d publicaciones nuevas; gasto del mes ",
                           "%.2f de %d"), n_pub, .xc_gasto_mes(dir),
                    .XC_SUBTOPE))
    invisible(n_pub)
}

# Una cuenta: perfil si falta (para su id), una página (dos como mucho)
.xc_cuenta <- function(con, fila, desde, por, dir) {
    g0 <- x_gasto_mes(con)
    sal <- function() .xc_anotar(dir, fila$usuario, x_gasto_mes(con) - g0)
    on.exit(sal())
    id <- DBI::dbGetQuery(con, "SELECT id_red, nombre FROM perfil_red
        WHERE red = 'x' AND lower(usuario) = lower(?)",
                          params = list(fila$usuario))
    if (!nrow(id)) {
        x_perfiles(con, fila$usuario, dir = dir)
        id <- DBI::dbGetQuery(con, "SELECT id_red, nombre FROM perfil_red
            WHERE red = 'x' AND lower(usuario) = lower(?)",
                              params = list(fila$usuario))
        if (!nrow(id)) stop("no existe la cuenta")
    }
    n <- 0L; token <- NULL
    for (pag in 1:2) {
        # sin `expansions`: el autor ya se conoce y cada usuario devuelto
        # costaría 0,01 USD
        j <- .x_get(con, sprintf("users/%s/tweets", id$id_red[1]),
                    c(list(max_results = por, exclude = "retweets,replies",
                           start_time = desde, tweet.fields = .XC_CAMPOS),
                      if (!is.null(token)) list(pagination_token = token)),
                    coste_max = por * .X_TARIFA[["publicacion"]],
                    contar = function(j) length(j$data) *
                        .X_TARIFA[["publicacion"]], dir = dir)
        j$includes$users <- list(list(id = id$id_red[1],
                                      username = fila$usuario,
                                      name = id$nombre[1]))
        n <- n + .x_guardar_publicaciones(con, j, attr(j, "ruta"),
                                          attr(j, "sha256"),
                                          canal = fila$canal_id)
        token <- j$meta$next_token
        if (is.null(token) || !length(j$data)) break
    }
    n
}

if (sys.nframe() == 0) {
    suppressMessages(devtools::load_all(here::here(), quiet = TRUE))
    source(here::here("procesos", "_params.R"))
    con <- db_conectar(DB_SQLITE)
    on.exit(DBI::dbDisconnect(con))
    x_cargos(con, real = "--real" %in% commandArgs(TRUE),
             dir = file.path(DIR_RAW, "REDES", "x"))
}
