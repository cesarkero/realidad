# =============================================================================
# x_reconsulta.R  —  Reconsulta de cuentas de X a los 30, 90 y 180 días
#
# Como en YouTube (youtube_perfiles): se vuelve a leer el perfil de una cuenta
# cuando se cumplen 30, 90 o 180 días desde su primera lectura y aún no hay una
# lectura posterior a ese plazo. Sirve para ver cómo crece (o desaparece) una
# cuenta: una cuenta nueva que se dispara o que X suspende es una pista
# independiente. Coste: 0,01 USD por cuenta (endpoint `users` por id).
#
# Por defecto NO consulta: devuelve el recuento y el coste (ejecutar = FALSE).
# Tope de equilibrio: como mucho `max_usd` por llamada y
# `tope_mes` USD al mes en reconsultas, sin pasar nunca del tope general
# de X (.x_tope()) menos una reserva de 1 USD para la muestra diaria.
# Prioridad: cuentas con publicaciones analizadas en la base; después, las
# demás.
# =============================================================================

#' Cuentas de X que tocan reconsultar (sin llamar a la API)
#' @return data.frame: id_red, usuario, plazo (30/90/180), con_mensajes.
#' @export
x_reconsulta_pendientes <- function(con, plazos = c(30, 90, 180)) {
    f <- function(s)
        format(Sys.time() - s * 86400, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    d <- do.call(rbind, lapply(plazos, function(k) {
        r <- DBI::dbGetQuery(con, "
            SELECT p.id_red, p.usuario, EXISTS (SELECT 1 FROM publicacion b
                WHERE b.red = 'x' AND b.autor_red = p.usuario) con_mensajes
            FROM perfil_red p
            JOIN perfil_foto f ON f.red = p.red AND f.id_red = p.id_red
            WHERE p.red = 'x'
            GROUP BY p.id_red, p.usuario
            HAVING MIN(f.capturado_en) <= ? AND NOT EXISTS (SELECT 1 FROM
                perfil_foto z WHERE z.red = 'x' AND z.id_red = p.id_red AND
                z.estado <> 'activa') AND MAX(f.capturado_en) <
                strftime('%Y-%m-%dT%H:%M:%SZ', MIN(f.capturado_en), ?)",
            params = list(f(k), sprintf("+%d days", k))
        )
        if (nrow(r)) r$plazo <- k
        r
    }))
    if (is.null(d) || !nrow(d))
        return(
            data.frame(
                id_red = character(), usuario = character(), plazo = numeric(),
                con_mensajes = integer()
            )
        )
    d <- d[order(-d$con_mensajes, d$plazo), ]
    d[!duplicated(d$id_red), ]
}

#' Reconsulta de cuentas de X a los 30, 90 y 180 días
#'
#' @param ejecutar Si es FALSE (por defecto) solo cuenta y estima el coste.
#' @param max_usd Gasto máximo de esta llamada.
#' @param tope_mes Gasto máximo mensual en reconsultas (mes de facturación, día
#' 15).
#' @param reserva USD que se dejan libres bajo el tope general de X.
#' @export
x_reconsultar <- function(
  con, ejecutar = FALSE, max_usd = 1, tope_mes = 3, reserva = 1,
  dir = "fuentes/REDES/x"
) {
    pend <- x_reconsulta_pendientes(con)
    tarifa <- .X_TARIFA[["usuario"]]
    gastado <- DBI::dbGetQuery(con,
        "SELECT COALESCE(SUM(coste_usd), 0) u FROM consulta_api WHERE red = 'x'
            AND endpoint = 'users' AND parametros LIKE '{\"ids\"%'
            AND hecha_en >= ?",
        params = list(.x_mes())
    )$u
    libre <- min(
        max_usd, tope_mes - gastado, .x_tope() - x_gasto_mes(con) - reserva
    )
    n <- max(0L, min(nrow(pend), floor(libre / tarifa + 1e-9)))
    message(sprintf(
        paste0(
            "X reconsulta: %d cuentas pendientes (%d con mensajes) · caben %d ",
            "(%.2f USD) · reconsultas del mes %.2f de %.2f · gasto X %.2f de ",
            "%.0f"
        ),
        nrow(pend), sum(pend$con_mensajes), n, n *
            tarifa, gastado, tope_mes, x_gasto_mes(con), .x_tope()
    ))
    if (!ejecutar || n == 0L)
        return(
            invisible(
                list(pendientes = nrow(pend), caben = n, coste = n * tarifa)
            )
        )
    ids <- pend$id_red[seq_len(n)]
    hechas <- 0L
    for (x in split(ids, ceiling(seq_along(ids) / 100))) {
        j <- .x_get(
            con, "users",
            list(
                ids = paste(x, collapse = ","), user.fields = .X_CAMPOS_USUARIO
            ),
            coste_max = length(x) * tarifa,
            contar = function(j) length(j$data) * tarifa, dir = dir
        )
        hechas <- hechas +
            .x_guardar_usuarios(con, j$data, attr(j, "ruta"), attr(j, "sha256"))
        # suspendida o borrada: queda como lectura con su estado (confirmación
        # independiente)
        if (length(j$errors)) {
            e <- do.call(rbind, lapply(j$errors, function(e) data.frame(
                id_red = e$resource_id %||% e$value %||% NA_character_,
                estado = if (
                    grepl(
                        "suspend", paste(e$detail, e$title), ignore.case = TRUE
                    )) "suspendida"
                else "no_existe"
            )))
            e <- e[!is.na(e$id_red) & e$id_red %in% x, ]
            if (nrow(e)) DBI::dbAppendTable(con, "perfil_foto", data.frame(
                red = "x", id_red = e$id_red, capturado_en = .ahora(),
                estado = e$estado, seguidores = NA_integer_,
                publicaciones = NA_integer_, vistas = NA_integer_,
                ruta_json = attr(j, "ruta"), sha256_json = attr(j, "sha256"),
                siguiendo = NA_integer_, listas = NA_integer_,
                me_gusta = NA_integer_
            ))
        }
    }
    message(
        sprintf(
            "X reconsulta: %d cuentas leídas · gasto del mes %.2f de %.0f USD",
            hechas, x_gasto_mes(con), .x_tope()
        )
    )
    invisible(hechas)
}
