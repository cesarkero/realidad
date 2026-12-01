#' Actualizar el Congreso: diputados, intervenciones, Diarios y votaciones
#'
#' Pasada incremental para la lectura diaria (todo es reanudable e idempotente):
#' 1. diputados de la legislatura en curso (altas, bajas, cambios de grupo) y
#'    su trayectoria oficial;
#' 2. índice de intervenciones (solo inserta las nuevas);
#' 3. texto de los Diarios de Sesiones aún sin extraer, Pleno primero y lo más
#'    reciente antes, hasta `max_diarios` por pasada;
#' 4. votaciones nominales de los últimos `dias` días.
#' Cada paso va por separado: si uno falla, los demás siguen.
#'
#' @param legislatura legislatura en curso (romanos), para las votaciones.
#' @export
congreso_actualizar <- function(con, dir = "fuentes/CONGRESO",
        legislatura = "XV", dias = 45, max_diarios = 30,
        reglas_trayectoria = "modelo/trayectoria/reglas.csv") {
    paso <- function(nombre, expr) tryCatch(expr, error = function(e) {
        message("Congreso (", nombre, "): ", conditionMessage(e))
        NULL })
    r <- list()
    # lo bajado a mano si el Congreso bloquea la descarga (403 el 27 y
    # 28-11-2026 con la firma antigua): fuentes/CONGRESO/manual/
    paso("manual", r$manual <- congreso_manual_cargar(con, dir, legislatura,
        reglas_trayectoria))
    paso("diputados", {
        d <- congreso_descargar_diputados(file.path(dir, "diputados"))
        congreso_cargar_diputados(con, d)
        congreso_cargar_trayectoria(con, d,
            trayectoria_reglas(reglas_trayectoria))
        r$diputados <- nrow(d)
    })
    paso("intervenciones", {
        r$intervenciones <- congreso_cargar_intervenciones(con,
            congreso_descargar_intervenciones(file.path(dir, "intervenciones")))
    })
    paso("diarios", {
        pend <- DBI::dbGetQuery(con, "
            SELECT f.id
            FROM fuente f
            JOIN intervencion x ON x.fuente_id = f.id
            GROUP BY f.id
            HAVING SUM(x.texto IS NOT NULL) = 0
            ORDER BY MAX(CASE WHEN x.organo = 'Pleno' THEN 1 ELSE 0 END) DESC,
                MAX(x.sesion) DESC")$id
        r$diarios <- 0L
        for (f in utils::head(pend, max_diarios)) {
            ok <- paso(paste("diario", f),
                suppressMessages(congreso_extraer_texto_diario(con, f,
                    file.path(dir, "diarios"))))
            r$diarios <- r$diarios + !is.null(ok)
            Sys.sleep(1)
        }
    })
    paso("votaciones", {
        dd <- congreso_dias_votacion(legislatura)
        dd <- dd[dd >= Sys.Date() - dias]
        r$votaciones <- 0L
        for (k in seq_along(dd)) {
            for (u in paso(paste("día", dd[k]),
                congreso_enlaces_votacion(dd[k], legislatura))) {
                ok <- paso(u, {
                    congreso_cargar_votacion(con, u,
                        file.path(dir, "votaciones"), legislatura)
                    TRUE })
                r$votaciones <- r$votaciones + isTRUE(ok)
                Sys.sleep(0.3)
            }
        }
        # Sin días recientes durante mucho tiempo: puede haber empezado otra
        # legislatura
        if (!length(dd) && max(congreso_dias_votacion(legislatura)) <
                Sys.Date() - 120)
            message("Congreso: sin votaciones de la Leg. ", legislatura,
                paste0(" en 120 días. ¿Nueva legislatura? Revisar LEGISLATURA ",
                    "en procesos/_params.R"))
    })
    .historial(con, "origen", "congreso_opendata", "actualizacion", r)
    message("Congreso: ", paste(names(r), unlist(r), collapse = " · "))
    invisible(r)
}
