# =============================================================================
# programas_series.R — Promesas de los programas de Gobierno frente a series
# oficiales (notas/plan_cifras.md). Mismo patrón que
# programas_comprobar_paro() (R/programas_planes.R):
#
#   regla:programa-empleo-epa-v1     tasa de empleo de 16 a 64 años (EPA, INE
#                                    65306)
#   regla:programa-smi-v1            SMI vigente (reales decretos,
#                                    modelo/contraste/smi_boe.csv)
#   regla:programa-pensiones-ipc-v1  revalorización de las pensiones (BOE,
#                                    modelo/contraste/pensiones_boe.csv) frente
#                                    al IPC (INE 76134)
#
# Solo se juzga una promesa con objetivo explícito y medible (una cifra, o
# «garantizar el poder adquisitivo de las pensiones»), y se mide a fin del
# periodo de gobierno del partido que la prometió (programas_gobiernos()).
# Cumple → «cumplida»; periodo terminado sin cumplir → «vencida»; periodo
# abierto → «en_curso». Lo que no casa con el patrón sigue sin determinar.
# Las series se archivan antes con serie_epa_empleo(), serie_smi() y
# serie_pensiones() (R/contraste_series.R).
# =============================================================================

.ps_trim <- function(f) sprintf("%sT%d", substr(f, 1, 4),
                                (as.integer(substr(f, 6, 7)) - 1) %/% 3 + 1)
.ps_num <- function(x) as.numeric(sub(",", ".",
                                      gsub("\\.(?=\\d{3})", "", x,
                                           perl = TRUE)))
.ps_fmt <- function(x, d = 2) formatC(x, format = "f", digits = d,
                                      decimal.mark = ",", big.mark = ".")

.ps_promesas <- function(con, patron_sql) {
    DBI::dbGetQuery(con, paste("SELECT q.id, q.frase, q.estado, p.legislatura,
            p.siglas
        FROM programa_promesa q
        JOIN programa_electoral p ON p.id = q.programa_id
        WHERE q.estado IN ('indeterminada', 'vencida', 'sin_evidencia',
            'pendiente', 'en_curso') AND (", patron_sql, ")"))
}

# periodo de gobierno de la promesa: desde, hasta (fecha o hoy) y si sigue
# abierto
.ps_periodo <- function(gob, x, hoy) {
    g <- gob[gob$legislatura == x$legislatura & gob$siglas == x$siglas &
             !is.na(gob$desde), ]
    if (!nrow(g)) return(NULL)
    hasta <- max(g$hasta); abierto <- is.na(hasta) || hasta >= hoy
    list(desde = min(g$desde), hasta = if (abierto) hoy else hasta,
         abierto = abierto)
}

.ps_escribir <- function(con, res, accion, regla) {
    ahora <- .ahora()
    .transaccion(con, for (i in seq_len(nrow(res)))
        DBI::dbExecute(con, "UPDATE programa_promesa
            SET estado = ?, motivo = ?, evidencia_url = ?, evidencia_id = ?,
                evidencia_titulo = ?, evidencia_fecha = ?, comprobado_en = ?
            WHERE id = ?",
                       params = list(res$estado[i], res$motivo[i],
                                     res$evidencia_url[i], res$evidencia_id[i],
                                     res$evidencia_titulo[i],
                                     res$evidencia_fecha[i], ahora, res$id[i])))
    .historial(con, "programa_promesa", "*", accion,
               list(comprobadas = nrow(res), regla = regla))
}

#' Objetivos de tasa de empleo de los programas de Gobierno frente a la EPA
#'
#' «Tasa de empleo por encima del 70 % (60 % para las mujeres)»: tasa de empleo
#' de 16 a 64 años del último trimestre dentro del periodo de gobierno (INE,
#' tabla 65306). «Por encima de» exige superar la cifra; «hasta», «del», «al»,
#' llegar a ella. Si hay objetivo para las mujeres, deben cumplirse los dos.
#' @export
programas_comprobar_empleo <- function(con, seco = FALSE,
                                       hoy = format(Sys.Date())) {
    regla <- "regla:programa-empleo-epa-v1"
    e <- serie_epa_empleo(con); doc <- attr(e, "documento")
    gob <- programas_gobiernos(con)
    p <- .ps_promesas(con,
                      paste0("q.frase LIKE '%tasa de empleo%' OR q.frase LIKE ",
                             "'%tasa empleo%'"))
    out <- list()
    for (i in seq_len(nrow(p))) {
        x <- p[i, ]
        m <- regmatches(x$frase,
                        regexec(paste0("(?i)(aument|elev|alcanz|situ|super|",
                                       "lleg)\\w*.*?tasa (?:de ",
                                       ")?empleo.*?(por encima del?|superior ",
                                       "al?|hasta el|al|del)\\s*(\\d+(?:,\\d+)",
                                       "?)\\s*(?:%|por ciento)"), x$frase,
                                           perl = TRUE))[[1]]
        per <- .ps_periodo(gob, x, hoy)
        if (is.null(per) || length(m) < 4) next
        obj <- .ps_num(m[4])
        estricto <- grepl("encima|superior", m[3], ignore.case = TRUE)
        mu <- regmatches(x$frase,
                         regexec(paste0("(?i)(\\d+(?:,\\d+)?)\\s*(?:%|por ",
                                    "ciento)\\s*(?:para|de|en) las mujeres"),
                                        x$frase, perl = TRUE))[[1]]
        obj_m <- if (length(mu) >= 2) .ps_num(mu[2]) else NA
        tri <- max(e$periodo[e$periodo <= .ps_trim(per$hasta)])
        v <- e$valor[e$periodo == tri & e$sexo == "Ambos sexos"]
        vm <- e$valor[e$periodo == tri & e$sexo == "Mujeres"]
        ok <- function(val, o) if (estricto) val > o else val >= o
        cumple <- ok(v, obj) && (is.na(obj_m) || ok(vm, obj_m))
        estado <- if (cumple) "cumplida" else if (per$abierto)
            "en_curso" else "vencida"
        motivo <-
            sprintf(paste0("%s · objetivo: tasa de empleo %s %s %%%s · EPA ",
                           "%s, de 16 a 64 años (último trimestre del periodo ",
                           "de gobierno, hasta %s): %s %%%s"),
                          regla, if (estricto) "por encima del" else "del",
                              .ps_fmt(obj, 0),
                          if (!is.na(obj_m)) sprintf(" (mujeres: %s %%)",
                              .ps_fmt(obj_m, 0)) else "", tri,
                          if (per$abierto) "hoy" else per$hasta, .ps_fmt(v),
                          if (!is.na(obj_m)) sprintf("; mujeres: %s %%",
                              .ps_fmt(vm)) else "")
        out[[length(out) + 1]] <- data.frame(id = x$id,
                                             legislatura = x$legislatura,
                                             siglas = x$siglas, frase = x$frase,
                                             estado = estado, motivo = motivo,
            evidencia_url = "https://www.ine.es/jaxiT3/Tabla.htm?t=65306",
                evidencia_id = doc,
                                             evidencia_titulo = sprintf(
                                                 paste0("EPA: tasa de empleo ",
                                                        "de 16 a 64 años, %s ",
                                                        "(INE, tabla 65306)"),
                                                            tri),
                                             evidencia_fecha = tri)
    }
    res <- do.call(rbind, out)
    if (seco || is.null(res)) return(invisible(res))
    .ps_escribir(con, res, "empleo_epa", regla)
    message("Empleo (EPA): ", nrow(res), " promesas comprobadas")
    invisible(res)
}

#' Objetivos de SMI en euros de los programas de Gobierno frente al BOE
#'
#' «Subir el SMI hasta los 800 euros»: SMI mensual (14 pagas) en vigor al final
#' del periodo de gobierno, según los reales decretos archivados
#' (modelo/contraste/smi_boe.csv, cada cuantía comprobada en el texto). Cumple
#' si llega a la cifra. Los objetivos relativos («el 60 % del salario medio»)
#' quedan sin determinar: no hay serie oficial conectada para el salario medio.
#' @export
programas_comprobar_smi <- function(con, seco = FALSE,
                                    hoy = format(Sys.Date())) {
    regla <- "regla:programa-smi-v1"
    s <- serie_smi(con); s <- s[s$verificado, ]
    gob <- programas_gobiernos(con)
    p <- .ps_promesas(con,
                      paste0("q.frase LIKE '%salario mínimo%' OR q.frase LIKE ",
                             "'%salario minimo%' OR q.frase LIKE '% SMI %'"))
    out <- list()
    for (i in seq_len(nrow(p))) {
        x <- p[i, ]
        m <- regmatches(x$frase,
                        regexec(paste0("(?i)(sub|elev|increment|situ|llev|",
                                       "aument)\\w*\\s+(?:el\\s+)?(?:salario ",
                                       "m[íi]nimo(?: interprofesional)?|SMI)",
                                       "\\s+(?:hasta|a|en)\\s+(?:los\\s+)?(",
                                       "\\d{1,2}\\.\\d{3}|\\d{3,4})\\s*euros"),
                                           x$frase, perl = TRUE))[[1]]
        per <- .ps_periodo(gob, x, hoy)
        if (is.null(per) || length(m) < 3) next
        obj <- .ps_num(m[3])
        k <- s[s$desde <= per$hasta, ]
        k <- k[order(k$desde, decreasing = TRUE)[1], ]
        if (is.na(k$anio)) next
        estado <- if (k$euros_mes >= obj) "cumplida" else if (per$abierto)
            "en_curso" else "vencida"
        motivo <-
            sprintf(paste0("%s · objetivo: SMI de %s euros/mes · BOE: %s ",
                           "euros/mes en 14 pagas, en vigor al final del ",
                           "periodo de gobierno (hasta %s; %s)"),
                          regla, .ps_fmt(obj, 0), .ps_fmt(k$euros_mes),
                              if (per$abierto) "hoy" else per$hasta, k$norma)
        u <- paste0("https://www.boe.es/diario_boe/txt.php?id=", k$boe_id)
        out[[length(out) + 1]] <- data.frame(id = x$id,
                                             legislatura = x$legislatura,
                                             siglas = x$siglas, frase = x$frase,
                                             estado = estado, motivo = motivo,
                                             evidencia_url = u,
                                                 evidencia_id = k$documento_id,
            evidencia_titulo = sprintf("%s: SMI para %s (BOE)", k$norma,
                                       k$anio), evidencia_fecha = k$desde)
    }
    res <- do.call(rbind, out)
    if (seco || is.null(res)) return(invisible(res))
    .ps_escribir(con, res, "smi_boe", regla)
    message("SMI (BOE): ", nrow(res), " promesas comprobadas")
    invisible(res)
}

#' «Garantizar el poder adquisitivo de las pensiones» frente al BOE y el IPC
#'
#' Toma las revalorizaciones generales cuya norma se publicó en el BOE dentro
#' del periodo de gobierno (modelo/contraste/pensiones_boe.csv; fecha de
#' publicación según el índice local boe_disposicion) y compara la subida
#' acumulada con el IPC acumulado de esos años (variación anual de diciembre,
#' INE 76134). Cumple si la subida acumulada no queda más de 0,1 puntos por
#' debajo del IPC acumulado. Las promesas sobre las pensiones mínimas no entran.
#' @export
programas_comprobar_pensiones <- function(con, seco = FALSE,
                                          hoy = format(Sys.Date())) {
    regla <- "regla:programa-pensiones-ipc-v1"
    r <- serie_pensiones(con); r <- r[r$verificado, ]
    r$publicada <- DBI::dbGetQuery(con,
                                   sprintf(paste0("SELECT identificador, ",
                                                  "fecha FROM boe_disposicion ",
                                                 "WHERE identificador IN (%s)"),
                                               paste0("'", r$boe_id, "'",
                                                   collapse =
                                                   ",")))[, c("identificador",
                                                   "fecha")] |>
        (\(d) d$fecha[match(r$boe_id, d$identificador)])()
    ipc_doc <- DBI::dbGetQuery(con, "SELECT d.id, f.ruta_archivo
        FROM acervo_documento d
        JOIN fuente f ON f.id = d.fuente_id
        WHERE d.titulo LIKE 'IPC: tasa de variación%'
        ORDER BY d.creado_en DESC
        LIMIT 1")
    if (!nrow(ipc_doc)) stop("Falta la tabla 76134 del IPC en el acervo")
    t <- utils::read.csv2(ipc_doc$ruta_archivo, encoding = "UTF-8",
                          stringsAsFactors = FALSE, check.names = FALSE)
    names(t) <- c("tipo", "grupo", "periodo", "valor")
    t <- t[t$grupo == "Índice general" & t$tipo == "Variación anual", ]
    ipc <- stats::setNames(as.numeric(sub(",", ".", t$valor)), t$periodo)
    gob <- programas_gobiernos(con)
    p <- .ps_promesas(con, "q.frase LIKE '%pensi%'")
    pat <-
        paste0("(?i)((garantiz|manten|preserv|asegur)\\w*\\s+(?:el\\s+)?poder ",
               "adquisitivo de (?:las|todas las|nuestras)\\s+pensiones|",
               "revaloriz\\w*\\s+(?:las\\s+)?pensiones\\s+(?:con|conforme ",
               "al?|seg[úu]n|de acuerdo con)\\s+(?:el\\s+)?IPC)")
    out <- list()
    for (i in seq_len(nrow(p))) {
        x <- p[i, ]
        per <- .ps_periodo(gob, x, hoy)
        if (is.null(per) || !grepl(pat, x$frase, perl = TRUE) ||
            grepl("m[íi]nimas", x$frase, ignore.case = TRUE)) next
        k <- r[!is.na(r$publicada) & r$publicada >= per$desde &
               r$publicada <= per$hasta, ]
        if (!nrow(k)) next
        mes <- vapply(k$anio,
                      function(a) { m <- names(ipc)[startsWith(names(ipc),
                      paste0(a, "M"))]
                                   if (length(m)) max(m) else NA_character_ },
                      "")
        if (anyNA(mes)) next
        sub_ac <- 100 * (prod(1 + k$revalorizacion_pct / 100) - 1)
        ipc_ac <- 100 * (prod(1 + ipc[mes] / 100) - 1)
        provisional <- any(!endsWith(mes, "M12"))
        cumple <- sub_ac >= ipc_ac - 0.1
        estado <- if (cumple && !provisional) "cumplida" else if (per$abierto ||
            provisional) "en_curso" else "vencida"
        motivo <-
            sprintf(paste0("%s · objetivo: mantener el poder adquisitivo de ",
                           "las pensiones · revalorizaciones publicadas en el ",
                           "BOE durante el periodo de gobierno (%s a %s): %s; ",
                           "acumulado %s %% · IPC (variación anual de %s, INE ",
                           "76134): acumulado %s %%"),
                          regla, per$desde,
                              if (per$abierto) "hoy" else per$hasta,
                          paste(sprintf("%s %s %% (%s)", k$anio,
                                        .ps_fmt(k$revalorizacion_pct, 2),
                                        k$norma), collapse = "; "),
                          .ps_fmt(sub_ac), paste(mes, collapse = ", "),
                              .ps_fmt(ipc_ac))
        u <- paste0("https://www.boe.es/diario_boe/txt.php?id=",
                    k$boe_id[nrow(k)])
        out[[length(out) + 1]] <- data.frame(id = x$id,
                                             legislatura = x$legislatura,
                                             siglas = x$siglas, frase = x$frase,
                                             estado = estado, motivo = motivo,
            evidencia_url = u, evidencia_id = k$documento_id[nrow(k)],
                                             evidencia_titulo = sprintf(
                                                 paste0("%s: revalorización ",
                                                        "de las pensiones ",
                                                        "para %s (BOE)"),
                                                            k$norma[nrow(k)],
                                                            k$anio[nrow(k)]),
                evidencia_fecha = k$publicada[nrow(k)])
    }
    res <- do.call(rbind, out)
    if (seco || is.null(res)) return(invisible(res))
    .ps_escribir(con, res, "pensiones_ipc", regla)
    message("Pensiones (BOE e IPC): ", nrow(res), " promesas comprobadas")
    invisible(res)
}

#' Las tres reglas de series de una vez (empleo, SMI y pensiones)
#' @export
programas_comprobar_series <- function(con, seco = FALSE,
                                       hoy = format(Sys.Date())) {
    list(empleo = programas_comprobar_empleo(con, seco, hoy),
         smi = programas_comprobar_smi(con, seco, hoy),
         pensiones = programas_comprobar_pensiones(con, seco, hoy))
}
