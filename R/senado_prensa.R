# senado_prensa.R — Senadores electos provisionales del 29-N
# (regla:senado-prensa-v1, asistente:claude, sin verificar).
# Una sola fuente (RTVE, resultados-elecciones.rtve.es), comprobada contra las
# candidaturas proclamadas del BOE; los pasos están en
# procesos/30_analizar/senado_rtve_{bajar,leer,comprobar,marcar}.R y el
# resultado en modelo/listas/senado_2026_prensa.csv. Aquí solo se lee ese CSV
# (209 escaños: LO 2/2026, BOE-A-2026-14329, da a Formentera senador propio)
# para el JSON de resultados y para marcar las listas (e = 3).

.SP_CSV <- "modelo/listas/senado_2026_prensa.csv"
.SP_ROTULO <- paste("provisional, una sola fuente (RTVE), comprobada contra",
    "las candidaturas del BOE")

.senado_prensa_leer <- function() {
    if (!file.exists(.SP_CSV)) return(NULL)
    utils::read.csv(.SP_CSV, stringsAsFactors = FALSE)
}

# Bloque `senado` de la convocatoria en resultados.json
.senado_prensa_bloque <- function() {
    r <- .senado_prensa_leer()
    if (is.null(r)) return(NULL)
    grupo <- ifelse(grepl("PSOE|PSC|SDP|PSIB", r$partido_rtve), "PSOE y coaliciones",
        ifelse(grepl("ERC|BILDU", r$partido_rtve), "ERC-EH Bildu",
        r$partido_rtve))
    por <- sort(table(grupo), decreasing = TRUE)
    circ <- lapply(split(seq_len(nrow(r)), r$circunscripcion), function(i)
        list(circunscripcion = r$circunscripcion[i[1]],
            provincia = r$provincia[i[1]], escanos = r$escanos[i[1]],
            electos = lapply(i, function(j) list(n = r$nombre_alta[j],
                partido = r$partido_rtve[j], votos = r$votos[j],
                puesto = r$puesto[j], h = r$h[j], f = r$con_ficha[j],
                ajustado = r$ajustado[j]))))
    list(regla = "regla:senado-prensa-v1 (asistente:claude, sin verificar)",
        rotulo = .SP_ROTULO, fuente = "RTVE",
        url = "https://resultados-elecciones.rtve.es/generales/2026/senado",
        electos = nrow(r), por_grupo = as.list(por),
        norma = paste("LOREG art. 165.2 (Ley Org\u00e1nica 2/2026, de 30 de",
            "junio, BOE-A-2026-14329): Ibiza y Formentera eligen un senador",
            "cada una; 209 escaños electos"),
        designados = paste("Los senadores designados por los parlamentos",
            "autonómicos no salen de esta elección y no se incluyen"),
        circunscripciones = unname(circ))
}

# Marca e = 3 (electo/a provisional) a los titulares del Senado de 2026 en
# web/datos/listas/2026.json (idempotente; lo llama listas_exportar())
senado_prensa_listas <- function(web = "web") {
    r <- .senado_prensa_leer()
    f <- file.path(web, "datos", "listas", "2026.json")
    if (is.null(r) || !file.exists(f)) return(invisible(0L))
    L <- jsonlite::read_json(f, simplifyVector = FALSE)
    n <- 0L
    for (i in seq_along(L$provincias)) {
        p <- L$provincias[[i]]
        z <- r[r$provincia == p$p, ]
        for (j in seq_along(p$senado)) for (k in seq_along(p$senado[[j]]$t)) {
            t <- p$senado[[j]]$t[[k]]
            if (!is.null(t[["e"]])) next  # ya tiene marca de otra regla
            if (any(z$o == t$o & z$nombre == t$n)) {
                L$provincias[[i]]$senado[[j]]$t[[k]]$e <- 3L
                L$provincias[[i]]$senado[[j]]$t[[k]]$pr <-
                    "senado-prensa-v1"
                n <- n + 1L
            }
        }
    }
    L$senado_prensa <- list(regla = "regla:senado-prensa-v1",
        rotulo = .SP_ROTULO, marcados = n)
    jsonlite::write_json(L, f, auto_unbox = TRUE, null = "null", digits = NA,
        na = "null")
    invisible(n)
}
