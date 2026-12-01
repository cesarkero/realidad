# =============================================================================
# boe_altos_enlazar.R — Candidatos de 2026 sin cargo ni fuente enlazados con
# nombramientos y ceses de la sección II.A del BOE (regla:fuentes-boe-v1)
#
# Lanzador: procesos/30_analizar/boe_altos_enlazar.R.
# =============================================================================

.BAE_REGLA <- "regla:fuentes-boe-v1"
.BAE_CON <- c("de", "del", "la", "las", "los", "y", "i", "da", "do", "di", "e")
.BAE_OK <- paste0(
    "(*UCP)(?i)(Subdelegad|Delegad|Director(?:a)? General|",
    "Director(?:a)? del Gabinete|Secretari[oa]|Subsecretari|Embajador|",
    "Presidente|Presidenta|Consejer|Vocal|Director(?:a)? Insular|Ministr|",
    "Jefe? del Gabinete|Fiscal|Defensor|Alto Comisionado|Comisionad)"
)
.BAE_NO <- paste0(
    "(*UCP)(?i)(Universidad|Cuerpo|Magistrad|Profesor|Catedr|Polic|",
    "funcionari|Guardia Civil|Juzgado|Escala|Notari|Registrador|Judicatura|",
    "Tribunal)"
)
.BAE_RX <- paste0(
    "\\b(?:don|doña|dona)\\s+((?:[A-ZÁÉÍÓÚÑÜ][\\wáéíóúñü'-]*",
    "(?:\\s+(?:de|del|la|las|los|y|i|da|do|di)\\b)*\\s*){2,7})"
)

# `n()` del .py: minúsculas, sin marcas, y palabras de letras a-z
.bae_n <- function(s) {
    s <- stringi::stri_trans_nfd(stringi::stri_trans_tolower(s))
    s <- gsub("\\p{Mn}", "", s, perl = TRUE)
    s <- gsub("[^a-z ]", " ", s, perl = TRUE)
    lapply(strsplit(s, " ", fixed = TRUE), function(x) x[nzchar(x)])
}

#' Enlaza candidatos de 2026 con nombramientos y ceses del BOE II.A
#'
#' Sin red: lee los títulos ya archivados (`fuentes/PERFIL_MEDIATICO/
#' boe_2a.tsv`, sumarios con sha256 en `boe_sumario_dia`) y los candidatos
#' sin ficha con datos de `fuentes/FUENTES/diagnostico_vacias_2026.csv`.
#' Regla regla:fuentes-boe-v1 (sin verificar): nombre
#' completo idéntico (sin tildes) a «don/doña <nombre>» del título y cargo
#' político-administrativo (no universidad, cuerpo, magistratura, policía).
#' - estado «regla» (publicable): 4 palabras o más, o 3 y el territorio del
#'   título coincide con la provincia de la candidatura;
#' - estado «posible» (no se publica): el resto.
#'
#' Escribe `fuentes/FUENTES/boe_altos_enlaces.csv`. Con `cargar = TRUE`,
#' sustituye en `persona_fuente` las filas de la regla. Deshacer:
#' `DELETE FROM persona_fuente WHERE creado_por = 'regla:fuentes-boe-v1'`.
#' @param cargar escribir en la base
#' @param db base
#' @return invisible: data.frame de enlaces
#' @export
boe_altos_enlazar <- function(cargar = FALSE, db = "data/realidad.sqlite") {
    idx <- jsonlite::fromJSON("web/datos/candidatos_indice.json",
                              simplifyVector = FALSE)[["personas"]]
    prov <- list()
    for (p in idx) {
        pp <- if (.py_bool(p[["p"]])) p[["p"]] else ""
        prov[[p[["id"]]]] <- .bae_n(pp)[[1]]
    }
    dv <- .csv_leer("fuentes/FUENTES/diagnostico_vacias_2026.csv")
    dv <- dv[dv[["eurodiputado"]] == "0" &
                 dv[["estado"]] != "verdad_con_datos", ]
    k_dv <- vapply(.bae_n(dv[["nombre"]]), paste, "", collapse = " ")
    vac <- split(seq_len(nrow(dv)), factor(k_dv, levels = unique(k_dv)))
    lin <- readLines("fuentes/PERFIL_MEDIATICO/boe_2a.tsv",
                     encoding = "UTF-8", warn = FALSE)
    p <- stringi::stri_split_fixed(lin, "\t")
    p <- p[lengths(p) >= 6]
    sec <- vapply(p, `[`, "", 4)
    tit <- vapply(p, `[`, "", 5)
    ok <- sec %in% c("Nombramientos", "Ceses") &
        !grepl(.BAE_NO, tit, perl = TRUE) & grepl(.BAE_OK, tit, perl = TRUE)
    filas <- list()
    for (i in which(ok)) {
        m <- .rx_todas(.BAE_RX, tit[i])
        if (!length(m)) next
        tt <- NULL
        for (g in m[2, ]) {
            t <- .bae_n(g)[[1]]
            k <- paste(t, collapse = " ")
            if (length(t) < 3 || is.null(vac[[k]])) next
            if (is.null(tt)) tt <- unique(.bae_n(tit[i])[[1]])
            for (j in vac[[k]]) {
                cid <- dv[["id"]][j]
                pv <- prov[[cid]]
                terr <- sum(!t %in% .BAE_CON) >= 4 ||
                    (length(pv) > 0 && all(pv %in% tt | pv %in% .BAE_CON))
                pi <- p[[i]]
                filas[[length(filas) + 1L]] <- c(
                    cid, dv[["nombre"]][j], if (terr) "regla" else "posible",
                    pi[1], pi[2], pi[3], tit[i], pi[6]
                )
            }
        }
    }
    cab <- c("cand_id", "nombre", "estado", "boe", "fecha", "departamento",
             "titulo", "sumario")
    df <- as.data.frame(
        if (length(filas)) do.call(rbind, filas) else matrix("", 0, 8),
        stringsAsFactors = FALSE
    )
    names(df) <- cab
    est <- table(factor(df[["estado"]], levels = unique(df[["estado"]])))
    est <- est[order(-est)]
    cuenta <- paste0("'", names(est), "': ", est, collapse = ", ")
    message(nrow(df), " Counter({", cuenta, "}) ",
            length(unique(df[["cand_id"]][df[["estado"]] == "regla"])))
    .csv_escribir(df, "fuentes/FUENTES/boe_altos_enlaces.csv")
    if (cargar) .bae_cargar(df, db)
    invisible(df)
}

# Sustituye en persona_fuente las filas de la regla (como `--cargar`)
.bae_cargar <- function(df, db) {
    cw <- db_conectar(db)
    on.exit(DBI::dbDisconnect(cw))
    DBI::dbExecute(cw, "PRAGMA busy_timeout=300000")
    sh <- DBI::dbGetQuery(cw, "select fecha, sha256 from boe_sumario_dia")
    sh <- stats::setNames(sh[["sha256"]], sh[["fecha"]])
    hoy <- "2026-11-12"
    n <- 0L
    DBI::dbWithTransaction(cw, {
        DBI::dbExecute(cw, "DELETE FROM persona_fuente WHERE creado_por=?",
                       params = list(.BAE_REGLA))
        for (i in seq_len(nrow(df))) {
            r <- df[i, ]
            tl <- tolower(r[["titulo"]])
            verbo <- if (grepl("cese", tl, fixed = TRUE) ||
                             grepl("cesa", tl, fixed = TRUE)) {
                "Cese"
            } else {
                "Nombramiento"
            }
            cargo <- sub(paste0(
                "(*UCP)^.*?(?:por el que|por la que|por el que se|",
                "por la que se)\\s+"
            ), "", r[["titulo"]], perl = TRUE)
            cargo <- substr(cargo, 1, 200)
            s <- sh[r[["fecha"]]]
            n <- n + DBI::dbExecute(cw, paste0(
                "INSERT OR IGNORE INTO persona_fuente (persona_ref,nombre,",
                "tipo,url,origen,regla,estado,cargo,institucion,desde,hasta,",
                "captura,archivo,sha256,creado_por) VALUES ",
                "(?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)"
            ), params = list(
                r[["cand_id"]], r[["nombre"]], "boletin",
                paste0("https://www.boe.es/diario_boe/txt.php?id=", r[["boe"]]),
                paste0("boe:", r[["boe"]]), .BAE_REGLA, r[["estado"]],
                paste0(verbo, " (BOE): ", cargo),
                .py_title(r[["departamento"]]),
                r[["fecha"]], r[["fecha"]], hoy,
                paste0("fuentes/BOE/sumarios/", r[["sumario"]]),
                if (is.na(s)) "" else unname(s), .BAE_REGLA
            ))
        }
    })
    message(n, " filas")
    invisible(n)
}
