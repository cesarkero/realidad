# relativo_cantidad.R — cantidades no monetarias en relativo (regla:relativo-v1)
# «100.000 viviendas», «7.000 plazas menos», «65.000
# docentes»: sin dinero no hay euros constantes, pero sí denominadores: por
# 1.000 habitantes, por 1.000 personas en edad escolar (plazas y docentes) y, en
# vivienda, frente a las terminadas en un año y al déficit acumulado estimado
# por el Banco de España (cantidades_ref.csv, del informe archivado). Es
# contexto sin veredicto, como el nivel 1 de relativo_lote(); se guarda en
# data/relativo/contrastes.jsonl con id ctxc_<afirmación>. Solo frases con una
# única cantidad y sin importe en euros (esas ya las cubre relativo_lote).

.rc_csv <- function(f) utils::read.csv(file.path(.raiz(), "modelo/contraste",
    f), encoding = "UTF-8", stringsAsFactors = FALSE)

#' Cantidad (número y sustantivo de modelo/contraste/cantidades.csv) de una
#' frase, o NULL
#' @export
relativo_cantidad_extraer <- function(texto) {
    t <- tolower(texto)
    C <- .rc_csv("cantidades.csv")
    if (grepl("euros|€|\\d ?%|por ciento|millones de d[oó]lares", t,
        perl = TRUE) || grepl("\\?", t)) return(NULL)
    m <- gregexpr(
        paste0("(medio ",
            "mill[oó]n|(un|dos|tres|cuatro|cinco)\\s+mill(?:[oó]n|ones)|\\d{1,",
            "3}(?:\\.\\d{3})+|\\d+(?:,\\d+)?\\s*(?:millones|mill[oó]n|mil)\\b|",
            "\\d+)\\s+(?:de\\s+)?(?:nuevas\\s+|m[aá]s\\s+de\\s+)?"), t,
                perl = TRUE)[[1]]
    if (m[1] < 0) return(NULL)
    res <- list()
    for (k in seq_along(m)) { cola <- substr(t, m[k], m[k] +
        attr(m, "match.length")[k] + 45)
    num <- sub("\\s.*$", "", sub("^(medio mill[oó]n).*", "\\1", cola))
    txt <- regmatches(cola,
        regexpr(
            paste0("^(medio ",
                "mill[oó]n|(un|dos|tres|cuatro|cinco)\\s+mill(?:[oó]n|ones)|",
                "\\d{1,3}(?:\\.\\d{3})+|\\d+(?:,\\d+)?\\s*(?:millones|",
                "mill[oó]n|mil)\\b|\\d+)"), cola, perl = TRUE))
    j <- which(vapply(C$patron,
        function(p) grepl(
            paste0(
                paste0("^(medio ",
                    "mill[oó]n|(un|dos|tres|cuatro|cinco)\\s+mill(?:[oó]n|",
                    "ones)|\\d{1,3}(?:\\.\\d{3})+|\\d+(?:,",
                    "\\d+)?\\s*(?:millones|mill[oó]n|mil)\\b|",
                    "\\d+)\\s+(?:de\\s+)?(?:nuevas\\s+|m[aá]s\\s+de\\s+)?("), p,
                        ")"), cola, perl = TRUE), TRUE))[1]
    if (is.na(j) || !length(txt)) next
    v <- if (grepl("^medio", txt)) 5e5 else if (
        grepl("^un mill|^dos mill|^tres mill|^cuatro mill|^cinco mill",
            txt)) c(un = 1, dos = 2, tres = 3, cuatro = 4,
        cinco = 5)[[sub("\\s.*$", "", txt)]] * 1e6
    else if (grepl("mil$|millones$|mill[oó]n$", txt)) as.numeric(sub(",",
        ".", sub("\\s.*$", "", txt))) * (if (grepl("mill",
        txt)) 1e6 else 1e3) else as.numeric(gsub("\\.", "", txt))
    if (is.finite(v) && v >= 500 &&
        !(v >= 1990 && v <= 2040 && !grepl("\\.", txt))) res[[length(res) +
        1]] <- list(valor = v, texto = txt, clave = C$clave[j],
        etiqueta = C$etiqueta[j])
    }
    # una sola cantidad: si no, no se sabe cuál es
    if (length(res) != 1) return(NULL)
    res[[1]]
}

#' Contexto relativo de las cantidades no monetarias pendientes (escribe en
#' contrastes.jsonl; no toca `afirmacion`)
#' @param seco no escribe. @return data.frame id, linea
#' @export
relativo_cantidad <- function(con, seco = FALSE) {
    DBI::dbExecute(con, "PRAGMA busy_timeout=300000")
    a <- DBI::dbGetQuery(con,
        paste0(
            "SELECT a.id, a.literal, a.origen_id, a.t_inicio, ",
            "substr(COALESCE(p.publicado_en,
                    a.fecha_dicho, a.creado_en), 1, 10) AS emision, ",
            "p.titulo
        FROM afirmacion a LEFT JOIN transcripcion tr ON tr.id = ",
            "substr(a.origen_id, 1, instr(a.origen_id, '#') - 1) LEFT JOIN ",
            "pieza ",
            "p ON p.fuente_id = tr.fuente_id
        WHERE a.tipo = 'dato' AND a.estado IN ('pendiente', 'no_comprobable') ",
            "AND a.origen_tipo != 'comentario_yt'"))
    a <- a[!duplicated(a$id), ]
    q <- lapply(a$literal, relativo_cantidad_extraer)
    ok <- !vapply(q, is.null, TRUE)
    a <- a[ok, ]
    q <- q[ok]
    if (!nrow(a)) return(NULL)
    C <- .rc_csv("cantidades.csv")
    R <- .rc_csv("cantidades_ref.csv")
    den <- relativo_denominadores(con, "Nacional", necesidad = TRUE)
    docs <- attr(den, "docs")
    f1 <- function(x, d = 1) format(round(x, d), decimal.mark = ",",
        big.mark = ".", nsmall = d, trim = TRUE)
    fn <- function(x) format(round(x), big.mark = ".", decimal.mark = ",",
        trim = TRUE, scientific = FALSE)
    ultimo <- function(col) { k <- which(!is.na(den[[col]]))
        list(v = den[[col]][max(k)], y = den$anyo[max(k)]) }
    nuevos <- list()
    out <- list()
    for (i in seq_len(nrow(a))) {
        x <- q[[i]]
        c1 <- C[C$clave == x$clave, ]
        ds <- strsplit(c1$denominadores, ";")[[1]]
        partes <- character(0)
        lim <- character(0)
        fu <- list()
        rel <- list(cantidad = x$valor)
        if ("hab" %in% ds) { h <- ultimo("habitantes")
            partes <- c(partes,
                sprintf("%s por 1.000 hab.",
                    f1(1000 * x$valor / h$v,
                        if (x$valor / h$v * 1000 < 0.1) 3 else if (x$valor /
                            h$v * 1000 < 10) 2 else 1)))
            rel$por_1000_habitantes <- 1000 * x$valor / h$v
            fu[[length(fu) + 1]] <- docs[["pob"]]
            lim <- c(lim, sprintf("habitantes de %d (INE, ECP)", h$y)) }
        if ("pob_3_16" %in% ds) { h <- ultimo("pob_3_16")
            partes <- c(partes,
                sprintf("%s por 1.000 personas de 3 a 16 años",
                    f1(1000 * x$valor / h$v, 1)))
            rel$por_1000_edad_escolar <- 1000 * x$valor / h$v
            fu[[length(fu) + 1]] <- docs[["edad"]]
            lim <- c(lim,
                sprintf(
                    paste0("población de 3 a 16 años de %d (INE, ECP) como ",
                        "proxy del alumnado"), h$y)) }
        if ("terminadas" %in% ds) { r <- R[R$clave == "terminadas", ]
            partes <- c(partes,
                sprintf("%s veces las viviendas terminadas en %s (%s)",
                    f1(x$valor / r$valor, if (x$valor / r$valor < 1) 2 else 1),
                    r$periodo, fn(r$valor)))
            rel$veces_terminadas <- x$valor / r$valor
            fu[[length(fu) + 1]] <- r$documento }
        if ("deficit" %in% ds) { r <- R[R$clave == "deficit", ]
            partes <- c(partes,
                sprintf("%s %% del déficit acumulado estimado (%s, %s)",
                    f1(100 * x$valor / r$valor,
                        if (x$valor / r$valor < 0.01) 2 else 1), fn(r$valor),
                    r$periodo))
            rel$pct_deficit_estimado <- 100 * x$valor / r$valor
            lim <- c(lim, r$texto) }
        if (!length(partes)) next
        linea <- sprintf("%s %s ≈ %s", fn(x$valor), x$etiqueta,
            paste(partes, collapse = " · "))
        fuentes <- DBI::dbGetQuery(con,
            sprintf(
                paste0("SELECT d.id, d.titulo, d.url, f.sha256 FROM ",
                    "acervo_documento d JOIN fuente f ON f.id = d.fuente_id ",
                    "WHERE d.id IN (%s)"),
                .lista_sql(unique(unlist(fu)))))
        reg <- list(id = paste0("ctxc_", a$id[i]), afirmacion_id = a$id[i],
            tipo = "contexto", nivel = 1L, estado = "contexto",
            literal = a$literal[i],
            origen = sprintf("%s@%d (%s, %s)", sub("#.*$", "", a$origen_id[i]),
                as.integer(floor(a$t_inicio[i])),
                substr(if (is.na(a$titulo[i])) "" else a$titulo[i], 1, 80),
                a$emision[i]),
            regla_abs = "cantidad", ambito = x$clave, territorio = "España",
            autor = "regla:relativo-v1", verificado_por = NA,
            generado = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
            version = "relativo-v1.3-2026-11-20", linea = linea,
            cantidad = list(valor = x$valor, texto = x$texto,
                nombre = x$etiqueta), relativo = rel,
            metodo = paste0("Población (INE, ECP) y, en vivienda, cifras del ",
                "Banco de España · sin veredicto: es contexto"),
            limites = as.list(c("cantidad tal como se dijo: no se comprueba",
                lim)), fuentes = lapply(seq_len(nrow(fuentes)),
                function(k) as.list(fuentes[k, ])))
        nuevos[[length(nuevos) + 1]] <- reg
        out[[length(out) + 1]] <- data.frame(id = a$id[i], linea = linea)
    }
    if (!seco && length(nuevos)) .rel_guardar(nuevos)
    if (length(out)) do.call(rbind, out) else NULL
}
