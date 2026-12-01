# =============================================================================
# fuentes_cobertura.R — Cobertura de datos y fichas vacías de los candidatos
# de las listas de 2026 (solo lectura, sin red)
#
# Lanzadores: procesos/30_analizar/fuentes_cobertura.R y
# procesos/30_analizar/fuentes_diagnostico_vacias.R.
# =============================================================================

# Ficha de HACEN (web/datos/p/<id>.json) o NULL
.fc_ficha <- function(w, id) {
    f <- file.path(w, "p", paste0(id, ".json"))
    if (file.exists(f)) jsonlite::fromJSON(f, simplifyVector = FALSE) else NULL
}

#' Fichas vacías de las listas de 2026
#'
#' Lee `web/datos/candidatos.json` y `web/datos/p/*.json`. Vacía = sin ficha
#' de HACEN y sin fuente, cargo, Wikidata ni candidatura previa por regla;
#' «casi vacía» = ficha de HACEN sin trayectoria, cargos, intervenciones,
#' Wikidata ni enlaces. Con cargo = cargo localizado (sitios, electos, PE),
#' eurodiputado o ficha de HACEN con cargos. Escribe
#' `fuentes/FUENTES/diagnostico_vacias_2026.csv` (como el .py).
#' @param raiz raíz del proyecto
#' @return invisible: data.frame escrito
#' @export
fuentes_diagnostico_vacias <- function(raiz = .raiz()) {
    owd <- setwd(raiz)
    on.exit(setwd(owd))
    d <- jsonlite::fromJSON("web/datos/candidatos.json",
                            simplifyVector = FALSE)[["personas"]]
    n <- length(d)
    out <- data.frame(id = character(n), nombre = character(n),
                      camara = character(n), estado = character(n),
                      cargo = integer(n), eurodiputado = integer(n),
                      fuente = integer(n), wikidata = integer(n),
                      repite = integer(n), stringsAsFactors = FALSE)
    cl <- character(n)
    for (i in seq_len(n)) {
        p <- d[[i]]
        cam <- p[["candidaturas"]][[1]][["camara"]]
        v <- p[["verdad_id"]]
        cargo <- .py_bool(p[["cargos"]])
        fuente <- .py_bool(p[["fuentes"]])
        wd <- .py_bool(p[["wikidata"]])
        eurodip <- any(vapply(p[["cargos"]], function(c) {
            grepl("Parlamento Europeo",
                  if (is.null(c[["institucion"]])) "" else c[["institucion"]],
                  fixed = TRUE)
        }, TRUE))
        if (.py_bool(v)) {
            j <- .fc_ficha("web/datos", v)
            cargo <- cargo || .py_bool(j[["cargos"]])
            ks <- c("trayectoria", "cargos", "intervenciones", "wikidata",
                    "enlaces")
            datos <- any(vapply(ks, function(k) .py_bool(j[[k]]), TRUE))
            estado <- if (datos) "verdad_con_datos" else "verdad_casi_vacia"
        } else {
            estado <- if (fuente || cargo || wd) {
                "sin_ficha_con_algo"
            } else if (.py_bool(p[["repite"]])) {
                "sin_ficha_repite"
            } else {
                "sin_ficha_nada"
            }
        }
        cl[i] <- sprintf("('%s', '%s', '%s')", cam, estado,
                         if (cargo) "con_cargo" else "sin_cargo")
        out[i, ] <- list(p[["id"]], p[["nombre"]], cam, estado,
                         as.integer(cargo),
                         as.integer(eurodip), as.integer(fuente),
                         as.integer(wd), as.integer(.py_bool(p[["repite"]])))
    }
    .csv_escribir(out, "fuentes/FUENTES/diagnostico_vacias_2026.csv")
    tot <- table(factor(out[["estado"]], levels = unique(out[["estado"]])))
    cat("{", paste0("'", names(tot), "': ", tot, collapse = ", "), "}\n",
        sep = "")
    cat("eurodiputados: ", sum(out[["eurodiputado"]]), "\n", sep = "")
    k <- table(cl)
    for (x in .orden_c(names(k))) cat(x, " ", k[[x]], "\n", sep = "")
    invisible(out)
}

#' Cobertura de datos de los integrantes de las listas de 2026
#'
#' Imprime tablas por posición, partido y cámara y escribe
#' `fuentes/FUENTES/cobertura_2026.csv` (como el .py: lógicos como
#' «True»/«False»).
#' @param raiz raíz del proyecto
#' @return invisible: data.frame escrito
#' @export
fuentes_cobertura <- function(raiz = .raiz()) {
    w <- file.path(raiz, "web", "datos")
    l <- jsonlite::fromJSON(file.path(w, "listas", "2026.json"),
                            simplifyVector = FALSE)
    cp <- jsonlite::fromJSON(file.path(w, "candidatos.json"),
                             simplifyVector = FALSE)[["personas"]]
    C <- list()
    for (p in cp) C[[p[["nombre_norm"]]]] <- p
    nn <- function(s) {
        s <- stringi::stri_trans_nfkd(stringi::stri_trans_tolower(s))
        s <- gsub("[^\001-\177]", "", s, perl = TRUE)
        trimws(gsub("[^a-z0-9]+", " ", s, perl = TRUE))
    }
    cache <- new.env()
    ficha <- function(i) {
        if (!exists(i, cache, inherits = FALSE)) {
            assign(i, list(.fc_ficha(w, i)), cache)
        }
        get(i, cache)[[1]]
    }
    cols <- c("ficha", "bio", "formacion", "wd_verdad", "enlaces", "cargos",
              "repite", "wd_regla", "fuente_propia", "alguna")
    rows <- list()
    for (pv in l[["provincias"]]) {
        esc <- if (.py_bool(pv[["escanos"]])) pv[["escanos"]] else 0
        for (cam in c("congreso", "senado")) {
            for (c in pv[[cam]]) {
                for (tk in list(c("titular", "t"), c("suplente", "u"))) {
                    for (t in c[[tk[2]]]) {
                        p <- C[[nn(t[["n"]])]]
                        vid <- if (is.null(p)) NULL else p[["verdad_id"]]
                        f <- if (.py_bool(vid)) ficha(vid) else NULL
                        ti <- tk[1] == "titular"
                        sal <- (cam == "congreso" && ti && t[["o"]] <= esc) ||
                            (cam == "senado" && ti && t[["o"]] <= 3)
                        hay <- !is.null(f)
                        pb <- function(k) !is.null(p) && .py_bool(p[[k]])
                        fb <- function(k) hay && .py_bool(f[[k]])
                        partido <- if (.py_bool(c[["f"]])) {
                            c[["f"]]
                        } else {
                            c[["s"]]
                        }
                        rows[[length(rows) + 1L]] <- list(
                            partido = if (is.null(partido)) "" else partido,
                            camara = cam, tipo = tk[1], orden = t[["o"]],
                            pos = if (t[["o"]] == 1 && ti) {
                                "cabeza"
                            } else if (sal) {
                                "salida"
                            } else {
                                "otro"
                            },
                            ficha = hay, bio = fb("trayectoria"),
                            formacion = fb("estudios"),
                            wd_verdad = fb("wikidata"),
                            enlaces = fb("enlaces"), cargos = fb("cargos"),
                            repite = pb("repite"), wd_regla = pb("wikidata"),
                            fuente_propia = pb("fuentes"),
                            alguna = hay || pb("repite") || pb("wikidata") ||
                                pb("fuentes")
                        )
                    }
                }
            }
        }
    }
    df <- as.data.frame(do.call(rbind, lapply(rows, as.data.frame,
                                              stringsAsFactors = FALSE)),
                        stringsAsFactors = FALSE)
    tab <- function(clave, d) {
        g <- factor(clave, levels = unique(clave))
        out <- lapply(levels(g), function(k) {
            s <- d[g == k, , drop = FALSE]
            c(k, nrow(s), vapply(cols, function(x) sum(s[[x]]), 0))
        })
        n <- vapply(out, function(x) as.numeric(x[2]), 0)
        out[order(-n)]
    }
    show <- function(t, titulo) {
        cat("\n## ", titulo, "\n", sep = "")
        cat("| grupo | n | ", paste(cols, collapse = " | "), " |\n", sep = "")
        for (r in t) cat("| ", paste(r, collapse = " | "), " |\n", sep = "")
    }
    cat(nrow(df), "puestos\n")
    show(tab(rep("todos", nrow(df)), df), "total")
    show(tab(df[["pos"]], df), "por posición")
    sel <- df[df[["pos"]] != "otro", ]
    show(utils::head(tab(sel[["partido"]], sel), 14),
         "cabezas+salida por partido (top 14)")
    show(utils::head(tab(df[["partido"]], df), 14),
         "todos por partido (top 14)")
    show(tab(sprintf("('%s', '%s')", df[["camara"]], df[["tipo"]]), df),
         "cámara/tipo")
    sal <- df
    for (x in cols) sal[[x]] <- ifelse(sal[[x]], "True", "False")
    .csv_escribir(sal, file.path(raiz, "fuentes", "FUENTES",
                                 "cobertura_2026.csv"))
    invisible(df)
}
