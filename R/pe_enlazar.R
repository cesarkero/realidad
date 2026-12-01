# =============================================================================
# pe_enlazar.R — Enlaza a los eurodiputados españoles con Wikidata, con su
# ente de la base y con los candidatos de 2026 (regla:fuentes-pe-v1)
#
# Lanzador: procesos/30_analizar/pe_enlazar.R.
# =============================================================================

.PE_REGLA <- "regla:fuentes-pe-v1"
.PE_CON <- c("i", "y", "e", "de", "del", "la", "las", "los", "da", "do",
             "dos", "das", "van", "von")
.PE_CUENTAS <- c("P856", "P2002", "P2003", "P2013", "P2397", "P7085")

# `norm()` del .py: sin apóstrofos, minúsculas, NFKD sin marcas y palabras
# de letras a-z separadas por un espacio (vectorizada)
.pe_norm <- function(t) {
    t[is.na(t)] <- ""
    t <- gsub("[’'`´]", "", t, perl = TRUE)
    t <- stringi::stri_trans_nfkd(stringi::stri_trans_tolower(t))
    # sin las marcas con clase de combinación (`unicodedata.combining()`)
    t <- stringi::stri_replace_all_regex(t, "\\P{ccc=0}", "")
    t <- gsub("[^a-z ]", " ", t, perl = TRUE)
    trimws(gsub(" +", " ", t))
}

# `normc()`: sin las partículas de .PE_CON
.pe_normc <- function(t) {
    vapply(strsplit(.pe_norm(t), " ", fixed = TRUE), function(x) {
        paste(x[nzchar(x) & !x %in% .PE_CON], collapse = " ")
    }, "")
}

# ¿Es `v` una subsecuencia ordenada de `c`?
.pe_subsec <- function(v, c) {
    j <- 1L
    for (x in v) {
        k <- match(x, c[seq_len(length(c) - j + 1L) + j - 1L])
        if (is.na(k)) return(FALSE)
        j <- j + k
    }
    TRUE
}

# `compara()` del .py: estado y motivo del enlace de una variante con un
# candidato, o NULL
.pe_compara <- function(vk, ck, ct, mismo_ente = FALSE) {
    vt <- strsplit(vk, " ", fixed = TRUE)[[1]]
    if (vk == ck) {
        e <- if (length(vt) >= 3 || mismo_ente) "regla" else "posible"
        return(c(e, "nombre idéntico"))
    }
    if (length(vt) >= 2 && .pe_subsec(vt, ct)) {
        extra <- length(ct) - length(vt)
        if (mismo_ente && extra <= 2) {
            return(c("regla", paste0(
                "misma persona ya enlazada con VERDAD (ente) y la variante ",
                "está dentro del nombre de la lista"
            )))
        }
        n <- length(vt)
        if (n >= 3 && extra <= 1 &&
                identical(vt[(n - 1):n], ct[(length(ct) - 1):length(ct)])) {
            return(c("regla", paste0(
                "la variante está dentro del nombre de la lista (nombre de ",
                "uso)"
            )))
        }
        if (extra <= 2 && vt[1] == ct[1]) {
            return(c("posible", "variante corta dentro del nombre de la lista"))
        }
        if (extra <= 2) {
            return(c("posible", paste0(
                "variante corta dentro del nombre de la lista (otra primera ",
                "palabra)"
            )))
        }
    }
    NULL
}

# Extracto de Wikidata de los eurodiputados por P1186 (wd_meps.json)
.pe_wd <- function(fw, mid) {
    if (file.exists(fw)) {
        return(jsonlite::fromJSON(fw, simplifyVector = FALSE))
    }
    W <- list()
    .jsonl_trozos("fuentes/WIKIDATA/extracto/personas.jsonl.gz", function(l) {
        for (linea in l[grepl("\"P1186\"", l, fixed = TRUE)]) {
            d <- jsonlite::parse_json(linea, bigint_as_char = TRUE)
            dc <- d[["declaraciones"]]
            v <- vapply(dc[["P1186"]], function(x) .wd_py_str(x[["v"]]), "")
            hit <- v[v %in% mid]
            if (!length(hit)) next
            vals <- function(p) {
                lapply(Filter(function(x) is.null(x[["q"]][["P582"]]),
                              dc[[p]]), function(x) x[["v"]])
            }
            r <- list(
                qid = d[["id"]], etiquetas = d[["etiquetas"]],
                alias = if (is.null(d[["alias"]])) list() else d[["alias"]],
                descripcion = if ("descripcion" %in% names(d)) {
                    d["descripcion"][[1]]
                } else {
                    ""
                }
            )
            if (is.null(r[["etiquetas"]])) {
                r[["etiquetas"]] <- stats::setNames(list(), character(0))
            }
            for (p in .PE_CUENTAS) r[[p]] <- vals(p)
            r["eswiki"] <- list(d[["enlaces"]][["eswiki"]])
            W[[hit[1]]] <<- r
        }
    })
    if (!length(W)) W <- stats::setNames(list(), character(0))
    .escribir_lineas(.py_json_ind(W, 0L), fw, eol = "")
    W
}

#' Enlaza a los eurodiputados españoles con Wikidata, la base y las listas
#'
#' Sin red. Lee `fuentes/PARLAMENTO_EUROPEO/meps_es.csv` (de `pe_meps()`) y
#' enlaza a cada eurodiputado con:
#' - su QID de Wikidata por P1186 (MEP ID) en el extracto local;
#' - su `ente` de la base (por QID o nombre normalizado; solo lectura);
#' - los candidatos de 2026 (`web/datos/candidatos.json`) por nombre.
#'
#' Salidas: `wd_meps.json` (se rehace solo si no existe),
#' `mep_enlaces.csv` (una fila por eurodiputado y persona, con regla y
#' estado) y `alias_propuestos.csv` (nombres de uso para `ente_alias`, a
#' revisar). Con `cargar = TRUE`, sustituye en `persona_fuente` las filas de
#' regla:fuentes-pe-v1 («regla» publicable, «posible» no).
#'
#' Reglas de nombre (palabras sin tildes; variantes = etiqueta del PE,
#' nombre del BOE de proclamación del mismo mep_id, etiqueta y alias de
#' Wikidata del QID por P1186):
#' - regla: variante idéntica al candidato con 3 palabras o más, o variante
#'   de 3 o más contenida en el candidato con a lo sumo 1 palabra de más;
#' - posible: idéntico con 2 palabras, o variante de 2 contenida.
#'
#' En el .py el orden de las variantes de un mismo nombre salía de un
#' conjunto (al azar en cada pasada): eso solo cambiaba qué variante se cita
#' en `motivo` y en `alias_propuestos.csv`. Aquí van por orden de punto de
#' código. Deshacer la carga: `DELETE FROM persona_fuente WHERE creado_por =
#' 'regla:fuentes-pe-v1'` y borrar las salidas.
#' @param cargar escribir en la base
#' @param raiz raíz del proyecto
#' @return invisible: data.frame de enlaces
#' @export
pe_enlazar <- function(cargar = FALSE, raiz = .raiz()) {
    owd <- setwd(raiz)
    on.exit(setwd(owd))
    D <- "fuentes/PARLAMENTO_EUROPEO/"
    meps <- .csv_leer(paste0(D, "meps_es.csv"))
    W <- .pe_wd(paste0(D, "wd_meps.json"), unique(meps[["mep_id"]]))
    message(length(W), " eurodiputados con QID por P1186 de ", nrow(meps))
    el <- .csv_leer(paste0(D, "electos.csv"))
    el <- el[nzchar(el[["mep_id"]]), ]
    boe <- split(el[["nombre"]], el[["mep_id"]])
    variantes <- function(i) {
        v <- c(meps[["nombre"]][i], boe[[meps[["mep_id"]][i]]])
        w <- W[[meps[["mep_id"]][i]]]
        if (!is.null(w)) {
            v <- c(v, unlist(w[["etiquetas"]]), unlist(w[["alias"]]))
        }
        v <- .orden_c(unique(v))
        k <- .pe_normc(v)
        ok <- nzchar(k)
        out <- stats::setNames(v[ok], k[ok])
        out[!duplicated(names(out), fromLast = TRUE)]
    }
    con <- db_conectar("data/realidad.sqlite",
        solo_lectura = TRUE)
    DBI::dbExecute(con, "PRAGMA busy_timeout=300000")
    en <- DBI::dbGetQuery(con, paste0(
        "SELECT id,nombre,wikidata_qid FROM ente WHERE tipo='persona'"
    ))
    ei <- DBI::dbGetQuery(con, paste0(
        "SELECT ente_id,valor FROM ente_identificador WHERE ",
        "sistema='wikidata'"
    ))
    DBI::dbDisconnect(con)
    ente_n <- split(en[["id"]], .pe_norm(en[["nombre"]]))
    qq <- !is.na(en[["wikidata_qid"]]) & nzchar(en[["wikidata_qid"]])
    ente_q <- split(c(en[["id"]][qq], ei[["ente_id"]]),
                    c(en[["wikidata_qid"]][qq], ei[["valor"]]))
    cand <- jsonlite::fromJSON("web/datos/candidatos.json",
                               simplifyVector = FALSE)[["personas"]]
    ck_all <- .pe_normc(vapply(cand, function(p) p[["nombre"]], ""))
    ct_all <- strsplit(ck_all, " ", fixed = TRUE)
    filas <- list()
    alias <- list()
    for (i in seq_len(nrow(meps))) {
        mid <- meps[["mep_id"]][i]
        vs <- variantes(i)
        w <- W[[mid]]
        qid <- if (is.null(w)) "" else w[["qid"]]
        ents <- if (qid %in% names(ente_q)) unique(ente_q[[qid]]) else NULL
        if (!length(ents)) ents <- unique(unlist(ente_n[names(vs)]))
        ents <- .orden_c(ents)
        ente <- if (length(ents) == 1) ents else ""
        hallados <- list()
        for (j in seq_along(cand)) {
            p <- cand[[j]]
            vid <- p[["verdad_id"]]
            mismo <- nzchar(ente) && !is.null(vid) && identical(vid, ente)
            mejor <- NULL
            for (h in seq_along(vs)) {
                r <- .pe_compara(names(vs)[h], ck_all[j], ct_all[[j]], mismo)
                if (!is.null(r) && (is.null(mejor) ||
                                        (r[1] == "regla" &&
                                             mejor[1] != "regla"))) {
                    mejor <- c(r, vs[[h]])
                }
            }
            if (!is.null(mejor)) hallados[[p[["id"]]]] <- list(p, mejor)
        }
        base <- list(mep_id = mid, nombre_pe = meps[["nombre"]][i], qid = qid,
                     ente_id = ente, n_entes = as.character(length(ents)))
        if (!length(hallados)) {
            filas[[length(filas) + 1L]] <- c(base, list(
                cand_id = "", nombre_cand = "", estado = "", regla = "",
                motivo = "no es candidato 2026"
            ))
        }
        n_regla <- sum(vapply(hallados, function(x) x[[2]][1] == "regla", TRUE))
        for (cid in names(hallados)) {
            p <- hallados[[cid]][[1]]
            mj <- hallados[[cid]][[2]]
            e <- mj[1]
            mot <- mj[2]
            if (n_regla > 1 && e == "regla") {
                e <- "posible"
                mot <- "varios candidatos de 2026 con ese nombre"
            }
            filas[[length(filas) + 1L]] <- c(base, list(
                cand_id = cid, nombre_cand = p[["nombre"]], estado = e,
                regla = .PE_REGLA, motivo = sprintf("%s (%s)", mot, mj[3])
            ))
        }
        if (nzchar(ente)) {
            for (h in seq_along(vs)) {
                nw <- lengths(strsplit(names(vs)[h], " ", fixed = TRUE))
                if (nzchar(vs[[h]]) && nw >= 2) {
                    alias[[length(alias) + 1L]] <- list(
                        ente_id = ente, mep_id = mid, alias = vs[[h]],
                        origen = "PE/BOE/Wikidata", autor = "asistente:claude",
                        estado = "sin verificar"
                    )
                }
            }
        }
    }
    a_df <- function(x, cab) {
        if (!length(x)) {
            return(stats::setNames(as.data.frame(matrix(
                character(0), 0, length(cab)
            )), cab))
        }
        as.data.frame(do.call(rbind, lapply(x, function(r) {
            as.data.frame(r, stringsAsFactors = FALSE)
        })), stringsAsFactors = FALSE)
    }
    df <- a_df(filas, names(filas[[1]]))
    .csv_escribir(df, paste0(D, "mep_enlaces.csv"))
    .csv_escribir(a_df(alias, c("ente_id", "mep_id", "alias", "origen",
                                "autor", "estado")),
                  paste0(D, "alias_propuestos.csv"))
    est <- ifelse(nzchar(df[["estado"]]), df[["estado"]], "-")
    t <- table(factor(est, levels = unique(est)))
    t <- t[order(-t)]
    ult <- df[!duplicated(df[["mep_id"]], fromLast = TRUE), ]
    message("Counter({", paste0("'", names(t), "': ", t, collapse = ", "),
            "}) con ente: ", sum(nzchar(ult[["ente_id"]])))
    if (cargar) .pen_cargar(df, meps, W, D)
    invisible(df)
}

# Sustituye en persona_fuente las filas de regla:fuentes-pe-v1
.pen_cargar <- function(df, meps, W, D) {
    cu <- .csv_leer(paste0(D, "meps_cuentas.csv"))
    hoy <- format(Sys.Date())
    cw <- db_conectar("data/realidad.sqlite")
    on.exit(DBI::dbDisconnect(cw))
    DBI::dbExecute(cw, "PRAGMA busy_timeout=300000")
    ins <- paste0(
        "INSERT OR IGNORE INTO persona_fuente (persona_ref,nombre,tipo,url,",
        "origen,regla,estado,cargo,institucion,desde,hasta,captura,archivo,",
        "sha256,creado_por) VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)"
    )
    vacio_na <- function(x) if (is.null(x) || !nzchar(x)) NA_character_ else x
    n <- 0L
    DBI::dbWithTransaction(cw, {
        DBI::dbExecute(cw, "DELETE FROM persona_fuente WHERE creado_por=?",
                       params = list(.PE_REGLA))
        for (i in which(nzchar(df[["cand_id"]]))) {
            f <- df[i, ]
            m <- meps[meps[["mep_id"]] == f[["mep_id"]], ][1, ]
            vistos <- character(0)
            put <- function(tipo, url, origen, cargo = NA_character_,
                            inst = NA_character_, desde = NULL, hasta = NULL,
                            arch = m[["archivo"]], sha = m[["sha256"]],
                            cap = hoy) {
                k <- paste(tipo, tolower(sub(
                    "/+$", "", sub("^https?://(www\\.)?", "", url, perl = TRUE)
                )), cargo, sep = "\001")
                if (k %in% vistos) return(invisible())
                vistos <<- c(vistos, k)
                DBI::dbExecute(cw, ins, params = list(
                    f[["cand_id"]], f[["nombre_cand"]], tipo, url, origen,
                    .PE_REGLA, f[["estado"]], cargo, inst, vacio_na(desde),
                    vacio_na(hasta), cap, arch, sha, .PE_REGLA
                ))
                n <<- n + 1L
            }
            gr <- m[["grupo"]]
            ms <- strsplit(m[["mandatos"]], " | ", fixed = TRUE)[[1]]
            ms <- lapply(ms[nzchar(ms)], function(x) {
                strsplit(paste0(x, "\001"), "..", fixed = TRUE)[[1]]
            })
            ms <- lapply(ms, function(x) sub("\001$", "", x))
            if (length(ms)) {
                fin <- ms[[length(ms)]][2]
                put("perfil_oficial", m[["ficha_url"]],
                    paste0("europarl:mep:", m[["mep_id"]]),
                    paste0("Eurodiputado/a", if (nzchar(gr) && !nzchar(fin)) {
                        paste0(" (", gr, ")")
                    } else {
                        ""
                    }), "Parlamento Europeo", ms[[1]][1], fin)
            }
            for (j in which(cu[["mep_id"]] == m[["mep_id"]])) {
                if (cu[["tipo"]][j] %in% c("x", "instagram", "facebook",
                                           "youtube", "tiktok", "web")) {
                    put(cu[["tipo"]][j], cu[["url"]][j],
                        paste0("europarl:mep:", m[["mep_id"]], ":cuenta"))
                }
            }
            w <- W[[m[["mep_id"]]]]
            if (!is.null(w)) {
                ar <- "fuentes/WIKIDATA/extracto/personas.jsonl.gz"
                cv <- "volcado 2026-10-26"
                put("wikidata", paste0("https://www.wikidata.org/wiki/",
                                       w[["qid"]]),
                    paste0("wikidata:", w[["qid"]], ":P1186"), arch = ar,
                    sha = "", cap = cv)
                bases <- list(
                    c("P856", "web", ""), c("P2002", "x", "https://x.com/"),
                    c("P2003", "instagram", "https://www.instagram.com/"),
                    c("P2013", "facebook", "https://www.facebook.com/"),
                    c("P2397", "youtube", "https://www.youtube.com/channel/"),
                    c("P7085", "tiktok", "https://www.tiktok.com/@")
                )
                for (b in bases) {
                    for (v in w[[b[1]]]) {
                        u <- paste0(b[3], v)
                        if (startsWith(u, "http")) {
                            put(b[2], u, paste0("wikidata:", w[["qid"]], ":",
                                                b[1]),
                                arch = ar, sha = "", cap = cv)
                        }
                    }
                }
            }
        }
    })
    r <- DBI::dbGetQuery(cw, paste0(
        "select estado,tipo,count(*),count(distinct persona_ref) from ",
        "persona_fuente where creado_por=? group by 1,2"
    ), params = list(.PE_REGLA))
    message(n, " filas en persona_fuente")
    print(r)
    invisible(n)
}
