# =============================================================================
# perfil_mediatico_wikidata.R — Personas de los medios en el extracto local
# de Wikidata
#
# Lo lee R/activos.R.
# =============================================================================

.PMW_OCUP <- c(
    Q1930187 = "periodista", Q947873 = "presentador de televisión",
    Q13590141 = "presentador", Q270389 = "presentador de noticias",
    Q2722764 = "locutor de radio", Q1086863 = "columnista",
    Q3330547 = "cronista", Q1155838 = "corresponsal",
    Q18190897 = "corresponsal extranjero", Q42909 = "reportero",
    Q5780518 = "comunicador", Q1642960 = "comentarista",
    Q15958642 = "analista político", Q17351648 = "editor de periódico",
    Q21234364 = "director de radio", Q5394545 = "periodista freelance",
    Q17125263 = "youtuber", Q2906862 = "influencer"
)

# `limpio()` del .py: sin tabuladores, saltos, «|» ni «~»
.pmw_limpio <- function(s) {
    if (is.null(s)) s <- ""
    s <- gsub("[\t\n]", " ", s)
    s <- gsub("|", "/", s, fixed = TRUE)
    gsub("~", "-", s, fixed = TRUE)
}

# Declaraciones con valor de texto de una propiedad
.pmw_vals <- function(dc, p) Filter(function(s) is.character(s[["v"]]), dc[[p]])

# Primera fecha (AAAA-MM-DD) de una propiedad como P569/P570
.pmw_fecha <- function(ss) {
    for (s in ss) {
        if (substr(s[["v"]], 1, 1) %in% c("+", "-", "")) {
            return(substr(s[["v"]], 2, 11))
        }
    }
    ""
}

#' Personas de los medios en el extracto local de Wikidata
#'
#' Censo de perfiles mediáticos de METAPOLÍTICA (Activos). Lee el extracto
#' local del volcado (sin SPARQL ni API) y escribe las personas que cumplen
#' una de:
#' - ocupación (P106) de medios (`.PMW_OCUP`) y nacionalidad española (P27
#'   = Q29);
#' - empleador (P108) o «miembro de» (P463) un medio español: elemento de
#'   las clases de medios del extracto con P17/P495 España, o QID de un
#'   medio de la base (lista de entrada).
#'
#' Fuera quien murió antes del 2000 (P570). Solo copia datos: el cruce con
#' lo demás lo hacen reglas públicas en R/activos.R
#' (regla:perfil-mediatico-v1). Para ir más deprisa que el .py, solo lee
#' el JSON de las líneas que pueden cumplir algo (las que nombran P108,
#' P463 o una ocupación de la lista; las entidades «medio» que nombran Q29
#' y las que hacen falta por su etiqueta): el resultado es el mismo.
#'
#' Salida (`salida/`): `personas_medios.tsv` (qid, etiqueta, alias,
#' descripcion, sitelinks, nacimiento, muerte, espana, ocupaciones, medios
#' «QID~etiqueta~desde~hasta» de P108/P463 a medios, x, bluesky, youtube,
#' partidos y cargos con el mismo formato) y `manifiesto.json`.
#' @param extracto carpeta del extracto
#' @param medios_base archivo con un QID de medio de la base por línea
#' @param salida carpeta de salida
#' @return invisible: número de personas
#' @export
perfil_mediatico_wikidata <- function(extracto = "fuentes/WIKIDATA/extracto",
                                      medios_base, salida) {
    dir.create(salida, showWarnings = FALSE, recursive = TRUE)
    cw <- readLines(file.path(.raiz(), "modelo/medios/clases_wikidata.csv"),
                    encoding = "UTF-8", warn = FALSE)[-1]
    cw <- cw[nzchar(cw) & !startsWith(cw, "partido,")]
    clases <- vapply(strsplit(cw, ",", fixed = TRUE), `[`, "", 2)
    mb <- trimws(readLines(medios_base, encoding = "UTF-8", warn = FALSE))
    mb <- unique(mb[nzchar(mb)])
    medios <- mb
    f_ent <- file.path(extracto, "entidades.jsonl.gz")
    # 1. medios españoles: clases de medios con país España, y los de la base
    .jsonl_trozos(f_ent, function(l) {
        l <- l[grepl("\"medio\"", l, fixed = TRUE) &
                   grepl("\"Q29\"", l, fixed = TRUE)]
        for (linea in l) {
            d <- jsonlite::parse_json(linea, bigint_as_char = TRUE)
            if (!"medio" %in% unlist(d[["motivos"]])) next
            dc <- d[["declaraciones"]]
            pais <- unlist(lapply(c(dc[["P17"]], dc[["P495"]]),
                                  function(s) s[["v"]]))
            p31 <- unlist(lapply(dc[["P31"]], function(s) s[["v"]]))
            if ("Q29" %in% pais && any(p31 %in% clases)) {
                medios <<- c(medios, d[["id"]])
            }
        }
    })
    medios <- unique(medios)
    # 2. personas
    marcas <- c("\"P108\"", "\"P463\"", paste0("\"", names(.PMW_OCUP), "\""))
    pers <- list()
    .jsonl_trozos(file.path(extracto, "personas.jsonl.gz"), function(l) {
        ok <- logical(length(l))
        for (m in marcas) ok <- ok | grepl(m, l, fixed = TRUE)
        for (linea in l[ok]) {
            d <- jsonlite::parse_json(linea, bigint_as_char = TRUE)
            dc <- d[["declaraciones"]]
            p106 <- vapply(.pmw_vals(dc, "P106"), function(s) s[["v"]], "")
            ocup <- unname(.PMW_OCUP[p106[p106 %in% names(.PMW_OCUP)]])
            espana <- "Q29" %in% vapply(.pmw_vals(dc, "P27"), function(s) {
                s[["v"]]
            }, "")
            emp <- Filter(function(s) s[["v"]] %in% medios,
                          c(.pmw_vals(dc, "P108"), .pmw_vals(dc, "P463")))
            if (!((length(ocup) && espana) || length(emp))) next
            muerte <- .pmw_fecha(.pmw_vals(dc, "P570"))
            if (nzchar(muerte) && substr(muerte, 1, 4) < "2000") next
            pers[[length(pers) + 1L]] <<- list(
                d = d, ocup = unique(ocup), espana = espana, emp = emp,
                muerte = muerte, nac = .pmw_fecha(.pmw_vals(dc, "P569"))
            )
        }
    })
    # etiquetas que hacen falta (medios, partidos y cargos de esas personas)
    dc_de <- function(x) x[["d"]][["declaraciones"]]
    quiero_et <- unique(unlist(lapply(pers, function(x) {
        vapply(c(x[["emp"]], .pmw_vals(dc_de(x), "P102"),
                 .pmw_vals(dc_de(x), "P39")), function(s) s[["v"]], "")
    })))
    ids <- list()
    ets <- list()
    .jsonl_trozos(f_ent, function(l) {
        l <- l[.wd_qid_linea(l) %in% quiero_et]
        d <- lapply(l, jsonlite::parse_json, bigint_as_char = TRUE)
        ids[[length(ids) + 1L]] <<- vapply(d, function(x) x[["id"]], "")
        ets[[length(ets) + 1L]] <<- vapply(d, function(x) {
            .wd_etiqueta(x[["etiquetas"]])
        }, "")
    })
    # como un dict de Python: si un id se repite, vale el último
    etiqueta <- stats::setNames(unlist(ets), unlist(ids))
    etiqueta <- etiqueta[!duplicated(names(etiqueta), fromLast = TRUE)]
    et <- function(v) if (is.na(etiqueta[v])) "" else etiqueta[[v]]
    ref <- function(ss) {
        paste(vapply(ss, function(s) {
            paste(s[["v"]], .pmw_limpio(et(s[["v"]])),
                  .wd_fecha10(s[["q"]], "P580"),
                  .wd_fecha10(s[["q"]], "P582"), sep = "~")
        }, ""), collapse = "|")
    }
    txt <- function(dc, p) {
        paste(vapply(.pmw_vals(dc, p), function(s) .pmw_limpio(s[["v"]]), ""),
              collapse = "|")
    }
    filas <- lapply(pers, function(x) {
        d <- x[["d"]]
        dc <- d[["declaraciones"]]
        c(d[["id"]], .pmw_limpio(.wd_etiqueta(d[["etiquetas"]])),
          paste(vapply(d[["alias"]], .pmw_limpio, ""), collapse = "|"),
          .pmw_limpio(d[["descripcion"]]), "", x[["nac"]], x[["muerte"]],
          if (x[["espana"]]) "1" else "0", paste(x[["ocup"]], collapse = "|"),
          ref(x[["emp"]]), txt(dc, "P2002"), txt(dc, "P12361"),
          txt(dc, "P2397"),
          ref(.pmw_vals(dc, "P102")), ref(.pmw_vals(dc, "P39")))
    })
    ids <- vapply(filas, `[`, "", 1)
    hu <- .wd_tsv("humanos.tsv.gz", ids, dir = extracto)
    sl <- stats::setNames(hu[["sitelinks"]], hu[["qid"]])
    sl <- sl[!duplicated(names(sl), fromLast = TRUE)]
    cab <- c("qid", "etiqueta", "alias", "descripcion", "sitelinks",
             "nacimiento", "muerte", "espana", "ocupaciones", "medios", "x",
             "bluesky", "youtube", "partidos", "cargos")
    lin <- vapply(filas, function(f) {
        s <- sl[f[1]]
        f[5] <- if (is.na(s)) "0" else s
        paste(f, collapse = "\t")
    }, "")
    f_out <- file.path(salida, "personas_medios.tsv")
    .escribir_lineas(c(paste(cab, collapse = "\t"), lin), f_out)
    m1 <- jsonlite::fromJSON(file.path(extracto, "manifiesto.json"))
    ent <- c("personas.jsonl.gz", "entidades.jsonl.gz", "humanos.tsv.gz")
    man <- list(
        fuente = m1[["fuente"]], regla = "regla:perfil-mediatico-v1",
        personas = length(filas), medios_espanoles = length(medios),
        medios_base = length(mb), ocupaciones = as.list(.PMW_OCUP),
        sha256_entrada = stats::setNames(lapply(ent, function(n) {
            .sha256_archivo(file.path(extracto, n))
        }), ent),
        sha256 = list(personas_medios.tsv = .sha256_archivo(f_out))
    )
    .escribir_lineas(.py_json_ind(man, 2L),
                     file.path(salida, "manifiesto.json"), eol = "")
    message(length(filas), " personas; ", length(medios), " medios españoles")
    invisible(length(filas))
}
