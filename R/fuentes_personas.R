# =============================================================================
# fuentes_personas.R  —  Ficha mínima y registro de fuentes de los candidatos
#
# (No es R/fuentes.R, que es la bibliografía general de la web.)
#
#   fuentes_candidatos()   lee web/datos/listas/*.json (solo lectura), el
#   extracto
#                          local de Wikidata ya filtrado
#                          (fuentes_wd(), R/fuentes_wd.R) y los hallazgos
#                          de los sitios peinados
#                          (fuentes/FUENTES/hallazgos.csv) y escribe
#                          web/datos/candidatos.json (+ candidatos/indice.json).
#
# Reglas (todas sin juicio, nombre normalizado = sin tildes ni mayúsculas):
#   regla:fuentes-listas-v1      misma persona en otra convocatoria si el nombre
#   es
#                                idéntico y (3 o más palabras y mismo partido o
#                                misma provincia) o (2 palabras y las dos
#                                cosas), y el nombre no se repite dentro de esa
#                                convocatoria. Si no: «posible»
#                                (se cuenta, no se publica).
#   regla:fuentes-wikidata-v1    QID por etiqueta o alias idéntico + P102
#   (partido) de
#                                la misma familia que la lista, o P39/P768
#                                (circunscripción) = provincia de la lista; con
#                                3 o más palabras; y solo un QID cumple. Si no:
#                                «posible» (no se publica).
#   regla:fuentes-sitio-v1       hallazgos de sitios oficiales (hallazgos.csv):
#   nombre
#                                idéntico + partido o provincia coherentes con
#                                alguno de sus puestos.
# Nunca domicilios, teléfonos, correos, DNI ni familia. Sin red; no escribe en
# la base.
# =============================================================================

.fp_norm <- function(x) {
    x <- gsub("[’'`´]", "", x)
    x <- tolower(iconv(x, "UTF-8", "ASCII//TRANSLIT"))
    x <- gsub("[^a-z ]", " ", x)
    trimws(gsub("\\s+", " ", x))
}

.FP_PROV_ALIAS <- list(
    "Illes Balears" = c("baleares", "illes balears"),
    "Bizkaia" = c("vizcaya", "bizkaia"),
    "Gipuzkoa" = c("guipuzcoa", "gipuzkoa"), "Álava" = c("alava", "araba"),
    "Alicante" = c("alicante", "alacant"),
    "Castellón" = c("castellon", "castello"), "Girona" = c("girona", "gerona"),
    "Lleida" = c("lleida", "lerida"), "Ourense" = c("ourense", "orense"),
    "A Coruña" = c("a coruna", "la coruna", "coruna"),
    "Asturias" = c("asturias"),
    "Santa Cruz de Tenerife" = c("santa cruz de tenerife", "tenerife"),
    "Las Palmas" = c("las palmas", "gran canaria")
)

.fp_prov_pat <- function(prov) {
    a <- .FP_PROV_ALIAS[[prov]]
    if (is.null(a)) a <- .fp_norm(prov)
    paste0("(^| )(", paste(a, collapse = "|"), ")( |$)")
}

.FP_CCAA <- list(
    "Andalucía" = c(
        "Almería", "Cádiz", "Córdoba", "Granada", "Huelva", "Jaén", "Málaga",
        "Sevilla"
    ),
    "Aragón" = c("Huesca", "Teruel", "Zaragoza"), "Asturias" = "Asturias",
    "Illes Balears" = "Illes Balears",
    "Canarias" = c("Las Palmas", "Santa Cruz de Tenerife"),
    "Cantabria" = "Cantabria",
    "Castilla y León" = c(
        "Ávila", "Burgos", "León", "Palencia", "Salamanca", "Segovia", "Soria",
        "Valladolid", "Zamora"
    ),
    "Castilla-La Mancha" = c(
        "Albacete", "Ciudad Real", "Cuenca", "Guadalajara", "Toledo"
    ),
    "Cataluña" = c("Barcelona", "Girona", "Lleida", "Tarragona"),
    "Comunitat Valenciana" = c("Alicante", "Castellón", "Valencia"),
    "Extremadura" = c("Badajoz", "Cáceres"),
    "Galicia" = c("A Coruña", "Lugo", "Ourense", "Pontevedra"),
    "Madrid" = "Madrid", "Murcia" = "Murcia", "Navarra" = "Navarra",
    "País Vasco" = c("Álava", "Bizkaia", "Gipuzkoa"), "La Rioja" = "La Rioja",
    "Ceuta" = "Ceuta", "Melilla" = "Melilla"
)
.fp_ccaa_de <- function(prov) {
    z <- names(.FP_CCAA)[vapply(.FP_CCAA, function(v) prov %in% v, NA)]
    if (length(z)) z[1] else NA_character_
}

.fp_hash <- function(x)
    substr(
        vapply(
            x,
            function(s) digest::digest(s, algo = "sha256", serialize = FALSE),
            ""
        ),
        1, 16
    )

.fp_url_red <- function(prop, v) switch(prop,
    P2002 = paste0("https://x.com/", v),
    P2003 = paste0("https://www.instagram.com/", v),
    P2013 = paste0("https://www.facebook.com/", v),
    P2397 = paste0("https://www.youtube.com/channel/", v),
    P7085 = paste0("https://www.tiktok.com/@", v), P856 = v, NA_character_
)
.FP_TIPO <- c(
    P856 = "web", P2002 = "x", P2003 = "instagram", P2013 = "facebook",
    P2397 = "youtube", P7085 = "tiktok"
)

# Todas las candidaturas de todas las convocatorias en una tabla
.fp_listas <- function(web = "web") {
    dir <- file.path(web, "datos", "listas")
    ind <- jsonlite::fromJSON(
        file.path(dir, "indice.json"), simplifyVector = FALSE
    )
    filas <- list()
    for (e in ind$elecciones) {
        d <- jsonlite::fromJSON(
            file.path(dir, paste0(e$clave, ".json")), simplifyVector = FALSE
        )
        for (pr in d$provincias)
            for (cam in c("congreso", "senado"))
                for (c in pr[[cam]]) for (g in c("t", "u")) for (t in c[[g]]) {
                    filas[[length(filas) + 1L]] <- .fp_fila(list(
                        clave = e$clave, voto = d$voto,
                        boe = paste(unlist(d$boe), collapse = "|"), prov = pr$p,
                        cam = cam, n_cand = c$n, cand = c$c,
                        sigla = c$s %||% NA_character_,
                        fam = c$f %||% NA_character_,
                        orden = t$o %||% NA_integer_, suplente = g ==
                            "u", nombre = t$n, pid = t[["p"]] %||% NA_character_
                    ))
                }
    }
    x <- do.call(rbind, lapply(filas, as.data.frame, stringsAsFactors = FALSE))
    x$key <- .fp_norm(x$nombre)
    x
}
# `%||%`: definido en R/registro.R.

#' Ficha mínima de los candidatos de 2026 con sus fuentes
#'
#' @param ano convocatoria actual (clave de `listas/`).
#' @param escribir si FALSE, devuelve la lista sin escribir.
#' @export
fuentes_candidatos <- function(
  ano = "2026", web = "web", wd = "fuentes/FUENTES/wd_candidatos.json",
  hallazgos = "fuentes/FUENTES/hallazgos.csv", escribir = TRUE,
  db = "data/realidad.sqlite", usar_db = TRUE
) {
    L <- .fp_listas(web)
    L <- L[order(L$voto, L$prov, L$cam, L$n_cand, L$suplente, L$orden), ]
    fam <- jsonlite::fromJSON(file.path(web, "datos", "familias.json"))
    fam_de <- function(txt) {
        h <- vapply(fam$patron, function(p) any(grepl(p, txt, perl = TRUE)), NA)
        fam$familia[h]
    }
    ntok <- function(k) lengths(strsplit(k, " ", fixed = TRUE))
    act <- L[L$clave == ano, ]
    ant <- L[L$clave != ano, ]
    # id de VERDAD: lo escribe `verdad` en listas/personas_<ano>.json (id ->
    # puesto); aquí solo se lee
    fp <- file.path(web, "datos", "listas", paste0("personas_", ano, ".json"))
    vid <- if (file.exists(fp)) {
        pj <- jsonlite::fromJSON(fp, simplifyVector = FALSE)
        stats::setNames(
            names(pj),
            vapply(
                pj, function(z)
                    paste(
                        z$prov, substr(z$cam, 1, 3), z$orden %||% NA,
                        z$suplente, z$nombre
                    ),
                ""
            )
        )
    } else character()
    act$pid <- unname(
        vid[
            paste(
                act$prov, substr(act$cam, 1, 3), act$orden, act$suplente,
                act$nombre
            )
        ]
    )
    ant_idx <- split(seq_len(nrow(ant)), ant$key)
    cuenta_conv <- table(paste(L$clave, L$key))
    # --- Wikidata
    # ---------------------------------------------------------------
    W <- if (file.exists(wd))
        jsonlite::fromJSON(wd, simplifyVector = FALSE) else NULL
    wd_fecha <- if (!is.null(W)) "volcado 2026-10-26" else NA
    lab <- function(q) {
        z <- W$etiquetas[[q]]
        if (is.null(z)) NA_character_ else z[[1]]
    }
    por_clave <- list()
    if (!is.null(W))
        for (r in W$personas)
            for (k in unlist(r$claves))
                por_clave[[k]] <- c(por_clave[[k]], list(r))
    wd_cumple <- function(r, prov, famil) {
        why <- character()
        ps <- vapply(unlist(r$P102), function(q) {
            l <- lab(q)
            if (is.na(l)) "" else l
        }, "")
        if (
            length(famil) && length(ps) &&
                any(
                    vapply(
                        ps, function(l) length(intersect(fam_de(l), famil)) > 0,
                        NA
                    )
                )) why <- c(why, "partido")
        pat <- .fp_prov_pat(prov)
        dl <- unlist(lapply(r$P39, function(c) c(unlist(c$dist), c$v)))
        if (length(dl) && any(grepl(pat, .fp_norm(vapply(dl, function(q) {
            l <- lab(q)
            if (is.na(l)) "" else l
        }, "")), perl = TRUE))) why <- c(why, "provincia")
        why
    }
    # --- hallazgos de sitios
    # -----------------------------------------------------
    H <- if (file.exists(hallazgos))
        utils::read.csv(
            hallazgos, stringsAsFactors = FALSE, na.strings = c("", "NA")
        )
    else NULL
    if (!is.null(H)) H$key <- .fp_norm(H$nombre)
    # --- una persona por puesto de 2026
    # -------------------------------------------
    n_posibles_l <- 0L
    n_posibles_w <- 0L
    n_posibles_h <- 0L
    pers <- vector("list", nrow(act))
    for (i in seq_len(nrow(act))) {
        a <- act[i, ]
        k <- a$key
        nt <- ntok(k)
        id <- paste0("cand_", .fp_hash(paste(k, a$prov, a$sigla %||% a$cand)))
        fa <- if (is.na(a$fam)) character() else a$fam
        cands <- list(a)
        # candidaturas previas
        prev <- list()
        posible_l <- 0L
        for (j in ant_idx[[k]] %||% integer()) {
            b <- ant[j, ]
            if (cuenta_conv[paste(b$clave, b$key)] > 1L) {
                posible_l <- posible_l + 1L
                next
            }
            mf <- !is.na(b$fam) && length(fa) && b$fam %in% fa
            mp <- b$prov == a$prov
            ok <- if (nt >= 3) (mf || mp) else (mf && mp)
            if (ok)
                prev[[length(prev) + 1L]] <- b else posible_l <- posible_l + 1L
        }
        n_posibles_l <- n_posibles_l + as.integer(posible_l > 0)
        cl <- function(b, regla) list(
            eleccion = b$clave, voto = b$voto, camara = b$cam,
            provincia = b$prov, partido = b$cand, sigla = b$sigla,
            familia = b$fam, orden = b$orden, suplente = b$suplente,
            boe = strsplit(b$boe, "|", fixed = TRUE)[[1]], regla = regla,
            origen = if (b$clave %in% c("1982", "1986", "1989", "1993"))
                "ocr" else NULL
        )
        cand_l <- c(
            list(cl(a, "boe")), lapply(prev, cl, "regla:fuentes-listas-v1")
        )
        # Wikidata
        fuentes <- list()
        wdq <- NULL
        rs <- por_clave[[k]]
        if (length(rs) && nt >= 3) {
            ok <- Filter(function(r) length(wd_cumple(r, a$prov, fa)) > 0, rs)
            if (length(ok) == 1L) {
                r <- ok[[1]]
                why <- wd_cumple(r, a$prov, fa)
                wdq <- list(
                    qid = r$qid, etiqueta = r$etiqueta,
                    descripcion = r$descripcion, coincide = as.list(why),
                    regla = "regla:fuentes-wikidata-v1",
                    url = paste0("https://www.wikidata.org/wiki/", r$qid),
                    eswiki = r$eswiki
                )
                for (p in names(.FP_TIPO)) for (v in unlist(r[[p]])) {
                    u <- .fp_url_red(p, v)
                    if (is.na(u) || !grepl("^https?://", u)) next
                    fuentes[[length(fuentes) + 1L]] <- list(
                        tipo = .FP_TIPO[[p]], url = u,
                        origen = paste0("wikidata:", r$qid, ":", p),
                        regla = "regla:fuentes-wikidata-v1", estado = "regla",
                        captura = wd_fecha
                    )
                }
            } else n_posibles_w <- n_posibles_w + 1L
        } else if (length(rs)) n_posibles_w <- n_posibles_w + 1L
        # sitios peinados
        cargos <- list()
        if (!is.null(H)) {
            h <- H[H$key == k, , drop = FALSE]
            if (nrow(h)) {
                cc <- .fp_ccaa_de(a$prov)
                ok <- vapply(seq_len(nrow(h)), function(z) {
                    mp <- !is.na(h$provincia[z]) && h$provincia[z] == a$prov
                    mf <- !is.na(h$familia[z]) && h$familia[z] %in% fa
                    mc <- !is.na(h$ccaa[z]) && !is.na(cc) && h$ccaa[z] == cc
                    if (nt >= 3) mp || mf || mc else (mp || mc) && mf
                }, NA)
                n_posibles_h <- n_posibles_h + sum(!ok)
                for (z in which(ok)) {
                    cargos[[length(cargos) + 1L]] <- list(
                        cargo = h$cargo[z], institucion = h$institucion[z],
                        desde = h$desde[z], hasta = h$hasta[z],
                        ambito = h$ambito[z], url = h$url_perfil[z],
                        sitio = h$sitio[z], captura = h$captura[z],
                        sha256 = h$sha256[z], regla = "regla:fuentes-sitio-v1"
                    )
                    if (!is.na(h$url_perfil[z]))
                        fuentes[[length(fuentes) + 1L]] <- list(
                            tipo = "perfil_oficial", url = h$url_perfil[z],
                            origen = h$sitio[z],
                            regla = "regla:fuentes-sitio-v1", estado = "regla",
                            captura = h$captura[z]
                        )
                }
            }
        }
        pers[[i]] <- list(
            id = id, nombre = a$nombre, nombre_norm = k,
            verdad_id = if (!is.na(a$pid)) a$pid
            else NULL, candidaturas = cand_l, n_convocatorias = length(cand_l),
            repite = length(prev) > 0, wikidata = wdq,
            cargos = if (length(cargos)) cargos, fuentes = fuentes
        )
    }
    # fuentes localizadas por el asistente (antes api_webs.py, archivado; hoy
    # desde la sesión, notas/plan_fuentes.md), leídas de persona_fuente; van
    # aparte (`fuentes_asistente`), sin verificar
    if (usar_db && file.exists(db)) {
        con <- db_conectar(db)
        on.exit(DBI::dbDisconnect(con), add = TRUE)
        ya <- DBI::dbGetQuery(
            con,
            paste0(
                "SELECT persona_ref, tipo, url, origen, cargo, institucion, ",
                "captura, creado_por FROM persona_fuente WHERE estado = ",
                "'asistente:claude'"
            )
        )
        if (nrow(ya)) for (i in seq_along(pers)) {
            z <- ya[
                ya$persona_ref %in% c(pers[[i]]$id, pers[[i]]$verdad_id), ,
                drop = FALSE
            ]
            if (nrow(z))
                pers[[i]]$fuentes_asistente <- lapply(
                    seq_len(nrow(z)), function(r)
                        c(
                            as.list(
                                z[r, c("tipo", "url", "origen", "captura")]
                            ),
                            list(estado = "asistente:claude")
                        )
                )
        }
    }
    # fuentes en bloque de regla:fuentes-electos-v1
    # (procesos/30_analizar/fuentes_electos.R madrid|bop --cargar): concejales
    # de Madrid, BOP de las municipales 2023... Y electos de
    # Infoelectoral (R/infoelectoral_muni.R, regla:infoelectoral-muni-v2).
    if (usar_db && file.exists(db)) {
        con2 <- db_conectar(db)
        on.exit(DBI::dbDisconnect(con2), add = TRUE)
        el <- DBI::dbGetQuery(
            con2,
            paste0(
                "SELECT persona_ref, tipo, url, origen, regla, cargo, ",
                "institucion, desde, hasta, captura, sha256 FROM ",
                "persona_fuente WHERE creado_por IN ",
                "('regla:fuentes-electos-v1', 'regla:infoelectoral-muni-v2') ",
                "AND estado = 'regla'"
            )
        )
        if (nrow(el)) for (i in seq_along(pers)) {
            z <- el[
                el$persona_ref %in% c(pers[[i]]$id, pers[[i]]$verdad_id), ,
                drop = FALSE
            ]
            for (r in seq_len(nrow(z))) {
                pers[[i]]$fuentes[[length(pers[[i]]$fuentes) + 1L]] <- list(
                    tipo = z$tipo[r], url = z$url[r], origen = z$origen[r],
                    regla = z$regla[r], estado = "regla", captura = z$captura[r]
                )
                pers[[i]]$cargos[[length(pers[[i]]$cargos) + 1L]] <- list(
                    cargo = z$cargo[r], institucion = z$institucion[r],
                    desde = z$desde[r], hasta = z$hasta[r], url = z$url[r],
                    sitio = z$origen[r], captura = z$captura[r],
                    sha256 = z$sha256[r], regla = z$regla[r]
                )
            }
        }
    }
    # altos cargos del BOE II.A (procesos/30_analizar/boe_altos_enlazar.R
    # --cargar): nombre completo exacto, cargo politico-administrativo; solo
    # estado 'regla'
    if (usar_db && file.exists(db)) {
        con4 <- db_conectar(db)
        on.exit(DBI::dbDisconnect(con4), add = TRUE)
        bo <- DBI::dbGetQuery(
            con4,
            paste0(
                "SELECT persona_ref, tipo, url, origen, regla, cargo, ",
                "institucion, desde, hasta, captura, sha256 FROM ",
                "persona_fuente WHERE creado_por = 'regla:fuentes-boe-v1' AND ",
                "estado = 'regla'"
            )
        )
        if (nrow(bo)) for (i in seq_along(pers)) {
            z <- bo[
                bo$persona_ref %in% c(pers[[i]]$id, pers[[i]]$verdad_id), ,
                drop = FALSE
            ]
            for (r in seq_len(nrow(z))) {
                pers[[i]]$fuentes[[length(pers[[i]]$fuentes) + 1L]] <- list(
                    tipo = z$tipo[r], url = z$url[r], origen = z$origen[r],
                    regla = z$regla[r], estado = "regla", captura = z$captura[r]
                )
                pers[[i]]$cargos[[length(pers[[i]]$cargos) + 1L]] <- list(
                    cargo = z$cargo[r], institucion = z$institucion[r],
                    desde = z$desde[r], hasta = z$hasta[r], url = z$url[r],
                    sitio = z$origen[r], captura = z$captura[r],
                    sha256 = z$sha256[r], regla = z$regla[r]
                )
            }
        }
    }
    # eurodiputados (procesos/10_recoger/pe_meps.R +
    # procesos/30_analizar/pe_enlazar.R --cargar; datos abiertos del PE y P1186
    # de Wikidata): cargo, ficha oficial, cuentas oficiales y QID
    if (usar_db && file.exists(db)) {
        con3 <- db_conectar(db)
        on.exit(DBI::dbDisconnect(con3), add = TRUE)
        pe <- DBI::dbGetQuery(
            con3,
            paste0(
                "SELECT persona_ref, tipo, url, origen, regla, cargo, ",
                "institucion, desde, hasta, captura, sha256 FROM ",
                "persona_fuente WHERE creado_por = 'regla:fuentes-pe-v1' AND ",
                "estado = 'regla'"
            )
        )
        if (nrow(pe)) for (i in seq_along(pers)) {
            z <- pe[
                pe$persona_ref %in% c(pers[[i]]$id, pers[[i]]$verdad_id), ,
                drop = FALSE
            ]
            for (r in seq_len(nrow(z))) {
                if (z$tipo[r] == "wikidata") {
                    if (is.null(pers[[i]]$wikidata))
                        pers[[i]]$wikidata <- list(
                            qid = sub(".*/", "", z$url[r]), url = z$url[r],
                            coincide = list(
                                "MEP ID del Parlamento Europeo (P1186)"
                            ),
                            regla = z$regla[r]
                        )
                    next
                }
                pers[[i]]$fuentes[[length(pers[[i]]$fuentes) + 1L]] <- list(
                    tipo = z$tipo[r], url = z$url[r], origen = z$origen[r],
                    regla = z$regla[r], estado = "regla", captura = z$captura[r]
                )
                if (!is.na(z$cargo[r]))
                    pers[[i]]$cargos[[length(pers[[i]]$cargos) + 1L]] <- list(
                        cargo = z$cargo[r], institucion = z$institucion[r],
                        desde = z$desde[r], hasta = z$hasta[r], url = z$url[r],
                        sitio = z$origen[r], captura = z$captura[r],
                        sha256 = z$sha256[r], regla = z$regla[r]
                    )
            }
        }
    }
    # homónimos dentro de 2026 (mismo nombre, otra lista): se marcan
    dup <- names(which(table(act$key) > 1L))
    for (i in which(act$key %in% dup)) pers[[i]]$homonimo_2026 <- TRUE
    ids <- vapply(pers, function(p) p$id, "")
    stopifnot(!anyDuplicated(ids))
    names(pers) <- NULL
    resumen <- list(
        generado = format(Sys.time(), "%Y-%m-%d %H:%M"), eleccion = ano,
        personas = length(pers),
        con_verdad = sum(vapply(pers, function(p) !is.null(p$verdad_id), NA)),
        repiten = sum(vapply(pers, function(p) p$repite, NA)),
        con_wikidata = sum(vapply(pers, function(p) !is.null(p$wikidata), NA)),
        con_alguna_fuente = sum(
            vapply(pers, function(p) length(p$fuentes) > 0, NA)
        ),
        con_cargos_sitios = sum(
            vapply(pers, function(p) length(p$cargos) > 0, NA)
        ),
        por_tipo = as.list(
            table(
                unlist(
                    lapply(
                        pers,
                        function(p) vapply(p$fuentes, function(f) f$tipo, "")
                    )
                )
            )
        ),
        posibles_sin_publicar = list(
            listas = n_posibles_l, wikidata = n_posibles_w,
            sitios = n_posibles_h
        ),
        reglas = c(
            "regla:fuentes-listas-v1", "regla:fuentes-wikidata-v1",
            "regla:fuentes-sitio-v1", "regla:fuentes-electos-v1",
            "regla:fuentes-pe-v1", "regla:fuentes-boe-v1",
            "regla:infoelectoral-muni-v2"
        ),
        wikidata_extracto = wd_fecha
    )
    if (escribir) {
        if (usar_db && file.exists(db)) fuentes_guardar_db(pers, db)
        jsonlite::write_json(
            c(list(resumen = resumen), list(personas = pers)),
            file.path(web, "datos", "candidatos.json"),
            auto_unbox = TRUE, null = "null", na = "null", digits = NA
        )
        idx <- lapply(pers, function(p) list(
            id = p$id, n = p$nombre, v = p$verdad_id,
            p = p$candidaturas[[1]]$provincia, s = p$candidaturas[[1]]$sigla,
            cam = p$candidaturas[[1]]$camara, o = p$candidaturas[[1]]$orden,
            nc = p$n_convocatorias, nf = length(p$fuentes)
        ))
        jsonlite::write_json(
            list(resumen = resumen, personas = idx),
            file.path(web, "datos", "candidatos_indice.json"),
            auto_unbox = TRUE, null = "null", na = "null"
        )
    }
    invisible(list(resumen = resumen, personas = pers))
}

.fp_fila <- function(l) {
    n <- vapply(l, length, 1L)
    if (any(n != 1L))
        stop(
            "fila con campo vacío: ", paste(names(l)[n != 1L], collapse = ","),
            " ", paste(unlist(l[n == 1L])[1:4], collapse = "/")
        )
    l
}


#' Guarda en `persona_fuente` lo que sale de reglas (no toca filas del asistente
#' ni las verificadas)
#'
#' Transacciones cortas (500 filas) con busy_timeout largo: la cola de medios
#' escribe a la vez.
#' Una fila existente solo se actualiza si la creó una regla (`creado_por` LIKE
#' 'regla:%').
#' @param pers lista de personas de `fuentes_candidatos()`.
#' @export
fuentes_guardar_db <- function(pers, db = "data/realidad.sqlite", lote = 500L) {
    f <- list()
    for (p in pers) {
        ref <- p$verdad_id %||% p$id
        for (s in p$fuentes) {
            cg <- Filter(
                function(c) identical(c$url, s$url), p$cargos %||% list()
            )
            c1 <- if (length(cg)) cg[[1]] else list()
            f[[length(f) + 1L]] <- list(
                ref, p$nombre, s$tipo, s$url, s$origen %||% NA, s$regla %||%
                    NA, s$estado %||% "regla",
                c1$cargo %||% NA, c1$institucion %||% NA, c1$desde %||%
                    NA, c1$hasta %||% NA, s$captura %||% NA, NA, c1$sha256 %||%
                    NA
            )
        }
    }
    if (!length(f)) return(invisible(0L))
    con <- db_conectar(db)
    on.exit(DBI::dbDisconnect(con))
    DBI::dbExecute(con, "PRAGMA busy_timeout = 300000")
    sql <- "INSERT INTO persona_fuente (persona_ref, nombre, tipo, url, origen,
            regla, estado, cargo, institucion, desde, hasta, captura, archivo,
            sha256, creado_por)
        VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?) ON
            CONFLICT(persona_ref, tipo, url) DO UPDATE
        SET nombre = excluded.nombre, origen = excluded.origen, regla =
            excluded.regla, estado = excluded.estado, cargo = excluded.cargo,
            institucion = excluded.institucion, desde = excluded.desde, hasta =
            excluded.hasta, captura = excluded.captura, sha256 =
            excluded.sha256
        WHERE persona_fuente.creado_por LIKE 'regla:%'"
    n <- 0L
    for (i in seq(1L, length(f), by = lote)) {
        ch <- f[i:min(i + lote - 1L, length(f))]
        DBI::dbWithTransaction(con, for (r in ch) {
            DBI::dbExecute(
                con, sql,
                params = c(
                    lapply(r, function(v) if (is.null(v)) NA else v),
                    list("regla:fuentes-v1")
                )
            )
            n <- n + 1L
        })
    }
    invisible(n)
}
