# =============================================================================
# pe_meps.R — Eurodiputados españoles desde los datos abiertos del
# Parlamento Europeo
# =============================================================================

#' Eurodiputados españoles (legislaturas 5-10, 1999-hoy) desde los datos
#' abiertos del Parlamento Europeo
#'
#' Servidor: data.europarl.europa.eu (robots.txt: Allow /, Crawl-delay 2).
#' www.europarl.europa.eu responde 403 de CloudFront (robots incluido): no
#' se pide (la declaración de intereses, en PDF, solo está allí: «solo a
#' mano»). Cliente: `R/fuentes_red.R` (robots, pausa de 2 s o más, UA del
#' proyecto, sha256, registro), con tope de 1.200 peticiones al día (API
#' abierta). Todo se archiva en `fuentes/PARLAMENTO_EUROPEO/api/`.
#'
#' Etapas, reanudables (lo ya archivado no se vuelve a pedir):
#' - `listas`: una petición por legislatura → ids de ES;
#' - `detalle`: una por eurodiputado → mandatos, comisiones, grupo, partido
#'   nacional y cuentas oficiales;
#' - `orgs`: una por organización citada (comisión, grupo, partido);
#' - `actividad`: intervenciones en pleno de la legislatura 10 (paginado);
#' - `csv`: sin red, escribe `meps_es.csv`, `meps_cuentas.csv` y
#'   `meps_actividad.csv`.
#'
#' Los CSV no guardan correo, teléfono ni despacho (el JSON archivado sí: es
#' el original sellado). Autoría de lo derivado: regla:pe-meps-v1. Después,
#' `Rscript procesos/30_analizar/pe_enlazar.R --cargar` (`pe_enlazar()`).
#' @param etapa una de las cinco de arriba
#' @param base dirección de la API
#' @return invisible
#' @export
pe_meps <- function(etapa = c("listas", "detalle", "orgs", "actividad", "csv"),
                    base = "https://data.europarl.europa.eu/api/v2") {
    etapa <- match.arg(etapa)
    owd <- setwd(.raiz())
    on.exit(setwd(owd))
    cli <- .fr_cliente(tope = 1200)
    b <- base
    fmt <- "format=application%2Fld%2Bjson"
    switch(
        etapa,
        listas = {
            for (t in 5:10) {
                .pe_pide(cli, sprintf(paste0(
                    "%s/meps?country-of-representation=ES&",
                    "parliamentary-term=%d&%s&offset=0&limit=500"
                ), b, t, fmt), sprintf("lista_t%d.json", t))
            }
            message(length(.pe_ids_es()), " eurodiputados ES distintos")
        },
        detalle = {
            ids <- names(.pe_ids_es())
            n <- 0L
            for (i in ids) {
                if (!is.null(.pe_pide(cli, sprintf("%s/meps/%s?%s", b, i, fmt),
                                      sprintf("mep_%s.json", i)))) {
                    n <- n + 1L
                }
            }
            message(n, " de ", length(ids))
        },
        orgs = {
            orgs <- .pe_orgs_citadas()
            message(length(orgs), " organizaciones")
            for (o in orgs[order(as.numeric(orgs))]) {
                .pe_pide(cli, sprintf("%s/corporate-bodies/%s?%s", b, o, fmt),
                         sprintf("org_%s.json", o))
            }
        },
        actividad = {
            r10 <- .pe_ruta("lista_t10.json")
            en10 <- if (is.null(r10)) character(0) else vapply(
                .pe_cargar(r10)[["data"]], function(m) m[["identifier"]], ""
            )
            for (i in intersect(names(.pe_ids_es()), en10)) {
                off <- 0L
                repeat {
                    r <- .pe_pide(cli, sprintf(
                        "%s/speeches?person-id=%s&%s&offset=%d&limit=500",
                        b, i, fmt, off
                    ), sprintf("disc_%s_%d.json", i, off))
                    if (is.null(r)) break
                    if (length(.pe_cargar(r)[["data"]]) < 500) break
                    off <- off + 500L
                }
            }
        },
        csv = .pe_csv(b)
    )
    invisible(NULL)
}

.PE_SIT <- "../PARLAMENTO_EUROPEO/api"
.PE_D <- "fuentes/PARLAMENTO_EUROPEO/"

.pe_glob <- function(patron) {
    .orden_c(Sys.glob(paste0("fuentes/FUENTES/", .PE_SIT, "/", patron)))
}

.pe_ruta <- function(nombre) {
    g <- .pe_glob(paste0("*_", nombre))
    if (length(g)) g[length(g)] else NULL
}

.pe_pide <- function(cli, url, nombre) {
    r <- .pe_ruta(nombre)
    if (!is.null(r)) return(r)
    x <- .fr_descargar(cli, .PE_SIT, url, nombre = nombre,
                       accept = "application/ld+json")
    if (x[["estado"]] != "ok") {
        message("   ", x[["estado"]], " ", url)
        return(NULL)
    }
    x[["ruta"]]
}

.pe_cargar <- function(r) jsonlite::read_json(r, simplifyVector = FALSE)

.pe_ids_es <- function() {
    out <- list()
    for (t in 5:10) {
        r <- .pe_ruta(sprintf("lista_t%d.json", t))
        if (is.null(r)) next
        for (m in .pe_cargar(r)[["data"]]) {
            k <- m[["identifier"]]
            if (is.null(out[[k]])) out[[k]] <- m[["label"]]
        }
    }
    out
}

# último grupo y último partido nacional de cada uno y sus comisiones
# permanentes vigentes (solo lo que se muestra)
.pe_orgs_citadas <- function() {
    orgs <- character(0)
    cl <- function(m) {
        x <- m[["membershipClassification"]]
        if (is.null(x)) x <- ""
        sub("^.*/", "", x)
    }
    ini <- function(m) {
        x <- m[["memberDuring"]][["startDate"]]
        if (is.null(x)) "" else x
    }
    es_org <- function(o) !is.null(o) && grepl("^org/[0-9]+$", o)
    for (f in Sys.glob(paste0("fuentes/FUENTES/", .PE_SIT, "/*_mep_*.json"))) {
        ms <- .pe_cargar(f)[["data"]][[1]][["hasMembership"]]
        for (k in c("EU_POLITICAL_GROUP", "NATIONAL_POLITICAL_GROUP")) {
            l <- Filter(function(m) cl(m) == k, ms)
            if (length(l)) {
                u <- l[[order(vapply(l, ini, ""), method = "radix")[length(l)]]]
                if (es_org(u[["organization"]])) {
                    orgs <- union(orgs, sub("^org/", "", u[["organization"]]))
                }
            }
        }
        for (m in ms) {
            if (cl(m) == "COMMITTEE_PARLIAMENTARY_STANDING" &&
                    is.null(m[["memberDuring"]][["endDate"]]) &&
                    es_org(m[["organization"]])) {
                orgs <- union(orgs, sub("^org/", "", m[["organization"]]))
            }
        }
    }
    orgs
}

.pe_csv <- function(b) {
    txt <- function(x) if (is.null(x)) "" else x
    termina <- function(x, s) !is.null(x) && endsWith(x, s)
    orgs <- list()
    for (f in Sys.glob(paste0("fuentes/FUENTES/", .PE_SIT, "/*_org_*.json"))) {
        d <- .pe_cargar(f)[["data"]][[1]]
        orgs[[d[["identifier"]]]] <- d[["label"]]
    }
    tipo <- c(TWT = "x", IST = "instagram", FBK = "facebook", YTB = "youtube",
              WEB = "web", LIN = "linkedin", TTK = "tiktok")
    filas <- list()
    cuentas <- list()
    for (f in .pe_glob("*_mep_*.json")) {
        d <- .pe_cargar(f)[["data"]][[1]]
        i <- d[["identifier"]]
        ms <- d[["hasMembership"]]
        per <- function(m) c(txt(m[["memberDuring"]][["startDate"]]),
                             txt(m[["memberDuring"]][["endDate"]]))
        mand <- lapply(Filter(function(m) termina(txt(m[["role"]]),
                                                  "MEMBER_PARLIAMENT"), ms),
                       per)
        if (length(mand)) {
            mand <- mand[order(vapply(mand, `[`, "", 1),
                               vapply(mand, `[`, "", 2), method = "radix")]
        }
        clase <- function(m, s) termina(txt(m[["membershipClassification"]]), s)
        gr <- Filter(function(m) clase(m, "EU_POLITICAL_GROUP"), ms)
        pn <- Filter(function(m) clase(m, "NATIONAL_POLITICAL_GROUP"), ms)
        cm <- Filter(function(m) {
            clase(m, "COMMITTEE_PARLIAMENTARY_STANDING") &&
                endsWith(m[["role"]], "/MEMBER")
        }, ms)
        nom <- function(m) {
            o <- sub("^.*/", "", txt(m[["organization"]]))
            e <- orgs[[o]]
            if (is.null(e) || !nzchar(e)) o else e
        }
        ult <- function(l) {
            if (!length(l)) return(NULL)
            l[[order(vapply(l, function(m) per(m)[1], ""),
                     method = "radix")[length(l)]]]
        }
        g <- ult(gr)
        p <- ult(pn)
        vig <- unique(vapply(Filter(function(m) !nzchar(per(m)[2]), cm), nom,
                             ""))
        filas[[length(filas) + 1L]] <- data.frame(
            mep_id = i, nombre = d[["label"]], nacimiento = txt(d[["bday"]]),
            mandatos = paste(vapply(mand, paste, "", collapse = ".."),
                             collapse = " | "),
            desde = if (length(mand)) mand[[1]][1] else "",
            hasta = if (length(mand)) mand[[length(mand)]][2] else "",
            grupo = if (is.null(g)) "" else nom(g),
            grupo_desde = if (is.null(g)) "" else per(g)[1],
            grupo_hasta = if (is.null(g)) "" else per(g)[2],
            partido_nacional = if (is.null(p)) "" else nom(p),
            comisiones_vigentes = paste(.orden_c(vig), collapse = " | "),
            foto_url = txt(d[["img"]]),
            ficha_url = paste0("https://www.europarl.europa.eu/meps/es/", i),
            api_url = paste0(b, "/meps/", i), archivo = f,
            sha256 = digest::digest(file = f, algo = "sha256")
        )
        for (a in d[["account"]]) {
            t <- sub("^.*/", "", txt(a[["dcterms_type"]]))
            cuentas[[length(cuentas) + 1L]] <- data.frame(
                mep_id = i,
                tipo = if (t %in% names(tipo)) tipo[[t]] else tolower(t),
                url = a[["id"]]
            )
        }
    }
    filas <- do.call(rbind, filas)
    cuentas <- do.call(rbind, cuentas)
    if (is.null(cuentas)) {
        cuentas <- data.frame(mep_id = character(), tipo = character(),
                              url = character())
    }
    .csv_escribir(filas, paste0(.PE_D, "meps_es.csv"))
    .csv_escribir(cuentas, paste0(.PE_D, "meps_cuentas.csv"))
    act <- list()
    for (f in .pe_glob("*_disc_*.json")) {
        i <- sub("^.*disc_([0-9]+)_.*$", "\\1", f)
        for (a in .pe_cargar(f)[["data"]]) {
            lab <- a[["activity_label"]]
            tit <- if (!is.null(lab[["es"]]) && nzchar(lab[["es"]])) {
                lab[["es"]]
            } else if (!is.null(lab[["en"]]) && nzchar(lab[["en"]])) {
                lab[["en"]]
            } else if (length(lab)) {
                lab[[1]]
            } else ""
            act[[length(act) + 1L]] <- c(
                i, txt(a[["activity_date"]]), txt(a[["activity_id"]]), tit,
                paste0("https://data.europarl.europa.eu/", a[["id"]])
            )
        }
    }
    if (length(act)) {
        act <- as.data.frame(do.call(rbind, act), stringsAsFactors = FALSE)
        names(act) <- c("mep_id", "fecha", "actividad_id", "titulo", "url")
        .csv_escribir(act, paste0(.PE_D, "meps_actividad.csv"))
    }
    message(sprintf("%d meps %d cuentas %d intervenciones", nrow(filas),
                    nrow(cuentas), if (length(act)) nrow(act) else 0L))
}
