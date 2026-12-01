# =============================================================================
# fuentes_peinar.R — Peinado reanudable de listados oficiales de cargos
# (parlamentos, diputaciones, gobiernos autonómicos, ayuntamientos…)
#
# Solo necesita httr2, jsonlite, digest, data.table, stringi,
# R/formato_salida.R y R/fuentes_red.R, para poder cargarse con source() en
# el mini PC (procesos/10_recoger/fuentes_peinar.R).
# =============================================================================

#' Peinado reanudable de listados oficiales de cargos
#'
#' Cada sitio es una lista de (nombre de archivo, dirección). Si ya hay un
#' archivo con ese nombre en `fuentes/FUENTES/<sitio>/`, no se vuelve a pedir
#' (reanudable). Reglas de red en `R/fuentes_red.R` (robots.txt, pausa de 2 s
#' o más, 200 peticiones por servidor y día, sin sortear bloqueos). Salida:
#' `fuentes/FUENTES/hallazgos.csv`, solo con el papel público (nombre, cargo,
#' institución, fechas y dirección de su perfil oficial); se conserva lo de
#' los sitios no tocados en la pasada. El CSV `modelo/fuentes/sitios.csv` es
#' el registro humano; el inventario operativo está en este archivo.
#'
#' Entrada por CSV (para el mini PC): `sitio,url_listado,parser[,origen]`.
#' Con `parser = generico` se pide `url_listado` y se buscan nombres de
#' candidatos, más un nivel de enlaces; con `parser = descubrir`, se lee
#' `/sitemap.xml` (4 peticiones como mucho), se fijan en
#' `_descubierto.json` las direcciones que parecen de composición, pleno o
#' gobierno y se piden 6 como mucho.
#' @param sitios ids de sitio (vacío: todos los del inventario)
#' @param csv CSV de sitios (modo del mini PC)
#' @param profundizar seguir también un nivel de enlaces de los listados
#' @param solo_parsear sin red: rehace `hallazgos.csv` con lo archivado
#' @return número de filas de `hallazgos.csv`, invisible
#' @export
fuentes_peinar <- function(sitios = character(0), csv = NULL,
                           profundizar = FALSE, solo_parsear = FALSE) {
    owd <- setwd(.raiz())
    on.exit(setwd(owd))
    cli <- .fr_cliente()
    raiz <- cli$raiz
    inv <- .fp_inventario()
    solo <- sitios
    gen <- names(inv)[vapply(inv, function(x) isTRUE(x[["gen"]]), NA)]
    if (!is.null(csv)) {
        ex <- .fp_cargar_csv(csv)
        for (k in names(ex)) inv[[k]] <- ex[[k]]
        gen <- union(gen, names(ex))
        if (!length(solo)) solo <- names(ex)
    }
    filas <- list()
    for (s in names(inv)) {
        if (length(solo) && !s %in% solo) next
        cfg <- inv[[s]]
        est <- character(0)
        urls <- cfg[["urls"]]
        des <- paste0(raiz, s, "/_descubierto.json")
        if (identical(cfg[["modo"]], "descubrir") && !solo_parsear &&
                nzchar(.fp_def(cfg[["base"]], ""))) {
            d <- .fp_descubrir(cli, s, cfg[["base"]])
            urls <- c(urls, Map(c, sprintf("d_%d.html", seq_along(d) - 1L), d))
        } else if (identical(cfg[["modo"]], "descubrir") && file.exists(des)) {
            d <- unlist(jsonlite::read_json(des))
            urls <- c(urls, Map(c, sprintf("d_%d.html", seq_along(d) - 1L), d))
        }
        if (s %in% gen && length(cfg[["urls"]]) &&
                !identical(cfg[["modo"]], "descubrir") &&
                (profundizar || !is.null(.fp_archivo(raiz, s, "n1_0.html")))) {
            d <- .fp_enlaces_n1(raiz, s, cfg[["urls"]][[1]][2])
            urls <- c(urls, Map(c, sprintf("n1_%d.html", seq_along(d) - 1L), d))
        }
        n_s <- 0L
        for (par in urls) {
            nombre <- par[1]
            url <- par[2]
            r <- .fp_archivo(raiz, s, nombre)
            if (is.null(r) && !solo_parsear) {
                x <- .fr_descargar(cli, s, url, nombre = nombre)
                est <- c(est, x$estado)
                r <- x$ruta
            }
            if (is.null(r)) next
            b <- readBin(r, "raw", file.size(r))
            sha <- .sha256_raw(b)
            t <- .fp_leer(b, cfg[["enc"]])
            cap <- sub("^.*/([0-9]{4}-[0-9]{2}-[0-9]{2})_.*$", "\\1", r)
            for (f in cfg[["parser"]](t, url)) {
                f[["cargo"]] <- if (nzchar(.fp_def(f[["cargo"]], ""))) {
                    f[["cargo"]]
                } else if (nzchar(.fp_def(cfg[["cargo"]], ""))) {
                    cfg[["cargo"]]
                } else {
                    "Diputado/a autonómico/a"
                }
                f[["sitio"]] <- s
                f[["institucion"]] <- cfg[["institucion"]]
                f[["ccaa"]] <- cfg[["ccaa"]]
                f[["ambito"]] <- .fp_def(cfg[["ambito"]], "autonómico")
                f[["captura"]] <- cap
                f[["sha256"]] <- sha
                f[["archivo"]] <- r
                if (nzchar(.fp_def(cfg[["provincia"]], "")) &&
                        !nzchar(.fp_def(f[["provincia"]], ""))) {
                    f[["provincia"]] <- cfg[["provincia"]]
                }
                filas[[length(filas) + 1L]] <- f
                n_s <- n_s + 1L
            }
        }
        message(s, " ", n_s, " [", paste(est, collapse = ", "), "]")
    }
    # se conserva lo de los sitios no tocados en esta pasada
    hz <- paste0(raiz, "hallazgos.csv")
    previo <- NULL
    if (file.exists(hz)) {
        tocados <- if (length(solo)) solo else names(inv)
        previo <- .csv_leer(hz)
        previo <- previo[!previo$sitio %in% tocados, ]
    }
    cols <- .FP_COLS
    nuevo <- data.table::rbindlist(lapply(filas, function(f) {
        f <- f[intersect(names(f), cols)]
        f[setdiff(cols, names(f))] <- ""
        f[cols]
    }))
    if (!nrow(nuevo)) {
        nuevo <- data.table::as.data.table(
            stats::setNames(rep(list(character(0)), length(cols)), cols)
        )
    }
    if (!is.null(previo) && nrow(previo)) {
        previo <- as.data.frame(previo)
        previo[setdiff(cols, names(previo))] <- ""
        nuevo <- rbind(as.data.frame(previo)[cols], as.data.frame(nuevo))
    }
    .csv_escribir(as.data.frame(nuevo)[cols], hz)
    message("hallazgos ", nrow(nuevo))
    invisible(nrow(nuevo))
}

.FP_COLS <- c("sitio", "nombre", "cargo", "institucion", "ambito", "ccaa",
              "provincia", "familia", "partido_txt", "desde", "hasta",
              "url_perfil", "captura", "sha256", "archivo")

.fp_def <- function(a, b) if (is.null(a)) b else a

# --- texto ---------------------------------------------------------------

.fp_limpia <- function(s) {
    s <- .fp_def(s, "")
    .py_strip(.py_espacios(.html_unescape(gsub("<[^>]+>", " ", s,
                                               perl = TRUE))))
}

# «Apellidos, Nombre» → «Nombre Apellidos»
.fp_apn <- function(s) {
    s <- .fp_limpia(s)
    i <- regexpr(",", s, fixed = TRUE)
    j <- i > 0
    s[j] <- .py_strip(paste(.py_strip(substring(s[j], i[j] + 1)),
                            .py_strip(substr(s[j], 1, i[j] - 1))))
    s
}

# Bytes a texto: la codificación pedida o UTF-8 y, si falla, latin-1. Un
# byte nulo (archivos binarios: R no lo admite en un texto) pasa a \001, que
# las reglas tratan igual (ni espacio ni letra)
.fp_leer <- function(b, enc = NULL) {
    b[b == as.raw(0)] <- as.raw(1)
    s <- rawToChar(b)
    if (!is.null(enc)) {
        return(iconv(s, if (enc == "latin-1") "ISO-8859-1" else enc, "UTF-8"))
    }
    Encoding(s) <- "UTF-8"
    if (validUTF8(s)) s else iconv(s, "ISO-8859-1", "UTF-8")
}

.fp_fam_txt <- function(x) {
    x <- stringi::stri_trans_tolower(.fp_def(x, ""))
    for (kv in list(c("popular", "PP"), c("socialista", "PSOE"),
                    c("psoe", "PSOE"), c("vox", "Vox"),
                    c("sumar", "Espacio Podemos-Sumar"),
                    c("podemos", "Espacio Podemos-Sumar"),
                    c("ciudadanos", "Ciudadanos"))) {
        if (grepl(kv[1], x, fixed = TRUE)) return(kv[2])
    }
    ""
}

# Coincidencias de una regex con sus grupos: lista de vectores (0 = todo)
.fp_rx <- function(rx, t) {
    m <- .rx_todas(rx, t)
    if (!length(m)) return(list())
    lapply(seq_len(ncol(m)), function(j) m[, j])
}

# --- analizadores: reciben (texto, dirección) y devuelven filas parciales --

.fp_p_andalucia <- function(t, base) {
    out <- list()
    vistos <- character(0)
    for (m in .fp_rx(paste0(
        "<a [^>]*href=\"(diputadosysenadores\\.do\\?codmie=(\\d+)[^\"]*)\"",
        "[^>]*>([^<&]+)(?:&nbsp;)*\\s*\\[([^\\]]*)\\]\\s*",
        "(?:\\(([^)]*)\\))?\\s*</a>"
    ), t)) {
        if (m[3] %in% vistos) next
        vistos <- c(vistos, m[3])
        out[[length(out) + 1L]] <- list(
            nombre = .fp_apn(m[4]), partido_txt = m[5],
            familia = .fp_fam_txt(m[5]),
            cargo = if (nzchar(m[6])) {
                paste0("Diputado/a autonómico/a, ", m[6])
            } else "",
            url_perfil = .py_urljoin(base, gsub(" ", "%20",
                                                .html_unescape(m[2]),
                                                fixed = TRUE))
        )
    }
    out
}

.fp_p_galicia <- function(t, base) {
    out <- list()
    vistos <- character(0)
    for (m in .fp_rx(paste0(
        "(?s)href=\"(/Composicion/Deputados/(\\d+)/[^\"]+)\"[^>]*>.*?",
        "alt=\"Foto de ([^\"]+)\""
    ), t)) {
        if (m[3] %in% vistos) next
        vistos <- c(vistos, m[3])
        out[[length(out) + 1L]] <- list(
            nombre = .fp_apn(.html_unescape(m[4])),
            url_perfil = .py_urljoin(base, m[2])
        )
    }
    out
}

.fp_p_valencia <- function(t, base) {
    out <- list()
    vistos <- character(0)
    pv <- c("Alacant" = "Alicante", "Castelló" = "Castellón",
            "València" = "Valencia")
    gp <- c(popular = "PP", socialista = "PSOE", vox = "Vox")
    for (m in .fp_rx(paste0(
        "(?s)<td data-order=\"[^\"]*\"><a href=\"(/ca-va/composicion/",
        "diputados/([a-z]+)/([^/\"]+)/[0-9a-f]+)\">([^<]+)</a></td>\\s*",
        "<td data-order=\"([^\"]*)\">.*?</td>\\s*<td data-order=\"([^\"]*)\">"
    ), t)) {
        if (m[4] %in% vistos) next
        vistos <- c(vistos, m[4])
        out[[length(out) + 1L]] <- list(
            nombre = .fp_apn(m[5]), partido_txt = m[6],
            familia = if (m[6] %in% names(gp)) gp[[m[6]]] else "",
            provincia = if (m[7] %in% names(pv)) pv[[m[7]]] else m[7],
            url_perfil = .py_urljoin(base, m[2])
        )
    }
    out
}

.fp_p_aragon <- function(t, base) {
    out <- list()
    vistos <- character(0)
    for (m in .fp_rx(paste0(
        "<h4[^>]*><a href=\"(Ficha-personal[^\"]*uiddip%5D=(\\d+))\"[^>]*>",
        "([^<]+)</a></h4><span>([^<(]*)\\(?([^)<]*)\\)?"
    ), t)) {
        if (m[3] %in% vistos) next
        vistos <- c(vistos, m[3])
        out[[length(out) + 1L]] <- list(
            nombre = .fp_limpia(m[4]), partido_txt = .fp_limpia(m[6]),
            url_perfil = .py_urljoin(base, .html_unescape(m[2]))
        )
    }
    out
}

.fp_p_navarra <- function(t, base) {
    out <- list()
    vistos <- character(0)
    for (m in .fp_rx("href=\"(/es/persona/[^\"]+)\"[^>]*>([^<]{3,80})<", t)) {
        if (m[2] %in% vistos) next
        vistos <- c(vistos, m[2])
        out[[length(out) + 1L]] <- list(nombre = .fp_apn(m[3]),
                                        url_perfil = .py_urljoin(base, m[2]))
    }
    out
}

.fp_p_canarias <- function(t, base) {
    out <- list()
    vistos <- character(0)
    for (m in .fp_rx(paste0(
        "href=\"(/composicion/diputados/(?:\\d+/)?[^\"/]+/\\d*/?[^\"]*)\"",
        "[^>]*>\\s*([^<]{4,80}?)\\s*</a>"
    ), t)) {
        if (grepl("busqueda", m[2], fixed = TRUE) ||
                !grepl(",", m[3], fixed = TRUE) || m[2] %in% vistos) next
        vistos <- c(vistos, m[2])
        out[[length(out) + 1L]] <- list(nombre = .fp_apn(m[3]),
                                        url_perfil = .py_urljoin(base, m[2]))
    }
    out
}

.fp_p_cantabria <- function(t, base) {
    lapply(.fp_rx(paste0(
        "<a [^>]*href=\"([^\"]+)\"[^>]*>\\s*([^<,]{3,50},[^<]{3,40}?)\\s*</a>"
    ), t), function(m) {
        list(nombre = .fp_apn(m[3]), url_perfil = .py_urljoin(base, m[2]))
    })
}

.fp_p_larioja <- function(t, base) {
    out <- list()
    vistos <- character(0)
    for (m in .fp_rx(paste0(
        "<a href=\"(https://www\\.parlamento-larioja\\.org/composicion-y-",
        "organos/legislatura-\\d+/diputados/[^\"]+)\">([^<]+)</a>"
    ), t)) {
        if (m[2] %in% vistos) next
        vistos <- c(vistos, m[2])
        out[[length(out) + 1L]] <- list(nombre = .fp_limpia(m[3]),
                                        url_perfil = m[2])
    }
    out
}

# --- modo genérico: una página oficial con nombres; solo se anota quien
# coincide con un candidato -----------------------------------------------

# nombre propio: .fp_norm de R/fuentes_personas.R normaliza de otra forma
.fpe_norm <- function(x) {
    x <- gsub("[\u2019'`\u00b4]", "", .fp_def(x, ""), perl = TRUE)
    x <- stringi::stri_replace_all_regex(stringi::stri_trans_nfkd(x),
                                         "\\P{ccc=0}", "")
    x <- stringi::stri_trans_tolower(x)
    x <- gsub("[^a-z ]", " ", x, perl = TRUE)
    .py_strip(.py_espacios(x))
}

.fp_env <- new.env(parent = emptyenv())

.fp_claves_candidatos <- function() {
    if (is.null(.fp_env$claves)) {
        lst <- jsonlite::read_json("web/datos/listas/2026.json")
        n <- character(0)
        for (p in lst[["provincias"]]) {
            for (cam in c("congreso", "senado")) {
                for (cd in p[[cam]]) {
                    for (t in c(cd[["t"]], cd[["u"]])) n <- c(n, t[["n"]])
                }
            }
        }
        k <- .fpe_norm(n)
        ok <- nzchar(k) & !duplicated(k, fromLast = TRUE)
        .fp_env$claves <- stats::setNames(n[ok], k[ok])
    }
    .fp_env$claves
}

# Trozos cortos de texto (entre etiquetas) que, tal cual o dados la vuelta
# («Apellidos, Nombre»), son el nombre de un candidato de 3 palabras o más.
# Enlace de perfil: el del <a> que lo contiene, si lo hay.
.fp_gen_parser <- function(t, base) {
    k <- .fp_claves_candidatos()
    t <- gsub("(?is)<(script|style)[^>]*>.*?</\\1>", " ", t, perl = TRUE)
    m <- .rx_todas(paste0(
        "(?is)(?:<a [^>]*href=\"([^\"#][^\"]*)\"[^>]*>)?",
        "([^<>]{5,90})<"
    ), t)
    if (!length(m)) return(list())
    href <- m[2, ]
    txt <- .fp_limpia(m[3, ])
    apn <- .fp_apn(txt)
    # cada trozo: primero tal cual y después dado la vuelta (si cambia)
    i <- rep(seq_along(txt), each = 2)
    cand <- as.vector(rbind(txt, apn))
    usa <- nzchar(txt[i]) & (c(TRUE, FALSE) | cand != txt[i])
    kk <- .fpe_norm(cand)
    usa <- usa & kk %in% names(k) &
        lengths(strsplit(kk, " ", fixed = TRUE)) >= 3
    usa[usa] <- !duplicated(kk[usa])
    out <- list()
    for (j in which(usa)) {
        h <- href[i[j]]
        out[[length(out) + 1L]] <- list(
            nombre = k[[kk[j]]],
            url_perfil = if (nzchar(h)) {
                .py_urljoin(base, .html_unescape(h))
            } else base,
            partido_txt = ""
        )
    }
    out
}

# --- inventario operativo ---------------------------------------------------

.fp_inventario <- function() {
    sitio <- function(institucion, ccaa, parser, urls, enc = NULL) {
        list(institucion = institucion, ccaa = ccaa, parser = parser,
             urls = urls, enc = enc)
    }
    u <- function(...) {
        x <- c(...)
        Map(c, x[c(TRUE, FALSE)], x[c(FALSE, TRUE)], USE.NAMES = FALSE)
    }
    pc <- paste0("https://www.parlamento-cantabria.es/informacion-general/",
                 "composicion/pleno-del-parlamento-de-cantabria")
    inv <- list(
        parl_andalucia = sitio(
            "Parlamento de Andalucía", "Andalucía", .fp_p_andalucia,
            u("sinfotos.html", paste0(
                "https://www.parlamentodeandalucia.es/webdinamica/portal-web-",
                "parlamento/composicionyfuncionamiento/diputadosysenadores.do",
                "?accion=Ver%20Diputados&codorg=3&cirele=0"
            )), enc = "latin-1"
        ),
        parl_galicia = sitio(
            "Parlamento de Galicia", "Galicia", .fp_p_galicia,
            u("listado.html",
              "https://www.parlamentodegalicia.gal/Composicion/Deputados")
        ),
        parl_valencia = sitio(
            "Corts Valencianes", "Comunitat Valenciana", .fp_p_valencia,
            u("listado.html",
              "https://www.cortsvalencianes.es/ca-va/composicio/diputats")
        ),
        parl_aragon = sitio(
            "Cortes de Aragón", "Aragón", .fp_p_aragon,
            u("listado.html",
              "https://www.cortesaragon.es/Diputados-y-diputadas.2164.0.html")
        ),
        parl_navarra = sitio(
            "Parlamento de Navarra", "Navarra", .fp_p_navarra,
            u("listado.html", paste0(
                "https://www.parlamentodenavarra.es/es/composicion-organos/",
                "parlamentarios-forales"
            ))
        ),
        parl_canarias = sitio(
            "Parlamento de Canarias", "Canarias", .fp_p_canarias,
            u("alfabetico.html", paste0(
                "https://www.parcan.es/composicion/diputados/",
                "busqueda_alfabetico/11/"
            ))
        ),
        parl_larioja = sitio(
            "Parlamento de La Rioja", "La Rioja", .fp_p_larioja,
            u("listado.html", paste0(
                "https://www.parlamento-larioja.org/composicion-y-organos/",
                "diputados"
            ))
        ),
        parl_cantabria = sitio(
            "Parlamento de Cantabria", "Cantabria", .fp_p_cantabria,
            u("listado.html", pc, "listado_p1.html", paste0(pc, "?page=1"),
              "listado_p2.html", paste0(pc, "?page=2"))
        )
    )
    g <- .fp_generico()
    for (i in seq_len(nrow(g))) {
        inv[[g$id[i]]] <- list(
            institucion = g$institucion[i], ccaa = g$ccaa[i],
            parser = .fp_gen_parser, ambito = g$ambito[i],
            provincia = g$provincia[i], cargo = g$cargo[i], tipo = g$tipo[i],
            urls = list(c("listado.html", g$url[i])), gen = TRUE
        )
    }
    inv
}

# Sitios del modo genérico (antes, llamadas g() del Python)
.fp_generico <- function() {
    dip <- "Diputado/a provincial"
    ins <- "Consejero/a insular"
    alto <- "Alto cargo autonómico"
    x <- list(
        c("dip_granada", "Diputación de Granada", "diputacion", "provincial",
          "Andalucía", "Granada",
          "https://www.dipgra.es/diputacion/corporacion/composicion/", dip),
        c("dip_cordoba", "Diputación de Córdoba", "diputacion", "provincial",
          "Andalucía", "Córdoba",
          "https://www.dipucordoba.es/la-diputacion/pleno/", dip),
        c("dip_huelva", "Diputación de Huelva", "diputacion", "provincial",
          "Andalucía", "Huelva",
          "https://www.diphuelva.es/servicios/corporacion/", dip),
        c("dip_huesca", "Diputación de Huesca", "diputacion", "provincial",
          "Aragón", "Huesca",
          "https://www.dphuesca.es/composicion-y-organos-de-gobierno", dip),
        c("dip_teruel", "Diputación de Teruel", "diputacion", "provincial",
          "Aragón", "Teruel",
          "https://www.dpteruel.es/DPTweb/la-diputacion/organos-de-gobierno/",
          dip),
        c("dip_zaragoza", "Diputación de Zaragoza", "diputacion",
          "provincial", "Aragón", "Zaragoza",
          "https://dpz.es/corporacion-y-organos-de-gobierno/", dip),
        c("dip_ciudadreal", "Diputación de Ciudad Real", "diputacion",
          "provincial", "Castilla-La Mancha", "Ciudad Real",
          "https://www.dipucr.es/diputacion/diputados", dip),
        c("dip_toledo", "Diputación de Toledo", "diputacion", "provincial",
          "Castilla-La Mancha", "Toledo",
          "https://www.diputoledo.es/global/27/263/734", dip),
        c("dip_avila", "Diputación de Ávila", "diputacion", "provincial",
          "Castilla y León", "Ávila",
          "https://www.diputacionavila.es/la-diputacion/organos-de-gobierno/",
          dip),
        c("dip_leon", "Diputación de León", "diputacion", "provincial",
          "Castilla y León", "León",
          "https://www.dipuleon.es/diputacion/organos-de-gobierno/pleno/", dip),
        c("dip_palencia", "Diputación de Palencia", "diputacion",
          "provincial", "Castilla y León", "Palencia",
          paste0("https://www.diputaciondepalencia.es/diputacion/",
                 "corporacion-provincial"),
          dip),
        c("dip_salamanca", "Diputación de Salamanca", "diputacion",
          "provincial", "Castilla y León", "Salamanca",
          "https://www.lasalina.es/lasalina/ladiputacion/index.html", dip),
        c("dip_tarragona", "Diputació de Tarragona", "diputacion",
          "provincial", "Cataluña", "Tarragona",
          "https://www.dipta.cat/diputacio/corporacio-govern", dip),
        c("dip_alicante", "Diputación de Alicante", "diputacion",
          "provincial", "Comunitat Valenciana", "Alicante",
          paste0("https://www.diputacionalicante.es/la-diputacion/",
                 "corporaciones-provinciales/corporacion-provincial-",
                 "2023-2027/"), dip),
        c("dip_badajoz", "Diputación de Badajoz", "diputacion", "provincial",
          "Extremadura", "Badajoz",
          "https://www.dip-badajoz.es/diputacion/organgob/index.php", dip),
        c("dip_caceres", "Diputación de Cáceres", "diputacion", "provincial",
          "Extremadura", "Cáceres",
          "https://www.dip-caceres.es/diputacion/el-pleno/", dip),
        c("dip_coruna", "Deputación da Coruña", "diputacion", "provincial",
          "Galicia", "A Coruña", "https://www.dacoruna.gal/organizacion",
          dip),
        c("dip_lugo", "Deputación de Lugo", "diputacion", "provincial",
          "Galicia", "Lugo",
          "https://www.deputacionlugo.gal/gl/a-deputacion/corporacion_goberno",
          dip),
        c("cab_hierro", "Cabildo de El Hierro", "cabildo", "insular",
          "Canarias", "Santa Cruz de Tenerife",
          "https://www.elhierro.es/es/miembros-de-la-corporacion", ins),
        c("cons_eivissa", "Consell d'Eivissa", "consell insular", "insular",
          "Illes Balears", "Illes Balears",
          "https://www.conselldeivissa.es/el-consell/organos-de-gobierno", ins),
        c("cons_mallorca", "Consell de Mallorca", "consell insular",
          "insular", "Illes Balears", "Illes Balears",
          "https://www.conselldemallorca.cat/el-govern-de-mallorca", ins),
        c("gob_andalucia", "Junta de Andalucía", "gobierno autonomico",
          "autonómico", "Andalucía", "",
          paste0("https://www.juntadeandalucia.es/organismos/transparencia/",
                 "altos-cargos.html"), alto),
        c("gob_aragon", "Gobierno de Aragón", "gobierno autonomico",
          "autonómico", "Aragón", "",
          "https://www.aragon.es/gobierno/organigrama",
          alto),
        c("gob_asturias", "Principado de Asturias", "gobierno autonomico",
          "autonómico", "Asturias", "",
          "https://transparencia.asturias.es/gobierno/equipo-gobierno", alto),
        c("gob_baleares", "Govern de les Illes Balears",
          "gobierno autonomico", "autonómico", "Illes Balears", "",
          "https://www.caib.es/webgoib/govern", alto),
        c("gob_canarias", "Gobierno de Canarias", "gobierno autonomico",
          "autonómico", "Canarias", "",
          "https://www.gobiernodecanarias.org/principal/gobierno.html", alto),
        c("gob_cyl", "Junta de Castilla y León", "gobierno autonomico",
          "autonómico", "Castilla y León", "", "https://gobierno.jcyl.es",
          alto),
        c("gob_clm", "Junta de Comunidades de Castilla-La Mancha",
          "gobierno autonomico", "autonómico", "Castilla-La Mancha", "",
          "https://www.castillalamancha.es/gobierno", alto),
        c("gob_madrid", "Comunidad de Madrid", "gobierno autonomico",
          "autonómico", "Madrid", "",
          "https://www.comunidad.madrid/gobierno/institucion/equipo-gobierno",
          alto),
        c("gob_navarra", "Gobierno de Navarra", "gobierno autonomico",
          "autonómico", "Navarra", "",
          "https://www.navarra.es/es/gobierno-de-navarra", alto),
        c("gob_rioja", "Gobierno de La Rioja", "gobierno autonomico",
          "autonómico", "La Rioja", "",
          "https://www.larioja.org/consejo-de-gobierno", alto),
        c("gob_cantabria", "Gobierno de Cantabria", "gobierno autonomico",
          "autonómico", "Cantabria", "",
          "https://www.cantabria.es/web/gobierno/gobierno-de-cantabria1",
          alto),
        c("part_upn", "UPN", "partido", "autonómico", "Navarra", "",
          "https://www.upn.org/cargos-publicos/",
          "Cargo público (web del partido)"),
        c("part_cc", "Coalición Canaria", "partido", "autonómico", "Canarias",
          "", "https://coalicioncanaria.org/organos-del-partido/",
          "Cargo orgánico (web del partido)"),
        c("part_podemos", "Podemos", "partido", "estatal", "", "",
          "https://podemos.info/organos-estatales/",
          "Cargo orgánico (web del partido)")
    )
    m <- do.call(rbind, x)
    colnames(m) <- c("id", "institucion", "tipo", "ambito", "ccaa",
                     "provincia", "url", "cargo")
    as.data.frame(m, stringsAsFactors = FALSE)
}

.FP_PROF_SI <- paste0(
    "(?i)pleno|corporaci|diputad|deputad|miembros|composici|organos|",
    "órganos|equipo|consejer|altos?-?cargos|grupos?-?pol|organigrama|",
    "junta-?de-?gobierno|xunta|govern|cargos"
)
.FP_PROF_NO <- paste0(
    "(?i)\\.(pdf|jpe?g|png|docx?|xlsx?|zip)(\\?|$)|noticia|actas?\\b|agenda|",
    "sesion|convocatoria|contrat|licitaci|subvenc|presupuest|lang=|/en/|",
    "/eu/|facebook|twitter|youtube|instagram|cookies|aviso|accesib|mapa"
)
.fp_si <- function(x) grepl(paste0("(*UCP)", .FP_PROF_SI), x, perl = TRUE)
.fp_no <- function(x) grepl(paste0("(*UCP)", .FP_PROF_NO), x, perl = TRUE)

# Lista de textos como json.dump() de Python: ["a", "b"], sin caracteres
# fuera de ASCII (\uXXXX)
.py_json_lista <- function(x) {
    esc <- vapply(as.character(x), function(s) {
        cp <- utf8ToInt(s)
        paste0(vapply(cp, function(i) {
            if (i == 34L) return("\\\"")
            if (i == 92L) return("\\\\")
            if (i == 10L) return("\\n")
            if (i == 13L) return("\\r")
            if (i == 9L) return("\\t")
            if (i == 8L) return("\\b")
            if (i == 12L) return("\\f")
            if (i < 32L || (i > 126L && i < 65536L)) {
                return(sprintf("\\u%04x", i))
            }
            if (i >= 65536L) {
                v <- i - 65536L
                return(sprintf("\\u%04x\\u%04x", 0xD800L + v %/% 1024L,
                               0xDC00L + v %% 1024L))
            }
            intToUtf8(i)
        }, ""), collapse = "")
    }, "", USE.NAMES = FALSE)
    if (!length(esc)) return("[]")
    paste0("[", paste0("\"", esc, "\"", collapse = ", "), "]")
}

.fp_archivo <- function(raiz, sitio, nombre) {
    g <- .orden_c(Sys.glob(paste0(raiz, sitio, "/*_", nombre)))
    if (length(g)) g[length(g)] else NULL
}

# Enlaces del mismo servidor que parecen de composición, pleno o gobierno
# en la página ya archivada; se fijan en _n1.json (reanudable)
.fp_enlaces_n1 <- function(raiz, sitio, url0, maxn = 6) {
    f <- paste0(raiz, sitio, "/_n1.json")
    if (file.exists(f)) return(unlist(jsonlite::read_json(f)))
    r <- .fp_archivo(raiz, sitio, "listado.html")
    if (is.null(r)) return(character(0))
    t <- .fp_leer(readBin(r, "raw", file.size(r)))
    host <- .py_urlsplit(url0)$netloc
    sc <- character(0)
    for (m in .fp_rx("(?is)<a [^>]*href=\"([^\"#]+)\"[^>]*>(.*?)</a>", t)) {
        u <- .py_urljoin(url0, .html_unescape(m[2]))
        tx <- .fp_limpia(m[3])
        if (.py_urlsplit(u)$netloc != host ||
                sub("/+$", "", u) == sub("/+$", "", url0) || .fp_no(u) ||
                !nzchar(tx) || nchar(tx) > 60) next
        if (.fp_si(paste(tx, u))) sc <- c(sc, u)
    }
    sc <- utils::head(unique(sc), maxn)
    cat(.py_json_lista(sc), file = f)
    sc
}

# Sin dirección de listado: /sitemap.xml (4 peticiones como mucho) y las
# direcciones que parecen de composición, pleno o gobierno (6 como mucho),
# fijadas en _descubierto.json
.fp_descubrir <- function(cli, sitio, base) {
    f <- paste0(cli$raiz, sitio, "/_descubierto.json")
    if (file.exists(f)) return(unlist(jsonlite::read_json(f)))
    h <- .py_urlsplit(base)
    pend <- paste0(h$scheme, "://", h$netloc, "/sitemap.xml")
    urls <- character(0)
    n <- 0L
    while (length(pend) && n < 4L) {
        u <- pend[1]
        pend <- pend[-1]
        n <- n + 1L
        x <- .fr_descargar(cli, sitio, u, nombre = sprintf("sitemap_%d.xml", n))
        if (is.null(x$ruta)) next
        t <- .fp_leer(readBin(x$ruta, "raw", file.size(x$ruta)))
        locs <- vapply(.fp_rx("<loc>\\s*([^<\\s]+)\\s*</loc>", t), `[`, "", 2)
        sub <- locs[endsWith(locs, ".xml") |
                        grepl("sitemap", stringi::stri_trans_tolower(locs),
                              fixed = TRUE)]
        if (length(sub) && all(locs %in% sub)) {
            sel <- sub[grepl("(?i)page|pagina|corpor|organ|govern|gobierno",
                             sub, perl = TRUE)]
            pend <- c(pend, utils::head(sel, 3))
        } else {
            urls <- c(urls, locs)
        }
    }
    sc <- unique(urls)
    sc <- sc[vapply(sc, function(u) .py_urlsplit(u)$netloc, "") ==
                 h$netloc & .fp_si(sc) & !.fp_no(sc)]
    sc <- utils::head(sc[order(nchar(sc), method = "radix")], 6)
    dir.create(paste0(cli$raiz, sitio), showWarnings = FALSE, recursive = TRUE)
    cat(.py_json_lista(sc), file = f)
    sc
}

.FP_CARGO_TIPO <- c(
    "diputacion" = "Diputado/a provincial",
    "diputacion foral" = "Diputado/a foral", "cabildo" = "Consejero/a insular",
    "consell insular" = "Consejero/a insular",
    "gobierno autonomico" = "Alto cargo autonómico",
    "partido" = "Cargo (web del partido)", "ayuntamiento" = "Concejal/a"
)

# Sitios de un CSV (sitio,url_listado,parser[,origen][,institucion]); los
# metadatos salen de modelo/fuentes/sitios.csv
.fp_cargar_csv <- function(ruta) {
    meta <- .csv_leer("modelo/fuentes/sitios.csv")
    d <- .csv_leer(ruta)
    if (is.null(d)) stop("No existe o está vacío el CSV de sitios: ", ruta)
    out <- list()
    for (i in seq_len(nrow(d))) {
        s <- d$sitio[i]
        j <- match(s, meta$id)
        m <- if (!is.na(j)) {
            as.list(meta[j, ])
        } else {
            list(institucion = if (nzchar(.fp_def(d$institucion[i], ""))) {
                d$institucion[i]
            } else s,
            ambito = if (startsWith(s, "ayto_")) "municipal" else "autonómico",
            tipo = "ayuntamiento")
        }
        tipo <- .fp_def(m[["tipo"]], "")
        out[[s]] <- list(
            urls = if (nzchar(d$url_listado[i])) {
                list(c("listado.html", d$url_listado[i]))
            } else list(),
            parser = .fp_gen_parser,
            institucion = .fp_def(m[["institucion"]], s),
            ccaa = .fp_def(m[["ccaa"]], ""),
            ambito = .fp_def(m[["ambito"]], "autonómico"),
            cargo = if (tipo %in% names(.FP_CARGO_TIPO)) {
                .FP_CARGO_TIPO[[tipo]]
            } else "Cargo público",
            modo = d$parser[i],
            base = if (nzchar(d$url_listado[i])) {
                d$url_listado[i]
            } else .fp_def(m[["url_listado"]], ""),
            gen = TRUE
        )
    }
    out
}
