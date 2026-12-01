# =============================================================================
# parentescos_demo.R  --  Parentescos y subpáginas de METAPOLÍTICA en la
# minibase de demostración (notas/plan_parentescos.md).
#
# La minibase no lleva las tablas `parentesco*` (salen de un extracto de
# Wikidata de varios GB), así que se escribe el JSON de la página a partir del
# `parentescos.json` ya exportado, filtrado con el criterio R7 de
# notas/plan_juridico.md. Es lo coherente con cómo se exporta hoy: la página
# solo lee ese JSON y las filas de la base no cambian.
#
# API pública:
#   demo_parentescos()   ->  datos/parentescos.json de la demo
#   demo_subpaginas()    ->  copia Ratios y Cooperación (agregados oficiales)
# =============================================================================

#' Parentescos de la minibase (criterio R7)
#'
#' Lee el `parentescos.json` completo (`origen`) y escribe en `dir` una
#' muestra que solo contiene:
#' - personas con vida pública propia (escaño o cargo en la base, político,
#'   sindicalista o empresario o dirigente según Wikidata); nunca los
#'   familiares sin nombre, ni los que solo tienen artículo propio o título
#'   nobiliario;
#' - vínculos con fuente: alguna afirmación con referencia de Wikidata o
#'   documentada en una biografía oficial (las demás se quitan). La
#'   referencia debe ser de un medio o de una fuente institucional
#'   (`modelo/parentescos/dominios_ref.csv`, `dominios_ref()`): los blogs,
#'   las webs de partidos locales y lo no listado no valen (revisión
#'   jurídica 13);
#' - quien solo es público como empresario o dirigente según Wikidata, solo
#'   con artículo en alguna Wikipedia (sitelinks > 0 en el extracto local);
#' - ningún «pareja» (P451) ni vínculo de pareja o cónyuge entre personas del
#'   mismo sexo (orientación: art. 9 RGPD);
#' - ningún menor (`parentescos_exportar()` ya los excluye por fecha de
#'   nacimiento de Wikidata; aquí no se añade nada que no estuviera);
#' - sin la lista «Grandes empresarios y política».
#' Se queda con las `max_familias` familias más grandes (más una familia de
#' cada persona de muestra de `base` que tenga alguna).
#'
#' @param base Ruta de la minibase (solo lectura).
#' @param dir Carpeta de datos de la demo: lee `personas.json` y escribe
#'   `parentescos.json`.
#' @param origen `parentescos.json` completo de la web.
#' @param max_familias Familias que se conservan.
#' @param dominios CSV de dominios de referencia admitidos.
#' @return Invisible: las cifras escritas.
demo_parentescos <- function(base = "data/demo/demo.sqlite",
                             dir = "data/demo/datos",
                             origen = "web/datos/parentescos.json",
                             max_familias = 15L,
                             dominios = "modelo/parentescos/dominios_ref.csv") {
    p <- jsonlite::read_json(origen, simplifyVector = FALSE)
    pj <- file.path(dir, "personas.json")
    muestra <- if (file.exists(pj)) {
        jsonlite::read_json(pj, simplifyVector = TRUE)
    } else {
        data.frame(id = character(), wikidata_qid = character())
    }
    ids_demo <- as.character(muestra$id)
    pers <- p$personas
    names(pers) <- vapply(pers, function(x) x$q, "")
    nz <- function(x) !is.null(x) && !is.na(x)
    # empresarios y dirigentes sin otra vida pública: solo con Wikipedia
    solo_em <- Filter(function(x) {
        nz(x$em) && !nz(x$e) && !isTRUE(x$pol) && !nz(x$si)
    }, pers)
    con_wp <- con_articulo(names(solo_em))
    publica <- function(x) {
        # el título nobiliario solo no basta: no es vida pública propia
        !isTRUE(x$an) && (nz(x$e) || isTRUE(x$pol) || nz(x$si) ||
                              (nz(x$em) && (x$q %in% con_wp ||
                                                !x$q %in% names(solo_em))))
    }
    ref_ok <- ref_admitida(dominios)
    # sexo conocido de cada persona, para quitar parejas del mismo sexo
    mismo_sexo <- function(v) {
        a <- pers[[v$a]]$s
        b <- pers[[v$b]]$s
        v$t %in% c("conyuge", "pareja") && nz(a) && nz(b) && a == b
    }
    con_fuente <- function(af) {
        if (isTRUE(af$estado == "documentado")) return(TRUE)
        af$refs <- Filter(function(r) ref_ok(r$url), af$refs)
        length(af$refs) > 0
    }
    vin <- list()
    for (v in p$vinculos) {
        if (v$t == "pareja" || mismo_sexo(v)) next
        a <- pers[[v$a]]
        b <- pers[[v$b]]
        if (is.null(a) || is.null(b) || !publica(a) || !publica(b)) next
        af <- Filter(con_fuente, v$af)
        # las referencias no admitidas tampoco se publican en las demás
        af <- lapply(af, function(x) {
            x$refs <- Filter(function(r) ref_ok(r$url), x$refs)
            x
        })
        af <- Filter(function(x) !identical(x$prop, "P451"), af)
        if (!length(af)) next
        v$af <- af
        v$doc <- any(vapply(af, function(x) x$estado == "documentado", NA))
        vin[[length(vin) + 1L]] <- v
    }
    # componentes conexas de lo que queda
    nodos <- unique(unlist(lapply(vin, function(v) c(v$a, v$b))))
    comp <- stats::setNames(seq_along(nodos), nodos)
    repeat {
        antes <- comp
        for (v in vin) {
            m <- min(comp[[v$a]], comp[[v$b]])
            comp[[v$a]] <- m
            comp[[v$b]] <- m
        }
        if (identical(antes, comp)) break
    }
    tam <- sort(table(comp), decreasing = TRUE)
    qm <- as.character(muestra$wikidata_qid)
    de_muestra <- unique(comp[names(comp) %in% qm])
    elegidas <- unique(c(as.integer(names(tam))[seq_len(min(
        max_familias, length(tam)))], de_muestra))
    nodos <- names(comp)[comp %in% elegidas]
    vin <- Filter(function(v) v$a %in% nodos, vin)
    orden <- stats::setNames(seq_along(elegidas), elegidas)
    per <- lapply(nodos, function(q) {
        x <- pers[[q]]
        x$c <- unname(orden[[as.character(comp[[q]])]])
        # sin ficha de HACEN en la demo salvo las 12 de muestra
        x$ficha <- isTRUE(x$ficha) && nz(x$e) && x$e %in% ids_demo
        x
    })
    pol <- vapply(per, function(x) nz(x$e), NA)
    polf <- vapply(per, function(x) isTRUE(x$pol), NA)
    rasgo <- function(k) vapply(per, function(x) nz(x[[k]]), NA)
    fam <- data.frame(
        c = unname(orden),
        personas = as.integer(table(factor(
            vapply(per, function(x) x$c, 1L), unname(orden)))),
        politicos = as.integer(tapply(
            pol | polf, factor(vapply(per, function(x) x$c, 1L),
                               unname(orden)), sum)))
    fam <- fam[order(-fam$politicos, -fam$personas), ]
    naf <- sum(vapply(vin, function(v) length(v$af), 1L))
    cif <- p$cifras
    cif[] <- lapply(cif, function(x) if (is.list(x)) x else 0L)
    cif$personas_consultadas <- nrow(muestra)
    cif$afirmaciones <- naf
    cif$afirmaciones_publicadas <- naf
    cif$familias <- nrow(fam)
    cif$politicos <- sum(pol)
    cif$politicos_fuera <- sum(polf)
    cif$sindicalistas <- sum(rasgo("si"))
    cif$empresarios <- sum(rasgo("em"))
    cif$nobles <- sum(rasgo("no"))
    cif$vinculos <- length(vin)
    cif$con_referencia <- naf
    cif$documentados <- sum(vapply(vin, function(v)
        sum(vapply(v$af, function(x) x$estado == "documentado", NA)), 1L))
    cif$anonimos <- 0L
    cif$capturado <- p$cifras$capturado
    cif$por_tipo <- as.list(table(unlist(lapply(vin, function(v)
        vapply(v$af, function(x) x$prop, "")))))
    out <- list(cifras = cif, colores = p$colores, familias = fam,
                personas = per, vinculos = vin, grandes = list(),
                demo = TRUE)
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    jsonlite::write_json(out, file.path(dir, "parentescos.json"),
                         dataframe = "rows", auto_unbox = TRUE, na = "null",
                         null = "null")
    message(sprintf("DEMO parentescos: %d familias, %d personas, %d vínculos",
                    nrow(fam), length(per), length(vin)))
    invisible(cif)
}

#' Dominio de una URL (sin «www.»)
#' @param u URL, o NULL.
#' @return Texto en minúsculas, o "" si no hay URL.
.dom_url <- function(u) {
    if (is.null(u) || is.na(u) || !nzchar(u)) return("")
    h <- sub("^[a-z]+://([^/:?#]+).*$", "\\1", tolower(u))
    sub("^www\\.", "", h)
}

#' Regla de referencias admitidas en la demo
#'
#' Se admite la referencia cuyo dominio (o el dominio mayor que lo
#' contiene) está en `dominios_ref.csv` con tipo distinto de «excluido». Gana
#' la entrada más específica, así `blog.elespanol.com` (excluido) pesa más
#' que `elespanol.com` (medio).
#' @param csv Ruta del CSV (`dominio,tipo,nota`).
#' @return Función `u -> lógico` sobre una URL.
ref_admitida <- function(csv = "modelo/parentescos/dominios_ref.csv") {
    d <- utils::read.csv(csv, stringsAsFactors = FALSE)
    function(u) {
        h <- .dom_url(u)
        if (!nzchar(h)) return(FALSE)
        ok <- h == d$dominio | endsWith(h, paste0(".", d$dominio))
        if (!any(ok)) return(FALSE)
        k <- which(ok)[which.max(nchar(d$dominio[ok]))]
        d$tipo[k] != "excluido"
    }
}

#' QIDs con artículo en alguna Wikipedia (extracto local de Wikidata)
#' @param qids QIDs a comprobar.
#' @return Los que tienen `sitelinks` > 0; vacío si no hay extracto.
con_articulo <- function(qids) {
    if (!length(qids)) return(character())
    x <- tryCatch(.wd_tsv("humanos.tsv.gz", qids),
                  error = function(e) NULL)
    if (is.null(x) || !nrow(x)) return(character())
    n <- suppressWarnings(as.integer(x$sitelinks))
    x$qid[!is.na(n) & n > 0]
}

#' Subpáginas que solo necesitan agregados oficiales
#'
#' Copia a la demo `ratios_ensenanza.json` (Ratios), los cuatro
#' `cooperacion*.json` (Cooperación) y `presencia_grupos.json` (Ausencia, que
#' sustituye al calculado solo con la muestra): cifras agregadas de BOE,
#' La Moncloa, INE, ministerios y votaciones del Congreso por grupo, sin
#' datos personales. Activos (`tertulias.json`,
#' `activos_censo.json`) no se copia: lleva nombres de contertulios y vínculos
#' por nombre, y la página queda sin la parte de contertulios.
#'
#' @param dir Carpeta de datos de la demo.
#' @param origen Carpeta de datos de la web.
#' @return Invisible: los archivos copiados.
demo_subpaginas <- function(dir = "data/demo/datos",
                            origen = "web/datos") {
    f <- c("ratios_ensenanza.json", "cooperacion.json",
           "cooperacion_mapa.json", "cooperacion_partidas.json",
           "cooperacion_contexto.json", "presencia_grupos.json")
    ok <- file.copy(file.path(origen, f), file.path(dir, f), overwrite = TRUE)
    message("DEMO subpáginas: ", paste(f[ok], collapse = ", "))
    invisible(f[ok])
}
