# =============================================================================
# listas_calidad.R  —  Calidad de las listas electorales frente a los diputados
# de opendata del Congreso
#
# regla:listas-ocr-v1 (asistente:claude, sin verificar).
# =============================================================================

#' Calidad de las listas electorales (acierto de partido y cobertura)
#'
#' Cruza los titulares de `web/datos/listas/<clave>.json` con los diputados de
#' opendata del Congreso
#' (`fuentes/CONGRESO/diputados/odsDiputadosNN__*.json`, el más reciente de cada
#' legislatura). Cada diputado se busca
#' por apellidos (con tolerancia de una letra, por las erratas del OCR) dentro
#' de su provincia y se comprueba que la
#' candidatura coincide en partido (clases de siglas). acierto = ok / (ok +
#' mal); cobertura = (ok + mal) / diputados.
#' «No localizado» = nombre muy distinto o ausente de la lista; no es un error
#' de partido.
#' Uso: `listas_calidad(c("1982", "1986", "1989", "1993"), csv =
#' "modelo/fuentes/listas_ocr_calidad.csv")`
#' @param claves convocatorias
#' @param csv si se da, ruta del CSV de medidas que se reescribe
#' @param detalle cuántos casos «mal» y «no localizado» imprimir por
#'   convocatoria
#' @return data.frame de medidas (invisible)
#' @export
listas_calidad <- function(claves, csv = NULL, detalle = 0) {
    filas <- do.call(rbind, lapply(claves, function(k) {
        r <- .lc_medir(k, detalle)
        ok <- r$res[["ok"]]
        mal <- r$res[["mal"]]
        nol <- r$res[["no_localizado"]]
        ac <- 100 * ok / max(1, ok + mal)
        cb <- 100 * (ok + mal) / r$n
        message(
            sprintf(
                paste0(
                    "%s %d ok=%d mal=%d no_localizado=%d acierto %.1f%% ",
                    "cobertura %.1f%%"
                ),
                k, r$n, ok, mal, nol, ac, cb
            )
        )
        data.frame(
            clave = k, acierto = sprintf("%.1f", ac),
            cobertura = sprintf("%.1f", cb), ok = ok, mal = mal,
            no_localizados = nol, diputados = r$n, medido = format(Sys.Date())
        )
    }))
    if (!is.null(csv))
        writeLines(
            c(
                paste(names(filas), collapse = ","),
                do.call(paste, c(filas, sep = ","))
            ),
            csv
        )
    invisible(filas)
}

.LC_LEG <- c(
    "1982" = "02", "1986" = "03", "1989" = "04", "1993" = "05", "1996" = "06",
    "2000" = "07", "2004" = "08", "2008" = "09", "2011" = "10", "2015" = "11",
    "2016" = "12", "2019-04" = "13", "2019-11" = "14"
)
.LC_PROV <- c(
    "s c tenerife" = "santa cruz de tenerife",
    "tenerife" = "santa cruz de tenerife", "la palmas" = "las palmas",
    "la coruna" = "a coruna", "coruna" = "a coruna", "araba" = "alava",
    "gipuzkoa" = "guipuzcoa", "bizkaia" = "vizcaya",
    "balears" = "illes balears", "illes balears" = "illes balears",
    "baleares" = "illes balears", "gerona" = "girona", "lerida" = "lleida",
    "rioja" = "la rioja",
    "santa cruz" = "santa cruz de tenerife", "orense" = "ourense"
)
# Clases de siglas: una candidatura y una formación son del mismo partido si
# comparten clase
.LC_CL <- list(
    c(
        "pp", "p p", "alianza popular", "partido popular", "coalicion popular",
        "coalaicion popular", "coalicion alianza popular", "p d p", "pdp", "cp",
        "cd", "coalicion democratica", "a p", "ap", "upn",
        "unio del poble navarres", "cg", "coalicion galega",
        "union del pueblo navarro", "federacion de partidos"
    ),
    c(
        "psoe", "psoe a", "psdeg", "psc", "pse", "psg", "psib", "psn",
        "p s o e", "socialist", "partido socialista obrero espanol",
        "socialistas de catalunya", "socialistes de catalunya",
        "socialistas de galicia", "socialistas de euskadi", "psp"
    ),
    c("cs", "c s", "ciudadanos", "ciutadans"),
    c(
        "up", "upm", "icv", "euia", "eupv", "podemos", "en comu", "mareas",
        "izq plu", "eu", "iu", "izquierda unida", "unidas", "sumar",
        "compromis", "equo", "verdes", "pce", "psuc", "partido comunista",
        "iniciativa", "ic", "esquerra unida", "iu ca", "iu a"
    ),
    c("jxcat", "junts", "j x cat", "ciu", "convergencia", "pdecat", "cdc"),
    c("erc", "esquerra"), c("pnv", "eaj", "nacionalista vasco", "euzko"), "vox",
    c("bildu", "eh bildu", "amaiur"), c("bng", "bloque nacionalista"),
    c("cc", "coalicion canaria", "nc", "nueva canarias"),
    c("upyd", "union progreso"), c("na bai", "nabai", "geroa"), "pacma",
    c("pa", "partido andalucista", "psa"), c("cha", "chunta"),
    c("ucd", "union de centro democratico"),
    c(
        "cds", "centro democratico y social", "centro democratico social",
        "centro democratico"
    ),
    c("hb", "herri batasuna"),
    c(
        "ee", "euskadiko ezkerra", "euskadiko ezquerra", "euskadiko eskerra",
        "ezquerra", "eskerra", "ezkerra", "pse ee"
    ),
    c("ea", "eusko alkartasuna"), c("par", "partido aragones"),
    c("aic", "agrupaciones independientes"),
    c("uv", "union valenciana", "unio valenciana")
)

.lc_norm <- function(s) gsub(
    "[^a-z0-9 ]", " ",
    gsub("\\p{Mn}", "", stringi::stri_trans_nfd(tolower(s)), perl = TRUE)
)
.lc_toks <- function(s) {
    t <- strsplit(.lc_norm(s), "\\s+")[[1]]
    t[nzchar(
        t
    ) & !t %in% c("de", "del", "la", "las", "los", "el", "i", "y", "e", "d")]
}
.lc_prov <- function(s) {
    s <- trimws(strsplit(s, "/", fixed = TRUE)[[1]][1] %||% "")
    m <- regmatches(s, regexec("^(.*)\\((.*)\\)$", s, perl = TRUE))[[1]]
    if (length(m)) s <- paste(m[3], m[2])
    s <- trimws(gsub(" +", " ", .lc_norm(s)))
    if (s %in% names(.LC_PROV)) .LC_PROV[[s]] else s
}
.lc_clases <- function(x) {
    x <- paste0(" ", .lc_norm(x), " ")
    which(
        vapply(
            .LC_CL,
            function(g) any(
                vapply(
                    g,
                    function(k) grepl(
                        paste0(" ", k, " "), x, fixed = TRUE
                    ) || (nchar(k) > 6 && grepl(k, x, fixed = TRUE)),
                    NA
                )
            ),
            NA
        )
    )
}
.lc_partido_ok <- function(form, ca) {
    s <- ca[["s"]] %||% ""
    a <- .lc_clases(gsub("-", " ", form, fixed = TRUE))
    b <- .lc_clases(paste(ca[["c"]], s))
    if (length(a) && length(b)) return(length(intersect(a, b)) > 0)
    f <- trimws(.lc_norm(form))
    cand <- strsplit(.lc_norm(paste(ca[["c"]], s)), "\\s+")[[1]]
    nzchar(f) && (
        grepl(
            f, .lc_norm(s), fixed = TRUE
        ) || all(strsplit(f, "\\s+")[[1]] %in% cand))
}
# t y k iguales, o de 5 letras o más y a una letra de distancia (erratas del
# OCR); vectorizado en k
.lc_tm <- function(t, k) t == k | (
    nchar(t) >= 5 & nchar(
        k
    ) >= 5 & abs(nchar(t) - nchar(k)) <= 1 & c(utils::adist(t, k)) <= 1)

.lc_medir <- function(clave, detalle = 0) {
    fs <- sort(
        Sys.glob(
            sprintf(
                "fuentes/CONGRESO/diputados/odsDiputados%s__*.json",
                .LC_LEG[[clave]]
            )
        ),
        method = "radix"
    )
    deps <- jsonlite::fromJSON(fs[length(fs)], simplifyVector = FALSE)
    d <- jsonlite::fromJSON(
        sprintf("web/datos/listas/%s.json", clave), simplifyVector = FALSE
    )
    idx <- list() # provincia -> puestos (candidatura, palabras)
    for (p in d$provincias)
        for (ca in p[["congreso"]]) for (x in c(ca[["t"]], ca[["u"]]))
            idx[[.lc_prov(p[["p"]])]] <- c(
                idx[[.lc_prov(p[["p"]])]], list(list(
                    c = ca, K = .lc_toks(x[["n"]])
                ))
            )
    res <- c(ok = 0L, mal = 0L, no_localizado = 0L)
    mal <- list()
    nol <- list()
    for (dp in deps) {
        nom <- dp[["NOMBRE"]]
        form <- dp[["FORMACIONELECTORAL"]] %||% ""
        Sn <- .lc_toks(sub(",.*", "", nom))
        Fn <- .lc_toks(
            if (grepl(",", nom, fixed = TRUE)) sub("^[^,]*,", "", nom) else ""
        )
        best <- list()
        bs <- 0
        pq <- idx[[.lc_prov(dp[["CIRCUNSCRIPCION"]])]]
        kt <- unlist(lapply(pq, `[[`, "K"))
        kc <- rep(seq_along(pq), lengths(lapply(pq, `[[`, "K")))
        # filtro previo vectorizado: puestos en los que casan todos los
        # apellidos
        vale <- if (length(Sn) && length(kt)) Reduce(
            `&`, lapply(Sn, function(t) seq_along(pq) %in% kc[.lc_tm(t, kt)])
        ) else logical(0)
        for (q in pq[vale]) {
            K <- q$K
            fm <- sum(
                vapply(
                    Fn,
                    function(t) any(
                        .lc_tm(t, K) | (
                            nchar(K) == 1 & K == substr(
                                t, 1, 1
                            )) | (nchar(t) == 1 & substr(K, 1, 1) == t)
                    ),
                    NA
                )
            )
            if (length(Sn) < 2 && !fm) next
            sc <- length(
                Sn
            ) + fm - 0.1 * abs(length(K) - length(Sn) - length(Fn))
            if (sc > bs + 1e-9) {
                bs <- sc
                best <- list(q$c)
            } else if (abs(sc - bs) < 1e-9) best <- c(best, list(q$c))
        }
        if (!length(best)) {
            res[["no_localizado"]] <- res[["no_localizado"]] + 1L
            nol[[length(nol) + 1]] <- c(nom, dp[["CIRCUNSCRIPCION"]], form)
            next
        }
        if (any(vapply(best, function(ca) .lc_partido_ok(form, ca), NA)))
            res[["ok"]] <- res[["ok"]] + 1L
        else {
            res[["mal"]] <- res[["mal"]] + 1L
            mal[[length(mal) + 1]] <- c(
                nom,
                dp[["CIRCUNSCRIPCION"]], form, vapply(
                    best, function(ca) substr(ca[["c"]], 1, 50), ""
                )
            )
        }
    }
    for (x in utils::head(mal, detalle))
        message("   MAL ", paste(x, collapse = " | "))
    for (x in utils::head(nol, detalle))
        message("   NOL ", paste(x, collapse = " | "))
    list(res = res, n = length(deps))
}
