# =============================================================================
# listas_historial.R — Historial de candidatos entre convocatorias y electos de
# las listas
#
# Lo llama listas_exportar().
# =============================================================================

#' Historial entre convocatorias y electos de las listas
#'
#' Reescribe las marcas `e`, `h` y `pr` de `web/datos/listas/<clave>.json` y
#' escribe `web/datos/listas/h/<n>.json`.
#' Solo lee la base; es idempotente. Reglas (sin IA; lo dudoso no se enlaza):
#' * `regla:listas-electo-v1`: una persona con vínculo diputado/senador en la
#'   legislatura de la convocatoria y por esa
#'   circunscripción es la candidatura de su provincia y cámara con el mismo
#'   nombre (igual, o contenido en orden con los
#'   dos apellidos finales iguales). `e = 1` electo en las urnas, `e = 2` entró
#'   más tarde (sustituto). Si la candidatura no
#'   tenía enlace y la persona está publicada en VERDAD, la enlaza (`pr =
#'   "listas-electo-v1"`).
#' * `regla:listas-historial-v1`: dos candidaturas de convocatorias distintas
#'   son de la misma persona si tienen los dos
#'   apellidos finales iguales, un nombre contenido en el otro (>= 3 palabras
#'   sin conectores) y la misma provincia o el
#'   mismo partido (familia). `m = 3`: provincia y partido; `m = 2`: solo uno.
#'   Si un grupo tiene dos puestos de la misma
#'   convocatoria, es ambiguo y no se muestra historial.
#' Medidas en `data/listas/historial_medida.json` y `cobertura_despues.json`.
#' @return lista de medidas (invisible)
#' @export
listas_historial <- function(web = "web", db = "data/realidad.sqlite") {
    w <- file.path(web, "datos")
    ld <- file.path(w, "listas")
    leer <- function(f) jsonlite::fromJSON(f, simplifyVector = FALSE)
    # yyjsonr escribe igual que el json.dump compacto de antes y 50 veces más
    # rápido que jsonlite; sin él, jsonlite
    escribir <- function(x, f)
        cat(if (requireNamespace("yyjsonr", quietly = TRUE))
            yyjsonr::write_json_str(x,
                opts = yyjsonr::opts_write_json(auto_unbox = TRUE))
            else jsonlite::toJSON(x, auto_unbox = TRUE, null = "null",
                digits = NA),
            file = f)
    idx <- leer(file.path(ld, "indice.json"))$elecciones
    lg <- utils::read.csv("modelo/legislaturas/elecciones_generales.csv",
        colClasses = "character")
    lg <- lg[lg$tipo == "generales", ]
    lg <- lg[!duplicated(lg$voto, fromLast = TRUE), ]
    lg <- lg[order(match(lg$voto, lg$voto[!duplicated(lg$voto)])), ]
    pers <- jsonlite::fromJSON(file.path(w, "personas.json"))[,
        c("id", "nombre")]
    pers <- pers[!duplicated(pers$id, fromLast = TRUE), ]

    # --- puestos: una fila por candidatura-persona; se quitan las marcas de la
    # pasada anterior ---
    docs <- list()
    trozos <- list()
    for (e in idx) {
        cl <- e[["clave"]]
        d <- leer(file.path(ld, paste0(cl, ".json")))
        for (pi in seq_along(d$provincias))
            for (cam in c("congreso", "senado", "cortes"))
            for (ci in seq_along(d$provincias[[pi]][[cam]])) {
                ca <- d$provincias[[pi]][[cam]][[ci]]
                for (lst in c("t", "u")) {
                    if (!length(ca[[lst]])) next
                    ca[[lst]] <- lapply(ca[[lst]], function(x) {
                        x[["e"]] <- NULL
                        x[["h"]] <- NULL
                        x[["m"]] <- NULL
                        if (.lh_si(x[["pr"]])) { x[["p"]] <- NULL
                            x[["pr"]] <- NULL }
                        x
                    })
                    k <- length(ca[[lst]])
                    trozos[[length(trozos) + 1]] <- list(
                        cl = rep(cl, k), voto = rep(e[["voto"]], k),
                        cam = rep(cam, k),
                        prov = rep(d$provincias[[pi]][["p"]], k),
                        f = rep(if (.lh_si(ca[["f"]])) ca[["f"]] else "", k),
                        s = rep(list(if (.lh_si(ca[["s"]]))
                            ca[["s"]] else ca[["c"]]), k),
                        o = lapply(ca[[lst]], `[[`, "o"),
                        u = rep(as.integer(lst == "u"), k),
                        n = vapply(ca[[lst]], `[[`, "", "n"),
                        p = vapply(ca[[lst]], function(x) if (.lh_si(x[["p"]]))
                            x[["p"]] else NA_character_, ""))
                }
                d$provincias[[pi]][[cam]][[ci]] <- ca
            }
        docs[[cl]] <- d
    }
    oc <- data.table::rbindlist(trozos)
    N <- nrow(oc)
    oc[, `:=`(i = seq_len(N), pk = .lh_prov(prov), tk = .lh_toks(n))]
    oc[, `:=`(ntk = lengths(tk), tkc = vapply(tk, paste, "", collapse = " "),
        ap = vapply(tk, function(t) paste(utils::tail(t, 2), collapse = "/"),
            ""))]
    # marcas
    E <- integer(N)
    P <- oc$p
    PR <- rep(NA_character_, N)
    H <- logical(N)
    MM <- rep(NA_integer_, N)
    stat <- integer()
    suma <- function(k) stat[k] <<- if (is.na(stat[k])) 1L else stat[k] + 1L

    # --- electos (regla:listas-electo-v1) ---
    con <- db_conectar(db, solo_lectura = TRUE)
    on.exit(DBI::dbDisconnect(con))
    DBI::dbExecute(con, "PRAGMA busy_timeout=300000")
    v <- DBI::dbGetQuery(con, "SELECT v.tipo, v.detalle, v.desde, e.id,
            e.nombre
        FROM ente_vinculo v
        JOIN ente e ON e.id = v.ente_a
        WHERE v.tipo IN ('diputado','senador') AND v.detalle LIKE 'Leg. %'")
    por <- split(oc$i, paste(oc$cl, oc$cam, oc$pk, sep = "|"))
    usados <- logical(N)
    conflictos <- list()
    for (r in seq_len(nrow(v))) {
        det <- v$detalle[r]
        tipo <- v$tipo[r]
        m <- regmatches(det,
            regexec("(*UCP)^Leg\\. (\\S+) · (?:Elect[oa]: )?(.+)$", det,
                perl = TRUE))[[1]]
        if (!length(m) ||
                (tipo == "senador" && !grepl("Elect", det, fixed = TRUE))) next
        pv <- .lh_prov(m[3])
        tn <- .lh_toks(v$nombre[r])[[1]]
        tnc <- paste(tn, collapse = " ")
        tna <- paste(utils::tail(tn, 2), collapse = "/")
        for (voto in lg$voto[lg$leg == m[2]]) {
            cl <- Find(function(e) identical(e[["voto"]], voto) &&
                identical(e[["tipo"]], "generales"), idx)[["clave"]]
            if (is.null(cl)) next
            cam <- if (tipo == "diputado") "congreso" else "senado"
            ca <- por[[paste(cl, cam, pv, sep = "|")]]
            # filtro previo de .lh_compat(, 2)
            ca <- ca[oc$tkc[ca] == tnc |
                (oc$ap[ca] == tna & oc$ntk[ca] >= 2 & length(tn) >= 2)]
            ca <- Filter(function(j) .lh_compat(tn, oc$tk[[j]], 2), ca)
            if (length(ca) > 1) {
                ex <- Filter(function(j) identical(oc$tk[[j]], tn), ca)
                ca <- if (length(ex) == 1) ex else integer() }
            suma(paste0("vinculos_", cam))
            if (length(ca) != 1) { suma(paste0("sin_candidatura_", cam))
                next }
            if (usados[ca]) { suma("doble")
                next }
            usados[ca] <- TRUE
            desde <- if (is.na(v$desde[r])) "" else v$desde[r]
            E[ca] <- if (.lh_mayor(desde, as.character(as.Date(voto) + 40)))
                2L else 1L
            suma("electos_marcados")
            nv <- pers$nombre[match(v$id[r], pers$id)]
            if (!is.na(P[ca])) {
                suma(if (identical(P[ca], nv))
                    "p_previa_coincide" else "p_previa_distinta")
                if (.lh_si(nv) && P[ca] != nv)
                    conflictos[[length(conflictos) + 1]] <- list(cl,
                        oc$prov[ca], oc$n[ca], P[ca], v$nombre[r])
            } else if (.lh_si(nv)) {
                P[ca] <- nv
                PR[ca] <- "listas-electo-v1"
                suma("enlaces_nuevos")
            }
        }
    }

    # --- historial (regla:listas-historial-v1): grupos por los dos apellidos
    # finales ---
    g <- oc[ntk >= 3, .(i, ap, cl, pk, f)]
    pa <- g[g, on = "ap", allow.cartesian = TRUE, nomatch = NULL][i < i.i &
        cl != i.cl & (pk == i.pk | (f != "" & f == i.f))]
    pa <- pa[mapply(function(a, b) .lh_compat(oc$tk[[a]], oc$tk[[b]]), i, i.i)]
    padre <- seq_len(N)
    raiz <- function(x) { while (padre[x] != x) { padre[x] <<- padre[padre[x]]
        x <- padre[x] }
        x }
    for (k in seq_len(nrow(pa))) { a <- raiz(pa$i[k])
        b <- raiz(pa$i.i[k])
        padre[a] <- b }
    oc[, grupo := vapply(i, raiz, 1L)]
    gr <- split(g$i, factor(oc$grupo[g$i], levels = unique(oc$grupo[g$i])))
    gr <- gr[lengths(gr) >= 2]
    amb <- vapply(gr, function(ms) anyDuplicated(oc$cl[ms]) > 0, logical(1))
    cl_final <- gr[!amb]
    tabla <- new.env()
    claves <- character()
    for (ms in cl_final) {
        H[ms] <- TRUE
        MM[ms] <- vapply(ms, function(j)
            if (any(oc$pk[ms] == oc$pk[j] & oc$f[ms] != "" & oc$f[ms] ==
                oc$f[j] & ms != j)) 3L else 2L, 1L)
        orden <- ms[order(oc$voto[ms], method = "radix")]
        item <- lapply(orden, function(j)
            list(oc$cl[j], substr(oc$cam[j], 1, 1), oc$prov[j], oc$s[[j]],
                oc$o[[j]], oc$u[j], E[j], oc$n[j], MM[j]))
        for (k in unique(.lh_kn(oc$n[orden]))) {
            if (is.null(tabla[[k]])) claves <- c(claves, k)
            tabla[[k]] <- c(tabla[[k]], list(item))
        }
    }

    # --- precisión frente a las fichas de VERDAD ---
    fp <- data.table::data.table(i = oc$i, p = P, cl = oc$cl, ntk = oc$ntk,
        grupo = oc$grupo)[!is.na(p)]
    pp <- fp[fp, on = "p", allow.cartesian = TRUE, nomatch = NULL][i < i.i &
        cl != i.cl & ntk >= 3 & i.ntk >= 3]
    fichas <- lapply(cl_final, function(ms) P[ms][!is.na(P[ms])])
    fichas <- fichas[lengths(fichas) >= 2]

    # --- escribir ---
    # las marcas se escriben en el mismo orden de recorrido que al leer
    j <- 0L
    for (cl in names(docs)) {
        d <- docs[[cl]]
        for (pi in seq_along(d$provincias))
            for (cam in c("congreso", "senado", "cortes"))
            for (ci in seq_along(d$provincias[[pi]][[cam]])) {
                ca <- d$provincias[[pi]][[cam]][[ci]]
                for (lst in c("t", "u")) {
                    if (!length(ca[[lst]])) next
                    ca[[lst]] <- lapply(ca[[lst]], function(x) {
                        j <<- j + 1L
                        if (E[j]) x[["e"]] <- E[j]
                        if (!is.na(PR[j])) { x[["p"]] <- P[j]
                            x[["pr"]] <- PR[j] }
                        if (H[j]) x[["h"]] <- 1L
                        x
                    })
                }
                d$provincias[[pi]][[cam]][[ci]] <- ca
            }
        tmp <- file.path(ld, paste0(cl, ".json.tmp"))
        escribir(d, tmp)
        file.rename(tmp, file.path(ld, paste0(cl, ".json")))
    }
    hd <- file.path(ld, "h")
    dir.create(hd, showWarnings = FALSE)
    unlink(list.files(hd, full.names = TRUE))
    sh <- vapply(claves, .lh_shard, 1)
    for (s in sort(unique(sh)))
        escribir(mget(claves[sh == s], envir = tabla),
            file.path(hd, paste0(s, ".json")))
    med <- c(as.list(stat),
        list(ambiguos_puestos = sum(lengths(gr[amb])),
            grupos_con_historial = length(cl_final),
            puestos_con_historial = sum(lengths(cl_final)),
            pares_misma_ficha = nrow(pp),
            pares_unidos = sum(pp$grupo == pp$i.grupo),
            grupos_con_2_fichas = length(fichas),
            grupos_con_fichas_distintas = sum(vapply(fichas, function(x)
                length(unique(x)) > 1, logical(1))),
            conflictos_enlace = utils::head(conflictos, 40)))
    dir.create("data/listas", showWarnings = FALSE, recursive = TRUE)
    writeLines(jsonlite::toJSON(med, auto_unbox = TRUE, pretty = TRUE),
        "data/listas/historial_medida.json", useBytes = TRUE)
    message(jsonlite::toJSON(med[names(med) != "conflictos_enlace"],
        auto_unbox = TRUE))

    # --- cobertura por convocatoria (después) ---
    diag <- utils::read.csv("fuentes/FUENTES/diagnostico_vacias_2026.csv",
        colClasses = "character")
    diag <- diag[!duplicated(diag$id, fromLast = TRUE), ]
    K <- unlist(leer(file.path(w, "c", "k_2026.json")))
    kd <- diag$estado[match(K[paste(oc$prov, oc$cam, .lh_kn(oc$n), sep = "|")],
        diag$id)]
    est <- data.table::fcase(!is.na(P), "ficha_verdad",
        oc$cl == "2026" & kd %in% "sin_ficha_con_algo", "con_datos",
        E > 0 | (H & MM %in% 3L), "con_datos",
        H, "con_historial_posible", default = "solo_puesto")
    ev <- data.table::data.table(i = c(oc$i, oc$i[oc$cl == "2026"]),
        k = c(oc$cl,
            paste0("2026|", ifelse(oc$f == "", "otros", oc$f))[oc$cl ==
                "2026"]),
        est = c(est, est[oc$cl == "2026"]))[order(i)]
    cob <- lapply(split(ev$est, factor(ev$k, levels = unique(ev$k))),
        function(x) as.list(table(factor(x, levels = unique(x)))))
    writeLines(jsonlite::toJSON(cob, auto_unbox = TRUE, pretty = TRUE),
        "data/listas/cobertura_despues.json", useBytes = TRUE)
    invisible(med)
}

.lh_conect <- c("de", "del", "la", "las", "los", "el", "i", "y", "e", "da",
    "do", "dos", "das", "d", "l", "van", "von")
.lh_alias <- c("coruna (a)" = "a coruna", "la coruna" = "a coruna",
    "palmas (las)" = "las palmas", "rioja (la)" = "la rioja",
    "logrono" = "la rioja", "oviedo" = "asturias", "santander" = "cantabria",
    "alicante/alacant" = "alicante",
    "castellon/castello" = "castellon", "valencia/valencia" = "valencia",
    "balears (illes)" = "illes balears",
    "baleares" = "illes balears", "gerona" = "girona", "lerida" = "lleida",
    "orense" = "ourense", "guipuzcoa" = "gipuzkoa",
    "vizcaya" = "bizkaia", "araba/alava" = "alava",
    "s/c tenerife" = "santa cruz de tenerife")
# como `if x` en Python
.lh_si <- function(x) length(x) == 1 && !is.na(x) && !identical(x, "") &&
    !isFALSE(x)
.lh_sin_tildes <- function(s)
    tolower(gsub("\\p{M}", "",
        stringi::stri_trans_nfkd(ifelse(is.na(s), "", s)), perl = TRUE))
.lh_kn <- function(s)
    trimws(gsub("[^a-z0-9]+", " ", gsub("['`´’]", "", .lh_sin_tildes(s))))
# lista
.lh_toks <- function(s)
    lapply(strsplit(.lh_kn(s), " ", fixed = TRUE), function(t)
        t[nzchar(t) & !t %in% .lh_conect])
.lh_prov <- function(p) {
    k <- trimws(.lh_sin_tildes(p), whitespace = "[\\h\\v]")
    ifelse(k %in% names(.lh_alias), .lh_alias[k], k) }
.lh_shard <- function(k)
    Reduce(function(h, ch) (h * 31 + ch) %% 64, utf8ToInt(k), 0)
# a > b en orden de bytes
.lh_mayor <- function(a, b) a != b && sort(c(a, b), method = "radix")[2] == a
.lh_subseq <- function(a, b) { i <- 1L
    for (w in b) if (i <= length(a) && w == a[i]) i <- i + 1L
    i > length(a) }
# Igual, o una contenida en orden en la otra con los dos apellidos finales
# iguales.
.lh_compat <- function(a, b, minlen = 3) {
    if (identical(a, b)) return(TRUE)
    if (min(length(a), length(b)) < minlen ||
            !identical(utils::tail(a, 2), utils::tail(b, 2))) return(FALSE)
    .lh_subseq(a, b) || .lh_subseq(b, a)
}
