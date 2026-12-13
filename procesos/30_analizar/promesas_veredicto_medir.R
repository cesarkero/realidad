# Mide en seco regla:promesa-veredicto-v1 sobre las 24 de la calibracion
# (data/promesas/juez_2026-12-12/). Sin API ni base. Cobertura = lo que
# devolvio cada modelo (veredicto+prueba), sin pedir nada nuevo.
# Uso: Rscript procesos/30_analizar/promesas_veredicto_medir.R [-v]
suppressMessages(devtools::load_all(quiet = TRUE))
d <- "data/promesas/juez_2026-12-12"
ref <- read.csv(file.path(d, "referencia.csv"), stringsAsFactors = FALSE)
# --cand <dir>: candidatas de otra pasada; --estado: lee derogada/vigente
ac <- commandArgs(TRUE)
dc <- if ("--cand" %in% ac) ac[which(ac == "--cand") + 1] else d
cand <- jsonlite::read_json(file.path(dc, "candidatas.json"))
GR <- c(cumplida = "cumple", parcial = "cumple", incumplida = "incumple",
    incumplida_ausencia = "incumple", no_comprobable = "nc")
leer <- function(m) {
    l <- readLines(file.path(d, paste0("juez_", m, ".jsonl")))
    j <- lapply(l[nzchar(l)], jsonlite::fromJSON)
    setNames(lapply(j, `[[`, "juez"), vapply(j, `[[`, "", "id"))
}
pruebas <- function(id, juez) {
    p <- do.call(rbind, lapply(cand[[id]], function(c) data.frame(
        id = c$id, src = c$src, fecha = c$fecha, texto = c$texto,
        estado = if ("--estado" %in% ac && c$src == "BOE" && !nzchar(c$estado))
            promesa_estado_boe(c$ref) else c$estado,
        cobertura = NA_character_,
        stringsAsFactors = FALSE)))
    if (is.null(juez)) return(p)
    p$cobertura <- "afin"
    k <- match(juez$prueba, p$id)
    if (!is.na(k)) {
        fr <- grepl(.PV_FRUSTRADA, p$estado[k], perl = TRUE)
        p$cobertura[k] <- switch(juez$veredicto, cumplida = "total",
            parcial = "parte", incumplida = if (fr) "total" else "afin",
            "afin")
    }
    p
}
medir <- function(nombre, juez_all, nc_modelo = FALSE) {
    r <- do.call(rbind, lapply(seq_len(nrow(ref)), function(i) {
        id <- ref$id[i]
        j <- juez_all[[id]]
        com <- if (nc_modelo && j$veredicto == "no_comprobable") FALSE else NULL
        v <- promesa_veredicto(ref$frase[i], pruebas(id, j), com)
        vv <- if (is.na(v$veredicto)) "(pendiente)" else
            if (grepl("^ausencia", v$motivo)) "incumplida_ausencia" else
                v$veredicto
        data.frame(n = ref$n[i], u = ref$origen[i] == "usuario",
            ref = ref$veredicto_ref[i], regla = vv, motivo = v$motivo,
            modelo = if (is.null(j)) NA else
                j$veredicto, stringsAsFactors = FALSE)
    }))
    e <- r$ref == r$regla
    g <- GR[r$ref] == GR[r$regla]
    g[is.na(g)] <- FALSE
    if (any(r$regla == "(pendiente)")) cat(sprintf(
        "%s: %d resueltas sin modelo, %d pendientes de cobertura\n", nombre,
        sum(r$regla != "(pendiente)"), sum(r$regla == "(pendiente)")))
    cat(sprintf("%s: exacto %d/24 agrupado %d/24 | usuario %d/6 y %d/6\n",
        nombre, sum(e), sum(g), sum(e & r$u), sum(g & r$u)))
    if ("-v" %in% commandArgs(TRUE)) print(r[!e, ])
    if (!is.null(r$modelo[1]) && !all(is.na(r$modelo))) {
        em <- r$ref == r$modelo
        cat(sprintf("   (modelo solo: exacto %d/24 agrupado %d/24)\n",
            sum(em), sum(GR[r$ref] == GR[r$modelo])))
    }
    invisible(r)
}
medir("Solo local (cobertura desconocida)", setNames(
    vector("list", 24), ref$id))
medir("Sonnet + regla", leer("sonnet"), TRUE)
medir("Haiku + regla", leer("haiku"), TRUE)

# --cobertura: cobertura por candidata de api_promesas_cobertura.py
# (cobertura_<modelo>.jsonl en el dir de --cand); el veredicto es de la regla
if ("--cobertura" %in% ac) {
    for (m in c("haiku", "sonnet")) {
        l <- readLines(file.path(dc, paste0("cobertura_", m, ".jsonl")))
        j <- lapply(l[nzchar(l)], jsonlite::fromJSON)
        cob <- setNames(lapply(j, `[[`, "res"), vapply(j, `[[`, "", "id"))
        for (vago in c("local", "modelo")) {
            r <- do.call(rbind, lapply(seq_len(nrow(ref)), function(i) {
                id <- ref$id[i]
                p <- pruebas(id, NULL)
                p$cobertura <- "afin"
                cc <- cob[[id]]$candidatas
                if (length(cc)) p$cobertura[match(cc$id, p$id)] <- cc$cobertura
                com <- if (vago == "modelo" && !cob[[id]]$comprobable)
                    FALSE else NULL
                v <- promesa_veredicto(ref$frase[i], p, com)
                data.frame(n = ref$n[i], u = ref$origen[i] == "usuario",
                    ref = ref$veredicto_ref[i], regla = if (grepl("^ausencia", v$motivo))
                    "incumplida_ausencia" else v$veredicto,
                    motivo = v$motivo, prueba = v$prueba,
                    stringsAsFactors = FALSE)
            }))
            e <- r$ref == r$regla
            g <- GR[r$ref] == GR[r$regla]
            cat(sprintf("Cobertura %s + regla (nc %s): exacto %d/24 agrupado",
                m, vago, sum(e)), sprintf("%d/24 | usuario %d/6 y %d/6\n",
                sum(g), sum(e & r$u), sum(g & r$u)))
            if ("-v" %in% ac) print(r[!e, ])
        }
    }
}
