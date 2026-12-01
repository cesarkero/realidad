# =============================================================================
# cooperacion_asignar.R — Reparto de lo «sin asignar» a partir de los proyectos
#
# Regla: regla:coop-asignar-v1 (asistente:claude, sin verificar). Reglas
# públicas y
# editables en modelo/cooperacion/: asignar_sector.csv, asignar_pais.csv,
# sin_destino.csv.
# Prioridad: 1) lo que trae la fuente (IATI de la AECID: sector, país y región;
# columna
# «País» del BOE), 2) regla de nombre sobre el texto del proyecto y la entidad,
# 3) sin asignar. Lo que es de verdad multilateral, sin destino a un país o
# gasto
# administrativo lleva su propia etiqueta (tipo sin_destino), no se envía a un
# país.
# No se reparte el agregado de la OCDE: se clasifican los proyectos y se publica
# cuánto
# cubren frente a ese agregado. Importes en euros (BOE: importe de la partida;
# IATI:
# compromisos por año de la transacción, repartidos por el porcentaje de cada
# sector o país).
# =============================================================================

.coop_ra <- function(f) utils::read.csv(file.path("modelo/cooperacion", f),
    stringsAsFactors = FALSE, encoding = "UTF-8", colClasses = "character")
# minúsculas, sin tildes ni signos (no usa .coop_norm: esta quita las mayúsculas
# antes de pasar a minúsculas)
.coop_norm2 <- function(x) trimws(gsub("[^a-z0-9]+", " ",
    tolower(iconv(ifelse(is.na(x), "", x), to = "ASCII//TRANSLIT"))))

# Primera regla (por orden) del campo dado que casa; devuelve la fila o NULL
.coop_regla1 <- function(r, campo, texto) {
    r <- r[r$campo == campo, , drop = FALSE]
    for (i in seq_len(nrow(r))) if (grepl(r$patron[i], texto,
        perl = TRUE)) return(r[i, , drop = FALSE])
    NULL
}

.coop_sector_info <- function() {
    sec <- utils::read.csv("modelo/cooperacion/sectores.csv",
        stringsAsFactors = FALSE, encoding = "UTF-8", colClasses = "character")
    esp <- .coop_ra("sin_destino.csv")
    data.frame(codigo = c(sec$codigo[sec$codigo != "998"], esp$codigo),
        nombre = c(sec$sector[sec$codigo != "998"], esp$etiqueta),
        tipo = c(rep("sector", sum(sec$codigo != "998")), esp$tipo),
        stringsAsFactors = FALSE)
}

# Sector de una partida del BOE: lista(codigo, regla). Sin regla: 998 (sin
# asignar)
.coop_sector_boe <- function(proyecto, benef, categoria, R) {
    s <- R[R$campo %in% c("categoria", "proyecto", "beneficiario"), ]
    tx <- list(categoria = .coop_norm2(categoria),
        proyecto = .coop_norm2(proyecto), beneficiario = .coop_norm2(benef))
    for (i in seq_len(nrow(s))) {
        t <- tx[[s$campo[i]]]
        if (nzchar(t) &&
                grepl(s$patron[i], t,
                    perl = TRUE)) return(list(codigo = s$codigo[i],
                        regla = s$id[i]))
    }
    list(codigo = "998", regla = NA_character_)
}

# Países buscables en texto: nombres de la capa del mapa (solo receptores del
# CAD) + alias del CSV
.coop_pais_pool <- function(P, mapa_nom, validos) {
    al <- P[P$campo == "texto" & P$iso %in% validos, ]
    imp <- data.frame(patron = paste0("\\b", .coop_norm2(unname(mapa_nom)),
        "\\b"), iso = names(mapa_nom), nombre = unname(mapa_nom),
        stringsAsFactors = FALSE)
    imp <- imp[imp$iso %in% validos, ]
    rbind(imp,
        data.frame(patron = paste0("\\b(", al$patron, ")\\b"), iso = al$iso,
            nombre = al$nombre, stringsAsFactors = FALSE))
}

# Países que aparecen en un texto normalizado (se descartan los contenidos en
# otro más largo)
.coop_paises_en <- function(t, pool) {
    if (!nzchar(t)) return(character(0))
    ini <- fin <- integer(0)
    iso <- character(0)
    for (i in seq_len(nrow(pool))) {
        m <- gregexpr(pool$patron[i], t, perl = TRUE)[[1]]
        if (m[1] > 0) { ini <- c(ini, m)
            fin <- c(fin, m + attr(m, "match.length") - 1L)
            iso <- c(iso, rep(pool$iso[i], length(m))) }
    }
    if (!length(iso)) return(character(0))
    keep <- vapply(seq_along(iso),
        function(i) !any(ini <= ini[i] & fin >= fin[i] & (fin - ini) >
            (fin[i] - ini[i])), TRUE)
    unique(iso[keep])
}

# Destino de una partida del BOE: lista(tipo, iso, nombre, origen, regla)
.coop_pais_boe <- function(pa, proyecto, benef, P, pool, nombre_iso) {
    hit <- function(iso, tipo, nom, origen, regla) list(tipo = tipo, iso = iso,
        nombre = nom, origen = origen, regla = regla)
    desde_texto <- function(t, origen, regla0) {
        z <- .coop_paises_en(t, pool)
        if (length(z) ==
                1) return(hit(z, "pais", nombre_iso[[z]], origen, regla0))
        if (length(z) >
                1) return(hit("VAR", "region", "Varios países", origen, regla0))
        NULL
    }
    if (!is.na(pa) && nzchar(trimws(pa))) {
        n <- .coop_norm2(pa)
        r <- .coop_regla1(P, "pa", n)
        if (!is.null(r) && r$tipo !=
                "sin_asignar") return(hit(r$id, r$tipo, r$nombre, "f", r$id))
        if (is.null(r)) { h <- desde_texto(n, "f", "pa")
            if (!is.null(h)) return(h) }
    }
    h <- desde_texto(.coop_norm2(proyecto), "r", "texto-proyecto")
    if (!is.null(h)) return(h)
    h <- desde_texto(.coop_norm2(benef), "r", "texto-entidad")
    if (!is.null(h)) return(h)
    hit("998", "sin_asignar", "Sin asignar", "n", NA_character_)
}

# --- IATI de la AECID ---------------------------------------------------------
# Devuelve data.frame(anio, dim, codigo, nombre, tipo, origen = "f", importe,
# act)
.coop_iati <- function(S, P, nombre_iso, iso2_3) {
    f <- file.path(.coop_dir(), "iati", "aecid-activity.xml")
    if (!file.exists(f)) return(NULL)
    x <- xml2::read_xml(f)
    acts <- xml2::xml_find_all(x, "//iati-activity")
    filas <- list()
    for (a in acts) {
        id <- xml2::xml_text(xml2::xml_find_first(a, "iati-identifier"))
        tr <- xml2::xml_find_all(a, "transaction[transaction-type/@code='2']")
        if (!length(tr)) next
        anio <- as.integer(substr(xml2::xml_attr(xml2::xml_find_first(tr,
            "transaction-date"), "iso-date"), 1, 4))
        val <- as.numeric(xml2::xml_text(xml2::xml_find_first(tr, "value")))
        cur <- xml2::xml_attr(xml2::xml_find_first(tr, "value"), "currency")
        cur[is.na(cur)] <- "EUR"
        # solo euros (todas lo son en el archivo actual)
        if (any(cur != "EUR")) next
        imp <- tapply(val, anio, sum)
        reparto <- function(nodos, codigo_de) {
            if (!length(nodos)) return(NULL)
            p <- suppressWarnings(as.numeric(xml2::xml_attr(nodos,
                "percentage")))
            p[is.na(p)] <- 100 / length(nodos)
            data.frame(cod = codigo_de(nodos), w = p / sum(p),
                stringsAsFactors = FALSE)
        }
        sc <- reparto(xml2::xml_find_all(a,
            "sector[not(@vocabulary) or @vocabulary='1']"),
            function(n) xml2::xml_attr(n, "code"))
        rc <- xml2::xml_find_all(a, "recipient-country")
        if (length(rc)) {
            pc <- reparto(rc, function(n) xml2::xml_attr(n, "code"))
        } else {
            pc <- reparto(xml2::xml_find_all(a, "recipient-region"),
                function(n) paste0("R", xml2::xml_attr(n, "code")))
        }
        for (k in seq_along(imp)) {
            if (!is.null(sc)) for (j in seq_len(nrow(sc))) {
                r <- NULL
                for (i in seq_len(nrow(S))) if (S$campo[i] == "iati" &&
                        grepl(S$patron[i], sc$cod[j], perl = TRUE)) {
                    r <- S$codigo[i]
                    break }
                filas[[length(filas) +
                    1]] <- data.frame(anio = as.integer(names(imp)[k]),
                        dim = "sector", codigo = if (is.null(r)) "998" else r,
                        iso = NA_character_, importe = imp[[k]] * sc$w[j],
                        act = id, stringsAsFactors = FALSE)
            }
            if (!is.null(pc)) for (j in seq_len(nrow(pc))) {
                cod <- pc$cod[j]
                tipo <- "pais"
                nom <- NA_character_
                if (startsWith(cod, "R")) {
                    r <- .coop_regla1(P, "iati_region", sub("^R", "", cod))
                    if (is.null(r)) { tipo <- "region"
                        nom <- paste0("Región ", sub("^R", "", cod)) } else {
                            tipo <- r$tipo
                            nom <- r$nombre }
                    cod <- cod
                } else {
                    i3 <- unname(iso2_3[cod])
                    if (is.na(i3)) { r <- .coop_regla1(P, "iso2", cod)
                        i3 <- if (is.null(r)) NA_character_ else r$iso }
                    if (is.na(i3)) { tipo <- "sin_asignar"
                        nom <- paste0("País ", cod)
                        cod <- "998" } else { cod <- i3
                            nom <- nombre_iso[[i3]] %||% i3 }
                }
                filas[[length(filas) +
                    1]] <- data.frame(anio = as.integer(names(imp)[k]),
                        dim = "pais", codigo = cod, iso = tipo,
                        importe = imp[[k]] * pc$w[j], act = id, nombre_p = nom,
                        stringsAsFactors = FALSE)
            }
        }
    }
    d <- do.call(rbind,
        lapply(filas, function(z) {
            if (!"nombre_p" %in% names(z)) z$nombre_p <- NA_character_
            z }))
    d
}

# `%||%` está definido en R/registro.R (una sola definición en el paquete).

# --- Reparto completo ---------------------------------------------------------
# f: partidas del BOE (con ben, proyecto, pais, importe, doc, fecha, categoria)
# ya filtradas
# o: lista de .coop_oecd(); mapa: features del mapa. Devuelve list(partidas,
# resumen)
.coop_asignacion <- function(f, o, mapa, dir = "web/datos") {
    S <- .coop_ra("asignar_sector.csv")
    S <- S[order(as.integer(S$orden)), ]
    P <- .coop_ra("asignar_pais.csv")
    P <- P[order(as.integer(P$orden)), ]
    info <- .coop_sector_info()
    validos <- unique(o$pais$iso)
    mapa_nom <- stats::setNames(vapply(mapa, function(x) x$properties$n, ""),
        vapply(mapa, function(x) x$properties$iso, ""))
    nombre_iso <- as.list(mapa_nom)
    for (i in seq_len(nrow(P))) if (P$tipo[i] == "pais" && nzchar(P$iso[i]) &&
            is.null(nombre_iso[[P$iso[i]]])) nombre_iso[[P$iso[i]]] <- P$nombre[
                i]
    for (iso in setdiff(validos, names(nombre_iso))) if (
                !is.na(o$nombres[iso])) nombre_iso[[iso]] <- unname(
                    o$nombres[iso])
    pool <- .coop_pais_pool(P, mapa_nom, validos)
    # ISO2 -> ISO3 con el geojson archivado
    gj <- jsonlite::read_json(
        "fuentes/COOPERACION/mapa/ne_110m_admin_0_countries.geojson")$features
    iso2_3 <- stats::setNames(vapply(gj, function(z) { p <- z$properties
        if (p$ISO_A3 %in% c("-99", NA)) p$ADM0_A3 else p$ISO_A3 }, ""),
        vapply(gj, function(z) { p <- z$properties
            a <- if (p$ISO_A2 %in% c("-99", NA)) p$ISO_A2_EH else p$ISO_A2
            a }, ""))

    # BOE
    sec <- lapply(seq_len(nrow(f)),
        function(i) .coop_sector_boe(f$proyecto[i], f$ben[i], f$categoria[i],
            S))
    pai <- lapply(seq_len(nrow(f)),
        function(i) .coop_pais_boe(f$pais[i], f$proyecto[i], f$ben[i], P, pool,
            nombre_iso))
    f$s_cod <- vapply(sec, `[[`, "", "codigo")
    f$s_regla <- vapply(sec, function(z) z$regla %||% NA_character_, "")
    f$p_tipo <- vapply(pai, `[[`, "", "tipo")
    f$p_iso <- vapply(pai, `[[`, "", "iso")
    f$p_nom <- vapply(pai, `[[`, "", "nombre")
    f$p_ori <- vapply(pai, `[[`, "", "origen")
    f$p_regla <- vapply(pai, function(z) z$regla %||% NA_character_, "")
    f$anio <- as.integer(substr(f$fecha, 1, 4))
    nom_s <- stats::setNames(info$nombre, info$codigo)
    tip_s <- stats::setNames(info$tipo, info$codigo)

    # IATI
    it <- tryCatch(.coop_iati(S, P, nombre_iso, iso2_3), error = function(e) {
        message("IATI: ", conditionMessage(e))
        NULL })

    # Agregados por año
    anios <- sort(unique(c(f$anio, it$anio)))
    agr <- function(df, clave, nombre, tipo) {
        if (is.null(df) || !nrow(df)) return(list())
        k <- unique(df[[clave]])
        lapply(k, function(c) { z <- df[df[[clave]] == c, ]
            list(c = c, n = nombre(z), t = tipo(z),
                f = round(sum(z$imp[z$ori == "f"]), 2),
                r = round(sum(z$imp[z$ori == "r"]), 2),
                x = round(sum(z$imp[z$ori == "n"]), 2),
                np = length(unique(z$id))) })
    }
    anual <- lapply(anios, function(a) {
        b <- f[f$anio == a, ]
        i <- if (is.null(it)) NULL else it[it$anio == a, ]
        # sectores
        ds <- rbind(
            if (nrow(b)) data.frame(cod = b$s_cod, imp = b$importe,
                ori = ifelse(b$s_cod == "998", "n", "r"),
                id = paste0("b", seq_len(nrow(b)), b$doc),
                stringsAsFactors = FALSE),
            if (!is.null(i) && nrow(i[i$dim == "sector", ])) {
                z <- i[i$dim == "sector", ]
                data.frame(cod = z$codigo, imp = z$importe,
                    ori = ifelse(z$codigo == "998", "n", "f"), id = z$act,
                    stringsAsFactors = FALSE) })
        dp <- rbind(
            if (nrow(b)) data.frame(cod = b$p_iso, nom = b$p_nom,
                tip = b$p_tipo, imp = b$importe, ori = b$p_ori,
                id = paste0("b", seq_len(nrow(b)), b$doc),
                stringsAsFactors = FALSE),
            if (!is.null(i) && nrow(i[i$dim == "pais", ])) {
                z <- i[i$dim == "pais", ]
                data.frame(cod = z$codigo, nom = z$nombre_p, tip = z$iso,
                    imp = z$importe,
                    ori = ifelse(z$iso == "sin_asignar", "n", "f"), id = z$act,
                    stringsAsFactors = FALSE) })
        ds$ori[ds$ori == "f" & FALSE] <- "f"
        list(a = a,
            boe = list(n = nrow(b), eur = round(sum(b$importe), 2)),
            iati = list(n = if (is.null(i)) 0L else length(unique(i$act)),
                eur = if (is.null(i)) 0 else round(sum(i$importe[i$dim ==
                    "sector"]), 2)),
            sector = if (is.null(ds)) list() else {
                names(ds)[names(ds) == "cod"] <- "clave"
                lapply(agr(ds, "clave", function(z) nom_s[[z$clave[1]]],
                    function(z) tip_s[[z$clave[1]]]), identity) },
            pais = if (is.null(dp)) list() else {
                dp$clave <- ifelse(dp$tip == "sin_asignar", "998", dp$cod)
                agr(dp, "clave", function(z) z$nom[1], function(z) z$tip[1]) })
    })
    # IATI: nombre del código de país/ región ya viene en nombre_p; para el BOE,
    # p_nom
    # Cuadre con la OCDE (se informa, no se corrige)
    sp <- tapply(o$pais$musd, o$pais$anio, sum)
    cuadre <- lapply(anios, function(a) {
        ch <- as.character(a)
        s <- o$sector[o$sector$anio == a, ]
        list(a = a, oecd_sector_musd = round(sum(s$musd), 2),
            oecd_sin_sector_musd = round(sum(s$musd[s$codigo == "998"]), 2),
            oecd_paises_musd = if (ch %in% names(sp)) round(unname(sp[ch]),
                2) else NULL,
            oecd_bilateral_musd = if (ch %in%
                    names(o$dpgc)) round(unname(o$dpgc[ch]), 2) else NULL)
    })
    list(partidas = f[,
        c("s_cod", "s_regla", "p_tipo", "p_iso", "p_nom", "p_ori", "p_regla")],
        anual = anual, cuadre = cuadre,
        reglas = list(nombre = "regla:coop-asignar-v1",
            autoria = "asistente:claude", estado = "sin verificar",
            iati_actividades = if (is.null(it)) 0L else length(unique(it$act))))
}

# --- Señalados de la fuente declarada: cruce con el IATI archivado
# ----------------
# Devuelve una lista por fila de senalamientos.csv; si trae iati_id, añade lo
# leído del IATI
# (título, entidad, país, compromisos, sha256 del archivo). Lo del cruce es
# propuesta de asistente:claude.
.coop_senalados_items <- function(cam) {
    if (is.null(cam) || !nrow(cam)) return(list())
    f <- file.path(.coop_dir(), "iati", "aecid-activity.xml")
    x <- if (file.exists(f)) xml2::read_xml(f) else NULL
    sha <- if (!is.null(x)) unname(.coop_sha(f)) else NA_character_
    lapply(seq_len(nrow(cam)), function(i) {
        z <- cam[i, ]
        e <- list(u = z$enlace, f = z$fecha, p = z$proyecto_o_partida,
            d = z$que_dice, c = z$cruce, n = z$nota, fp = z$fuente_primaria,
            a = z$aportado_por)
        if (!is.null(x) && nzchar(z$iati_id)) {
            a <- xml2::xml_find_first(x,
                sprintf("//iati-activity[iati-identifier='%s']", z$iati_id))
            if (!inherits(a, "xml_missing")) {
                tr <- xml2::xml_find_all(a,
                    "transaction[transaction-type/@code='2']")
                imp <- sum(as.numeric(xml2::xml_text(xml2::xml_find_first(tr,
                    "value"))))
                ent <- xml2::xml_text(xml2::xml_find_first(a,
                    "participating-org[@role='4']/narrative"))
                e$iati <- list(id = z$iati_id,
                    t = xml2::xml_text(xml2::xml_find_first(a,
                        "title/narrative")), e = ent,
                    pa = xml2::xml_attr(xml2::xml_find_all(a,
                        "recipient-country"), "code"), i = round(imp, 2),
                    sha = sha)
            }
        }
        e
    })
}
