# =============================================================================
# activos.R  —  VERDAD: personas sin cargo con gran altavoz («activos»)
#
# Lista pública en modelo/verdad/activos.csv. activos_cargar() da de alta a
# quien no esté en la base (ente persona) y devuelve sus ids; la exportación
# los marca como `activo` en personas.json y el desplegable de VERDAD los
# enseña en el ámbito «Activos». La persona al azar sigue saliendo solo de los
# políticos de la legislatura en curso.
# =============================================================================

#' Dar de alta a los «activos» de modelo/verdad/activos.csv
#' @export
activos_cargar <- function(con, csv = "modelo/verdad/activos.csv") {
    a <- utils::read.csv(csv, stringsAsFactors = FALSE, encoding = "UTF-8")
    if (!nrow(a)) return(invisible(character(0)))
    ids <- vapply(seq_len(nrow(a)), function(i) {
        e <- DBI::dbGetQuery(con,
            paste0("SELECT id FROM ente WHERE tipo = 'persona' AND lower(",
                "nombre) = lower(?)"), params = list(a$nombre[i]))
        if (nrow(e)) return(e$id[1])
        id <- alta_ente(con, "persona", a$nombre[i], descripcion = a$motivo[i])
        .historial(con, "ente", id, "alta_activo",
            list(anadido_por = a$anadido_por[i], csv = csv))
        id
    }, "")
    message(sprintf("Activos: %d en la lista", length(ids)))
    invisible(stats::setNames(ids, a$nombre))
}

# =============================================================================
# Censo de perfiles mediáticos. Sin descargas nuevas: une lo que ya está
# archivado en un rastro por persona (regla:perfil-mediatico-v1):
#   - contertulios habituales de Activos (tertulias_habituales());
#   - firmas de columnas y tribunas de OPINIÓN (tabla columna);
#   - presentadores de modelo/hechos/presentadores.csv y
#     modelo/tertulias/presentadores.csv;
#   - la lista de activos de VERDAD (modelo/verdad/activos.csv);
#   - personas del extracto local de Wikidata con ocupación de medios y
#     nacionalidad española, o con empleador o «miembro de» un medio español
#     (perfil_mediatico_wikidata(), R/perfil_mediatico_wikidata.R →
#     fuentes/PERFIL_MEDIATICO/);
#   - sus cuentas de X, Bluesky y YouTube (Wikidata P2002, P12361, P2397)
#     que ya están en la base (canales, publicaciones archivadas);
#   - las menciones en HOY (pieza_ente, publicacion_ente) de quien es persona de
#     la base.
# Identidad: por QID; si no hay, por persona de la base; si no, por nombre
# exacto (sin tildes ni mayúsculas). Un nombre se une a un QID de Wikidata
# solo si lleva a una única persona del censo de Wikidata y, además, el
# nombre es poco frecuente (INE < 1), o es único entre todas las personas
# españolas de Wikidata, o comparten medio. Los «no» de
# modelo/tertulias/identidad.csv y la muerte antes de la primera aparición
# lo impiden. Solo nombres de pila: fuera. Nada lo decide un modelo.
# =============================================================================

.PM_DIR <- "fuentes/PERFIL_MEDIATICO"
# fuentes en que la persona sale con un papel propio en un medio (lo archivado
# por el proyecto)
.PM_BLUESKY_BIO <- FALSE
# biografías de Bluesky con papel de medios (regla:bio-bluesky-v1)
.PM_FUENTES_REDES <- "Bluesky (biografía, sin verificar)"
.PM_FUENTES_MEDIOS <- c("Activos", "Activos (apariciones sueltas)", "OPINAN",
    "presentadores (DICEN)", "presentadores (Activos)",
    "lista de activos (HACEN)")

# Nombre de medio canónico (modelo/metapolitica/medios_equivalencias.csv)
.pm_medio <- function(x, eq = NULL) {
    eq <- eq %||%
        utils::read.csv(file.path(.raiz(), "modelo", "metapolitica",
            "medios_equivalencias.csv"),
        colClasses = "character", encoding = "UTF-8"
    )
    n <- .vin_norm(x)
    out <- x
    for (k in seq_len(nrow(eq))) {
        h <- !is.na(n) & grepl(eq$patron[k], n, perl = TRUE)
        out[h] <- eq$medio[k]
    }
    out
}

# Wikidata: personas de los medios del extracto
# (perfil_mediatico_wikidata(), R/perfil_mediatico_wikidata.R)
.pm_wikidata <- function(dir = .PM_DIR) {
    ruta <- file.path(.raiz(), dir, "personas_medios.tsv")
    if (!file.exists(ruta)) return(NULL)
    utils::read.delim(ruta, colClasses = "character", encoding = "UTF-8",
        quote = "", na.strings = "")
}

# Una cadena «QID~etiqueta~desde~hasta|…» a data.frame
.pm_partes <- function(qid, s) {
    k <- !is.na(s) & nzchar(s)
    if (!any(k)) return(data.frame(qid = character(0), v = character(0),
        etiqueta = character(0), desde = character(0), hasta = character(0)))
    p <- strsplit(s[k], "|", fixed = TRUE)
    x <- do.call(rbind,
        lapply(strsplit(unlist(p), "~", fixed = TRUE),
            function(z) c(z, "", "", "")[1:4]))
    data.frame(
        qid = rep(qid[k], lengths(p)), v = x[, 1], etiqueta = x[, 2],
        desde = ifelse(nzchar(x[, 3]), substr(x[, 3], 1, 10), NA),
        hasta = ifelse(nzchar(x[, 4]), substr(x[, 4], 1, 10), NA)
    )
}

#' Censo de perfiles mediáticos (rastro por persona en las fuentes archivadas)
#'
#' @param habituales salida de tertulias_habituales() (para no repetirla)
#' @return list(rastro = una fila por persona, medio, papel y fuente;
#'   personas = una fila por persona con su resumen; wd = tabla de Wikidata)
#' @export
perfil_mediatico <- function(con, habituales = NULL, dir = .PM_DIR) {
    a <- habituales %||% tertulias_habituales(con)
    eq <- utils::read.csv(file.path(.raiz(), "modelo", "metapolitica",
        "medios_equivalencias.csv"), colClasses = "character",
        encoding = "UTF-8")
    R <- list()
    fila <- function(nombre, medio, papel, fuente, desde = NA, hasta = NA,
        n = NA, url = NA, ente_id = NA, qid = NA, detalle = NA)
        data.frame(
            nombre = nombre, medio = medio, papel = papel, fuente = fuente,
            desde = substr(desde, 1, 10), hasta = substr(hasta, 1, 10),
            n = as.integer(n), url = url, ente_id = ente_id, qid = qid,
            detalle = detalle, stringsAsFactors = FALSE
        )
    # 1. Activos
    if (!is.null(a) && nrow(a))
        R$activos <- fila(a$nombre, a$medio, "contertulio", "Activos", a$desde,
            a$hasta, a$dias, NA, a$ente_id, NA, a$programa)
    # 1b. Apariciones sueltas (1 o 2 días en la lista de la mesa o del programa,
    # por debajo del umbral de habitual; sin persona de la base): perfiles de
    # medios, no contertulios. Fuera lo que no tiene al menos dos palabras o es
    # solo nombres de pila («Mari Paz») (regla:aparicion-suelta-v1).
    su <- attr(a, "sueltos")
    if (!is.null(su) && nrow(su)) {
        ine1 <- .vin_ine("fuentes/VINCULOS")
        su <- su[vapply(.vin_tokens(su$nombre), length, 0L) >= 2 &
            !.vin_solo_pila(su$nombre, ine1), ]
        if (nrow(su)) R$sueltos <- fila(
            su$nombre, su$medio, "aparición suelta (menos de 3 días en un año)",
            "Activos (apariciones sueltas)",
            su$desde, su$hasta, su$dias, NA, NA, NA, su$programa
        )
    }
    # 2. OPINIÓN: firmas personales (no editoriales ni firmas del medio)
    co <- DBI::dbGetQuery(con, "SELECT medio, autor, ente_id,
            COALESCE(substr(fecha, 1, 10), substr(descubierto_en, 1, 10)) AS
            dia, url
        FROM columna
        WHERE autor IS NOT NULL")
    co <- co[!.firma_institucional(co$autor, co$medio), ]
    co$autor <- trimws(gsub("\\s+", " ", co$autor))
    # la persona de la base que OPINIÓN da a una firma solo vale si el nombre
    # es poco frecuente (INE < 1) o es el nombre completo de la base, y no
    # choca con identidad.csv ni con la muerte antes de la columna
    if (any(!is.na(co$ente_id))) {
        ine0 <- .vin_ine("fuentes/VINCULOS")
        en <- DBI::dbGetQuery(con,
            sprintf("SELECT id, nombre FROM ente WHERE id IN (%s)",
                .lista_sql(unique(stats::na.omit(co$ente_id)))))
        rv0 <- utils::read.csv(file.path(.raiz(), "modelo", "tertulias",
            "identidad.csv"), colClasses = "character", encoding = "UTF-8")
        k <- which(!is.na(co$ente_id))
        h <- vapply(co$autor[k], .vin_homonimos, 0, ine = ine0)
        completo <- .vin_norm(co$autor[k]) ==
            .vin_norm(en$nombre[match(co$ente_id[k], en$id)])
        no <- paste(co$autor[k], co$ente_id[k]) %in%
            paste(rv0$nombre, rv0$ente_id)[rv0$decision == "no"]
        mal <- !(h < 1 | completo) | no |
            .rechazo_cruce(con, co$autor[k], co$ente_id[k], co$dia[k],
                rep("firma", length(k)), co$medio[k])
        co$ente_id[k[mal]] <- NA
    }
    if (nrow(co)) {
        g <- split(co, paste(co$autor, co$medio, sep = "\r"))
        R$opinion <- do.call(rbind, lapply(g, function(x) {
            x <- x[order(x$dia, decreasing = TRUE), ]
            fila(
                x$autor[1], x$medio[1], "columnista", "OPINAN", min(x$dia),
                max(x$dia), nrow(x), x$url[1],
                x$ente_id[!is.na(x$ente_id)][1] %||% NA
            )
        }))
    }
    # 3. Presentadores
    ph <- utils::read.csv(file.path(.raiz(), "modelo", "hechos",
        "presentadores.csv"), colClasses = "character", encoding = "UTF-8")
    if (nrow(ph)) {
        ca <- DBI::dbGetQuery(con, sprintf("SELECT c.id, c.nombre AS programa,
                COALESCE(m.nombre, c.nombre) AS medio, (SELECT
                MIN(substr(publicado_en, 1, 10)) FROM pieza WHERE canal_id =
                c.id) AS desde, (SELECT MAX(substr(publicado_en, 1, 10)) FROM
                pieza WHERE canal_id = c.id) AS hasta
            FROM canal c
            LEFT JOIN ente m ON m.id = c.ente_id
            WHERE c.id IN (%s)", .lista_sql(unique(ph$canal_id))))
        k <- match(ph$canal_id, ca$id)
        R$pres_h <- fila(ph$nombre, ca$medio[k], "presentador",
            "presentadores (DICEN)", ca$desde[k], ca$hasta[k], NA, NA, NA, NA,
            ca$programa[k])
    }
    pt <- utils::read.csv(file.path(.raiz(), "modelo", "tertulias",
        "presentadores.csv"), colClasses = "character", encoding = "UTF-8")
    if (nrow(pt)) R$pres_t <- fila(
        pt$nombre, sub("^.*\\(([^)]+)\\)\\s*$", "\\1", pt$programa),
        "presentador", "presentadores (Activos)",
        NA, NA, NA, NA, NA, NA, sub("\\s*\\([^)]+\\)\\s*$", "", pt$programa)
    )
    # 4. Lista de activos de VERDAD
    av <- file.path(.raiz(), "modelo", "verdad", "activos.csv")
    if (file.exists(av)) {
        x <- utils::read.csv(av, colClasses = "character", encoding = "UTF-8")
        if (nrow(x)) R$verdad <- fila(
            x$nombre, NA, "activo con altavoz", "lista de activos (HACEN)",
            x$anadido_en, NA, NA,
            ifelse(nzchar(x$fuente_url), x$fuente_url, NA), NA, NA, x$motivo
        )
    }
    # 5. Wikidata
    w <- .pm_wikidata(dir)
    if (!is.null(w)) {
        m <- .pm_partes(w$qid, w$medios)
        k <- match(m$qid, w$qid)
        R$wd_medio <- fila(
            w$etiqueta[k], m$etiqueta, "plantilla o colaboración", "Wikidata",
            m$desde, m$hasta, NA,
            paste0("https://www.wikidata.org/wiki/", m$qid), NA, m$qid,
            "P108/P463"
        )
        s <- w[!w$qid %in% m$qid, ]
        R$wd_ocup <- fila(
            s$etiqueta, NA,
            ifelse(is.na(s$ocupaciones), "plantilla o colaboración",
                sub("\\|.*$", "", s$ocupaciones)), "Wikidata",
            NA, NA, NA, paste0("https://www.wikidata.org/wiki/", s$qid), NA,
            s$qid, "P106"
        )
    }
    # 6. Biografías de Bluesky con papel de medios
    #   (R/bluesky_perfiles.R; regla:bio-bluesky-v1, sin
    #   verificar)
    bb <- file.path(.raiz(), dir, "bluesky", "bio_clasificada.tsv")
    # retirado de la vista y de la exportación pública por poco fiable; para
    # volver, .PM_BLUESKY_BIO <- TRUE
    if (isTRUE(.PM_BLUESKY_BIO) && file.exists(bb)) {
        b <- utils::read.delim(bb, colClasses = "character", encoding = "UTF-8",
            quote = "", na.strings = "")
        b <- b[!is.na(b$nombre) & grepl("\\s", trimws(b$nombre)), ]
        R$bluesky <- fila(
            trimws(gsub("[^[:alpha:] .'’-]", "", b$nombre)),
            ifelse(is.na(b$medio_en_bio), NA, b$medio_en_bio), b$papel,
            .PM_FUENTES_REDES,
            NA, NA, NA, paste0("https://bsky.app/profile/", b$handle), NA, NA,
            b$handle
        )
    }
    r <- do.call(rbind, R)
    rownames(r) <- NULL
    r$medio <- ifelse(is.na(r$medio), NA, .pm_medio(r$medio, eq))
    r$nombre <- .alias_nombre(trimws(gsub("\\s+", " ", r$nombre)))
    # fuera lo que no es un nombre de persona
    ine <- .vin_ine("fuentes/VINCULOS")
    tok <- .vin_tokens(r$nombre)
    malo <- vapply(tok, function(t) length(t) < 2 || any(t %in% .VIN_NO_NOMBRE),
        NA) | .vin_solo_pila(r$nombre, ine)
    malo[!is.na(r$qid)] <- FALSE # la etiqueta de Wikidata es de una persona
    r <- r[!malo, ]
    r$norm <- .vin_norm(r$nombre)

    # --- Identidad ------------------------------------------------------------
    eq_ente <- DBI::dbGetQuery(con,
        paste0("SELECT id, wikidata_qid FROM ente WHERE tipo = 'persona' AND ",
            "wikidata_qid IS NOT NULL"))
    k <- is.na(r$qid) & !is.na(r$ente_id)
    r$qid[k] <- eq_ente$wikidata_qid[match(r$ente_id[k], eq_ente$id)]
    r$como <- ifelse(!is.na(r$qid),
        ifelse(r$fuente == "Wikidata", "Wikidata",
            "QID de la persona de la base"), NA)
    rv <- utils::read.csv(file.path(.raiz(), "modelo", "tertulias",
        "identidad.csv"), colClasses = "character", encoding = "UTF-8")
    no_q <- paste(rv$nombre, rv$qid)[rv$decision == "no" & nzchar(rv$qid)]
    if (!is.null(w)) {
        # índice nombre → QID del censo de Wikidata (etiqueta y alias)
        al <- strsplit(ifelse(is.na(w$alias), "", w$alias), "|", fixed = TRUE)
        ix <- unique(data.frame(norm = .vin_norm(c(w$etiqueta, unlist(al))),
            qid = c(w$qid, rep(w$qid, lengths(al)))))
        ix <- ix[nzchar(ix$norm), ]
        uno <- tapply(ix$qid, ix$norm,
            function(z) if (length(unique(z)) == 1) z[1] else NA_character_)
        # unicidad entre todas las personas españolas de Wikidata
        pn <- .wd_personas_nombres()
        pn <- pn[pn$espana == "1", ]
        pal <- strsplit(ifelse(is.na(pn$alias), "", pn$alias), "|",
            fixed = TRUE)
        tod <- data.frame(norm = .vin_norm(c(pn$etiqueta_es, unlist(pal))),
            qid = c(pn$qid, rep(pn$qid, lengths(pal))))
        tod <- tod[tod$norm %in% names(uno), ]
        tod <- unique(tod)
        n_es <- table(tod$norm)
        wm <- .pm_partes(w$qid, w$medios)
        wm$medio <- .pm_medio(wm$etiqueta, eq)
        hom <- stats::setNames(vapply(unique(r$nombre[is.na(r$qid)]),
            .vin_homonimos, 0, ine = ine), unique(r$nombre[is.na(r$qid)]))
        primera <- tapply(r$desde, r$norm,
            function(z) suppressWarnings(min(z, na.rm = TRUE)))
        for (i in which(is.na(r$qid))) {
            q <- uno[r$norm[i]]
            if (is.null(q) || is.na(q)) next
            if (paste(r$nombre[i], q) %in% no_q) next
            mu <- w$muerte[match(q, w$qid)]
            if (!is.na(mu) && is.finite(nchar(primera[r$norm[i]])) &&
                !is.na(primera[r$norm[i]]) && mu < primera[r$norm[i]]) next
            raro <- hom[[r$nombre[i]]] < 1
            unico <- isTRUE(n_es[r$norm[i]] == 1)
            mismo_medio <- r$medio[i] %in% wm$medio[wm$qid == q] &&
                !is.na(r$medio[i])
            if (!(raro || unico || mismo_medio)) next
            r$qid[i] <- q
            r$como[i] <- c("nombre poco frecuente (INE < 1)",
                "único en Wikidata con ese nombre",
                "mismo medio en Wikidata")[which(c(raro, unico,
                    mismo_medio))[1]]
        }
    }
    # mismo nombre sin QID que una fila con QID: se une si ese nombre lleva a un
    # solo QID
    nq <- tapply(r$qid, r$norm, function(z) {
        z <- unique(z[!is.na(z)])
        if (length(z) == 1) z else NA_character_
    })
    k <- is.na(r$qid) & !is.na(nq[r$norm])
    r$qid[k] <- nq[r$norm[k]]
    r$como[k] <- "mismo nombre que la persona identificada"
    # mismo QID, ente de la base que lo tenga
    k <- !is.na(r$qid) & is.na(r$ente_id)
    r$ente_id[k] <- eq_ente$id[match(r$qid[k], eq_ente$wikidata_qid)]
    r$clave <- ifelse(!is.na(r$qid), r$qid,
        ifelse(!is.na(r$ente_id), r$ente_id, paste0("n:", r$norm)))

    # --- Cuentas en redes (Wikidata) y lo que ya hay de ellas en la base -----
    cu <- NULL
    if (!is.null(w)) {
        q_c <- unique(r$qid[!is.na(r$qid)])
        ww <- w[w$qid %in% q_c, ]
        sp <- function(col, red) {
            k <- !is.na(ww[[col]])
            if (!any(k)) return(NULL)
            p <- strsplit(ww[[col]][k], "|", fixed = TRUE)
            data.frame(qid = rep(ww$qid[k], lengths(p)), red = red,
                cuenta = unlist(p))
        }
        cu <- rbind(sp("x", "x"), sp("bluesky", "bluesky"),
            sp("youtube", "youtube"))
        if (!is.null(cu) && nrow(cu)) {
            can <- DBI::dbGetQuery(con,
                paste0("SELECT plataforma, url, estado FROM canal WHERE ",
                    "plataforma IN ('x', 'bluesky', 'youtube')"))
            can$cuenta <- tolower(sub("^.*/(profile/|channel/)?([^/?#]+)/?$",
                "\\2", can$url))
            cu$canal <- paste(cu$red, tolower(cu$cuenta)) %in%
                paste(can$plataforma, can$cuenta)
            bs <- DBI::dbGetQuery(con, sprintf(
                "SELECT lower(autor_nombre) cuenta, COUNT(*) n,
                        MIN(substr(publicado_en, 1, 10)) desde,
                        MAX(substr(publicado_en, 1, 10)) hasta
                    FROM publicacion
                    WHERE red = 'bluesky' AND lower(autor_nombre) IN (%s)
                    GROUP BY 1",
                .lista_sql(tolower(cu$cuenta[cu$red == "bluesky"]))
            ))
            xp <- DBI::dbGetQuery(con, sprintf(
                paste0("SELECT lower(usuario) cuenta FROM perfil_red WHERE ",
                    "red = 'x' AND lower(usuario) IN (%s)"),
                .lista_sql(tolower(cu$cuenta[cu$red == "x"]))
            ))
            k <- match(tolower(cu$cuenta), bs$cuenta)
            k[cu$red != "bluesky"] <- NA
            cu$publicaciones <- ifelse(is.na(k), 0L, bs$n[k])
            cu$desde <- bs$desde[k]
            cu$hasta <- bs$hasta[k]
            cu$perfil <- cu$red == "x" & tolower(cu$cuenta) %in% xp$cuenta
            en_base <- cu[cu$canal | cu$publicaciones > 0 | cu$perfil, ]
            if (nrow(en_base)) {
                nm <- r$nombre[match(en_base$qid, r$qid)]
                r2 <- fila(
                    nm, NA,
                    paste("cuenta de",
                        c(x = "X", bluesky = "Bluesky",
                            youtube = "YouTube")[en_base$red]), "redes (base)",
                    en_base$desde, en_base$hasta, en_base$publicaciones,
                    c(x = "https://x.com/",
                        bluesky = "https://bsky.app/profile/",
                        youtube = "https://www.youtube.com/channel/")[
                    en_base$red],
                    NA, en_base$qid, en_base$cuenta
                )
                r2$url <- paste0(r2$url, en_base$cuenta)
                r2$norm <- .vin_norm(r2$nombre)
                r2$como <- "Wikidata P2002/P12361/P2397"
                r2$ente_id <- eq_ente$id[match(r2$qid, eq_ente$wikidata_qid)]
                r2$clave <- r2$qid
                r <- rbind(r, r2[, names(r)])
            }
        }
    }
    # --- Menciones en HOY (personas de la base) -------------------------------
    ents <- unique(r$ente_id[!is.na(r$ente_id)])
    if (length(ents)) {
        # solo los canales de medios (los de partidos no son un medio)
        # sin los medios analizados sin mostrar
        hp <- DBI::dbGetQuery(con, sprintf("SELECT pe.ente_id, CASE WHEN m.tipo
                = 'medio' THEN m.nombre END medio, COUNT(*) n,
                MIN(substr(p.publicado_en, 1, 10)) desde,
                MAX(substr(p.publicado_en, 1, 10)) hasta
            FROM pieza_ente pe
            JOIN pieza p ON p.id = pe.pieza_id
            JOIN canal c ON c.id = p.canal_id
            LEFT JOIN ente m ON m.id = c.ente_id
            WHERE pe.ente_id IN (%s)%s
            GROUP BY 1, 2",
            .lista_sql(ents), .sql_mostrable(con, "p.canal_id")))
        hr <- DBI::dbGetQuery(con, sprintf("SELECT pe.ente_id, COUNT(*) n,
                MIN(substr(p.publicado_en, 1, 10)) desde,
                MAX(substr(p.publicado_en, 1, 10)) hasta
            FROM publicacion_ente pe
            JOIN publicacion p ON p.id = pe.publicacion_id
            WHERE pe.ente_id IN (%s)
            GROUP BY 1", .lista_sql(ents)))
        mk <- function(d, medio, fuente) {
            if (!nrow(d)) return(NULL)
            j <- match(d$ente_id, r$ente_id)
            x <- fila(r$nombre[j], medio, "mencionado", fuente, d$desde,
                d$hasta, d$n, NA, d$ente_id, r$qid[j])
            x$norm <- r$norm[j]
            x$como <- r$como[j]
            x$clave <- r$clave[j]
            x
        }
        r <- rbind(r,
            mk(hp, .pm_medio(hp$medio, eq), "AHORA (programas)")[, names(r)],
            mk(hr, NA, "AHORA (redes)")[, names(r)])
    }

    # --- Resumen por persona --------------------------------------------------
    g <- split(r, r$clave)
    pe <- do.call(rbind, lapply(g, function(x) {
        prop <- x[!x$papel %in% "mencionado" & !grepl("^cuenta", x$papel), ]
        med <- sort(unique(stats::na.omit(prop$medio)))
        pr <- x[x$fuente %in% .PM_FUENTES_MEDIOS & !is.na(x$medio), ]
        mp <- sort(unique(pr$medio))
        fechas <- stats::na.omit(c(x$desde[x$fuente != "Wikidata"],
            x$hasta[x$fuente != "Wikidata"]))
        nom <- names(sort(table(x$nombre[x$fuente != "Wikidata"]),
            decreasing = TRUE))[1] %||% x$nombre[1]
        data.frame(
            clave = x$clave[1], nombre = nom, qid = x$qid[!is.na(x$qid)][1] %||%
            NA_character_,
            ente_id = x$ente_id[!is.na(x$ente_id)][1] %||% NA_character_,
            como = x$como[!is.na(x$como)][1] %||% NA_character_,
            n_medios = length(med), medios = paste(med, collapse = " · "),
            en_medios = any(x$fuente %in% .PM_FUENTES_MEDIOS),
            en_redes = any(x$fuente %in% .PM_FUENTES_REDES),
            n_medios_propios = length(mp),
            medios_propios = paste(vapply(mp,
                function(m) paste0(m, " (",
                    paste(unique(pr$papel[pr$medio == m]), collapse = ", "),
                    ")"), ""), collapse = " · "),
            papeles = paste(unique(x$papel), collapse = " · "),
            fuentes = paste(unique(x$fuente), collapse = " · "),
            n_fuentes = length(unique(sub(" \\(.*$", "", x$fuente))),
            medios_mencion = length(unique(stats::na.omit(x$medio[x$papel ==
                "mencionado"]))),
            desde = if (length(fechas)) min(fechas) else NA_character_,
            hasta = if (length(fechas)) max(fechas) else NA_character_,
            contertulio = any(x$fuente == "Activos"),
            solo_wikidata = all(x$fuente == "Wikidata"),
            stringsAsFactors = FALSE
        )
    }))
    rownames(pe) <- NULL
    if (!is.null(w)) {
        k <- match(pe$qid, w$qid)
        pe$descripcion <- w$descripcion[k]
        pe$sitelinks <- as.integer(w$sitelinks[k])
        pe$muerte <- w$muerte[k]
    }
    list(rastro = r,
        personas = pe[order(-pe$n_medios, -pe$n_fuentes, pe$nombre), ], wd = w,
        cuentas = cu)
}

# Vínculos del censo sin descargas (regla:perfil-mediatico-v1): las mismas
# fuentes y salvaguardas de R/vinculos.R que se pueden leer de lo archivado:
#   - escaño o Gobierno de la persona de la base (ente_vinculo; capa primaria);
#   - candidatura en una lista proclamada del BOE (fuentes/VINCULOS/BOE/
#     candidaturas.rds, documentos ya archivados): «documentado» si el nombre
#     es poco frecuente (INE < 1) o si Wikidata de esa persona da el mismo
#     partido; si no, «ambiguo» (no cuenta); fuera si era menor de edad;
#   - Wikidata P102 (partido) y P39 político (capa de referencia, no cuenta).
#   - nombramientos y ceses de alto cargo por el título del BOE II.A, de los
#     sumarios diarios ya archivados (desde 1977; regla de nombres igual).
# La JEC y los convenios (BOE III), y los nombramientos cuyo nombre no va en
# el título, piden búsquedas nuevas en el BOE: van en la medición en seco.
.pm_vinculos <- function(con, p, dir = "fuentes/VINCULOS") {
    pe <- p$personas
    r <- p$rastro
    w <- p$wd
    ine <- .vin_ine(dir)
    V <- list()
    nueva <- function(...) V[[length(V) + 1]] <<- data.frame(...,
        stringsAsFactors = FALSE)
    # 1. escaño o Gobierno
    ce <- pe[!is.na(pe$ente_id), ]
    if (nrow(ce)) {
        v <- DBI::dbGetQuery(con, sprintf("
            SELECT v.ente_a, v.tipo, v.desde, v.hasta, v.detalle,
                f.url_original AS url, (SELECT e.nombre FROM ente_vinculo p
                JOIN ente e ON e.id = p.ente_b WHERE p.ente_a = v.ente_a AND
                p.tipo = 'electo_por' AND p.desde = v.desde LIMIT 1) AS partido
            FROM ente_vinculo v
            LEFT JOIN fuente f ON f.id = v.fuente_id
            WHERE v.tipo IN ('diputado', 'senador', 'miembro_gobierno') AND
                v.ente_a IN (%s)", .lista_sql(unique(ce$ente_id))))
        k <- match(v$ente_a, ce$ente_id)
        if (nrow(v)) nueva(
            clave = ce$clave[k],
            tipo = ifelse(v$tipo == "miembro_gobierno", "gobierno",
                "parlamentario"),
            organizacion = v$partido, cargo = paste0(
                c(diputado = "Diputado", senador = "Senador",
                    miembro_gobierno = "Gobierno")[v$tipo],
                ifelse(is.na(v$detalle), "", paste0(" · ", v$detalle))
            ),
            fecha = v$desde, hasta = v$hasta, nombre_en_fuente = NA,
            capa = "primaria", estado = "documentado",
            motivo = paste0("persona de la base (", ce$como[k] %||% "cruce",
                ")"), url = v$url
        )
    }
    # 2. Wikidata P102 / P39 (referencia)
    if (!is.null(w)) {
        ww <- w[w$qid %in% pe$qid, ]
        pa <- .pm_partes(ww$qid, ww$partidos)
        ca <- .pm_partes(ww$qid, ww$cargos)
        ca <- ca[grepl(.VIN_RE_POLITICO_REF, ca$etiqueta, perl = TRUE), ]
        k1 <- match(pa$qid, pe$qid)
        k2 <- match(ca$qid, pe$qid)
        if (nrow(pa)) nueva(
            clave = pe$clave[k1], tipo = "partido", organizacion = pa$etiqueta,
            cargo = "miembro (P102)", fecha = pa$desde,
            hasta = pa$hasta, nombre_en_fuente = NA, capa = "referencia",
            estado = "documentado", motivo = paste0("Wikidata ", pa$qid),
            url = paste0("https://www.wikidata.org/wiki/", pa$qid)
        )
        if (nrow(ca)) nueva(
            clave = pe$clave[k2], tipo = "cargo", organizacion = NA,
            cargo = ca$etiqueta, fecha = ca$desde,
            hasta = ca$hasta, nombre_en_fuente = NA, capa = "referencia",
            estado = "documentado", motivo = paste0("Wikidata ", ca$qid),
            url = paste0("https://www.wikidata.org/wiki/", ca$qid)
        )
    }
    # 3. Candidaturas proclamadas (BOE, ya archivadas)
    cand <- vinculos_candidaturas_boe(dir)
    # BOE-A-2009-7933 (europeas): el lector de candidaturas pega dos
    # candidaturas
    # en una («Comunidad Autónoma del País Vasco PCPE-EK … UPyD»); no se sabe de
    # cuál es cada nombre: fuera
    cand <- cand[!grepl("(?i)comunidad aut[oó]noma", cand$candidatura,
        perl = TRUE), ]
    ct <- .vin_tokens(cand$nombre)
    idx <- split(rep(seq_along(ct), lengths(ct)), unlist(ct))
    nombres <- unique(r[!r$papel %in% "mencionado", c("clave", "nombre")])
    nombres <- nombres[vapply(.vin_tokens(nombres$nombre), length, 0L) >= 2 &
        !.vin_solo_pila(nombres$nombre, ine), ]
    p102 <- if (!is.null(w)) {
        x <- .pm_partes(w$qid, w$partidos)
        split(x$etiqueta, x$qid)
    } else list()
    nac <- if (!is.null(w)) stats::setNames(w$nacimiento,
        w$qid) else character(0)
    pal <- function(s) setdiff(.vin_tokens(s)[[1]],
        c(.VIN_PARTICULAS, "el", "en", "y", "para", "partido", "partit",
            "espana", "de"))
    # cruces revisados a mano que no valen
    # (modelo/metapolitica/censo_rechazos.csv: «no» o «duda»)
    rz_ruta <- file.path(.raiz(), "modelo", "metapolitica",
        "censo_rechazos.csv")
    rz <- if (file.exists(rz_ruta)) utils::read.csv(rz_ruta,
        colClasses = "character",
        encoding = "UTF-8") else data.frame(nombre = character(0),
            nombre_en_fuente = character(0))
    rz <- paste(rz$nombre, .vin_norm(rz$nombre_en_fuente))
    for (i in seq_len(nrow(nombres))) {
        t <- .vin_tokens(nombres$nombre[i])[[1]]
        k <- Reduce(intersect, lapply(t, function(z) idx[[z]] %||% integer(0)))
        if (!length(k)) next
        k <- k[.vin_coincide(nombres$nombre[i], cand$nombre[k])]
        q <- pe$qid[match(nombres$clave[i], pe$clave)]
        # «M.ª Carmen»: el INE no sirve
        hom <- if (any(nchar(t) < 2)) Inf else .vin_homonimos(nombres$nombre[i],
            ine)
        for (j in k) {
            if (paste(nombres$nombre[i], .vin_norm(cand$nombre[j])) %in%
                rz) next
            if (!is.na(q) && !is.na(nac[q]) && nzchar(nac[q]) &&
                !is.na(cand$fecha[j]) &&
                as.Date(cand$fecha[j]) <
                as.Date(paste0(substr(nac[q], 1, 4), "-01-01")) + 18 *
                365.25) next
            o <- pal(gsub("\\([^)]*\\)", " ", cand$candidatura[j]))
            mismo <- !is.na(q) &&
                any(vapply(p102[[q]] %||% character(0), function(pp) {
                z <- pal(pp)
                length(z) && all(z %in% o) && length(setdiff(o, z)) <= 1
            }, NA))
            est <- if (hom < 1 || mismo) "documentado" else "ambiguo"
            mot <- if (hom <
                1) sprintf(paste0("nombre poco frecuente: unas %.1f personas ",
                    "en España (INE)"), hom) else if (mismo)
                sprintf(paste0("segundo dato: Wikidata %s (misma persona) ",
                    "dice el mismo partido"), q) else
                sprintf(paste0("nombre frecuente: unas %.0f personas en ",
                    "España (INE), sin segundo dato"), hom)
            nueva(
                clave = nombres$clave[i], tipo = "candidato",
                organizacion = cand$candidatura[j],
                cargo = sprintf(
                    "%s · n.º %s%s · %s",
                    tools::toTitleCase(tolower(cand$camara[j] %||% "")),
                    cand$orden[j],
                    if (isTRUE(cand$suplente[j])) " (suplente)" else "",
                    sub("^JUNTA ELECTORAL (PROVINCIAL )?DE ", "", cand$junta[j])
                ),
                fecha = cand$fecha[j], hasta = NA,
                nombre_en_fuente = cand$nombre[j], capa = "primaria",
                estado = est, motivo = mot,
                url = sprintf("https://www.boe.es/diario_boe/txt.php?id=%s",
                    cand$id[j])
            )
        }
    }
    # 4. Nombramientos y ceses (BOE II.A) por el título, de los sumarios ya
    # archivados (R/boe_2a_titulos.R →
    # fuentes/PERFIL_MEDIATICO/boe_2a.tsv):
    # «…por el que se nombra Director General de… a don X». Solo cuenta lo que
    # .vin_clasificar() da como alto cargo o designación de las Cortes; con
    # nombre frecuente, ambiguo.
    b2 <- file.path(.raiz(), .PM_DIR, "boe_2a.tsv")
    if (file.exists(b2)) {
        t2 <- utils::read.delim(b2, colClasses = "character",
            encoding = "UTF-8", quote = "")
        nd <- lapply(t2$titulo, .vin_nombres_don)
        tn <- data.frame(k = rep(seq_along(nd), lengths(nd)), nf = unlist(nd))
        tt <- .vin_tokens(tn$nf)
        ix2 <- split(rep(seq_along(tt), lengths(tt)), unlist(tt))
        mu <- if (!is.null(w)) stats::setNames(w$muerte,
            w$qid) else character(0)
        for (i in seq_len(nrow(nombres))) {
            t <- .vin_tokens(nombres$nombre[i])[[1]]
            k <- Reduce(intersect,
                lapply(t, function(z) ix2[[z]] %||% integer(0)))
            if (!length(k)) next
            k <- k[.vin_coincide(nombres$nombre[i], tn$nf[k])]
            if (!length(k)) next
            q <- pe$qid[match(nombres$clave[i], pe$clave)]
            hom <- if (any(nchar(t) <
                2)) Inf else .vin_homonimos(nombres$nombre[i], ine)
            for (j in k) {
                x <- t2[tn$k[j], ]
                if (paste(nombres$nombre[i], .vin_norm(tn$nf[j])) %in% rz) next
                if (!is.na(q) && !is.na(nac[q]) && nzchar(nac[q]) &&
                    as.Date(x$fecha) <
                    as.Date(paste0(substr(nac[q], 1, 4), "-01-01")) + 18 *
                    365.25) next
                if (!is.na(q) && !is.na(mu[q]) && nzchar(mu[q]) && mu[q] <
                    x$fecha) next
                cargo <- .vin_cargo(x$titulo, tn$nf[j])
                if (is.na(cargo)) next
                tipo <- .vin_clasificar(list(
                    titulo = x$titulo, departamento = x$departamento,
                    rango = if (grepl("^Real Decreto",
                        x$titulo)) "Real Decreto" else NA_character_
                ), cargo)
                if (!tipo %in% c("alto_cargo", "designado_cortes")) next
                # carrera judicial, no vínculo político
                if (grepl("(?i)audiencia|juzgado|fiscal|tribunal", cargo,
                    perl = TRUE)) next
                accion <- if (grepl("(?i)\\bcese|dispone el cese", x$titulo,
                    perl = TRUE)) "cese" else "nombramiento"
                nueva(
                    clave = nombres$clave[i], tipo = tipo,
                    organizacion = tools::toTitleCase(tolower(x$departamento)),
                    cargo = paste0(accion, ": ", cargo), fecha = x$fecha,
                    hasta = NA, nombre_en_fuente = tn$nf[j], capa = "primaria",
                    estado = if (hom < 1) "documentado" else "ambiguo",
                    motivo = if (hom <
                        1) sprintf(paste0("título del BOE (sumario archivado)",
                            "; nombre poco frecuente: unas %.1f personas en ",
                            "España (INE)"), hom) else
                        sprintf(paste0("título del BOE (sumario archivado); ",
                            "nombre frecuente: unas %.0f personas en España (",
                            "INE), sin segundo dato"), hom),
                    url = sprintf("https://www.boe.es/diario_boe/txt.php?id=%s",
                        x$identificador)
                )
            }
        }
    }
    # 5. Nombramientos (II) y representación sindical (III) del BOE leídos de lo
    #   archivado por txt.php
    # (.pm_boe_prefetch()): solo nombres con INE < 1, así que todo es
    # «documentado»; en III, solo con
    # cargo en el sindicato (secretaría, presidencia…); un delegado en un
    # convenio, ambiguo.
    ruta_n <- file.path(.raiz(), .PM_DIR, "nombres_boe.txt")
    if (file.exists(ruta_n)) {
        vn_todos <- readLines(ruta_n, encoding = "UTF-8")
        base_n <- unique(nombres$nombre)
        vv <- stats::setNames(.variantes_nombre(base_n), base_n)
        a_clave <- function(vn) {
            b <- names(vv)[vapply(vv, function(z) vn %in% z, NA)]
            nombres$clave[nombres$nombre %in% b][1]
        }
        mu2 <- if (!is.null(w)) stats::setNames(w$muerte,
            w$qid) else character(0)
        valido <- function(cl, fecha) {
            q <- pe$qid[match(cl, pe$clave)]
            !(!is.na(q) &&
                ((!is.na(nac[q]) && nzchar(nac[q]) && as.Date(fecha) <
                    as.Date(paste0(substr(nac[q], 1, 4), "-01-01")) + 18 *
                    365.25) ||
                (!is.na(mu2[q]) && nzchar(mu2[q]) && mu2[q] < fecha)))
        }
        h2 <- tryCatch(.pm_boe_hits_ii(vn_todos), error = function(e) {
            message("BOE II: ", conditionMessage(e))
            NULL
        })
        if (!is.null(h2)) for (k in seq_len(nrow(h2))) {
            cl <- a_clave(h2$nombre[k])
            if (is.na(cl) || !valido(cl, h2$fecha[k]) ||
                paste(h2$nombre[k], .vin_norm(h2$nombre_en_fuente[k])) %in%
                rz) next
            nueva(
                clave = cl, tipo = h2$tipo[k],
                organizacion = tools::toTitleCase(tolower(h2$departamento[k])),
                cargo = paste0(h2$accion[k], ": ", h2$cargo[k]),
                fecha = h2$fecha[k], hasta = NA,
                nombre_en_fuente = h2$nombre_en_fuente[k], capa = "primaria",
                estado = "documentado",
                motivo = paste0("texto del BOE II (txt.php archivado); ",
                    "nombre poco frecuente (INE < 1)"),
                url = sprintf("https://www.boe.es/diario_boe/txt.php?id=%s",
                    h2$id[k])
            )
        }
        h3 <- tryCatch(.pm_boe_hits_iii(vn_todos), error = function(e) {
            message("BOE III: ", conditionMessage(e))
            NULL
        })
        if (!is.null(h3)) for (k in seq_len(nrow(h3))) {
            cl <- a_clave(h3$nombre[k])
            if (is.na(cl) || !valido(cl, h3$fecha[k]) ||
                paste(h3$nombre[k], .vin_norm(h3$nombre_en_fuente[k])) %in%
                rz) next
            nueva(
                clave = cl, tipo = "sindicato_cargo",
                organizacion = h3$sindicato[k],
                cargo = substr(sprintf("%s de %s · %s",
                    if (
                    is.na(
                        h3$cargo_sindical[
                        k])) "representación" else h3$cargo_sindical[k],
                    h3$sindicato[k], h3$titulo[k]), 1, 300),
                fecha = h3$fecha[k], hasta = NA,
                nombre_en_fuente = h3$nombre_en_fuente[k], capa = "primaria",
                estado = if (
                is.na(h3$cargo_sindical[k])) "ambiguo" else "documentado",
                motivo = if (
                is.na(h3$cargo_sindical[k])) paste0("solo representante en ",
                    "un convenio, sin cargo en el sindicato") else paste0(
                            "cargo en el sindicato en un convenio (BOE III, ",
                            "txt.php archivado); nombre poco frecuente (INE < ",
                            "1)"),
                url = sprintf("https://www.boe.es/diario_boe/txt.php?id=%s",
                    h3$id[k])
            )
        }
    }
    if (!length(V)) return(NULL)
    d <- unique(do.call(rbind, V))
    d[!duplicated(d[, c("clave", "tipo", "url", "cargo")]), ]
}

# Medición en seco de vinculos_contertulios() sobre el censo: cuántas
# búsquedas del BOE ya están en la caché y cuántas habría que hacer.
.pm_vinculos_seco <- function(p, dir = "fuentes/VINCULOS") {
    ine <- .vin_ine(dir)
    n <- unique(p$rastro$nombre[!p$rastro$papel %in% "mencionado"])
    n <- n[vapply(.vin_tokens(n), length, 0L) >= 2 & !.vin_solo_pila(n, ine)]
    v <- unique(unlist(.variantes_nombre(n)))
    clave <- function(doc, sec) vapply(doc,
        function(d) digest::digest(paste(c(d, "", sec), collapse = "|"),
            algo = "md5"), "")
    en <- function(k) file.exists(file.path(dir, "BOE", "busquedas",
        paste0(k, ".rds")))
    nom <- en(clave(sprintf('"%s"', v), "2"))
    raros <- v[vapply(v, .vin_homonimos, 0, ine = ine) < 1]
    sin <- en(clave(sprintf('"%s"', raros), "3"))
    list(
        nombres = length(n), variantes = length(v), boe2_cache = sum(nom),
        boe2_faltan = sum(!nom),
        boe3_raros = length(raros), boe3_cache = sum(sin),
        boe3_faltan = sum(!sin)
    )
}

#' Exportar el censo de perfiles mediáticos para Activos
#'
#' Escribe <dir>/activos_censo.json: cifras por fuente y papel, quién sale en
#' varios medios y quién, sin ser contertulio habitual, tiene un vínculo
#' documentado (vínculos sin descargas, .pm_vinculos()). Solo lectura de la
#' base.
#' @export
perfil_mediatico_exportar <- function(con, dir = "web/datos",
    habituales = NULL) {
    p <- perfil_mediatico(con, habituales)
    pe <- p$personas
    r <- p$rastro
    v <- .pm_vinculos(con, p)
    seco <- tryCatch(.pm_vinculos_seco(p), error = function(e) NULL)
    cuenta <- c("parlamentario", "gobierno", "candidato", "alto_cargo",
        "designado_cortes", "sindicato_cargo")
    doc <- if (is.null(v)) character(0) else unique(v$clave[v$capa ==
        "primaria" & v$estado == "documentado" & v$tipo %in% cuenta])
    amb <- if (is.null(v)) character(0) else setdiff(unique(v$clave[v$capa ==
        "primaria" & v$estado == "ambiguo"]), doc)
    ref <- if (is.null(v)) character(0) else setdiff(unique(v$clave[v$capa ==
        "referencia"]), doc)
    pe$vinculado <- pe$clave %in% doc
    papel_g <- ifelse(r$fuente == "Wikidata",
        paste0("Wikidata: ",
            ifelse(r$papel == "plantilla o colaboración",
                "plantilla o colaboración en un medio (P108/P463)", r$papel)),
        r$papel)
    cnt <- function(f) {
        x <- tapply(r$clave, f, function(z) length(unique(z)))
        x <- sort(x, decreasing = TRUE)
        data.frame(nombre = names(x), personas = as.integer(x))
    }
    nm <- table(factor(pmin(pe$n_medios_propios[pe$en_medios], 4),
        levels = 1:4))
    persona <- function(k) {
        x <- pe[pe$clave == k, ]
        vv <- if (is.null(v)) NULL else v[v$clave == k & v$capa == "primaria" &
            v$estado == "documentado" & v$tipo %in% cuenta, ]
        rr <- r[r$clave == k & r$fuente %in%
            c(.PM_FUENTES_MEDIOS, .PM_FUENTES_REDES), ]
        c(
            as.list(x[,
                c("nombre", "qid", "como", "n_medios_propios", "medios_propios",
                    "fuentes", "desde", "hasta", "contertulio", "vinculado")]),
            list(rastro = data.frame(
                medio = rr$medio, papel = rr$papel, fuente = rr$fuente,
                desde = rr$desde, hasta = rr$hasta,
                n = rr$n, url = rr$url, detalle = rr$detalle
            )),
            if (!is.null(vv) && nrow(vv)) list(vinculos = data.frame(
                tipo = vv$tipo, organizacion = vv$organizacion,
                cargo = vv$cargo, fecha = vv$fecha, hasta = vv$hasta,
                nombre_en_fuente = vv$nombre_en_fuente, fuente_url = vv$url,
                motivo = vv$motivo
            ))
        )
    }
    multi <- pe$clave[pe$en_medios & pe$n_medios_propios >= 2]
    otros <- pe$clave[pe$en_medios & !pe$contertulio & pe$vinculado]
    redes_v <- pe$clave[pe$en_redes & !pe$en_medios & pe$vinculado]
    # perfiles de X con más seguidores entre los identificados por Wikidata (API
    # oficial de X; seguidores = lo público)
    x_top <- tryCatch(
        {
            w <- p$wd
            ww <- w[!is.na(w$x), c("qid", "etiqueta", "x", "ocupaciones")]
            ww$usuario <- tolower(sub("\\|.*$", "", ww$x))
            sx <- DBI::dbGetQuery(con, "SELECT lower(p.usuario) usuario,
                    p.nombre, f.seguidores, substr(f.capturado_en, 1, 10) dia
                FROM perfil_red p
                JOIN perfil_foto f ON f.red = p.red AND f.id_red = p.id_red
                WHERE p.red = 'x' AND f.seguidores IS NOT NULL
                ORDER BY f.capturado_en DESC")
            sx <- sx[!duplicated(sx$usuario), ]
            m <- merge(ww, sx, by = "usuario")
            m <- m[order(-m$seguidores), ]
            list(n = nrow(m), top = utils::head(data.frame(
                nombre = m$etiqueta, usuario = m$usuario,
                seguidores = m$seguidores,
                wikidata = paste0("https://www.wikidata.org/wiki/", m$qid),
                ocupaciones = m$ocupaciones
            ), 40))
        },
        error = function(e) NULL
    )
    out <- list(
        generado = .ahora(), regla = "regla:perfil-mediatico-v1",
        resumen = list(
            personas = nrow(pe), en_medios = sum(pe$en_medios),
            solo_referencia = sum(!pe$en_medios & !pe$en_redes),
            contertulios = sum(pe$contertulio), con_qid = sum(!is.na(pe$qid)),
            medios_propios = as.list(stats::setNames(as.integer(nm),
                c("1", "2", "3", "4+"))),
            vinculados = length(doc),
            vinculados_contertulios = sum(pe$vinculado & pe$contertulio),
            vinculados_otros_en_medios = length(otros),
            vinculados_solo_referencia = sum(pe$vinculado & !pe$en_medios),
            ambiguos = length(amb), solo_wikidata_partido = length(ref),
            bluesky_bio_medios = sum(pe$en_redes),
            vinculados_redes = length(redes_v),
            x_perfiles_wikidata = x_top$n %||% 0L
        ),
        por_fuente = cnt(r$fuente), por_papel = cnt(papel_g), seco = seco,
        multimedio = lapply(multi[order(-pe$n_medios_propios[match(multi,
            pe$clave)])], persona),
        vinculados_otros = lapply(otros, persona),
        vinculados_redes = lapply(redes_v, persona), x_destacados = x_top$top
    )
    ruta <- file.path(dir, "activos_censo.json")
    jsonlite::write_json(out, ruta, auto_unbox = TRUE, na = "null",
        null = "null", dataframe = "rows")
    message(sprintf(
        paste0("CENSO: %d personas (%d con papel propio en un medio ",
            "archivado), %d en 2 medios o más, %d con vínculo documentado (",
            "%d contertulios, %d más en los medios, %d solo por Wikidata)"),
        nrow(pe), sum(pe$en_medios), length(multi), length(doc),
        sum(pe$vinculado & pe$contertulio), length(otros),
        sum(pe$vinculado & !pe$en_medios)
    ))
    invisible(ruta)
}

# =============================================================================
# BOE por txt.php para el censo, con descargas (regla:perfil-mediatico-v1)
# El robots.txt del BOE permite el buscador y txt.php (no xml.php). Pausa de 1 s
# en las búsquedas y de 2 s en cada documento, User-Agent del proyecto, todo
# archivado en fuentes/VINCULOS/BOE/ (busquedas/*.rds, txt/<año>/*.html; el
# sha256 de cada documento entra en `fuente` cuando vinculos_contertulios() o
# .pm_boe_manifiesto() lo registra). Solo nombres con INE < 1.
# =============================================================================

# Descarga (con caché) las búsquedas y los documentos de un listado de nombres.
# Lista los que ya están por pasar; se para si existe `parar`. Resumible.
.pm_boe_prefetch <- function(nombres, dir = "fuentes/VINCULOS",
    parar = "fuentes/PERFIL_MEDIATICO/.parar_boe",
                             max_docs = 4, sec3 = TRUE) {
    n <- length(nombres)
    t0 <- Sys.time()
    nd <- 0L
    for (i in seq_len(n)) {
        if (file.exists(parar)) {
            message("PARADA pedida en ", i, "/", n)
            break
        }
        vn <- nombres[i]
        # II: nombramientos, solo documentos que no traen el nombre en el título
        # (esos ya salen de los sumarios)
        r <- tryCatch(.vin_boe_buscar(doc = sprintf('"%s"', vn),
            secciones = "2", dir = dir, max_paginas = 2),
            error = function(e) {
                message("  II ", vn, ": ", conditionMessage(e))
                NULL
            }
        )
        if (!is.null(r) && nrow(r)) {
            en_titulo <- vapply(r$titulo,
                function(t) any(.vin_coincide(vn, .vin_nombres_don(t))), NA)
            resto <- r[!en_titulo &
                grepl("(?i)nombra|cese|designa|elecci", r$titulo, perl = TRUE) &
                !grepl(.VIN_RE_MASIVO, r$titulo, perl = TRUE), ]
            for (id in utils::head(resto$id, max_docs)) {
                ok <- tryCatch(
                    {
                        .vin_boe_txt(id, dir)
                        TRUE
                    },
                    error = function(e) {
                        message("  txt ", id, ": ", conditionMessage(e))
                        FALSE
                    }
                )
                nd <- nd + ok
            }
        }
        # III: convenios y comisiones (representación sindical)
        if (sec3) tryCatch(.vin_sindicato_boe(vn, dir),
            error = function(e) message("  III ", vn, ": ",
                conditionMessage(e)))
        if (i %% 20 ==
            0) message(sprintf("BOE prefetch %d/%d · %d documentos · %.0f min",
                i, n, nd, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
    }
    invisible(nd)
}

# Hallazgos de nombramientos (II) a partir de lo ya archivado, sin red.
.pm_boe_hits_ii <- function(nombres, dir = "fuentes/VINCULOS") {
    filas <- list()
    for (vn in nombres) {
        cache <- file.path(dir, "BOE", "busquedas",
            paste0(digest::digest(paste(c(sprintf('"%s"', vn), "", "2"),
                collapse = "|"), algo = "md5"), ".rds"))
        if (!file.exists(cache)) next
        r <- readRDS(cache)
        if (is.null(r) || !nrow(r)) next
        ids <- r$id[!vapply(r$titulo,
            function(t) any(.vin_coincide(vn, .vin_nombres_don(t))), NA) &
            grepl("(?i)nombra|cese|designa|elecci", r$titulo, perl = TRUE) &
            !grepl(.VIN_RE_MASIVO, r$titulo, perl = TRUE)]
        for (id in utils::head(ids, 4)) {
            ruta <- file.path(dir, "BOE", "txt", substr(id, 7, 10),
                paste0(id, ".html"))
            if (!file.exists(ruta)) next
            doc <- .vin_boe_txt_doc(ruta)
            t <- doc$texto
            if (is.na(t)) next
            m <- gregexpr(.vin_re_nombre(vn), t, perl = TRUE)[[1]]
            if (m[1] < 0) next
            for (k in seq_along(m)) {
                p <- m[k]
                nf <- trimws(substr(t, p, p + attr(m, "match.length")[k] - 1))
                if (!.vin_coincide(vn, nf)) next
                ventana <- substr(t, max(1, p - 450), p +
                    attr(m, "match.length")[k] + 120)
                cargo <- .vin_cargo(ventana, nf)
                if (is.na(cargo)) next
                tipo <- .vin_clasificar(list(
                    titulo = doc$titulo, departamento = doc$departamento,
                    rango = if (grepl("^Real Decreto",
                        doc$titulo)) "Real Decreto" else NA_character_
                ), cargo)
                if (!tipo %in% c("alto_cargo", "designado_cortes") ||
                    grepl("(?i)audiencia|juzgado|fiscal|tribunal", cargo,
                        perl = TRUE)) next
                filas[[length(filas) + 1]] <- data.frame(
                    nombre = vn, id = id, fecha = doc$fecha %||%
                    r$fecha[match(id, r$id)],
                    departamento = doc$departamento, tipo = tipo,
                    nombre_en_fuente = nf, cargo = cargo,
                    titulo = substr(doc$titulo, 1, 200),
                    accion = if (grepl("(?i)\\bcese", ventana,
                        perl = TRUE)) "cese" else "nombramiento",
                    stringsAsFactors = FALSE
                )
                break
            }
        }
    }
    if (length(filas)) do.call(rbind, filas) else NULL
}

# Hallazgos de representación sindical (III) a partir de lo archivado, sin red.
.pm_boe_hits_iii <- function(nombres, dir = "fuentes/VINCULOS") {
    clave3 <- function(vn) file.path(dir, "BOE", "busquedas",
        paste0(digest::digest(paste(c(sprintf('"%s"', vn), "", "3"),
            collapse = "|"), algo = "md5"), ".rds"))
    # solo lo ya buscado: sin red
    nombres <- nombres[file.exists(vapply(nombres, clave3, ""))]
    f <- .vin_sindicato_boe
    out <- lapply(nombres, function(vn) {
        x <- tryCatch(f(vn, dir), error = function(e) NULL)
        if (is.null(x)) NULL else cbind(nombre = vn, x)
    })
    out <- out[!vapply(out, is.null, NA)]
    if (length(out)) do.call(rbind, out) else NULL
}
