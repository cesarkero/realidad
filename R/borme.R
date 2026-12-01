# =============================================================================
# BORME, sección A: lector de nombramientos y ceses, y cruce con diputados
# (piloto de VERDAD; el cruce sigue las condiciones de juridico). La descarga
# es procesos/10_recoger/borme_descargar.R.
# Minimización: solo se conservan los actos de personas cuyo nombre empieza
# por los apellidos de algún diputado (borme_prefiltro), nunca la tabla
# completa; solo se lee el acto de la persona (ni domicilio, ni capital, ni
# coadministradores). Los candidatos no se publican hasta verificarse.
# Regla del cruce (regla:borme-cruce-v6):
#   segura = nombre y dos apellidos completos idénticos (sin tildes ni
#            mayúsculas)
#            + provincia del registro = circunscripción (la biografía no basta;
#            «Coruña (A)» = A CORUÑA, etc.)
#            + vivo y mayor de 18 años en la fecha del acto (nacimiento
#            oficial conocido; sin fecha de fallecimiento anterior al acto)
#            + si los apellidos son frecuentes (10 o más nombres distintos
#            en el propio BORME), la sociedad debe estar corroborada
#   posible = mismos dos apellidos y nombre compatible (el del diputado
#            es el principio del de BORME o al revés), o falla algo de lo
#            anterior. «María Vanessa» no vale por «María Isabel».
#   «nombre equivalente» = lo mismo con el nombre en otra lengua (Joan-Juan;
#            tabla modelo/borme/nombres_equivalentes.csv); solo es «segura» si
#            está corroborada.
#   identificacion = «corroborada» si la sociedad aparece en las
#            actividades declaradas (interes_actividad), en la biografía
#            oficial o en la trayectoria publicada, o si lleva el nombre del
#            municipio donde fue alcalde o concejal y el cargo es de órgano
#            colegiado y la fecha del acto cae en los años de ese cargo (con
#            1 año de margen; si el texto no da años, no vale)
#            (corrobora_en = «cargo municipal (biografía)»);
#            si no, «sin corroborar». cargo_publico = empresa pública
#            comprobada: publica_fuente = «INVENTE» si la sociedad figura en
#            el Inventario de Entes del Sector Público Local (Ministerio de
#            Hacienda; fuentes/INVENTE) o «nombre (patrón inequívoco)»
#            (Municipal, Ayuntamiento, Empresa Pública, S.M.E.); si no,
#            cargo_publico = FALSE (no identificada: nunca «Mixta» ni «Aguas
#            de»).
#   periodo = mandato (XV), 2 años antes del alta, después de la baja u otro.
# =============================================================================

.BORME_ACTOS <- c("Nombramientos", "Ceses/Dimisiones", "Revocaciones",
    "Reelecciones")

.borme_norm <- function(x) {
    x <- toupper(iconv(x, "UTF-8", "ASCII//TRANSLIT", sub = ""))
    x <- gsub("[^A-Z0-9 ]", " ", gsub("[-'`^~\"]", " ", x))
    trimws(gsub("\\s+", " ", x))
}

# Texto de un PDF de la sección A, sin cabeceras ni pies.
.borme_texto <- function(ruta) {
    l <- tryCatch(system2("pdftotext", c("-enc", "UTF-8", shQuote(ruta), "-"),
        stdout = TRUE, stderr = FALSE),
        error = function(e) character())
    l <- trimws(l)
    fuera <-
        grepl(paste0("^(BOLETÍN OFICIAL DEL REGISTRO MERCANTIL|Núm\\. ",
            "\\d+|Pág\\. \\d+|cve: BORME|Verificable en|SECCIÓN ",
            "PRIMERA|Empresarios|Actos inscritos)$"), l) |
        grepl(paste0("^(Lunes|Martes|Miércoles|Jueves|Viernes|Sábado|Domingo) ",
                      "\\d+ de "), l) | grepl(paste0("^cve: BORME|",
                              "^Verificable en"), l) | l == ""
    l[!fuera]
}

# Un PDF -> una fila por persona y cargo en los actos de .BORME_ACTOS.
borme_leer_pdf <- function(ruta, fecha = NA, identificador = NA,
        provincia = NA) {
    l <- .borme_texto(ruta)
    ini <- grep("^\\d{3,7} - ", l)
    if (!length(ini)) return(NULL)
    fin <- c(ini[-1] - 1, length(l))
    out <- vector("list", length(ini))
    for (k in seq_along(ini)) {
        e <- paste(l[ini[k]:fin[k]], collapse = " ")
        num <- sub("^(\\d+) - .*", "\\1", e)
        cab <- regmatches(e,
            regexpr("^\\d+ - .+?\\.(?= [A-Z][a-zé])", e, perl = TRUE))
        soc <- if (length(cab))
            sub("\\.$", "", sub("^\\d+ - ", "", cab)) else NA_character_
        cuerpo <- if (length(cab)) substring(e, nchar(cab) + 2) else e
        filas <- list()
        pos <- gregexpr(sprintf("(?<![A-Za-z])(%s)\\. ",
            paste(gsub("/", "\\\\/", .BORME_ACTOS), collapse = "|")), cuerpo,
            perl = TRUE)[[1]]
        if (pos[1] == -1) next
        for (p in seq_along(pos)) {
            acto <- sub("\\. $", "",
                substr(cuerpo, pos[p], pos[p] + attr(pos, "match.length")[p] -
                    1))
            resto <- substring(cuerpo, pos[p] + attr(pos, "match.length")[p])
            # pares «Cargo: NOMBRE;NOMBRE.» mientras sigan
            repeat {
                m <- regmatches(resto,
                    regexec(paste0("^\\s*([A-Z][A-Za-z\\.]*(?:[ ",
                        "./]{1,2}[A-Za-z][A-Za-z\\.]*){0,",
                        "4}?)\\s?:\\s*(.+?)\\.(?:\\s|$)(.*)$"), resto,
                            perl = TRUE))[[1]]
                if (!length(m)) break
                cargo <- trimws(m[2])
                if (grepl("^(Otros conceptos|Datos registrales)", cargo)) break
                nombres <- trimws(strsplit(m[3], ";")[[1]])
                nombres <- nombres[nzchar(nombres) & !grepl("[a-z]", nombres)]
                if (length(nombres))
                    filas[[length(filas) + 1]] <- data.frame(acto = acto,
                        cargo = cargo, nombre = nombres)
                resto <- m[4]
                if (grepl(sprintf("^\\s*(%s|Datos registrales)",
                    paste(gsub("/", "\\\\/", .BORME_ACTOS), collapse = "|")),
                    resto)) break
            }
        }
        if (length(filas))
            out[[k]] <- cbind(data.frame(num = num, sociedad = soc),
                do.call(rbind, filas))
    }
    out <- do.call(rbind, out)
    if (is.null(out)) return(NULL)
    cbind(data.frame(fecha = fecha, identificador = identificador,
        provincia = provincia), out)
}

# Tipo de cargo (para el cruce y la ficha): administrador, consejero, apoderado,
# liquidador, auditor, secretario/presidente u otro.
borme_cargo_tipo <- function(cargo) {
    c <- toupper(cargo)
    ifelse(grepl("^ADM|ADMINIS", c), "administrador",
        ifelse(grepl("CONS|CON\\.DEL|CONSEJ", c), "consejero",
            ifelse(grepl("^APO|APOD", c), "apoderado",
                ifelse(grepl("LIQ", c), "liquidador",
                    ifelse(grepl("AUDIT", c), "auditor",
                        ifelse(grepl("PRES|VICEP|SECR|VSECR", c),
                            "presidente o secretario", "otro"))))))
}

# Lee los PDF del índice de la descarga (filtro opcional por fechas YYYYMMDD).
borme_leer <- function(dir = file.path(.raiz(), "fuentes/BORME"), desde = NULL,
        hasta = NULL, n = Inf) {
    ix <- utils::read.delim(file.path(dir, "indice.tsv"),
        colClasses = "character", quote = "")
    ix <- ix[!grepl("^ÍNDICE", ix$provincia), ]
    if (!is.null(desde)) ix <- ix[ix$fecha >= desde, ]
    if (!is.null(hasta)) ix <- ix[ix$fecha <= hasta, ]
    ix <- utils::head(ix, n)
    r <- lapply(seq_len(nrow(ix)), function(i) {
        ruta <- ix$ruta[i]
        if (!file.exists(ruta)) ruta <- file.path(.raiz(), ruta)
        borme_leer_pdf(ruta, ix$fecha[i], ix$identificador[i], ix$provincia[i])
    })
    do.call(rbind, r)
}


# Diputados de la XV con circunscripción, biografía, nacimiento, alta, baja y
# fallecimiento (Wikidata P570, si consta).
borme_diputados <- function(con,
        dir = file.path(.raiz(), "fuentes/CONGRESO/diputados")) {
    ul <- function(p)
        utils::tail(sort(list.files(dir, pattern = p, full.names = TRUE)), 1)
    a <- jsonlite::fromJSON(ul("^DiputadosActivos__"))
    b <- jsonlite::fromJSON(ul("^DiputadosDeBaja__"))
    k <- c("NOMBRE", "CIRCUNSCRIPCION", "BIOGRAFIA", "FECHAALTA")
    a$FECHABAJA <- NA_character_
    d <- rbind(a[, c(k, "FECHABAJA")], b[, c(k, "FECHABAJA")])
    d <- d[!duplicated(d$NOMBRE), ]
    d$alta <- as.Date(d$FECHAALTA, "%d/%m/%Y")
    d$baja <- as.Date(d$FECHABAJA, "%d/%m/%Y")
    f <- DBI::dbGetQuery(con,
        paste0("SELECT DISTINCT literal, ente_id FROM congreso_ficha WHERE ",
            "legislatura = 'XV'"))
    d$ente_id <- f$ente_id[match(d$NOMBRE, f$literal)]
    nac <- tryCatch(DBI::dbGetQuery(con,
        "SELECT ente_id, fecha FROM v_nacimiento_oficial"), error = function(e)
        NULL)
    d$nacimiento <- if (!is.null(nac))
        nac$fecha[match(d$ente_id, nac$ente_id)] else NA
    mu <- tryCatch(DBI::dbGetQuery(con, paste0("SELECT ente_id, valor FROM ",
        "v_publico_wd_dato WHERE propiedad = 'P570'")), error = function(e)
        NULL)
    d$muerte <- if (!is.null(mu))
        mu$valor[match(d$ente_id, mu$ente_id)] else NA
    ap <- sub(",.*$", "", d$NOMBRE)
    no <- trimws(sub("^[^,]*,", "", d$NOMBRE))
    d$apellidos <- .borme_norm(ap)
    d$nombre_pila <- .borme_norm(no)
    d$clave <- paste(d$apellidos, d$nombre_pila)
    d$n_apellidos <- lengths(strsplit(gsub("\\b(DE|DEL|LA|LAS|LOS|Y|I)\\b", "",
        d$apellidos), " +"))
    d
}

# Minimización: de una tabla de actos, solo las filas cuyo nombre empieza por
# los apellidos de algún diputado.
borme_prefiltro <- function(actos, dip) {
    if (is.null(actos) || !nrow(actos)) return(actos)
    nn <- .borme_norm(actos$nombre)
    ok <- rep(FALSE, length(nn))
    for (a in unique(dip$apellidos)) ok <- ok | startsWith(nn, paste0(a, " "))
    actos[ok, ]
}

.borme_circ <- function(circ) {
    circ <- sub("^(.*) \\((.*)\\)$", "\\2 \\1", circ)
    circ <- sub("^S/C ", "SANTA CRUZ DE ", circ)
    sub("^BALEARS ILLES$|^ILLES BALEARS$", "ILLES BALEARS",
        sub("^(LA|LAS|A) (.*)$", "\\1 \\2", toupper(circ)))
}

.borme_prov_igual <- function(prov, circ) {
    circ <- .borme_circ(circ)
    p <- strsplit(.borme_norm(gsub("/", " / ", prov)), " / ")
    c <- strsplit(.borme_norm(gsub("/", " / ", circ)), " / ")
    mapply(function(a, b) length(intersect(trimws(a), trimws(b))) > 0, p, c)
}

# Forma legal y «(R.M. …)» fuera: lo que queda es el nombre distintivo.
.borme_soc_clave <- function(s) {
    s <- .borme_norm(sub("\\(R\\.M\\..*$", "", s))
    s <- gsub(paste0("\\b(SOCIEDAD (LIMITADA|ANONIMA|CIVIL|COOPERATIVA|",
        "LIMITADA PROFESIONAL|LIMITADA UNIPERSONAL)|SL|SA|SLU|SLP|SAU|SC|",
        "S L|S A|S L U|SCP|EN LIQUIDACION|UNIPERSONAL)\\b"), " ", s)
    trimws(gsub("\\s+", " ", s))
}

# Tabla pública de equivalencias de nombre (modelo/borme/nombres_equivalentes
# .csv): vale solo para el mismo nombre en otra lengua.
.borme_equiv <- function(f = file.path(.raiz(),
        "modelo/borme/nombres_equivalentes.csv")) {
    if (!file.exists(f)) return(data.frame(canonica = character(),
        variante = character()))
    utils::read.csv(f, colClasses = "character")
}

.borme_canon <- function(g, tab) {
    vapply(strsplit(g, " "), function(t) {
        m <- match(t, tab$variante)
        t[!is.na(m)] <- tab$canonica[m[!is.na(m)]]
        paste(t, collapse = " ")
    }, "")
}

# Municipios donde un texto oficial dice que fue alcalde o concejal, con los
# años que da el propio texto (desde, hasta; NA si no da ninguno; hasta =
# 9999 si sigue), el nombre tal como lo escribe el texto (lugar_txt) y el
# cargo (rol; NA si solo dice «Ayuntamiento de X»).
.borme_cargos_municipales <- function(txt) {
    b <- gsub("\\s+", " ", paste(txt, collapse = ". "))
    # «Teniente (de) Alcalde» no es «Alcalde»
    pat <- paste0("(?:Teniente (?:de )?Alcalde|(?<!Teniente )(?<!Teniente de )",
        "(?:Alcald[ea]|Alcaldesa)|Concejal[a]?|",
        "Ayuntamiento)(?: (?:del|de) Ayuntamiento)? (?:de la |de |del |d')?",
        "([A-ZÁÉÍÓÚÑ][^\\s,.;()]+(?: (?:de |del |la |d')?[A-ZÁÉÍÓÚÑ]",
        "[^\\s,.;()]+){0,2})")
    pos <- gregexpr(pat, b, perl = TRUE)[[1]]
    if (pos[1] == -1) return(NULL)
    ln <- attr(pos, "match.length")
    out <- list()
    for (k in seq_along(pos)) {
        m <- substr(b, pos[k], pos[k] + ln[k] - 1)
        lt <- regmatches(m, regexec(pat, m, perl = TRUE))[[1]][2]
        lt <- sub("^Ayuntamiento (de la |de |del |d')?", "", lt)
        l <- sub("^AYUNTAMIENTO (DE LA |DE |DEL |D )?", "", .borme_norm(lt))
        if (nchar(l) < 5 || l %in% c("AYUNTAMIENTO", "ESPANA", "GOBIERNO"))
            next
        kw <- "(Teniente (?:de )?Alcalde|Alcaldesa|Alcalde|Concejala|Concejal)"
        rol <- if (grepl(paste0("^", kw), m))
            tolower(sub(paste0("^", kw, ".*$"), "\\1", m)) else NA_character_
        rol <- sub("^teniente (de )?alcalde$", "teniente de alcalde", rol)
        fin <- if (k < length(pos)) pos[k + 1] - 1 else nchar(b)
        pre <- sub("^.*\\. ", "", substr(b, max(1, pos[k] - 45), pos[k] - 1))
        post <- substr(b, pos[k], min(fin, pos[k] + ln[k] + 100))
        post <- sub("(?<=[a-z0-9\\)])\\. [A-ZÁÉÍÓÚ].*$", "", post, perl = TRUE)
        w <- paste0(pre, post)
        r <- regmatches(w, gregexpr(paste0("(?:19|20)\\d{2}\\s*(?:-|–|a|hasta",
            ")\\s*(?:(?:19|20)\\d{2}|la actualidad|actualidad|hoy|presente)"),
            w, perl = TRUE))[[1]]
        d <- NULL
        for (q in r) {
            y <- as.integer(regmatches(q, gregexpr("(?:19|20)\\d{2}", q,
                perl = TRUE))[[1]])
            d <- rbind(d, data.frame(lugar = l, lugar_txt = lt, rol = rol,
                desde = y[1], hasta = if (length(y) > 1) y[2] else 9999L))
        }
        if (is.null(d)) {
            y <- regmatches(w, regexec("desde (?:el )?((?:19|20)\\d{2})", w,
                perl = TRUE))[[1]]
            d <- data.frame(lugar = l, lugar_txt = lt, rol = rol,
                desde = if (length(y)) as.integer(y[2]) else NA_integer_,
                hasta = if (length(y)) 9999L else NA_integer_)
        }
        out[[length(out) + 1]] <- d
    }
    if (length(out)) do.call(rbind, out) else NULL
}

# Patrones públicos y editables de empresa pública inequívoca (modelo/borme/
# empresa_publica_patrones.csv); devuelve una sola expresión regular.
.borme_publica <- function(f = file.path(.raiz(),
        "modelo/borme/empresa_publica_patrones.csv")) {
    if (!file.exists(f)) return("^$")
    paste(utils::read.csv(f, colClasses = "character")$patron, collapse = "|")
}

# INVENTE (Inventario de Entes del Sector Público Local, Ministerio de
# Hacienda), leído por procesos/10_recoger/invente_leer.R.
.borme_invente <- function(f = file.path(.raiz(),
        "data/borme/invente_dependientes.csv")) {
    if (!file.exists(f)) return(NULL)
    utils::read.csv(f, colClasses = "character")
}

.BORME_PROV_INE <- c("ARABA" = "01", "ALBACETE" = "02", "ALICANTE" = "03",
    "ALMERIA" = "04", "AVILA" = "05", "BADAJOZ" = "06",
    "ILLES BALEARS" = "07", "BARCELONA" = "08", "BURGOS" = "09",
    "CACERES" = "10", "CADIZ" = "11", "CASTELLON" = "12",
    "CIUDAD REAL" = "13", "CORDOBA" = "14", "A CORUNA" = "15",
    "CUENCA" = "16", "GIRONA" = "17", "GRANADA" = "18",
    "GUADALAJARA" = "19", "GIPUZKOA" = "20", "HUELVA" = "21",
    "HUESCA" = "22", "JAEN" = "23", "LEON" = "24", "LLEIDA" = "25",
    "LA RIOJA" = "26", "LUGO" = "27", "MADRID" = "28", "MALAGA" = "29",
    "MURCIA" = "30", "NAVARRA" = "31", "OURENSE" = "32", "ASTURIAS" = "33",
    "PALENCIA" = "34", "LAS PALMAS" = "35", "PONTEVEDRA" = "36",
    "SALAMANCA" = "37", "SANTA CRUZ DE TENERIFE" = "38",
    "CANTABRIA" = "39", "SEGOVIA" = "40", "SEVILLA" = "41", "SORIA" = "42",
    "TARRAGONA" = "43", "TERUEL" = "44", "TOLEDO" = "45", "VALENCIA" = "46",
    "VALLADOLID" = "47", "BIZKAIA" = "48", "ZAMORA" = "49",
    "ZARAGOZA" = "50", "CEUTA" = "51", "MELILLA" = "52")

# Comprueba cada sociedad contra el INVENTE (nombre sin forma legal, misma
# provincia, hasta 2 letras de diferencia en nombres largos) o, si no consta,
# contra los patrones inequívocos del nombre. Devuelve publica_fuente,
# invente_ente (entidad local de la que depende), invente_dep (nombre en el
# INVENTE), fecha_consulta y sha256.
borme_publica_comprobar <- function(sociedad, provincia, inv = .borme_invente())
    {
    n <- length(sociedad)
    out <- data.frame(publica_fuente = rep(NA_character_, n),
        invente_ente = NA_character_, invente_dep = NA_character_,
        invente_consulta = NA_character_, invente_sha256 = NA_character_,
        stringsAsFactors = FALSE)
    k <- .borme_soc_clave(sociedad)
    pr <- .BORME_PROV_INE[.borme_norm(sub("/.*$", "", provincia))]
    if (!is.null(inv) && nrow(inv)) {
        inv$k <- .borme_soc_clave(inv$dep)
        clave <- paste(k, pr)
        for (u in unique(clave[!is.na(pr) & nchar(k) >= 6])) {
            i <- which(clave == u)
            c1 <- inv[inv$dep_prov == pr[i[1]], , drop = FALSE]
            if (!nrow(c1)) next
            dd <- drop(utils::adist(k[i[1]], c1$k))
            h <- which(dd == min(dd))[1]
            if (dd[h] <= if (nchar(k[i[1]]) >= 12) 2 else 0) {
                out$publica_fuente[i] <- "INVENTE"
                out$invente_ente[i] <- c1$ente[h]
                out$invente_dep[i] <- c1$dep[h]
                out$invente_consulta[i] <- c1$fecha_consulta[h]
                out$invente_sha256[i] <- c1$sha256[h]
            }
        }
    }
    pat <- grepl(.borme_publica(), .borme_norm(sociedad))
    j <- is.na(out$publica_fuente) & pat
    out$publica_fuente[j] <- "nombre (patrón inequívoco)"
    out
}

# Corroboración: la sociedad aparece en interes_actividad del diputado, en su
# biografía oficial o en su trayectoria publicada, o lleva el nombre del
# municipio donde fue alcalde/concejal (solo en cargos de órgano colegiado y
# con la fecha del acto dentro de los años del cargo, ±1). Devuelve
# data.frame(corrobora_en, municipio, cargo_municipal, cargo_municipal_anios:
# los años del cargo tal como los da el texto, «2019-2021» o «2019-actualidad»).
borme_corroborar <- function(x, con) {
    ia <- DBI::dbGetQuery(con, paste("SELECT ente_id, empleador, descripcion,",
        "sector FROM interes_actividad"))
    tr <- DBI::dbGetQuery(con,
        "SELECT ente_id, texto_literal FROM v_publico_trayectoria")
    txt <- function(df, cols) .borme_norm(do.call(paste, df[cols]))
    ia$t <- txt(ia, c("empleador", "descripcion", "sector"))
    tr$t <- .borme_norm(tr$texto_literal)
    sc <- .borme_soc_clave(x$sociedad)
    ct <- if (!is.null(x$cargo_tipo)) x$cargo_tipo else
        borme_cargo_tipo(x$cargo)
    r <- mapply(function(s, e, bio, c0, soc0, f0) {
        vacio <- list(NA_character_, NA_character_, NA_character_,
            NA_character_)
        if (is.na(s) || nchar(s) < 6) return(vacio)
        pat <- paste0(" ", s, " ")
        h <- function(t) any(grepl(pat, paste0(" ", t, " "), fixed = TRUE))
        if (h(ia$t[ia$ente_id %in% e]))
            return(list("intereses (declaración)", NA_character_,
                NA_character_, NA_character_))
        if (!is.na(bio) && h(.borme_norm(bio)))
            return(list("biografía oficial", NA_character_, NA_character_,
                NA_character_))
        if (h(tr$t[tr$ente_id %in% e]))
            return(list("trayectoria publicada", NA_character_,
                NA_character_, NA_character_))
        if (c0 %in% c("consejero", "presidente o secretario")) {
            cm <- .borme_cargos_municipales(c(bio,
                tr$texto_literal[tr$ente_id %in% e]))
            ss <- paste0(" ", .borme_norm(sub("\\(R\\.M\\..*$", "",
                soc0)), " ")
            y <- as.integer(substr(f0, 1, 4))
            if (!is.null(cm)) for (i in seq_len(nrow(cm))) {
                if (grepl(paste0(" ", cm$lugar[i], " "), ss, fixed = TRUE) &&
                    !is.na(cm$desde[i]) && y >= cm$desde[i] - 1 &&
                    y <= cm$hasta[i] + 1)
                    return(list("cargo municipal (biografía)",
                        cm$lugar_txt[i], cm$rol[i], paste0(cm$desde[i], "-",
                            if (cm$hasta[i] == 9999L) "actualidad" else
                                cm$hasta[i])))
            }
        }
        vacio
    }, sc, x$ente_id, x$BIOGRAFIA, ct, x$sociedad, x$fecha,
        SIMPLIFY = FALSE)
    data.frame(corrobora_en = vapply(r, `[[`, "", 1),
        municipio = vapply(r, `[[`, "", 2),
        cargo_municipal = vapply(r, `[[`, "", 3),
        cargo_municipal_anios = vapply(r, `[[`, "", 4),
        stringsAsFactors = FALSE)
}

.borme_periodo <- function(f, alta, baja) {
    ifelse(is.na(f) | is.na(alta), "sin datos",
        ifelse(f < alta - 730, "antes (más de 2 años)",
            ifelse(f < alta, "2 años antes del alta",
                ifelse(!is.na(baja) & f > baja, "después de la baja",
                    "en el mandato"))))
}

# Cruce en seco (v6): devuelve las coincidencias seguras y posibles. `frec`
# (opcional): data.frame apellidos, n_nombres con el número de nombres
# distintos del BORME con esos apellidos; `con` para corroborar.
borme_cruzar <- function(actos, dip, frec = NULL, con = NULL,
        umbral_frecuente = 10) {
    actos$clave <- .borme_norm(actos$nombre)
    tab <- .borme_equiv()
    res <- list()
    for (a in unique(dip$apellidos)) {
        i <- which(startsWith(actos$clave, paste0(a, " ")))
        if (!length(i)) next
        g <- substring(actos$clave[i], nchar(a) + 2)
        gc <- .borme_canon(g, tab)
        d <- dip[dip$apellidos == a, , drop = FALSE]
        for (j in seq_len(nrow(d))) {
            dg <- d$nombre_pila[j]
            dgc <- .borme_canon(dg, tab)
            ex <- g == dg
            pr <- startsWith(paste0(g, " "), paste0(dg, " ")) |
                startsWith(paste0(dg, " "), paste0(g, " "))
            pc <- startsWith(paste0(gc, " "), paste0(dgc, " ")) |
                startsWith(paste0(dgc, " "), paste0(gc, " "))
            ok <- ex | pr | pc
            if (!any(ok)) next
            r <- cbind(actos[i[ok], , drop = FALSE], d[j, , drop = FALSE],
                row.names = NULL)
            r$base <- ifelse(ex[ok], "nombre completo",
                ifelse(pr[ok], "apellidos y nombre compatible",
                    "nombre equivalente"))
            res[[length(res) + 1]] <- r
        }
    }
    x <- do.call(rbind, res)
    if (is.null(x) || !nrow(x)) return(x)
    x$prov_circ <- .borme_prov_igual(x$provincia, x$CIRCUNSCRIPCION)
    fa <- as.Date(x$fecha, "%Y%m%d")
    fn <- as.Date(substr(x$nacimiento, 1, 10))
    fm <- as.Date(substr(x$muerte, 1, 10))
    x$fecha_ok <- !is.na(fn) & as.numeric(fa - fn) / 365.25 >= 18 &
        (is.na(fm) | fa <= fm)
    x$fecha_ok[is.na(fn)] <- NA
    x$periodo <- .borme_periodo(fa, x$alta, x$baja)
    x$n_nombres_apellidos <- if (!is.null(frec))
        frec$n_nombres[match(x$apellidos, frec$apellidos)] else NA
    x$frecuente <- x$n_nombres_apellidos >= umbral_frecuente
    cc <- if (!is.null(con)) borme_corroborar(x, con) else
        data.frame(corrobora_en = NA_character_, municipio = NA_character_,
            cargo_municipal = NA_character_,
            cargo_municipal_anios = NA_character_)
    x$corrobora_en <- cc$corrobora_en
    x$municipio <- cc$municipio
    x$cargo_municipal <- cc$cargo_municipal
    x$cargo_municipal_anios <- cc$cargo_municipal_anios
    x$identificacion <- ifelse(is.na(x$corrobora_en), "sin corroborar",
        "corroborada")
    pc <- borme_publica_comprobar(x$sociedad, x$provincia)
    x <- cbind(x, pc)
    x$cargo_publico <- !is.na(x$publica_fuente)
    # «sociedad del Ayuntamiento de X» solo si el INVENTE la da como ente de
    # ese mismo municipio
    x$invente_ayto <- !is.na(x$municipio) & x$publica_fuente %in% "INVENTE" &
        .borme_norm(sub(" \\(.*$", "", x$invente_ente)) ==
        .borme_norm(x$municipio)
    corr <- x$identificacion == "corroborada"
    x$nivel <- ifelse(x$base != "apellidos y nombre compatible" &
        x$n_apellidos >= 2 & x$prov_circ & x$fecha_ok %in% TRUE &
        (x$base == "nombre completo" | corr) &
        (!(x$frecuente %in% TRUE) | corr), "segura", "posible")
    x$regla <- "regla:borme-cruce-v6"
    x[order(x$nivel != "segura", x$NOMBRE, x$fecha), ]
}

# Cargo en lenguaje llano (para la ficha) a partir del texto abreviado.
.borme_cargo_texto <- function(cargo) {
    c <- toupper(cargo)
    ifelse(grepl("^ADM.*UNICO|^ADM\\.UNICO", c), "administrador único",
    ifelse(grepl("^ADM.*SOLID", c), "administrador solidario",
    ifelse(grepl("^ADM.*MANC", c), "administrador mancomunado",
    ifelse(grepl("^ADM.*CONJ", c), "administrador conjunto",
    ifelse(grepl("^CONS.*DEL|^CON\\.DEL", c), "consejero delegado",
    ifelse(grepl("^CONS", c), "consejero",
    ifelse(grepl("^VICEPRES", c), "vicepresidente",
    ifelse(grepl("^PRESID", c), "presidente",
    ifelse(grepl("^VICESEC|^VSECR", c), "vicesecretario",
    ifelse(grepl("^SECRET", c), "secretario",
    ifelse(grepl("^APO.*MANC", c), "apoderado mancomunado",
    ifelse(grepl("^APO.*SOL", c), "apoderado solidario",
    ifelse(grepl("^APO", c), "apoderado",
    ifelse(grepl("^LIQ", c), "liquidador",
    ifelse(grepl("^AUDIT", c), "auditor", tolower(cargo))))))))))))))))
}

#' Exporta lo publicable del cruce BORME a `data/borme/publicable.json`
#' (NO a web/datos), con las condiciones de juridico (regla:borme-cruce-v6):
#' - solo filas «segura» y «corroborada»;
#' - solo cargos del órgano de administración (consejero, presidente o
#'   secretario, administrador, liquidador): nunca apoderados;
#' - fuera las sociedades no comprobadas como públicas (`cargo_publico`
#'   FALSE), salvo que las corrobore la declaración de intereses;
#' - periodo: mandato, 2 años antes del alta o después de la baja; las
#'   sociedades confirmadas en el INVENTE y corroboradas por un cargo
#'   municipal (años de la biografía ±1) no tienen límite temporal;
#' - sin las retiradas (`modelo/borme/retirados.csv`: borme_id, ente_id,
#'   fecha, motivo; con borme_id vacío se retira a toda la persona).
#' Cada fila trae su cita y queda «sin verificar». El principal une
#' `personas[[ente_id]]` a cada ficha como `mercantil`.
borme_exportar <- function(csv = "data/borme/cruce_candidatos.csv",
        salida = "data/borme/publicable.json",
        retirados = "modelo/borme/retirados.csv",
        indice = "fuentes/BORME/indice.tsv") {
    x <- utils::read.csv(csv, colClasses = "character")
    corte <- max(utils::read.delim(indice, colClasses = "character",
        quote = "")$fecha, na.rm = TRUE)
    corte <- format(as.Date(corte, "%Y%m%d"))
    x$borme_id <- paste0(x$cve, "#", x$numero_anuncio)
    org <- x$cargo_tipo %in% c("consejero", "presidente o secretario",
        "administrador", "liquidador")
    publica <- x$cargo_publico %in% "TRUE"
    inter <- x$corrobora_en %in% "intereses (declaración)"
    lim <- x$periodo %in% c("en el mandato", "2 años antes del alta",
        "después de la baja")
    ilim <- x$corrobora_en %in% "cargo municipal (biografía)" &
        x$publica_fuente %in% "INVENTE"
    pub <- x$nivel == "segura" & x$identificacion == "corroborada" & org &
        (publica | inter) & (lim | ilim)
    r <- if (file.exists(retirados)) utils::read.csv(retirados,
        colClasses = "character") else NULL
    if (!is.null(r) && nrow(r)) {
        ret <- (x$borme_id %in% r$borme_id[nzchar(r$borme_id)]) |
            (x$ente_id %in% r$ente_id[nzchar(r$ente_id) & !nzchar(r$borme_id)])
        pub <- pub & !ret
    }
    # cese posterior de la misma persona, sociedad y tipo de cargo
    cese <- vapply(seq_len(nrow(x)), function(i) {
        if (!pub[i] || x$acto[i] %in% c("Ceses/Dimisiones", "Revocaciones"))
            return(NA_character_)
        j <- x$ente_id == x$ente_id[i] & x$sociedad == x$sociedad[i] &
            x$cargo_tipo == x$cargo_tipo[i] &
            x$acto %in% c("Ceses/Dimisiones", "Revocaciones") &
            x$fecha > x$fecha[i]
        if (any(j)) min(x$fecha[j]) else NA_character_
    }, "")
    p <- x[pub, , drop = FALSE]
    cs <- cese[pub]
    f <- function(d) format(as.Date(d, "%Y%m%d"))
    nn <- function(v) ifelse(is.na(v) | v == "", NA_character_, v)
    filas <- data.frame(ente_id = p$ente_id, sociedad = sub("\\(R\\.M\\..*$",
        "", p$sociedad), cargo = .borme_cargo_texto(p$cargo),
        cargo_tipo = p$cargo_tipo, acto = p$acto, fecha = f(p$fecha),
        cese = ifelse(is.na(cs), NA_character_, f(cs)),
        provincia = p$provincia, anuncio = p$numero_anuncio,
        borme_id = p$borme_id, cve = p$cve, url = p$url_pdf,
        sha256 = p$sha256, identificacion = p$identificacion,
        corrobora_en = p$corrobora_en,
        municipio = nn(p$municipio), cargo_municipal = nn(p$cargo_municipal),
        cargo_municipal_anios = nn(p$cargo_municipal_anios),
        cargo_publico = TRUE, publica_fuente = p$publica_fuente,
        invente_ayto = p$invente_ayto %in% "TRUE",
        periodo = p$periodo, regla = "regla:borme-cruce-v6",
        porque = p$porque, autor = "regla:borme-cruce-v6",
        estado = "sin verificar", stringsAsFactors = FALSE)
    filas$cargo_publico <- p$cargo_publico %in% "TRUE"
    filas$invente <- lapply(seq_len(nrow(p)), function(i)
        if (p$publica_fuente[i] %in% "INVENTE")
            list(ente = p$invente_ente[i], sociedad = p$invente_dep[i],
                consulta = p$invente_consulta[i],
                sha256 = p$invente_sha256[i]) else NULL)
    filas <- filas[order(filas$ente_id, filas$fecha, decreasing = c(FALSE,
        TRUE), method = "radix"), ]
    por <- split(filas[, setdiff(names(filas), "ente_id")], filas$ente_id)
    fuente <- paste0("Agencia Estatal Boletín Oficial del Estado (BORME, ",
        "sección A)")
    por <- lapply(por, function(d) list(corte = corte, fuente = fuente,
        autor = "regla:borme-cruce-v6", estado = "sin verificar",
        filas = lapply(seq_len(nrow(d)), function(i) {
            r <- as.list(d[i, setdiff(names(d), "invente")])
            r["invente"] <- list(d$invente[[i]])
            r
        })))
    out <- list(autor = "regla:borme-cruce-v6", estado = "sin verificar",
        corte = corte, fuente = fuente, personas = por)
    dir.create(dirname(salida), showWarnings = FALSE, recursive = TRUE)
    writeLines(jsonlite::toJSON(out, auto_unbox = TRUE, null = "null",
        na = "null", pretty = TRUE), salida)
    invisible(list(filas = nrow(filas), personas = length(por),
        corte = corte))
}
