# =============================================================================
# desviaciones.R  —  METAPOLÍTICA, «29-N provincia a provincia»
# (2026-12-09; notas/plan_encuestas.md). Cuánto se aparta cada provincia de
# las generales de 2023 y del modelo del CIS 3584, y Ceuta y Melilla a fondo.
# Autoría: regla:desviaciones-v1 (cálculo) y asistente:claude, sin verificar
# (selección y redacción).
#
#   desv_disimilitud()          índice de disimilitud entre dos repartos
#   desv_descomponer_votantes() de dónde sale el cambio de votantes
#   desv_binomial_fallos()      fallos esperados de N pronósticos al 99 %
#   desv_cambio()               cambio absoluto y relativo
#   desviaciones_exportar()     web/datos/desviaciones/desviaciones.json
# =============================================================================

#' Índice de disimilitud entre dos repartos
#'
#' Mitad de la suma de las diferencias absolutas, en las mismas unidades que
#' la entrada. Es la parte del reparto que habría que mover para igualarlo.
#' @param a,b vectores de cuotas (misma longitud; el resto va incluido).
#' @export
desv_disimilitud <- function(a, b) {
    stopifnot(length(a) == length(b))
    sum(abs(a - b)) / 2
}

#' Cambio absoluto y relativo (NA si la base es 0)
#' @export
desv_cambio <- function(antes, despues) {
    list(
        abs = despues - antes,
        rel = ifelse(antes > 0, (despues - antes) / antes, NA_real_)
    )
}

#' De dónde sale el cambio de votantes de una circunscripción
#'
#' Tres partes que suman el total: el censo (más electores con la
#' participación de antes), la subida de participación de toda España y lo
#' que queda, propio de la circunscripción.
#' @param cer0,v0 censo y votantes de antes; `cer1`, `v1` de después.
#' @param nac0,nac1 participación nacional (0-1) de antes y de después.
#' @export
desv_descomponer_votantes <- function(cer0, v0, cer1, v1, nac0, nac1) {
    p0 <- v0 / cer0
    p1 <- v1 / cer1
    censo <- (cer1 - cer0) * p0
    nacional <- cer1 * (nac1 - nac0)
    propio <- cer1 * (p1 - p0 - (nac1 - nac0))
    list(
        censo = censo, nacional = nacional, propio = propio,
        total = v1 - v0, p0 = p0, p1 = p1
    )
}

#' Fallos esperados de n pronósticos «seguros» con probabilidad q de fallar
#' @param n número de pronósticos; q probabilidad de fallo de cada uno.
#' @param kmax mayor número de fallos que se tabula.
#' @export
desv_binomial_fallos <- function(n = 186, q = 0.01, kmax = 6) {
    k <- 0:kmax
    list(
        n = n, q = q, esperados = n * q,
        tabla = data.frame(k = k, p = stats::dbinom(k, n, q)),
        p_ninguno = stats::dbinom(0, n, q),
        p_1_o_mas = 1 - stats::dbinom(0, n, q),
        p_2_o_mas = 1 - stats::pbinom(1, n, q)
    )
}

# --- Lectura de las fuentes ---------------------------------------------------

.desv_num <- function(x) suppressWarnings(as.numeric(x))

# Fichero «Resultados por circunscripción» de Interior (PROV_02_*.zip)
.desv_prov02 <- function(id, el) {
    zip <- .enc_ruta("fuentes", "INFOELECTORAL", "zip",
        sprintf("PROV_02_%s_1.zip", id))
    tmp <- tempfile("desv")
    dir.create(tmp)
    on.exit(unlink(tmp, recursive = TRUE))
    utils::unzip(zip, exdir = tmp)
    x <- suppressMessages(readxl::read_excel(
        list.files(tmp, "xlsx$", full.names = TRUE),
        col_names = FALSE, .name_repair = "minimal"))
    h3 <- unlist(x[3, ])
    h4 <- unlist(x[4, ])
    d <- x[5:nrow(x), ]
    d <- d[grepl("^[0-9]+$", d[[2]]), ]
    g <- function(p) which(grepl(p, h4))[1]
    cab <- data.frame(
        prov = sprintf("%02d", as.integer(d[[2]])), nombre = d[[3]],
        cer = .desv_num(d[[g("sin CERA")]]),
        cera = .desv_num(d[[g("Censo CERA")]]),
        vot_cer = .desv_num(d[[g("votantes CER$")]]),
        vot_cera = .desv_num(d[[g("votantes CERA")]]),
        votantes = .desv_num(d[[g("^Total votantes$")]]),
        validos = .desv_num(d[[g("^Votos válidos")]]),
        blancos = .desv_num(d[[g("en blanco")]]),
        nulos = .desv_num(d[[g("nulos")]]), stringsAsFactors = FALSE)
    j <- which(!is.na(h3) & seq_along(h3) > 14)
    par <- do.call(rbind, lapply(j, function(k) data.frame(
        prov = cab$prov, sigla = h3[k], votos = .desv_num(d[[k]]),
        stringsAsFactors = FALSE)))
    par <- par[!is.na(par$votos) & par$votos > 0, ]
    cab$el <- el
    par$el <- el
    list(cab = cab, par = par)
}

# Resultados de Ceuta y Melilla en las municipales (Interior, 04_*.zip). El
# fichero pesa 50 MB: se lee una vez y se guarda lo de las dos ciudades.
.desv_muni <- function(id) {
    f <- .enc_ruta("data", "desviaciones", sprintf("muni_%s.csv", id))
    if (file.exists(f)) {
        return(utils::read.csv(f, colClasses = c(prov = "character")))
    }
    tmp <- tempfile("desv")
    dir.create(tmp)
    on.exit(unlink(tmp, recursive = TRUE))
    utils::unzip(.enc_ruta("fuentes", "INFOELECTORAL", "zip",
        sprintf("04_%s_1.zip", id)), exdir = tmp)
    x <- suppressMessages(readxl::read_excel(
        list.files(tmp, "xlsx$", full.names = TRUE), col_names = FALSE,
        col_types = "text", .name_repair = "minimal"))
    h3 <- unlist(x[3, ])
    h4 <- unlist(x[4, ])
    sal <- list()
    for (pv in c("51", "52")) {
        i <- which(x[[3]] == pv & !is.na(x[[2]]))[1]
        r <- unlist(x[i, ])
        v <- .desv_num(r)
        k <- which(!is.na(v) & seq_along(v) > 13 & v > 0)
        sal[[pv]] <- data.frame(prov = pv, sigla = h4[k], votos = v[k],
            candidatura = h3[k], censo = v[9], votantes = v[10],
            validos = v[11], stringsAsFactors = FALSE)
    }
    out <- do.call(rbind, sal)
    out$eleccion <- id
    dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE)
    utils::write.csv(out, f, row.names = FALSE)
    out
}

# CER y CERA de 2026 por circunscripción: Oficina del Censo Electoral (fuente
# primaria; el censo de la prensa no se usa), tabla 5 de listas de votación
.desv_cer2026 <- function() {
    x <- suppressMessages(readxl::read_excel(.enc_ruta("fuentes", "POBLACION",
        "encuestas", "censo_electoral", "elecgral_2026_lv_tab5_mod.xlsx"),
        col_names = FALSE, .name_repair = "minimal"))
    x <- x[grepl("^[0-9]+$", trimws(x[[1]])), ]
    data.frame(prov = sprintf("%02d", as.integer(x[[1]])),
        cer = .desv_num(x[[3]]), cera = .desv_num(x[[4]]),
        stringsAsFactors = FALSE)
}

# 2026 por circunscripción: elDiario.es y RTVE (dos grupos). Ni El Mundo ni
# La Vanguardia: reserva de minería de datos (modelo/medios/tdm.csv).
.desv_2026 <- function() {
    e <- readRDS(.enc_ruta("data", "resultados_prensa", "estado.rds"))
    ed <- e$medios$eldiario$nac$datos$circ
    rt <- lapply(e$medios$rtve$prov, function(p) p$datos)
    v <- function(d, cl) {
        x <- d$partidos
        s <- x$votos[x$clave == cl]
        if (length(s) && !is.na(s[1])) s[1] else 0
    }
    pp <- function(d) {
        if (any(d$partidos$clave == "PP+UPN-PP")) v(d, "PP+UPN-PP") else
            v(d, "PP") + v(d, "UPN-PP")
    }
    filas <- lapply(sprintf("%02d", 1:52), function(k) {
        m <- list(ed = ed[[k]], rt = rt[[k]])
        m <- Filter(Negate(is.null), m)
        f <- function(g) vapply(m, g, 0)
        cen <- f(function(d) d$cab$censo)
        vot <- f(function(d) d$cab$votantes)
        nul <- f(function(d) d$cab$nulos)
        bla <- f(function(d) d$cab$blancos)
        pso <- f(function(d) v(d, "PSOE"))
        ppp <- f(pp)
        vox <- f(function(d) v(d, "VOX"))
        igual <- function(z) length(z) == length(m) && length(unique(z)) == 1
        camp <- c(censo = igual(cen), votantes = igual(vot),
            nulos = igual(nul), PSOE = igual(pso), PP = igual(ppp),
            VOX = igual(vox))
        data.frame(prov = k, censo = cen[["rt"]], votantes = vot[["rt"]],
            nulos = nul[["rt"]], blancos = bla[["rt"]],
            PSOE = pso[["rt"]], PP = ppp[["rt"]], VOX = vox[["rt"]],
            medios_coinciden = all(camp[-1]), n_medios = length(m),
            discrepan = paste(names(camp)[!camp], collapse = ";"),
            stringsAsFactors = FALSE)
    })
    r <- do.call(rbind, filas)
    attr(r, "partidos") <- lapply(rt, function(d) {
        x <- d$partidos[!is.na(d$partidos$votos), ]
        as.list(stats::setNames(x$votos, x$clave))
    })
    names(attr(r, "partidos")) <- sprintf("%02d", seq_along(rt))
    r
}

# --- Frecuencias históricas ---------------------------------------------
# Cambios provincia a provincia entre generales consecutivas (Interior, 1982-
# 2023, archivadas en fuentes/INFOELECTORAL/zip/). Faltan 1979 y 2016: los
# pares que las cruzan no se cuentan.

#' Bloque de una sigla: PSOE, PP (con AP y UPN), VOX o resto
#' @export
desv_bloque_sigla <- function(s) {
    ifelse(grepl("^(P\\.?S\\.?O\\.?E|PSC)", s, ignore.case = TRUE), "PSOE",
        ifelse(grepl("^(P\\.?P\\.?|AP|AP-PDP|AP-PDP-PL|U\\.?P\\.?N\\.?)$", s,
            ignore.case = TRUE), "PP",
            ifelse(grepl("^VOX$", s, ignore.case = TRUE), "VOX", "RESTO")))
}

#' Cuántos valores alcanzan un umbral (y qué parte son)
#' @param x valores; `umbral` el valor a igualar o superar.
#' @export
desv_frecuencia <- function(x, umbral) {
    x <- x[!is.na(x)]
    list(n = length(x), k = sum(x >= umbral), parte = mean(x >= umbral))
}

#' Exceso de un cambio sobre el cambio medio de su elección (ponderado)
#' @param cambio cambio de cada circunscripción; `peso` su censo; `grupo`
#'   la elección a la que pertenece.
#' @export
desv_exceso_nacional <- function(cambio, peso, grupo) {
    m <- vapply(split(seq_along(cambio), grupo), function(i)
        stats::weighted.mean(cambio[i], peso[i]), 0)
    cambio - m[as.character(grupo)]
}

# Lee una elección de generales: provincial (PROV_02) o por municipio (02_)
.desv_hist_leer <- function(tipo, id, el) {
    zip <- .enc_ruta("fuentes", "INFOELECTORAL", "zip",
        sprintf("%s02_%s_1.zip", if (tipo == "PROV") "PROV_" else "", id))
    tmp <- tempfile("desv")
    dir.create(tmp)
    on.exit(unlink(tmp, recursive = TRUE))
    utils::unzip(zip, exdir = tmp)
    x <- suppressMessages(readxl::read_excel(
        list.files(tmp, "xlsx$", full.names = TRUE), col_names = FALSE,
        col_types = "text", .name_repair = "minimal"))
    h3 <- unlist(x[3, ])
    h4 <- unlist(x[4, ])
    pc <- which(h4 == "Código de Provincia")[1]
    d <- x[5:nrow(x), ]
    d <- d[grepl("^[0-9]+$", d[[pc]]), ]
    g <- function(p) which(grepl(p, h4))[1]
    cab <- data.frame(prov = sprintf("%02d", as.integer(d[[pc]])),
        censo = .desv_num(d[[g("^Total censo")]]),
        votantes = .desv_num(d[[g("^Total [Vv]otantes$")]]),
        validos = .desv_num(d[[g("^Votos válidos")]]),
        stringsAsFactors = FALSE)
    cols <- (g("Votos nulos") + 1):ncol(x)
    if (tipo == "PROV") {
        cols <- cols[!is.na(h3[cols])]
        nm <- h3[cols]
    } else {
        nm <- ifelse(is.na(h4[cols]), h3[cols], h4[cols])
    }
    par <- do.call(rbind, lapply(seq_along(cols), function(i) data.frame(
        prov = cab$prov, sigla = nm[i], votos = .desv_num(d[[cols[i]]]),
        stringsAsFactors = FALSE)))
    par <- par[!is.na(par$votos) & par$votos > 0, ]
    if (tipo == "MUN") {
        cab <- stats::aggregate(cbind(censo, votantes, validos) ~ prov, cab,
            sum)
        par <- stats::aggregate(votos ~ prov + sigla, par, sum)
    }
    par$bloque <- desv_bloque_sigla(par$sigla)
    v <- tapply(par$votos, list(par$prov, par$bloque), sum)
    v[is.na(v)] <- 0
    out <- data.frame(el = el, prov = cab$prov, censo = cab$censo,
        votantes = cab$votantes, validos = cab$validos,
        stringsAsFactors = FALSE)
    for (b in c("PSOE", "PP", "VOX")) {
        out[[b]] <- if (b %in% colnames(v)) v[out$prov, b] /
            cab$validos * 100 else 0
    }
    out
}

# Tabla de repartos y participación de cada general archivada (con caché)
.desv_hist_tabla <- function() {
    f <- .enc_ruta("data", "desviaciones", "historico_generales.csv")
    if (file.exists(f)) {
        return(utils::read.csv(f, colClasses = c(prov = "character")))
    }
    el <- list(c("1982-10", "PROV", "198210"), c("1986-06", "PROV", "198606"),
        c("1989-10", "MUN", "198910"), c("1993-06", "MUN", "199306"),
        c("1996-03", "MUN", "199603"), c("2000-03", "PROV", "200003"),
        c("2004-03", "PROV", "200403"), c("2008-03", "PROV", "200803"),
        c("2011-11", "MUN", "201111"), c("2015-12", "PROV", "201512"),
        c("2019-04", "PROV", "201904"), c("2019-11", "PROV", "201911"),
        c("2023-07", "PROV", "202307"))
    t <- do.call(rbind, lapply(el, function(e) .desv_hist_leer(e[2], e[3],
        e[1])))
    dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE)
    utils::write.csv(t, f, row.names = FALSE)
    t
}

#' Cambios provincia a provincia entre generales consecutivas
#'
#' Disimilitud (PSOE, PP con AP y UPN, VOX y resto) y cambio de participación
#' (votantes entre censo total). Marca las rupturas de serie: 2011-2015
#' (aparecen Cs y Podemos), 2019-04 a 2019-11 (elección repetida) y Navarra
#' 2019-2023 (UPN entra en el PP).
#' @return data.frame con una fila por provincia y par de elecciones.
#' @export
desv_historico <- function() {
    t <- .desv_hist_tabla()
    ord <- c("1982-10", "1986-06", "1989-10", "1993-06", "1996-03", "2000-03",
        "2004-03", "2008-03", "2011-11", "2015-12", "2019-04", "2019-11",
        "2023-07")
    h <- list()
    for (i in 2:length(ord)) {
        if (ord[i - 1] == "2015-12") next  # 2016 sin archivar
        a <- t[t$el == ord[i - 1], ]
        b <- t[t$el == ord[i], ]
        k <- intersect(a$prov, b$prov)
        a <- a[match(k, a$prov), ]
        b <- b[match(k, b$prov), ]
        ra <- 100 - a$PSOE - a$PP - a$VOX
        rb <- 100 - b$PSOE - b$PP - b$VOX
        d <- (abs(b$PSOE - a$PSOE) + abs(b$PP - a$PP) + abs(b$VOX - a$VOX) +
            abs(rb - ra)) / 2
        par <- paste(ord[i - 1], ord[i], sep = "|")
        # votos del bloque en puntos del censo total (cambio con signo)
        vb <- function(x, b) x[[b]] / 100 * x$validos / x$censo * 100
        h[[length(h) + 1]] <- data.frame(par = par, prov = k, d = d,
            dPSOE = vb(b, "PSOE") - vb(a, "PSOE"),
            dPP = vb(b, "PP") - vb(a, "PP"),
            dVOX = vb(b, "VOX") - vb(a, "VOX"),
            dpart = 100 * (b$votantes / b$censo - a$votantes / a$censo),
            censo = b$censo,
            ruptura = par %in% c("2011-11|2015-12", "2019-04|2019-11") |
                (par == "2019-11|2023-07" & k == "31"),
            stringsAsFactors = FALSE)
    }
    h <- do.call(rbind, h)
    h$exceso <- desv_exceso_nacional(h$dpart, h$censo, h$par)
    h
}

.desv_bins <- function(x, desde, hasta, paso) {
    b <- seq(desde, hasta, by = paso)
    n <- vapply(seq_len(length(b) - 1L), function(i)
        sum(x >= b[i] & (x < b[i + 1L] | (i == length(b) - 1L &
        x <= b[i + 1L]))), 0L)
    list(desde = b[-length(b)], paso = paso, n = n)
}

# --- Exportación --------------------------------------------------------------

.desv_bloques <- function(par, claves) {
    vapply(claves, function(k) sum(par$votos[par$sigla %in% k]), 0)
}

#' Exporta web/datos/desviaciones/desviaciones.json
#'
#' @param dir carpeta de salida.
#' @export
desviaciones_exportar <- function(
        dir = .enc_ruta("web", "datos", "desviaciones")) {
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    el <- list(
        "2019-04" = .desv_prov02("201904", "2019-04"),
        "2019-11" = .desv_prov02("201911", "2019-11"),
        "2023-07" = .desv_prov02("202307", "2023-07"))
    c23 <- el[["2023-07"]]$cab
    p23 <- el[["2023-07"]]$par
    r26 <- .desv_2026()
    pa26 <- attr(r26, "partidos")
    oce <- .desv_cer2026()
    r26$censo_prensa <- r26$censo
    r26$censo <- oce$cer[match(r26$prov, oce$prov)]
    r26$cera <- oce$cera[match(r26$prov, oce$prov)]
    r26$validos <- r26$votantes - r26$nulos
    attr(r26, "partidos") <- pa26
    nac23 <- sum(c23$vot_cer) / sum(c23$cer)
    nac26 <- sum(r26$votantes) / sum(r26$censo)
    # modelo del CIS 3584 (500 réplicas)
    sim <- utils::read.csv(.enc_datos("simulacion_cis_3584.csv.gz"),
        colClasses = c(prov = "character"))
    ft <- utils::read.csv(.enc_datos("ft3584_provincias.csv"),
        colClasses = c(prov = "character"))
    cis <- function(prov, cand) {
        x <- sim$p[sim$prov == prov & sim$cand == cand] * 100
        c(media = mean(x), lo = unname(stats::quantile(x, 0.05)),
            hi = unname(stats::quantile(x, 0.95)))
    }
    # VOX no presentó lista al Congreso por Santa Cruz de Tenerife en 2023
    # (BOE-A-2023-15066; la suma de los votos no deja hueco para ella)
    sin_lista <- c("38")
    filas <- lapply(seq_len(nrow(c23)), function(i) {
        k <- c23$prov[i]
        q <- p23[p23$prov == k, ]
        b23 <- .desv_bloques(q, list(PSOE = "PSOE", PP = c("PP", "U.P.N."),
            VOX = "VOX")) / c23$validos[i] * 100
        j <- match(k, r26$prov)
        b26 <- unlist(r26[j, c("PSOE", "PP", "VOX")]) / r26$validos[j] * 100
        bc <- sapply(c("PSOE", "PP", "VOX"), function(c) cis(k, c)[["media"]])
        lo <- sapply(c("PSOE", "PP", "VOX"), function(c) cis(k, c)[["lo"]])
        hi <- sapply(c("PSOE", "PP", "VOX"), function(c) cis(k, c)[["hi"]])
        cuatro <- function(b) c(b, 100 - sum(b))
        list(prov = k, nombre = c23$nombre[i],
            censo_2026 = r26$censo[j],
            part_2023 = c23$vot_cer[i] / c23$cer[i],
            part_2026 = r26$votantes[j] / r26$censo[j],
            v2023 = round(unname(b23), 2), v2026 = round(unname(b26), 2),
            cis = round(unname(bc), 2), cis_lo = round(unname(lo), 2),
            cis_hi = round(unname(hi), 2),
            d_2023 = round(desv_disimilitud(cuatro(b26), cuatro(b23)), 2),
            d_cis = round(desv_disimilitud(cuatro(b26), cuatro(bc)), 2),
            comparable_2023 = !(k %in% sin_lista),
            medios_coinciden = r26$medios_coinciden[j],
            n_cis = ft$n_realizada[match(k, ft$prov)],
            error_cis = ft$error_ft[match(k, ft$prov)])
    })
    # Melilla y Ceuta: series de generales y de municipales
    ciudad <- function(k, nom) {
        gen <- lapply(names(el), function(e) {
            cb <- el[[e]]$cab[el[[e]]$cab$prov == k, ]
            q <- el[[e]]$par[el[[e]]$par$prov == k, ]
            v <- function(s) sum(q$votos[q$sigla %in% s])
            list(eleccion = e, cer = cb$cer, cera = cb$cera,
                votantes_cer = cb$vot_cer, votantes = cb$votantes,
                validos = cb$validos, PSOE = v("PSOE"), PP = v("PP"),
                VOX = v("VOX"), CpM = v("CpM"), FO = v("FO"),
                SUMAR = v(c("SUMAR", "PODEMOS-IU", "PODEMOS-IU-EQUO")),
                CS = v("Cs"))
        })
        j <- match(k, r26$prov)
        gen[[length(gen) + 1]] <- list(eleccion = "2026-11", cer = r26$censo[j],
            cera = r26$cera[j], votantes_cer = r26$votantes[j],
            votantes = r26$votantes[j], validos = r26$validos[j],
            PSOE = r26$PSOE[j], PP = r26$PP[j], VOX = r26$VOX[j], CpM = 0,
            FO = NA, SUMAR = 0, CS = NA)
        mu <- lapply(c("201905", "202305"), function(id) {
            m <- .desv_muni(id)
            m <- m[m$prov == k, ]
            v <- function(s) sum(m$votos[toupper(m$sigla) %in% s])
            list(eleccion = id, censo = m$censo[1], votantes = m$votantes[1],
                validos = m$validos[1], PSOE = v("PSOE"), PP = v("PP"),
                VOX = v("VOX"), CpM = v("CPM"))
        })
        a <- gen[[3]]
        b <- gen[[4]]
        dv <- desv_descomponer_votantes(a$cer, a$votantes_cer, b$cer,
            b$votantes_cer, nac23, nac26)
        q23 <- p23[p23$prov == k, ]
        list(prov = k, nombre = nom, generales = gen, municipales = mu,
            partidos_2023 = as.list(stats::setNames(q23$votos, q23$sigla)),
            partidos_2026 = attr(r26, "partidos")[[k]],
            votantes = lapply(dv, function(x) {
                round(x, if (abs(x) < 1) 4 else 1)
            }))
    }
    mel <- ciudad("52", "Melilla")
    ceu <- ciudad("51", "Ceuta")
    pm <- sim[sim$prov == "52" & sim$escanos == 1, ]
    gana <- table(pm$cand) / length(unique(sim$b))
    # candidaturas proclamadas en 2026 (BOE-A-2026-23103), de marcas_2026
    mc <- utils::read.csv(.enc_ruta("modelo", "listas", "marcas_2026.csv"),
        stringsAsFactors = FALSE)
    cm <- mc[mc$camara == "CONGRESO" & mc$provincia == "Melilla", "siglas_boe"]
    fuentes <- list(
        interior = paste0("Ministerio del Interior, Infoelectoral: ",
            "PROV_02_201904, PROV_02_201911, PROV_02_202307, 04_201905, ",
            "04_202305 (fuentes/INFOELECTORAL/zip/, sha256 en manifiesto)"),
        censo = paste0("Oficina del Censo Electoral: tablas 3 (2023) y 5 ",
            "(2026) de listas de votación (fuentes/POBLACION/encuestas/",
            "censo_electoral/)"),
        censo_2026 = paste0("Oficina del Censo Electoral, tabla 5 de ",
            "listas de votación (CER 2026; no se usa el de la prensa)"),
        prensa_2026 = paste0("elDiario.es y RTVE, capturadas el 30-11 y el ",
            "9-12 (fuentes/RESULTADOS_PRENSA/); ",
            "coinciden en votantes, nulos, PSOE, PP y VOX en ",
            sum(r26$medios_coinciden), " de 52 circunscripciones; el ",
            "censo de la prensa difiere en ", sum(grepl("censo",
            r26$discrepan)), " (no se usa)"),
        boe = paste0("BOE-A-2026-23103 (candidaturas proclamadas, Junta ",
            "Electoral de Melilla, 2-11-2026)"),
        cis = paste0("CIS 3584, modelo propio (regla:encuestas-cis-v1, ",
            "500 réplicas)"))
    hh <- desv_historico()
    nm <- stats::setNames(c23$nombre, c23$prov)
    pq <- hh$censo < 150000
    top <- hh[order(-hh$d), ][1:8, ]
    # rareza de una ciudad en 2026: cuántos cambios históricos la igualan
    rareza <- function(k) {
        i23 <- which(c23$prov == k)
        j <- match(k, r26$prov)
        p_cer23 <- c23$vot_cer[i23] / c23$cer[i23]
        p_cer26 <- r26$votantes[j] / r26$censo[j]
        p_tot23 <- c23$votantes[i23] / (c23$cer[i23] + c23$cera[i23])
        p_tot26 <- r26$votantes[j] / (r26$censo[j] + r26$cera[j])
        u_d <- filas[[i23]]$d_2023
        u_p <- round(100 * (p_tot26 - p_tot23), 1)
        u_e <- round(100 * (p_cer26 - p_cer23 - (nac26 - nac23)), 1)
        x <- hh[hh$prov == k, ]
        # votos de cada bloque: cambio en puntos del censo total frente a la
        # historia del mismo bloque (cuántos cambios iguales o mayores, en
        # valor absoluto)
        cen26 <- r26$censo[j] + r26$cera[j]
        cen23 <- c23$cer[i23] + c23$cera[i23]
        v23 <- c(PSOE = sum(p23$votos[p23$prov == k & p23$sigla == "PSOE"]),
            PP = sum(p23$votos[p23$prov == k & p23$sigla %in% c("PP",
            "U.P.N.")]), VOX = sum(p23$votos[p23$prov == k &
            p23$sigla == "VOX"]))
        v26 <- unlist(r26[j, c("PSOE", "PP", "VOX")])
        partido <- lapply(c("PSOE", "PP", "VOX"), function(b) {
            u <- 100 * (v26[[b]] / cen26 - v23[[b]] / cen23)
            h <- hh[[paste0("d", b)]]
            f <- desv_frecuencia(abs(h), abs(u))
            o <- which.max(abs(h))
            list(partido = b, v2023 = v23[[b]], v2026 = v26[[b]],
                cambio_votos = v26[[b]] - v23[[b]],
                cambio_censo = round(u, 1), k = f$k, n = f$n,
                k_sin_rupturas = desv_frecuencia(abs(h[!hh$ruptura]),
                    abs(u))$k,
                percentil = round(100 * mean(abs(h) < abs(u), na.rm = TRUE), 1),
                maximo = round(h[o], 1), maximo_en = paste(nm[[hh$prov[o]]],
                    sub("\\|", " a ", hh$par[o])),
                mayores = lapply(order(-abs(h))[seq_len(min(3, f$k))],
                    function(q) list(prov = nm[[hh$prov[q]]],
                    par = sub("\\|", " a ", hh$par[q]),
                    cambio = round(h[q], 1), ruptura = hh$ruptura[q])))
        })
        list(prov = k, nombre = nm[[k]], umbral_d = u_d, umbral_part = u_p,
            umbral_part_cer = round(100 * (p_cer26 - p_cer23), 1),
            umbral_exceso = u_e,
            d_todos = desv_frecuencia(hh$d, u_d),
            d_sin_rupturas = desv_frecuencia(hh$d[!hh$ruptura], u_d),
            d_pequenas = desv_frecuencia(hh$d[pq], u_d),
            part_todos = desv_frecuencia(hh$dpart, u_p),
            exceso = desv_frecuencia(hh$exceso, u_e),
            d_historia = round(x$d, 1), dpart_historia = round(x$dpart, 1),
            par = x$par, partido = partido)
    }
    # las 8 provincias que más se apartan de 2023: cuántos de sus propios
    # cambios igualan el de 2026 y cuándo
    ord8 <- Filter(function(f) f$comparable_2023, filas)
    ord8 <- ord8[order(-vapply(ord8, function(f) f$d_2023, 0))][1:8]
    historial <- lapply(ord8, function(f) {
        x <- hh[hh$prov == f$prov, ]
        y <- x[x$d >= f$d_2023, ]
        list(prov = f$prov, nombre = f$nombre, d_2026 = f$d_2023,
            censo = f$censo_2026, n = nrow(x), k = nrow(y),
            mediana = round(stats::median(x$d), 1),
            cuando = lapply(seq_len(nrow(y)), function(i) list(
                par = sub("\\|", " a ", y$par[i]), d = round(y$d[i], 1),
                ruptura = y$ruptura[i])))
    })
    historico <- list(
        desde = "1982", n = nrow(hh), pares = unique(hh$par),
        n_sin_rupturas = sum(!hh$ruptura), n_pequenas = sum(pq),
        huecos = "1979 y 2016 no están archivadas",
        d = c(.desv_bins(hh$d, 0, 36, 2), list(mediana = stats::median(hh$d),
            max = max(hh$d))),
        part = c(.desv_bins(hh$dpart, -22, 20, 2), list(max = max(hh$dpart),
            max_en = paste(nm[hh$prov[which.max(hh$dpart)]],
                sub("\\|", " a ", hh$par[which.max(hh$dpart)])),
            exceso_max = max(hh$exceso))),
        mas_altos = lapply(seq_len(nrow(top)), function(i) list(
            provincia = nm[[top$prov[i]]], par = top$par[i],
            d = round(top$d[i], 1), ruptura = top$ruptura[i])),
        ciudades = list(melilla = rareza("52"), ceuta = rareza("51")))
    out <- list(
        historico = historico,
        historial = historial,
        generado = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
        autoria = paste0("regla:desviaciones-v1 (cálculo); ",
            "asistente:claude, sin verificar (selección y texto)"),
        provisional = TRUE, medios_n = min(r26$n_medios),
        discrepancias = lapply(which(!r26$medios_coinciden), function(i)
            list(prov = r26$prov[i], campos = r26$discrepan[i])),
        motivo_provisional = paste0("Sin el voto exterior (CERA) ni el ",
            "escrutinio general de las Juntas; cifras de dos medios."),
        nacional = list(part_2023 = nac23, part_2026 = nac26),
        provincias = filas,
        melilla = mel, ceuta = ceu,
        cis_melilla = list(gana = as.list(gana)),
        candidaturas_melilla_2026 = cm,
        cpm_2026 = !any(grepl("COALICI", toupper(cm))),
        binomial = desv_binomial_fallos(186, 0.01),
        fuentes = fuentes)
    jsonlite::write_json(out, file.path(dir, "desviaciones.json"),
        auto_unbox = TRUE, digits = NA, na = "null", null = "null")
    invisible(out)
}
