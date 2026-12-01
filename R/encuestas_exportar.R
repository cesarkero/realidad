# =============================================================================
# encuestas_exportar.R  —  ENCUESTAS: JSON de la web (web/datos/encuestas/)
# (notas/plan_encuestas.md). Viene de RCIS (R/exportar.R y
# procesos/20_exportar_web.R).
#
#   cis_3584_modelo.json        cubo agregado de microdatos, objetivo 2023,
#                               escaños, estimación publicada por el CIS y
#                               horquillas por bootstrap (mismo formato que el
#                               modelo.json de RCIS)
#   cis_3584_cobertura.json     muestra frente a población, nacional
#   cis_3584_cobertura_prov.json  la misma comparación provincia a provincia
#   jec_2023.json               resultado oficial de 2023 por provincia y
#                               candidatura (conjunto de datos de entrada del
#                               motor de escaños)
# Microdatos fila a fila: no se publican; el cubo equivale a 7 variables. La vista
# «Datos» de RCIS, que los publicaba, queda retirada.
# =============================================================================

# Condiciones de reutilización del CIS (leídas el 1-12-2026): citar el origen,
# dar la fecha de actualización y no sugerir que el CIS participa o apoya.
.enc_fuente_cis <- function() {
    list(
        origen = "Centro de Investigaciones Sociológicas (CIS)",
        estudio = "3584",
        url_estudio = paste0(
            "https://www.cis.es/es/w/avance-de-resultados-del-estudio-3584-",
            "preelectoral-elecciones-generales-2026-.-fichero-de-microdatos"
        ),
        descarga = "2026-11-20",
        actualizacion = NA_character_,
        url_condiciones = paste0(
            "https://www.cis.es/es/condiciones-reutilizaci%C3%B3n-datos-",
            "del-cis"
        ),
        aviso = paste0(
            "Origen de los datos: Centro de Investigaciones Sociológicas ",
            "(CIS), estudio 3584 (campo 7-30 oct. 2026; descarga ",
            "20-11-2026). El CIS no participa en esta reutilización ni la ",
            "respalda."
        )
    )
}

.enc_json <- function(x, archivo, digits = 6) {
    if (startsWith(basename(archivo), "cis_3584_") && is.list(x) &&
        !is.data.frame(x)) {
        x$fuente <- .enc_fuente_cis()
    }
    dir.create(dirname(archivo), recursive = TRUE, showWarnings = FALSE)
    jsonlite::write_json(
        x, archivo, auto_unbox = TRUE, digits = digits, na = "null",
        dataframe = "rows"
    )
}

.enc_columnar <- function(df) {
    lapply(as.list(df), function(x) if (is.factor(x)) as.character(x) else x)
}

# horquillas P5-P50-P95 del bootstrap
.enc_resumir_sim <- function(sim, B) {
    q <- function(x, p) unname(stats::quantile(x, p, type = 7))
    nac_b <- stats::aggregate(escanos ~ b + cand, sim, sum)
    sim_nac <- do.call(rbind, lapply(split(nac_b, nac_b$cand), function(x) {
        # réplicas sin la candidatura = 0
        x <- c(x$escanos, rep(0, B - nrow(x)))
        data.frame(e5 = q(x, .05), e50 = q(x, .5), e95 = q(x, .95))
    }))
    sim_nac$cand <- rownames(sim_nac)
    sim_nac[c("e5", "e50", "e95")] <- round(sim_nac[c("e5", "e50", "e95")])
    sp <- split(sim, list(sim$prov, sim$cand), drop = TRUE)
    sim_prov <- do.call(rbind, lapply(sp, function(x) {
        e <- c(x$escanos, rep(0, B - nrow(x)))
        p <- c(x$p, rep(0, B - nrow(x)))
        data.frame(
            prov = x$prov[1], cand = x$cand[1], e5 = round(q(e, .05)),
            e95 = round(q(e, .95)), p5 = q(p, .05), p95 = q(p, .95)
        )
    }))
    sim_prov <- sim_prov[sim_prov$e95 > 0 | sim_prov$p95 > 0.01, ]
    tot_b <- stats::reshape(
        nac_b, idvar = "b", timevar = "cand", direction = "wide"
    )
    tot_b[is.na(tot_b)] <- 0
    list(
        B = B, nacional = sim_nac, provincias = sim_prov,
        p_mayoria_psoe = mean(tot_b$escanos.PSOE >= 176),
        p_mayoria_pp_vox = mean(tot_b$escanos.PP + tot_b$escanos.VOX >= 176)
    )
}

#' Datos de la página ENCUESTAS
#'
#' @param sim simulación de `encuestas_simular()`; por defecto la guardada en
#'   data/encuestas/simulacion_cis_3584.csv.gz por
#'   procesos/30_analizar/encuestas_estimar.R.
#' @param dir carpeta de salida (web/datos/encuestas).
#' @export
encuestas_exportar <- function(sim = NULL,
                               dir = .enc_ruta("web", "datos", "encuestas")) {
    d <- encuestas_cis_leer("3584")
    refs <- encuestas_refs()
    obj <- refs$resultados
    escd <- utils::read.csv(
        .enc_datos("ref_escanos.csv"), colClasses = c(prov = "character")
    )
    escanos <- stats::setNames(escd$escanos_2026, escd$prov)
    validos <- stats::setNames(as.numeric(escd$validos), escd$prov)
    f_sim <- .enc_datos("simulacion_cis_3584.csv.gz")
    if (is.null(sim) && file.exists(f_sim)) {
        sim <- utils::read.csv(f_sim, colClasses = c(prov = "character"))
    }
    if (is.null(sim)) message("Sin simulación: no se escribe el modelo")
    # ficha y provincias
    np <- table(d$prov)
    err <- round(200 * sqrt(0.25 / np), 1)
    pp <- encuestas_provincias()
    prov <- unique(d[c("prov", "prov_nom", "ccaa", "ccaa_nom")])
    prov <- merge(prov, pp[c("prov", "abr", "x", "y")], by = "prov")
    names(prov)[names(prov) == "prov_nom"] <- "nombre"
    # estimación publicada por el CIS
    cis_nac <- .enc_modelo("cis_estimacion_3584.csv")
    for (v in c("directo", "estimacion", "esc_min", "esc_max"))
        cis_nac[[v]] <- suppressWarnings(as.numeric(cis_nac[[v]]))
    cis_prov <- utils::read.csv(
        .enc_datos("cis_estimacion_provincias.csv"),
        colClasses = c(prov = "character")
    )
    cis_prov <- cis_prov[cis_prov$prov != "00", ]
    # estimación por defecto
    cubo <- encuestas_cubo(d)
    pr <- encuestas_params()
    base <- encuestas_proyectar(
        encuestas_estimar(cubo, obj, pr), escanos, validos
    )
    cc <- encuestas_candidaturas()
    if (!is.null(sim)) .enc_json(list(
        generado = format(Sys.time(), "%Y-%m-%d %H:%M"),
        ficha = list(
            n = nrow(d), campo = "7–30 oct. 2026", error = 0.5,
            n_prov = as.list(stats::setNames(as.integer(np), names(np))),
            error_prov = as.list(stats::setNames(as.numeric(err), names(err)))
        ),
        candidaturas = cc[c("cand", "nombre", "color")],
        provincias = prov,
        escanos = as.list(escanos),
        validos_ref = as.list(validos),
        objetivo = obj[c("prov", "rec", "p")],
        cubo = .enc_columnar(cubo[c(
            "prov", "ccaa", "int", "vs", "cad", "rec", "pv", "w", "wc", "n"
        )]),
        cis = list(
            nacional = cis_nac,
            provincias = cis_prov[c("prov", "cand", "esc_min", "esc_max")]
        ),
        simulacion = .enc_resumir_sim(sim, max(sim$b)),
        # para comprobar que el JS da lo mismo (tests/testthat)
        referencia_r = base$nacional
    ), file.path(dir, "cis_3584_modelo.json"))
    # cobertura nacional
    cob <- encuestas_cobertura(d, refs)
    utils::write.csv(
        cob, .enc_datos("cobertura.csv"), row.names = FALSE,
        fileEncoding = "UTF-8"
    )
    dis <- do.call(rbind, lapply(split(cob, cob$dim), function(x) {
        data.frame(
            dim = x$dim[1], bruto = encuestas_disimilitud(x$bruto, x$pob),
            pond = encuestas_disimilitud(x$pond, x$pob)
        )
    }))
    .enc_json(
        list(
            tablas = cob, disimilitud = dis,
            provincias = prov[c("prov", "nombre", "abr", "x", "y")]
        ),
        file.path(dir, "cis_3584_cobertura.json")
    )
    # cobertura provincial
    cp <- encuestas_cobertura_prov(d, refs)
    cp$provincias <- merge(
        prov[c("prov", "nombre", "ccaa_nom", "abr", "x", "y")],
        cp$provincias, by = "prov"
    )
    utils::write.csv(
        cp$tablas, .enc_datos("cobertura_prov.csv"), row.names = FALSE,
        fileEncoding = "UTF-8"
    )
    .enc_json(list(
        generado = format(Sys.time(), "%Y-%m-%d %H:%M"),
        fecha_nacimiento = refs$nacimiento_prov$fecha[1],
        provincias = cp$provincias,
        disimilitud = .enc_columnar(cp$disimilitud),
        tablas = .enc_columnar(cp$tablas[c(
            "prov", "dim", "cat", "pob", "bruto", "pond", "pond_ccaa",
            "pond_peso", "n"
        )])
    ), file.path(dir, "cis_3584_cobertura_prov.json"), digits = 5)
    # los tres pesos del CIS: distribución y efecto en grupos
    .enc_json(
        encuestas_pesos(d, refs), file.path(dir, "cis_3584_pesos.json"),
        digits = 5
    )
    # resultado oficial de 2023 como conjunto de datos de entrada
    encuestas_exportar_jec(escanos, dir)
    encuestas_exportar_metodos(dir)
    message(
        "ENCUESTAS: ", nrow(d), " entrevistas; ",
        if (is.null(sim)) 0 else max(sim$b), " réplicas; ",
        length(list.files(dir)), " archivos en ", dir
    )
    invisible(base)
}

#' Resultado oficial de 2023 (JEC) como conjunto de datos de la página
#' @export
encuestas_exportar_jec <- function(escanos,
                                   dir = .enc_ruta("web", "datos",
                                                   "encuestas")) {
    vot <- .enc_leer_datos("congreso_2023_votos_candidaturas.csv")
    res <- .enc_leer_datos("congreso_2023_resumen_provincias.csv")
    esc <- .enc_leer_datos("escanos_congreso_2023_2026.csv")
    vot$sig <- vot$siglas
    vot$sig[is.na(vot$sig)] <- vot$candidatura[is.na(vot$sig)]
    filas <- rbind(
        data.frame(
            prov = vot$cod_prov, cand = vot$sig, votos = vot$votos,
            escanos = vot$escanos
        ),
        data.frame(
            prov = res$cod_prov, cand = "BLANCO", votos = res$blancos,
            escanos = 0L
        )
    )
    .enc_json(list(
        fuente = paste0("Junta Electoral Central, BOE-A-2023-18907 ",
                         "(escrutinio general)"),
        escanos_2023 = as.list(stats::setNames(esc$escanos_2023, esc$cod_prov)),
        escanos_2026 = as.list(escanos),
        resumen = res,
        votos = .enc_columnar(filas)
    ), file.path(dir, "jec_2023.json"))
}
