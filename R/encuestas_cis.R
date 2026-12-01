# =============================================================================
# encuestas_cis.R  —  ENCUESTAS: lectura de los microdatos de cada estudio
# (notas/plan_encuestas.md)
#
# Viene de RCIS (R/cis.R y R/partidos.R). Lee el CSV que el CIS incluye en el
# zip de microdatos (3584_csv.zip: códigos y etiquetas) en vez del .sav: da lo
# mismo variable a variable (comprobado contra haven) y evita la
# dependencia de haven. En el CSV la «perdida del sistema» de SPSS viene como
# 0: se devuelve a NA en las variables que la tienen.
# Las correspondencias de códigos del CIS con candidaturas están en
# modelo/encuestas/codigos.csv y candidaturas.csv (reglas públicas).
# =============================================================================

.enc_ruta <- function(...) file.path(.raiz(), ...)

.enc_modelo <- function(f) {
    utils::read.csv(
        .enc_ruta("modelo", "encuestas", f), stringsAsFactors = FALSE,
        encoding = "UTF-8", colClasses = "character", na.strings = character()
    )
}

.enc_codigos <- function(tabla) {
    x <- .enc_modelo("codigos.csv")
    x <- x[x$tabla == tabla, ]
    v <- ifelse(x$valor == "", NA_character_, x$valor)
    stats::setNames(v, x$codigo)
}

#' Candidaturas de 2026 que trata ENCUESTAS, con su color
#'
#' El color sale de `modelo/listas/marcas_2026.csv` (columna `marca` de
#' `modelo/encuestas/candidaturas.csv`); si la marca no tiene color, el propio.
#' @export
encuestas_candidaturas <- function() {
    cc <- .enc_modelo("candidaturas.csv")
    m <- utils::read.csv(
        .enc_ruta("modelo", "listas", "marcas_2026.csv"),
        stringsAsFactors = FALSE, encoding = "UTF-8"
    )
    m <- m[!is.na(m$color) & m$color != "", c("marca", "color")]
    col <- m$color[match(cc$marca, m$marca)]
    cc$color <- ifelse(is.na(col), cc$color_propio, col)
    cc
}

#' Provincias: código INE, nombre del CIS, comunidad y casilla del mapa
#' @export
encuestas_provincias <- function() {
    p <- .enc_modelo("provincias.csv")
    p$ccaa <- as.integer(p$ccaa)
    p$x <- as.integer(p$x)
    p$y <- as.integer(p$y)
    p
}

.enc_grupos_edad <- function(edad) {
    cut(
        edad, c(17, 24, 34, 44, 54, 64, 74, Inf),
        labels = c(
            "18-24", "25-34", "35-44", "45-54", "55-64", "65-74", "75+"
        )
    )
}

# INTENCIONGR / VOTOSIMG → candidatura 2026 (no listados → OTROS)
.enc_a_cand <- function(cod) {
    m <- .enc_codigos("intencion")
    out <- unname(m[as.character(cod)])
    out[is.na(out) & !is.na(cod)] <- "OTROS"
    out
}

# Para la cascada: marcas de 2023 o anteriores a su heredera en 2026; las
# respuestas que no son un partido quedan sin respuesta
.enc_a_cand_amplio <- function(cod) {
    extra <- .enc_codigos("amplio")
    out <- .enc_a_cand(cod)
    i <- as.character(cod) %in% names(extra)
    out[i] <- extra[as.character(cod[i])]
    out
}

# Una candidatura regional citada fuera de su ámbito pasa a OTROS
.enc_en_ambito <- function(cand, ccaa) {
    cc <- .enc_modelo("candidaturas.csv")
    cc <- cc[cc$ambito != "", ]
    amb <- strsplit(cc$ambito, "|", fixed = TRUE)
    vale <- unlist(Map(function(c, a) paste(c, a), cc$cand, amb))
    regional <- !is.na(cand) & cand %in% cc$cand
    fuera <- regional & !paste(cand, ccaa) %in% vale
    cand[fuera] <- "OTROS"
    cand
}

.enc_a_recuerdo <- function(cod) {
    unname(.enc_codigos("recuerdo")[as.character(cod)])
}

.enc_heredera <- function(rec) unname(.enc_codigos("heredera")[rec])

# Variables con «perdida del sistema» (0 en el CSV, NA en el .sav)
.ENC_CERO_NA <- c(
    "NIVELESTENTREV", "INTENCIONGALTERR", "SIMPATIAR", "CERCANIAR",
    "PARTIDOGUSTARR"
)

.enc_leer_csv_cis <- function(zip, estudio) {
    tmp <- tempfile("cis")
    dir.create(tmp)
    on.exit(unlink(tmp, recursive = TRUE))
    utils::unzip(zip, exdir = tmp)
    lee <- function(f) {
        x <- data.table::fread(
            file.path(tmp, f), sep = ";", encoding = "UTF-8",
            data.table = FALSE, showProgress = FALSE
        )
        # cabecera «VARIABLE: descripción»
        names(x) <- sub(":.*$", "", names(x))
        x
    }
    list(
        num = lee(paste0(estudio, "_num.csv")),
        eti = lee(paste0(estudio, "_etiq.csv"))
    )
}

#' Microdatos de un estudio del CIS en formato ordenado
#'
#' Una fila por entrevista con las variables que usa ENCUESTAS, etiquetas en
#' texto y candidaturas ya recodificadas. Solo para el cálculo: las filas
#' individuales no se publican (solo el cubo agregado).
#' @param estudio número del estudio (por ahora, «3584»)
#' @export
encuestas_cis_leer <- function(estudio = "3584") {
    zip <- .enc_ruta(
        "fuentes", "CIS", estudio, "microdatos", paste0(estudio, "_csv.zip")
    )
    l <- .enc_leer_csv_cis(zip, estudio)
    d <- l$num
    for (v in intersect(.ENC_CERO_NA, names(d))) d[[v]][d[[v]] == 0] <- NA
    et <- function(v) as.character(l$eti[[v]])
    n <- function(v) as.numeric(d[[v]])
    ccaa <- n("CCAA")
    out <- data.frame(
        id = n("REGISTRO"),
        ccaa = ccaa,
        ccaa_nom = et("CCAA"),
        prov = sprintf("%02d", n("PROV")),
        prov_nom = et("PROV"),
        tamuni = n("TAMUNI"),
        tamuni_nom = et("TAMUNI"),
        tipo_tel = et("TIPO_TEL"),
        sexo = et("SEXO"),
        edad = n("EDADEXACTA"),
        edad_g = .enc_grupos_edad(n("EDADEXACTA")),
        nacido_esp = n("PAISNAC") == 1,
        doble_nac = n("NACIONALIDAD") == 2,
        estudios = n("ESTUDIOS"),
        estudios_nom = et("ESTUDIOS"),
        sitlab = et("SITLAB"),
        clase = et("CLASESUB"),
        ingresos = et("INGRESHOG"),
        religion = et("RELIGION"),
        ideol = ifelse(n("ESCIDEOL") <= 10, n("ESCIDEOL"), NA),
        probvoto = ifelse(n("PROBVOTO") <= 10, n("PROBVOTO"), NA),
        fidelidad = et("FIDELID"),
        int_cod = n("INTENCIONGR"),
        vs_cod = n("VOTOSIMG"),
        rec_cod = n("RECUERDO"),
        sinceridad = et("SINCERIDAD"),
        duracion = n("IA_E3"),
        peso = n("PESO"),
        peso_ccaa = n("PESOCCAA"),
        peso_prov = n("PESOPROV"),
        stringsAsFactors = FALSE
    )
    out$int <- .enc_en_ambito(.enc_a_cand(out$int_cod), ccaa)
    out$vs <- .enc_en_ambito(.enc_a_cand(out$vs_cod), ccaa)
    out$rec <- .enc_a_recuerdo(out$rec_cod)
    # cascada para NS/NC: voto alternativo → simpatía → cercanía → partido que
    # le gustaría que ganase (orden de importancia del árbol CRT del CIS, 3411)
    out$cad <- out$int
    for (v in c(
        "INTENCIONGALTERR", "SIMPATIAR", "CERCANIAR", "PARTIDOGUSTARR"
    )) {
        alt <- .enc_en_ambito(.enc_a_cand_amplio(n(v)), ccaa)
        i <- out$cad %in% c("NS", "NC") & !is.na(alt)
        out$cad[i] <- alt[i]
    }
    # 5 niveles armonizados con el Censo del INE (CNED-A), desde
    # NIVELESTENTREV: 1-3 hasta primaria (FP básica incluida), 4 secundaria
    # 1ª, 5-6 secundaria 2ª (FP medio y bachillerato), 7 FP superior, 8-9
    # universidad
    niv <- n("NIVELESTENTREV")
    out$estudios_g <- c(
        "Hasta primaria", "Hasta primaria", "Hasta primaria",
        "Secundaria 1ª etapa", "Secundaria 2ª etapa y FP medio",
        "Secundaria 2ª etapa y FP medio", "FP superior", "Universitarios",
        "Universitarios"
    )[ifelse(niv <= 9, niv, NA)]
    out
}

#' Tamaño efectivo de muestra de Kish: (Σw)² / Σw²
#' @export
encuestas_kish <- function(w) round(sum(w)^2 / sum(w^2))
