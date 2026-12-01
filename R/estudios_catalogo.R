# =============================================================================
# estudios_catalogo.R — Catálogo de centros docentes con titularidad
# (VERDAD; asistente:claude)
# =============================================================================

#' Catálogo de centros docentes con titularidad
#'
#' Une los directorios abiertos de centros no universitarios de las comunidades
#' que los publican (datos.gob.es;
#' robots.txt comprobado) en `modelo/verdad/centros_catalogo.csv`. Entrada: CSV
#' en `fuentes/ESTUDIOS/centros_ccaa/`
#' (sha256 en su `manifiesto.json`). Sin direcciones ni teléfonos: solo nombre,
#' municipio, provincia y titularidad
#' (publica | concertada | privada | privada_religiosa). Religiosa: titular
#' «Ordes i Cong.» o «Església Catòl.» en
#' Cataluña; en el resto, por el nombre. Cataluña no publica el concierto: sus
#' privados salen como «privada».
#' Lo lee `.est_catalogo_leer()` (R/estudios.R).
#' @return data.frame del catálogo (invisible)
#' @export
estudios_catalogo <- function(ent = "fuentes/ESTUDIOS/centros_ccaa",
        sal = "modelo/verdad/centros_catalogo.csv") {
    leer <- function(f, sep, enc = "UTF-8-BOM")
        utils::read.csv(file.path(ent, f), sep = sep, colClasses = "character",
            fileEncoding = enc,
            check.names = FALSE, na.strings = character(), quote = "\"")
    filas <- list()
    add <- function(ccaa, cod, nombre, mun, prov, tit, rel, curso, url) {
        rel <- if (is.null(rel))
            grepl(.EC_RELIG, .ec_plano(nombre), perl = TRUE) else rel
        tit <- ifelse(tit == "privada" & rel, "privada_religiosa", tit)
        filas[[length(filas) + 1]] <<- data.frame(ccaa = ccaa, codigo = cod,
            nombre = trimws(nombre, whitespace = "[\\h\\v]"),
            nombre_norm = .ec_norm(nombre),
            municipio = mun, provincia = prov, titularidad = tit,
            religiosa = ifelse(rel & tit != "publica", "1", "0"),
            curso = curso, url = url)
    }
    # Cataluña: último curso por código («Ordes i Cong.» y «Església Catòl.» =
    # religiosa)
    r <- leer("cat.csv", ",")
    o <- order(match(r[["Codi centre"]], unique(r[["Codi centre"]])), -
        xtfrm(factor(r$Curs, levels = sort(unique(r$Curs), method = "radix"))),
        seq_len(nrow(r)))
    r <- r[o, ]
    r <- r[!duplicated(r[["Codi centre"]]), ]
    tit <- ifelse(startsWith(r[["Nom naturalesa"]], "Púb"), "publica",
        "privada")
    add("Catalunya", r[["Codi centre"]], r[["Denominació completa"]],
        r[["Nom municipi"]], r[["Nom comarca"]], tit,
        tit == "privada" & r[["Nom titularitat"]] %in%
        c("Ordes i Cong.", "Església Catòl."), r$Curs,
        "https://analisi.transparenciacatalunya.cat/d/e2ef-eiqj")
    # Andalucía
    r <- leer("and.csv", ";", "latin1")
    pc <- grep("^priv_c_", names(r), value = TRUE)
    conc <- if (length(pc))
        Reduce(`|`, lapply(pc, function(k)
            trimws(ifelse(nzchar(r[[k]]), r[[k]], "N"),
                whitespace = "[\\h\\v]") ==
            "S")) else FALSE
    add("Andalucía", r$codigo,
        trimws(ifelse(nzchar(r$D_ESPECIFICA), r$D_ESPECIFICA, r$D_DENOMINA),
            whitespace = "[\\h\\v]"), r$D_MUNICIPIO, r$D_PROVINCIA,
        ifelse(startsWith(r$D_TIPO, "Púb") | startsWith(r$D_TIPO, "Pub"),
            "publica", ifelse(conc, "concertada", "privada")), NULL,
        "2023/2024",
        paste0("https://www.juntadeandalucia.es/datosabiertos/portal/dataset/d",
                "irectorio-de-centros-docentes-de-andalucia"))
    # Galicia
    r <- leer("gal.csv", ",")
    add("Galicia", r[["Código"]], r$Nome, r$Concello, r$Provincia,
        ifelse(startsWith(r$TITULARIDADE, "Púb"), "publica",
            ifelse(r$ENSINO_CONCERTADO == "Si", "concertada", "privada")), NULL,
        "vigente",
        paste0("https://abertos.xunta.gal/catalogo/ensino-formacion/-/dataset/",
                "0257/centros-educativos-galicia"))
    # Navarra
    r <- leer("nav.csv", ",")
    add("Navarra", r[["Código"]], r$Nombre, r$Localidad, "Navarra",
        ifelse(r$Naturaleza == "Público", "publica",
            ifelse(r$Naturaleza == "Concertado", "concertada", "privada")),
        NULL, "2026/2027",
        "https://datosabiertos.navarra.es/dataset/centros-educativos")
    # Baleares (esPublic; «concertat» por el tipo)
    r <- leer("bal.csv", ";")
    add("Illes Balears", r$codiOficial, r$nom, r$nomMunicipi, r$nomIlla,
        ifelse(r$esPublic == "True", "publica",
            ifelse(grepl("concertat", tolower(r$tipusCentreNomCa),
                fixed = TRUE), "concertada", "privada")), NULL, "vigente",
        paste0("https://intranet.caib.es/opendatacataleg/files/dataset/directo",
                "ri-de-centres-educatius-de-les-illes-balears"))
    # Canarias
    r <- leer("can.csv", ",")
    add("Canarias", r$Codigo, r$Denominacion, r$Municipio, r$Provincia,
        ifelse(startsWith(r$Naturaleza, "Púb"), "publica",
            ifelse(grepl("Con niveles", r$Concierto, fixed = TRUE),
                "concertada", "privada")), NULL, "vigente",
        paste0("https://datos.canarias.es/catalogos/general/dataset/centros-ed",
                "ucativos-de-canarias"))
    # un centro con varias etapas aparece una vez por código: se deja el primero
    f <- do.call(rbind, filas)
    f <- f[nzchar(f$nombre_norm), ]
    f <- f[!duplicated(f[, c("ccaa", "codigo")]), ]
    f <- f[order(f$ccaa, f$nombre_norm, f$municipio, method = "radix"), ]
    utils::write.csv(f, sal, row.names = FALSE, fileEncoding = "UTF-8",
        eol = "\r\n")
    man <- sort(list.files(ent, "\\.csv$"), method = "radix")
    sha <- vapply(file.path(ent, man), function(x)
        digest::digest(file = x, algo = "sha256"), "")
    cat(sprintf(paste0('{\n "generado": "2026-11-13",\n "autoria": ',
        '"asistente:claude (R: estudios_catalogo())",\n "sha256": {\n%s\n ',
        '}\n}'),
        paste(sprintf('  "%s": "%s"', man, sha), collapse = ",\n")),
        file = file.path(ent, "manifiesto.json"))
    message(nrow(f), " centros")
    print(table(paste(f$ccaa, f$titularidad)))
    invisible(f)
}

.EC_RELIG <-
    paste0("\\b(salesian|escolapi|jesuit|marista|la ",
        "salle|lasalle|agustin|dominic|carmelit|claretian|teresian|ursulin|",
        "marianista|corazonista|capuchin|franciscan|esclavas|concepcionist|",
        "sagrad[oa] coraz|sagrada familia|",
        "nuestra senora|ntra sra|santa maria|sant ignasi|san ",
        "ignacio|inmaculada|del pilar|madres|padres|hermanos|",
        "religios|fomento|opus|kostka|sagrado corazon|escuelas pias|escoles ",
        "pies|salesians|jesuites|maristes|",
        "sant josep|san jose|santo tomas|san agustin|salle|mare de ",
        "deu|virgen|cristo rey|escuela cristiana)\\b")
.EC_TIPOS <-
    paste0("(ceip|cp|cpr|cpri|ies|ieso|ins|cei|cra|cepa|ceo|eoi|c e i ",
        "p|colegio publico|colegio de educacion infantil y primaria|colegio|",
        "col legi|escola|escuela|instituto de educacion ",
        "secundaria|instituto|institut|centro privado|lli ",
        "privada|llp|centro|cc|c c|",
        "publico|privado|concertado|concertat)")
# Solo ASCII, minúsculas, sin signos y con un espacio entre palabras
.ec_plano <- function(x)
    trimws(gsub("\\s+", " ",
        gsub("[^a-z0-9 ]", " ",
            tolower(gsub("[^\\x01-\\x7F]", "", stringi::stri_trans_nfkd(x),
                perl = TRUE)))))
.ec_norm <- function(nombre) {
    n <- sub(paste0("^(?:", .EC_TIPOS, " )+"), "", .ec_plano(nombre),
        perl = TRUE)
    trimws(gsub("\\s+", " ",
        gsub("\\b(de|del|la|las|los|el|dels|d|l|i|y|e|en|a)\\b", " ", n,
            perl = TRUE)))
}
