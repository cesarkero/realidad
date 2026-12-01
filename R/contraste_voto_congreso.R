# =============================================================================
# contraste_voto_congreso.R  —  «X votó en contra / a favor de Y»
# (sin verificar)
#
# regla:voto-congreso-v1: cruza las frases sobre el voto de un grupo con las
# votaciones del Congreso ya archivadas (tablas votacion y voto; cada
# votación es un JSON del Congreso con su sha256). Reglas fijas, sin LLM:
#  1. Sujeto: un grupo por su nombre (PP, Vox, PSOE, Junts, PNV, Bildu, ERC,
#     Sumar) delante del verbo «votar» o tras «voto en contra / a favor de».
#     «Hemos votado» (sujeto = hablante) no se resuelve.
#  2. Sentido: en contra, a favor o abstención.
#  3. Tema: tabla de modelo/contraste/votaciones_temas.csv (patrón en la
#     frase → patrón en el texto de la votación y fecha de inicio). Solo
#     votaciones de decretos-leyes y proyectos o proposiciones de ley, sin
#     enmiendas ni avocaciones; una por (fecha, texto), la última del día.
#  4. Fecha: solo votaciones anteriores a la emisión. La ventana empieza en
#     `desde` del tema, o en la XV legislatura si la frase dice «esta
#     legislatura».
#  5. Resultado: coincide si el grupo votó como dice en TODAS las
#     votaciones del tema y ventana; no_coincide si en NINGUNA; mezcla →
#     no_comprobable (con la lista). Si la frase da un recuento («cuatro
#     ocasiones») debe igualar al de votaciones.
# Sin tema, sin grupo o frase posterior a la última votación archivada con
# marca temporal («esta semana»): no_comprobable explicado.
# Límite: la base llega a la última votación del Pleno antes de la disolución
# de las Cortes (elecciones del 29-N): no hay votaciones posteriores.
# Modo seco: options(realidad.cd_seco = TRUE).
# =============================================================================

.VC_AUTOR <- "regla:voto-congreso-v1"

.VC_GRUPOS <- list(
    PP = list(re = "\\bPP\\b|Partido Popular|populares", g = "GP"),
    Vox = list(re = "\\bVox\\b|\\bIvox\\b", g = "GVOX"),
    PSOE = list(re = "PSOE|Partido Socialista|socialistas", g = "GS"),
    Junts = list(re = "\\bJunts\\b", g = "GJxCAT"),
    PNV = list(re = "\\bPNV\\b", g = "GV (EAJ-PNV)"),
    Bildu = list(re = "\\bBildu\\b", g = "GEH Bildu"),
    ERC = list(re = "\\bERC\\b|Esquerra", g = "GR"),
    Sumar = list(re = "\\bSumar\\b", g = "GSUMAR"))

.VC_OTRAS <- paste0("Parlamento (Europeo|Vasco|de|Andaluz)|Eurocámara|",
    "Senado|Asamblea|Ayuntamiento|Parlament|Cortes (de|Valencianas)|",
    "Junta General|Naciones Unidas|ONU|Consejo de Seguridad|Estados Unidos")

.VC_SENT <- c(
    "en contra" = "No", "a favor" = "Sí", "abstenid|abstenci" = "Abstención")

.vc_temas <- function() utils::read.csv(
    file.path(.raiz(), "modelo/contraste/votaciones_temas.csv"),
    stringsAsFactors = FALSE, encoding = "UTF-8", na.strings = "")

# Grupos y sentido, o NULL si la frase no habla del voto de un grupo
.vc_analizar <- function(x) {
    if (grepl(.VC_OTRAS, x, perl = TRUE)) return(NULL)
    sent <- NA
    for (k in names(.VC_SENT)) if (grepl(k, x, perl = TRUE,
        ignore.case = TRUE)) { sent <- unname(.VC_SENT[k]); break }
    if (is.na(sent)) return(NULL)
    # el grupo debe ir como sujeto del verbo votar (hasta 70 caracteres antes,
    # sin punto) o tras «voto/votos en contra o a favor del …»
    vb <- paste0("(?:vot[óo]|votaron|han votado|ha votado|votan|vota\\b|",
        "se (?:ha |han )?abstuvieron?|se han abstenido|se abstiene|",
        "votado|votar[áa]n?)")
    gr <- names(.VC_GRUPOS)[vapply(.VC_GRUPOS, function(g)
        grepl(paste0("(?:", g$re, ")[^.]{0,70}", vb), x, perl = TRUE) ||
            grepl(paste0("votos? (?:en contra|a favor|de la abstenci[óo]n) ",
                "(?:del?|de los|de las)[^.]{0,40}(?:", g$re, ")"), x,
                perl = TRUE, ignore.case = TRUE), NA)]
    if (!length(gr)) return(NULL)
    # varios sentidos en la frase («el PP a favor y Vox en contra»): no se
    # resuelve
    if (sum(vapply(names(.VC_SENT), function(k) grepl(k, x, perl = TRUE,
        ignore.case = TRUE), NA)) > 1L) return(NULL)
    list(grupos = gr, sentido = sent)
}

.vc_n_ocasiones <- function(x) {
    p <- c(una = 1, dos = 2, tres = 3, cuatro = 4, cinco = 5, seis = 6)
    m <- regmatches(x, regexpr(paste0("(?i)\\b(", paste(names(p),
        collapse = "|"), "|\\d+) (ocasiones|veces)"), x, perl = TRUE))
    if (!length(m)) return(NA_integer_)
    w <- tolower(sub(" .*$", "", m))
    if (grepl("^\\d+$", w)) as.integer(w) else as.integer(p[[w]])
}

# Votaciones principales del tema, con el voto de cada grupo
.vc_votaciones <- function(con, patron, desde, hasta) {
    v <- DBI::dbGetQuery(con, "SELECT id, legislatura, numero, fecha,
        texto_expediente t, presentes FROM votacion WHERE fecha >= ? AND
        fecha <= ?", params = list(desde, hasta))
    v <- v[grepl(patron, v$t, ignore.case = TRUE, perl = TRUE) &
        grepl("^(Real Decreto-ley|Proyecto de Ley|Proposici[óo]n de Ley)",
            v$t, perl = TRUE) &
        !grepl("enmienda|avocaci|Tramitaci|Se votan?|toma en consideraci",
            v$t, ignore.case = TRUE, perl = TRUE), ]
    if (!nrow(v)) return(v)
    v <- v[order(v$fecha, v$t, -v$numero), ]
    v <- v[!duplicated(paste(v$fecha, v$t)), ]
    v[order(v$fecha), ]
}

.vc_voto_grupo <- function(con, ids, grupo) {
    q <- DBI::dbGetQuery(con, sprintf("SELECT votacion_id, voto, count(*) n
        FROM voto WHERE grupo = ? AND votacion_id IN (%s) AND voto != 'No vota'
        GROUP BY 1, 2", paste(DBI::dbQuoteString(con, ids), collapse = ",")),
        params = list(grupo))
    vapply(ids, function(i) {
        z <- q[q$votacion_id == i, ]
        if (!nrow(z)) return(NA_character_)
        if (max(z$n) / sum(z$n) < 0.8) return("dividido")
        z$voto[which.max(z$n)]
    }, "")
}

# Documento del acervo para una votación (su JSON del Congreso, ya archivado)
.vc_doc <- function(con, vid) {
    f <- DBI::dbGetQuery(con, "SELECT f.id, f.url_original, f.sha256 FROM
        votacion v JOIN fuente f ON f.id = v.fuente_id WHERE v.id = ?",
        params = list(vid))
    ya <- DBI::dbGetQuery(con, "SELECT id FROM acervo_documento WHERE url = ?",
        params = list(f$url_original))
    if (nrow(ya)) return(ya$id)
    if (isTRUE(getOption("realidad.cd_seco", FALSE))) return(NA_character_)
    id <- nuevo_id("aco")
    .insertar(con, "acervo_documento", c(list(id = id, organismo =
        "Congreso de los Diputados", titulo = paste0("Votación ", vid),
        serie = "votaciones_congreso", url = f$url_original, tipo_fuente =
        "oficial", fuente_id = f$id, notas = paste0("sha256 ", f$sha256),
        pagina = "https://www.congreso.es/es/opendata/votaciones",
        disponible = 1L, comprobado_en = .ahora()), .firma()))
    id
}

.vc_f <- function(d) format(as.Date(d), "%d-%m-%Y")

#' Frases sobre el voto de un grupo, cruzadas con las votaciones del Congreso
#' @export
contraste_voto_congreso <- function(con, autor = .VC_AUTOR) {
    .mk_reset(con, autor)
    T <- .vc_temas()
    maxf <- DBI::dbGetQuery(con, "SELECT max(fecha) f FROM votacion")$f
    a <- DBI::dbGetQuery(con, "SELECT a.id, a.literal, a.estado,
            a.contrastado_por, substr(f.fecha_publicacion, 1, 10) emision
        FROM afirmacion a LEFT JOIN fuente f ON f.id = a.fuente_id
        WHERE a.estado IN ('pendiente', 'descartada', 'no_comprobable') AND
            a.verificado_por IS NULL AND
            a.tipo IN ('dato', 'hecho') AND
            (a.literal LIKE '%vot%' OR a.literal LIKE '%abst%')")
    a <- a[(a$estado == "pendiente" | is.na(a$contrastado_por) |
        grepl("^regla:(triaje|sin-serie)|^regla:voto|limpieza|^asistente",
            a$contrastado_por)), ]
    n <- c(coincide = 0L, no_coincide = 0L, no_comprobable = 0L)
    for (k in seq_len(nrow(a))) {
        x <- a$literal[k]
        z <- .vc_analizar(x)
        if (is.null(z) || is.na(a$emision[k])) next
        em <- a$emision[k]
        tt <- which(vapply(seq_len(nrow(T)), function(j) grepl(T$frase[j], x,
            perl = TRUE, ignore.case = TRUE), NA))
        t <- tt[1]
        univ <- grepl(paste0("\\b(siempre|nunca|cualquier|todas?|todos|",
            "cada vez|ninguna|nada|jam[áa]s)\\b"), x, perl = TRUE,
            ignore.case = TRUE)
        res <- NULL
        if (grepl("esta semana|semana pasada|ayer|hace unos d[ií]as|hoy",
            x, ignore.case = TRUE) && as.Date(em) - as.Date(maxf) > 3) {
            res <- list("no_comprobable", paste0("Porque la frase habla de una ",
                "votación reciente (emisión ", .vc_f(em), ") y la última ",
                "votación del Pleno es del ", .vc_f(maxf), ": después las ",
                "Cortes se disolvieron por las elecciones del 29-N, así que ",
                "no ha habido votaciones posteriores en el Congreso; la ",
                "frase se refiere a otra votación (otra cámara, un ",
                "parlamento autonómico o una fecha anterior mal ",
                "situada) y no se puede cruzar. Regla voto-congreso-v1, ",
                "sin verificar por una persona."), NA)
        } else if (univ || length(tt) > 1L) {
            res <- list("no_comprobable", paste0("Porque la frase ",
                if (univ) paste0("es universal («siempre», «cualquier», ",
                "«todas», «cada vez»…): una votación o unas pocas no la ",
                "prueban ni la refutan") else paste0("mezcla varios temas (",
                paste(T$tema[tt], collapse = "; "), ") y no se sabe a cuál ",
                "de ellos se refiere el voto"), ". Regla voto-congreso-v1, ",
                "sin verificar por una persona."), NA)
        } else if (is.na(t)) {
            res <- list("no_comprobable", paste0("Porque la frase dice cómo ",
                "votó ", paste(z$grupos, collapse = " y "), " pero no ",
                "identifica la votación: ninguno de los temas de ",
                "modelo/contraste/votaciones_temas.csv aparece en ella, y ",
                "sin saber de qué ley o decreto se habla no se puede elegir ",
                "la votación del Congreso. Regla voto-congreso-v1, sin ",
                "verificar por una persona."), NA)
        } else {
            tm <- T[t, ]
            desde <- if (grepl("esta legislatura", x, ignore.case = TRUE))
                "2023-08-17" else tm$desde
            v <- .vc_votaciones(con, tm$votacion, desde, em)
            if (!nrow(v)) {
                res <- list("no_comprobable", paste0("Porque en las ",
                    "votaciones archivadas del Congreso (", .vc_f(desde), " a ",
                    .vc_f(min(em, maxf)), ") no hay ninguna de decreto-ley o ",
                    "ley sobre «", tm$tema, "»: puede haberse votado como ",
                    "enmienda, moción o fuera de la base, o ",
                    "fuera de la base. Regla voto-congreso-v1, ",
                    "sin verificar por una persona."), NA)
            } else {
                est <- vapply(z$grupos, function(g) {
                    vv <- .vc_voto_grupo(con, v$id, .VC_GRUPOS[[g]]$g)
                    list(vv)
                }, list(NA))
                names(est) <- z$grupos
                coin <- vapply(est, function(vv) all(vv == z$sentido,
                    na.rm = TRUE) && !any(is.na(vv)), NA)
                ning <- vapply(est, function(vv) !any(vv == z$sentido,
                    na.rm = TRUE) && !any(is.na(vv)), NA)
                lista <- paste(vapply(seq_len(nrow(v)), function(i)
                    paste0(.vc_f(v$fecha[i]), " «", substr(v$t[i], 1, 90),
                        "…» (", paste(vapply(names(est), function(g)
                            paste0(g, ": ", est[[g]][i]), ""),
                            collapse = "; "), ")"), ""), collapse = " | ")
                nsent <- sum(est[[1]] == z$sentido, na.rm = TRUE)
                noc <- .vc_n_ocasiones(x)
                dec <- if (!is.na(noc)) {
                    if (length(est) == 1L && nsent == noc) "coincide" else
                        "no_comprobable" } else if (all(coin)) "coincide" else
                    if (any(ning)) "no_coincide" else "no_comprobable"
                doc <- .vc_doc(con, v$id[1])
                sentn <- c(No = "en contra", "Sí" = "a favor",
                    "Abstención" = "abstención")[[z$sentido]]
                txt <- switch(dec,
                    coincide = paste0("votó ", sentn, " en todas las ",
                        "votaciones del tema"),
                    no_coincide = paste0("en ninguna de las votaciones del ",
                        "tema votó ", sentn),
                    paste0("las votaciones del tema no dan un resultado ",
                        "uniforme", if (!is.na(noc)) paste0(" o su recuento (",
                        nsent, " con ese sentido) no iguala el de la frase (",
                        noc, ")")))
                res <- list(dec, paste0("Porque, entre las votaciones ",
                    "archivadas del Congreso del tema «", tm$tema, "» (",
                    .vc_f(desde), " a ", .vc_f(em), "), ",
                    paste(z$grupos, collapse = " y "), ": ", txt, ". ",
                    "Votaciones (voto mayoritario del grupo; Sí, No, ",
                    "Abstención): ", lista, ". Fuente primaria: JSON de ",
                    "cada votación en congreso.es, archivado con sha256 ",
                    "(primera: ", doc, "). Una votación por decreto o ley y ",
                    "día (la última, normalmente la de conjunto o la ",
                    "convalidación); no cuenta enmiendas ni mociones. ",
                    "Regla voto-congreso-v1, sin verificar por una persona."),
                    doc)
            }
        }
        if (isTRUE(getOption("realidad.cd_seco", FALSE))) {
            message(sprintf("[%s] %s | %s", res[[1]], substr(x, 1, 110),
                substr(res[[2]], 1, 400)))
        } else {
            tryCatch(afirmacion_contrastar(con, a$id[k], res[[1]],
                if (is.na(res[[3]])) NA else res[[3]], res[[2]],
                autor = autor), error = function(e) message(conditionMessage(e)))
        }
        n[[res[[1]]]] <- n[[res[[1]]]] + 1L
    }
    message(sprintf("Voto en el Congreso: %d coincide, %d no coincide, %d ",
        n[["coincide"]], n[["no_coincide"]], n[["no_comprobable"]]),
        "no comprobables")
    invisible(n)
}
