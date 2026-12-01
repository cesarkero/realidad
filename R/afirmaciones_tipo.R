# =============================================================================
# Tipo y triaje de las afirmaciones, funciones puras (reglas de tipo y triaje)
# Criterio del triaje: toda afirmación con contenido fáctico (cifra,
# comparación, hecho concreto) es comprobable por defecto; solo es «no
# comprobable» con un motivo explícito de una lista cerrada: opinión o
# valoración pura, predicción, intención o deseo, dato privado, demasiado
# vago, publicidad o deporte. Que no haya serie oficial no es motivo: queda
# «pendiente» (de fuente) para el contraste (series, prensa). Un filtro de
# vocabulario público bajaba el recall (de 0,91 a 0,67 en la muestra de
# control): no se usa.
# =============================================================================

# Acción concreta de alguien (hecho sin cifra): vendió, aprobó, firmó, cerró,
# nombró, votó en contra…
.RE_HECHO <-
    paste0("(*UCP)\\b(?:hubo (?:un|una) ",
        "(?:intento|ataque|golpe|accidente|atentado|crisis)|da(?:ba)? el ",
        "golpe|vendi[óo]|vendieron|ha(?:n)? vendido|vende(?:n)? ",
        "(?:el|la|los|las|un|una|todo)|aprob[óo]|aprobaron|ha(?:n)? ",
        "aprobado|firm[óo]|firmaron|ha(?:n)? firmado|",
        "cerr[óo]|cerraron|ha(?:n)? cerrado|nombr[óo]|nombraron|ha(?:n)? ",
        "nombrado|elimin[óo]|eliminaron|ha(?:n)? ",
        "eliminado|suprimi[óo]|ha(?:n)? suprimido|",
        "derog[óo]|derogaron|ha(?:n)? ",
        "derogado|contrat[óo]|contrataron|ha(?:n)? ",
        "contratado|adjudic[óo]|ha(?:n)? adjudicado|",
        "(?:ha(?:n)?|hab[íi]a(?:n)?) votado (?:en contra|a ",
        "favor|no|s[íi])|votaron (?:en contra|a ",
        "favor)|rechaz[óo]|rechazaron|ha(?:n)? rechazado|",
        "indult[óo]|ha(?:n)? indultado|recort[óo]|recortaron|ha(?:n)? ",
        "recortado|privatiz[óo]|ha(?:n)? privatizado|ha(?:n)? ",
        "transferido|ha(?:n)? descarcelado|",
        "ha(?:n)? ejecutado|ha(?:n)? dejado de ejecutar|ha(?:n)? ",
        "congelado|congelaron|se reun[ií]a con|ha(?:n)? entregado|ha(?:n)? ",
        "construido|han? hecho (?:m[áa]s|menos)|ha(?:n)? gobernado)\\b")
# Comparativo de liderazgo con una magnitud: «lideramos el crecimiento», «somos
# el país que más empleo crea»
.RE_COMPARATIVO <-
    paste0("(*UCP)(?=.*\\b(?:crecimient|econom[íi]a|empleo|pib|paro|salari|",
            "inflaci|export|inversi|renovable|deuda|pensi|ingresos|recaudaci|",
            "productiv|vivienda|turismo|d[ée]ficit)\\w*)(?:\\b(?:liderar?emos|",
            "lideramos|lideran|lidera|somos (?:el|la|los|las) (?:pa[íi]s|",
            "econom[íi]a|primer\\w*|[úu]ltim\\w*)[^.?!]{0,40}\\bm[áa]s|(?:el|",
            "la) primer[oa] en|(?:somos|es) (?:el|la)[^.?!]{0,30}que ",
            "m[áa]s)\\b)")

# Motivos del CSV que ya NO apartan: no hay serie oficial, pero la frase es un
# hecho y se puede buscar en otra fuente (pendiente de fuente)
.TRIAJE_PENDIENTE_FUENTE <- c("otro país", "suceso sin alcance",
    "sin serie oficial: contrato puntual",
    "sin serie oficial: daños de un suceso",
    "sin serie oficial: ocupación de un CETI",
    "sin serie oficial: presupuesto municipal")

#' Motivo de «no comprobable» de cada frase (NA = comprobable) e indicador
#' oficial que casa
#' @return data.frame(motivo, indicador, hecho)
#' @keywords internal
.triaje_clasificar <- function(literal, cifras, nc, ind, re_pub) {
    casa <- function(p, x) grepl(p, x, ignore.case = TRUE, perl = TRUE)
    es_pub <- Reduce(`|`, lapply(re_pub, casa, x = literal), FALSE)
    larga <- lengths(strsplit(trimws(literal), "\\s+")) > 110
    corta <- lengths(strsplit(trimws(literal), "\\s+")) < 5
    magnitud <- vapply(strsplit(ifelse(is.na(cifras), "", cifras), ";\\s*"),
        function(t)
        any(grepl("%|por ciento|[[:alpha:]]{2,}", t)), NA)
    hecho <- casa(.RE_HECHO, literal) | casa(.RE_COMPARATIVO, literal) |
        casa(paste0("(*UCP)\\bm[áa]s .{0,30} (?:per c[áa]pita|que ",
            "ning[úu]n)\\b|\\b(?:la mitad|el ",
            "doble)\\b|\\b(?:ha|han)\\s+(?:bajado|subido|aumentado|crecido|",
            "ca[íi]do|disminuido|reducido|incrementado)\\b"), literal)
    # también números en palabras
    con_cifra <- grepl("\\d", literal) |
        grepl(paste0("(?<![\\p{L}\\d])(?:medio|un|uno|una|dos|tres|cuatro|",
                      "cinco|seis|siete|ocho|nueve|diez|doce|quince|veinte|",
                      "cien)\\s+(?:mill[óo]n(?:es)?|de cada)\\b"), literal,
                          perl = TRUE, ignore.case = TRUE)
    pct <- "(%|por\\s*ciento|per\\s*cent)"
    c100 <- "100\\s*(?:%|por\\s*ciento|por\\s*cien|per\\s*cent)"
    solo_cien <- vapply(strsplit(ifelse(is.na(cifras), "", cifras), ";\\s*"),
        function(t)
        length(t) > 0 &&
        all(grepl(paste0("^100\\s*", pct), trimws(t), perl = TRUE)), NA)
    cien_real <- casa(paste0("(?:", c100,
        "(?=\\s+(?:de|del|d'|dels|des|m[áa]s|menos|menys|respecto|sobre|",
        "frente|anual|interanual|en)\\b)",
        "|\\b(?:hasta\\s+(?:el\\s+|un\\s+)?|del\\s+|de\\s+un\\s+|(?:lleg|",
        "alcanz)\\w*\\s+(?:a\\s+|al\\s+|hasta\\s+)(?:el\\s+)?)", c100,
        "|\\b(?:aval|bonific|deduc|desgrav|subvenci|ayuda|incentiv|cobertura|",
        "ocupaci|financ|hipotec|pr[ée]stamo)\\w*\\s+(?:\\S+\\s+){0,4}", c100,
        # condición o destino: «un 100 % si se alquila…», «el 100 % para…»
        "|", c100,
        "(?=\\s+(?:si|cuando|para|en\\s+caso|siempre\\s+que|a\\s+partir)\\b)",
        # titularidad: «empresa 100 % pública», «capital 100 % estatal»,
        # «propiedad al 100 %»
        "|", c100,
        "(?=\\s+(?:p[úu]blic|privad|estatal|municipal|auton[óo]mic|provincial|",
        "foral|extranjer|filial|propiedad|participad|de\\s+capital)\\w*)",
        "|\\b(?:propiedad|propietari[oa]s?|participad[oa]s?|filial|capital|",
        "accionista)\\w*\\s+(?:\\S+\\s+){0,2}(?:al\\s+|del\\s+|en\\s+un\\s+)?",
            c100,
        # estado de algo medible: «las reservas de sangre están al 100 %»,
        # «capacidad al 100 %»
        "|\\b(?:reservas?|capacidad|ocupaci[óo]n|plantilla|aforo|embalses?|",
        "pantanos?|dep[óo]sitos?|stock|existencias|camas|uci|cobertura|",
        "vacunaci[óo]n|ejecuci[óo]n|cumplimiento|producci[óo]n|suministro|",
        "servicios?\\s+m[íi]nimos?|operativ[oa]s?|funcionando|completad[oa]s?|",
        "ejecutad[oa]s?|vendid[oa]s?|lleno|llenas?|ocupad[oa]s?|",
        "tur[íi]stic[oa]s|alquilad[oa]s|",
        "vac[íi][oa]s)\\b\\s*(?:\\S+\\s+){0,6}?(?:al\\s+|a\\s+un\\s+|",
        "en\\s+un\\s+|en\\s+el\\s+)?", c100,
        "|", c100,
        "(?=\\s+(?:de\\s+)?(?:ocupaci|capacidad|aforo|plantilla|cobertura|",
        "ejecuci|operativ|lleno|llenas?|ocupad|vendid))",
        "|\\b(?:sub|baj|crec|aument|ca[yíi]|redu|increment|dismin|dispar|",
        "repunt|encarec|abarat)\\w*\\s+(?:\\w+\\s+){0,2}(?:en\\s+)?(?:un|",
        "el)\\s+", c100, ")"), literal)
    cien_suelto <- solo_cien & !cien_real
    espana <-
        casa(paste0("\\b(espa[ñn]a|espa[ñn]ol(es|as|a)?|nacional|en nuestro ",
            "pa[íi]s)\\b"), literal)
    motivo <- ifelse(es_pub, "publicidad", ifelse(larga, "frase mal cortada",
        ifelse(corta & !hecho, "demasiado vago",
            ifelse(!con_cifra & !hecho, "demasiado vago",
                ifelse(con_cifra & !magnitud & !hecho, "sin magnitud",
                    ifelse(cien_suelto & !hecho, "100 % suelto",
                        NA_character_))))))
    for (k in which(!is.na(nc$patron) & nzchar(nc$patron))) {
        if (nc$motivo[k] %in% .TRIAJE_PENDIENTE_FUENTE) next
        m <- is.na(motivo) & casa(nc$patron[k], literal)
        if (nc$motivo[k] == "otro país") m <- m & !espana
        motivo[m] <- nc$motivo[k]
    }
    indicador <- rep(NA_character_, length(literal))
    for (k in rev(seq_len(nrow(ind)))) if (nzchar(ind$patron[k] %||% ""))
        indicador[casa(ind$patron[k], literal)] <- ind$indicador[k]
    org <- acervo_reglas()
    cita <- Reduce(`|`,
        lapply(org$patron[nzchar(org$patron %||% "")], casa, x = literal),
        FALSE)
    indicador[is.na(indicador) & cita] <- "cita a un organismo"
    data.frame(motivo = motivo, indicador = indicador, hecho = hecho,
        stringsAsFactors = FALSE)
}

# ---- Tipo
# ----------------------------------------------------------------------------
#' Tipo que dan las reglas a cada frase (NA si ninguna casa); la regla de menor
#' `orden` gana
#' @keywords internal
.tipo_clasificar <- function(literal, reglas) {
    tipo <- rep(NA_character_, length(literal))
    marcas <- rep(NA_character_, length(literal))
    for (k in rev(seq_len(nrow(reglas)))) {
        m <- regmatches(literal,
            gregexpr(reglas$patron[k], literal, perl = TRUE,
                ignore.case = TRUE))
        hay <- lengths(m) > 0
        if (nzchar(reglas$excepto[k] %||% "")) hay <- hay &
            !grepl(reglas$excepto[k], literal, perl = TRUE, ignore.case = TRUE)
        tipo[hay] <- reglas$tipo[k]
        marcas[hay] <- vapply(m[hay], function(v) {
            v <- unique(tolower(trimws(v)))
            v <- v[!grepl("^[\\d.,%]+$", v, perl = TRUE)]
            if (length(v)) paste(v, collapse = "; ") else NA_character_ }, "")
    }
    data.frame(tipo = tipo, marcas = marcas, stringsAsFactors = FALSE)
}

#' Reclasificar el tipo de las afirmaciones pendientes con las reglas vigentes
#' (regla:tipo-v13)
#'
#' Como [afirmaciones_excepciones()], pero en los dos sentidos (dato, mensaje,
#' propuesta, predicción). Solo toca lo que salió de reglas y
#' nadie ha revisado: `verificado_por` vacío y (pendiente sin contraste, o
#' propuesta/predicción/triaje de regla). Nunca toca los contrastes de
#' series, del asistente o de personas, ni lo descartado. Una frase que ninguna
#' regla reconoce conserva su tipo (no se borra nada).
#' Solo castellano (cada lengua tiene sus reglas). Tras cambiar el tipo vuelve a
#' «pendiente» (predicción: no comprobable); lanzar después
#' [afirmaciones_triaje()]. Deshacer: `.historial` guarda el tipo anterior de
#' cada cambio (acción «retipar»).
#' @param seco TRUE (defecto) solo cuenta; FALSE escribe.
#' @return data.frame (invisible) con id, tipo anterior y nuevo.
#' @export
afirmaciones_retipar <- function(con, reglas = afirmacion_reglas(), seco = TRUE,
        tanda = 2000L) {
    reglas <- .reglas_admitidas(con, reglas)
    a <- DBI::dbGetQuery(con, "SELECT id, origen_id, literal, tipo, estado,
            contrastado_por, cifras, marcas
        FROM afirmacion
        WHERE verificado_por IS NULL AND estado != 'descartada' AND origen_tipo
            != 'comentario_yt' AND ((estado = 'pendiente' AND (contrastado_por
            IS NULL OR contrastado_por LIKE 'regla:propuesta%')) OR (estado =
            'no_comprobable' AND (contrastado_por IN ('regla:triaje-v1',
            'regla:contexto-qwen-v1') OR contrastado_por LIKE
            'regla:acervo-v%')))")
    a <- a[.idioma_de_origen(con, a$origen_id) == "es", , drop = FALSE]
    rt <- .tipo_clasificar(a$literal, reglas)
    a$nuevo <- rt$tipo
    a$marcas_nuevas <- rt$marcas
    cam <- a[!is.na(a$nuevo) & a$nuevo != a$tipo, , drop = FALSE]
    # una propuesta no pasa a predicción
    cam <- cam[!(cam$tipo == "propuesta" & cam$nuevo == "prediccion"), ,
        drop = FALSE]
    tab <- if (nrow(cam)) table(de = cam$tipo, a = cam$nuevo) else NULL
    message(sprintf("Retipar%s: %d de %d afirmaciones cambian de tipo",
        if (seco) " (en seco)" else "", nrow(cam), nrow(a)))
    if (!is.null(tab)) print(tab)
    # un MENSAJE pendiente que ninguna regla actual reconoce (p. ej. «me parece
    # que…» sin asunto público, «alfombra roja» de una gala de cine) o un HECHO
    # pendiente que ninguna regla de hecho reconoce ya («ella ya ha gobernado»)
    # pasa a «descartada» con su motivo (regla:tipo-v16; no se borra,
    # reversible con la acción «retipar_mensaje» del historial). Solo mensajes
    # y hechos pendientes sin contraste ni verificación; el resto conserva su
    # tipo.
    qm <- a[a$tipo %in% c("mensaje", "hecho") & is.na(a$nuevo) & a$estado ==
        "pendiente" & is.na(a$contrastado_por), , drop = FALSE]
    message(sprintf(paste0("Retipar%s: %d mensajes/hechos ya no casan ninguna ",
        "regla y pasan a descartada"), if (seco) " (en seco)" else "",
        nrow(qm)))
    if (!seco && nrow(qm)) {
        .transaccion(con,
            for (ch in split(seq_len(nrow(qm)),
                ceiling(seq_len(nrow(qm)) / 500)))
            DBI::dbExecute(con, "UPDATE afirmacion
                SET estado = 'descartada', contrastado_por = 'regla:tipo-v16',
                    nota_contraste =
                    'Limpieza: ya no es un mensaje político ni un hecho comprobable (ninguna regla casa; regla:tipo-v16) (antes: pendiente)'
                WHERE id = ?",
                params = list(qm$id[ch])))
        .historial(con, "afirmacion", "*", "retipar_mensaje",
            list(version = "tipo-v16", n = nrow(qm),
                ids = paste(qm$id, collapse = " ")))
    }
    # una PROPUESTA que ninguna regla vigente reconoce ya (p. ej. la
    # conducción de programa, «le vamos a dar paso a…») pasa a «descartada»
    # con su motivo (regla:tipo-v17; no se borra, reversible con la acción
    # «retipar_propuesta»).
    qp <- a[a$tipo == "propuesta" & is.na(a$nuevo) & a$estado == "pendiente" &
        grepl("^regla:propuesta", a$contrastado_por), , drop = FALSE]
    message(sprintf(paste0("Retipar%s: %d propuestas ya no casan ninguna ",
        "regla y pasan a descartada"), if (seco) " (en seco)" else "",
        nrow(qp)))
    if (!seco && nrow(qp)) {
        .transaccion(con,
            for (ch in split(seq_len(nrow(qp)),
                ceiling(seq_len(nrow(qp)) / 500)))
            DBI::dbExecute(con, "UPDATE afirmacion
                SET estado = 'descartada', contrastado_por = 'regla:tipo-v17',
                    nota_contraste =
                    'Limpieza: ya no es una propuesta (ninguna regla casa; regla:propuesta-v6, p. ej. conduccion de programa) (antes: propuesta pendiente)'
                WHERE id = ?",
                params = list(qp$id[ch])))
        .historial(con, "afirmacion", "*", "retipar_propuesta",
            list(version = "propuesta-v6", n = nrow(qp),
                ids = paste(qp$id, collapse = " ")))
    }
    if (!seco && nrow(cam)) {
        ver <- .ACERVO_REGLAS
        cam$cifras_nuevas <- .cifras_en(cam$literal)
        .transaccion(con, for (i in seq_len(nrow(cam))) {
            n <- cam$nuevo[i]
            DBI::dbExecute(con,
                paste0("UPDATE afirmacion SET tipo = ?, estado = ?, ",
                    "contrastado_por = ?, nota_contraste = NULL, marcas = ?, ",
                    "cifras = ?, nucleo = NULL, version_reglas = ? WHERE id = ",
                    "?"),
                params = list(n, if (n == "prediccion")
                    "no_comprobable" else "pendiente", if (n == "prediccion")
                    paste0("regla:", ver) else if (n == "propuesta")
                    "regla:propuesta-v4" else NA_character_,
                    cam$marcas_nuevas[i], cam$cifras_nuevas[i], ver, cam$id[i]))
        })
        .historial(con, "afirmacion", "*", "retipar",
            list(version = "tipo-v13", n = nrow(cam),
                cambios = paste0(cam$id, ":", cam$tipo, ">", cam$nuevo,
                    collapse = " ")))
    }
    invisible(cam[, c("id", "tipo", "nuevo", "estado", "contrastado_por")])
}
