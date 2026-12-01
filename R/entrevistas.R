# Entrevistas dentro de los programas completos
#
# La radio y la tele publican el programa entero y, aparte, sus cortes; el
# título del corte dice quién habla y una frase suya («Pilar Bernabé: "Carlos
# Mazón sigue aforado…"»). El programa ya está transcrito: en vez de
# transcribir el corte, se busca su frase en la transcripción del programa de
# ese día y se marca el tramo. Sin GPU.
#
#  1. Del título salen el invitado (lo que va antes de la primera coma o los
#     dos puntos, si parece un nombre) y la consulta: la cita entre comillas
#     o, si no hay, el resto del título. Palabras de 3 letras o más, sin
#     tildes y sin palabras vacías; hacen falta 4 o más.
#  2. Ventanas de 45 s de la transcripción de cada programa del mismo canal
#     publicado ese día o el anterior: puntuación = parte de las palabras de la
#     consulta que salen en la ventana. Se queda la mejor si llega a 0,6
#     (0,8 si el título no trae cita entre comillas).
#  3. Tramo: la voz que más habla en esa ventana (si hay voces separadas) y
#     sus turnos alrededor, como mucho la duración del corte (10 min si no se
#     sabe), más 30 s antes para la presentación. Es aproximado.
#     tramo-v2: manda una voz nueva de la ventana (que no habla antes del
#     comienzo posible del corte), no el presentador, que habla todo el
#     programa (si no, Vicky Luengo y Mario Vidal empezaban en el boletín).
#     Sin cita entre comillas, el nombre del invitado no entra en la consulta.
#
# Lo marca asistente:claude, sin verificar.

.ent_norma <- function(x, vacias) {
    x <- stringi::stri_trans_general(tolower(x), "Latin-ASCII")
    w <- regmatches(x, gregexpr("[a-z0-9]{3,}", x))
    lapply(w, function(v) v[!v %in% vacias])
}

.ent_titulo <- function(titulo) {
    t <- .hx_texto(titulo)
    cita <- regmatches(t, regexpr("[\"«“‘'][^\"»”’']{12,}[\"»”’']", t))
    antes <- trimws(sub("^([^,:]{3,60})[,:].*$", "\\1", t))
    invitado <- if (antes != t && grepl("^\\p{Lu}", antes, perl = TRUE) &&
        length(strsplit(antes, "\\s+")[[1]]) <= 6 &&
        !grepl(paste0("(?i)\\b(sobre|el|la|los|las|del|portada|tertulia|",
            "secci[oó]n|entrevista)\\b"), antes, perl = TRUE))
        antes else NA_character_
    resto <- if (length(cita)) cita else sub("^[^:]*:\\s*", "", t)
    # sin cita, el nombre del invitado no cuenta en la consulta («Pepe
    # Álvarez, secretario general de UGT» casaba con el boletín que lo
    # nombra): solo lo que el título dice además del nombre
    if (!length(cita) &&
        !is.na(invitado)) resto <- trimws(sub("^[^,:]{3,60}[,:]\\s*", "", t))
    list(invitado = invitado, consulta = resto, con_cita = length(cita) > 0)
}

#' Localizar los cortes dentro de los programas transcritos
#'
#' @param desde Fecha mínima de publicación del corte.
#' @param rehacer Volver a localizar los ya localizados.
#' @return Número de cortes localizados (invisible).
#' @export
#' @param seco Si TRUE, no escribe: devuelve los tramos calculados.
cortes_localizar <- function(con, desde = "2026-06-01", rehacer = FALSE,
    umbral = 0.6, hasta = NULL, seco = FALSE) {
    vacias <- c(
        readLines("modelo/hoy/palabras_vacias.txt", warn = FALSE,
            encoding = "UTF-8"),
        grep("^#",
            readLines("modelo/hechos/vacias_habla.txt", warn = FALSE,
                encoding = "UTF-8"), value = TRUE, invert = TRUE)
    )
    vacias <- unique(stringi::stri_trans_general(tolower(vacias),
        "Latin-ASCII"))
    cortes <- DBI::dbGetQuery(con, sprintf(
        "SELECT p.id, p.canal_id, p.titulo, p.duracion_s,
                substr(p.publicado_en, 1, 10) AS dia
            FROM pieza p
            WHERE p.tipo_pieza = 'corte' AND p.publicado_en >= ? %s %s AND
                EXISTS (SELECT 1 FROM pieza q JOIN transcripcion t ON
                t.fuente_id = q.fuente_id WHERE q.canal_id = p.canal_id AND
                q.tipo_pieza = 'programa' AND substr(q.publicado_en, 1, 10)
                BETWEEN date(substr(p.publicado_en, 1, 10), '-1 day') AND
                substr(p.publicado_en, 1, 10))",
        if (rehacer) "" else paste0("AND NOT EXISTS (SELECT 1 FROM ",
            "pieza_tramo pt WHERE pt.pieza_id = p.id)"),
        # hasta (R/rehacer.R): solo los cortes de unos días, al
        # rehacer una emisión
        if (is.null(hasta)) "" else sprintf("AND p.publicado_en < '%s'",
            gsub("[^0-9T:Z-]", "", hasta))
    ), params = list(desde))
    if (!nrow(cortes)) {
        message("Cortes: nada nuevo que localizar")
        return(invisible(0L))
    }
    memo <- list()
    segs_de <- function(tid) {
        if (is.null(memo[[tid]])) {
            s <- DBI::dbGetQuery(con, "SELECT t_inicio, t_fin, texto,
                    hablante_local
                FROM transcripcion_segmento
                WHERE transcripcion_id = ? AND excluido IS NULL AND t_inicio IS
                    NOT NULL
                ORDER BY t_inicio, n", params = list(tid))
            s$w <- .ent_norma(s$texto, vacias)
            memo[[tid]] <<- s
        }
        memo[[tid]]
    }
    # los cortes sin pareja no se reintentan en cada pasada. Se apuntan en
    # data/cache/cortes_intentados.tsv (pieza_id, version, claves = huella de
    # las transcripciones candidatas) y se reintentan solo
    # si cambia la versión, llega una transcripción candidata nueva (cambia la
    # huella) o el corte tiene menos de 3 días.
    # Borrar el fichero = reintentarlo todo. Con rehacer = TRUE no se usa.
    f_int <- "data/cache/cortes_intentados.tsv"
    v_tramo <- "tramo-v2"
    intentados <- if (!rehacer && file.exists(f_int)) utils::read.delim(f_int,
        colClasses = "character", quote = "") else NULL
    if (is.null(intentados)) intentados <- data.frame(pieza_id = character(),
        version = character(), claves = character())
    reciente <- format(Sys.Date() - 3)
    claves_vistas <- character()
    saltados <- 0L
    filas <- list()
    for (i in seq_len(nrow(cortes))) {
        ct <- cortes[i, ]
        ti <- .ent_titulo(ct$titulo)
        q <- unique(.ent_norma(ti$consulta, vacias)[[1]])
        # con menos de 4 palabras no se busca la cita, pero sí el saludo en
        # antena (2.º método)
        if (length(q) < 4 && is.na(ti$invitado)) next
        tids <- DBI::dbGetQuery(con, "SELECT t.id
            FROM pieza q
            JOIN transcripcion t ON t.fuente_id = q.fuente_id
            WHERE q.canal_id = ? AND q.tipo_pieza = 'programa' AND
                substr(q.publicado_en, 1, 10) BETWEEN date(?, '-1 day') AND ?",
            params = list(ct$canal_id, ct$dia, ct$dia)
        )$id
        clave <- if (length(tids)) digest::digest(paste(sort(tids),
            collapse = ","), algo = "md5", serialize = FALSE) else "-"
        j <- match(ct$id, intentados$pieza_id)
        if (!is.na(j) && intentados$version[j] == v_tramo &&
            intentados$claves[j] == clave && ct$dia < reciente) {
            saltados <- saltados + 1L
            next
        }
        claves_vistas[ct$id] <- clave
        mejor <- list(p = 0)
        for (tid in if (length(q) >= 4) tids else character(0)) {
            s <- segs_de(tid)
            if (!nrow(s)) next
            # ventana de 45 s desde cada segmento
            fin <- findInterval(s$t_inicio + 45, s$t_inicio)
            for (k in seq_len(nrow(s))) {
                w <- unlist(s$w[k:fin[k]])
                p <- mean(q %in% w)
                if (p > mejor$p) mejor <- list(p = p, tid = tid, k = k,
                    fin = fin[k])
            }
        }
        # sin cita entre comillas, la consulta es el título (más corto y
        # genérico): se exige más
        metodo <- "cita_titulo_v1"
        if (mejor$p < if (ti$con_cita) umbral else max(umbral, 0.8)) {
            # 2.º método (caso Bustinduy en Malas lenguas): si el
            # título dice quién es, el saludo o la
            # presentación en antena de ese nombre, aunque Whisper lo oiga mal
            # («Gusti Nui, bienvenido»)
            if (is.na(ti$invitado) ||
                !grepl(paste0("^", .ENT_N, "$"), ti$invitado, perl = TRUE)) next
            pa <- .ent_patrones_antena(.ent_cargo_re())[c("nombre_saludo",
                "saludo_nombre", "con_nosotros")]
            mejor <- list(p = 0)
            for (tid in tids) {
                s <- segs_de(tid)
                h <- grep(paste0("(?i)buen[oa]s\\s+(d[ií]as|tardes|noches)|",
                    "bienvenid|\\bhola\\b|qu[ée]\\s+tal|con nosotros|nos ",
                    "acompa"), s$texto, perl = TRUE)
                for (k in h) {
                    txt <- paste(s$texto[max(1, k - 1):k], collapse = " ")
                    z <- .ent_candidatos(txt, pa)
                    if (is.null(z) || !nrow(z)) next
                    if (any(!is.na(vapply(z$nombre, .ent_casar, "",
                        dia = ti$invitado)))) {
                        mejor <- list(p = 1, tid = tid, k = k,
                            fin = min(nrow(s), k + 10))
                        break
                    }
                }
                if (mejor$p > 0) break
            }
            if (mejor$p == 0) next
            metodo <- "invitado_antena_v1"
        }
        s <- segs_de(mejor$tid)
        t_cita <- s$t_inicio[mejor$k]
        dur <- if (is.na(ct$duracion_s) || ct$duracion_s <
            30) 600 else ct$duracion_s
        voz <- s$hablante_local[mejor$k:mejor$fin]
        # tramo-v2: entre las voces de la ventana, primero las nuevas (su primer
        # turno en el programa es
        # posterior al comienzo posible del corte): el invitado; el presentador
        # habla desde antes
        if (!all(is.na(voz))) {
            vv <- s[mejor$k:mejor$fin, ]
            vv <- vv[!is.na(vv$hablante_local), ]
            habla <- sort(tapply(vv$t_fin - vv$t_inicio, vv$hablante_local,
                sum), decreasing = TRUE)
            primero <- tapply(s$t_inicio, s$hablante_local, min)[names(habla)]
            nuevas <- names(habla)[primero >= t_cita - dur]
            voz <- if (length(nuevas)) nuevas[1] else names(habla)[1]
        } else voz <- NA_character_
        if (metodo == "invitado_antena_v1") {
            # desde el saludo: la voz que más habla (sin contar a quien saluda)
            # en los minutos siguientes, hasta su último turno
            a0 <- s$hablante_local[mejor$k]
            tras <- s[s$t_inicio >= t_cita & s$t_inicio <= t_cita + dur &
                !is.na(s$hablante_local) & (s$hablante_local != a0) %in% TRUE, ]
            voz <- if (nrow(tras)) names(sort(tapply(tras$t_fin - tras$t_inicio,
                tras$hablante_local, sum),
                decreasing = TRUE))[1] else NA_character_
            ini <- t_cita + 30 # (el tramo empieza 30 s antes: en el saludo)
            fin_t <- if (is.na(voz)) t_cita +
                dur else max(tras$t_fin[tras$hablante_local == voz])
        } else if (!is.na(voz)) {
            cerca <- s[!is.na(s$hablante_local) & s$hablante_local == voz &
                s$t_inicio >= t_cita - dur & s$t_inicio <= t_cita + dur, ]
            # tramo-v2: solo los turnos seguidos de esa voz alrededor de la cita
            # (huecos de 3 min como mucho): un
            # segmento suelto mal asignado mucho antes no adelanta el comienzo
            j0 <- which.min(abs(cerca$t_inicio - t_cita))
            a <- j0
            b <- j0
            while (a > 1 && cerca$t_inicio[a] - cerca$t_fin[a - 1] <=
                180) a <- a - 1
            while (b < nrow(cerca) && cerca$t_inicio[b + 1] - cerca$t_fin[b] <=
                180) b <- b + 1
            ini <- max(cerca$t_inicio[a], t_cita - dur)
            fin_t <- min(cerca$t_fin[b], ini + dur * 1.15)
        } else {
            ini <- max(0, t_cita - dur / 2)
            fin_t <- ini + dur
        }
        filas[[length(filas) + 1]] <- data.frame(
            pieza_id = ct$id, transcripcion_id = mejor$tid,
            t_inicio = round(max(0, ini - 30), 1), t_fin = round(fin_t, 1),
            t_cita = round(t_cita, 1), hablante_local = voz,
            invitado = ti$invitado, puntuacion = round(mejor$p, 3),
            metodo = metodo, creado_por = "asistente:claude",
            creado_en = .ahora()
        )
    }
    # apuntar los intentados sin coincidencia (y quitar los que ya la tienen)
    if (!seco && !rehacer) {
        ok <- if (length(filas)) vapply(filas, function(f) f$pieza_id,
            "") else character()
        nuevos <- claves_vistas[setdiff(names(claves_vistas), ok)]
        ya <- intentados[!(intentados$pieza_id %in%
            c(names(claves_vistas), ok)), , drop = FALSE]
        if (length(nuevos)) ya <- rbind(ya,
            data.frame(pieza_id = names(nuevos), version = v_tramo,
                claves = unname(nuevos)))
        tryCatch(
            {
                dir.create(dirname(f_int), showWarnings = FALSE,
                    recursive = TRUE)
                utils::write.table(ya, paste0(f_int, ".tmp"), sep = "\t",
                    quote = FALSE, row.names = FALSE)
                file.rename(paste0(f_int, ".tmp"), f_int)
            },
            error = function(e) NULL
        )
    }
    if (saltados) message(sprintf(paste0("Cortes: %d sin pareja ya ",
        "intentados, no se reintentan"), saltados))
    if (!length(filas) && (seco || !rehacer)) {
        message(sprintf("Cortes: 0 de %d localizados", nrow(cortes)))
        return(invisible(if (seco) NULL else 0L))
    }
    x <- if (length(filas)) do.call(rbind, filas) else NULL
    if (seco) return(x)
    .transaccion(con, {
        # al rehacer se quitan también los tramos de los cortes que ya no se
        # localizan
        DBI::dbExecute(con,
            sprintf("DELETE FROM pieza_tramo WHERE pieza_id IN (%s)",
                .lista_sql(if (rehacer) cortes$id else x$pieza_id)))
        if (!is.null(x)) DBI::dbAppendTable(con, "pieza_tramo", x)
        .historial(con, "pieza_tramo", "*", "cortes_localizar",
            list(cortes = nrow(cortes), localizados = NROW(x),
                version = "tramo-v2"))
    })
    message(sprintf("Cortes: %d de %d localizados en su programa", NROW(x),
        nrow(cortes)))
    invisible(NROW(x))
}

# -----------------------------------------------------------------------------
# A quién se entrevista (regla:entrevistado-v1; sin verificar). Para las
# piezas de tipo entrevista y las que llevan
# «entrevista» en el título. Por reglas fijas, sin LLM, en este orden:
#  1. Texto de la emisora (título y descripción del RSS o la página):
#     «entrevista(mos) a X», «hablamos/charlamos/conversamos con X», «recibe a
#     X»,
#     «X, <cargo>», «X es (el|la) <cargo>», «el/la <cargo> (de …) X» y, en el
#     título, un tramo entre separadores que es solo un nombre («La Entrevista |
#     X», «#508: X - …»).
#  2. Transcripción, primeros 3 minutos: el presentador presenta al invitado
#     («X, buenos días», «buenas noches, X», «tenemos con nosotros a X»,
#     «X es el ministro de…») y otra voz pasa a hablar mucho (al menos un 25 %
#     del total y en el minuto siguiente).
#  3. Si nada casa, «invitado sin identificar».
# Un nombre vale si es una persona de la base (nombre completo o corto único)
# o si lleva un cargo de modelo/hechos/cargos.txt al lado. Los nombres que se
# repiten en muchas piezas del mismo canal (presentadores) no cuentan.
# -----------------------------------------------------------------------------
.ENT_W <- "\\p{Lu}[\\p{Ll}'’]+(?:-\\p{Lu}?[\\p{Ll}]+)?"
.ENT_N <- paste0("(", .ENT_W, "(?:\\s+(?:(?:de|del|de la|de los)\\s+)?", .ENT_W,
    "){1,3})")
# primeras palabras que no son nombre de pila (inicio de frase, cargos,
# instituciones)
.ENT_NO <- c(
    "El", "La", "Los", "Las", "Lo", "Un", "Una", "En", "Con", "Por", "Para",
    "Hoy", "Este", "Esta", "Estos", "Ese", "Esa",
    "Del", "Al", "Y", "O", "Pero", "Que", "Qué", "Quién", "Cómo", "Muy",
    "Buenos", "Buenas", "Hola", "Bienvenido", "Bienvenida",
    "Señor", "Señora", "Don", "Doña", "Radio", "Cadena", "Onda", "Partido",
    "Gobierno", "Congreso", "Senado", "Tribunal",
    "Comunidad", "Ministerio", "Junta", "Generalitat", "Xunta", "Consejo",
    "Audiencia", "Universidad", "Instituto", "Centro",
    "Estados", "Unión", "Naciones", "Casa", "Real", "Moncloa", "Hacienda",
    "Interior", "Sanidad", "Educación", "Trabajo",
    "Presidente", "Presidenta", "Ministro", "Ministra", "Alcalde", "Alcaldesa",
    "Secretario", "Secretaria", "Portavoz",
    "Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado", "Domingo",
    "The", "Ser", "Hora", "Más", "Entrevista",
    "Episodio", "Especial", "Programa", "Podcast", "Capítulo", "Nos", "Les",
    "Le", "Sí", "No", "Aquí", "Ahora", "Bueno",
    "Gracias", "Feliz", "San", "Santa", "Comisiones", "Asociación",
    "Federación", "Fundación", "Sindicato", "Confederación", "Plataforma",
    "Colegio", "Nuestra", "Nuestro", "Su", "Sus", "Mi", "Tu", "Todo", "Todos",
    "Toda", "Ya"
)
.ent_sin <- function(x) gsub("\\s+", " ",
    trimws(stringi::stri_trans_general(tolower(x), "Latin-ASCII")))
.ent_html <- function(x) {
    x <- ifelse(is.na(x), "", x)
    vapply(x, function(z) if (!grepl("&|<", z)) z else
        tryCatch(xml2::xml_text(xml2::read_html(paste0("<p>",
            gsub("<br\\s*/?>", " ", z), "</p>"))), error = function(e) z), "",
        USE.NAMES = FALSE)
}

# claves de personas de la base: las de HOY (medios_claves) y el nombre completo
# de
# cada persona y su forma corta (sin el último apellido), si es única
.ent_claves <- function(con, claves = NULL) {
    if (is.null(claves)) claves <- medios_claves(con,
        alias = "modelo/medios/alias.csv")
    pe <- DBI::dbGetQuery(con,
        "SELECT id, nombre FROM ente WHERE tipo = 'persona'")
    w <- strsplit(pe$nombre, "\\s+")
    corta <- vapply(w,
        function(v) if (length(v) >= 3) paste(v[-length(v)],
            collapse = " ") else NA_character_, "")
    k <- rbind(
        data.frame(clave = claves$clave, ente_id = claves$ente_id),
        data.frame(clave = pe$nombre, ente_id = pe$id),
        data.frame(clave = corta[!is.na(corta)], ente_id = pe$id[!is.na(corta)])
    )
    k$n <- .ent_sin(k$clave)
    k <- unique(k[lengths(strsplit(k$n, " ")) >= 2, c("n", "ente_id")])
    amb <- unique(k$n[duplicated(k$n)])
    k <- k[!k$n %in% amb, ]
    k$nombre <- pe$nombre[match(k$ente_id, pe$id)]
    k$completo <- k$n == .ent_sin(k$nombre)
    k
}
# persona de la base para un nombre: la clave igual o contenida (palabras
# completas) en él
.ent_cotejar <- function(nom, k) {
    n <- .ent_sin(nom)
    j <- match(n, k$n)
    if (is.na(j)) {
        # contenida solo si es el nombre completo de la persona («Mónica García»
        # no es «Mónica García Prieto»)
        # (tramos seguidos de palabras del nombre frente a los nombres
        # completos: igual que buscar cada
        # nombre completo dentro, pero sin recorrer toda la lista)
        w <- strsplit(n, " ")[[1]]
        tramos <- unlist(lapply(seq_along(w),
            function(i) vapply(i:length(w),
                function(j) paste(w[i:j], collapse = " "), "")))
        dentro <- which(k$completo & k$n %in% tramos)
        if (length(dentro)) j <- dentro[which.max(nchar(k$n[dentro]))]
    }
    if (is.na(j)) NULL else list(ente_id = k$ente_id[j], nombre = k$nombre[j])
}
# Clave fonética sencilla del español (b/v, c/k/qu, ce/ze/se, ge/je, ll/y/i, h
# muda, dobles) para casar
# nombres oídos por Whisper con nombres escritos («Gusti Nui» ~ «Bustinduy»)
.ent_fon <- function(x) {
    x <- gsub("[^a-z ]", "", gsub("-", " ", .ent_sin(x)))
    x <- gsub("ch", "X", x)
    x <- gsub("qu", "k", x)
    x <- gsub("gu(?=[ei])", "g", x, perl = TRUE)
    x <- gsub("g(?=[ei])", "j", x, perl = TRUE)
    x <- gsub("c(?=[ei])", "s", x, perl = TRUE)
    x <- chartr("czvwy", "ksbui", x)
    x <- gsub("ll", "i", x)
    x <- gsub("h", "", x)
    x <- gsub("x", "ks", x)
    gsub("([a-z])\\1+", "\\1", x)
}
# nombre conocido que corresponde a un nombre oído en antena, o NA. `dia`:
# nombres de los cortes y
# descripciones del canal ese día (casan también por el apellido solo: «Gusti
# Nui» ~ «Pablo Bustinduy»);
# `base`: nombres completos de la base (solo el nombre entero, muy parecido:
# distancia ≤ 15 %)
.ent_casar <- function(oido, dia = character(0), base = NULL,
    escritos = character(0), pila = character(0)) {
    o <- gsub(" ", "", .ent_fon(oido))
    if (nchar(o) < 5) return(NA_character_)
    rel <- function(a, b) as.numeric(utils::adist(a, b)) /
        pmax(nchar(a), nchar(b))
    ow <- strsplit(.ent_fon(oido), " ")[[1]]
    ow <- ow[!ow %in% c("de", "del", "la", "los", "i")]
    # nunca se cambia de nombre de pila (ni de género): si lo oído empieza por
    # un nombre de pila conocido,
    # el nombre escrito tiene que empezar por el mismo (clave fonética igual)
    # («José Antonio Narasco» no puede ser «María José Navarro»)
    mismo_pila <- function(f) !(length(ow) >= 2 && ow[1] %in% pila) |
        vapply(f, function(v) length(v) >= 1 && v[1] == ow[1], NA)
    if (length(dia)) {
        dia <- unique(dia)
        f <- strsplit(.ent_fon(dia), " ")
        f <- lapply(f, function(v) v[!v %in% c("de", "del", "la", "los", "i")])
        full <- vapply(f, paste, "", collapse = "")
        ult <- vapply(f, function(v) utils::tail(v, 1), "")
        ult2 <- vapply(f, function(v) paste(utils::tail(v, 2), collapse = ""),
            "")
        par <- vapply(f, function(v) length(ow) >= 2 && length(v) >= 2 &&
            rel(ow[1], v[1]) <= 1 / 3 &&
            rel(utils::tail(ow, 1), utils::tail(v, 1)) <= 0.25, NA)
        d <- pmin(rel(o, full), ifelse(nchar(ult) >= 5, rel(o, ult), 1),
            rel(o, ult2))
        d[par] <- 0
        d[!mismo_pila(f)] <- 1
        # si lo oído empieza por un nombre de pila conocido, el apellido tiene
        # que parecerse por sí solo
        # («Juan Baño» no es «Juan Lobato»); el apellido suelto o el nombre
        # entero, solo si el principio
        # tampoco es un nombre de pila («Gusti Nui» ~ «Bustinduy»)
        if (length(ow) >= 2 && ow[1] %in% pila) d[!par] <- 1
        if (min(d) <= 0.3) return(dia[which.min(d)])
    }
    # cualquier nombre que la emisora escribió ese día en títulos o
    # descripciones: solo el nombre entero
    # (≤ 25 %) o nombre de pila y apellido parecidos, no el apellido solo
    if (length(escritos)) {
        escritos <- unique(escritos)
        f <- lapply(strsplit(.ent_fon(escritos), " "),
            function(v) v[!v %in% c("de", "del", "la", "los", "i")])
        d <- rel(o, vapply(f, paste, "", collapse = ""))
        par <- vapply(f, function(v) length(ow) >= 2 && length(v) >= 2 &&
            rel(ow[1], v[1]) <= 1 / 3 &&
            rel(utils::tail(ow, 1), utils::tail(v, 1)) <= 0.25, NA)
        d[par] <- 0
        d[!mismo_pila(f)] <- 1
        if (length(ow) >= 2 && ow[1] %in% pila) d[!par] <- 1
        if (min(d) <= 0.25) return(escritos[which.min(d)])
    }
    # sin respaldo escrito, la base solo por clave fonética igual en el nombre
    # de pila y en un apellido
    # (nunca por distancia de edición), y si esa clave es de una sola persona;
    # nombre y dos apellidos
    if (!is.null(base) && length(ow) >= 2) {
        # nombre y dos apellidos (o el nombre entero si en la base tiene dos
        # palabras): «Mónica García» no casa
        # por fonética con «Mónica García Gómez»; para eso está el cotejo exacto
        j <- match(paste(utils::head(ow, 3), collapse = " "), base$clave)
        if (!is.na(j)) return(base$nombre[j])
    }
    NA_character_
}
# solo para revisar a mano: el parecido con la base que antes se publicaba (≤ 15
# % del nombre entero)
.ent_parecido <- function(oido, base_fon) {
    o <- gsub(" ", "", .ent_fon(oido))
    if (nchar(o) < 10 || !length(base_fon)) return(NA_character_)
    d <- as.numeric(utils::adist(o, base_fon)) / pmax(nchar(o), nchar(base_fon))
    if (min(d) <= 0.15) names(base_fon)[which.min(d)] else NA_character_
}
.ent_cargo_re <- local({
    memo <- NULL
    function() {
        if (is.null(memo)) {
            v <- grep("^\\s*(#|$)",
                readLines("modelo/hechos/cargos.txt", warn = FALSE,
                    encoding = "UTF-8"), value = TRUE, invert = TRUE)
            memo <<- paste0("(?:ex-?)?(?:", paste(trimws(v), collapse = "|"),
                ")")
        }
        memo
    }
})
# candidatos en un texto: nombre, cargo (si lo hay), posición y patrón
.ent_candidatos <- function(txt, pats) {
    out <- list()
    for (nm in names(pats)) {
        m <- gregexpr(pats[[nm]], txt, perl = TRUE)[[1]]
        if (m[1] < 0) next
        cs <- attr(m, "capture.start")
        cl <- attr(m, "capture.length")
        cn <- attr(m, "capture.names")
        for (r in seq_along(m)) {
            g <- function(nombre) {
                c <- which(cn == nombre)
                if (!length(c) || cs[r, c] < 1 || cl[r, c] <
                    1) NA_character_ else substr(txt, cs[r, c], cs[r, c] +
                        cl[r, c] - 1)
            }
            out[[length(out) + 1]] <- data.frame(
                nombre = g("n"), cargo = g("c"), pos = m[r], patron = nm,
                evidencia = substr(txt, max(1, m[r] - 20), m[r] +
                    attr(m, "match.length")[r] + 20)
            )
        }
    }
    if (!length(out)) return(NULL)
    x <- do.call(rbind, out)
    x <- x[!is.na(x$nombre), ]
    # el nombre no empieza por una palabra que no es nombre de pila; recorte de
    # palabras de enlace al final
    x$nombre <- sub("\\s+(y|i|de|del)$", "", gsub("\\s+", " ", x$nombre))
    # tratamiento delante del nombre («Querido Sixto», «Admirado Javier Otero»,
    # «Doctora Laura…»)
    x$nombre <- sub(paste0("^(?:Querid[oa]|Admirad[oa]|Estimad[oa]|",
        "Director[a]?|Doctor[a]?|Profesor[a]?|Maestr[oa]|Amig[oa])\\s+"), "",
        x$nombre, perl = TRUE)
    x[!sub("\\s.*$", "", x$nombre) %in% .ENT_NO &
        lengths(strsplit(x$nombre, "\\s+")) >= 2, ]
}
.ent_patrones <- function(C, N = .ENT_N) {
    min <- "(?:[\\p{Ll}áéíóúñ]+,?\\s+){0,6}?"
    list(
        verbo = paste0(
            paste0("(?i:entrevista(?:mos|n)?|entrevisto|charla(?:mos)?|habla(",
                "?:mos)?|hablo|conversa(?:mos)?|converso|recibe|recibimos|",
                "nos visita)\\s+"),
            "(?i:(?:a|al|con)\\s+)?(?i:(?:el|la|los|las)\\s+)?(?:(?<c>", C,
            ")\\s+)?", min, "(?<n>", substr(N, 2, nchar(N))
        ),
        coma_cargo = paste0("(?<n>", substr(N, 2, nchar(N) - 1),
            "),\\s+(?i:(?:el|la|un|una|nuevo|nueva|actual)\\s+)?(?<c>(?i:", C,
            "))\\b"),
        es_cargo = paste0("(?<n>", substr(N, 2, nchar(N) - 1),
            paste0("),?\\s+(?i:(?:ella|[ée]l)\\s+)?(?i:es|fue|era)\\s+(?i:(?:",
                "el|la|un|una)\\s+)?(?:[\\p{Ll}]+\\s+){0,2}?(?<c>(?i:"), C,
            "))\\b"),
        cargo_nombre = paste0("\\b(?i:el|la)\\s+(?<c>(?i:", C,
            "))(?:\\s+(?i:de|del|en)\\s+[^,.;:]{1,60}?,)?\\s+(?<n>",
            substr(N, 2, nchar(N) - 1), ")")
    )
}
.ent_patrones_antena <- function(C, N = .ENT_N) {
    sal <- paste0("(?i:muy\\s+)?(?i:buen[oa]s\\s+(?:d[ií]as|tardes|noches)|",
        "bienvenid[oa]s?|hola|qu[ée]\\s+tal|encantad[oa]s?)")
    n <- paste0("(?<n>", substr(N, 2, nchar(N) - 1), ")")
    list(
        nombre_saludo = paste0(n, ",?\\s+", sal),
        saludo_nombre = paste0(sal, ",?\\s+(?i:se[ñn]ora?\\s+)?", n),
        con_nosotros = paste0(
            paste0("(?i:tenemos con nosotros a|est[aá] con nosotros|nos ",
                "acompa[ñn]a|saludamos a|con nosotros est[aá]|tenemos al ",
                "tel[eé]fono a|al tel[eé]fono)\\s+"),
            "(?i:(?:el|la)\\s+)?(?:(?<c>(?i:", C,
            "))\\s+)?(?:[\\p{Ll}áéíóúñ]+,?\\s+){0,6}?", n
        ),
        es_cargo = .ent_patrones(C, N)$es_cargo,
        coma_cargo = .ent_patrones(C, N)$coma_cargo
    )
}

#' Identificar a quién se entrevista (regla:entrevistado-v1)
#'
#' @param piezas data.frame con id, canal_id, canal, titulo, descripcion,
#'   transcripcion_id.
#' @param k Claves de personas (`.ent_claves()`).
#' @return data.frame: id, nombre, ente_id, cargo, t, origen
#'   («titulo», «descripcion», «antena» o «sin_identificar»), patron, evidencia.
#' @param cache Nombre de la caché por pieza (`.hx_cache_leer()`,
#'   incremental): solo se rehacen las piezas cuyo título, descripción, canal,
#'   segmentos o titulares vecinos cambiaron; resultado idéntico al de sin
#'   caché. NULL = sin caché.
#' @noRd
.hx_entrevistado <- function(con, piezas, k = .ent_claves(con),
        cache = NULL) {
    # ámbito:
    # las piezas de tipo entrevista o con «entrevista» en el título pasan por
    # todos los pasos; el resto
    # (programas, tertulias…) solo por «entrevista a / hablamos con X» en la
    # descripción y por el
    # saludo en antena en cualquier minuto, con la voz del invitado hablando 2,5
    # min o más después
    if (is.null(piezas$ambito)) piezas$ambito <- TRUE
    C <- .ent_cargo_re()
    pd <- .ent_patrones(C)
    pa <- .ent_patrones_antena(C)
    # en programas, la descripción solo con el verbo pegado al nombre
    # («entrevista a X», «hablamos con el ministro X»;
    # no «hablamos de la boda de X»)
    pp <- list(verbo = paste0(
        paste0("(?i:entrevista(?:mos|n)?\\s+(?:[\\p{Ll}áéíóúñ]+\\s+){0,3}?a|",
            "entrevisto\\s+a|(?:charla|habla|conversa)(?:mos)?\\s+con|",
            "hablo\\s+con|converso\\s+con|recibe\\s+a|recibimos\\s+a|nos ",
            "visita)\\s+"),
        "(?i:(?:al|el|la)\\s+)?(?:(?<c>", C, ")\\s+)?(?<n>",
        substr(.ENT_N, 2, nchar(.ENT_N))
    ))
    sep <- paste0("\\s*(?:[|:–—\"«»“”]|\\s-\\s|^-\\s|#\\d+(?:\\s*\\([AB]\\))",
        "?|\\bEntrevista\\b(?:\\s+(?:a|con))?|\\bLa Entrevista\\b|\\s&\\s|",
        "\\s[yi]\\s)+\\s*")
    titulo <- .ent_html(piezas$titulo)
    desc <- .ent_html(piezas$descripcion)
    pila <- .hx_nombres_pila(con)
    # vale si es persona de la base o lleva cargo al lado; tras «entrevista a /
    # hablamos con…» o
    # como tramo del título, también si empieza por un nombre de pila de la
    # base; un tramo del
    # título, también si la descripción repite el nombre
    # en antena, un saludo con nombre y apellido vale aunque no sea de la base:
    # lo confirma la comprobación de voces
    vale <- function(x, otro = "", libre = character(0)) {
        if (is.null(x) || !nrow(x)) return(NULL)
        db <- lapply(x$nombre, .ent_cotejar, k = k)
        x$ente_id <- vapply(db, function(d) d$ente_id %||% NA_character_, "")
        es_pila <- .ent_sin(sub("\\s.*$", "", x$nombre)) %in% pila
        repite <- x$patron == "titulo_tramo" & nzchar(otro) &
            vapply(x$nombre, function(n) grepl(n, otro, fixed = TRUE), NA)
        x$nombre <- ifelse(is.na(x$ente_id), x$nombre,
            vapply(db, function(d) d$nombre %||% NA_character_, ""))
        x <- x[!is.na(x$ente_id) | !is.na(x$cargo) |
            (x$patron %in% c("verbo", "titulo_tramo") & es_pila) | repite |
            x$patron %in% libre, ]
        if (!nrow(x)) NULL else x[order(is.na(x$ente_id), x$pos), ]
    }
    # un nombre oído en antena solo se publica si casa con alguien conocido
    # («Gusti Nui» era Whisper oyendo «Bustinduy»): la base (exacto, o casi
    # igual el nombre
    # entero) o los nombres que dan
    # los cortes, títulos y descripciones del mismo canal ese día y el anterior
    # y el siguiente (también por el apellido)
    kb <- k[k$completo, ]
    base_fon <- stats::setNames(gsub(" ", "", .ent_fon(kb$nombre)), kb$nombre)
    base_fon <- base_fon[nchar(base_fon) >= 10 & !duplicated(base_fon)]
    # clave «nombre de pila + apellido» (fonética) de cada persona de la base;
    # las claves de varias personas no valen
    fw <- lapply(strsplit(.ent_fon(kb$nombre), " "),
        function(v) v[!v %in% c("de", "del", "la", "los", "i")])
    bc <- do.call(rbind,
        lapply(seq_along(fw), function(i) if (length(fw[[i]]) >= 2)
        data.frame(clave = paste(utils::head(fw[[i]], 3), collapse = " "),
            nombre = kb$nombre[i])))
    bc <- unique(bc)
    bc <- bc[!bc$clave %in% bc$clave[duplicated(bc$clave)], ]
    pila_fon <- unique(.ent_fon(pila))
    posibles <- list()
    memo_dia <- list()
    memo_q <- list()
    # titulares del canal el día y los dos vecinos (con su firma para la caché)
    q_dia <- function(canal_id, dia) {
        clave <- paste(canal_id, dia)
        if (is.null(memo_q[[clave]])) memo_q[[clave]] <<- {
            q <- if (is.na(dia)) data.frame(titulo = character(0),
                descripcion = character(0)) else
                DBI::dbGetQuery(con,
                    paste0("SELECT titulo, descripcion FROM pieza WHERE ",
                        "canal_id = ? AND substr(publicado_en, 1, 10) ",
                        "BETWEEN date(?, '-1 day') AND date(?, '+1 day')"),
                    params = list(canal_id, dia, dia)
                )
            list(q = q, h = if (is.null(cache)) NULL else digest::digest(q))
        }
        memo_q[[clave]]
    }
    nombres_dia <- function(canal_id, dia) {
        clave <- paste(canal_id, dia)
        if (is.null(memo_dia[[clave]])) {
            q <- q_dia(canal_id, dia)$q
            tt <- stringi::stri_trans_nfc(.ent_html(q$titulo))
            dd <- stringi::stri_trans_nfc(.ent_html(q$descripcion))
            n <- c(
                vapply(tt, function(t) .ent_titulo(t)$invitado, ""),
                unlist(lapply(c(tt, dd), function(t) {
                    z <- .ent_candidatos(t, pd)
                    if (is.null(z)) character(0) else z$nombre
                }))
            )
            n <- unique(trimws(n[!is.na(n)]))
            esc <- unique(unlist(regmatches(c(tt, dd),
                gregexpr(.ENT_N, c(tt, dd), perl = TRUE))))
            memo_dia[[clave]] <<- list(
                fuerte = n[grepl(paste0("^", .ENT_N, "$"), n, perl = TRUE) &
                    !sub("\\s.*$", "", n) %in% .ENT_NO],
                escritos = esc[!sub("\\s.*$", "", esc) %in% .ENT_NO]
            )
        }
        memo_dia[[clave]]
    }
    cand <- vector("list", nrow(piezas))
    # caché por pieza: lo que sale de cada pieza depende solo de
    # sus campos, de sus segmentos (resumen por transcripción: nº, longitudes,
    # voces, excluidos), de los titulares vecinos del canal y de la
    # versión (código, reglas, claves de personas, nombres de pila)
    ant <- list()
    nuevo <- list()
    if (!is.null(cache)) {
        ver <- .hx_cache_version(list(k, pila), ".hx_entrevistado")
        ant <- .hx_cache_leer(cache, ver)
        tids <- stats::na.omit(piezas$transcripcion_id)
        sa <- if (length(tids)) DBI::dbGetQuery(con, sprintf(
            "SELECT transcripcion_id AS tid, count(*) AS n,
                    total(length(texto)) AS l,
                    total(length(coalesce(hablante_local, ''))) AS h,
                    total(excluido IS NOT NULL) AS e, max(rowid) AS m
                FROM transcripcion_segmento WHERE transcripcion_id IN (%s)
                GROUP BY transcripcion_id", .lista_sql(tids)))
        else data.frame(tid = character(0))
    }
    for (i in seq_len(nrow(piezas))) {
        hz <- NULL
        if (!is.null(cache)) {
            hz <- digest::digest(list(piezas$titulo[i], piezas$descripcion[i],
                piezas$ambito[i], piezas$tipo_pieza[i],
                piezas$transcripcion_id[i], piezas$canal_id[i],
                piezas$publicado_en[i],
                q_dia(piezas$canal_id[i], substr(piezas$publicado_en[i] %||%
                    NA_character_, 1, 10))$h,
                unname(unlist(sa[match(piezas$transcripcion_id[i], sa$tid),
                    , drop = FALSE]))))
            a <- ant[[piezas$id[i]]]
            if (identical(a$huella, hz)) {
                cand[i] <- list(a$cand)
                if (!is.null(a$pos)) posibles[[length(posibles) + 1]] <- a$pos
                nuevo[[piezas$id[i]]] <- a
                next
            }
        }
        n_pos0 <- length(posibles)
        # 1. título: un tramo entre separadores que es solo un nombre (persona
        #   de la base);
        #    y título y descripción con los patrones
        amb <- isTRUE(piezas$ambito[i])
        tr <- if (amb) trimws(strsplit(titulo[i], sep,
            perl = TRUE)[[1]]) else character(0)
        # «Pablo Ojeda (Nutricionista)»: lo de entre paréntesis es el cargo si
        # está en la lista
        par <- ifelse(grepl("\\(([^)]+)\\)\\s*$", tr),
            sub("^.*\\(([^)]+)\\)\\s*$", "\\1", tr), NA_character_)
        par[!grepl(paste0("^(?i:", C, ")$"), par, perl = TRUE)] <- NA_character_
        tr <- trimws(sub("\\s*\\([^)]*\\)\\s*$", "", tr))
        ok <- grepl(paste0("^", .ENT_N, "$"), tr, perl = TRUE) &
            !sub("\\s.*$", "", tr) %in% .ENT_NO
        tr <- tr[ok]
        par <- par[ok]
        # el título es solo el nombre («Salvador Illa», en Los Desayunos): vale
        # tal cual
        solo <- length(tr) == 1 && trimws(titulo[i]) == tr
        x <- if (length(tr)) vale(data.frame(nombre = tr,
            cargo = if (solo) "" else par, pos = 0, patron = "titulo_tramo",
            evidencia = titulo[i]), desc[i]) else NULL
        if (!is.null(x)) x$cargo[x$cargo %in% ""] <- NA_character_
        if (!is.null(x)) x$origen <- "titulo"
        if (is.null(x) && amb) {
            x <- vale(.ent_candidatos(titulo[i], pd))
            if (!is.null(x)) x$origen <- "titulo"
        }
        # un tramo del título que empieza por el nombre y una coma («Pedro
        # Almodóvar, preocupado por…»)
        if (is.null(x) && amb) {
            tr2 <- trimws(strsplit(titulo[i], sep, perl = TRUE)[[1]])
            ini <- regmatches(tr2,
                regexpr(paste0("^", .ENT_N, "(?=,)"), tr2, perl = TRUE))
            ini <- ini[!sub("\\s.*$", "", ini) %in% .ENT_NO]
            if (length(ini)) x <- vale(data.frame(nombre = ini,
                cargo = NA_character_, pos = 0, patron = "titulo_tramo",
                evidencia = titulo[i]), desc[i])
            if (!is.null(x)) x$origen <- "titulo"
        }
        # en un programa o tertulia, la descripción cuenta las noticias del día:
        # ahí solo «entrevista a X» y similares
        if (is.null(x) && nzchar(desc[i])) {
            x <- vale(.ent_candidatos(desc[i],
                if (amb && piezas$tipo_pieza[i] %in%
                    "entrevista") pd else if (amb) pd["verbo"] else pp))
            if (!is.null(x)) x$origen <- "descripcion"
        }
        if (!is.null(x)) x$t <- NA_real_
        # 2. en antena, primeros 3 minutos
        if (is.null(x) && !is.na(piezas$transcripcion_id[i])) {
            s <- DBI::dbGetQuery(con, "SELECT t_inicio, t_fin, hablante_local
                    h, texto
                FROM transcripcion_segmento
                WHERE transcripcion_id = ? AND excluido IS NULL
                ORDER BY n", params = list(piezas$transcripcion_id[i]))
            s$texto <- .hx_correcciones(s$texto)
            # en un programa, solo alrededor de los saludos (y así no se recorre
            # la transcripción entera con los patrones)
            ini <- if (amb) which(s$t_inicio < 180) else {
                h <- grep(paste0("(?i)buen[oa]s\\s+(d[ií]as|tardes|noches)|",
                    "bienvenid|\\bhola\\b|qu[ée]\\s+tal|encantad|con ",
                    "nosotros|nos acompa|saludamos|al tel[ée]fono"), s$texto,
                    perl = TRUE)
                sort(unique(pmin(nrow(s), pmax(1, c(h - 1, h)))))
            }
            if (length(ini)) {
                # texto seguido (Whisper parte «X es catedrático» en dos frases)
                # con la posición de cada segmento
                txt <- paste(s$texto[ini], collapse = " ")
                arr <- cumsum(c(1, nchar(s$texto[ini]) + 1))[seq_along(ini)]
                y <- vale(.ent_candidatos(txt,
                    if (amb) pa else pa[c("nombre_saludo", "saludo_nombre",
                        "con_nosotros")]),
                    libre = c("nombre_saludo", "saludo_nombre", "con_nosotros")
                )
                if (!is.null(y)) {
                    y$seg <- ini[findInterval(y$pos, arr)]
                    habla <- tapply(s$t_fin - s$t_inicio, s$h, sum,
                        na.rm = TRUE)
                    total <- sum(habla)
                    ok <- vapply(seq_len(nrow(y)), function(r) {
                        j <- y$seg[r]
                        a <- s$h[j]
                        # sin voces separadas: basta la presentación
                        if (all(is.na(s$h))) return(TRUE)
                        sig <- s[s$t_inicio > s$t_inicio[j] & s$t_inicio <=
                            s$t_inicio[j] + 60 & !is.na(s$h) & (s$h != a) %in%
                            TRUE, ]
                        otras <- unique(sig$h[!is.na(sig$h) & sig$h != a])
                        if (!length(otras)) return(FALSE)
                        if (amb) return(max(habla[otras]) / total >= 0.25)
                        # en un programa: conversación, no crónica ni conexión.
                        # En los 15 min siguientes, la voz
                        # saludada habla 3 min o más, en 3 turnos o más, y quien
                        # saluda vuelve a hablar entre ellos
                        tras <- s[s$t_inicio >= s$t_inicio[j] & s$t_inicio <=
                            s$t_inicio[j] + 900 & !is.na(s$h), ]
                        r <- rle(tras$h)
                        # y es una conversación a dos (no una tertulia): la voz
                        # saludada es la que más habla después
                        # de quien saluda, y ninguna otra llega al 60 % de lo
                        # que habla ella
                        hv <- sort(tapply(tras$t_fin - tras$t_inicio, tras$h,
                            sum, na.rm = TRUE), decreasing = TRUE)
                        hv <- hv[names(hv) != a]
                        b <- names(hv)[1]
                        b %in% otras && hv[[1]] >= 180 && sum(r$values == b) >=
                            3 && sum(r$values == a) >= 2 &&
                            (length(hv) < 2 || hv[[2]] < 0.6 * hv[[1]])
                    }, NA)
                    # «X, <cargo>» sin saludo es frecuente en las noticias: solo
                    # al principio (≤ 90 s)
                    y <- y[ok &
                        !(y$patron == "coma_cargo" & s$t_inicio[y$seg] > 90), ]
                    # en un programa, cada invitado una vez (el primer saludo);
                    # fuera los nombres que son solo
                    # nombres de pila («José Miguel», «Carlos Jesús») y los que
                    # se presentan como tertulianos,
                    # colaboradores, corresponsales o compañeros de la casa
                    if (!amb && nrow(y)) {
                        y$nombre <- vapply(strsplit(y$nombre, "\\s+"),
                            function(v) if (length(v) > 2 && v[length(v)] ==
                                v[1]) paste(v[-length(v)],
                                    collapse = " ") else paste(v,
                                        collapse = " "), "")
                        raro <- vapply(strsplit(y$nombre, "\\s+"),
                            function(v) any(duplicated(v)) ||
                            any(v[-1] %in% .ENT_NO) ||
                            any(grepl(paste0("^(?:Internacional|Nacional|",
                                "Español|Española|Europea|Unidos|Mundial|",
                                "Iberia|Televisión|Hola|Hoy|Buenanit|Bonanit|",
                                "Bon|Bona)$"), v)), NA)
                        # «Santander Sergio», «Demoscopia Ignacio»: un sitio o
                        # una empresa pegado al nombre de pila
                        raro <- raro |
                            vapply(strsplit(.ent_sin(y$nombre), " "),
                                function(v) length(v) == 2 && v[2] %in% pila &&
                                !v[1] %in% pila, NA)
                        solo_pila <- raro |
                            vapply(strsplit(.ent_sin(y$nombre), " "),
                                function(v) all(v[!v %in%
                                    c("de", "del", "la", "los")] %in% pila), NA)
                        antes <- substr(txt, pmax(1, y$pos - 90), y$pos - 1)
                        casa <- grepl(paste0("(?i)tertuli|contertuli|",
                            "colaborador|corresponsal|compa[ñn]er[oa]|",
                            "enviad[oa] especial|nuestr[oa] (?:querid[oa] )?(",
                            "?:amig[oa]|analista|expert[oa]|especialista)|",
                            "meteor[oó]log|el tiempo|desde (?:la ",
                            "redacci[oó]n|el estudio)|de la casa"), antes,
                            perl = TRUE)
                        y <- y[!solo_pila & !casa, ]
                        y <- y[!duplicated(.ent_sin(y$nombre)), ]
                    }
                    if (nrow(y)) {
                        dia_n <- nombres_dia(piezas$canal_id[i],
                            substr(piezas$publicado_en[i] %||% NA_character_, 1,
                                10))
                        res <- vapply(seq_len(nrow(y)),
                            function(r) if (!is.na(y$ente_id[r])) y$nombre[
                            r] else
                            .ent_casar(y$nombre[r], dia_n$fuerte, bc,
                                dia_n$escritos, pila_fon), "")
                        # lo que solo se parece a alguien de la base, sin
                        # respaldo escrito: «posible», sin publicar
                        pos <- which(is.na(res))
                        if (length(pos)) {
                            pz <- vapply(y$nombre[pos], .ent_parecido, "",
                                base_fon = base_fon)
                            if (any(!is.na(pz))) posibles[[length(posibles) +
                                1]] <- data.frame(
                                id = piezas$id[i],
                                oido = y$nombre[pos][!is.na(pz)],
                                posible = pz[!is.na(pz)],
                                t = s$t_inicio[y$seg[pos][!is.na(pz)]],
                                    evidencia = y$evidencia[pos][!is.na(pz)]
                            )
                        }
                        oido <- y$nombre
                        y$nombre <- res
                        y$evidencia <- ifelse(!is.na(res) & res != oido,
                            paste0(y$evidencia, " [oído: «", oido, "»]"),
                            y$evidencia)
                        y <- y[!is.na(y$nombre), ]
                        if (nrow(y)) {
                            db <- lapply(y$nombre, .ent_cotejar, k = k)
                            y$ente_id <- vapply(db, function(d) d$ente_id %||%
                                NA_character_, "")
                            y$nombre <- ifelse(is.na(y$ente_id), y$nombre,
                                vapply(db, function(d) d$nombre %||%
                                    NA_character_, ""))
                            y <- y[!duplicated(.ent_sin(y$nombre)), ]
                        }
                    }
                    if (nrow(y)) {
                        y$t <- s$t_inicio[y$seg]
                        y$seg <- NULL
                        y$origen <- "antena"
                        x <- y
                    }
                }
            }
        }
        ci <- if (is.null(x)) NULL else cbind(id = piezas$id[i], x)
        cand[[i]] <- ci
        if (!is.null(cache)) nuevo[[piezas$id[i]]] <- list(huella = hz,
            cand = ci, pos = if (length(posibles) > n_pos0)
            do.call(rbind, posibles[(n_pos0 + 1):length(posibles)]))
    }
    if (!is.null(cache)) {
        message("HECHOS: entrevistados de ", sum(!names(nuevo) %in%
            names(ant) | !vapply(names(nuevo), function(n) identical(
                ant[[n]]$huella, nuevo[[n]]$huella), NA)),
            " piezas calculados, el resto de la caché")
        if (!identical(lapply(ant, `[[`, "huella"),
                lapply(nuevo, `[[`, "huella"))) .hx_cache_guardar(cache, ver,
            nuevo)
    }
    x <- do.call(rbind, cand)
    # presentadores: el mismo nombre en 3 piezas o más del canal y en un 30 % o
    # más de ellas, o en el nombre del canal
    if (!is.null(x) && nrow(x)) {
        x$canal_id <- piezas$canal_id[match(x$id, piezas$id)]
        x$clave <- .ent_sin(x$nombre)
        n_can <- table(piezas$canal_id)
        rep <- stats::aggregate(id ~ canal_id + clave,
            unique(x[, c("canal_id", "clave", "id")]), length)
        rep <- rep[rep$id >= 3 & rep$id / as.numeric(n_can[rep$canal_id]) >=
            0.3, ]
        fuera <- paste(x$canal_id, x$clave) %in%
            paste(rep$canal_id, rep$clave) |
            mapply(
                function(cl, can) all(strsplit(cl, " ")[[1]] %in%
                    strsplit(.ent_sin(can), "[^a-z]+")[[1]]),
                x$clave, piezas$canal[match(x$id, piezas$id)]
            )
        # y los presentadores y colaboradores fijos de la cadena
        # (modelo/hechos/presentadores.csv)
        fuera <- fuera | .ent_es_presentador(con, x$nombre, x$canal_id)
        # saludado en antena 3 días distintos o más en el mismo canal:
        # colaborador o corresponsal fijo (sale como sección)
        en3 <- rep(FALSE, nrow(x))
        if (!is.null(piezas$publicado_en)) {
            x$dia <- substr(piezas$publicado_en[match(x$id, piezas$id)], 1, 10)
            an <- unique(x[x$origen == "antena", c("canal_id", "clave", "dia")])
            if (nrow(an)) {
                nd <- stats::aggregate(dia ~ canal_id + clave, an, length)
                nd <- nd[nd$dia >= 3, ]
                en3 <- x$origen == "antena" & paste(x$canal_id, x$clave) %in%
                    paste(nd$canal_id, nd$clave)
            }
            x$dia <- NULL
        }
        # colaboradores fijos (colaboradores.csv) y saludados 3 días o más:
        # sección, no entrevista
        x$colab <- en3 |
            .ent_es_presentador(con, x$nombre, x$canal_id,
                "modelo/hechos/colaboradores.csv")
        x <- x[!fuera, ]
        # hasta 3 invitados distintos por pieza, del mismo origen que el primero
        x <- do.call(rbind, lapply(split(x, x$id), function(z) {
            # el cargo que dice otro patrón para el mismo nombre («Entrevista a
            # X, ministra de…»)
            z$cargo <- ifelse(is.na(z$cargo),
                vapply(z$clave,
                    function(cl) c(stats::na.omit(z$cargo[z$clave == cl]),
                        NA_character_)[1], ""), z$cargo)
            z <- z[z$origen == z$origen[1] & !duplicated(z$clave), ]
            utils::head(z,
                if (isTRUE(piezas$ambito[match(z$id[1], piezas$id)])) 3 else 5)
        }))
    }
    res <- data.frame(id = piezas$id)
    if (is.null(x) || !nrow(x)) x <- data.frame(
        id = character(0), nombre = character(0), ente_id = character(0),
        cargo = character(0),
        t = numeric(0), origen = character(0), patron = character(0),
        evidencia = character(0), colab = logical(0)
    )
    if (is.null(x$colab)) x$colab <- FALSE
    x <- x[,
        c("id", "nombre", "ente_id", "cargo", "t", "origen", "patron",
            "evidencia", "colab")]
    sin <- setdiff(piezas$id, x$id)
    if (length(sin)) x <- rbind(x, data.frame(
        id = sin, nombre = NA_character_, ente_id = NA_character_,
        cargo = NA_character_, t = NA_real_,
        origen = "sin_identificar", patron = NA_character_,
        evidencia = NA_character_, colab = FALSE
    ))
    attr(x, "posibles") <- do.call(rbind, posibles)
    x
}

# Entrevista de una ficha (regla:entrevistado-v1): a quién y de dónde sale.
# `ident`: filas de .hx_entrevistado() de esa pieza; `ent`: entrevistas
# localizadas
# dentro de la transcripción por los cortes de la emisora (de_que$entrevistas).
# Orden: título o descripción de la emisora, presentado en antena, corte de la
# emisora; si la pieza es una entrevista y nada casa, «sin identificar».
# Del corte solo valen nombres de 2 a 4 palabras con mayúscula («Latorre»,
# «Monólogo de…» o
# «Corresponsales» son secciones), que no estén en el nombre del canal y que no
# salgan 4 días o
# más en los cortes de ese canal (`frecuentes`: colaboradores fijos, como «Edu
# Pidal»).
.hx_entrevista_de <- function(ident, ent, en_ambito, canal = "",
    frecuentes = character(0), es_presentador = function(n) FALSE,
                              es_colab = function(n) FALSE) {
    ident <- ident[!is.na(ident$nombre), , drop = FALSE]
    w_canal <- strsplit(.ent_sin(canal), "[^a-z]+")[[1]]
    w_canal <- w_canal[nchar(w_canal) >= 4]
    # frecuentes (4 días o más en los cortes del canal) ya no se descartan:
    # salen como sección
    vale_corte <- function(n) grepl(paste0("^", .ENT_N, "$"), n, perl = TRUE) &&
        !sub("\\s.*$", "", n) %in%
        c(.ENT_NO, "Monólogo", "Corresponsales", "Sección") &&
        !any(strsplit(.ent_sin(n), " ")[[1]] %in% w_canal) && !es_presentador(n)
    con_inv <- Filter(function(e) !is.null(e$invitado) && !is.na(e$invitado) &&
        vale_corte(e$invitado), ent %||% list())
    de_ident <- lapply(seq_len(nrow(ident)), function(j) list(
        nombre = ident$nombre[j],
        cargo = if (is.na(ident$cargo[j])) NULL else tolower(ident$cargo[j]),
        t = if (is.na(ident$t[j])) NULL else ident$t[j],
        base = !is.na(ident$ente_id[j]), origen = ident$origen[j],
        # sección solo si lo dicen la antena o un corte; un «entrevista a X» del
        # título o la descripción manda
        colab = ident$origen[j] %in% c("antena", "corte") &&
        (isTRUE(ident$colab[j]) || es_colab(ident$nombre[j]))
    ))
    # el invitado que da el título o la descripción, con el minuto del corte
    # localizado de la misma persona
    for (j in seq_along(de_ident)) if (is.null(de_ident[[j]]$t)) for (
        e in con_inv) {
        a <- .ent_sin(de_ident[[j]]$nombre)
        b <- .ent_sin(e$invitado)
        if (grepl(b, a, fixed = TRUE) || grepl(a, b, fixed = TRUE)) {
            de_ident[[j]]$t <- e$t
            break
        }
    }
    de_corte <- lapply(con_inv[!duplicated(vapply(con_inv, `[[`, "",
        "invitado"))], function(e)
        list(nombre = e$invitado, t = e$t, origen = "corte",
            colab = e$invitado %in% frecuentes || es_colab(e$invitado)))
    inv <- if (isTRUE(en_ambito)) (
        if (length(de_ident)) de_ident else de_corte) else {
        z <- c(de_ident, de_corte)
        if (length(z)) {
            cl <- vapply(z, function(e) .ent_sin(e$nombre), "")
            dup <- vapply(seq_along(z), function(j) j > 1 &&
                any(vapply(cl[seq_len(j - 1)],
                    function(o) grepl(o, cl[j], fixed = TRUE) ||
                    grepl(cl[j], o, fixed = TRUE), NA)), NA)
            z <- z[!dup]
            z <- z[order(vapply(z, function(e) e$t %||% Inf, 0))]
        }
        z
    }
    # sin invitado claramente identificado no hay línea de entrevista
    # (nunca «sin identificar»)
    if (!length(inv)) return(list(ent = NULL, sec = NULL))
    sec <- Filter(function(e) isTRUE(e$colab), inv)
    inv <- Filter(function(e) !isTRUE(e$colab), inv)
    lim <- if (isTRUE(en_ambito)) 3 else 5
    mk <- function(z, ...) if (!length(z)) NULL else c(
        list(origen = z[[1]]$origen, en_programa = !isTRUE(en_ambito),
            invitados = lapply(utils::head(z, lim), function(e) {
            e$colab <- NULL
            e
        })),
        list(regla = "regla:entrevistado-v1", autor = "asistente:claude",
            verificado = FALSE), list(...)
    )
    list(ent = mk(inv), sec = mk(sec, tipo = "seccion"))
}

# -----------------------------------------------------------------------------
# Presentadores y colaboradores fijos (que no salgan como entrevistados, p. ej.
# Ángel Expósito en su programa). Lista pública en
# modelo/hechos/presentadores.csv: filas «conocido» (sembradas a mano por
# asistente:claude, sin verificar) y «auto» (presentadores_proponer()): nombres
# tras «con / presenta / dirige / conduce / de la mano de» en el título o la
# descripción de 5 piezas o más y del 2 % o más de las del canal, y quien sale 4
# días o más en los cortes del canal. Un presentador de cualquier programa de la
# misma cadena (ente del canal) nunca es invitado en esa cadena.
# -----------------------------------------------------------------------------
#' Proponer la lista de presentadores (reescribe las filas «auto»)
#' @export
presentadores_proponer <- function(con,
    archivo = "modelo/hechos/presentadores.csv") {
    ya <- if (file.exists(archivo)) utils::read.csv(archivo,
        colClasses = "character", encoding = "UTF-8") else
        data.frame(canal_id = character(0), nombre = character(0),
            fuente = character(0), n = character(0))
    cans <- DBI::dbGetQuery(con,
        paste0("SELECT DISTINCT p.canal_id FROM pieza p WHERE EXISTS (SELECT ",
            "1 FROM transcripcion t WHERE t.fuente_id = p.fuente_id)"))$canal_id
    x <- DBI::dbGetQuery(con,
        sprintf(paste0("SELECT canal_id, titulo, descripcion FROM pieza ",
            "WHERE canal_id IN (%s)"), .lista_sql(cans)))
    txt <- .ent_html(paste(x$titulo, x$descripcion))
    re <- paste0(paste0("(?i:\\b(?:con|presenta|presentad[oa] por|dirige|",
        "dirigid[oa] por|conduce|conducid[oa] por|de la mano de)\\s+)"), .ENT_N)
    m <- regmatches(txt, gregexpr(re, txt, perl = TRUE))
    m <- lapply(m, function(v) {
        v <- sub(paste0("^(?i:de la mano de|(?:presentad|dirigid|conducid)",
            "[oa] por|con|presenta|dirige|conduce)\\s+"), "", v, perl = TRUE)
        unique(v[!sub("\\s.*$", "", v) %in% .ENT_NO])
    })
    d <- data.frame(canal_id = rep(x$canal_id, lengths(m)), nombre = unlist(m))
    a <- if (nrow(d)) stats::aggregate(cbind(n = rep(1, nrow(d))) ~ canal_id +
        nombre, d, sum) else data.frame(canal_id = character(0),
            nombre = character(0), n = numeric(0))
    tot <- table(x$canal_id)
    a <- a[a$n >= 5 & a$n / as.numeric(tot[a$canal_id]) >= 0.02, ]
    co <- DBI::dbGetQuery(con, "SELECT p.canal_id, pt.invitado AS nombre,
            count(DISTINCT substr(p.publicado_en, 1, 10)) AS n
        FROM pieza_tramo pt
        JOIN pieza p ON p.id = pt.pieza_id
        WHERE pt.invitado IS NOT NULL
        GROUP BY 1, 2
        HAVING n >= 4")
    co <- co[grepl(paste0("^", .ENT_N, "$"), co$nombre, perl = TRUE), ]
    auto <- rbind(a, co)
    auto <- auto[!paste(auto$canal_id, .ent_sin(auto$nombre)) %in%
        paste(ya$canal_id, .ent_sin(ya$nombre)), ]
    out <- rbind(ya[ya$fuente != "auto", ],
        data.frame(canal_id = auto$canal_id, nombre = auto$nombre,
            fuente = "auto", n = as.character(auto$n)))
    out <- out[order(out$canal_id, out$fuente != "conocido",
        -suppressWarnings(as.numeric(out$n))), ]
    utils::write.csv(out, archivo, row.names = FALSE, fileEncoding = "UTF-8",
        na = "")
    message(sprintf("Presentadores: %d conocidos · %d propuestos por regla",
        sum(out$fuente == "conocido"), sum(out$fuente == "auto")))
    invisible(out)
}
# presentadores por canal, extendidos a los demás canales de la misma cadena
.ent_presentadores <- local({
    memo <- list()
    function(con, archivo = "modelo/hechos/presentadores.csv") {
        if (is.null(memo[[archivo]])) {
            pr <- if (file.exists(archivo)) utils::read.csv(archivo,
                colClasses = "character",
                encoding = "UTF-8") else data.frame(canal_id = character(0),
                    nombre = character(0))
            ca <- DBI::dbGetQuery(con,
                "SELECT id, COALESCE(ente_id, id) AS cadena FROM canal")
            pr$cadena <- ca$cadena[match(pr$canal_id, ca$id)]
            pr$cadena[is.na(pr$cadena)] <- pr$canal_id[is.na(pr$cadena)]
            # «no»: vetos a mano en colaboradores.csv (alguien que sale a menudo
            # pero es invitado, no colaborador)
            if (!is.null(pr$fuente)) {
                pr <- pr[!pr$fuente %in% "no", ]
            }
            memo[[archivo]] <<- list(pr = data.frame(cadena = pr$cadena,
                clave = .ent_sin(pr$nombre)), ca = ca)
        }
        memo[[archivo]]
    }
})
# ¿es `nombre` un presentador de la cadena del canal? (igual, o uno contiene al
# otro con 2 palabras o más,
# o mismo nombre de pila y mismo último apellido: «Ángel Expósito» = «Ángel
# Expósito Mora»)
.ent_es_presentador <- function(con, nombre, canal_id,
    archivo = "modelo/hechos/presentadores.csv") {
    m <- .ent_presentadores(con, archivo)
    vapply(seq_along(nombre), function(i) {
        cad <- m$ca$cadena[match(canal_id[i], m$ca$id)]
        if (is.na(cad)) cad <- canal_id[i]
        ps <- m$pr$clave[m$pr$cadena == cad]
        if (!length(ps)) return(FALSE)
        n <- .ent_sin(nombre[i])
        w <- strsplit(n, " ")[[1]]
        any(vapply(ps, function(p) {
            v <- strsplit(p, " ")[[1]]
            n == p ||
                (length(v) >= 2 && grepl(paste0("(^| )", p, "( |$)"), n)) ||
                (length(w) >= 2 && grepl(paste0("(^| )", n, "( |$)"), p)) ||
                (w[1] == v[1] && utils::tail(w, 1) == utils::tail(v, 1) &&
                    length(w) >= 2 && length(v) >= 2)
        }, NA))
    }, NA)
}

# -----------------------------------------------------------------------------
# Protagonista de un acto (regla:protagonista-v1; p. ej. «Desayuno Informativo
# con Alberto Núñez Feijóo…» debe decir algo de Feijóo). Un desayuno
# informativo, un foro, una conferencia, una comparecencia
# o una rueda de prensa tienen un protagonista, no un invitado. Patrones de
# título en modelo/hechos/protagonista.csv ({N} es el nombre). El nombre tiene
# que
# casar con una persona de la base; lo que sigue tras una coma es su cargo. Su
# voz
# es la que más habla después de la presentación (desde el segundo 30); hay
# coloquio si el título lo dice o si otras voces hacen 3 preguntas o más después
# de su primer turno largo. Lo marca asistente:claude, sin verificar.
# -----------------------------------------------------------------------------
.PROTA_REGLA <- "regla:protagonista-v1"
.hx_protagonista <- function(con, piezas, k = .ent_claves(con),
    archivo = "modelo/hechos/protagonista.csv") {
    vacio <- data.frame(
        id = character(0), nombre = character(0), ente_id = character(0),
        cargo = character(0), forma = character(0),
        voz = character(0), voz_n = integer(0), t = numeric(0),
        coloquio = logical(0), oido = character(0)
    )
    if (!file.exists(archivo) || !nrow(piezas)) return(vacio)
    r <- utils::read.csv(archivo, encoding = "UTF-8", stringsAsFactors = FALSE)
    r <- r[order(r$orden), ]
    N <- paste0("(?<n>", substr(.ENT_N, 2, nchar(.ENT_N) - 1), ")")
    titulo <- .ent_html(piezas$titulo)
    out <- list()
    for (i in seq_len(nrow(piezas))) {
        for (j in seq_len(nrow(r))) {
            re <- paste0(gsub("{N}", N, r$patron[j], fixed = TRUE),
                "(?:\\s*,\\s*(?<c>[^|–—(]{3,90}))?")
            m <- regexpr(re, titulo[i], perl = TRUE)
            if (m < 0) next
            cs <- attr(m, "capture.start")
            cl <- attr(m, "capture.length")
            cn <- attr(m, "capture.names")
            g <- function(x) {
                c <- which(cn == x)
                if (!length(c) || cs[1, c] <
                    1) NA_character_ else trimws(substr(titulo[i], cs[1, c],
                        cs[1, c] + cl[1, c] - 1))
            }
            nom <- sub("\\s+(y|i|de|del)$", "", g("n"))
            db <- .ent_cotejar(nom, k)
            if (is.null(db)) next
            cargo <- trimws(sub("(?:,\\s*|\\s+)y\\s+\\p{Lu}.*$", "", g("c"),
                perl = TRUE))
            out[[length(out) + 1]] <- data.frame(
                id = piezas$id[i], nombre = db$nombre, ente_id = db$ente_id,
                cargo = cargo, forma = r$forma[j], oido = nom,
                tid = piezas$transcripcion_id[i],
                coloquio_tit = grepl("(?i)coloquio", titulo[i], perl = TRUE)
            )
            break
        }
    }
    if (!length(out)) return(vacio)
    x <- do.call(rbind, out)
    x$voz <- NA_character_
    x$voz_n <- NA_integer_
    x$t <- NA_real_
    x$coloquio <- x$coloquio_tit
    for (i in seq_len(nrow(x))) {
        if (is.na(x$tid[i])) next
        s <- DBI::dbGetQuery(con,
            paste0("SELECT t_inicio, t_fin, hablante_local h, texto FROM ",
                "transcripcion_segmento WHERE transcripcion_id = ? ORDER BY n"),
            params = list(x$tid[i])
        )
        s <- s[!is.na(s$h), ]
        if (!nrow(s)) next
        tras <- s[s$t_inicio >= 30, ]
        hv <- sort(tapply(tras$t_fin - tras$t_inicio, tras$h, sum),
            decreasing = TRUE)
        v <- names(hv)[1]
        # «voz N» como en las afirmaciones (orden de primera aparición;
        # hechos_procesar_nuevas)
        orden <- unique(s$h[order(s$t_inicio)])
        x$voz[i] <- v
        x$voz_n[i] <- match(v, orden)
        # su primer turno largo (≥ 30 s seguidos)
        tu <- cumsum(c(TRUE, s$h[-1] != s$h[-nrow(s)]))
        tt <- do.call(rbind,
            lapply(split(seq_len(nrow(s)), tu), function(kk) data.frame(
            h = s$h[kk[1]], t0 = s$t_inicio[kk[1]],
            t1 = max(s$t_fin[kk]), preg = grepl("\\?\\s*$", s$texto[max(kk)])
        )))
        largo <- tt[tt$h == v & tt$t1 - tt$t0 >= 30, ]
        x$t[i] <- if (nrow(largo)) largo$t0[1] else min(s$t_inicio[s$h == v])
        x$coloquio[i] <- x$coloquio[i] ||
            sum(tt$preg & tt$h != v & tt$t0 > x$t[i]) >= 3
    }
    x[, names(vacio)]
}

# Colaboradores fijos por cadena (p. ej. José Carlos Díez, colaborador de
# economía de Onda Cero, no es un entrevistado). Lista pública
# modelo/hechos/colaboradores.csv: filas
# «conocido» (a mano), «activos» (contertulios
# habituales de Activos, 3 días o más en un medio) y «dias» (sale 3 días o más
# en 60 días en títulos, descripciones o cortes
# del mismo medio, sin ser persona de la base). La lee .ent_es_presentador()
# desde hechos_exportar().

#' Proponer los colaboradores fijos por medio (reescribe las filas «activos» y
#' «dias»)
#'
#' Conserva las filas «conocido». «activos»: contertulios habituales de
#' `tertulias_habituales()` (3 días o más).
#' «dias»: candidatos (invitados de cortes y de las fichas actuales) que
#' aparecen en títulos, descripciones o
#' cortes del mismo medio en 3 días distintos dentro de 60 días (`publicado_en`,
#' o `descubierto_en` si no hay), y que no son
#' persona de la base (un ministro entrevistado tres veces no es colaborador).
#' @export
colaboradores_proponer <- function(con,
    archivo = "modelo/hechos/colaboradores.csv",
    indice = "web/datos/hechos/indice.json", k = .ent_claves(con),
    habituales = NULL) {
    ya <- if (file.exists(archivo)) utils::read.csv(archivo,
        colClasses = "character", encoding = "UTF-8") else
        data.frame(canal_id = character(0), nombre = character(0),
            fuente = character(0), n = character(0))
    ca <- DBI::dbGetQuery(con,
        paste0("SELECT c.id, COALESCE(c.ente_id, c.id) AS cadena, COALESCE(",
            "e.nombre, c.nombre) AS medio FROM canal c LEFT JOIN ente e ON ",
            "e.id = c.ente_id"))
    # 1. candidatos
    cand <- DBI::dbGetQuery(con,
        paste0("SELECT p.canal_id, pt.invitado AS nombre FROM pieza_tramo pt ",
            "JOIN pieza p ON p.id = pt.pieza_id WHERE pt.invitado IS NOT NULL"))
    if (file.exists(indice)) {
        ix <- jsonlite::fromJSON(indice, simplifyVector = FALSE)$fichas
        cn <- DBI::dbGetQuery(con, "SELECT id, nombre FROM canal")
        # lo que ya no va en la cabecera (regla:entrevistado-v2,
        # seccion_menor) sigue siendo candidato a colaborador
        for (f in ix) for (i in c(f$entrevista$invitados, f$seccion$invitados,
            f$seccion_menor$seccion$invitados,
            f$seccion_menor$entrevista$invitados)) cand <- rbind(cand,
                data.frame(canal_id = cn$id[match(f$canal, cn$nombre)],
                    nombre = i$nombre))
    }
    cand <- unique(cand[!is.na(cand$nombre), c("canal_id", "nombre")])
    cand <- cand[!is.na(cand$canal_id), ]
    # fuera secciones y nombres que no son personas, y los vetados a mano
    # (fuente «no»)
    cand <- cand[!sub("\\s.*$", "", cand$nombre) %in%
        c(.ENT_NO, "Monólogo", "Comité", "Mesa", "Canciones", "Pueblos",
            "Corresponsales", "Sección", "Humoristas"), ]
    cand <- cand[!paste(cand$canal_id, .ent_sin(cand$nombre)) %in%
        paste(ya$canal_id, .ent_sin(ya$nombre))[ya$fuente == "no"], ]
    dias <- list()
    for (i in seq_len(nrow(cand))) {
        n <- cand$nombre[i]
        w <- strsplit(.ent_sin(n), " ")[[1]]
        # persona de la base: no por días
        if (length(w) < 2 || !is.null(.ent_cotejar(n, k))) next
        cad <- ca$cadena[match(cand$canal_id[i], ca$id)]
        if (is.na(cad)) next
        key <- paste(utils::tail(strsplit(n, "\\s+")[[1]], 2), collapse = " ")
        q <- DBI::dbGetQuery(con, sprintf(
            "SELECT COALESCE(substr(p.publicado_en, 1, 10),
                    substr(p.descubierto_en, 1, 10)) AS d, p.titulo,
                    p.descripcion
                FROM pieza p
                WHERE p.canal_id IN (%s) AND (p.titulo LIKE ? OR p.descripcion
                    LIKE ?) AND COALESCE(p.publicado_en, p.descubierto_en) IS
                    NOT NULL",
            .lista_sql(ca$id[ca$cadena == cad])
        ), params = list(paste0("%", key, "%"), paste0("%", key, "%")))
        txt <- .ent_html(paste(q$titulo, q$descripcion))
        k_re <- paste0("\\Q", key, "\\E")
        # invitado, no colaborador: tiene «entrevista a / con X» o un cargo
        # político o institucional pegado a su nombre
        inst <- paste0("alcalde|alcaldesa|presidente|presidenta|ministro|",
            "ministra|consejero|consejera|portavoz|secretari[oa] general|",
            "diputad[oa]|senador|senadora|l[ií]der|candidat[oa]|delegad[oa]|",
            "embajador|embajadora|vicepresidente|vicepresidenta|rector|",
            "rectora|director general")
        if (any(grepl(paste0(paste0("(?i)entrevist\\w*\\s+(?:\\w+\\s+){0,4}?(",
            "?:a|con)\\s+(?:(?:el|la)\\s+)?(?:\\w+\\s+){0,3}?"), k_re), txt,
            perl = TRUE)) ||
            any(grepl(paste0("(?i)\\b(?:", inst, ")\\b[^.|:]{0,60}?", k_re, "|",
                k_re, ",\\s+(?:el |la )?(?:", inst, ")\\b"), txt,
                perl = TRUE))) next
        d <- sort(as.Date(q$d))
        if (length(d) >= 3 &&
            any(d[3:length(d)] - d[seq_len(length(d) - 2)] <= 60))
            dias[[length(dias) + 1]] <- data.frame(canal_id = cand$canal_id[i],
                nombre = n, fuente = "dias", n = as.character(length(d)))
    }
    # 2. Activos: contertulios habituales
    act <- if (is.null(habituales)) tertulias_habituales(con, 3) else habituales
    act <- act[!is.na(act$nombre) & lengths(strsplit(act$nombre, "\\s+")) >= 2,
        ]
    canal_de <- ca$id[match(act$medio, ca$medio)]
    act <- data.frame(canal_id = canal_de, nombre = act$nombre,
        fuente = "activos", n = as.character(act$dias))[!is.na(canal_de), ]
    # una persona de la base (diputado, ministro…) que también sale de
    # contertulia sigue siendo entrevistable: fuera
    act <- act[vapply(act$nombre, function(n) is.null(.ent_cotejar(n, k)), NA),
        ]
    nuevas <- unique(rbind(do.call(rbind, dias), act))
    nuevas <- nuevas[!paste(nuevas$canal_id, .ent_sin(nuevas$nombre)) %in%
        paste(ya$canal_id, .ent_sin(ya$nombre))[ya$fuente %in%
            c("conocido", "no")], ]
    out <- rbind(ya[ya$fuente %in% c("conocido", "no"), ], nuevas)
    out <- out[order(out$canal_id, out$fuente != "conocido", out$nombre), ]
    utils::write.csv(out, archivo, row.names = FALSE, fileEncoding = "UTF-8",
        na = "")
    message(sprintf("Colaboradores: %d conocidos · %d por días · %d de Activos",
        sum(out$fuente == "conocido"), sum(out$fuente == "dias"),
        sum(out$fuente == "activos")))
    invisible(out)
}


#' Proponer los colaboradores fijos de la cabecera (regla:entrevistado-v3)
#'
#' Lee el índice de HECHOS (entrevista, sección y `seccion_menor`) y apunta, por
#' canal, a quien sale en `min_dias` o más emisiones distintas
#' dentro de 60 días. Conserva las filas «conocido» y «no» de
#' `modelo/hechos/colaboradores_fijos.csv`; reescribe las «auto».
#' @export
colaboradores_fijos_proponer <- function(con,
    archivo = "modelo/hechos/colaboradores_fijos.csv",
    indice = "web/datos/hechos/indice.json", min_dias = 3L) {
    cn <- DBI::dbGetQuery(con, "SELECT id, nombre FROM canal")
    ix <- jsonlite::fromJSON(indice, simplifyVector = FALSE)$fichas
    r <- list()
    for (f in ix) for (z in list(f$entrevista, f$seccion,
        f$seccion_menor$seccion,
        f$seccion_menor$entrevista)) for (i in z$invitados)
        r[[length(r) +
            1]] <- data.frame(canal_id = cn$id[match(f$canal, cn$nombre)],
                nombre = i$nombre, dia = substr(f$publicado, 1, 10))
    r <- unique(do.call(rbind, r))
    r <- r[!is.na(r$canal_id), ]
    g <- split(r$dia, paste(r$canal_id, r$nombre, sep = "|"))
    ok <- vapply(g, function(d) {
        d <- sort(as.Date(unique(d)))
        length(d) >= min_dias &&
            any(d[min_dias:length(d)] - d[seq_len(length(d) - min_dias + 1)] <=
                60)
    }, NA)
    auto <- data.frame(
        canal_id = sub("\\|.*$", "", names(g)[ok]),
        nombre = sub("^[^|]*\\|", "", names(g)[ok]),
        dias = vapply(g[ok], function(d) as.character(length(unique(d))), ""),
        fuente = "auto"
    )
    ya <- if (file.exists(archivo)) utils::read.csv(archivo,
        colClasses = "character", encoding = "UTF-8") else auto[0, ]
    ya <- ya[ya$fuente %in% c("conocido", "no"), ]
    auto <- auto[!paste(auto$canal_id, .ent_sin(auto$nombre)) %in%
        paste(ya$canal_id, .ent_sin(ya$nombre)), ]
    out <- rbind(ya, auto)
    out <- out[order(out$fuente != "conocido", out$canal_id,
        -as.integer(out$dias)), ]
    utils::write.csv(out, archivo, row.names = FALSE, fileEncoding = "UTF-8")
    invisible(out)
}
