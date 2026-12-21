# =============================================================================
# programas.R  —  Programas electorales (notas/plan_programas.md)
#
# 1. Inventario: modelo/programas/inventario.csv (lo localizó el asistente; sin
#    verificar por una persona hasta que `verificado_por` lo diga).
# 2. Archivo (programas_archivar): cada documento con su sha256. Primero la
#    descarga oficial; si la web del partido bloquea (anti-bot) o ya no es
#    suya, la copia de Wayback de la URL oficial de entonces. Sitios cuyo
#    robots.txt excluye a los agentes de IA: solo Wayback (o a mano).
# 3. Promesas: por reglas (modelo/promesas/), pendiente.
#
# API pública:
#   programas_archivar()
# =============================================================================

# Dominios cuyo robots.txt excluye expresamente a los agentes de IA: el
# asistente no descarga de ellos
.PROG_SIN_IA <- c("movimientosumar.es")

# La copia «en bruto» de Wayback (sin la barra de archive.org): id_ tras la
# fecha
.wayback_bruto <- function(u)
    sub("^(https?://web\\.archive\\.org/web/\\d+)(/)", "\\1id_\\2", u)

#' Archivar los programas electorales del inventario
#' @export
programas_archivar <- function(
  con, inventario = "modelo/programas/inventario.csv",
  dir = "fuentes/PROGRAMAS", pausa = c(oficial = 3, wayback = 4)
) {
    x <- utils::read.csv(
        inventario, colClasses = "character", encoding = "UTF-8"
    )
    x <- x[x$estado != "no_encontrado", ]
    dom <- sub("^https?://(www\\.)?([^/]+).*$", "\\2", x$url_oficial)
    x$via <- ifelse(
        x$estado == "oficial" & !dom %in% .PROG_SIN_IA, "oficial", "wayback"
    )
    x$descarga <- ifelse(
        x$via == "oficial", x$url_oficial, .wayback_bruto(x$url_wayback)
    )
    x <- x[nzchar(x$descarga), ]
    ok <- 0L
    fallos <- character(0)
    for (i in seq_len(nrow(x))) {
        r <- x[i, ]
        if (
            nrow(
                DBI::dbGetQuery(
                    con,
                    "SELECT 1 FROM programa_electoral WHERE url_descarga = ?",
                    params = list(r$descarga)
                )
        )) next
        d <- file.path(dir, r$legislatura)
        dir.create(d, recursive = TRUE, showWarnings = FALSE)
        ext <- tolower(
            sub("^.*\\.([A-Za-z0-9]{2,4})(\\?.*)?$", "\\1", r$url_oficial)
        )
        if (!ext %in% c("pdf", "doc", "docx", "htm", "html")) ext <- "pdf"
        ruta <- file.path(
            d,
            paste0(
                gsub("[^A-Za-z0-9]+", "_", r$siglas), "_",
                substr(digest::digest(r$descarga, algo = "md5"), 1, 10), ".",
                ext
            )
        )
        res <- tryCatch(
            {
                httr2::request(r$descarga) |>
                    httr2::req_user_agent(.UA_PROYECTO) |>
                    httr2::req_timeout(300) |>
                    httr2::req_retry(
                        max_tries = 3, backoff = function(k) 10 * k
                    ) |>
                    httr2::req_perform(path = ruta)
                if (file.size(ruta) < 2000) stop("archivo demasiado pequeño")
                TRUE
            },
            error = function(e) {
                unlink(ruta)
                conditionMessage(e)
            }
        )
        Sys.sleep(pausa[[r$via]])
        if (!isTRUE(res)) {
            fallos <- c(
                fallos, sprintf("%s %s: %s", r$legislatura, r$siglas, res)
            )
            next
        }
        sha <- digest::digest(file = ruta, algo = "sha256")
        fu <- alta_fuente(
            con, "documento_oficial",
            if (r$via == "oficial") r$url_oficial else r$url_wayback,
            descubierto_via = "programas_electorales",
            titulo = paste0(
                "Programa electoral ", r$siglas, " (generales ",
                substr(r$fecha_eleccion, 1, 4), ")",
                if (nzchar(r$titulo_documento)) paste0(": ", r$titulo_documento)
            ),
            fecha_captura = .ahora(), sha256 = sha,
            ruta_archivo = normalizePath(ruta),
            url_wayback = if (r$via == "wayback") r$url_wayback,
            notas = paste0(
                "Programa electoral; vía ", r$via,
                ". Inventario: asistente:claude, sin verificar."
            )
        )
        .insertar(con, "programa_electoral", list(
            id = nuevo_id("pro"), legislatura = r$legislatura,
            fecha_eleccion = r$fecha_eleccion, partido = r$partido,
            siglas = r$siglas, titulo = r$titulo_documento,
            url_oficial = r$url_oficial, url_descarga = r$descarga, via = r$via,
            fuente_id = fu, notas = r$notas,
            inventariado_por = r$inventariado_por,
            verificado_por = if (nzchar(r$verificado_por)) r$verificado_por
            else NA, creado_en = .ahora()
        ))
        ok <- ok + 1L
    }
    message(sprintf("Programas: %d archivados · %d fallos", ok, length(fallos)))
    if (length(fallos)) message(paste(" ", fallos, collapse = "\n"))
    invisible(fallos)
}

# Texto de un programa por páginas, listo para buscar compromisos:
#  - fuera las cabeceras y pies (líneas que se repiten en el 20 % de las
#    páginas o más) y las líneas que solo son un número de página;
#  - una medida numerada («351 CREAREMOS…») o una viñeta («•») empieza frase;
#  - se unen los cortes de línea dentro del párrafo y los guiones de partición.
# Palabras con las que una frase no puede terminar (castellano,
# catalán/valenciano, gallego): si una línea o una página acaba así, sigue
.PROG_FUNC <- paste(c(
    "el", "la", "los", "las", "un", "una", "unos", "unas", "de", "del", "al",
    "a", "en", "con", "por", "para", "y", "e", "o", "u", "ni", "que", "su",
    "sus", "se", "lo", "sobre", "entre", "sin", "como", "nuestro", "nuestra",
    "nuestros", "nuestras", "este", "esta", "estos", "estas", "cada", "otros",
    "otras", "i", "amb", "per", "als", "les", "dels", "els", "o", "do", "da",
    "dos", "das", "no", "na", "nos", "nas", "polo", "pola"
), collapse = "|")
.programa_paginas <- function(ruta) {
    # si el PDF no tenía texto utilizable, se usa el OCR guardado al lado
    # (programas_ocr)
    ocr <- paste0(ruta, ".ocr.txt")
    bruto <- if (file.exists(ocr))
        readLines(ocr, warn = FALSE, encoding = "UTF-8")
    else
        system2(
            "pdftotext", c("-enc", "UTF-8", shQuote(ruta), "-"), stdout = TRUE,
            stderr = FALSE
        )
    pags <- strsplit(paste(bruto, collapse = "\n"), "\f")[[1]]
    lineas <- lapply(pags, function(p) trimws(strsplit(p, "\n")[[1]]))
    frec <- table(unlist(lapply(lineas, function(l) unique(l[nzchar(l)]))))
    cabecera <- names(frec)[frec >= max(3, 0.2 * length(pags))]
    # pies con el número de página dentro («|162 PROGRAMA ELECTORAL 2016
    # |PSOE»): iguales salvo las cifras
    clave <- function(l) gsub("\\d+", "#", l)
    frec_n <- table(
        unlist(
            lapply(
                lineas,
                function(l) unique(clave(l[grepl("\\d", l) & nchar(l) > 6]))
            )
        )
    )
    pie <- names(frec_n)[frec_n >= max(3, 0.2 * length(pags))]
    res <- lapply(lineas, function(l) {
        l <- l[nzchar(l) & !l %in% cabecera & !clave(l) %in% pie]
        num <- grepl("^\\d{1,4}$", l)
        # un número suelto seguido de un titular en mayúsculas es el número de
        # la medida
        sig <- c(l[-1], "")
        medida <- num & grepl("^\\p{Lu}{3,}", sig, perl = TRUE) &
            !grepl("\\p{Ll}", substr(sig, 1, 12), perl = TRUE)
        l[medida] <- paste0("\n§", l[medida], "§ ")
        l <- l[!(num & !medida)]
        l <- sub("^(•|·|▪|●|◦|–|-)\\s+", "\n", l, perl = TRUE)
        t <- paste(l, collapse = "\n")
        t <- gsub("(\\p{Ll})-\\n(\\p{Ll})", "\\1\\2", t, perl = TRUE)
        t <- gsub(
            "([^.:;!?\\n])\\n(?=[\\p{Ll}(«\"0-9])",
            "\\1 ", t, perl = TRUE
        )
        # guion de partición en titulares en mayúsculas («DEFENDERE- / MOS»)
        t <- gsub("(\\p{Lu}{2,})-\\n(\\p{Lu}{2,})", "\\1\\2", t, perl = TRUE)
        # número de medida pegado al titular en mayúsculas («… España. 139
        # IMPULSAREMOS EL DEPORTE…»): empieza medida, no continúa la frase
        t <- gsub(
            paste0(
                "(?<=[.:;!?])[ \\n]+(\\d{1,3})[ \\n]+(?=\\p{Lu}{4,}[ ",
                "\\n]+\\p{Lu}{2,})"
            ),
            "\n§\\1§ ", t, perl = TRUE
        )
        # marca de página «-16-» al final de la frase
        t <- gsub("\\s+-\\d{1,3}-(?=\\s|$)", "", t, perl = TRUE)
        # línea que acaba en artículo, preposición, conjunción o coma y sigue
        # con mayúscula («…la Ley del / Menor…»): es la misma frase
        t <- gsub(
            paste0("(\\b(?:", .PROG_FUNC, ")|,|\\b[dl]')\\n(?=\\p{Lu}\\p{Ll})"),
            "\\1 ", t, perl = TRUE
        )
        # titulares en mayúsculas partidos en varias líneas («…FUNCIONAMIENTO DE
        # LA / CONFERENCIA…»)
        t <- gsub(
            "(\\p{Lu}[\\p{Lu}\\s,0-9]{8,}[^.:;!?\\n])\\n(?=\\p{Lu}{2,})",
            "\\1 ", t, perl = TRUE
        )
        trimws(t)
    })
    # una frase partida por el salto de página (la cabecera, el pie y el número
    # ya se quitaron): se queda en la página donde empieza
    for (k in seq_len(length(res) - 1)) {
        a <- res[[k]]
        b <- res[[k + 1]]
        if (!nzchar(a) || !nzchar(b) || grepl("^§", b)) next
        fin <- !grepl("[.:;!?»\")…]$", a)
        ini <- sub("\n.*$", "", b)
        sigue <- grepl("^[\\p{Ll},;)0-9]", ini, perl = TRUE) ||
            (
                grepl("[\\p{Ll},]$", a, perl = TRUE) &&
                    grepl("^\\p{Lu}\\p{Ll}", ini, perl = TRUE) &&
                    grepl("\\p{Ll}", substr(ini, 1, 12), perl = TRUE))
        if (fin && sigue) {
            res[[k]] <- paste(a, ini)
            res[[k + 1]] <- trimws(sub("^[^\n]*", "", b))
        }
    }
    res
}

# Extracción en memoria (sin tocar la base): una fila por promesa con su frase y
# la página donde EMPIEZA
.programa_extraer <-
    function(ruta, fecha_eleccion, reglas = programa_reglas()) {
        pags <- .programa_paginas(ruta)
        filas <- list()
        for (k in seq_along(pags)) {
            # cada medida numerada aparte, para conservar su número
            trozos <- strsplit(pags[[k]], "\n(?=§)", perl = TRUE)[[1]]
            for (tr in trozos) {
                med <- if (grepl("^§\\d+§", tr))
                    sub("^§(\\d+)§.*$", "\\1", tr) else NA_character_
                tr <- sub("^§\\d+§\\s*", "", tr)
                cc <- .compromisos(gsub("\n", ". ", tr), reglas)
                if (is.null(cc)) next
                for (j in seq_len(nrow(cc))) {
                    ot <- reglas$objeto$tipo[
                        .casa(reglas$objeto$patron, cc$resto[j])
                    ][1]
                    pl <- .plazo(cc$frase[j], fecha_eleccion)
                    filas[[length(filas) + 1]] <- data.frame(
                        pagina = k, medida = med, frase = cc$frase[j],
                        regla = cc$regla[j], objeto_tipo = if (is.na(ot)) "otro"
                        else ot,
                        objeto_texto = substr(trimws(cc$resto[j]), 1, 300),
                        plazo = pl$plazo, plazo_literal = pl$literal,
                        estado = "pendiente", version_reglas = reglas$version,
                        creado_en = .ahora()
                    )
                }
            }
        }
        f <- do.call(rbind, filas)
        if (is.null(f)) return(NULL)
        f$frase <- trimws(
            sub("\\s+\\d{1,4}\\.?$", "", gsub("\\.(\\s*\\.)+", ".", f$frase))
        )
        f[!duplicated(f$frase), ]
    }

#' Promesas de los programas electorales archivados
#'
#' Las mismas reglas públicas que en el Diario de Sesiones
#' (`modelo/promesas/`: compromiso, bloqueo, objeto y plazo). Quien promete: el
#' partido; fecha: la de la elección; si la frase no da plazo, la legislatura.
#' Las reglas propias de los programas (`modelo/programas/`) se suman a las
#' generales: medidas que empiezan por un infinitivo o un sustantivo de acción,
#' y compromisos en catalán, valenciano, gallego y euskera.
#' @export
programas_promesas <- function(con, reglas = programa_reglas(), ids = NULL) {
    p <- DBI::dbGetQuery(con, "SELECT p.id, p.legislatura, p.fecha_eleccion,
            p.siglas, f.ruta_archivo
        FROM programa_electoral p
        JOIN fuente f ON f.id = p.fuente_id")
    if (!is.null(ids)) p <- p[p$id %in% ids, ]
    total <- 0L
    for (i in seq_len(nrow(p))) {
        f <- .programa_extraer(p$ruta_archivo[i], p$fecha_eleccion[i], reglas)
        if (is.null(f)) next
        f$id <- vapply(seq_len(nrow(f)), function(j) nuevo_id("ppr"), "")
        f$programa_id <- p$id[i]
        f <- f[
            ,
            c(
                "id", "programa_id", "pagina", "medida", "frase", "regla",
                "objeto_tipo", "objeto_texto", "plazo", "plazo_literal",
                "estado", "version_reglas", "creado_en"
            )
        ]
        f$frase <- trimws(
            sub("\\s+\\d{1,4}\\.?$", "", gsub("\\.(\\s*\\.)+", ".", f$frase))
        )
        f <- f[!duplicated(f$frase), ]
        n <- 0L
        .transaccion(
            con,
            for (r in seq_len(nrow(f))) n <- n + DBI::dbExecute(con, sprintf(
                "INSERT OR IGNORE INTO programa_promesa (%s) VALUES (%s)",
                paste(names(f), collapse = ", "),
                paste(rep("?", ncol(f)), collapse = ", ")
            ), params = unname(as.list(f[r, ])))
        )
        total <- total + n
    }
    message(
        sprintf(
            "Programas: %d promesas nuevas en %d documentos", total, nrow(p)
        )
    )
    invisible(total)
}

# Reglas de promesa para programas: las generales más las de modelo/programas/
programa_reglas <- function(dir = "modelo/programas") {
    r <- promesa_reglas()
    leer <- function(x)
        utils::read.csv(
            file.path(dir, x), stringsAsFactors = FALSE, encoding = "UTF-8"
        )
    pc <- leer("compromiso.csv")
    po <- leer("objeto.csv")
    r$compromiso <- rbind(r$compromiso, pc[, names(r$compromiso)])
    r$objeto <- rbind(r$objeto, po[, names(r$objeto)])
    r$version <- substr(digest::digest(
        paste(c(
            r$version,
            readLines(file.path(dir, "compromiso.csv"), warn = FALSE),
            readLines(file.path(dir, "objeto.csv"), warn = FALSE)
        ), collapse = "\n"),
        algo = "sha256"
    ), 1, 12)
    r
}

#' OCR local de los programas sin texto utilizable
#'
#' Un programa necesita OCR si su capa de texto tiene menos de 80 palabras
#' por página o si menos de la mitad de sus «palabras» llevan alguna letra
#' (fuentes mal codificadas). Cada página se rasteriza a 300 ppp con pdftoppm
#' y se lee con Tesseract (modelo `spa`); el texto queda en `<pdf>.ocr.txt`,
#' con las páginas separadas por salto de página, y es un texto derivado: la
#' fuente sigue siendo el PDF archivado.
#' @export
programas_ocr <- function(con, ids = NULL, idioma = "spa", hilos = 4) {
    p <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT p.id, p.siglas, p.legislatura, f.ruta_archivo FROM ",
            "programa_electoral p JOIN fuente f ON f.id = p.fuente_id"
        )
    )
    if (!is.null(ids)) p <- p[p$id %in% ids, ]
    hechos <- character(0)
    for (i in seq_len(nrow(p))) {
        ruta <- p$ruta_archivo[i]
        ocr <- paste0(ruta, ".ocr.txt")
        if (file.exists(ocr)) next
        n_pag <- as.integer(
            sub(
                ".*:\\s+", "",
                grep(
                    "^Pages:", system2("pdfinfo", shQuote(ruta), stdout = TRUE),
                    value = TRUE
                )
            )
        )
        pal <- scan(
            text = paste(
                system2(
                    "pdftotext", c("-enc", "UTF-8", shQuote(ruta), "-"),
                    stdout = TRUE, stderr = FALSE
                ),
                collapse = " "
            ), what = "", quiet = TRUE
        )
        if (
            length(pal) >= 80 * n_pag &&
                mean(grepl("\\p{L}{2,}", pal, perl = TRUE)) >= 0.5) next
        tmp <- tempfile("ocr_")
        dir.create(tmp)
        system2(
            "pdftoppm",
            c("-r", "300", "-gray", "-png", shQuote(ruta),
                shQuote(file.path(tmp, "p")))
        )
        png <- sort(list.files(tmp, "\\.png$", full.names = TRUE))
        txt <- parallel::mclapply(
            png, function(f)
                paste(system2("tesseract",
                    c(shQuote(f), "-", "-l", shQuote(idioma)),
                    stdout = TRUE, stderr = FALSE
                ), collapse = "\n"),
            mc.cores = hilos
        )
        writeLines(paste(unlist(txt), collapse = "\f"), ocr, useBytes = TRUE)
        unlink(tmp, recursive = TRUE)
        hechos <- c(
            hechos,
            sprintf(
                "%s %s (%d págs)", p$siglas[i], p$legislatura[i], length(png)
            )
        )
    }
    message(
        "OCR: ", if (length(hechos))
            paste(hechos, collapse = "; ") else "ninguno pendiente"
    )
    invisible(hechos)
}

# Periodos de gobierno según el BOE archivado: desde el real decreto que nombra
# presidente a la persona de modelo/programas/gobiernos.csv (el primero después
# de la elección) hasta el primero de: disolución de las Cortes o nombramiento
# de otra persona. Los nombramientos van en la sección II, que no se indexa,
# así que se leen de los sumarios completos guardados en disco.
programas_gobiernos <- function(
  con, csv = "modelo/programas/gobiernos.csv", dir = "fuentes/BOE/sumarios"
) {
    g <- utils::read.csv(csv, stringsAsFactors = FALSE, encoding = "UTF-8")
    js <- system2(
        "grep",
        c(
            "-l", "-F", shQuote("nombra Presidente del Gobierno"),
            file.path(dir, "*.json")
        ),
        stdout = TRUE
    )
    nom <- do.call(rbind, lapply(js, function(f) {
        t <- unlist(jsonlite::read_json(f))
        t <- unique(
            t[
                grepl(
                    "por el que se nombra Presidente del Gobierno a ", t,
                    fixed = TRUE
                )
            ]
        )
        if (!length(t)) return(NULL)
        data.frame(
            fecha = as.character(
                as.Date(sub("\\.json$", "", basename(f)), "%Y%m%d")
            ),
            titulo = t
        )
    }))
    dis <- DBI::dbGetQuery(con, "SELECT fecha
        FROM boe_disposicion
        WHERE rango = 'Real Decreto' AND titulo LIKE
            '%disolución del Congreso de los Diputados%'")$fecha
    el <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT legislatura, MIN(fecha_eleccion) eleccion FROM ",
            "programa_electoral GROUP BY 1"
        )
    )
    g$eleccion <- el$eleccion[match(g$legislatura, el$legislatura)]
    g$desde <- g$hasta <- g$boe_nombramiento <- NA_character_
    for (cl in c("desde_manual", "hasta_manual"))
        if (!cl %in% names(g)) g[[cl]] <- NA_character_
    for (i in seq_len(nrow(g))) {
        # sin programa archivado de esa legislatura
        if (is.na(g$eleccion[i])) next
        if (!is.na(g$desde_manual[i]) && nzchar(g$desde_manual[i])) {
            g$desde[i] <- g$desde_manual[i]
            g$hasta[i] <- g$hasta_manual[i]
            g$boe_nombramiento[i] <-
                "Gobierno en funciones (fechas fijadas en gobiernos.csv)"
            next
        }
        sig <- min(c(el$eleccion[el$eleccion > g$eleccion[i]], "9999-12-31"))
        n <- nom[
            nom$fecha > g$eleccion[i] & nom$fecha < sig &
                grepl(g$presidente[i], nom$titulo, fixed = TRUE),
        ]
        if (!nrow(n)) next
        n <- n[order(n$fecha), ][1, ]
        otro <- nom$fecha[
            nom$fecha > n$fecha &
                !grepl(g$presidente[i], nom$titulo, fixed = TRUE)
        ]
        fin <- sort(c(dis[dis > n$fecha], otro))
        g$desde[i] <- n$fecha
        g$boe_nombramiento[i] <- n$titulo
        g$hasta[i] <- if (length(fin)) fin[1] else NA
    }
    g
}

.RE_VERBO_NORMA <- paste0(
    "(?i)\\b(aprob|present|tramit|remit|llev|impuls|elabor|derog|reform|",
    "modific|promulg|crear|crea|regul|dict)\\w*",
    "(\\W+\\S+){0,6}?\\W+(ley|leyes|real|reales|presupuestos?|proyecto|",
    "anteproyecto)\\b"
)
.RE_APLICAR_NORMA <-
    paste0(
        "(?i)\\b(aplicación|aplicar|cumplimiento|cumplir|despliegue|desplegar|",
        "evaluación|evaluar|seguimiento|desarrollo reglamentario|desarrollar ",
        "reglamentariamente)\\s+(efectiv[oa]s?\\s+|íntegr[oa]s?\\s+|",
        "plen[oa]s?\\s+)?(de\\s+|del\\s+)?(la\\s+|las\\s+|los\\s+|",
        "el\\s+)?(actual\\s+|vigente\\s+)?(ley|leyes|real decreto)\\b"
    )
.RE_PRESENTAR <- "(?i)\\b(present|tramit|remit|llev)\\w*"

#' Comprobar las promesas de los programas de los partidos que gobernaron
#'
#' Solo leyes, reales decretos y presupuestos con nombre reconocible, con las
#' mismas reglas que [promesas_comprobar()] (`.nombre_norma`, objeto directo,
#' reforma de una norma existente, palabras del nombre en el título):
#'   cumplida      norma de ese rango en el BOE, del Estado, publicada dentro
#'   del
#'                 periodo de gobierno del partido
#'   en_curso      proyecto del Gobierno presentado en el Congreso, sin norma
#'                 aún (si prometía presentarlo o tramitarlo, cumplida)
#' El verbo tiene que pedir una norma (aprobar, presentar, tramitar, derogar,
#' reformar, crear…); «desplegar las medidas de la ley X» no es una ley nueva.
#'   sin_evidencia el periodo de gobierno terminó sin una norma con esas
#'                 palabras en el título (no prueba el incumplimiento: puede
#'                 haberse aprobado con otro nombre; lo decide una persona)
#'   pendiente     periodo de gobierno abierto
#' Lo demás queda «indeterminada» con su motivo; los partidos que no gobernaron
#' quedan «sin_gobierno». Con `extra = TRUE` (por defecto) pasa después las
#' reglas de planes ([programas_comprobar_planes()]) y de objetivos de paro
#' ([programas_comprobar_paro()]). Para la IX-XIV el Congreso no publica sus
#' proyectos en datos abiertos: solo cuenta el BOE.
#' @export
programas_comprobar <- function(con, hoy = format(Sys.Date()), extra = TRUE,
                               solo = NULL) {
    q <- function(sql, ...) DBI::dbGetQuery(con, sql, ...)
    gob <- programas_gobiernos(con)
    # propuesta automática (regla:promesa-evidencia-v1): no se recalcula.
    # Las promesas europeas (ambito = 'europeo') no se comprueban contra el
    # BOE: un partido español no gobierna la UE
    p <- q("SELECT q.id, q.frase, q.regla, q.objeto_tipo, q.objeto_texto,
            p.legislatura, p.siglas, p.fecha_eleccion
        FROM programa_promesa q
        JOIN programa_electoral p ON p.id = q.programa_id
        WHERE p.ambito = 'general' AND q.estado <> 'cumplida_propuesta'")
    # solo = c(legislatura, siglas): recalcula un programa, no todos
    if (!is.null(solo))
        p <- p[p$legislatura == solo[1] & p$siglas == solo[2], ]
    boe <- q("SELECT identificador, fecha, rango, titulo, url_html
        FROM boe_disposicion
        WHERE (rango IN ('Ley', 'Ley Orgánica') AND departamento =
            'JEFATURA DEL ESTADO') OR (rango IN ('Real Decreto-ley',
            'Real Decreto') AND departamento NOT LIKE 'COMUNI%' AND
            departamento NOT LIKE 'CIUDAD%')")
    ini <- q("SELECT num_expediente, objeto, fecha_presentacion, legislatura
        FROM iniciativa_legislativa
        WHERE tipo = 'Proyecto de ley' AND autor = 'Gobierno'")
    ini$fuente_url <- congreso_iniciativa_url(ini$num_expediente,
        ini$legislatura)  # ficha pública, no el JSON de datos abiertos
    # días del BOE indexados: un periodo de gobierno con huecos en el índice no
    # se comprueba (si no, una descarga a medias daría «vencidas» falsas)
    dias_boe <- q("SELECT fecha FROM boe_sumario_dia")$fecha
    ult_boe <- max(dias_boe)
    huecos <- function(desde, hasta) {
        fin <- min(c(hasta, ult_boe), na.rm = TRUE)
        if (fin < desde) return(0L)
        sum(
            !format(seq(as.Date(desde), as.Date(fin), by = "day")) %in% dias_boe
        )
    }
    hue <- list()
    rango <- list(
        ley = c("Ley", "Ley Orgánica"), presupuestos = c("Ley", "Ley Orgánica"),
        real_decreto = c("Real Decreto-ley", "Real Decreto")
    )
    out <- vector("list", nrow(p))
    for (i in seq_len(nrow(p))) {
        x <- p[i, ]
        r <- list(
            estado = "indeterminada", motivo = NA_character_,
            evidencia_url = NA_character_, evidencia_id = NA_character_,
            evidencia_titulo = NA_character_, evidencia_fecha = NA_character_
        )
        g <- gob[
            gob$legislatura == x$legislatura & gob$siglas == x$siglas &
                !is.na(gob$desde),
        ]
        nn <- if (x$objeto_tipo %in% names(rango))
            .nombre_norma(paste(x$objeto_texto, x$frase), x$objeto_tipo)
        if (
            !nrow(g) &&
                any(gob$legislatura == x$legislatura & gob$siglas == x$siglas))
            r$motivo <-
                paste0(
                    "gobernó, pero el nombramiento del presidente aún no está ",
                    "en el índice del BOE: se comprobará al completar la ",
                    "descarga"
                )
        else if (!nrow(g))
            r <- list(
                estado = "sin_gobierno",
                motivo = "el partido no gobernó en esa legislatura"
            )
        else if (!x$objeto_tipo %in% names(rango))
            r$motivo <- sprintf(
                "objeto «%s»: aún sin regla de comprobación", x$objeto_tipo
            )
        else if (is.null(nn))
            r$motivo <- "la norma no tiene un nombre reconocible"
        else if (x$objeto_tipo == "presupuestos")
            r$motivo <-
                paste0(
                    "los presupuestos se aprueban cada año: lo prometido es ",
                    "su contenido, que no se comprueba por el título"
                )
        else if (grepl(.RE_APLICAR_NORMA, x$frase, perl = TRUE))
            r$motivo <- sprintf(
                paste0(
                    "aplicar o desarrollar una norma existente, no aprobar ",
                    "una nueva: «%s»"
                ),
                nn$nombre
            )
        else if (!grepl(.RE_VERBO_NORMA, x$frase, perl = TRUE))
            r$motivo <- sprintf(
                paste0(
                    "el verbo no pide una norma nueva ni su reforma: «%s» ",
                    "solo se nombra"
                ),
                nn$nombre
            )
        else if (
            !grepl("^medida_", x$regla) && !.objeto_directo(x$objeto_texto))
            r$motivo <- sprintf(
                "«%s» no es el objeto directo del compromiso: solo se nombra",
                nn$nombre
            )
        else if ((nh <- {
            clave <- paste(x$legislatura, x$siglas)
            if (is.null(hue[[clave]]))
                hue[[clave]] <- huecos(g$desde[1], g$hasta[nrow(g)])
            hue[[clave]]
        }) > 0)
            r$motivo <- sprintf(
                paste0(
                    "índice del BOE incompleto en el periodo de gobierno ",
                    "(faltan %d días): se comprobará al completar la descarga"
                ),
                nh
            )
        else {
            desde <- g$desde[1]
            hasta <- g$hasta[nrow(g)]
            reforma <- .es_reforma(x$frase)
            tit_b <- if (reforma) boe$titulo else .cabeza_titulo(boe$titulo)
            b <- boe[
                boe$rango %in% rango[[x$objeto_tipo]] & boe$fecha >= desde &
                    (is.na(hasta) | boe$fecha <= hasta) &
                    .contiene_todas(tit_b, nn$raices),
            ]
            b <- b[order(b$fecha), ]
            k <- ini[
                !is.na(ini$fecha_presentacion) & ini$fecha_presentacion >=
                    desde &
                    (is.na(hasta) | ini$fecha_presentacion <= hasta) &
                    .contiene_todas(
                        if (reforma) ini$objeto else .cabeza_titulo(ini$objeto),
                        nn$raices
                    ),
            ]
            periodo <- sprintf(
                "gobernó del %s al %s%s", desde, if (is.na(hasta))
                    "presente" else hasta,
                if (g$papel[1] == "socio") " como socio de coalición" else ""
            )
            if (nrow(b)) r <- list(
                estado = if (reforma) "indeterminada" else "cumplida",
                motivo = if (reforma)
                    paste0(
                        "reforma de una norma existente: hay una norma en el ",
                        "periodo que la modifica; si es la reforma prometida ",
                        "lo decide una persona"
                    )
                else NA_character_, evidencia_url = b$url_html[1],
                evidencia_id = b$identificador[1],
                evidencia_titulo = b$titulo[1], evidencia_fecha = b$fecha[1]
            )
            else if (nrow(k) && !reforma && x$objeto_tipo != "real_decreto")
                r <- list(
                    estado = if (grepl(.RE_PRESENTAR, x$frase, perl = TRUE))
                        "cumplida" else if (is.na(hasta))
                        "en_curso" else "sin_evidencia",
                    motivo = if (
                        is.na(hasta) ||
                            grepl(.RE_PRESENTAR, x$frase, perl = TRUE))
                        NA_character_
                    else "proyecto presentado, sin ley al acabar el periodo",
                    evidencia_url = k$fuente_url[1],
                    evidencia_id = k$num_expediente[1],
                    evidencia_titulo = k$objeto[1],
                    evidencia_fecha = k$fecha_presentacion[1]
                )
            # regla:programa-comprobar-v2: la ausencia de norma con
            # ese nombre no prueba incumplimiento
            else if (!is.na(hasta) && hasta < hoy) r$estado <- "sin_evidencia"
            else r$estado <- "pendiente"
            if (r$estado == "sin_evidencia" && is.na(r$motivo))
                r$motivo <- sprintf(
                    paste0(
                        "sin %s con estas palabras en el título en el BOE ",
                        "mientras gobernó"
                    ),
                    if (x$objeto_tipo == "real_decreto")
                        "ningún real decreto" else "ninguna ley"
                )
            r$motivo <- paste(
                na.omit(
                    c(
                        r$motivo, periodo,
                        sprintf("nombre buscado: «%s»", nn$nombre)
                    )
                ),
                collapse = " · "
            )
        }
        out[[i]] <- r
    }
    ahora <- .ahora()
    .transaccion(con, for (i in seq_len(nrow(p))) {
        r <- out[[i]]
        DBI::dbExecute(con, "UPDATE programa_promesa
            SET estado = ?, motivo = ?, evidencia_url = ?, evidencia_id = ?,
                evidencia_titulo = ?, evidencia_fecha = ?, comprobado_en = ?
            WHERE id = ?",
            params = list(
                r$estado, r$motivo, r$evidencia_url %||% NA, r$evidencia_id %||%
                    NA,
                r$evidencia_titulo %||% NA, r$evidencia_fecha %||%
                    NA, ahora, p$id[i]
            )
        )
    })
    # reglas que se aplican encima (R/programas_planes.R): sin esto, cada pasada
    # borraría sus resultados. extra = FALSE para no pasarlas
    if (extra) {
        programas_comprobar_planes(con)
        programas_comprobar_paro(con, hoy = hoy)
        # empleo EPA, SMI y pensiones frente al IPC
        programas_comprobar_series(con)
    }
    res <- q(
        paste0(
            "SELECT estado, COUNT(*) n FROM programa_promesa WHERE estado != ",
            "'sin_gobierno' GROUP BY 1"
        )
    )
    message(
        "Programas de los partidos de Gobierno: ",
        paste(res$estado, res$n, collapse = " · ")
    )
    invisible(gob)
}

#' Contrastar las promesas de los programas con el voto de su grupo
#'
#' Para cada promesa de una ley o un real decreto con nombre reconocible (no
#' derogaciones, reformas de normas existentes ni presupuestos), las
#' votaciones del Congreso de esa misma legislatura sobre una iniciativa cuyo
#' nombre (sin tipo, grupo autor ni «por la que se modifica…») contiene al
#' menos dos palabras distintivas del nombre prometido: votación de conjunto,
#' dictamen, toma en consideración o convalidación (clase «conjunto») y
#' enmiendas a la totalidad. Voto del grupo: el mayoritario entre Sí, No y
#' Abstención de sus diputados (`modelo/programas/grupos.csv`). Resultado:
#'   coherente      Sí a la norma (o No a su enmienda de totalidad)
#'   contradiccion  No a la norma (o Sí a su enmienda de totalidad)
#'   abstencion     el grupo se abstuvo
#' @export
programas_votos <- function(con, csv = "modelo/programas/grupos.csv") {
    q <- function(sql, ...) DBI::dbGetQuery(con, sql, ...)
    gr <- utils::read.csv(csv, stringsAsFactors = FALSE, encoding = "UTF-8")
    p <- q("SELECT q.id, q.frase, q.regla, q.objeto_tipo, q.objeto_texto,
            p.legislatura, p.siglas
        FROM programa_promesa q
        JOIN programa_electoral p ON p.id = q.programa_id
        WHERE q.objeto_tipo IN ('ley', 'real_decreto')")
    p <- merge(p, gr[, c("legislatura", "siglas", "grupo")])
    v <- q("SELECT id, legislatura, fecha, titulo, texto_expediente,
            titulo_subgrupo, texto_subgrupo
        FROM votacion
        WHERE texto_expediente LIKE 'Proyecto de Ley%' OR texto_expediente LIKE
            'Proposición de Ley%' OR texto_expediente LIKE 'Real Decreto-ley%'
            OR texto_expediente LIKE 'Tramitación como Proyecto de Ley%'")
    v$clase <- .clase_votacion(v)
    v <- v[v$clase %in% c("conjunto", "totalidad"), ]
    # nombre de la iniciativa: sin el tipo ni el grupo autor, y solo su cabeza
    v$nombre <- .cabeza_titulo(
        sub(
            paste0(
                "^(Tramitación como )?(Proyecto|Proposición) de Ley( ",
                "Orgánica)?( del Grupo Parlamentario [^,]+,)?\\s*"
            ),
            "", v$texto_expediente, ignore.case = TRUE
        )
    )
    # las derogaciones invierten el sentido del voto; el nombre, en las 12
    # primeras palabras
    v <- v[
        !grepl(
            paste0(
                "^(para la derogación|de derogación|por la que se deroga|",
                "sobre la derogación)"
            ),
            v$nombre, ignore.case = TRUE
        ),
    ]
    v$nombre <- vapply(
        strsplit(v$nombre, "\\s+"),
        function(w) paste(utils::head(w, 12), collapse = " "), character(1)
    )
    filas <- list()
    for (i in seq_len(nrow(p))) {
        x <- p[i, ]
        if (
            grepl("(?i)derog", x$frase, perl = TRUE) || .es_reforma(x$frase) ||
                grepl(.RE_APLICAR_NORMA, x$frase, perl = TRUE) ||
                !grepl(.RE_VERBO_NORMA, x$frase, perl = TRUE)) next
        nn <- .nombre_norma(paste(x$objeto_texto, x$frase), x$objeto_tipo)
        if (is.null(nn) || length(nn$raices) < 2) next
        vv <- v[
            v$legislatura == x$legislatura &
                .contiene_todas(v$nombre, nn$raices),
        ]
        if (!nrow(vv)) next
        for (j in seq_len(nrow(vv))) {
            c3 <- q(
                paste0(
                    "SELECT voto, COUNT(*) n FROM voto WHERE votacion_id = ? ",
                    "AND grupo = ? AND voto IN ('Sí', 'No', 'Abstención') ",
                    "GROUP BY 1"
                ),
                params = list(vv$id[j], x$grupo)
            )
            if (!nrow(c3)) next
            n <- function(k) {
                r <- c3$n[c3$voto == k]
                if (length(r)) r else 0L
            }
            vg <- c3$voto[which.max(c3$n)]
            res <- if (vg == "Abstención") "abstencion"
            else if ((vg == "Sí") == (vv$clase[j] == "conjunto"))
                "coherente" else "contradiccion"
            filas[[length(filas) + 1]] <- data.frame(
                id = nuevo_id("pvo"), promesa_id = x$id, votacion_id = vv$id[j],
                clase = vv$clase[j], grupo = x$grupo, si = n("Sí"),
                no = n("No"), abstencion = n("Abstención"), voto_grupo = vg,
                resultado = res, version_reglas = "programa-voto-v1",
                creado_en = .ahora()
            )
        }
    }
    f <- do.call(rbind, filas)
    .transaccion(con, {
        DBI::dbExecute(con, "DELETE FROM programa_voto")
        if (!is.null(f)) DBI::dbAppendTable(con, "programa_voto", f)
    })
    message(sprintf(
        "Programa frente a voto: %d votaciones de %d promesas", if (is.null(f))
            0L else nrow(f),
        if (is.null(f)) 0L else length(unique(f$promesa_id))
    ))
    invisible(f)
}
