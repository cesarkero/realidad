# =============================================================================
# promesas_desenlace.R  —  Desenlace de cada promesa según su TIPO
#                          (regla:promesa-desenlace-v1; sin verificar)
#
# Estados unificados para
# programas, promesas dichas y compromisos:
#   cumplida     hay un acto oficial (BOE) o una cifra oficial que la cumple
#   incumplida   prueba oficial EN CONTRA: acto contrario (negativas), meta
#                medida
#                y no alcanzada al vencer el plazo, norma que había que derogar
#                todavía vigente al acabar el periodo de gobierno
#   parcial      cumplida solo en parte (se reserva para casos con prueba de las
#                dos cosas)
#   vencida      plazo pasado SIN prueba a favor ni en contra (la ausencia no es
#                incumplimiento)
#   sin_acto     medible según el clasificador local (regla:promesa-medible-v1)
#                de un partido de Gobierno con la legislatura cerrada, sin acto
#                hallado: neutro, no es incumplida (v2, 2026-12-12)
#   en_plazo     plazo o legislatura abiertos
#   no_medible   vaga, sin objeto verificable, sin serie o sin nombre de norma:
#                con su motivo,
#                fuera del cómputo
#
# Esta capa no toca programa_promesa: lee sus estados y las reglas ya existentes
# (series, normas con nombre, compromisos) y añade las reglas nuevas
# (institucional, derogación, no medible por falta de nombre o de serie).
# Salida: data/promesas/desenlace/.
#
# API: promesas_desenlace_institucional(), promesas_desenlace()
# =============================================================================

.VERSION_DESENLACE <- "promesa-desenlace-v2"

.pd_norm <- function(x) gsub("[^a-z0-9 ]", " ",
                             tolower(iconv(x, "UTF-8", "ASCII//TRANSLIT")))

# palabras que no distinguen un organismo de otro
.PD_GENERICAS <- c("nacional", "estatal", "estado", "publico", "publica",
                   "espanol", "espanola", "general", "sistema", "integral",
                   "especial",
                   "unico", "unica", "nuevo", "nueva", "propio", "propia",
                       "independiente", "territorial", "autonomico", "central",
                       "federal",
                   "oficial", "ciudadano", "ciudadana", "permanente",
                       "efectivo", "efectiva", "adscrito", "adscrita")
.PD_PARO <- c("de", "del", "la", "el", "los", "las", "y", "e", "en", "a", "al",
              "para", "que", "con", "como", "donde", "cuyo", "cuya", "mediante",
              "dependiente", "adscrita", "adscrito", "junto", "por", "se", "su",
                  "sus", "u", "o", "lo", "un", "una", "que")
.PD_HEADS <-
    paste0("agencia|autoridad|instituto|observatorio|consejo|comisi[oó]n|",
           "oficina|fiscal[ií]a|defensor\\w*|organismo|fundaci[oó]n|consorcio|",
           "comit[eé]|registro|centro|banco\\s+p[uú]blico|empresa\\s+p[uú]",
           "blica|secretar[ií]a\\s+de\\s+estado|ministerio|servicio|censo|",
           "fondo|plan|estrategia|pacto|escuela|museo|biblioteca")

# Nombre del organismo o plan que la promesa pide crear: cabeza (Agencia, Plan…)
# y palabras distintivas
.PD_CORTE <- c("para", "que", "con", "donde", "mediante", "como", "cuyo",
               "cuya", "junto", "dependiente", "adscrita", "adscrito", "al",
               "por", "se", "sobre", "contra")
.PD_FUERTES <-
    paste0("agencia|autoridad|instituto|observatorio|fiscal|defensor|",
           "ministerio|secretar|banco|empresa|fundaci|organismo|ente")
.pd_organismo <- function(frase, heads = .PD_HEADS) {
    f <- gsub("[[:space:]\u0007\u0083]+", " ", frase)
    pat <-
        paste0(paste0("(?i)(?:crear\\w*|creaci[oó]n\\s+de|constitu\\w+|",
                      "poner\\s+en\\s+marcha|pondremos\\s+en\\s+marcha|",
                      "aprobar\\w*|aprobaremos|elaborar\\w*|elaboraci[oó]",
                      "n\\s+de|presentar\\w*|presentaremos|impulsar\\w*|",
                      "establecer\\w*|estableceremos|lanzar\\w*|implantar\\w*)",
                      "\\b[^.;:]{0,50}?\\b("),
                  heads, ")\\b")
    m <- regexpr(pat, f, perl = TRUE)
    if (m < 0) return(NULL)
    st <- attr(m, "capture.start")[1]
    tk <- strsplit(substr(f, st, nchar(f)), "[[:space:]]+")[[1]]
    out <- character(0)
    for (i in seq_along(tk)) {
        t <- tk[i]; limpio <- gsub("[^[:alnum:]áéíóúüñÁÉÍÓÚÜÑ'’-]", "", t)
        if (i > 1 && .pd_norm(limpio) %in% .PD_CORTE &&
            !(i <= 4 && .pd_norm(limpio) == "para" &&
              grepl(.PD_FUERTES, .pd_norm(tk[1])))) break
        if (nzchar(limpio)) out <- c(out, limpio)
        if (grepl("[,.;:()]$", t) || length(out) >= 7) break
    }
    cab <- tolower(out[1]); n <- trimws(.pd_norm(out[-1]))
    dist <- n[nchar(n) >= 4 & !(n %in% .PD_PARO) & !(n %in% .PD_GENERICAS) &
              !grepl("^[0-9]+$", n)]
    list(cabeza = cab, nombre = paste(out, collapse = " "),
         distintivas = unique(substr(dist, 1, 5)),
         fuerte = grepl(.PD_FUERTES, .pd_norm(cab)))
}

#' Promesas institucionales (crear organismo, plan o estrategia) frente al BOE
#'
#' Extrae el nombre del organismo o plan y busca, durante el periodo de gobierno
#' del partido, una disposición del BOE de creación o aprobación cuyo título
#' contenga la cabeza (Agencia, Plan…) y todas las palabras distintivas del
#' nombre (`regla:promesa-institucional-boe-v1`). Sin palabra distintiva el
#' nombre no sirve para emparejar con precisión: «no medible». Sin disposición y
#' periodo cerrado: «vencida».
#' @export
promesas_desenlace_institucional <- function(con, hoy = format(Sys.Date()),
                                             gob = programas_gobiernos(con),
                                             ids = NULL) {
    # ids = promesas «no medibles» a reintentar (regla:promesa-nucleo-v1):
    # una palabra distintiva basta y, sin disposición, la promesa no cambia
    relajar <- !is.null(ids)
    regla <- if (relajar) "regla:promesa-nucleo-v1" else
        "regla:promesa-institucional-boe-v1"
    p <- DBI::dbGetQuery(con, "SELECT q.id, q.frase, e.legislatura, e.siglas
        FROM promesa_tipo t
        JOIN programa_promesa q ON q.id = t.promesa_id AND t.promesa_origen =
            'programa'
        JOIN programa_electoral e ON e.id = q.programa_id
        WHERE t.tipo = 'institucional' AND t.cuenta = 1 ")
    if (relajar) p <- DBI::dbGetQuery(con, "SELECT q.id, q.frase, e.legislatura,
            e.siglas FROM programa_promesa q
        JOIN programa_electoral e ON e.id = q.programa_id")
    if (relajar) p <- p[p$id %in% ids, ]
    boe <- DBI::dbGetQuery(con, "SELECT identificador, fecha, rango, titulo,
            url_html
        FROM boe_disposicion
        WHERE fecha >= '1977-01-01' AND (departamento IS NULL OR departamento
            NOT LIKE 'COMUNI%') AND (titulo LIKE '%se crea%' OR titulo LIKE
            '%creación%' OR titulo LIKE '%se constituye%' OR titulo LIKE
            '%se aprueba%' OR titulo LIKE '%se publica el Acuerdo%' OR titulo
            LIKE '%se establece%' OR titulo LIKE '%se regula%' OR titulo LIKE
            '%Estatuto%') AND rango IN ('Ley', 'Ley Orgánica',
            'Real Decreto-ley', 'Real Decreto', 'Orden', 'Acuerdo',
            'Resolución')")
    boe$tn <- .pd_norm(boe$titulo)
    boe$creacion <-
        (!grepl(paste0("modifica|bases reguladoras|subvenci|estructura ",
                       "organica|homologa|recurso|nombra|cese ",
                       "|delega|convenio|correccion|corrige|licitaci|ayudas"),
                           boe$tn) |
                           grepl("se crea\\b|se crean\\b|de creacion de",
                                 boe$tn)) &
                                 !grepl("estudio|propuesta de", boe$tn)
    sum_boe <- DBI::dbGetQuery(con, "SELECT fecha, sha256 FROM boe_sumario_dia")
                               sha <- stats::setNames(sum_boe$sha256,
                               sum_boe$fecha)
    out <- vector("list", nrow(p))
    for (i in seq_len(nrow(p))) {
        x <- p[i, ]
        o <- if (relajar) .pd_organismo(gsub("(?i)\\bpor\\b", "de", x$frase,
            perl = TRUE), paste0(.PD_HEADS, "|reglamento")) else
            .pd_organismo(x$frase)
        g <- gob[gob$legislatura == x$legislatura & gob$siglas == x$siglas &
                 !is.na(gob$desde), ]
        base <- data.frame(id = x$id, tipo = "institucional", regla = regla,
                           stringsAsFactors = FALSE)
        if (is.null(o)) { out[[i]] <- cbind(base, desenlace = "no_medible",
                                            motivo =
                                            paste0("no se identifica el ",
                                                   "organismo o plan que se ",
                                                   "pide crear"), ev_id = NA,
                                                       ev_titulo = NA,
                                                       ev_fecha = NA,
                                                       ev_url = NA,
                                                       ev_sha256 = NA); next }
        if (!length(o$distintivas)) { out[[i]] <- cbind(base,
            desenlace = "no_medible", motivo =
            sprintf(paste0("«%s» no tiene palabra que lo distinga: el título ",
                           "del BOE no permite emparejarlo con precisión"),
                               o$nombre), ev_id = NA, ev_titulo = NA,
                               ev_fecha = NA, ev_url = NA, ev_sha256 = NA)
                               next }
        if (!nrow(g)) { out[[i]] <- cbind(base, desenlace = "no_medible",
                                          motivo =
                                          "periodo de gobierno desconocido",
                                          ev_id = NA, ev_titulo = NA,
                                          ev_fecha = NA, ev_url = NA,
                                          ev_sha256 = NA); next }
        desde <- min(g$desde); hasta <- max(g$hasta)
        abierto <- is.na(hasta) || hasta >= hoy; if (is.na(hasta)) hasta <- hoy
        cab <- trimws(.pd_norm(o$cabeza))
        # una palabra distintiva basta para organismos (Agencia, Autoridad…);
        # planes, consejos, comisiones… piden dos
        if (!relajar && length(o$distintivas) < 2 &&
            !o$fuerte) { out[[i]] <- cbind(base, desenlace = "no_medible",
                                           motivo =
                                           sprintf(
                                               paste0("«%s»: una sola palabra ",
                                                      "distintiva no basta ",
                                                      "para emparejar un ",
                                                      "plan, consejo o ",
                                                      "comisión con precisión"),
                                                          o$nombre), ev_id = NA,
                                                          ev_titulo = NA,
                                                          ev_fecha = NA,
                                                          ev_url = NA,
                                                          ev_sha256 = NA)
                                                          next }
        ok <- boe$fecha >= desde & boe$fecha <= hasta & boe$creacion &
            grepl(paste0("\\b", cab), boe$tn, perl = TRUE)
        # núcleo relajado: solo normas del Gobierno (las resoluciones que
        # publican convenios o planes de otros no crean el órgano prometido)
        if (relajar) ok <- ok & boe$rango %in% c("Ley", "Ley Orgánica",
            "Real Decreto-ley", "Real Decreto", "Orden")
        if (any(ok)) {
            tt <- boe$tn[ok]
            # cabeza y palabras distintivas dentro del mismo sintagma, justo
            # tras el verbo de creación o aprobación
            cum <- vapply(tt, function(z) {
                k <-
                    regexpr(paste0(paste0("(se crea\\w*|se constituye\\w*|",
                                          "creacion (de|del)|se ",
                                          "aprueba\\w*|se establece\\w*|se ",
                                          "pone en marcha)\\s+((el|la|los|las|",
                                          "un|una|del|de la|de)\\s+)?(",
                                          "estatuto (de la|del|de)\\s+)?"), cab,
                                              "\\b"), z, perl = TRUE)
                if (k < 0) return(FALSE)
                tail <- substr(z, k, k + 130)
                all(vapply(o$distintivas,
                           function(w) grepl(paste0("\\b", w), tail,
                                             perl = TRUE), TRUE))
            }, TRUE)
            ok[which(ok)[!cum]] <- FALSE
        }
        b <- boe[ok, ]
        b <- b[order(match(b$rango,
                           c("Ley Orgánica", "Ley", "Real Decreto-ley",
                             "Real Decreto", "Orden", "Acuerdo", "Resolución")),
                     b$fecha), ]
        if (nrow(b)) {
            out[[i]] <- cbind(base, desenlace = "cumplida",
                              motivo =
                              sprintf(paste0("%s · «%s» en el BOE durante el ",
                                             "periodo de gobierno (%s a %s): ",
                                             "%s"), regla, o$nombre, desde,
                                                 if (abierto) "hoy" else hasta,
                                                 b$identificador[1]),
                              ev_id = b$identificador[1],
                                  ev_titulo = b$titulo[1],
                                  ev_fecha = b$fecha[1], ev_url = b$url_html[1],
                                  ev_sha256 = unname(sha[b$fecha[1]]))
        } else if (relajar) {
            next
        } else {
            out[[i]] <- cbind(base,
                              desenlace = if (abierto)
                              "en_plazo" else "vencida",
                              motivo = sprintf(
                                  paste0("%s · ninguna ",
                                         "disposición del BOE de ",
                                         "creación o aprobación ",
                                         "de «%s» entre %s y %s%s"),
                                  regla, o$nombre, desde,
                                  if (abierto) "hoy" else hasta,
                                  if (abierto) " (periodo de gobierno abierto)"
                                  else ""),
                              ev_id = NA, ev_titulo = NA, ev_fecha = NA,
                                  ev_url = NA, ev_sha256 = NA)
        }
    }
    names(out) <- p$id
    r <- do.call(rbind, out)
    if (is.null(r)) return(NULL)
    r$nombre <- vapply(r$id, function(i) { o <- .pd_organismo(
        p$frase[p$id == i]); if (is.null(o)) NA_character_ else o$nombre }, "")
    r
}

# Estado heredado de las reglas anteriores (programa_promesa, promesa_candidata)
# → desenlace unificado
.pd_mapa_estado <- function(estado, motivo) {
    serie <- !is.na(motivo) &
        grepl("^regla:programa-(smi|empleo|paro|pensiones)", motivo)
    d <- c(cumplida = "cumplida", cumplida_propuesta = "cumplida",
           en_curso = "en_plazo", pendiente = "en_plazo",
           sin_evidencia = "vencida")[estado]
    d[estado == "vencida"] <- ifelse(serie[estado == "vencida"], "incumplida",
                                     "vencida")
    unname(d)
}

# Motivo de «no medible» para lo que las reglas anteriores dejaron
# «indeterminada», según el tipo
.pd_no_medible <- function(tipo, motivo_tipo, indicador, conector, objeto_tipo,
                           motivo_prev) {
    m <- ifelse(tipo == "no_medible",
                paste0("no medible: ",
                       ifelse(is.na(motivo_tipo), "sin objeto verificable",
                              motivo_tipo)),
         ifelse(tipo == "cuantitativa" & conector %in% c("falta"),
                paste0("no medible hoy: sin serie oficial conectada (",
                       indicador, ")"),
         ifelse(tipo == "cuantitativa",
                paste0("no medible: la meta no encaja en las reglas de serie ",
                       "existentes (SMI, empleo, paro, pensiones)"),
         ifelse(tipo == "presupuestaria",
                paste0("no medible hoy: sin conector de ejecución ",
                       "presupuestaria (PGE aprobados o prorrogados, IGAE)"),
         ifelse(tipo == "normativa",
                paste0("no medible: norma sin nombre reconocible; el ",
                       "emparejamiento por título del BOE llega a 30-45 % de ",
                       "precisión, por debajo del umbral (80 %)"),
                paste0("no medible: ",
                       ifelse(is.na(motivo_prev), "sin regla de comprobación",
                              motivo_prev)))))))
    m
}

# Lo que sigue «no medible» en promesas de Gobierno (v2, 2026-12-12):
# (1) norma con nombre publicada en el periodo -> cumplida
# (regla:promesa-sin-realizar-v1; no suma: cuenta_desenlace 0); (2) legislatura
# cerrada y medible según promesa_medible() -> sin_acto
# (regla:promesa-medible-v1; neutro). Lo demás queda igual.
.pd_medible_y_norma <- function(x, con, hoy, gob) {
    nm <- x$origen == "programa" & x$desenlace == "no_medible" &
        !grepl("no gobern|no form", x$motivo_d)
    if (!any(nm)) return(x)
    tmp <- tempfile(fileext = ".csv")
    on.exit(unlink(tmp))
    utils::write.csv(x[x$origen == "programa",
        c("origen", "id", "tipo", "desenlace", "motivo_d")], tmp,
        row.names = FALSE, fileEncoding = "UTF-8")
    sr <- tryCatch(promesas_sin_realizar(con, hoy, gob = gob, des = tmp),
                   error = function(e) { message("sin_realizar: ",
                       conditionMessage(e)); NULL })
    if (!is.null(sr)) {
        al <- utils::read.csv("modelo/promesas/normas_alias.csv",
            stringsAsFactors = FALSE, na.strings = "", encoding = "UTF-8")
        sr <- sr[sr$estado_nuevo == "cumplida", ]
        k <- match(sr$id, x$id)
        ok <- !is.na(k) & nm[k]
        k <- k[ok]
        sr <- sr[ok, ]
        a <- match(sr$boe_id, al$boe_id)
        x$desenlace[k] <- "cumplida"
        x$motivo_d[k] <- sub(" \\[asistente:claude, sin verificar\\]$", "",
                             sr$motivo)
        x$regla[k] <- "regla:promesa-sin-realizar-v1"
        x$cuenta[k] <- 0L
        x$evidencia_id[k] <- sr$boe_id
        x$evidencia_titulo[k] <- sr$norma
        x$evidencia_fecha[k] <- al$fecha_publicacion[a]
        x$evidencia_url[k] <- paste0("https://www.boe.es/buscar/doc.php?id=",
                                     sr$boe_id)
        nm[k] <- FALSE
    }
    cer <- vapply(seq_len(nrow(x)), function(i) {
        if (!nm[i]) return(FALSE)
        h <- gob$hasta[gob$legislatura == x$legislatura[i] &
                       gob$siglas == x$siglas[i]]
        length(h) > 0 && !is.na(max(h)) && max(h) < hoy
    }, TRUE)
    for (i in which(cer)) {
        m <- promesa_medible(x$frase[i])
        if (!m$medible) next
        x$desenlace[i] <- "sin_acto"
        x$regla[i] <- "regla:promesa-medible-v1"
        x$motivo_d[i] <- sprintf(paste0("el clasificador local la considera ",
            "medible (%s); legislatura cerrada y no se halló en el BOE, el ",
            "Consejo de Ministros ni las series un acto que la cumpla; no es ",
            "incumplida"), m$por_que)
    }
    x$cuenta_desenlace[x$desenlace %in% c("sin_acto", "cumplida") &
        x$regla %in% c("regla:promesa-medible-v1",
                       "regla:promesa-sin-realizar-v1")] <- FALSE
    x
}

#' Desenlace unificado de todas las promesas (programas, dichas y compromisos)
#'
#' Reúne los estados de las reglas anteriores con los nuevos (institucional, no
#' medible por tipo) y los compromisos de `data/compromisos/`. Escribe
#' `data/promesas/desenlace/desenlace.csv`; no toca la base. `cuenta` = el tipo
#' supera el umbral de precisión; `cuenta_desenlace` = cuenta y el desenlace es
#' cumplida o incumplida.
#' @export
promesas_desenlace <- function(con, hoy = format(Sys.Date()),
                               dir = "data/promesas/desenlace") {
    q <- function(s) DBI::dbGetQuery(con, s)
    pp <- q("SELECT t.promesa_origen origen, t.promesa_id id, q.frase, t.tipo,
            t.motivo_no_medible, t.indicador, t.conector, t.cuenta, q.estado,
            q.motivo, q.objeto_tipo, q.evidencia_id, q.evidencia_titulo,
            q.evidencia_fecha, q.evidencia_url, e.legislatura, e.siglas
        FROM promesa_tipo t
        JOIN programa_promesa q ON q.id = t.promesa_id AND t.promesa_origen =
            'programa'
        JOIN programa_electoral e ON e.id = q.programa_id")
    pc <- q("SELECT t.promesa_origen origen, t.promesa_id id, q.frase, t.tipo,
            t.motivo_no_medible, t.indicador, t.conector, t.cuenta, q.estado,
            q.motivo, q.objeto_tipo, q.evidencia_id, q.evidencia_titulo,
            q.evidencia_fecha, q.evidencia_url, NULL legislatura, NULL siglas
        FROM promesa_tipo t
        JOIN promesa_candidata q ON q.id = t.promesa_id AND t.promesa_origen =
            'candidata'")
    x <- rbind(pp, pc)
    x$desenlace <- NA_character_; x$motivo_d <- NA_character_
    x$regla <- "heredada"
    h <- x$estado %in% c("cumplida", "cumplida_propuesta", "en_curso",
                         "pendiente", "sin_evidencia", "vencida")
    x$desenlace[h] <- .pd_mapa_estado(x$estado[h], x$motivo[h])
    x$motivo_d[h] <- x$motivo[h]
    gob <- programas_gobiernos(con)
    tiene_periodo <- paste(x$legislatura, x$siglas) %in%
                           paste(gob$legislatura[!is.na(gob$desde)],
                                 gob$siglas[!is.na(gob$desde)])
    sg <- x$estado == "sin_gobierno" & !tiene_periodo
    x$desenlace[sg] <- "no_medible"
    x$motivo_d[sg] <-
    paste0("el partido no gobernó en esa legislatura: no es evaluable como ",
           "Gobierno (oposición: programa_oposicion)")
    ind <- is.na(x$desenlace)
    x$desenlace[ind] <- "no_medible"
    x$motivo_d[ind] <- .pd_no_medible(x$tipo[ind], x$motivo_no_medible[ind],
                                      x$indicador[ind], x$conector[ind],
                                      x$objeto_tipo[ind], x$motivo[ind])
    x$regla[ind] <- "regla:promesa-tipo-v1"
    # institucional: regla nueva sobre lo que sigue indeterminado
    ins <- promesas_desenlace_institucional(con, hoy, gob)
    k <- match(ins$id, x$id)
    ok <- !is.na(k) & ind[k]
    x$desenlace[k[ok]] <- ins$desenlace[ok]
    x$motivo_d[k[ok]] <- ins$motivo[ok]
    x$regla[k[ok]] <- "regla:promesa-institucional-boe-v1"
    x$evidencia_id[k[ok]] <- ins$ev_id[ok]
    x$evidencia_titulo[k[ok]] <- ins$ev_titulo[ok]
    x$evidencia_fecha[k[ok]] <- ins$ev_fecha[ok]
    x$evidencia_url[k[ok]] <- ins$ev_url[ok]
    # derogar o sustituir una norma con nombre (ley mordaza, LOMCE…): estado de
    # la norma en el BOE consolidado
    der <- promesas_desenlace_derogacion(con, hoy, gob)
    if (!is.null(der)) {
        k <- match(der$id, x$id); ok <- !is.na(k)
        x$desenlace[k[ok]] <- der$desenlace[ok]
        x$motivo_d[k[ok]] <- der$motivo[ok]
        x$regla[k[ok]] <- "regla:promesa-derogar-v1"
        x$evidencia_id[k[ok]] <- der$ev_id[ok]
        x$evidencia_titulo[k[ok]] <- der$ev_titulo[ok]
        x$evidencia_fecha[k[ok]] <- der$ev_fecha[ok]
        x$evidencia_url[k[ok]] <- der$ev_url[ok]
    }
    # aprobar una ley con nombre propio (lista
    # modelo/promesas/normas_aprobar.csv): fecha de la norma frente al periodo
    # de gobierno
    nn <- tryCatch(promesas_desenlace_norma_nombre(con, hoy, gob),
                   error = function(e) { message("norma_nombre: ",
                                                 conditionMessage(e)); NULL })
    if (!is.null(nn)) {
        k <- match(nn$id, x$id)
        ok <- !is.na(k) & x$desenlace[k] == "no_medible"
        x$desenlace[k[ok]] <- nn$desenlace[ok]
        x$motivo_d[k[ok]] <- nn$motivo[ok]
        x$regla[k[ok]] <- "regla:promesa-norma-nombre-v1"
        x$evidencia_id[k[ok]] <- nn$ev_id[ok]
        x$evidencia_titulo[k[ok]] <- nn$ev_titulo[ok]
        x$evidencia_fecha[k[ok]] <- nn$ev_fecha[ok]
        x$evidencia_url[k[ok]] <- nn$ev_url[ok]
    }
    # suprimir o crear un impuesto concreto
    # (modelo/promesas/impuestos_objetivo.csv): actos del BOE frente al periodo
    # de gobierno
    im <- tryCatch(promesas_desenlace_impuestos(con, hoy, gob),
                   error = function(e) { message("impuestos: ",
                                                 conditionMessage(e)); NULL })
    if (!is.null(im)) {
        k <- match(im$id, x$id)
        ok <- !is.na(k) & x$desenlace[k] == "no_medible"
        x$desenlace[k[ok]] <- im$desenlace[ok]
        x$motivo_d[k[ok]] <- im$motivo[ok]
        x$regla[k[ok]] <- "regla:promesa-impuesto-v1"
        x$evidencia_id[k[ok]] <- im$ev_id[ok]
        x$evidencia_titulo[k[ok]] <- im$ev_titulo[ok]
        x$evidencia_fecha[k[ok]] <- im$ev_fecha[ok]
        x$evidencia_url[k[ok]] <- im$ev_url[ok]
    }
    # «reducir X» sin cifra frente a la serie oficial (sentido, sin causalidad);
    # no cuenta mientras no pase el umbral de n
    dr <- tryCatch(promesas_desenlace_direccion(con, hoy, gob),
                   error = function(e) { message("direccion: ",
                                                 conditionMessage(e)); NULL })
    if (!is.null(dr)) {
        k <- match(dr$id, x$id)
        ok <- !is.na(k) & x$desenlace[k] == "no_medible"
        x$desenlace[k[ok]] <- dr$desenlace[ok]
        x$motivo_d[k[ok]] <- dr$motivo[ok]
        x$regla[k[ok]] <- "regla:promesa-direccion-v1"
        x$tipo[k[ok]] <- "cuantitativa"
        x$evidencia_id[k[ok]] <- dr$ev_id[ok]
        x$evidencia_titulo[k[ok]] <- dr$ev_titulo[ok]
        x$evidencia_fecha[k[ok]] <- dr$ev_fecha[ok]
        x$evidencia_url[k[ok]] <- dr$ev_url[ok]
    }
    # metas de gasto «X % del PIB» (I+D, COFOG) frente a Eurostat: regla de
    # serie, censo revisado a mano (2 de 2 correctas); cuenta
    gp <- tryCatch(promesas_desenlace_gasto_pib(con, hoy, gob),
                   error = function(e) { message("gasto_pib: ",
                                                 conditionMessage(e)); NULL })
    if (!is.null(gp)) {
        k <- match(gp$id, x$id); ok <- !is.na(k)
        x$desenlace[k[ok]] <- gp$desenlace[ok]
        x$motivo_d[k[ok]] <- gp$motivo[ok]
        x$regla[k[ok]] <- "regla:promesa-gasto-pib-v2"; x$cuenta[k[ok]] <- 1L
        x$evidencia_id[k[ok]] <- gp$ev_id[ok]
        x$evidencia_titulo[k[ok]] <- gp$ev_titulo[ok]
        x$evidencia_fecha[k[ok]] <- gp$ev_fecha[ok]
        x$evidencia_url[k[ok]] <- gp$ev_url[ok]
    }
    # núcleo verificable de lo ambiguo (órgano, plan, estatuto con nombre) y
    # ley «vencida» cuya iniciativa del Congreso no prosperó (XV Legislatura)
    xv <- !is.na(x$legislatura) & x$legislatura == "XV" & x$origen == "programa"
    for (aplic in c("nucleo", "iniciativa")) {
        rr <- tryCatch(if (aplic == "nucleo") promesas_nucleo(con, hoy = hoy,
            ids = x$id[xv & x$desenlace == "no_medible" &
                !grepl("no gobern|no formó", x$motivo_d)]) else
            promesas_iniciativa(con, ids = x$id[xv & x$desenlace == "vencida" &
                x$tipo == "normativa"]),
            error = function(e) { message(aplic, ": ", conditionMessage(e))
                NULL })
        if (is.null(rr)) next
        k <- match(rr$id, x$id)
        x$desenlace[k] <- if (aplic == "nucleo") "cumplida" else "incumplida"
        x$motivo_d[k] <- rr$motivo
        x$regla[k] <- if (aplic == "nucleo") "regla:promesa-nucleo-v1" else
            "regla:promesa-iniciativa-v1"
        x$evidencia_id[k] <- rr$ev_id
        x$evidencia_titulo[k] <- rr$ev_titulo
        x$evidencia_fecha[k] <- rr$ev_fecha
        x$evidencia_url[k] <- rr$ev_url
    }
    # motivo explícito del asistente para lo que no se pudo confirmar
    # (modelo/promesas/motivos_asistente.csv); el desenlace no cambia
    ma <- "modelo/promesas/motivos_asistente.csv"
    if (file.exists(ma)) {
        ma <- utils::read.csv(ma, stringsAsFactors = FALSE, encoding = "UTF-8")
        k <- match(ma$id, x$id); ok <- !is.na(k) & x$desenlace[k] == "no_medible"
        x$motivo_d[k[ok]] <- paste0("No medible hoy: ", ma$motivo[ok], " (",
            ma$fecha[ok], ")")
        x$regla[k[ok]] <- ma$autor[ok]
    }
    # compromisos (negativas y PGE): su estado sustituye al de la promesa dicha
    # equivalente
    cm <- utils::read.csv("data/compromisos/compromiso.csv",
                          stringsAsFactors = FALSE, na.strings = "")
    cm$desenlace <- ifelse(cm$estado == "incumple", "incumplida",
                           ifelse(cm$estado == "rectifica", "incumplida",
                                  ifelse(cm$estado == "cumple", "cumplida",
                      ifelse(cm$estado == "en_plazo", "en_plazo",
                             ifelse(grepl("plazo vencido", cm$motivo),
                                    "vencida", "en_plazo")))))
    cm$variante <- ifelse(cm$estado == "rectifica", "rectifica", NA)
    comp <- data.frame(origen = "compromiso", id = cm$id,
                       frase = paste0("Compromiso declarado: ", cm$etiqueta,
                                      " (", cm$primera_fecha, ")"),
                       tipo = ifelse(cm$acto_id == "presupuestos",
                                     "presupuestaria", "negativa"),
                       motivo_no_medible = NA, indicador = NA, conector = NA,
                       cuenta = 1L, estado = cm$estado, motivo = cm$motivo,
                           objeto_tipo = cm$acto_id,
                           evidencia_id = cm$desenlace_ref,
                           evidencia_titulo = cm$desenlace_titulo,
                       evidencia_fecha = cm$desenlace_fecha,
                           evidencia_url = cm$desenlace_url, legislatura = NA,
                           siglas = NA, desenlace = cm$desenlace,
                           motivo_d = cm$motivo,
                       regla = "regla:compromiso-v1", stringsAsFactors = FALSE)
    x <- rbind(x, comp)
    # lo que cumplen las reglas anteriores con evidencia archivada (propuesta
    # automática auditada, error ≈ 7 %; series oficiales) cuenta aunque el
    # clasificador de tipo no lo tipifique
    x$cuenta[x$origen == "programa" & x$regla == "heredada" &
             x$desenlace %in% c("cumplida", "incumplida")] <- 1L
    x$cuenta_desenlace <- x$cuenta == 1 &
        x$desenlace %in% c("cumplida", "incumplida", "parcial")
    # candidatas del modelo (API, sin verificar, no cuentan): solo las que mi
    # revisión da por bien explicadas (modelo/promesas/candidatas_modelo.csv)
    cmod <- if (file.exists("modelo/promesas/candidatas_modelo.csv"))
        utils::read.csv("modelo/promesas/candidatas_modelo.csv",
                        stringsAsFactors = FALSE, encoding = "UTF-8",
                        na.strings = "")
    if (!is.null(cmod)) {
        cmod <- cmod[cmod$mostrar %in% 1, ]; k <- match(cmod$id, x$id)
        ok <- !is.na(k) & x$desenlace[k] == "no_medible"
        x$desenlace[k[ok]] <- "cumplida"; x$regla[k[ok]] <- cmod$modelo[ok]
        x$cuenta[k[ok]] <- 0L
        x$motivo_d[k[ok]] <-
            sprintf(paste0("%s: candidata del modelo, sin verificar: %s (%s, ",
                           "BOE %s). %s"), cmod$modelo[ok], cmod$titulo[ok],
                               cmod$boe_id[ok], cmod$fecha[ok], cmod$razon[ok])
        x$evidencia_id[k[ok]] <- cmod$boe_id[ok]
        x$evidencia_titulo[k[ok]] <- cmod$titulo[ok]
        x$evidencia_fecha[k[ok]] <- cmod$fecha[ok]
        x$evidencia_url[k[ok]] <-
        paste0("https://www.boe.es/buscar/doc.php?id=", cmod$boe_id[ok])
    }
    x <- .pd_medible_y_norma(x, con, hoy, gob)
    ex <- .pd_explicacion(x)
    x$explicacion <- ex$larga; x$explicacion_corta <- ex$corta
    x$version <- .VERSION_DESENLACE
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    utils::write.csv(x[, c("origen", "id", "tipo", "desenlace", "motivo_d",
                           "explicacion", "explicacion_corta", "regla",
                           "cuenta", "cuenta_desenlace", "legislatura",
                           "siglas", "evidencia_id", "evidencia_titulo",
                           "evidencia_fecha", "evidencia_url", "version")],
                     file.path(dir, "desenlace.csv"), row.names = FALSE,
                         na = "", fileEncoding = "UTF-8")
    invisible(x)
}

#' Promesas de derogar o sustituir una norma con nombre propio (la ley mordaza,
#' la LOMCE…)
#'
#' Alias de modelo/promesas/normas_objetivo.csv → norma del BOE. El estado de la
#' norma sale de su texto consolidado archivado
#' (fuentes/PROGRAMAS/normas_objetivo/, sha256 en su manifiesto): la marca
#' «[Disposición derogada]» y la fecha de la última actualización. Derogada
#' dentro del periodo de gobierno: cumplida; derogada después: vencida (norma
#' tardía); VIGENTE con el periodo cerrado: incumplida (prueba oficial en
#' contra: la norma sigue en el BOE); periodo abierto: en plazo
#' (`regla:promesa-derogar-v1`).
#' @export
promesas_desenlace_derogacion <- function(con, hoy = format(Sys.Date()),
                                          gob = programas_gobiernos(con),
    dir = "fuentes/PROGRAMAS/normas_objetivo") {
    regla <- "regla:promesa-derogar-v1"
    nr <- utils::read.csv("modelo/promesas/normas_objetivo.csv",
                          stringsAsFactors = FALSE, encoding = "UTF-8")
    man <- utils::read.table(file.path(dir, "manifiesto_sha256.txt"),
                             stringsAsFactors = FALSE,
                             col.names = c("sha", "f"))
    est <- do.call(rbind, lapply(seq_len(nrow(nr)), function(i) {
        f <- list.files(dir, pattern = paste0("^", nr$boe_id[i], ".*html$"),
                        full.names = TRUE)
        if (!length(f)) return(NULL)
        tx <- gsub("\\s+", " ",
                   gsub("<[^>]+>", " ",
                        paste(readLines(f[1], warn = FALSE, encoding = "UTF-8"),
                              collapse = " ")))
        u <- regmatches(tx,
                        regexec(paste0("Última actualización publicada el ",
                                       "(\\d\\d)/(\\d\\d)/(\\d{4})"), tx))[[1]]
        mo <- regmatches(tx,
                         gregexpr(paste0("Modificación publicada el ",
                                         "\\d\\d/\\d\\d/\\d{4}"), tx))[[1]]
        mo <- unique(sub("^.*el (\\d\\d)/(\\d\\d)/(\\d{4})$", "\\3-\\2-\\1",
                         mo))
        data.frame(boe_id = nr$boe_id[i],
                   derogada = grepl("\\[Disposición derogada\\]", tx),
                   actualizada = if (length(u)) sprintf("%s-%s-%s", u[4], u[3],
                   u[2]) else NA,
                   modificaciones = paste(mo, collapse = ";"),
                   sha = man$sha[match(basename(f[1]), man$f)],
                       stringsAsFactors = FALSE)
    }))
    p <- DBI::dbGetQuery(con, "SELECT q.id, q.frase, e.legislatura, e.siglas
        FROM promesa_tipo t
        JOIN programa_promesa q ON q.id = t.promesa_id AND t.promesa_origen =
            'programa'
        JOIN programa_electoral e ON e.id = q.programa_id
        WHERE t.tipo = 'normativa' AND t.cuenta = 1")
    verbo <-
        paste0("(?i)\\b(derog|derrog|sustitu|elimin|suprim|revoc|reemplaz|",
               "dejar sin efecto|acabar con|reform|modific|actualiz)\\w*")
    verbo_reforma <- "(?i)\\b(reform|modific|actualiz)\\w*"
    out <- list()
    for (i in seq_len(nrow(p))) {
        f <- p$frase[i]
        if (!grepl(verbo, f, perl = TRUE) ||
            grepl(paste0("(?i)disposici[oó]n adicional|art[ií]culos?\\s+\\d|",
                         "apartados?\\s+\\d|determinados\\s+(art|precept)"), f,
                             perl = TRUE)) next
        k <- which(vapply(nr$alias,
                          function(a) grepl(paste0("(*UCP)(?i)", a), f,
                                            perl = TRUE), TRUE))
        if (length(k) != 1) next
        e <- est[est$boe_id == nr$boe_id[k], ]; if (!nrow(e)) next
        g <- gob[gob$legislatura == p$legislatura[i] &
                 gob$siglas == p$siglas[i] & !is.na(gob$desde), ]
                 if (!nrow(g)) next
        desde <- min(g$desde); hasta <- max(g$hasta)
        abierto <- is.na(hasta) || hasta >= hoy; if (is.na(hasta)) hasta <- hoy
        url <- paste0("https://www.boe.es/buscar/act.php?id=", e$boe_id)
        reforma <- grepl(verbo_reforma, f, perl = TRUE) &&
            !grepl("(?i)\\b(derog|derrog|sustitu|elimin|suprim|revoc|reemplaz)",
                   f, perl = TRUE)
        # normas que se reforman, no se derogan (columna tipo = reformar)
        if ("tipo" %in% names(nr) && identical(nr$tipo[k], "reformar") &&
            !grepl("(?i)\\b(derog|derrog)", f, perl = TRUE)) reforma <- TRUE
        mods <- strsplit(e$modificaciones, ";")[[1]]
        # el consolidado no lista siempre la última modificación: la fecha de
        # última actualización cuenta como modificación (más prudente)
        if (identical(nr$tipo[k], "reformar") && !is.na(e$actualizada))
            mods <- c(mods, e$actualizada)
        mods_in <- mods[mods >= desde & mods <= hasta]
        # reformar: con modificación en el periodo no se sabe si es la
        # prometida; solo se afirma «incumplida» si no hubo ninguna
        if (identical(nr$tipo[k], "reformar") && !e$derogada &&
            length(mods_in)) next
        if (e$derogada) {
            d <- if (!is.na(e$actualizada) && e$actualizada >= desde &&
                     e$actualizada <= hasta)
                     "cumplida" else if (!is.na(e$actualizada) &&
                                         e$actualizada > hasta)
                                         "vencida" else "no_medible"
            m <-
                sprintf(paste0("%s · %s figura como derogada en el BOE ",
                               "consolidado (última actualización %s; ",
                               "consulta %s, sha256 %s…); periodo de gobierno ",
                               "%s a %s"), regla, nr$nombre[k], e$actualizada,
                                   hoy, substr(e$sha, 1, 8), desde,
                                   if (abierto) "hoy" else hasta)
        } else if (reforma && length(mods_in)) {
            d <- "parcial"
            m <-
                sprintf(paste0("%s · %s sigue vigente pero se modificó dentro ",
                               "del periodo de gobierno (%s; BOE consolidado, ",
                               "consulta %s, sha256 %s…): no se puede saber ",
                               "si es la reforma prometida"), regla,
                                   nr$nombre[k],
                                   paste(mods_in, collapse = ", "), hoy,
                                   substr(e$sha, 1, 8))
        } else {
            d <- if (abierto) "en_plazo" else "incumplida"
            m <-
                sprintf(paste0("%s · %s sigue VIGENTE en el BOE consolidado ",
                               "(última actualización %s; consulta %s, sha256 ",
                               "%s…) %s al acabar el periodo de gobierno (%s ",
                               "a %s)"), regla, nr$nombre[k], e$actualizada,
                                   hoy, substr(e$sha, 1, 8),
                                   if (reforma) "y sin modificaciones" else "",
                                   desde, if (abierto) "hoy" else hasta)
        }
        out[[length(out) + 1]] <- data.frame(id = p$id[i], tipo = "normativa",
                                             regla = regla, desenlace = d,
                                             motivo = m, ev_id = e$boe_id,
                                             ev_titulo = nr$nombre[k],
                                             ev_fecha = e$actualizada,
                                                 ev_url = url,
                                                 ev_sha256 = e$sha,
                                                 stringsAsFactors = FALSE)
    }
    do.call(rbind, out)
}


#' Desenlace calculado frente al banco de casos
#'
#' Cruza modelo/programas/banco_desenlace.csv con
#' data/promesas/desenlace/desenlace.csv (promesas_desenlace()). Devuelve por
#' caso el esperado, el calculado y si coincide.
#' @export
promesas_desenlace_banco <-
    function(banco = "modelo/programas/banco_desenlace.csv",
             des = "data/promesas/desenlace/desenlace.csv",
                                     comp = "data/compromisos/compromiso.csv") {
    b <- utils::read.csv(banco, stringsAsFactors = FALSE, encoding = "UTF-8")
    x <- utils::read.csv(des, stringsAsFactors = FALSE, encoding = "UTF-8",
                         na.strings = "")
    cm <- utils::read.csv(comp, stringsAsFactors = FALSE, na.strings = "")
    b$calculado <- NA_character_; b$motivo_calculo <- NA_character_
    for (i in seq_len(nrow(b))) {
        id <- b$ref_frase[i]
        if (b$caso[i] == "iva_2012") id <- cm$id[cm$acto_id == "iva_subida" &
                                                 cm$estado == "incumple"][1]
        if (b$caso[i] == "amnistia") id <- cm$id[cm$acto_id == "amnistia"][1]
        if (b$caso[i] == "indultos_proces")
            id <- cm$id[cm$acto_id == "indulto_proces"][1]
        if (b$caso[i] == "pge_2024") id <- "cmp_7d0af8d42a4ebc"
        k <- which(x$id == id)
        if (length(k)) { b$calculado[i] <- x$desenlace[k[1]]
                         b$motivo_calculo[i] <- substr(x$motivo_d[k[1]], 1,
                         120) }
    }
    b$coincide <- b$calculado == b$esperado
    b
}

#' Metas de gasto «X % del PIB» (I+D, educación, sanidad…) frente a Eurostat
#'
#' Conectores del agente contraste (R/contraste_cifras2.R):
#' `rd_e_gerdtot` (I+D) y `gov_10a_exp` (COFOG), % del PIB de España. Una sola
#' cifra, un solo tema y la meta al final del periodo de gobierno (o el año que
#' dice la frase si cae dentro). «Por encima / hasta / alcanzar» exige llegar a
#' la cifra; con tolerancia de 0,05 puntos. Sin dato publicado de ese año: en
#' plazo si el periodo sigue abierto; vencida si ya cerró (v2, 2026-12-01). Plazos más allá del Gobierno («en dos legislaturas», 2030): sin
#' desenlace (`regla:promesa-gasto-pib-v2`).
#' @export
promesas_desenlace_gasto_pib <- function(con, hoy = format(Sys.Date()),
                                         gob = programas_gobiernos(con)) {
    regla <- "regla:promesa-gasto-pib-v2"
    rd <- .c2_eurostat(con, "rd_e_gerdtot",
                       "geo=ES&sectperf=TOTAL&unit=PC_GDP&sinceTimePeriod=1995",
                       paste0("Eurostat: gasto interno en I+D, % del PIB, ",
                              "España (rd_e_gerdtot)"), "Eurostat I+D")
    cf <- .c2_eurostat(con, "gov_10a_exp",
                       paste0("geo=ES&sector=S13&unit=PC_GDP&na_item=TE&sinceT",
                              "imePeriod=1995"),
                       paste0("Eurostat: gasto de las administraciones ",
                              "públicas por función COFOG, % del PIB, ",
                              "España (gov_10a_exp)"), "Eurostat COFOG")
    ser <- function(d, col = NULL,
                    val = NULL) { z <- if (is.null(col))
                    d else d[d[[col]] == val, ]
                                 stats::setNames(z$valor, z$time) }
    p <- DBI::dbGetQuery(con, "SELECT q.id, q.frase, e.legislatura, e.siglas
        FROM promesa_tipo t
        JOIN programa_promesa q ON q.id = t.promesa_id AND t.promesa_origen =
            'programa'
        JOIN programa_electoral e ON e.id = q.programa_id
        WHERE t.tipo = 'cuantitativa' AND t.indicador = 'gasto_pib'")
    temas <-
        c(ID =
          paste0("i\\+d|investigaci[óo]n y desarrollo|investigaci[óo]n e ",
                 "innovaci[óo]n|investigaci[óo]n cient"), .C2_COFOG)
    out <- list()
    for (i in seq_len(nrow(p))) {
        f <- gsub("\\s+", " ", p$frase[i]); fl <- tolower(f)
        m <-
            gregexpr(paste0("(\\d+(?:[.,]\\d+)?)\\s*(?:%|por ",
                            "ciento)\\s*(?:del|do|de la)\\s*(?:pib|producto)"),
                                fl, perl = TRUE)[[1]]
        if (length(m) != 1 || m[1] == -1) next
        v <- as.numeric(sub(",", ".",
                            sub("^(\\d+(?:[.,]\\d+)?).*$", "\\1",
                                regmatches(fl, m)[[1]])))
        hit <- names(temas)[vapply(temas, function(z) grepl(z, fl, perl = TRUE),
                                   TRUE)]
        if (length(hit) != 1) next
        if (grepl("legislaturas|d[ée]cada|a medio plazo", fl)) next
        g <- gob[gob$legislatura == p$legislatura[i] &
                 gob$siglas == p$siglas[i] & !is.na(gob$desde), ]
                 if (!nrow(g)) next
        hasta <- max(g$hasta); abierto <- is.na(hasta) || hasta >= hoy
        ye <- if (abierto) as.integer(substr(hoy, 1,
                                             4)) else as.integer(substr(hasta,
                                             1, 4))
        yd <- as.integer(regmatches(fl,
                                    gregexpr(paste0("(?<!\\d)(?:19[89]\\d|",
                                                    "20[0-4]\\d)(?!\\d)"), fl,
                                                        perl = TRUE))[[1]])
        if (length(yd) == 1 && yd > ye) next
        y <- if (length(yd) == 1) yd else ye
        s0 <- if (hit == "ID") ser(rd$d) else ser(cf$d, "cofog99", hit)
        doc <- if (hit == "ID") rd$doc else cf$doc
        et <- if (hit == "ID")
            "gasto en I+D (rd_e_gerdtot)"
        else sprintf("gasto público COFOG %s (gov_10a_exp)", hit)
        menos <- grepl("por debajo|menos de|no superar|reducir|bajar", fl)
        if (!as.character(y) %in% names(s0)) {
            # v2 (2026-12-01): con el periodo de gobierno cerrado, sin dato
            # del año de cierre no está «en plazo»: queda vencida, a medir
            # cuando Eurostat lo publique
            d <- if (abierto) "en_plazo" else "vencida"
            mot <- sprintf(paste0("%s · meta %s %% del PIB; Eurostat aún sin ",
                                  "dato de %d%s"), regla, v, y,
                           if (abierto) "" else
                               " (periodo cerrado: se medirá al publicarse)")
            val <- NA }
        else { val <- unname(s0[as.character(y)])
               ok <- if (menos) val <= v + 0.05 else val >= v - 0.05
            d <- if (ok) "cumplida" else if (abierto &&
                                             length(yd) == 0)
                                             "en_plazo" else "incumplida"
            mot <-
                sprintf(paste0("%s · meta: %s %% del PIB en %d (%s) · ",
                               "Eurostat, %s, España: %s %% en %d"), regla,
                                   sub("\\.", ",", format(v)), y,
                                   if (length(yd) == 1) "año dicho"
                                   else "fin del periodo de gobierno",
                                   et, sub("\\.", ",", format(round(val, 2))),
                                   y) }
        out[[length(out) + 1]] <- data.frame(id = p$id[i],
                                             tipo = "cuantitativa",
                                             regla = regla, desenlace = d,
                                             motivo = mot, ev_id = doc,
            ev_titulo = sprintf("Eurostat: %s, %d", et, y),
                ev_fecha = as.character(y),
                ev_url = paste0(paste0("https://ec.europa.eu/eurostat/databrow",
                                       "ser/view/"),
                                           if (hit == "ID")
                                           "rd_e_gerdtot" else "gov_10a_exp",
                                           "/default/table"), ev_sha256 = NA,
                                           stringsAsFactors = FALSE)
    }
    do.call(rbind, out)
}


# Explicación legible de cada desenlace, por plantilla: qué se prometió, qué se
# buscó y qué se encontró, con fecha e identificador, y por qué cumple o no.
# `larga` incluye la promesa; `corta` (la que va a la ficha, donde la promesa ya
# está en la fila) no. Siempre con autor y «sin verificar».
.pd_explicacion <- function(x) {
    est <- c(cumplida = "Cumplida", incumplida = "Incumplida",
             parcial = "Parcial", vencida = "Vencida", en_plazo = "En plazo",
             no_medible = "No medible",
             sin_acto = "Medible, sin acto hallado")[x$desenlace]
    fr <- gsub("[[:space:]]+", " ", ifelse(is.na(x$frase), "", x$frase))
    fr <- ifelse(nchar(fr) > 170, paste0(substr(fr, 1, 167), "…"), fr)
    mot <- ifelse(is.na(x$motivo_d), "", x$motivo_d)
    mot <- sub("^regla:[A-Za-z0-9_-]+ · ", "", mot)
    mot <- sub("^modelo:[A-Za-z0-9_.-]+: ", "", mot)
    nm <- x$desenlace == "no_medible"
    mot[nm] <- sub("^no medible( hoy)?: ", "", mot[nm])
    cuerpo <- mot
    gob <- nm & grepl("no gobern", mot)
    cuerpo[gob] <-
        sprintf(paste0("el partido (%s, %s Legislatura) no formó Gobierno: no ",
                       "hay acto del BOE ni serie que medir como Gobierno; su ",
                       "actividad en el Congreso se mide aparte como ",
                       "oposición."), x$siglas[gob], x$legislatura[gob])
    pal <- nm &
        grepl("palabra distintiva|no tiene palabra que lo distinga", mot)
    cuerpo[pal] <-
        paste0(paste0("se buscó en el BOE del periodo de gobierno una ",
                      "disposición de creación o aprobación del organismo o ",
                      "plan con nombre, pero "), mot[pal], ".")
    sn <- nm & grepl("norma sin nombre", mot)
    cuerpo[sn] <-
        paste0("la frase promete una norma, pero no nombra una ley concreta y ",
               "el emparejamiento con los títulos del BOE acierta solo en un ",
               "30-45 % (umbral 80 %): no se afirma ni que se cumplió ni que ",
               "no.")
    vg <- nm & grepl("verbo de esfuerzo|sin objeto verificable|fragmento", mot)
    cuerpo[vg] <-
        sprintf(paste0("no fija un objeto, cifra ni norma que se pueda ",
                       "comprobar en el BOE o en una serie oficial (%s)."),
                           mot[vg])
    sr <- nm & grepl("sin serie oficial|sin conector|no encaja", mot)
    cuerpo[sr] <- paste0("la meta es medible en principio, pero ", mot[sr], ".")
    cuerpo <- sub("\\.+$", "", cuerpo)
    pr <- ifelse(!is.na(x$evidencia_id) & nzchar(x$evidencia_id) &
                 !mapply(function(i, m) grepl(i, m, fixed = TRUE),
                         ifelse(is.na(x$evidencia_id), "~", x$evidencia_id),
                         cuerpo),
                 sprintf(" Prueba: %s (%s%s).",
                         ifelse(is.na(x$evidencia_titulo), "",
                                substr(x$evidencia_titulo, 1, 140)),
                         x$evidencia_id,
                         ifelse(is.na(x$evidencia_fecha), "",
                                paste0(", ", x$evidencia_fecha))), "")
    reg <- ifelse(x$regla == "heredada" | is.na(x$regla),
                  "regla:programa-comprobar-v2", x$regla)
    reg[x$regla == "regla:promesa-tipo-v1" |
        grepl("^regla:promesa-tipo", x$regla)] <- "regla:promesa-tipo-v1"
    aut <- sprintf(" [%s, sin verificar]", reg)
    list(corta = paste0(est, ": ", cuerpo, ".", pr, aut),
         larga = paste0(est, ": ",
                        ifelse(grepl("^Compromiso declarado", fr),
                               paste0(fr, ". "),
                               paste0("prometía «", fr, "». ")),
                        toupper(substr(cuerpo, 1, 1)),
                        substr(cuerpo, 2, nchar(cuerpo)), ".", pr, aut))
}
