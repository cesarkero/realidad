# =============================================================================
# idioma.R  —  Lengua y modelo de Whisper para cada fuente
#
# Motivo: no forzar al español las lenguas cooficiales y usar modelos buenos
# para ellas. Medición y decisión en
# notas/experimento_asr_cooficiales.md.
#
#   modelo/transcripcion/idioma_canal.csv  lengua por canal (editable):
#       idioma = es | ca | gl | eu  → se fuerza esa lengua;
#       idioma = auto              → audio mixto: lengua por ventana de 30 s
# entre las de «lenguas»,
#                                    y cada tramo con el modelo de su lengua
# (procesos/20_transcribir/transcribir.py);
#       apartar = 1                → no se retranscribe lo ya transcrito
# (procesos/20_transcribir/rehacer_*.R)
#   modelo/transcripcion/modelos_asr.csv   modelo por lengua (elegido = 1) y
# alias → ruta local
#
# Canal que no está en idioma_canal.csv → «es» con large-v3-turbo (lo de
# siempre).
# idioma_cribado() avisa de transcripciones con mucho texto en catalán, gallego
# o euskera en canales que no están en la lista (para añadirlos a mano).
# =============================================================================

.IDIOMA_CANAL <- "modelo/transcripcion/idioma_canal.csv"
.MODELOS_ASR <- "modelo/transcripcion/modelos_asr.csv"

.idioma_tabla <- function(ruta) {
    f <- file.path(.raiz(), ruta)
    if (!file.exists(f)) return(NULL)
    utils::read.csv(f, stringsAsFactors = FALSE, encoding = "UTF-8")
}

#' Modelo de Whisper elegido para una lengua
#'
#' @param idioma Código (`es`, `ca`, `gl`, `eu`) o `auto`.
#' @return Alias del modelo (`large-v3-turbo` si no hay otro elegido).
#' @export
idioma_modelo <- function(idioma) {
    m <- .idioma_tabla(.MODELOS_ASR)
    if (is.null(m)) return("large-v3-turbo")
    a <- m$alias[m$idioma == idioma & m$elegido %in% 1]
    if (length(a)) a[1] else "large-v3-turbo"
}

#' Lengua y modelo con que se transcribe una fuente
#'
#' @return Lista: `canal`, `idioma` (código o `auto`), `modelo` (alias; `auto` =
#'   el de cada lengua por tramo),
#'   `lenguas` (candidatas para `auto`, p. ej. "ca,es"), `apartar` (lógico).
#' @export
idioma_fuente <- function(con, fuente_id) {
    canal <- DBI::dbGetQuery(
        con,
        paste0(
            "SELECT canal_id FROM pieza WHERE fuente_id = ? AND canal_id ",
            "IS NOT NULL LIMIT 1"
        ),
        params = list(fuente_id)
    )$canal_id
    ic <- .idioma_tabla(.IDIOMA_CANAL)
    k <- if (length(canal) && !is.null(ic)) match(
        canal, ic$canal
    ) else NA_integer_
    idioma <- if (!is.na(k)) ic$idioma[k] else "es"
    lenguas <- if (!is.na(k) && nzchar(ic$lenguas[k])) gsub(
        "\\s", "", ic$lenguas[k]
    ) else idioma
    list(
        canal = if (length(canal)) canal else NA_character_, idioma = idioma,
        modelo = if (idioma == "auto") "auto" else idioma_modelo(idioma),
        lenguas = lenguas, apartar = !is.na(k) && ic$apartar[k] %in% 1
    )
}

# Palabras marcadoras exclusivas de cada lengua (cribado por texto; no ve el
# catalán que Whisper tradujo al castellano)
.IDIOMA_MARCAS <- list(
    ca = c(
        "els", "amb", "però", "també", "molt", "molts", "moltes", "aquesta",
        "aquest", "aquests", "perquè", "dels", "això", "doncs", "seva", "seu",
        "nosaltres", "vosaltres", "vostè", "avui", "tenim", "gràcies", "feina",
        "llavors", "encara", "gaire", "són", "més", "fer", "hem", "heu",
        "estem", "podem", "volem", "ningú", "res", "dir", "jo", "quan", "bon",
        "dia"
    ),
    gl = c(
        "unha", "tamén", "non", "xa", "dunha", "polo", "pola", "isto", "iso",
        "moito", "moita", "grazas", "nosa", "noso", "coa", "cos", "aínda",
        "facer", "nós", "vós", "teñen", "teño", "hai", "estes", "eses", "porén",
        "entón", "xente", "traballo", "galiza"
    ),
    eu = c(
        "eta", "ez", "bat", "dugu", "dute", "egin", "baina", "hori", "hau",
        "izan", "behar", "du", "ere", "gure", "zer", "oso", "bai", "nola",
        "edo", "dira", "beste", "dago", "daude", "ditugu", "duzu", "zuen",
        "nire", "gaur", "eskerrik", "asko",
        "egiten", "beharko", "horrek", "euskal", "herria", "gara", "dela", "dut"
    ),
    es = c(
        "el", "los", "las", "pero", "también", "muy", "este", "esta", "porque",
        "con", "una", "del", "por", "hay", "esto", "eso", "ahora", "hoy",
        "nosotros", "usted", "gracias", "tenemos", "mucho", "hacer", "siempre",
        "entonces", "todavía", "sí",
        "aquí", "más", "yo", "cuando", "nadie", "decir", "día", "buen"
    )
)

#' Cribado por texto de la lengua de las transcripciones (regla:idioma-texto-v1)
#'
#' Cada segmento con 2 o más palabras marcadoras exclusivas se asigna a la
#' lengua con más marcas; por transcripción, la parte del tiempo en catalán,
#' gallego o euskera. Sirve para avisar de canales que faltan en
#' `idioma_canal.csv`; no ve el audio que Whisper tradujo al castellano.
#'
#' @param solo_fuera Solo canales que no están en `idioma_canal.csv`.
#' @param umbral Parte del tiempo (0-1) en lengua cooficial a partir de la que
#'   se avisa.
#' @return data.frame con `transcripcion_id`, `fuente_id`, `canal`, `ca`, `gl`,
#'   `eu`, `no_es` (invisible si vacío).
#' @export
idioma_cribado <-
    function(con, solo_fuera = TRUE, umbral = 0.10, desde = NULL) {
        M <- .IDIOMA_MARCAS
        todas <- unlist(M)
        dup <- unique(todas[duplicated(todas)])
        M <- lapply(M, function(v) setdiff(unique(v), dup))
        ic <- .idioma_tabla(.IDIOMA_CANAL)
        q <- "SELECT s.transcripcion_id tid, s.t_inicio, s.t_fin, s.texto
            FROM transcripcion_segmento s
            JOIN transcripcion t ON t.id = s.transcripcion_id"
        if (!is.null(desde)) q <- paste(q, "WHERE t.creado_en >= ?")
        seg <- if (is.null(desde)) DBI::dbGetQuery(
            con, q
        ) else DBI::dbGetQuery(con, q, params = list(desde))
        if (!nrow(seg)) return(invisible(data.frame()))
        w <- strsplit(tolower(gsub("[^[:alpha:]' ]", " ", seg$texto)), "[ ']+")
        cnt <- sapply(M, function(m) vapply(w, function(x) sum(x %in% m), 0))
        mx <- apply(cnt, 1, max)
        lg <- ifelse(
            mx >= 2, colnames(cnt)[apply(cnt, 1, which.max)], NA_character_
        )
        d <- seg$t_fin - seg$t_inicio
        r <- do.call(
            rbind, lapply(split(seq_len(nrow(seg)), seg$tid), function(k) {
                tot <- sum(d[k][!is.na(lg[k])])
                if (tot <= 0) return(NULL)
                data.frame(
                    transcripcion_id = seg$tid[k[1]],
                    ca = sum(d[k][lg[k] %in% "ca"]) / tot,
                    gl = sum(d[k][lg[k] %in% "gl"]) / tot,
                    eu = sum(d[k][lg[k] %in% "eu"]) / tot
                )
            })
        )
        if (is.null(r)) return(invisible(data.frame()))
        r$no_es <- r$ca + r$gl + r$eu
        meta <- DBI::dbGetQuery(
            con, "SELECT t.id transcripcion_id, t.fuente_id, p.canal_id canal
                FROM transcripcion t
                LEFT JOIN pieza p ON p.fuente_id = t.fuente_id"
        )
        r <- merge(meta, r, by = "transcripcion_id")
        r <- r[r$no_es >= umbral, ]
        if (solo_fuera && !is.null(ic)) r <- r[!r$canal %in% ic$canal, ]
        r[, c(
            "ca", "gl", "eu", "no_es"
        )] <- round(r[, c("ca", "gl", "eu", "no_es")], 3)
        r[order(-r$no_es), ]
    }
