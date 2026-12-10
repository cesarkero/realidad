# referencias_cm.R — Referencias del Consejo de Ministros (La Moncloa): baja
# un año, lee asuntos (ministerio proponente + tipo) y lo cruza con el BOE.
# regla:referencias-cm-v1 (reglas de texto; asistente:claude, sin verificar).
# Prueba de 2026-12-10 con 2025; ver notas/plan_cifras.md.
# Uso: Rscript procesos/30_analizar/referencias_cm.R <modo> [anio]
#   ensayo : lista las páginas del año (sin descargar)
#   bajar  : archiva cada página con sha256 en fuentes/MONCLOA/referencias/<año>/
#            (pausa 3 s, User-Agent del proyecto, reanudable)
#   leer   : escribe data/referencias_cm_<año>.csv (un asunto por fila)
# Deshacer: borrar fuentes/MONCLOA/referencias/<año>/ y el CSV.

suppressMessages(devtools::load_all(quiet = TRUE))
a <- commandArgs(TRUE)
modo <- if (length(a)) a[1] else "ensayo"
anio <- if (length(a) > 1) as.integer(a[2]) else 2025L
dir <- file.path("fuentes/MONCLOA/referencias", anio)
IDX <- "/consejodeministros/referencias/Paginas/index.aspx"

# Tipo por reglas de texto: palabra inicial del asunto y, para «ACUERDO»,
# su objeto (orden = prioridad). Los asuntos son los <li> del sumario.
.tipo_asunto <- function(t) {
    u <- toupper(t)
    if (grepl("^(COMPROMISOS DEL PLAN[^.]*\\. )", u))
        u <- sub("^[^.]*\\. ", "", u)
    u <- sub("^SE REMITE A LAS CORTES GENERALES ", "", u)
    o <- substr(u, 1, 160)
    if (grepl(paste0("SE (NOMBRA|CESA|DESIGNA|PROPONE EL NOMBRAMIENTO|",
        "PROPONE EL CESE)|NOMBRAMIENTO|CESE DE"), o)) return("nombramiento")
    if (grepl(paste0("^REAL DECRETO POR EL QUE SE (CONCEDE|OTORGA) (LA |EL |LAS |",
        "LOS )?(GRAN CRUZ|MEDALLA|PLACA|COLLAR|CRUZ|ENCOMIENDA|REAL |ORDEN|",
        "DISTINTIVO|HONORES)"), u)) return("condecoracion")
    if (grepl("^REAL DECRETO[- ]LEY[^I]", u)) return("rdl")
    if (grepl("^REAL DECRE", u)) return("rd")
    # hasta 2018 el primer paso de un anteproyecto figura como «INFORME sobre»
    if (grepl("^((INFORME SOBRE EL )?(ANTEPROYECTO|PROYECTO) DE LEY)", u))
        return("ley")
    if (grepl("^(INFORME|BALANCE|EVALUACI)", u)) return("informe")
    if (!grepl("^ACUERDO", u)) return("otros")
    if (grepl("SE TOMA (RAZ.N|CONOCIMIENTO)|SE DA CUENTA|SE INFORMA", o))
        return("toma_razon")
    if (grepl(paste0("TRAMITACI.N (ADMINISTRATIVA |PARLAMENTARIA )?(POR EL ",
        "PROCEDIMIENTO DE )?URGEN|DICTAMEN|",
        "SE MODIFICA EL ACUERDO|DECLARACI.N INSTITUCIONAL"), o))
        return("tramite")
    if (grepl("CONVENIO|MEMORANDO|PROTOCOLO|ACUERDO INTERNACIONAL|FIRMA",
        o)) return("convenio")
    if (grepl(paste0("CONTRATO|CONTRATACI.N|ACUERDO MARCO|SUBVENCI|FONDO DE|CR.DITO|",
        "COMPROMISOS DE GASTO|CONTRIBUCI.N|DISTRIBUCI.N|DISTRIBUY|IMPORTE|LICITACI.N|LICITAR|",
        "ENCOMIENDA|PAGO|ABONO|AYUDA|FINANCIA|GASTO|L.MITES"), o))
        return("gasto_subvencion")
    "acuerdo_otro"
}

.pagina <- function(f) {
    doc <- xml2::read_html(f, encoding = "UTF-8")
    cuerpo <- xml2::xml_find_first(doc, "//section[@id='contentArticleBody']")
    nodos <- xml2::xml_find_all(cuerpo,
        ".//*[self::h2 or self::h3 or self::h4 or self::li]")
    h2 <- mi <- ""
    out <- list()
    for (n in nodos) {
        nm <- xml2::xml_name(n)
        v <- trimws(gsub("\\s+", " ", xml2::xml_text(n)))
        if (nm == "h2") { h2 <- v; if (grepl("AMPLIACI|BIOGRAF", v)) mi <- "" }
        else if (nm != "li") { if (grepl("[a-z\u00e1\u00e9\u00ed\u00f3\u00fa]{3}", v) && nchar(v) < 90) mi <- v }
        else if (!grepl("AMPLIACI|BIOGRAF|CONDECOR", h2) &&
            grepl("^((Compromisos del Plan[^.]*\\. )?(Se remite a las Cortes Generales )?(ACUERDO|REAL DECRE|ANTEPROYECTO|PROYECTO DE|INFORME|BALANCE|EVALUACI))", v))
            out[[length(out) + 1]] <- data.frame(seccion = h2,
                ministerio = mi, texto = v)
    }
    if (!length(out)) return(NULL)
    do.call(rbind, out)
}

if (modo %in% c("ensayo", "bajar")) {
    lis <- do.call(rbind, lapply(if (anio == 2011L) 12L else 1:12, function(m) {
        Sys.sleep(3)
        tryCatch(realidad:::.mon_listado(IDX, anio, m), error = function(e) NULL)
    }))
    lis <- lis[!duplicated(lis$url), ]
    cat(nrow(lis), "páginas en", anio, "\n")
    if (modo == "ensayo") { print(utils::head(lis)); quit(status = 0) }
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    man <- file.path(dir, "manifiesto.csv")
    ya <- if (file.exists(man)) utils::read.csv(man) else NULL
    t0 <- Sys.time(); n <- 0
    for (i in seq_len(nrow(lis))) {
        f <- file.path(dir, paste0(lis$fecha[i], ".html"))
        if (file.exists(f)) next
        Sys.sleep(3)
        ck <- tempfile()
        r <- tryCatch(realidad:::.mon_req(gsub(" ", "%20", lis$url[i]), ck) |>
            httr2::req_perform(), error = function(e) NULL)
        unlink(ck)
        if (is.null(r)) { message("fallo ", lis$url[i]); next }
        if (!grepl("contentArticleBody", rawToChar(httr2::resp_body_raw(r)),
            fixed = TRUE)) { message("sin contenido ", lis$url[i]); next }
        writeBin(httr2::resp_body_raw(r), f)
        ya <- rbind(ya, data.frame(fecha = lis$fecha[i], url = lis$url[i],
            archivo = basename(f), sha256 = digest::digest(file = f,
                algo = "sha256"), bajado = format(Sys.time(), "%FT%TZ", tz = "UTC")))
        utils::write.csv(ya, man, row.names = FALSE)
        n <- n + 1
    }
    cat(n, "bajadas;", round(as.numeric(difftime(Sys.time(), t0, units = "secs")) / max(n, 1), 1),
        "s por página (incluye pausa)\n")
}

if (modo == "leer") {
    fs <- sort(list.files(dir, "\\.html$", full.names = TRUE))
    x <- do.call(rbind, lapply(fs, function(f) {
        p <- .pagina(f)
        if (is.null(p)) return(NULL)
        cbind(fecha = sub("\\.html$", "", basename(f)), p)
    }))
    x$tipo <- vapply(x$texto, .tipo_asunto, "")
    x <- x[!duplicated(x[c("fecha", "ministerio", "texto")]), ]
    utils::write.csv(x, sprintf("data/referencias_cm_%d.csv", anio),
        row.names = FALSE)
    cat(nrow(x), "asuntos en", length(fs), "páginas\n")
    print(table(x$tipo))
}

# cruzar: cada Real Decreto / Real Decreto-ley de la referencia con la
# disposición del BOE (tabla boe_disposicion, ya archivada con sha256) de
# mismo rango publicada de 0 a 60 días después y con título parecido
# (coincidencia de palabras >= 0,6). Escribe data/referencias_cm_<año>_boe.csv.
if (modo == "cruzar") {
    x <- utils::read.csv(sprintf("data/referencias_cm_%d.csv", anio))
    con <- DBI::dbConnect(RSQLite::SQLite(), "data/realidad.sqlite")
    DBI::dbExecute(con, "PRAGMA busy_timeout=300000")
    b <- DBI::dbGetQuery(con, paste("SELECT identificador, fecha, rango,",
        "titulo FROM boe_disposicion WHERE rango IN ('Real Decreto',",
        "'Real Decreto-ley') AND fecha >= ? AND fecha <= ?"),
        params = list(paste0(anio, "-01-01"), paste0(anio + 1, "-03-31")))
    DBI::dbDisconnect(con)
    pal <- function(s) {
        s <- tolower(iconv(s, to = "ASCII//TRANSLIT"))
        s <- gsub("[^a-z0-9 ]", " ", s)
        w <- strsplit(s, " +")[[1]]
        unique(w[nchar(w) > 2])
    }
    kb <- lapply(sub("^[^,]*,[^,]*, ", "", b$titulo), pal)
    kb <- Map(function(k, t) k, kb, b$titulo)
    x$boe_id <- NA_character_
    x$boe_fecha <- NA_character_
    for (i in which(x$tipo %in% c("rd", "rdl", "nombramiento") &
        grepl("^(Compromisos[^.]*\\. )?REAL DECRE", x$texto))) {
        t <- sub("^(Compromisos[^.]*\\. )?REAL DECRETO([- ]LEY)?", "", x$texto[i])
        k <- pal(t)
        rg <- if (grepl("[- ]LEY[^I]", toupper(substr(sub("^Compromisos[^.]*\\. ", "",
            x$texto[i]), 1, 22)))) "Real Decreto-ley" else "Real Decreto"
        f0 <- as.Date(x$fecha[i])
        c_ <- which(b$rango == rg & as.Date(b$fecha) >= f0 &
            as.Date(b$fecha) <= f0 + 60)
        if (!length(c_)) next
        j <- vapply(c_, function(q) length(intersect(k, kb[[q]])) /
            max(1, length(union(k, kb[[q]]))), 0)
        if (max(j) >= 0.6) {
            q <- c_[which.max(j)]
            x$boe_id[i] <- b$identificador[q]
            x$boe_fecha[i] <- b$fecha[q]
        }
    }
    utils::write.csv(x, sprintf("data/referencias_cm_%d_boe.csv", anio),
        row.names = FALSE)
    n <- x[x$tipo %in% c("rd", "rdl", "nombramiento"), ]
    print(table(n$tipo, !is.na(n$boe_id)))
}
