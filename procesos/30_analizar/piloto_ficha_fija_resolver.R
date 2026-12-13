# Resolutor genérico del piloto «ficha fija» (2026-12-13; regla de prueba
# `regla:ficha-generica-v0`, asistente:claude, sin verificar).
# ficha {indicador, ámbito, periodo, unidad, valor, subtipo} -> serie ya
# conectada -> valor oficial del periodo -> tolerancia_comparar()/_cuota().
# Solo lectura: no escribe en la base ni descarga. Salida en el directorio
# del piloto. Uso: Rscript piloto_ficha_fija_resolver.R <fichas.jsonl> <dir>
suppressMessages(devtools::load_all(quiet = TRUE))
a <- commandArgs(TRUE)
fichas <- ficha_leer(a[1])
D <- a[2]
con <- DBI::dbConnect(RSQLite::SQLite(), "data/realidad.sqlite",
    flags = RSQLite::SQLITE_RO)
.of_doc_ro <- function(con, organismo, url, titulo, serie, ext, pagina,
    pausa = 3) {
    p <- DBI::dbGetQuery(con, paste0("SELECT d.id FROM acervo_documento d ",
        "WHERE substr(d.url, 1, ?) = ? ORDER BY d.url DESC"),
        params = list(nchar(url) + 1L, paste0(url, "#")))
    if (!nrow(p)) stop("sin copia archivada de ", url)
    p$id[1]
}
assignInNamespace(".of_doc", .of_doc_ro, "realidad")

# --- series (todas ya archivadas; claves de periodo: AAAA, AAAA-MM, AAAATn)
ine_csv <- function(patron, filtro) {
    r <- DBI::dbGetQuery(con, paste0("SELECT f.ruta_archivo, d.id FROM ",
        "acervo_documento d JOIN fuente f ON f.id=d.fuente_id WHERE d.url ",
        "LIKE '", patron, "#%' ORDER BY d.url DESC LIMIT 1"))
    x <- utils::read.csv2(r$ruta_archivo, encoding = "UTF-8",
        stringsAsFactors = FALSE, check.names = FALSE)
    x <- filtro(x)
    v <- as.numeric(sub(",", ".", x[[ncol(x)]]))
    list(v = stats::setNames(v, x$Periodo), doc = r$id)
}
smi <- .smi4_serie()
afi <- .techo_afi_serie(con)
ipc <- ine_csv("%76134.csv", function(x)
    x[x[[1]] == "Variación anual" & x[[2]] == "Índice general", ])
names(ipc$v) <- sub("M", "-", names(ipc$v))
paro <- ine_csv("%65219.csv", function(x)
    x[x[[1]] == "Total" & x[[2]] == "Ambos sexos", ])
tp <- .tp_series(con)
S <- list(
    "salario mínimo" = list(v = stats::setNames(smi$euros_mes, smi$anio),
        doc = "modelo/contraste/smi_boe.csv", nivel = "anio",
        unidad = c("euros", "euros_mes"), cuota = FALSE),
    "afiliación a la Seguridad Social" = list(v = afi$serie, doc = afi$doc,
        nivel = "mes", unidad = "personas", cuota = FALSE),
    "IPC e inflación" = list(v = ipc$v, doc = ipc$doc, nivel = "mes",
        unidad = "porcentaje", cuota = FALSE),
    "paro EPA" = list(v = paro$v, doc = paro$doc, nivel = "trim",
        unidad = "porcentaje", cuota = TRUE),
    "temporalidad (asalariados con contrato temporal)" = list(
        v = tp$q_total, doc = "INE tablas 65977.. (EPA Tempus)",
        nivel = "trim", unidad = "porcentaje", cuota = TRUE))

# valor oficial y periodo para (serie, periodo de la ficha, fecha de la frase)
elegir <- function(s, per, fecha) {
    v <- s$v[!is.na(s$v)]
    k <- names(v)
    sup <- character()
    if (per == "desconocido" || !nzchar(per)) {
        # supuesto: último dato publicado a la fecha de la frase
        kk <- k[k < substr(paste0(fecha, "-31"), 1, nchar(k[1]) + 3)]
        kk <- kk[order(kk)]
        if (!length(kk)) return(NULL)
        sup <- "sin periodo: último dato publicado a la fecha de la frase"
        return(list(per = tail(kk, 1), val = v[[tail(kk, 1)]], sup = sup))
    }
    if (per %in% k) return(list(per = per, val = v[[per]], sup = sup))
    y <- substr(per, 1, 4)
    ky <- k[substr(k, 1, 4) == y]
    if (!length(ky)) return(NULL)
    # año entero: se toma el último periodo del año (diciembre / T4)
    u <- tail(ky[order(ky)], 1)
    list(per = u, val = v[[u]], sup = paste0("periodo anual: se compara con ",
        u, " (último del año)"))
}

res <- lapply(fichas, function(z) {
    f <- z$ficha
    r <- list(id = z$id, muestra = z$muestra, estado = NA_character_,
        motivo = "", serie = "", periodo = "", oficial = NA_real_,
        dicho = NA_real_, supuestos = "", doc = "")
    fe <- ficha_entrada(f)
    if (!fe$ok) { r$motivo <- fe$motivo; return(r) }
    s <- S[[fe$indicador]]
    if (is.null(s)) {
        r$motivo <- if (fe$indicador == "otro") "indicador «otro»" else
            paste0("indicador sin serie conectada: ", fe$indicador)
        return(r)
    }
    if (!is.null(fe$ambito) && !fe$ambito %in% c("espana", "estado", "",
        "desconocido")) {
        r$motivo <- paste0("ámbito ", fe$ambito, " fuera de la serie nacional")
        return(r)
    }
    sup <- if (is.null(fe$ambito) || fe$ambito %in% c("", "desconocido"))
        "sin ámbito: España" else character()
    if (!fe$unidad %in% s$unidad) {
        r$estado <- "otra_magnitud"
        r$motivo <- paste0("la unidad «", fe$unidad, "» no es la de la serie")
        return(r)
    }
    per <- f$periodo
    e <- elegir(s, per, substr(z$fecha, 1, 10))
    if (is.null(e)) { r$motivo <- "periodo fuera de la serie"; return(r) }
    # la cifra de la ficha en la unidad de la serie (personas: ya viene entera)
    dic <- fe$valor
    cm <- if (s$cuota) tolerancia_cuota(dic, e$val,
        aprox = grepl(.TOL_APROX, z$literal, perl = TRUE)) else
        tolerancia_comparar(dic, e$val, z$literal)
    r$estado <- if (cm$ok) "coincide" else "no_coincide"
    r$motivo <- if (s$cuota) cm$texto else cm$motivo
    r$serie <- fe$indicador; r$periodo <- e$per; r$oficial <- e$val
    r$dicho <- dic; r$supuestos <- paste(c(sup, e$sup), collapse = "; ")
    r$doc <- s$doc
    r
})
o <- do.call(rbind, lapply(res, as.data.frame))
utils::write.csv(o, file.path(D, "resolutor_generico.csv"), row.names = FALSE)
print(table(is.na(o$estado), o$muestra))
print(table(o$estado, useNA = "ifany"))
print(sort(table(o$motivo[is.na(o$estado)]), decreasing = TRUE)[1:12])
