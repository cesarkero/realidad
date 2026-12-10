# referencias_cm_periodos.R — Compara el Consejo de Ministros de dos periodos
# con la misma regla (regla:referencias-cm-v1, asistente:claude, sin
# verificar): asuntos por año y tipo, Gobierno entero y Sanidad, y parte de
# reales decretos que llegó al BOE. Entradas: data/referencias_cm_<año>_boe.csv
# (referencias_cm.R leer + cruzar), modelo/hechos/ministerios_equivalencias.csv
# y modelo/hechos/consejo_periodos.csv. Salida: data/referencias_cm_periodos.csv
# y el resumen por pantalla. Uso: Rscript procesos/30_analizar/referencias_cm_periodos.R
fs <- list.files("data", "^referencias_cm_[0-9]{4}_boe\\.csv$",
    full.names = TRUE)
x <- do.call(rbind, lapply(fs, utils::read.csv, stringsAsFactors = FALSE))
eq <- utils::read.csv("modelo/hechos/ministerios_equivalencias.csv",
    stringsAsFactors = FALSE)
x$canon <- eq$canonico[match(x$ministerio, eq$nombre)]
x$canon[is.na(x$canon)] <- x$ministerio[is.na(x$canon)]
pe <- utils::read.csv("modelo/hechos/consejo_periodos.csv",
    stringsAsFactors = FALSE)
x$periodo <- NA_character_
x$funciones <- FALSE
for (i in seq_len(nrow(pe))) {
    k <- x$fecha >= pe$desde[i] & x$fecha <= pe$hasta[i]
    if (pe$en_funciones[i] == 1) x$funciones[k] <- TRUE
    else x$periodo[k] <- pe$periodo[i]
}
x$periodo[x$funciones & x$fecha >= "2026-11-29"] <- "actual_en_funciones"
x$anio <- substr(x$fecha, 1, 4)
x$norma <- x$tipo %in% c("rd", "rdl", "ley")
x$boe <- !is.na(x$boe_id)
x <- x[!is.na(x$periodo), ]
agg <- function(d, nombre) {
    n <- length(unique(d$fecha))
    t <- table(factor(d$tipo, levels = sort(unique(x$tipo))))
    data.frame(ambito = nombre, consejos = n, asuntos = nrow(d),
        por_consejo = round(nrow(d) / n, 1), normas = sum(d$norma),
        normas_por_consejo = round(sum(d$norma) / n, 2),
        rd_rdl = sum(d$tipo %in% c("rd", "rdl")),
        rd_rdl_boe = sum(d$tipo %in% c("rd", "rdl") & d$boe),
        as.list(t), check.names = FALSE)
}
res <- list()
for (amb in c("Gobierno", "Sanidad")) {
    d0 <- if (amb == "Sanidad") x[x$canon == "Sanidad", ] else x
    for (per in unique(x$periodo)) for (a in sort(unique(x$anio[x$periodo == per])))
        res[[length(res) + 1]] <- cbind(periodo = per, anio = a,
            agg(d0[d0$periodo == per & d0$anio == a, ], amb))
    for (per in unique(x$periodo))
        res[[length(res) + 1]] <- cbind(periodo = per, anio = "total",
            agg(d0[d0$periodo == per, ], amb))
}
# consejos del periodo (todas las fechas, aunque Sanidad no tenga asuntos)
r <- do.call(rbind, res)
for (i in which(r$ambito == "Sanidad")) {
    f <- x$fecha[x$periodo == r$periodo[i] & (r$anio[i] == "total" |
        x$anio == r$anio[i])]
    r$consejos[i] <- length(unique(f))
    r$por_consejo[i] <- round(r$asuntos[i] / r$consejos[i], 2)
    r$normas_por_consejo[i] <- round(r$normas[i] / r$consejos[i], 2)
}
utils::write.csv(r, "data/referencias_cm_periodos.csv", row.names = FALSE)
print(r[r$anio == "total", ], row.names = FALSE)

# Resumen: tasas por año y por Consejo, Rajoy plena frente a en funciones,
# y contexto de todos los años (2019-2022 con el corte de 2020).
y <- function(d, f) {
    n <- length(unique(d$fecha))
    a <- as.numeric(diff(range(as.Date(c(f$desde, f$hasta))))) / 365.25
    c(consejos = n, anios = round(a, 2), asuntos_anio = round(nrow(d) / a),
        asuntos_consejo = round(nrow(d) / n, 1),
        rd_rdl_anio = round(sum(d$tipo %in% c("rd", "rdl")) / a),
        leyes_anio = round(sum(d$tipo == "ley") / a, 1),
        gasto_anio = round(sum(d$tipo == "gasto_subvencion") / a),
        informes_anio = round(sum(d$tipo == "informe") / a),
        normas_en_BOE_pct = round(100 * sum(d$boe & d$tipo %in%
            c("rd", "rdl")) / max(1, sum(d$tipo %in% c("rd", "rdl"))), 1))
}
cat("\n== Tasas por periodo (Gobierno | Sanidad)\n")
sub_ <- function(per, ini, fin) data.frame(desde = ini, hasta = fin)
est <- rbind(
    rajoy_total = c("2011-12-21", "2018-06-07"),
    rajoy_plena = c("2011-12-21", "2015-12-20"),
    rajoy_funciones = c("2015-12-21", "2016-10-31"),
    rajoy_2a = c("2016-11-01", "2018-06-07"),
    actual = c("2023-11-29", "2026-11-28"))
tab <- NULL
for (amb in c("Gobierno", "Sanidad")) for (k in rownames(est)) {
    d0 <- if (amb == "Sanidad") x[x$canon == "Sanidad", ] else x
    d <- d0[d0$fecha >= est[k, 1] & d0$fecha <= est[k, 2], ]
    nc <- length(unique(x$fecha[x$fecha >= est[k, 1] & x$fecha <= est[k, 2]]))
    v <- y(d, data.frame(desde = est[k, 1], hasta = est[k, 2]))
    v["consejos"] <- nc
    v["asuntos_consejo"] <- round(nrow(d) / nc, 2)
    tab <- rbind(tab, data.frame(ambito = amb, tramo = k, t(v)))
}
print(tab, row.names = FALSE)
utils::write.csv(tab, "data/referencias_cm_tasas.csv", row.names = FALSE)
