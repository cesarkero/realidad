# Piloto «contraste por selección» (2026-12-13): regenera el nivel A del
# diseño (notas/plan_contraste.md) y saca N frases al azar (semilla fija).
# Solo lectura. Uso: Rscript piloto_seleccion_ids.R <dir> [n=200] [semilla]
suppressMessages(devtools::load_all(quiet = TRUE))
a <- commandArgs(TRUE)
dir <- a[1]
n <- if (length(a) > 1) as.integer(a[2]) else 200L
semilla <- if (length(a) > 2) as.integer(a[3]) else 20261213L
dir.create(dir, FALSE, TRUE)
con <- DBI::dbConnect(RSQLite::SQLite(), "data/realidad.sqlite",
    flags = RSQLite::SQLITE_RO)
ind <- utils::read.csv("modelo/afirmaciones/indicadores.csv",
    stringsAsFactors = FALSE)
ser <- utils::read.csv("modelo/fuentes/series.csv", stringsAsFactors = FALSE)
okserie <- ser$clave[ser$modo %in% c("automatico", "puntual")]
okind <- unique(ind$indicador[vapply(strsplit(ind$serie, ";"),
    function(z) any(z %in% okserie), NA)])
d <- DBI::dbGetQuery(con, "
SELECT a.id, a.origen_tipo, a.origen_id, a.fuente_id, a.literal, a.cifras,
  a.fecha_dicho, r.clase, r.indicador
FROM afirmacion a JOIN afirmacion_resolucion r ON r.afirmacion_id=a.id
WHERE a.tipo='dato' AND a.estado='pendiente'
  AND r.clase IN ('serie_existente','fuente_nueva','falta_contexto')")
d <- d[d$indicador %in% okind & !is.na(d$cifras) & d$cifras != "", ]
# poder: cargo de gobierno (intervención) o tipo de pieza (medios)
iv <- DBI::dbGetQuery(con, "SELECT id, cargo, substr(hora_inicio,1,10) h
  FROM intervencion")
pz <- DBI::dbGetQuery(con, "SELECT fuente_id, MAX(tipo_pieza) tipo_pieza,
  MAX(publicado_en) publicado_en FROM pieza GROUP BY fuente_id")
fu <- DBI::dbGetQuery(con, "SELECT id, fecha_publicacion FROM fuente")
d$iid <- sub("#.*", "", d$origen_id)
d$cargo <- iv$cargo[match(d$iid, iv$id)]
d$tipo_pieza <- pz$tipo_pieza[match(d$fuente_id, pz$fuente_id)]
fp <- ifelse(is.na(pz$publicado_en[match(d$fuente_id, pz$fuente_id)]),
    fu$fecha_publicacion[match(d$fuente_id, fu$id)],
    pz$publicado_en[match(d$fuente_id, pz$fuente_id)])
d$fecha <- ifelse(is.na(fp) | fp == "", d$fecha_dicho, fp)
gob <- "(?i)(ministr|presidente del gobierno|vicepresident.*gobierno|portavoz del gobierno|secretari. de estado)"
d$poder <- ifelse(grepl(gob, d$cargo, perl = TRUE), "gobierno",
    ifelse(d$tipo_pieza %in% c("mitin", "entrevista", "debate",
        "rueda_prensa"), d$tipo_pieza, NA))
fut <- paste0("(?i)\\b(vamos a|subiremos|",
    "bajaremos|llegar[áa]|aumentar[áa]|reduciremos|prometemos|propongo|",
    "proponemos|objetivo|previsi[óo]n|preve|se prev[ée]|en 20(2[7-9]|3\\d))")
d$futuro <- grepl(fut, d$literal, perl = TRUE)
d$cita <- !is.na(vapply(d$literal, cita_tercero, ""))
dist <- function(x) grepl("%|\\d,\\d|millon|\\d{3}", gsub("\\b(19|20)\\d\\d\\b",
    "", x))
d$dist <- dist(d$cifras)
sel <- d[!is.na(d$poder) & !d$cita & !d$futuro & d$dist &
    !is.na(d$fecha) & substr(d$fecha, 1, 7) >= "2025-07", ]
cat("nivel A regenerado:", nrow(sel), "(diseño: 1.692)\n")
print(table(sel$poder))
write.csv(sel[, c("id", "indicador", "poder", "fecha")],
    file.path(dir, "nivel_A.csv"), row.names = FALSE)
set.seed(semilla)
m <- sel[sample(nrow(sel), min(n, nrow(sel))), ]
write.csv(data.frame(id = m$id, origen_muestra = m$clase,
    indicador_conocido = m$indicador, peso = nrow(sel) / nrow(m)),
    file.path(dir, "ids.csv"), row.names = FALSE)
cat("muestra:", nrow(m), "semilla", semilla, "\n")
