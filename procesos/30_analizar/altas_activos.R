# altas_activos.R — Ficha (ente persona) de las personas de METAPOLÍTICA >
# Activos que no tenían ente_id. regla:altas-activos-v1 (asistente:claude,
# sin verificar). Entrada: web/datos/tertulias.json (vinculos sin ente_id).
# Por nombre: enlaza al ente existente (LINK, comprobado a mano contra la
# base), deja aparte los dudosos (DUDOSOS) o da de alta. Fuente de cada alta:
# el mejor vínculo primario ya archivado (contertulio_vinculo -> fuente, con
# sha256) y, si hay, Wikidata local. Escribe modelo/tertulias/identidad.csv.
# Deshacer: borrar ente / ente_alias / ente_identificador (sistema
# 'activos_tertulia') / persona_fuente con creado_por
# 'regla:altas-activos-v1', y las filas de identidad.csv con motivo que
# empiece por «altas-activos-v1».
# Uso: Rscript procesos/30_analizar/altas_activos.R [--ejecutar]
suppressMessages(devtools::load_all(".", quiet = TRUE))
ejecutar <- "--ejecutar" %in% commandArgs(TRUE)
REGLA <- "regla:altas-activos-v1"
LINK <- c(
    "Esperanza Aguirre" = "ent_692e4b15dd56b176",
    "Hermann Tertsch" = "ent_0db705ac0ef8cc20",
    "Javier Nart" = "ent_32808d28379e46b3",
    "Jordi Cañas" = "ent_fa932ac31d7f9d05",
    "Luis de Guindos" = "ent_e9e745dc8cb33cbb",
    "Luis Garicano" = "ent_ba7b31c8f2d6eb70",
    "María Eugenia Rodríguez Palop" = "ent_9207b5cac9a75d10",
    "María Muñiz de Urquiza" = "ent_a86369fbffa91767",
    "Miguel Urbán" = "ent_ae8cc4b71c7d6196",
    "Eduardo Rubiño" = "ent_051569aaee3f0be7",
    "Emilio Delgado" = "ent_a810e8edb4e05b8d",
    "Jorge Buxadé" = "ent_777241caef2a6ca5",
    "Isabel Pérez Moñino" = "ent_c3aeca806080601b",
    "Paco Vázquez" = "ent_9c84298197ae2d10"
)
# sin nombre completo o con un ente homónimo distinto: ni alta ni enlace
DUDOSOS <- c(
    "De Páramo", "Pérez Medina", "Esperanza García", "Enma López",
    "Angélica Rubio"
)
d <- jsonlite::fromJSON("web/datos/tertulias.json")$vinculos
d <- d[is.na(d$ente_id) | !nzchar(d$ente_id), ]
if (!"wd_qid" %in% names(d)) d$wd_qid <- NA_character_
nm <- sort(unique(d$nombre))
con <- db_conectar("data/realidad.sqlite")
DBI::dbExecute(con, "PRAGMA busy_timeout = 300000")
Sys.setenv(REALIDAD_USUARIO = REGLA)
ahora <- .ahora()
ruta_id <- "modelo/tertulias/identidad.csv"
idc <- utils::read.csv(ruta_id, colClasses = "character", encoding = "UTF-8")
nuevas <- idc[0, ]
pref <- c("parlamentario", "gobierno", "candidato", "alto_cargo",
    "designado_cortes", "representante_partido", "sindicato_cargo",
    "cargo_confianza", "candidato_local", "descrito_medio")
n_alta <- 0L
n_link <- 0L
for (x in nm) {
    if (x %in% DUDOSOS) next
    f <- d[d$nombre == x, ]
    id <- NA_character_
    if (x %in% names(LINK)) {
        id <- LINK[[x]]
        motivo <- "enlace a ente existente"
        n_link <- n_link + 1L
    } else {
        ya <- DBI::dbGetQuery(con, paste0("SELECT ente_id FROM ",
            "ente_identificador WHERE sistema='activos_tertulia' AND valor=?"),
            params = list(x))
        if (nrow(ya)) id <- ya$ente_id[1]
        n_alta <- n_alta + (!nrow(ya))
        motivo <- "alta nueva"
    }
    cat(sprintf("%-32s %s %s\n", x, motivo, ifelse(is.na(id), "", id)))
    if (!ejecutar) next
    v <- DBI::dbGetQuery(con, "SELECT c.tipo, c.organizacion, c.cargo,
            c.fecha, c.nombre_en_fuente, c.capa, c.estado, c.url, f.sha256,
            f.ruta_archivo, f.fecha_captura FROM contertulio_vinculo c
            LEFT JOIN fuente f ON f.id = c.fuente_id WHERE c.nombre = ?
            AND c.estado = 'documentado'", params = list(x))
    p <- v[v$capa == "primaria" & !is.na(v$sha256), ]
    p <- p[order(match(p$tipo, pref, 99L), p$fecha), ]
    if (is.na(id)) {
        qid <- unique(na.omit(f$wd_qid))[1]
        if (!is.na(qid) && nrow(DBI::dbGetQuery(con,
            "SELECT 1 FROM ente WHERE wikidata_qid = ?", params = list(qid))))
            qid <- NA_character_
        cargo <- if (nrow(p) && p$tipo[1] != "descrito_medio")
            paste0("; ", p$cargo[1], " (", p$organizacion[1], ", ",
                substr(p$fecha[1], 1, 4), ", fuente primaria)") else ""
        desc <- sprintf(paste0("Contertulio/a en %s (%s), %s a %s%s. ",
            "Redactado por asistente:claude desde METAPOLÍTICA > Activos, ",
            "sin verificar"),
            paste(unique(f$medio), collapse = ", "),
            paste(unique(unlist(strsplit(f$programas, " · "))),
                collapse = "; "), min(f$desde), max(f$hasta), cargo)
        al <- setdiff(unique(na.omit(v$nombre_en_fuente[v$capa == "primaria"])),
            x)
        id <- alta_ente(con, "persona", x,
            wikidata_qid = if (!is.na(qid)) qid, descripcion = desc,
            alias = al)
        DBI::dbExecute(con, paste0("INSERT INTO ente_identificador (ente_id, ",
            "sistema, valor) VALUES (?, 'activos_tertulia', ?)"),
            params = list(id, x))
        if (!is.na(qid))
            DBI::dbExecute(con, paste0("INSERT OR IGNORE INTO persona_fuente ",
                "(persona_ref, nombre, tipo, url, origen, regla, estado, ",
                "captura, creado_por, creado_en) VALUES (?, ?, 'wikidata', ?, ",
                "?, ?, 'posible', 'volcado local 2026-10-26', ?, ?)"),
                params = list(id, x, paste0("https://www.wikidata.org/wiki/",
                    qid), paste0("wikidata:", qid, ":activos"), REGLA,
                    usuario_actual(), ahora))
        if (nrow(p)) {
            b <- p[1, ]
            DBI::dbExecute(con, paste0("INSERT OR IGNORE INTO persona_fuente ",
                "(persona_ref, nombre, tipo, url, origen, regla, estado, ",
                "cargo, institucion, desde, captura, archivo, sha256, ",
                "creado_por, creado_en) VALUES (?, ?, ?, ?, ",
                "'activos_tertulias', ?, 'regla', ?, ?, ?, ?, ?, ?, ?, ?)"),
                params = list(id, x, ifelse(grepl("boe.es", b$url), "boletin",
                    "web"), b$url, REGLA, b$cargo, b$organizacion, b$fecha,
                    b$fecha_captura, b$ruta_archivo, b$sha256,
                    usuario_actual(), ahora))
        }
    }
    if (!x %in% idc$nombre)
        nuevas[nrow(nuevas) + 1, ] <- c(x, id, "", "si",
            paste0("altas-activos-v1: ", motivo,
                "; identidad por el cruce de Activos (vínculo documentado)"),
            "asistente:claude")
}
if (ejecutar && nrow(nuevas))
    utils::write.table(nuevas, ruta_id, sep = ",", row.names = FALSE,
        col.names = FALSE, append = TRUE, qmethod = "double",
        fileEncoding = "UTF-8")
message("Altas: ", n_alta, " | enlaces: ", n_link, " | dudosos: ",
    length(DUDOSOS), if (!ejecutar) " (ensayo, sin --ejecutar)")
