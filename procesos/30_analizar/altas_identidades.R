# altas_identidades.R — Decisiones de identidad del 2026-12-10 (asistente:claude,
# sin verificar): 2 electos del 29-N enlazados a su ente (candidato_2026) y
# 5 nombres de Activos (enlace o alta). Pruebas en notas/plan_fuentes.md 19d.
# Deshacer: borrar de ente_identificador (candidato_2026 de los dos cand_),
# persona_fuente y ente con creado_por 'asistente:claude' y creado_en >=
# 2026-12-10T07:40 de estas personas; restaurar identidad.csv desde
# procesos/90_mantener/_copias/2026-12-10_identidades/.
# Uso: Rscript procesos/30_analizar/altas_identidades.R
suppressMessages(devtools::load_all(".", quiet = TRUE))
Sys.setenv(REALIDAD_USUARIO = "asistente:claude")
con <- db_conectar("data/realidad.sqlite")
DBI::dbExecute(con, "PRAGMA busy_timeout = 300000")
ahora <- .ahora()
ex <- function(sql, ...) if (...length()) DBI::dbExecute(con, sql,
    params = list(...)) else DBI::dbExecute(con, sql)
pf <- function(id, nombre, tipo, url, cargo, inst, desde = NA, captura = NA,
               archivo = NA, sha = NA, origen = NA)
    ex(paste0("INSERT OR IGNORE INTO persona_fuente (persona_ref, nombre, ",
        "tipo, url, origen, regla, estado, cargo, institucion, desde, ",
        "captura, archivo, sha256, creado_por, creado_en) VALUES ",
        "(?,?,?,?,?,NULL,'posible',?,?,?,?,?,?,?,?)"),
        id, nombre, tipo, url, origen, cargo, inst, desde, captura, archivo,
        sha, usuario_actual(), ahora)


# 1. Electos del 29-N: identificador al ente existente (sin duplicar)
boe <- "https://www.boe.es/diario_boe/txt.php?id=BOE-A-2026-23103"
sha <- "23ec5acc704563fdbaccf1e95ef319d485cfcf45e1cdf460817998b9ff907c27"
arch <- "fuentes/VINCULOS/BOE/txt/2026/BOE-A-2026-23103.html"
el <- list(
    list(id = "ent_77a15831f009eaed", cand = "cand_37d69a64b1808296",
        n = "Xavier García Albiol", c = "Barcelona, nº 1"),
    list(id = "ent_dedf7a4c7241cadb", cand = "cand_f88844cf932acbe2",
        n = "Fabiola García Martínez", c = "A Coruña, nº 2"))
for (x in el) {
    ex(paste0("INSERT OR IGNORE INTO ente_identificador (ente_id, sistema, ",
        "valor) VALUES (?, 'candidato_2026', ?)"), x$id, x$cand)
    pf(x$id, x$n, "boletin", boe, paste0("Candidato/a al Congreso 2026 (PP, ",
        x$c, "); electo/a provisional"), "BOE", captura = "2026-11-24",
        archivo = arch, sha = sha, origen = "boe_listas2026")
}
ex(paste0("UPDATE ente SET descripcion = ? WHERE id = ? AND descripcion IS ",
    "NULL"), paste0("Consejera de Política Social e Igualdad de la Xunta de ",
    "Galicia hasta octubre de 2026 (compareció en la Subcomisión de pobreza ",
    "infantil del Congreso, 2025-05-19); nº 2 del PP por A Coruña en el 29-N ",
    "2026, electa provisional. Redactado por asistente:claude, sin verificar"),
    "ent_dedf7a4c7241cadb")

# 2. Activos: altas y enlaces
alta <- function(nombre, cont, qid = NULL, desc, alias = character(0)) {
    ya <- DBI::dbGetQuery(con, paste0("SELECT ente_id FROM ente_identificador ",
        "WHERE sistema = 'activos_tertulia' AND valor = ?"), params = list(cont))
    if (nrow(ya)) return(ya$ente_id[1])
    id <- alta_ente(con, "persona", nombre, wikidata_qid = qid,
        descripcion = paste0(desc, ". Redactado por asistente:claude desde ",
            "METAPOLÍTICA > Activos, sin verificar"), alias = alias)
    ex(paste0("INSERT INTO ente_identificador (ente_id, sistema, valor) ",
        "VALUES (?, 'activos_tertulia', ?)"), id, cont)
    id
}
fa <- DBI::dbGetQuery(con, "SELECT sha256, ruta_archivo, fecha_captura FROM
    fuente WHERE id = 'fue_6a1feffe24566094'")
id_eg <- alta("Esperanza García González", "Esperanza García", "Q21402415",
    paste0("Abogada y política (PP; Cs según Wikidata), diputada del ",
        "Parlament de Catalunya, nº 4 de la lista del PP por Barcelona en ",
        "2017 (BOE-A-2017-13683). Contertulia en RNE (2014-15), laSexta y ",
        "Catalunya Ràdio (2022-23). Wikidata la da fallecida en 2025"),
    "Esperanza García")
pf(id_eg, "Esperanza García", "boletin",
    "https://www.boe.es/diario_boe/txt.php?id=BOE-A-2017-13683",
    "Candidata nº 4, Partit Popular, Parlament de Catalunya, Barcelona (2017)",
    "BOE", captura = fa$fecha_captura, archivo = fa$ruta_archivo,
    sha = fa$sha256, origen = "activos_tertulias")
pf(id_eg, "Esperanza García", "wikidata",
    "https://www.wikidata.org/wiki/Q21402415", NA, NA,
    captura = "volcado local 2026-10-26", origen = "wikidata:Q21402415:activos")
id_pm <- alta("Alfonso Pérez Medina", "Pérez Medina",
    desc = paste0("Periodista, responsable de Tribunales de laSexta (Al Rojo ",
        "Vivo, Más Vale Tarde, laSexta Xplica y Clave, 2018-2026); autor de ",
        "«No lo sé, no recuerdo, no me consta»"), alias = "Pérez Medina")
pf(id_pm, "Pérez Medina", "web", paste0("https://www.lasexta.com/programas/",
    "mas-vale-tarde/alfonso-perez-medina-desvela-curiosidad-caso-begona-gomez-",
    "cgpj-podria-ser-ultima-decision-que-tomara_202407046686d22bc53ff800016562",
    "a3.html"), "Responsable de Tribunales", "laSexta", desde = "2024-07-04",
    origen = "activos_tertulias")
id_el <- alta("Enma López Araujo", "Enma López",
    desc = paste0("Concejala del PSOE en el Ayuntamiento de Madrid (portavoz ",
        "adjunta y, en 2024, portavoz), técnica de Hacienda; colaboradora de ",
        "laSexta Xplica y de RNE"), alias = "Enma López")
pf(id_el, "Enma López", "web", paste0("https://www.rtve.es/play/videos/la-",
    "noche-en-24h/enma-lopez-futuro-liderazgo-partido-madrid-psoe-eligen-son-",
    "militantes/16351589/"), "Portavoz del PSOE", "Ayuntamiento de Madrid",
    desde = "2024-11-28", origen = "activos_tertulias")
# enlaces a entes existentes
ex("UPDATE ente SET wikidata_qid = 'Q89122657' WHERE id = ? AND wikidata_qid
    IS NULL", "ent_81d24ee9a7984654")
ex(paste0("UPDATE ente SET descripcion = ? WHERE id = ? AND descripcion IS ",
    "NULL"), paste0("Periodista (laSexta, RNE; El Plural), directora general ",
    "de Coordinación Informativa del Ministerio de la Presidencia 2004-2011 ",
    "y candidata al Consejo de Administración de RTVE (2024-11-06). ",
    "Redactado por asistente:claude, sin verificar"), "ent_81d24ee9a7984654")
ex("INSERT OR IGNORE INTO ente_identificador (ente_id, sistema, valor) VALUES
    ('ent_81d24ee9a7984654', 'activos_tertulia', 'Angélica Rubio')")
ex("INSERT OR IGNORE INTO ente_identificador (ente_id, sistema, valor) VALUES
    ('ent_8c162281d5b03323', 'activos_tertulia', 'De Páramo')")
pf("ent_81d24ee9a7984654", "Angélica Rubio", "wikidata",
    "https://www.wikidata.org/wiki/Q89122657", NA, NA,
    captura = "volcado local 2026-10-26", origen = "wikidata:Q89122657:activos")

# 3. identidad.csv: se quitan los «no» de Angélica Rubio y Esperanza García y
# se añaden las decisiones «si»
r <- "modelo/tertulias/identidad.csv"
idc <- utils::read.csv(r, colClasses = "character", encoding = "UTF-8")
idc <- idc[!(idc$nombre %in% c("Angélica Rubio", "Esperanza García")), ]
nu <- function(n, id, m) data.frame(nombre = n, ente_id = id, qid = "",
    decision = "si", motivo = paste0("altas-identidades-v1: ", m),
    creado_por = "asistente:claude")
idc <- rbind(idc,
    nu("Angélica Rubio", "ent_81d24ee9a7984654", paste0("periodista; la base ",
        "la tiene (Rubio Cerezales) como directora de El Plural, exdirectora ",
        "general de Presidencia y candidata a RTVE; Wikidata Q89122657 ",
        "(periodista, El Plural). El «diputado del PP» del vínculo es Manuel ",
        "Cobo, no ella")),
    nu("De Páramo", "ent_8c162281d5b03323", paste0("el programa lo da como ",
        "portavoz de Ciudadanos en el Parlament (2017-09-29), nombre ",
        "«Fernando De Páramo»; en la base, Fernando De Páramo Gómez (Cs, ",
        "Parlament 2015-18, Congreso 2019)")),
    nu("Esperanza García", id_eg, paste0("abogada y diputada del PPC (nº 4 ",
        "por Barcelona 2017, BOE); Wikidata Q21402415 (1975-2025); apariciones ",
        "2014-2023, anteriores a su muerte")),
    nu("Pérez Medina", id_pm, paste0("Alfonso Pérez Medina, periodista de ",
        "Tribunales de laSexta (2018-2026); el vínculo de candidata es de ",
        "María Pérez Medina, otra persona")),
    nu("Enma López", id_el, paste0("Enma López Araujo, concejala y portavoz ",
        "del PSOE en el Ayuntamiento de Madrid (laSexta 2023-24; RTVE ",
        "2024-11-28 con apellido)")))
utils::write.csv(idc, r, row.names = FALSE, fileEncoding = "UTF-8")
message("ok: ", id_eg, " ", id_pm, " ", id_el)
