# fusion_duplicados_electos.R — Fusiona los entes de alta (candidato_2026; regla:
# altas-electos-v1 y regla:senado-prensa-v1) que duplican a una persona ya
# existente (Congreso, Senado, Wikidata). asistente:claude, sin verificar.
# Se conserva el ente antiguo; el nuevo (identificadores, alias, fuentes y
# prensa) pasa a él con fusionar_entes() + persona_fuente y prensa_persona (que
# no tienen clave foránea). Pruebas: notas/plan_fuentes.md 19e.
# Deshacer: copia de ente, ente_identificador, ente_alias, persona_fuente y
# prensa_persona en procesos/90_mantener/_copias/2026-12-10_identidades/
# tablas.sqlite (los ids fusionados constan en historial, acción «fusion»).
suppressMessages(devtools::load_all(".", quiet = TRUE))
Sys.setenv(REALIDAD_USUARIO = "asistente:claude")
con <- db_conectar("data/realidad.sqlite")
DBI::dbExecute(con, "PRAGMA busy_timeout = 300000")
# nuevo = antiguo, motivo
F <- list(
 c("ent_ce3732c95c254064", "ent_6b83829afb3a7769", "Rebeca Torró Soler = Rebeca Mariola Torró Soler: PSOE (Valencia nº 3), exsecretaria de Estado en el Congreso"),
 c("ent_32596f0d39ba6101", "ent_06b3649154c4f425", "Francesca Lluch = Francina Armengol Socias: PSIB-PSOE Illes Balears nº 1 en 2023 y 2026; Wikidata Q5412268"),
 c("ent_426d75f568fa5a5e", "ent_6fd212a3c77ceff8", "Txema = José María Oleaga Zalvidea: senador PSOE por Bizkaia (XV), nº 1 en 2026"),
 c("ent_576f3d7715251498", "ent_44191fc7bf25aa7a", "Irene Jódar Pérez: diputada PSOE por Murcia (XV); candidata PSOE Murcia 2023, nº 1 del Senado en 2026"),
 c("ent_021b16e7056e3420", "ent_d6ea55e6315005dd", "Ana María Carmen = Ana María del Carmen Redondo García: ministra de Igualdad, PSOE Valladolid nº 2"),
 c("ent_4fe0f896449c8074", "ent_6ba5b8678da6f6fb", "Ignacio de Loyola = Nacho Martín Blanco: diputado PP por Barcelona (XV), nº 5 en 2026; Q28708135"),
 c("ent_ada643e1bdb4372c", "ent_0b7add44346a4f0d", "María José Pardo Pumar: senadora PP por Pontevedra (XV), candidata PP Pontevedra; el nombre del alta traía «Pepa»» del BOE"),
 c("ent_348d3794d4ea3406", "ent_3b4d85529ae30241", "Ada Colau Ballano = Ada Colau (Q4779594): Comuns Barcelona nº 1 y candidaturas 2015-2019 por Barcelona"),
 c("ent_8a099ac8e5b63af0", "ent_92227c5c4a4424f6", "Carme = Carmen da Silva Méndez: BNG, senadora designada por Galicia (XV), BNG Pontevedra nº 1 en 2023 y 2026"),
 c("ent_213da504206e8bc8", "ent_6eb271f0122f8c2a", "Manel = José Manuel de la Vega Carrera: senador PSC por Tarragona (XV), PSC Tarragona nº 1 en 2023 y 2026"))
for (f in F) {
    de <- f[1]; a <- f[2]
    if (!nrow(DBI::dbGetQuery(con, "SELECT 1 FROM ente WHERE id=?",
        params = list(de)))) next
    nom <- DBI::dbGetQuery(con, "SELECT nombre FROM ente WHERE id=?",
        params = list(de))$nombre
    # el nombre del alta pasa a alias del antiguo
    DBI::dbExecute(con, "INSERT OR IGNORE INTO ente_alias (ente_id, alias)
        VALUES (?, ?)", params = list(a, nom))
    DBI::dbExecute(con, paste0("UPDATE OR IGNORE persona_fuente SET ",
        "persona_ref = ? WHERE persona_ref = ?"), params = list(a, de))
    DBI::dbExecute(con, "DELETE FROM persona_fuente WHERE persona_ref = ?",
        params = list(de))
    DBI::dbExecute(con, paste0("UPDATE OR IGNORE prensa_persona SET ente_id = ",
        "? WHERE ente_id = ?"), params = list(a, de))
    DBI::dbExecute(con, "DELETE FROM prensa_persona WHERE ente_id = ?",
        params = list(de))
    fusionar_entes(con, de, a, paste0("asistente:claude, duplicado de alta ",
        "(candidato_2026): ", f[3]))
    message("fusionado ", nom, " -> ", a)
}
# Isabel Pozueta: sin ente nuevo; solo el identificador de la lista 2026
DBI::dbExecute(con, paste0("INSERT OR IGNORE INTO ente_identificador (ente_id, ",
    "sistema, valor) VALUES ('ent_1c7841dbd2a86926', 'candidato_2026', ",
    "'cand_21c128abb8303691')"))
DBI::dbExecute(con, paste0("INSERT OR IGNORE INTO ente_alias (ente_id, alias) ",
    "VALUES ('ent_1c7841dbd2a86926', 'María Isabel Pozueta Fernández')"))
