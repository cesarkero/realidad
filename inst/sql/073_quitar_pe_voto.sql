-- =============================================================================
-- 073_quitar_pe_voto.sql — asistente:claude, 2026-12-01 (usuario: «revisa la
-- lógica que las creó; si no sirven, bórralas»).
-- pe_voto (056) iba a guardar el voto de cada eurodiputado, pero la API v2 del
-- Parlamento Europeo no lo da (notas/historial/plan_programas_hasta_
-- 2026-11-11.md); nunca tuvo filas y ningún código la usa. pe_votacion y
-- eurodiputado_lista, que sí tienen datos, se quedan.
-- Deshacer: volver a crearla como en 056_programa_europeo.sql.
-- =============================================================================
DROP TABLE IF EXISTS pe_voto;
