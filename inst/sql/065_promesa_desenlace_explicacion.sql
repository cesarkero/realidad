-- Propuesta 065 (2026-11-14, subagente verdad; asistente:claude): explicación legible de cada desenlace.
-- La genera R/promesas_desenlace.R (.pd_explicacion) por plantilla: qué se prometió, qué se buscó y qué dice la fuente (fecha e identificador), por qué cumple o no, autor y «sin verificar».
-- Hoy sale en data/promesas/desenlace/desenlace.csv (columnas explicacion y explicacion_corta). Mientras no exista la columna, `motivo` guarda la explicación corta (sin repetir la promesa, que ya va en la fila).
ALTER TABLE promesa_desenlace ADD COLUMN explicacion TEXT;   -- versión larga, con la promesa citada
-- Después: R/exportar.R podría leer explicacion en vez de motivo (AS motivo_d) para el tooltip del contador.
-- Deshacer: ALTER TABLE promesa_desenlace DROP COLUMN explicacion;
