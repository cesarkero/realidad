-- =============================================================================
-- 068_indices_rendimiento.sql — principal, 2026-11-21 (usuario: «Tres índices»; medidas en notas/plan_base.md).
-- Solo índices: ninguna fila cambia.
--   pieza(canal_id, tipo_pieza, publicado_en): cortes_localizar pasa de ~23 s a <1 s. Sustituye a idx_pieza_canal
--     (mismo prefijo), que se borra para no duplicar.
--   voto(ente_id, voto): el agregado por persona y sentido del voto pasa de ~12 s a ~0,3 s. Sustituye a idx_voto_ente.
--   pieza(fuente_id): evita el índice temporal que construye `agrupar` en cada pasada del posproceso.
-- Deshacer: DROP INDEX de los tres nuevos y volver a crear idx_pieza_canal ON pieza(canal_id) e
--   idx_voto_ente ON voto(ente_id).
-- =============================================================================
CREATE INDEX IF NOT EXISTS idx_pieza_canal_tipo_fecha ON pieza(canal_id, tipo_pieza, publicado_en);
DROP INDEX IF EXISTS idx_pieza_canal;
CREATE INDEX IF NOT EXISTS idx_voto_ente_voto ON voto(ente_id, voto);
DROP INDEX IF EXISTS idx_voto_ente;
CREATE INDEX IF NOT EXISTS idx_pieza_fuente ON pieza(fuente_id);
