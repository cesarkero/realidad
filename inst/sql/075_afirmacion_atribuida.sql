-- =============================================================================
-- 075_afirmacion_atribuida.sql — asistente:claude, 2026-12-01 (usuario: «sí,
-- apúntalo y empieza por las afirmaciones atribuidas»). Propuesta del agente
-- hechos (paso 1 del diseño final de AHORA, notas/plan_hoy.md).
-- Tres columnas nuevas en afirmacion; ninguna fila cambia. ALTER TABLE ADD
-- COLUMN no rehace la tabla (sin riesgo para afirmacion_grupo ni
-- contraste_cifra). No se amplía el CHECK de origen_tipo: las ruedas de
-- prensa de La Moncloa entran con origen_tipo = 'intervencion' y origen_id
-- 'tof_<id de transcripcion_oficial>#<n>' (alternativa: rehacer la tabla como
-- en 067 para añadir 'transcripcion_oficial').
--   fecha_dicho  día en que se dijo (AAAA-MM-DD). El contraste lo necesita:
--                COALESCE(p.publicado_en, a.fecha_dicho, a.creado_en) en los
--                10 contraste_*.R (ver plan_hechos.md).
--   atribucion   cómo se identificó al orador: moncloa:<camino>,
--                intervencion:congreso|senado, canal:<red>. NULL = voz de medios.
--   equivale_a   afirmación atribuida (canónica) si la misma frase ya estaba
--                recogida por voz en una transcripción de medios.
-- Copia previa: la base entera no hace falta (solo añade columnas); basta
-- `.backup` o la copia diaria. Deshacer: ALTER TABLE DROP COLUMN (SQLite >=
-- 3.35) tras DROP INDEX.
-- =============================================================================
ALTER TABLE afirmacion ADD COLUMN fecha_dicho TEXT;
ALTER TABLE afirmacion ADD COLUMN atribucion TEXT;
ALTER TABLE afirmacion ADD COLUMN equivale_a TEXT REFERENCES afirmacion(id);
CREATE INDEX idx_afirmacion_atribuida ON afirmacion(quien_ente_id,
    fecha_dicho) WHERE atribucion IS NOT NULL;
CREATE INDEX idx_afirmacion_equivale ON afirmacion(equivale_a)
    WHERE equivale_a IS NOT NULL;
