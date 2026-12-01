-- =============================================================================
-- 072_quitar_copias_bak.sql — asistente:claude, 2026-12-01 (usuario:
-- «borrarlas»; revisión de inst/, notas/plan_limpieza.md).
-- Quita tres tablas de copia de noviembre que ningún código lee. Antes se
-- exportaron enteras, comprimidas y con sha256, a data/archivo/base/
-- (<tabla>.csv.zst).
-- Deshacer: recrear la tabla e importar su CSV (sqlite3 .import --csv).
-- =============================================================================
DROP TABLE IF EXISTS afirmacion_bak_20261110;
DROP TABLE IF EXISTS afirmacion_bak_20261112_idioma;
DROP TABLE IF EXISTS acervo_cita_bak_20261112_idioma;
