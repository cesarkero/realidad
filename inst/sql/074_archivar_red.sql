-- =============================================================================
-- 074_archivar_red.sql — asistente:claude, 2026-12-01 (usuario: «archivarla»).
-- RED («qué ha dicho quién de qué») se archiva: nunca tuvo enlazador, página
-- ni datos publicados. red_ente (14.938) y red_nombre (29.194) se exportaron
-- antes a data/archivo/base/<tabla>.csv.zst con .sha256; red_mencion estaba
-- vacía. Código y plan en procesos/99_archivo/red/ y notas/archivo/plan_red.md.
-- Deshacer: volver a crear las tablas como en 028_red.sql e importar los CSV
-- (o regenerar con red_diccionario(), archivado).
-- =============================================================================
DROP TABLE IF EXISTS red_mencion;
DROP TABLE IF EXISTS red_nombre;
DROP TABLE IF EXISTS red_ente;
