-- =============================================================================
-- 035_perfil_x.sql  —  BOT-LAB: contadores de perfil que da X y YouTube no
--
-- perfil_foto añade los contadores públicos de X (public_metrics): a cuántas
-- cuentas sigue, en cuántas listas está y cuántos «me gusta» ha dado. Son las
-- señales «sigue a muchos» y «reacciona mucho» de notas/plan_botlab.md.
-- =============================================================================

ALTER TABLE perfil_foto ADD COLUMN siguiendo INTEGER;
ALTER TABLE perfil_foto ADD COLUMN listas INTEGER;
ALTER TABLE perfil_foto ADD COLUMN me_gusta INTEGER;
