-- =============================================================================
-- 041_afirmacion_autoria.sql  —  Quién propone y quién verifica un contraste
--
-- contrastado_por  quién escribió el contraste (estado y nota): una regla
--                  («regla:<versión>»), una persona o el asistente
--                  («asistente:claude»). Lo que no sale de una regla es una
--                  propuesta hasta que una persona lo verifica.
-- verificado_por   persona que lo ha revisado contra el documento; NULL = sin
--                  verificar. La web lo dice en cada contraste.
-- =============================================================================
ALTER TABLE afirmacion ADD COLUMN contrastado_por TEXT;
ALTER TABLE afirmacion ADD COLUMN verificado_por TEXT;
ALTER TABLE afirmacion ADD COLUMN verificado_en TEXT;
