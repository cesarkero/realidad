-- =============================================================================
-- 037_parentesco_politico.sql  —  Políticos de fuera de la base en el árbol
--
-- parentesco_item.politico = 1 si Wikidata lo da como político español
-- (P106 político, P27 España) aunque no esté en la base (alcaldes,
-- consejeros autonómicos, eurodiputados…). Así la red une a dos políticos
-- aunque uno nunca se sentara en las Cortes.
-- =============================================================================

ALTER TABLE parentesco_item ADD COLUMN politico INTEGER NOT NULL DEFAULT 0;
