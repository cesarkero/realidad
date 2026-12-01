-- =============================================================================
-- 003_identificadores.sql  —  Identificadores externos de entes y detalle
--                             de vínculos
--
-- ente_identificador: cómo se llama un ente en cada sistema externo
-- (congreso_diputado, congreso_grupo, congreso_formacion, wikidata...). Es la
-- clave que hace idempotentes los conectores: volver a cargar no duplica.
-- =============================================================================

CREATE TABLE ente_identificador (
    ente_id  TEXT NOT NULL REFERENCES ente(id),
    sistema  TEXT NOT NULL,
    valor    TEXT NOT NULL,
    PRIMARY KEY (sistema, valor)
);

CREATE INDEX idx_identificador_ente ON ente_identificador(ente_id);

-- Detalle libre del vínculo (p.ej. "Leg. XV · Madrid").
ALTER TABLE ente_vinculo ADD COLUMN detalle TEXT;

CREATE INDEX idx_vinculo_clave ON ente_vinculo(ente_a, ente_b, tipo, desde);
