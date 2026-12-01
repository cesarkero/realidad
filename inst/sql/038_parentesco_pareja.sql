-- =============================================================================
-- 038_parentesco_pareja.sql  —  La pareja sin matrimonio (P451) también cuenta
-- =============================================================================

-- las referencias apuntan a parentesco: se vacían (parentescos_descargar las rehace)
DELETE FROM parentesco_ref;

CREATE TABLE parentesco_nueva (
    st              TEXT PRIMARY KEY,
    qid_origen      TEXT NOT NULL,
    propiedad       TEXT NOT NULL CHECK (propiedad IN ('P22', 'P25', 'P26', 'P451', 'P40', 'P3373', 'P1038')),
    qid_destino     TEXT NOT NULL,
    tipo_qid        TEXT,
    tipo_etiqueta   TEXT,
    rango           TEXT,
    estado          TEXT NOT NULL DEFAULT 'wikidata' CHECK (estado IN ('wikidata', 'documentado')),
    doc_literal     TEXT,
    doc_fuente_id   TEXT REFERENCES fuente(id),
    doc_url         TEXT,
    archivo         TEXT NOT NULL,
    sha256          TEXT NOT NULL,
    capturado_en    TEXT NOT NULL
);
INSERT INTO parentesco_nueva SELECT * FROM parentesco;
DROP TABLE parentesco;
ALTER TABLE parentesco_nueva RENAME TO parentesco;
CREATE INDEX idx_parentesco_origen  ON parentesco(qid_origen);
CREATE INDEX idx_parentesco_destino ON parentesco(qid_destino);
