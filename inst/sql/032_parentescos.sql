-- =============================================================================
-- 032_parentescos.sql  —  Árbol genealógico de la política (notas/plan_parentescos.md)
--
-- Fuente: Wikidata, de menor nivel que las fuentes primarias. Propiedades:
-- padre P22, madre P25, cónyuge P26, hijo/a P40, hermano/a P3373 y
-- pariente P1038 (con su tipo en el calificador P1039).
--
-- parentesco_item  cada persona de Wikidata que aparece en una afirmación:
--                  de la base (ente_id) o pariente fuera de ella
-- parentesco       cada afirmación de Wikidata (una por enunciado, st), tal
--                  como está: qid_origen —propiedad→ qid_destino. Rango
--                  normal o preferido (las obsoletas no se guardan).
--                  estado: 'wikidata' (solo lo dice Wikidata) o 'documentado'
--                  (además lo dice literalmente una fuente primaria de la
--                  base: biografía oficial, BOE), con el literal, la fuente
--                  y su URL
-- parentesco_ref   referencias de cada afirmación: «afirmado en» (P248) y
--                  URL (P854). «Importado de» (P143, una Wikipedia) no es
--                  referencia y no se guarda.
-- =============================================================================

CREATE TABLE parentesco_item (
    qid            TEXT PRIMARY KEY,
    etiqueta       TEXT,
    sexo           TEXT,
    ente_id        TEXT REFERENCES ente(id),
    actualizado_en TEXT NOT NULL
);

CREATE TABLE parentesco (
    st              TEXT PRIMARY KEY,
    qid_origen      TEXT NOT NULL,
    propiedad       TEXT NOT NULL CHECK (propiedad IN ('P22', 'P25', 'P26', 'P40', 'P3373', 'P1038')),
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
CREATE INDEX idx_parentesco_origen  ON parentesco(qid_origen);
CREATE INDEX idx_parentesco_destino ON parentesco(qid_destino);

CREATE TABLE parentesco_ref (
    st                    TEXT NOT NULL REFERENCES parentesco(st),
    ref                   TEXT NOT NULL,
    afirmado_en_qid       TEXT,
    afirmado_en_etiqueta  TEXT,
    url                   TEXT,
    PRIMARY KEY (st, ref, afirmado_en_qid, url)
);
