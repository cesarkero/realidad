-- =============================================================================
-- 029_vinculo_medio.sql  —  Vínculo descrito por el propio medio
--
-- contertulio_vinculo.tipo admite 'descrito_medio': el programa presenta al
-- contertulio con un cargo o una militancia («La exdiputada de Podemos…»,
-- «Sánchez del Real (Vox)») en la descripción o el título de su clip. Lo
-- afirma el medio, con enlace al clip; no es un registro oficial.
-- =============================================================================

CREATE TABLE contertulio_vinculo_029 (
    id                TEXT PRIMARY KEY,
    nombre            TEXT NOT NULL,
    tipo              TEXT NOT NULL CHECK (tipo IN ('parlamentario', 'gobierno', 'candidato',
                           'alto_cargo', 'designado_cortes', 'otro_nombramiento', 'partido', 'cargo', 'descrito_medio')),
    organizacion      TEXT,
    cargo             TEXT,
    fecha             TEXT,
    hasta             TEXT,
    nombre_en_fuente  TEXT,
    literal           TEXT,
    capa              TEXT NOT NULL CHECK (capa IN ('primaria', 'referencia')),
    estado            TEXT NOT NULL CHECK (estado IN ('documentado', 'ambiguo')),
    motivo            TEXT,
    homonimos_ine     REAL,
    ente_id           TEXT REFERENCES ente(id),
    fuente_id         TEXT REFERENCES fuente(id),
    url               TEXT NOT NULL,
    creado_por        TEXT NOT NULL,
    creado_en         TEXT NOT NULL,
    actualizado_en    TEXT NOT NULL,
    UNIQUE (nombre, tipo, url, nombre_en_fuente, cargo)
);
INSERT INTO contertulio_vinculo_029 SELECT * FROM contertulio_vinculo;
DROP TABLE contertulio_vinculo;
ALTER TABLE contertulio_vinculo_029 RENAME TO contertulio_vinculo;
CREATE INDEX contertulio_vinculo_nombre ON contertulio_vinculo (nombre);
