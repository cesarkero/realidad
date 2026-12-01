-- =============================================================================
-- 050_vinculo_tipos.sql  —  Tipos de vínculo documentado nuevos (2026-11-09)
--
-- Usuario: «haz todo eso» (método de vínculos documentados de Activos).
--   representante_partido  vocal o representante designado por un partido
--                          (BOE III, acuerdos de la Junta Electoral Central)
--   sindicato_cargo        cargo en un sindicato (BOE III: convenios y comisiones
--                          negociadoras «Por UGT: doña…»; webs oficiales)
--   cargo_confianza        personal eventual / de confianza (BOE II.A, portales)
--   candidato_local        electo municipal (BOE, resultados de la JEC)
--   autodeclarado          lo dice la propia persona en antena (clip o minuto):
--                          capa 'autodeclarado', nunca vínculo oficial
-- =============================================================================


CREATE TABLE contertulio_vinculo_050 (
    id                TEXT PRIMARY KEY,
    nombre            TEXT NOT NULL,
    tipo              TEXT NOT NULL CHECK (tipo IN ('parlamentario', 'gobierno', 'candidato',
                           'alto_cargo', 'designado_cortes', 'otro_nombramiento', 'partido', 'cargo', 'descrito_medio',
                           'representante_partido', 'sindicato_cargo', 'cargo_confianza', 'candidato_local', 'autodeclarado')),
    organizacion      TEXT,
    cargo             TEXT,
    fecha             TEXT,
    hasta             TEXT,
    nombre_en_fuente  TEXT,
    literal           TEXT,
    capa              TEXT NOT NULL CHECK (capa IN ('primaria', 'referencia', 'autodeclarado')),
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
INSERT INTO contertulio_vinculo_050 SELECT * FROM contertulio_vinculo;
DROP TABLE contertulio_vinculo;
ALTER TABLE contertulio_vinculo_050 RENAME TO contertulio_vinculo;
CREATE INDEX contertulio_vinculo_nombre ON contertulio_vinculo (nombre);
