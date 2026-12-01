-- =============================================================================
-- 030_titulos_boe.sql  —  Pruebas de títulos universitarios en el BOE
--
-- titulo_boe_consulta  cada persona buscada en el BOE (para no repetir)
-- titulo_boe           cada documento del BOE que nombra a la persona y prueba
--                      un título (ver notas/plan_titulos.md):
--   extravio      anuncio de extravío de su título (sección V): prueba directa
--   funcionario   nombramiento como funcionario de carrera (sección II) de un
--                 cuerpo cuyo acceso exige título (modelo/titulos/cuerpos.csv)
--   estado: documentado | ambiguo (con motivo: homónimos, edad, cuerpo sin regla)
-- =============================================================================

CREATE TABLE titulo_boe_consulta (
    ente_id        TEXT PRIMARY KEY REFERENCES ente(id),
    nombre_buscado TEXT NOT NULL,
    homonimos_ine  REAL,
    resultados     INTEGER NOT NULL,
    consultado_en  TEXT NOT NULL
);

CREATE TABLE titulo_boe (
    id              TEXT PRIMARY KEY,
    ente_id         TEXT NOT NULL REFERENCES ente(id),
    tipo            TEXT NOT NULL CHECK (tipo IN ('extravio', 'funcionario')),
    boe_id          TEXT NOT NULL,
    fecha           TEXT,
    titulo_doc      TEXT,
    titulo_academico TEXT,
    cuerpo          TEXT,
    exige           TEXT,
    literal         TEXT,
    estado          TEXT NOT NULL CHECK (estado IN ('documentado', 'ambiguo')),
    motivo          TEXT,
    fuente_id       TEXT REFERENCES fuente(id),
    url             TEXT NOT NULL,
    version_reglas  TEXT NOT NULL,
    creado_en       TEXT NOT NULL,
    UNIQUE (ente_id, boe_id)
);
CREATE INDEX idx_titulo_boe_ente ON titulo_boe(ente_id);
