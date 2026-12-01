-- =============================================================================
-- 034_titulo_boe_ejercicio.sql  —  El BOE también prueba el ejercicio de una
-- profesión de cuerpo (registradores, notarios, jueces…)
--
-- titulo_boe.tipo añade:
--   ejercicio     documento que la sitúa ejerciendo en un cuerpo cuyo acceso
--                 exige título: destino o concurso, servicios especiales,
--                 excedencia, reingreso, o una resolución en la que actúa como
--                 tal («el registrador Mercantil V de Madrid, don …»)
-- =============================================================================

CREATE TABLE titulo_boe_nueva (
    id              TEXT PRIMARY KEY,
    ente_id         TEXT NOT NULL REFERENCES ente(id),
    tipo            TEXT NOT NULL CHECK (tipo IN ('extravio', 'funcionario', 'ejercicio')),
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
INSERT INTO titulo_boe_nueva SELECT * FROM titulo_boe;
DROP TABLE titulo_boe;
ALTER TABLE titulo_boe_nueva RENAME TO titulo_boe;
CREATE INDEX idx_titulo_boe_ente ON titulo_boe(ente_id);
