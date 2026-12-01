-- =============================================================================
-- 005_votaciones.sql  —  Votaciones nominales del Congreso
--
-- Una votación (con su resultado agregado) y el voto de cada diputado. Es la
-- otra mitad de VERDAD: lo que alguien dijo frente a lo que votó.
-- Fuente: el JSON oficial de cada votación (datos abiertos del Congreso).
-- =============================================================================

CREATE TABLE votacion (
    id                TEXT PRIMARY KEY,
    clave_externa     TEXT NOT NULL UNIQUE,
    fuente_id         TEXT NOT NULL REFERENCES fuente(id),
    legislatura       TEXT NOT NULL,
    sesion            INTEGER,
    numero            INTEGER,
    fecha             TEXT,
    titulo            TEXT,
    texto_expediente  TEXT,
    titulo_subgrupo   TEXT,
    texto_subgrupo    TEXT,
    asentimiento      TEXT,
    presentes         INTEGER,
    a_favor           INTEGER,
    en_contra         INTEGER,
    abstenciones      INTEGER,
    no_votan          INTEGER,
    creado_por        TEXT NOT NULL,
    creado_en         TEXT NOT NULL
);

CREATE INDEX idx_votacion_fecha ON votacion(fecha);

-- ente_id puede faltar si el nombre de la votación no casa con ningún
-- diputado cargado: se conserva el literal para revisarlo.
CREATE TABLE voto (
    votacion_id        TEXT NOT NULL REFERENCES votacion(id),
    diputado_literal   TEXT NOT NULL,
    ente_id            TEXT REFERENCES ente(id),
    asiento            TEXT,
    grupo              TEXT,
    voto               TEXT NOT NULL CHECK (voto IN ('Sí', 'No', 'Abstención', 'No vota')),
    PRIMARY KEY (votacion_id, diputado_literal)
);

CREATE INDEX idx_voto_ente ON voto(ente_id);
