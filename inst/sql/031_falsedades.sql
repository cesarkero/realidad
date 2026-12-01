-- =============================================================================
-- 031_falsedades.sql  —  Acervo de falsedades de cada persona
--
-- falsedad         una afirmación de la persona (literal, con su fuente) que
--                  otras pruebas contradicen. Hoy: títulos académicos.
-- falsedad_prueba  cada prueba, con la frase literal que está en el documento
--                  archivado (se comprueba al guardarla):
--   propia         la persona lo admite (entrevista, rueda de prensa, red
--                  social, Diario de Sesiones; directa o citada por la prensa)
--   institucional  documento de una institución que lo contradice
--   prensa         un medio lo publica
--   biografia      cambio en una biografía oficial (indicio)
-- falsedad.estado, de más fuerte a más débil (ver notas/plan_titulos.md):
--   reconocida (hay prueba propia) · probada (institucional) ·
--   senalada (prensa de al menos dos medios distintos) · indicio
-- =============================================================================

CREATE TABLE falsedad (
    id                 TEXT PRIMARY KEY,
    ente_id            TEXT NOT NULL REFERENCES ente(id),
    tema               TEXT NOT NULL CHECK (tema IN ('titulo')),
    afirmacion         TEXT NOT NULL,
    afirmacion_fuente  TEXT NOT NULL,
    afirmacion_fecha   TEXT,
    estado             TEXT NOT NULL CHECK (estado IN ('reconocida', 'probada', 'senalada', 'indicio')),
    creado_por         TEXT NOT NULL,
    creado_en          TEXT NOT NULL,
    actualizado_en     TEXT NOT NULL,
    UNIQUE (ente_id, tema, afirmacion)
);

CREATE TABLE falsedad_prueba (
    id            TEXT PRIMARY KEY,
    falsedad_id   TEXT NOT NULL REFERENCES falsedad(id),
    tipo          TEXT NOT NULL CHECK (tipo IN ('propia', 'institucional', 'prensa', 'biografia')),
    literal       TEXT NOT NULL,
    quien         TEXT,
    medio         TEXT,
    fecha         TEXT,
    url           TEXT NOT NULL,
    fuente_id     TEXT REFERENCES fuente(id),
    sha256        TEXT NOT NULL,
    creado_en     TEXT NOT NULL,
    UNIQUE (falsedad_id, url, literal)
);
CREATE INDEX idx_falsedad_ente ON falsedad(ente_id);
