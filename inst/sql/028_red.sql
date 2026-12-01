-- =============================================================================
-- 028_red.sql  —  RED: qué ha dicho quién de qué (ver notas/plan_red.md)
--
-- red_ente     diccionario de entes de Wikidata que se reconocen en los
--              textos: obras (cine, series, libros, discos, cuadros,
--              videojuegos), personas y conceptos (modelo/red/conceptos.csv)
-- red_nombre   cada forma de nombrarlos (etiqueta en español, alias o
--              expresión del concepto), normalizada, y cuántos entes la
--              comparten (más de uno: hace falta desempate)
-- red_mencion  cada fragmento literal en que una persona nombra un ente, con
--              su fuente, la regla que lo ha enlazado y su estado
--              (publicada | limbo, con motivo)
-- =============================================================================

CREATE TABLE red_ente (
    qid            TEXT PRIMARY KEY,
    clase          TEXT NOT NULL,
    etiqueta       TEXT NOT NULL,
    sitelinks      INTEGER,
    creadores      TEXT,
    anio           INTEGER,
    origen         TEXT NOT NULL,
    actualizado_en TEXT NOT NULL
);

CREATE TABLE red_nombre (
    qid          TEXT NOT NULL REFERENCES red_ente(qid),
    nombre       TEXT NOT NULL,
    nombre_norm  TEXT NOT NULL,
    tipo         TEXT NOT NULL CHECK (tipo IN ('etiqueta', 'alias', 'expresion')),
    n_entes      INTEGER NOT NULL DEFAULT 1,
    PRIMARY KEY (qid, nombre_norm)
);
CREATE INDEX idx_red_nombre_norm ON red_nombre(nombre_norm);

CREATE TABLE red_mencion (
    id                TEXT PRIMARY KEY,
    fuente_tipo       TEXT NOT NULL CHECK (fuente_tipo IN
                          ('transcripcion', 'intervencion', 'columna', 'wikiquote', 'publicacion', 'entrevista_prensa')),
    fuente_ref        TEXT NOT NULL,
    posicion          TEXT NOT NULL,
    hablante_id       TEXT REFERENCES ente(id),
    hablante_qid      TEXT,
    hablante_literal  TEXT,
    fecha             TEXT,
    qid               TEXT NOT NULL REFERENCES red_ente(qid),
    nombre_hallado    TEXT NOT NULL,
    regla             TEXT NOT NULL,
    estado            TEXT NOT NULL CHECK (estado IN ('publicada', 'limbo')),
    motivo            TEXT,
    fragmento         TEXT NOT NULL,
    contexto_antes    TEXT,
    contexto_despues  TEXT,
    url               TEXT,
    nivel             TEXT NOT NULL,
    version_reglas    TEXT NOT NULL,
    creado_en         TEXT NOT NULL,
    UNIQUE (fuente_tipo, fuente_ref, posicion, qid)
);
CREATE INDEX idx_red_mencion_hablante ON red_mencion(hablante_id, estado);
CREATE INDEX idx_red_mencion_qid      ON red_mencion(qid, estado);
