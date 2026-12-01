-- =============================================================================
-- 004_intervenciones.sql  —  Intervenciones parlamentarias y propuestas de
--                            identificador
--
-- intervencion: materia prima. Un turno de palabra registrado oficialmente
-- (orador, órgano, iniciativa, hora, página del Diario de Sesiones, vídeo).
-- El texto se extrae del PDF oficial con reglas fijas, nunca con modelos.
-- No es contenido publicable por sí mismo: las declaraciones (frases
-- concretas) se crean a partir de aquí y pasan por verificación.
--
-- identificador_propuesta: emparejamientos automáticos (p.ej. persona ↔
-- Wikidata) pendientes de revisión humana. Solo al verificarse pasan a
-- ente_identificador / ente.wikidata_qid.
-- =============================================================================

CREATE TABLE intervencion (
    id                 TEXT PRIMARY KEY,
    clave_externa      TEXT NOT NULL UNIQUE,
    fuente_id          TEXT NOT NULL REFERENCES fuente(id),
    hablante_id        TEXT REFERENCES ente(id),
    orador_literal     TEXT NOT NULL,
    cargo              TEXT,
    organo             TEXT,
    sesion             TEXT,
    hora_inicio        TEXT,
    hora_fin           TEXT,
    pagina             INTEGER,
    tipo_intervencion  TEXT,
    url_video          TEXT,
    url_diferido       TEXT,
    url_texto          TEXT,
    texto              TEXT,
    texto_origen       TEXT CHECK (texto_origen IN ('pdf_oficial')),
    texto_extraido_en  TEXT,
    creado_por         TEXT NOT NULL,
    creado_en          TEXT NOT NULL
);

CREATE INDEX idx_intervencion_hablante ON intervencion(hablante_id);
CREATE INDEX idx_intervencion_fuente   ON intervencion(fuente_id);
CREATE INDEX idx_intervencion_sesion   ON intervencion(sesion);

-- Un turno de palabra puede tratar varias iniciativas a la vez (debates
-- acumulados): el índice oficial repite la intervención una vez por iniciativa.
CREATE TABLE intervencion_iniciativa (
    intervencion_id    TEXT NOT NULL REFERENCES intervencion(id),
    num_expediente     TEXT NOT NULL,
    supertipo          TEXT,
    tipo_iniciativa    TEXT,
    objeto_iniciativa  TEXT,
    autor              TEXT,
    fase               TEXT,
    PRIMARY KEY (intervencion_id, num_expediente)
);

CREATE INDEX idx_iniciativa_expediente ON intervencion_iniciativa(num_expediente);

-- Una declaración puede nacer de una intervención (cita verificada dentro de ella).
ALTER TABLE declaracion ADD COLUMN intervencion_id TEXT REFERENCES intervencion(id);

CREATE TABLE identificador_propuesta (
    id              TEXT PRIMARY KEY,
    ente_id         TEXT NOT NULL REFERENCES ente(id),
    sistema         TEXT NOT NULL,
    valor           TEXT NOT NULL,
    metodo          TEXT NOT NULL,
    puntuacion      REAL,
    detalle         TEXT,
    estado          TEXT NOT NULL DEFAULT 'candidata' CHECK (estado IN
                         ('candidata', 'verificada', 'descartada')),
    verificado_por  TEXT,
    verificado_en   TEXT,
    creado_por      TEXT NOT NULL,
    creado_en       TEXT NOT NULL,
    UNIQUE (ente_id, sistema, valor),
    CHECK (estado <> 'verificada' OR verificado_por IS NOT NULL)
);
