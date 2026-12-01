-- =============================================================================
-- 036_intereses.sql  —  Declaraciones de Intereses Económicos del Congreso
--
-- Código de Conducta de las Cortes Generales (art. 4), desde la XIV. Cada
-- declaración es un PDF escaneado; su apartado I recoge las «Actividades
-- desarrolladas en los cinco años anteriores a la obtención del mandato»
-- (período, empleador, sector, descripción).
-- interes_declaracion  cada PDF, archivado con su sha256
-- interes_actividad    cada fila del apartado I, leída por OCR (tesseract)
-- =============================================================================

CREATE TABLE interes_declaracion (
    id            TEXT PRIMARY KEY,
    ente_id       TEXT NOT NULL REFERENCES ente(id),
    legislatura   TEXT NOT NULL,
    url           TEXT NOT NULL UNIQUE,
    fecha         TEXT,
    fuente_id     TEXT REFERENCES fuente(id),
    sha256        TEXT,
    ruta          TEXT,
    ocr_en        TEXT,
    ocr_estado    TEXT CHECK (ocr_estado IN ('leida', 'sin_tabla', 'error')),
    creado_en     TEXT NOT NULL
);

CREATE TABLE interes_actividad (
    id              TEXT PRIMARY KEY,
    declaracion_id  TEXT NOT NULL REFERENCES interes_declaracion(id),
    ente_id         TEXT NOT NULL REFERENCES ente(id),
    fila            INTEGER NOT NULL,
    periodo         TEXT,
    empleador       TEXT,
    sector          TEXT,
    descripcion     TEXT,
    confianza       REAL,
    version_reglas  TEXT NOT NULL,
    creado_en       TEXT NOT NULL
);
CREATE INDEX idx_interes_actividad_ente ON interes_actividad(ente_id);
