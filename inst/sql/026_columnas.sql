-- =============================================================================
-- 026_columnas.sql  —  OPINIÓN: todas las piezas de opinión firmadas
--
-- columna        cada pieza de las secciones de opinión de los medios (feeds
--                de modelo/obra/columnas_feeds.csv), firme quien firme:
--                columnistas, periodistas, tribunas de cargos públicos. Título,
--                entradilla del feed, firma literal, fecha y enlace; el texto
--                se lee en el original. El feed se archiva con su sha256.
-- columna_ente   personas de la base que nombra el título o la entradilla
--                (mismas claves de nombre que HOY)
-- columna.ente_id: la firma, si es una persona de la base (obra_prensa.R).
-- =============================================================================

CREATE TABLE columna (
    id            TEXT PRIMARY KEY,
    url           TEXT NOT NULL UNIQUE,
    medio         TEXT NOT NULL,
    feed_id       TEXT NOT NULL,
    autor         TEXT,
    ente_id       TEXT REFERENCES ente(id),
    titulo        TEXT NOT NULL,
    entradilla    TEXT,
    fecha         TEXT,
    ruta_xml      TEXT NOT NULL,
    sha256_xml    TEXT NOT NULL,
    descubierto_en TEXT NOT NULL
);
CREATE INDEX idx_columna_autor ON columna(autor);
CREATE INDEX idx_columna_fecha ON columna(fecha);

CREATE TABLE columna_ente (
    columna_id  TEXT NOT NULL REFERENCES columna(id),
    ente_id     TEXT NOT NULL REFERENCES ente(id),
    campo       TEXT NOT NULL CHECK (campo IN ('titulo', 'entradilla')),
    PRIMARY KEY (columna_id, ente_id, campo)
);
CREATE INDEX idx_columna_ente_ente ON columna_ente(ente_id);
