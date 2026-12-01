-- =============================================================================
-- 022_vinculos.sql  —  Vínculos documentados de los contertulios
--
-- Cada fila es un hecho de una fuente que relaciona a un contertulio habitual
-- (por el nombre con que lo publica el programa) con un partido o un gobierno:
-- puesto en una lista electoral, nombramiento o cese en el BOE, escaño...
-- Lo escribe vinculos_contertulios() (R/vinculos.R) con reglas fijas.
--
-- capa:   'primaria' (BOE, Congreso, Senado) o 'referencia' (Wikidata),
--         que nunca se mezclan en los recuentos.
-- estado: 'documentado' (la regla de nombres basta o hay segundo dato) o
--         'ambiguo' (nombre frecuente sin segundo dato: se enseña como tal y
--         no cuenta). motivo dice qué regla decidió.
-- tipo:   parlamentario, gobierno, candidato, alto_cargo, designado_cortes,
--         otro_nombramiento (no cuenta), partido y cargo (referencia).
-- =============================================================================

CREATE TABLE contertulio_vinculo (
    id                TEXT PRIMARY KEY,
    nombre            TEXT NOT NULL,
    tipo              TEXT NOT NULL CHECK (tipo IN ('parlamentario', 'gobierno', 'candidato',
                           'alto_cargo', 'designado_cortes', 'otro_nombramiento', 'partido', 'cargo')),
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

CREATE INDEX contertulio_vinculo_nombre ON contertulio_vinculo (nombre);
