-- =============================================================================
-- 020_obra_ampliada.sql  —  Obra: columnas, artículos y otras fuentes
--
-- Rehace `obra` (SQLite no cambia un CHECK) para admitir más fuentes y formas
-- de enlace, sin perder filas:
--   fuente: bne | prensa (columnas y tribunas de opinión, por la firma del
--           feed del medio) | openalex (artículos académicos) | wikidata
--           (obras de las que figura como autor o creador) | dialnet
--   coincidencia, además de las de la BNE:
--     nombre_completo  la firma es su nombre y sus dos apellidos;
--     nombre_corto     la firma es nombre y primer apellido, y nadie más en la
--                      base se llama así (se publica avisando);
--     orcid / qid      por su identificador ORCID o de Wikidata (verificado).
--   fecha: fecha completa cuando la fuente la da (columnas).
-- =============================================================================

CREATE TABLE obra_nueva (
    id              TEXT PRIMARY KEY,
    ente_id         TEXT NOT NULL REFERENCES ente(id),
    fuente          TEXT NOT NULL CHECK (fuente IN ('bne', 'prensa', 'openalex', 'wikidata', 'dialnet')),
    registro        TEXT NOT NULL,
    tipo            TEXT,
    titulo          TEXT NOT NULL,
    anio            TEXT,
    fecha           TEXT,
    editorial       TEXT,
    lugar           TEXT,
    isbn            TEXT,
    rol             TEXT,
    nombre_registro TEXT,
    fechas_registro TEXT,
    coincidencia    TEXT NOT NULL CHECK (coincidencia IN ('encabezamiento', 'apellido_nacimiento', 'ambiguo',
                                                          'nombre_completo', 'nombre_corto', 'orcid', 'qid')),
    estado          TEXT NOT NULL DEFAULT 'candidata' CHECK (estado IN ('candidata', 'confirmada', 'descartada')),
    url             TEXT,
    ruta_xml        TEXT NOT NULL,
    sha256_xml      TEXT NOT NULL,
    descubierto_en  TEXT NOT NULL,
    revisado_por    TEXT,
    revisado_en     TEXT,
    UNIQUE (ente_id, fuente, registro)
);

INSERT INTO obra_nueva (id, ente_id, fuente, registro, tipo, titulo, anio, editorial, lugar, isbn, rol,
                        nombre_registro, fechas_registro, coincidencia, estado, url, ruta_xml, sha256_xml,
                        descubierto_en, revisado_por, revisado_en)
SELECT id, ente_id, fuente, registro, tipo, titulo, anio, editorial, lugar, isbn, rol,
       nombre_registro, fechas_registro, coincidencia, estado, url, ruta_xml, sha256_xml,
       descubierto_en, revisado_por, revisado_en FROM obra;

DROP TABLE obra;
ALTER TABLE obra_nueva RENAME TO obra;
CREATE INDEX idx_obra_ente ON obra (ente_id);
CREATE INDEX idx_obra_fecha ON obra (fuente, fecha);
