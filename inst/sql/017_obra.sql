-- =============================================================================
-- 017_obra.sql  —  Obra: libros, publicaciones, ponencias de cada persona
--
-- obra: un registro bibliográfico tal y como lo publica la fuente (catálogo de
--   la Biblioteca Nacional de España por SRU; más adelante Dialnet y
--   Wikidata). Título, editorial, año e ISBN son literales del registro MARC.
--   rol: papel de la persona según el propio registro (autor, prologuista,
--   entrevistador, director de la publicación…).
--   coincidencia: cómo se enlazó con la persona.
--     encabezamiento  su nombre en forma de catálogo («Apellidos, Nombre», el
--                     que publica el Congreso) figura tal cual como autor o
--                     colaborador del registro;
--     apellido_nacimiento  el catálogo lo tiene con un solo apellido
--                     («Sánchez, Pedro») y su año de nacimiento en el registro
--                     coincide con el de Wikidata: dos fuentes que concuerdan;
--     ambiguo         fechas de vida distintas para el mismo nombre, o que
--                     contradicen a Wikidata (homónimos): no se publica.
--   estado: candidata (se publica avisando de que es coincidencia de nombre),
--     confirmada (una persona lo comprobó) o descartada (no es suya).
--   El XML bruto de cada consulta se archiva con su sha256 en data-raw/OBRA/.
-- =============================================================================

CREATE TABLE obra (
    id              TEXT PRIMARY KEY,
    ente_id         TEXT NOT NULL REFERENCES ente(id),
    fuente          TEXT NOT NULL CHECK (fuente IN ('bne', 'dialnet', 'wikidata')),
    registro        TEXT NOT NULL,
    tipo            TEXT,
    titulo          TEXT NOT NULL,
    anio            TEXT,
    editorial       TEXT,
    lugar           TEXT,
    isbn            TEXT,
    rol             TEXT,
    nombre_registro TEXT,
    fechas_registro TEXT,
    coincidencia    TEXT NOT NULL CHECK (coincidencia IN ('encabezamiento', 'apellido_nacimiento', 'ambiguo')),
    estado          TEXT NOT NULL DEFAULT 'candidata' CHECK (estado IN ('candidata', 'confirmada', 'descartada')),
    url             TEXT,
    ruta_xml        TEXT NOT NULL,
    sha256_xml      TEXT NOT NULL,
    descubierto_en  TEXT NOT NULL,
    revisado_por    TEXT,
    revisado_en     TEXT,
    UNIQUE (ente_id, fuente, registro)
);

CREATE INDEX idx_obra_ente ON obra (ente_id);
