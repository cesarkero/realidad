-- =============================================================================
-- 023_datos_personales.sql  —  Nacimiento y foto según las fichas oficiales
--
-- Fuentes PRIMARIAS (no Wikidata): ficha de diputado de congreso.es, ficha
-- XML de datos abiertos del Senado y biografías de La Moncloa. Cada ficha se
-- archiva y se registra en `fuente` con su sha256 (R/fichas_oficiales.R).
--
--   persona_nacimiento  fecha (y lugar, si lo publica) por persona y fuente
--   persona_foto        foto oficial por persona, fuente y clave (legislatura
--                       «L15», o «gobierno» en La Moncloa), con
--                       las condiciones de reutilización del sitio:
--                         permitida     se guarda copia local y se publica
--                         dudosa        solo se guarda el enlace
--                         no_permitida  solo se guarda el enlace
--   congreso_ficha      códigos de diputado (codParlamentario) por
--                       legislatura, del buscador oficial de congreso.es
--
-- v_nacimiento_oficial: una fila por persona; manda la fecha completa y, a
--   igual precisión, Congreso > Senado > La Moncloa.
-- v_publico_foto_oficial: una foto reutilizable por persona (la más reciente
--   del Congreso; si no hay, La Moncloa). La identidad sale de los propios
--   registros oficiales, no de un QID: no espera a la verificación humana.
-- =============================================================================

CREATE TABLE persona_nacimiento (
    ente_id       TEXT NOT NULL REFERENCES ente(id),
    sistema       TEXT NOT NULL CHECK (sistema IN ('congreso', 'senado', 'moncloa')),
    fecha         TEXT NOT NULL,
    precision     TEXT NOT NULL CHECK (precision IN ('dia', 'anio')),
    lugar         TEXT,
    literal       TEXT NOT NULL,
    fuente_id     TEXT NOT NULL REFERENCES fuente(id),
    capturado_en  TEXT NOT NULL,
    PRIMARY KEY (ente_id, sistema)
);

CREATE TABLE persona_foto (
    ente_id          TEXT NOT NULL REFERENCES ente(id),
    sistema          TEXT NOT NULL CHECK (sistema IN ('congreso', 'senado', 'moncloa')),
    clave            TEXT NOT NULL,
    url              TEXT NOT NULL,
    url_pagina       TEXT,
    autor            TEXT,
    reutilizacion    TEXT NOT NULL CHECK (reutilizacion IN ('permitida', 'dudosa', 'no_permitida')),
    condiciones      TEXT NOT NULL,
    condiciones_url  TEXT NOT NULL,
    ruta_local       TEXT,
    sha256           TEXT,
    fuente_id        TEXT REFERENCES fuente(id),
    capturado_en     TEXT NOT NULL,
    PRIMARY KEY (ente_id, sistema, clave)
);

CREATE TABLE congreso_ficha (
    legislatura        TEXT NOT NULL,
    cod_parlamentario  INTEGER NOT NULL,
    literal            TEXT NOT NULL,
    ente_id            TEXT REFERENCES ente(id),
    url_ficha          TEXT NOT NULL,
    resultado          TEXT,
    capturado_en       TEXT,
    PRIMARY KEY (legislatura, cod_parlamentario)
);

CREATE INDEX idx_congreso_ficha_ente ON congreso_ficha(ente_id);

CREATE VIEW v_nacimiento_oficial AS
SELECT ente_id, fecha, precision, lugar, sistema, fuente_id FROM (
    SELECT n.*, ROW_NUMBER() OVER (PARTITION BY ente_id ORDER BY
               CASE precision WHEN 'dia' THEN 0 ELSE 1 END,
               CASE sistema WHEN 'congreso' THEN 0 WHEN 'senado' THEN 1 ELSE 2 END) AS rk
    FROM persona_nacimiento n)
WHERE rk = 1;

CREATE VIEW v_publico_foto_oficial AS
SELECT ente_id, sistema, clave, url, url_pagina, autor, condiciones, condiciones_url,
       ruta_local, sha256, capturado_en FROM (
    SELECT f.*, ROW_NUMBER() OVER (PARTITION BY ente_id ORDER BY
               CASE sistema WHEN 'congreso' THEN 0 ELSE 1 END, clave DESC) AS rk
    FROM persona_foto f
    WHERE reutilizacion = 'permitida' AND ruta_local IS NOT NULL)
WHERE rk = 1;
