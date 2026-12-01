-- =============================================================================
-- 009_wikidata_ficha.sql  —  Complementos de la ficha desde Wikidata
--
-- Wikidata es un origen de REFERENCIA, no primario: se muestra separado de
-- la biografía oficial y siempre con enlace al elemento. Los datos se
-- guardan por QID al descargarse; solo se publican (vistas v_publico_*)
-- para entes cuyo wikidata_qid ha verificado una persona.
--
--   wd_imagen       foto (P18) con autoría y licencia de Wikimedia Commons
--   wd_enlace       web oficial (P856) y perfiles públicos (LinkedIn, X...)
--   wd_dato         datos sueltos (nacimiento P569, defunción P570)
--   wd_trayectoria  empleadores (P108), ocupación (P106), estudios (P69)
-- =============================================================================

CREATE TABLE wd_imagen (
    qid            TEXT PRIMARY KEY,
    archivo        TEXT NOT NULL,
    url_pagina     TEXT NOT NULL,
    url_miniatura  TEXT,
    autor          TEXT,
    licencia       TEXT,
    licencia_url   TEXT,
    ruta_local     TEXT,
    sha256         TEXT,
    capturado_en   TEXT NOT NULL
);

CREATE TABLE wd_enlace (
    qid        TEXT NOT NULL,
    propiedad  TEXT NOT NULL,
    tipo       TEXT NOT NULL,
    url        TEXT NOT NULL,
    PRIMARY KEY (qid, propiedad, url)
);

CREATE TABLE wd_dato (
    qid        TEXT NOT NULL,
    propiedad  TEXT NOT NULL,
    valor      TEXT NOT NULL,
    PRIMARY KEY (qid, propiedad, valor)
);

CREATE TABLE wd_trayectoria (
    qid           TEXT NOT NULL,
    propiedad     TEXT NOT NULL,
    item_qid      TEXT NOT NULL,
    etiqueta      TEXT NOT NULL,
    desde         TEXT,
    hasta         TEXT,
    ambito        TEXT NOT NULL,
    regla_orden   INTEGER,
    referencias   INTEGER NOT NULL DEFAULT 0,
    PRIMARY KEY (qid, propiedad, item_qid, desde)
);

CREATE VIEW v_publico_imagen AS
SELECT e.id AS ente_id, i.qid, i.url_miniatura, i.url_pagina, i.autor, i.licencia, i.licencia_url
FROM wd_imagen i JOIN ente e ON e.wikidata_qid = i.qid;

CREATE VIEW v_publico_enlace AS
SELECT e.id AS ente_id, l.qid, l.propiedad, l.tipo, l.url
FROM wd_enlace l JOIN ente e ON e.wikidata_qid = l.qid;

CREATE VIEW v_publico_wd_trayectoria AS
SELECT e.id AS ente_id, t.qid, t.propiedad, t.item_qid, t.etiqueta, t.desde, t.hasta,
       t.ambito, t.regla_orden, t.referencias
FROM wd_trayectoria t JOIN ente e ON e.wikidata_qid = t.qid;

CREATE VIEW v_publico_wd_dato AS
SELECT e.id AS ente_id, d.qid, d.propiedad, d.valor
FROM wd_dato d JOIN ente e ON e.wikidata_qid = d.qid;
