-- =============================================================================
-- 053_trayectoria_publicacion.sql — ámbito «publicacion» en trayectoria (2026-11-10)
-- Usuario: «sí a todo» (publicaciones fuera de la experiencia profesional; regla 9
-- de modelo/trayectoria/reglas.csv). Propuesta del subagente VERDAD; db_migrar() ya
-- envuelve en transacción, así que van fuera PRAGMA/BEGIN/COMMIT.
-- =============================================================================
-- las vistas que nombran trayectoria se quitan y se vuelven a crear igual (si no, el RENAME falla)
DROP VIEW IF EXISTS v_publico_wd_trayectoria;
DROP VIEW IF EXISTS v_publico_trayectoria;
CREATE TABLE trayectoria_nueva (
    id             TEXT PRIMARY KEY,
    ente_id        TEXT NOT NULL REFERENCES ente(id),
    fuente_id      TEXT NOT NULL REFERENCES fuente(id),
    orden          INTEGER NOT NULL,
    texto_literal  TEXT NOT NULL,
    anios          TEXT,
    ambito         TEXT NOT NULL CHECK (ambito IN ('publico', 'partido', 'independiente',
                        'profesional', 'sindical', 'formacion', 'distincion', 'publicacion', 'personal', 'sin_clasificar')),
    regla_orden    INTEGER,
    creado_en      TEXT NOT NULL,
    UNIQUE (ente_id, orden)
);
INSERT INTO trayectoria_nueva SELECT id, ente_id, fuente_id, orden, texto_literal, anios, ambito, regla_orden, creado_en FROM trayectoria;
DROP TABLE trayectoria;
ALTER TABLE trayectoria_nueva RENAME TO trayectoria;
CREATE INDEX trayectoria_ente ON trayectoria (ente_id);
CREATE VIEW v_publico_wd_trayectoria AS
SELECT e.id AS ente_id, t.qid, t.propiedad, t.item_qid, t.etiqueta, t.desde, t.hasta,
       t.ambito, t.regla_orden, t.referencias
FROM wd_trayectoria t JOIN ente e ON e.wikidata_qid = t.qid;
CREATE VIEW v_publico_trayectoria AS
SELECT t.ente_id, t.orden, t.texto_literal, t.anios, t.ambito, t.regla_orden,
       f.url_original AS fuente_url
FROM trayectoria t
JOIN fuente f ON f.id = t.fuente_id
WHERE t.ambito <> 'personal';
