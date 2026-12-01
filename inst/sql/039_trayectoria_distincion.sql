-- =============================================================================
-- 039_trayectoria_distincion.sql  —  Ámbito «distincion» en la trayectoria
--
-- Premios, condecoraciones, órdenes y títulos honoríficos que cita la
-- biografía oficial («Premio Extraordinario de Licenciatura», «Gran Cruz de
-- la Orden…»). No son experiencia: no suman años ni cuentan como profesión.
-- La regla está en modelo/trayectoria/reglas.csv.
-- =============================================================================

DROP VIEW v_publico_trayectoria;

CREATE TABLE trayectoria_nueva (
    id             TEXT PRIMARY KEY,
    ente_id        TEXT NOT NULL REFERENCES ente(id),
    fuente_id      TEXT NOT NULL REFERENCES fuente(id),
    orden          INTEGER NOT NULL,
    texto_literal  TEXT NOT NULL,
    anios          TEXT,
    ambito         TEXT NOT NULL CHECK (ambito IN ('publico', 'partido', 'independiente',
                        'profesional', 'sindical', 'formacion', 'distincion', 'personal', 'sin_clasificar')),
    regla_orden    INTEGER,
    creado_en      TEXT NOT NULL,
    UNIQUE (ente_id, orden)
);
INSERT INTO trayectoria_nueva SELECT * FROM trayectoria;
DROP TABLE trayectoria;
ALTER TABLE trayectoria_nueva RENAME TO trayectoria;
CREATE INDEX trayectoria_ente ON trayectoria (ente_id);

CREATE VIEW v_publico_trayectoria AS
SELECT t.ente_id, t.orden, t.texto_literal, t.anios, t.ambito, t.regla_orden,
       f.url_original AS fuente_url
FROM trayectoria t
JOIN fuente f ON f.id = t.fuente_id
WHERE t.ambito <> 'personal';
