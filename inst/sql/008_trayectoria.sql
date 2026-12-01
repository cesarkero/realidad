-- =============================================================================
-- 008_trayectoria.sql  —  Trayectoria declarada en la biografía oficial
--
-- Cada fila es un fragmento literal de la biografía que publica el Congreso
-- (campo BIOGRAFIA de sus datos abiertos), con los años que cita y un ámbito
-- asignado por reglas fijas (modelo/trayectoria/reglas.csv), nunca por un
-- modelo de lenguaje. regla_orden dice qué regla decidió; NULL = ninguna.
--
-- anios: rangos de años citados en el propio texto, "1983-1987;1988-1991".
-- 'publico' y 'partido' se suman como política; 'independiente' (cargo o
-- candidatura sin partido) se cuenta aparte.
-- Lo personal (estado civil, hijos) se guarda por fidelidad a la fuente pero
-- la vista pública lo excluye.
-- =============================================================================

CREATE TABLE trayectoria (
    id             TEXT PRIMARY KEY,
    ente_id        TEXT NOT NULL REFERENCES ente(id),
    fuente_id      TEXT NOT NULL REFERENCES fuente(id),
    orden          INTEGER NOT NULL,
    texto_literal  TEXT NOT NULL,
    anios          TEXT,
    ambito         TEXT NOT NULL CHECK (ambito IN ('publico', 'partido', 'independiente',
                        'profesional', 'sindical', 'formacion', 'personal', 'sin_clasificar')),
    regla_orden    INTEGER,
    creado_en      TEXT NOT NULL,
    UNIQUE (ente_id, orden)
);

CREATE INDEX trayectoria_ente ON trayectoria (ente_id);

CREATE VIEW v_publico_trayectoria AS
SELECT t.ente_id, t.orden, t.texto_literal, t.anios, t.ambito, t.regla_orden,
       f.url_original AS fuente_url
FROM trayectoria t
JOIN fuente f ON f.id = t.fuente_id
WHERE t.ambito <> 'personal';
