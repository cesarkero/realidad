-- =============================================================================
-- 054_afirmacion_propuesta.sql  —  Tipo de afirmación «propuesta» (2026-11-10)
--
-- Usuario: «en campaña es importante detectar las propuestas … en azul, la
-- etiqueta "Propuesta"». Regla pública: modelo/afirmaciones/tipo_propuesta.csv
-- (regla:propuesta-v1). Solo amplía el CHECK de afirmacion.tipo; las filas no
-- cambian. SQLite no altera un CHECK: se rehace la tabla (como en 050).
-- afirmacion_grupo apunta a afirmacion(id): se guarda y se repone para que el
-- DROP no choque con la clave foránea (la tabla se rehace en cada tanda).
-- =============================================================================

CREATE TABLE IF NOT EXISTS afirmacion_grupo (afirmacion_id TEXT PRIMARY KEY REFERENCES afirmacion(id),
    grupo TEXT NOT NULL, indicador TEXT, mes TEXT);
CREATE TEMP TABLE afirmacion_grupo_054 AS SELECT * FROM afirmacion_grupo;
DELETE FROM afirmacion_grupo;

CREATE TABLE afirmacion_054 (
    id              TEXT PRIMARY KEY,
    origen_tipo     TEXT NOT NULL CHECK (origen_tipo IN ('transcripcion', 'intervencion', 'comentario_yt', 'publicacion')),
    origen_id       TEXT NOT NULL,
    fuente_id       TEXT REFERENCES fuente(id),
    quien_ente_id   TEXT REFERENCES ente(id),
    quien_literal   TEXT,
    t_inicio        REAL,
    literal         TEXT NOT NULL,
    tipo            TEXT NOT NULL CHECK (tipo IN ('dato', 'prediccion', 'mensaje', 'propuesta')),
    cifras          TEXT,
    marcas          TEXT,
    nucleo          TEXT,
    estado          TEXT NOT NULL DEFAULT 'pendiente' CHECK (estado IN ('pendiente', 'coincide', 'no_coincide',
                        'otra_magnitud', 'sin_dato_oficial', 'no_comprobable')),
    documento_id    TEXT REFERENCES acervo_documento(id),
    nota_contraste  TEXT,
    version_reglas  TEXT NOT NULL,
    creado_en       TEXT NOT NULL,
    contrastado_por TEXT,
    verificado_por  TEXT,
    verificado_en   TEXT,
    UNIQUE (origen_tipo, origen_id, literal)
);
INSERT INTO afirmacion_054 (id, origen_tipo, origen_id, fuente_id, quien_ente_id, quien_literal, t_inicio, literal, tipo,
                            cifras, marcas, nucleo, estado, documento_id, nota_contraste, version_reglas, creado_en,
                            contrastado_por, verificado_por, verificado_en)
    SELECT id, origen_tipo, origen_id, fuente_id, quien_ente_id, quien_literal, t_inicio, literal, tipo,
           cifras, marcas, nucleo, estado, documento_id, nota_contraste, version_reglas, creado_en,
           contrastado_por, verificado_por, verificado_en FROM afirmacion;
DROP TABLE afirmacion;
ALTER TABLE afirmacion_054 RENAME TO afirmacion;
CREATE INDEX idx_afirmacion_quien ON afirmacion(quien_ente_id);

INSERT INTO afirmacion_grupo SELECT * FROM afirmacion_grupo_054;
DROP TABLE afirmacion_grupo_054;
