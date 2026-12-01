-- =============================================================================
-- 059_afirmacion_descartada.sql  —  aplicada por el principal 2026-11-11 (propuesta de hechos, asistente:claude); copia previa en data/copias/realidad_antes_059.sqlite
--
-- Estado «descartada» en afirmacion.estado: lo que no aporta (publicidad, deporte y
-- espectáculo, encuestas de voto, sucesos, cifras sin magnitud, fragmentos sin enunciado,
-- repeticiones exactas) se aparta con motivo y regla (regla:limpieza-v1,
-- modelo/afirmaciones/limpieza.csv, R/acervo.R::afirmaciones_limpiar). No se borra nada.
-- Solo amplía el CHECK de afirmacion.estado; las filas no cambian. Misma técnica que 054
-- (SQLite no altera un CHECK: se rehace la tabla). Hacer copia de la base antes: la tabla tiene ~40.000 filas.
-- Número 059 supuesto (la última es 058_eurodiputado_lista): renombrar si ya está ocupado.
-- =============================================================================

CREATE TABLE IF NOT EXISTS afirmacion_grupo (afirmacion_id TEXT PRIMARY KEY REFERENCES afirmacion(id),
    grupo TEXT NOT NULL, indicador TEXT, mes TEXT);
CREATE TEMP TABLE afirmacion_grupo_059 AS SELECT * FROM afirmacion_grupo;
DELETE FROM afirmacion_grupo;

CREATE TABLE afirmacion_059 (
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
                        'otra_magnitud', 'sin_dato_oficial', 'no_comprobable', 'descartada')),
    documento_id    TEXT REFERENCES acervo_documento(id),
    nota_contraste  TEXT,
    version_reglas  TEXT NOT NULL,
    creado_en       TEXT NOT NULL,
    contrastado_por TEXT,
    verificado_por  TEXT,
    verificado_en   TEXT,
    UNIQUE (origen_tipo, origen_id, literal)
);
INSERT INTO afirmacion_059 (id, origen_tipo, origen_id, fuente_id, quien_ente_id, quien_literal, t_inicio, literal, tipo,
                            cifras, marcas, nucleo, estado, documento_id, nota_contraste, version_reglas, creado_en,
                            contrastado_por, verificado_por, verificado_en)
    SELECT id, origen_tipo, origen_id, fuente_id, quien_ente_id, quien_literal, t_inicio, literal, tipo,
           cifras, marcas, nucleo, estado, documento_id, nota_contraste, version_reglas, creado_en,
           contrastado_por, verificado_por, verificado_en FROM afirmacion;
DROP TABLE afirmacion;
ALTER TABLE afirmacion_059 RENAME TO afirmacion;
CREATE INDEX idx_afirmacion_quien ON afirmacion(quien_ente_id);

INSERT INTO afirmacion_grupo SELECT * FROM afirmacion_grupo_059;
DROP TABLE afirmacion_grupo_059;
