-- =============================================================================
-- 067_afirmacion_estados_tipo.sql — principal, 2026-11-20 (usuario: «Sí, con copia previa»). Propuesta del agente contraste
-- (notas/propuesta_migracion_prensa.sql) más el tipo «hecho» del agente hechos.
-- Amplía dos CHECK de afirmacion; las filas no cambian:
--   estado: + coincide_prensa, no_coincide_prensa (regla:prensa-v1) y coincide_fuente_citada, no_coincide_fuente_citada.
--   tipo:   + hecho (acción concreta sin cifra: «vendió el edificio…»; hasta ahora iba como «dato»).
-- SQLite no altera un CHECK: se rehace la tabla (técnica de 059). Las tablas que apuntan a afirmacion (afirmacion_grupo y
-- contraste_cifra) se copian aparte y se reponen, porque con las claves ajenas activas el DROP borraría o fallaría.
-- Copia previa de la base: data-raw/_copias/2026-11-20_migracion_067/realidad_antes_067.sqlite (se borra tras comprobar).
-- Deshacer: restaurar esa copia (perdiendo lo escrito después) o rehacer la tabla con los CHECK de antes.
-- =============================================================================
CREATE TEMP TABLE afirmacion_grupo_067 AS SELECT * FROM afirmacion_grupo;
CREATE TEMP TABLE contraste_cifra_067 AS SELECT * FROM contraste_cifra;
DELETE FROM afirmacion_grupo;
DELETE FROM contraste_cifra;

CREATE TABLE afirmacion_067 (
    id              TEXT PRIMARY KEY,
    origen_tipo     TEXT NOT NULL CHECK (origen_tipo IN ('transcripcion', 'intervencion', 'comentario_yt', 'publicacion')),
    origen_id       TEXT NOT NULL,
    fuente_id       TEXT REFERENCES fuente(id),
    quien_ente_id   TEXT REFERENCES ente(id),
    quien_literal   TEXT,
    t_inicio        REAL,
    literal         TEXT NOT NULL,
    tipo            TEXT NOT NULL CHECK (tipo IN ('dato', 'prediccion', 'mensaje', 'propuesta', 'hecho')),
    cifras          TEXT,
    marcas          TEXT,
    nucleo          TEXT,
    estado          TEXT NOT NULL DEFAULT 'pendiente' CHECK (estado IN ('pendiente', 'coincide', 'no_coincide',
                        'otra_magnitud', 'sin_dato_oficial', 'no_comprobable', 'descartada',
                        'coincide_prensa', 'no_coincide_prensa', 'coincide_fuente_citada', 'no_coincide_fuente_citada')),
    documento_id    TEXT REFERENCES acervo_documento(id),
    nota_contraste  TEXT,
    version_reglas  TEXT NOT NULL,
    creado_en       TEXT NOT NULL,
    contrastado_por TEXT,
    verificado_por  TEXT,
    verificado_en   TEXT,
    UNIQUE (origen_tipo, origen_id, literal)
);
INSERT INTO afirmacion_067 (id, origen_tipo, origen_id, fuente_id, quien_ente_id, quien_literal, t_inicio, literal, tipo,
                            cifras, marcas, nucleo, estado, documento_id, nota_contraste, version_reglas, creado_en,
                            contrastado_por, verificado_por, verificado_en)
    SELECT id, origen_tipo, origen_id, fuente_id, quien_ente_id, quien_literal, t_inicio, literal, tipo,
           cifras, marcas, nucleo, estado, documento_id, nota_contraste, version_reglas, creado_en,
           contrastado_por, verificado_por, verificado_en FROM afirmacion;
DROP TABLE afirmacion;
ALTER TABLE afirmacion_067 RENAME TO afirmacion;
CREATE INDEX idx_afirmacion_quien ON afirmacion(quien_ente_id);

INSERT INTO afirmacion_grupo SELECT * FROM afirmacion_grupo_067;
INSERT INTO contraste_cifra SELECT * FROM contraste_cifra_067;
DROP TABLE afirmacion_grupo_067;
DROP TABLE contraste_cifra_067;
