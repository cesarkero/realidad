-- 052_persona_estudio.sql (VERDAD, 2026-11-09; usuario: «es necesario documentar las historias de dónde
-- estudiaron las personas»). Historia de estudios: un centro por fila, con etapa, años si constan,
-- título, titularidad del centro y el texto literal de la fuente. La carga la hace
-- estudios_cargar(con, seco = FALSE) (R/estudios.R); la titularidad sale de reglas públicas
-- (modelo/verdad/estudios_*.csv, modelo/ratios/centros.csv). La lee RATIOS (índice de enseñanza pública).
CREATE TABLE IF NOT EXISTS persona_estudio (
    id               TEXT PRIMARY KEY,                    -- est_<sha1 16>
    ente_id          TEXT NOT NULL REFERENCES ente(id),
    centro           TEXT,                                -- nombre tal como sale en la fuente (o etiqueta de Wikidata)
    centro_qid       TEXT,                                -- QID del centro, si se identifica
    etapa            TEXT NOT NULL CHECK (etapa IN ('primaria', 'secundaria', 'bachillerato', 'escolar',
                         'fp', 'universidad', 'posgrado', 'otra')),   -- escolar: colegio sin etapa precisa
    desde            INTEGER,                             -- año
    hasta            INTEGER,                             -- año (un año suelto = fin o título)
    titulo           TEXT,                                -- «Licenciado en Derecho», P512…
    titularidad      TEXT NOT NULL DEFAULT 'no_consta' CHECK (titularidad IN ('publica', 'concertada',
                         'privada', 'privada_religiosa', 'no_consta')),
    titularidad_via  TEXT,                                -- regla o lista que la decide
    literal          TEXT NOT NULL,                       -- texto literal de la biografía, o la declaración P69
    capa             TEXT NOT NULL CHECK (capa IN ('primaria', 'referencia')),
    fuente_id        TEXT REFERENCES fuente(id),          -- biografía oficial archivada (capa primaria)
    trayectoria_id   TEXT,                                -- fila(s) de trayectoria («a|b» si se unió una abreviatura)
    url              TEXT,                                -- fuente oficial o https://www.wikidata.org/wiki/Q…#P69
    verificado_por   TEXT,                                -- persona que lo revisa (vacío: candidato)
    creado_por       TEXT NOT NULL,                       -- regla:estudios-bio-v1 | regla:estudios-wikidata-v1 | asistente:claude
    creado_en        TEXT NOT NULL
);
CREATE INDEX IF NOT EXISTS idx_persona_estudio_ente ON persona_estudio(ente_id);
CREATE INDEX IF NOT EXISTS idx_persona_estudio_centro ON persona_estudio(centro_qid);
