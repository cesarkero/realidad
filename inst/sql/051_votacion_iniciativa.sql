-- 051_votacion_iniciativa.sql (VERDAD, 2026-11-09; usuario: «haz todo eso»): iniciativa a la que corresponde cada votación
-- nominal, leída del sumario del Diario de Sesiones del Pleno («— Título. (Número
-- de expediente 162/000167)»), casada por legislatura, sesión (la misma o hasta
-- dos anteriores: las mociones se votan en la sesión siguiente) y palabras del título.
CREATE TABLE IF NOT EXISTS votacion_iniciativa (
    votacion_id     TEXT PRIMARY KEY REFERENCES votacion(id),
    legislatura     TEXT NOT NULL,
    num_expediente  TEXT NOT NULL,           -- 162/000167
    titulo_diario   TEXT,                    -- título tal como sale en el sumario
    fuente_id       TEXT REFERENCES fuente(id), -- el Diario de Sesiones (PDF archivado)
    sesion_diario   INTEGER,
    parecido        REAL,                    -- parte de las palabras del título presentes en el texto de la votación
    metodo          TEXT NOT NULL,           -- regla:diario-sumario-v1
    creado_en       TEXT NOT NULL
);
CREATE INDEX IF NOT EXISTS idx_votacion_iniciativa_exp ON votacion_iniciativa(legislatura, num_expediente);
