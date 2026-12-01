CREATE TABLE IF NOT EXISTS programa_voto (
    id TEXT PRIMARY KEY,
    promesa_id TEXT NOT NULL REFERENCES programa_promesa(id),
    votacion_id TEXT NOT NULL REFERENCES votacion(id),
    clase TEXT NOT NULL,
    grupo TEXT NOT NULL,
    si INTEGER, no INTEGER, abstencion INTEGER,
    voto_grupo TEXT NOT NULL,
    resultado TEXT NOT NULL,
    version_reglas TEXT,
    creado_en TEXT NOT NULL,
    UNIQUE (promesa_id, votacion_id)
);
