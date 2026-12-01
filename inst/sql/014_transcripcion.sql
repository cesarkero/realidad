-- =============================================================================
-- 014_transcripcion.sql  —  Transcripciones automáticas de audio y vídeo
--
-- Una transcripción es trabajo técnico de un modelo (faster-whisper en local)
-- sobre una fuente capturada: sirve para LOCALIZAR qué se dijo y cuándo. No
-- es contenido: una declaración sacada de aquí nace con
-- origen_texto = 'whisper' y estado 'candidata', y solo pasa a verificada
-- cuando una persona la escucha en el original (nivel 2).
--
-- El JSON completo (con marcas de tiempo por palabra) se archiva en disco
-- con su sha256; aquí van los segmentos para buscar y revisar.
-- hablante_local: etiqueta de diarización (SPEAKER_00…), sin identidad: quién
-- es cada voz lo decide quien verifica.
-- =============================================================================

CREATE TABLE transcripcion (
    id            TEXT PRIMARY KEY,
    fuente_id     TEXT NOT NULL REFERENCES fuente(id),
    modelo        TEXT NOT NULL,
    herramienta   TEXT NOT NULL,
    idioma        TEXT,
    diarizada     INTEGER NOT NULL DEFAULT 0,
    ruta_json     TEXT NOT NULL,
    sha256_json   TEXT NOT NULL,
    duracion_s    REAL,
    creado_por    TEXT NOT NULL,
    creado_en     TEXT NOT NULL
);

CREATE INDEX idx_transcripcion_fuente ON transcripcion(fuente_id);

CREATE TABLE transcripcion_segmento (
    transcripcion_id  TEXT NOT NULL REFERENCES transcripcion(id),
    n                 INTEGER NOT NULL,
    t_inicio          REAL NOT NULL,
    t_fin             REAL NOT NULL,
    texto             TEXT NOT NULL,
    hablante_local    TEXT,
    prob_media        REAL,
    PRIMARY KEY (transcripcion_id, n)
);
