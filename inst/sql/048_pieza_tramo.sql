-- Tramo de un programa transcrito donde está un corte que la emisora publicó
-- aparte (casi siempre una entrevista): se localiza por la cita del título del
-- corte en la transcripción del programa del mismo día, sin volver a
-- transcribir (2026-11-09). Trabajo del asistente, sin verificar.
CREATE TABLE IF NOT EXISTS pieza_tramo (
    pieza_id TEXT PRIMARY KEY REFERENCES pieza(id),
    transcripcion_id TEXT NOT NULL REFERENCES transcripcion(id),
    t_inicio REAL NOT NULL,
    t_fin REAL NOT NULL,
    t_cita REAL NOT NULL,
    hablante_local TEXT,
    invitado TEXT,
    puntuacion REAL NOT NULL,
    metodo TEXT NOT NULL,
    creado_por TEXT NOT NULL,
    creado_en TEXT NOT NULL
);
CREATE INDEX IF NOT EXISTS pieza_tramo_transcripcion ON pieza_tramo(transcripcion_id);
