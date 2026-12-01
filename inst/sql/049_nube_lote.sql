-- Lotes de transcripción en la nube (2026-11-09). Cada fila es una fuente cuyo
-- audio se subió al bucket privado para transcribirla en una máquina de Google
-- Cloud; la cola local la salta mientras esté «subida». Al recoger el resultado
-- pasa a «recogida» (o «error»). Ver procesos/nube/LEEME.md.
CREATE TABLE IF NOT EXISTS nube_lote (
    fuente_id TEXT PRIMARY KEY REFERENCES fuente(id),
    lote TEXT NOT NULL,
    estado TEXT NOT NULL CHECK (estado IN ('subida', 'recogida', 'error')),
    duracion_s REAL,
    subido_en TEXT NOT NULL,
    recogido_en TEXT,
    nota TEXT
);
CREATE INDEX IF NOT EXISTS nube_lote_estado ON nube_lote(estado);
