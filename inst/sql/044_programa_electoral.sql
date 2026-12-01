-- 044: programas electorales (notas/plan_programas.md)
-- via: oficial (web del partido) o wayback (copia de archive.org de la URL oficial de entonces)
CREATE TABLE IF NOT EXISTS programa_electoral (
    id              TEXT PRIMARY KEY,
    legislatura     TEXT NOT NULL,
    fecha_eleccion  TEXT NOT NULL,
    partido         TEXT NOT NULL,
    siglas          TEXT,
    ente_id         TEXT REFERENCES ente(id),
    titulo          TEXT,
    url_oficial     TEXT,
    url_descarga    TEXT NOT NULL,
    via             TEXT NOT NULL CHECK (via IN ('oficial', 'wayback')),
    fuente_id       TEXT REFERENCES fuente(id),
    notas           TEXT,
    inventariado_por TEXT,
    verificado_por  TEXT,
    creado_en       TEXT NOT NULL,
    UNIQUE (url_descarga)
);
